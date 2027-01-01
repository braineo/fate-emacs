;;; fate-agents.el --- Know when a Claude session needs you -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; `fate-agents-mode' asks `claude agents --json' every few seconds how the
;; Claude sessions of this machine are doing, be they in the desktop app, in
;; WezTerm or in Emacs, and tells when one waits for an answer or is done.
;; `fate/agents' lists them, and RET there goes to the session.
;;
;; How loud it is depends on what is in front:
;;
;; - the session itself: nothing but the count in the mode line;
;; - Emacs: the count, and a line in the echo area;
;; - anything else: a desktop notification.  One for questions, which stays
;;   and has a sound, and one for what is done, which does neither.
;;
;; A question is told of once it was there in two checks in a row, and once
;; more after `fate-agents-remind-after'.  Work is done when a session goes
;; from busy to idle, and that is over once the session was in front.
;;
;; The desktop app can end a turn with a question.  To Claude that is idle, so
;; the question is read from the transcript of the session.  It counts until it
;; is answered or cleared, but once it was in front there is no more alert.
;;
;; The status comes from Claude and needs no hooks.  What Claude does not
;; document is where a session is: the desktop app's id of it is read from
;; ~/.claude/sessions/PID.json, and opened with a claude:// link.  Should
;; those change, the list and the alerts still work.
;;
;; When several run, say a daemon as well, only the first Emacs notifies.
;;
;; Wayland lets no program raise a window or see which one is in front, but
;; for the compositor: this runs small scripts in KWin.  On other desktops
;; nothing is raised, and only Emacs itself is known to be in front.
;;
;; On macOS a notification comes from Emacs itself, once macOS was told to
;; allow that.  To click it goes to Emacs and not to the session, and it can
;; not be changed or taken back.  Every Emacs with a window notifies.

;;; Code:

(require 'cl-lib)
(require 'dbus)
(require 'hl-line)
(require 'json)
(require 'notifications)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'xml)
(require 'nerd-icons nil t)

(defvar IS-MAC)                         ; in fate-const

(declare-function magit-status-setup-buffer "magit-status")

;; In C, and only in an Emacs built with D-Bus.
(declare-function dbus-get-unique-name "dbusbind.c" (bus))

(declare-function nerd-icons-mdicon "nerd-icons" (icon-name &rest args))

(defgroup fate-agents nil
  "Know when a Claude session needs you."
  :group 'tools)

(defcustom fate-agents-interval 2
  "Seconds between two checks."
  :type 'natnum)

(defcustom fate-agents-done-after 30
  "Tell of work that is done only if it took this many seconds."
  :type 'natnum)

(defcustom fate-agents-remind-after 300
  "Seconds after which to remind, once, of a question."
  :type 'natnum)

(defcustom fate-agents-sound t
  "Whether the notification of a question has a sound."
  :type 'boolean)

(defconst fate-agents--snooze 600
  "Seconds until the reminder after \"Later\".")

(defface fate-agents-waiting '((t :inherit warning :inverse-video t))
  "The count in the mode line when sessions need you.")

(defface fate-agents-done '((t :inherit success :inverse-video t))
  "The count in the mode line when sessions are done.")

(defvar fate-agents-mode)

(cl-defstruct (fate-agents-session (:conc-name fate-agents--))
  key                    ; (PID . STARTED), as a PID can come again
  id name cwd
  place                  ; (desktop ID), (emacs PROCESS), (wezterm TTY) or nil
  state                  ; waiting, done, working or idle
  need                   ; what it waits for, in Claude's words
  question               ; what it asked at the end of its turn
  since                  ; when STATE began
  busy-since worked      ; when the work began, and the seconds it took
  (checks 0)             ; how often in a row it was seen waiting
  alerted remind         ; whether it was told of, and when to do so again
  reminded popped)       ; whether it was, and whether a notification has it

(defvar fate-agents--sessions nil "The sessions, those that need you first.")
(defvar fate-agents--checked nil "Non-nil once a check has succeeded.")
(defvar fate-agents--failures 0 "How many checks in a row have failed.")
(defvar fate-agents--failure nil "Why the last check failed.")
(defvar fate-agents--timer nil)
(defvar fate-agents--process nil)
(defvar fate-agents--popups nil
  "Alist of `waiting' and `done' to (ID . SESSIONS) of the notification.")

(defvar fate-agents-update-hook nil "Functions to call after each check.")

(defconst fate-agents--buffer "*fate-agents*")
(defvar fate-agents--filter "" "What the sessions in the list have to match.")


;;; What the sessions are doing

(defun fate-agents--needs-p (session)
  "Return non-nil if SESSION needs you, and not just for a moment."
  (and (eq (fate-agents--state session) 'waiting)
       (>= (fate-agents--checks session) 2)))

(defun fate-agents--done-p (session)
  "Return non-nil if SESSION is done and was not seen since."
  (eq (fate-agents--state session) 'done))

(defun fate-agents--project (session)
  "Return the name of the directory of SESSION."
  (file-name-nondirectory (directory-file-name (or (fate-agents--cwd session) ""))))

(defun fate-agents--enter (session state now)
  "Have SESSION be in STATE since NOW, with nothing told of it yet."
  (setf (fate-agents--state session) state
        (fate-agents--since session) now
        (fate-agents--checks session) 0
        (fate-agents--need session) nil
        (fate-agents--question session) nil
        (fate-agents--alerted session) nil
        (fate-agents--remind session) nil
        (fate-agents--reminded session) nil
        (fate-agents--popped session) nil))

(defun fate-agents--ask (session question now)
  "Have SESSION wait for the answer to QUESTION since NOW."
  (fate-agents--enter session 'waiting now)
  (setf (fate-agents--question session) question
        ;; Its turn is over, so this will not pass by itself.
        (fate-agents--checks session) 2))

(defun fate-agents--update (session raw now)
  "Update SESSION at time NOW from RAW, an alist of Claude's."
  (let ((status (alist-get 'status raw))
        (need (alist-get 'waitingFor raw))
        (state (fate-agents--state session)))
    (setf (fate-agents--id session) (alist-get 'sessionId raw)
          (fate-agents--cwd session) (alist-get 'cwd raw)
          (fate-agents--name session) (or (alist-get 'name raw)
                                          (fate-agents--project session)))
    (pcase status
      ("waiting"
       (unless (and (eq state 'waiting) (equal need (fate-agents--need session)))
         (fate-agents--enter session 'waiting now)
         (setf (fate-agents--need session) need))
       (cl-incf (fate-agents--checks session)))
      ("idle"
       (pcase state
         ('working
          (if-let* ((question (fate-agents--read-question session)))
              (fate-agents--ask session question now)
            (fate-agents--enter session 'done now))
          (setf (fate-agents--worked session)
                (- now (or (fate-agents--busy-since session) now))))
         ;; Declining is an answer, and there is nothing to tell of it.
         ((or 'waiting 'nil)
          (unless (fate-agents--question session)
            (fate-agents--enter session 'idle now))))
       (setf (fate-agents--busy-since session) nil))
      (_
       (unless (fate-agents--busy-since session)
         (setf (fate-agents--busy-since session) now))
       (unless (eq state 'working)
         (fate-agents--enter session 'working now))))
    session))

(defun fate-agents--rank (session)
  "Return the place of SESSION in the list, by its state."
  (seq-position '(waiting done working idle) (fate-agents--state session)))

(defun fate-agents--merge (raws now)
  "Update `fate-agents--sessions' at time NOW from RAWS, a list of alists."
  (setq fate-agents--sessions
        (sort (mapcar
               (lambda (raw)
                 (let* ((key (cons (alist-get 'pid raw) (alist-get 'startedAt raw)))
                        (old (seq-find (lambda (s) (equal (fate-agents--key s) key))
                                       fate-agents--sessions)))
                   (if old
                       (fate-agents--update old raw now)
                     (fate-agents--discover
                      (fate-agents--update (make-fate-agents-session :key key) raw now)))))
               ;; A background session that was stopped is still listed, but
               ;; has no process and no status, and nowhere to go to.
               (seq-filter (lambda (raw) (alist-get 'pid raw)) raws))
              (lambda (a b)
                (let ((x (fate-agents--rank a)) (y (fate-agents--rank b)))
                  (cond ((/= x y) (< x y))
                        ;; Of the idle ones, the latest matter, and of the
                        ;; others those that have been there for longest.
                        ((eq (fate-agents--state a) 'idle)
                         (> (fate-agents--since a) (fate-agents--since b)))
                        (t (< (fate-agents--since a) (fate-agents--since b)))))))))

(defun fate-agents--decide (session looking focused now)
  "Return how to tell of SESSION at time NOW: `echo', `popup' or nil.
LOOKING is non-nil if the session is in front, FOCUSED if Emacs is."
  (cond
   ((and looking (fate-agents--done-p session))
    (fate-agents--enter session 'idle now)
    nil)
   (looking
    (setf (fate-agents--popped session) nil)
    (when (fate-agents--question session)
      (setf (fate-agents--alerted session) t
            (fate-agents--remind session) nil))
    nil)
   ((and (fate-agents--done-p session) (not (fate-agents--alerted session)))
    (setf (fate-agents--alerted session) t)
    (and (>= (fate-agents--worked session) fate-agents-done-after)
         (if focused 'echo 'popup)))
   ((not (fate-agents--needs-p session)) nil)
   ((not (fate-agents--alerted session))
    (setf (fate-agents--alerted session) t
          (fate-agents--remind session) (+ now fate-agents-remind-after))
    (if focused 'echo 'popup))
   ((and (fate-agents--remind session) (>= now (fate-agents--remind session)))
    (setf (fate-agents--remind session) nil
          (fate-agents--reminded session) t)
    'popup)))


;;; Where the sessions are

(defun fate-agents--claude-directory ()
  "Return the directory of Claude's own files."
  (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))

(defun fate-agents--file (pid)
  "Return what Claude's own file on the session of process PID says."
  (let ((file (expand-file-name (format "sessions/%s.json" pid)
                                (fate-agents--claude-directory))))
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents file)
        (json-parse-buffer :object-type 'alist :null-object nil)))))

(defun fate-agents--read-transcript (session read)
  "Return what READ does in a buffer with the end of the transcript of SESSION."
  (when-let* ((id (fate-agents--id session))
              (file (car (file-expand-wildcards
                          (expand-file-name (format "projects/*/%s.jsonl" id)
                                            (fate-agents--claude-directory))))))
    (ignore-errors
      (with-temp-buffer
        ;; A transcript can have many megabytes; the end of the turn is last.
        ;; Starting inside of a character, Emacs would not take it for UTF-8.
        (let* ((size (file-attribute-size (file-attributes file)))
               (start (max 0 (- size 300000)))
               (coding-system-for-read 'utf-8))
          (insert-file-contents file nil start size)
          ;; What is left of the first line can be JSON of another kind.
          (when (> start 0)
            (delete-region (point-min) (pos-bol 2))))
        (funcall read)))))

(defun fate-agents--read-question (session)
  "Return the question that the last turn of SESSION ended with, or nil."
  (fate-agents--read-transcript session #'fate-agents--last-question))

(defun fate-agents--parse-row ()
  "Return the row of a transcript at point, or nil if it is not JSON."
  (ignore-errors (json-parse-buffer :object-type 'alist :array-type 'list
                                    :null-object nil :false-object nil)))

(defun fate-agents--last-question ()
  "Return the unanswered question in the transcript in the current buffer."
  (let (question)
    (goto-char (point-min))
    (while (not (eobp))
      (let* ((row (fate-agents--parse-row))
             (content (alist-get 'content (alist-get 'message row))))
        (pcase (alist-get 'type row)
          ("user"
           (when (or (stringp content)
                     (seq-some (lambda (part) (equal (alist-get 'type part) "text")) content))
             (setq question nil)))
          ("assistant"
           (dolist (part (and (listp content) content))
             (when (equal (alist-get 'name part) "mcp__ccd_turn__wrap_up")
               (setq question (alist-get 'ask (alist-get 'input part))))))))
      (forward-line))
    question))

(defun fate-agents--last-recap ()
  "Return what Claude said last in the transcript in the current buffer, in short.
That is the recap it ended its turn with, or else how its last text begins."
  (let (text recap done)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (while (and (not recap) (not done) (zerop (forward-line -1)))
      (let* ((row (save-excursion (fate-agents--parse-row)))
             (content (alist-get 'content (alist-get 'message row))))
        (pcase (alist-get 'type row)
          ;; A recap from before that is of an earlier turn.
          ("user"
           (when (or (stringp content)
                     (seq-some (lambda (part) (equal (alist-get 'type part) "text")) content))
             (setq done text)))
          ("assistant"
           (dolist (part (and (listp content) (reverse content)))
             (cond
              ((equal (alist-get 'name part) "mcp__ccd_turn__wrap_up")
               (setq recap (alist-get 'recap (alist-get 'input part))))
              ((and (not text) (equal (alist-get 'type part) "text")
                    (not (string-blank-p (alist-get 'text part))))
               (setq text (alist-get 'text part)))))))))
    (or recap
        (and text
             (truncate-string-to-width
              (replace-regexp-in-string "[*`]" ""
                                        (car (split-string (string-trim text) "\n[ \t]*\n")))
              300 nil nil t)))))

(defun fate-agents--parent-process (pid)
  "Return the process of this Emacs that PID is, or runs in, or nil."
  (let ((processes (process-list)) found)
    (while (and pid (> pid 1) (not found))
      (setq found (seq-find (lambda (p) (eql (process-id p) pid)) processes)
            pid (alist-get 'ppid (process-attributes pid))))
    found))

(defun fate-agents--tty (name)
  "Return the terminal NAME in a form to compare.
`process-attributes' says /dev/pts9 for /dev/pts/9, and on macOS ttys001
for /dev/ttys001."
  (and name (string-replace "/" "" (string-remove-prefix "/dev/" name))))

(defun fate-agents--discover (session)
  "Find out where SESSION is, and since when it is as it is.  Return it."
  (let* ((pid (car (fate-agents--key session)))
         (file (fate-agents--file pid))
         (host (alist-get 'hostSessionId file))
         (updated (alist-get 'statusUpdatedAt file)))
    (when (numberp updated)
      (setf (fate-agents--since session) (/ updated 1000.0))
      (when (fate-agents--busy-since session)
        (setf (fate-agents--busy-since session) (/ updated 1000.0))))
    ;; Asked before Emacs was started: that counts, but is no news.
    (when-let* (((eq (fate-agents--state session) 'idle))
                (since (fate-agents--since session))
                ((< (- (float-time) since) 86400))
                (question (fate-agents--read-question session)))
      (fate-agents--ask session question since)
      (setf (fate-agents--alerted session) t))
    (setf (fate-agents--place session)
          (if (and (stringp host)
                   (string-match-p "\\`local_[A-Za-z0-9-]\\{1,64\\}\\'" host))
              (list 'desktop host)
            (if-let* ((process (fate-agents--parent-process pid)))
                (list 'emacs process)
              (when-let* ((tty (fate-agents--tty
                                (alist-get 'ttname (process-attributes pid))))
                          ((fate-agents--pane tty (fate-agents--panes))))
                (list 'wezterm tty)))))
    session))

(defun fate-agents--where (session)
  "Return the name of the place of SESSION."
  (pcase (car (fate-agents--place session))
    ('desktop "Claude desktop")
    ('emacs "Emacs")
    ('wezterm "WezTerm")
    (_ "Unknown")))


;;; WezTerm

(defun fate-agents--wezterm (&rest args)
  "Run wezterm cli with ARGS and return its output, or nil if it fails."
  (when (executable-find "wezterm")
    (with-temp-buffer
      ;; The window Emacs was started from may be gone: have it find one.
      (let ((process-environment (append '("WEZTERM_UNIX_SOCKET" "WEZTERM_PANE")
                                         process-environment))
            (default-directory temporary-file-directory))
        ;; macOS comes without timeout.
        (let ((command `(,@(and (executable-find "timeout") '("timeout" "2"))
                         "wezterm" "cli" "--no-auto-start" ,@args)))
          (and (eql 0 (apply #'call-process (car command) nil '(t nil) nil (cdr command)))
               (buffer-string)))))))

(defun fate-agents--panes (&optional what)
  "Return the panes of WezTerm, as alists, or what it lists for WHAT."
  (when-let* ((out (fate-agents--wezterm (or what "list") "--format" "json")))
    (ignore-errors
      (json-parse-string out :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil))))

(defun fate-agents--pane (tty panes)
  "Return the one of PANES that is on TTY."
  (seq-find (lambda (pane) (equal (fate-agents--tty (alist-get 'tty_name pane)) tty))
            panes))

(defun fate-agents--front-tty (caption panes)
  "Return the terminal shown by the WezTerm window with CAPTION, one of PANES.
A window with several tabs says \"[2/3] title\"."
  (let* ((several (string-match "\\`\\[\\([0-9]+\\)/\\([0-9]+\\)\\]" caption))
         (index (if several (string-to-number (match-string 1 caption)) 1))
         (count (if several (string-to-number (match-string 2 caption)) 1)))
    (seq-some
     (lambda (window)
       (let ((tabs (seq-uniq (mapcar (lambda (p) (alist-get 'tab_id p)) (cdr window)))))
         (when-let* (((= (length tabs) count))
                     (tab (nth (1- index) tabs))
                     (pane (seq-find (lambda (p) (and (eql (alist-get 'tab_id p) tab)
                                                      (alist-get 'is_active p)))
                                     (cdr window)))
                     ((string-search (alist-get 'title pane) caption)))
           (fate-agents--tty (alist-get 'tty_name pane)))))
     (seq-group-by (lambda (p) (alist-get 'window_id p)) panes))))


;;; macOS

(defun fate-agents--mac-session ()
  "Return the id of the session the desktop app shows, or nil.
Its log says so.  The time of the last look that it keeps with a session
is no help: a side chat has its own, and it stays as it is when a session
that already shows is opened."
  (let ((file (expand-file-name "~/Library/Logs/Claude/main.log")))
    (with-temp-buffer
      ;; shortcut: with nothing in the last 2 MB, no session is in front.
      (ignore-errors
        (let ((size (file-attribute-size (file-attributes file))))
          (insert-file-contents-literally file nil (max 0 (- size 2000000)) size)))
      (goto-char (point-max))
      (when (re-search-backward
             "setFocusedSession: sessionId=\\(?:null\\|\\(local_[A-Za-z0-9-]+\\)\\)" nil t)
        (match-string 1)))))

(defun fate-agents--mac-tty ()
  "Return the terminal that has the keyboard in WezTerm."
  (let ((client (car (sort (fate-agents--panes "list-clients")
                           (lambda (a b)
                             (< (alist-get 'secs (alist-get 'idle_time a))
                                (alist-get 'secs (alist-get 'idle_time b))))))))
    (fate-agents--tty
     (alist-get 'tty_name
                (seq-find (lambda (pane) (eql (alist-get 'pane_id pane)
                                              (alist-get 'focused_pane_id client)))
                          (fate-agents--panes))))))

(defun fate-agents--mac-front ()
  "Return (BUNDLE . WHAT) of the application in front, or nil.
WHAT is the id of the session in the desktop app, or the terminal in WezTerm."
  (let ((out (let ((default-directory temporary-file-directory))
               (shell-command-to-string
                "lsappinfo info -only bundleid \"$(lsappinfo front)\" 2>/dev/null"))))
    (when (string-match "bundleID=\"\\([^\"]+\\)\"" out)
      (let ((bundle (match-string 1 out)))
        (cons bundle (pcase bundle
                       ("com.anthropic.claudefordesktop" (fate-agents--mac-session))
                       ("com.github.wez.wezterm" (fate-agents--mac-tty))))))))

(declare-function ns-do-applescript "nsfns.m" (script))

(defun fate-agents--mac-notify (title body sound)
  "Show a notification with TITLE and BODY, and play SOUND if non-nil.
Return non-nil unless it fails, as it does in a terminal."
  (ignore-errors
    ;; AppleScript escapes in strings what Lisp does.
    (ns-do-applescript
     (format "display notification %S with title %S%s"
             (substring-no-properties body) (substring-no-properties title)
             (if sound " sound name \"Glass\"" "")))
    t))


;;; KWin

(defconst fate-agents--dbus-path "/fate/agents")
(defconst fate-agents--dbus-interface "org.fate.agents")

(defvar fate-agents--front-callback nil
  "What to call with the window in front.")
(defvar fate-agents--front-object nil
  "The D-Bus method that KWin calls with the window in front.")
(defvar fate-agents--script-count 0)

(defun fate-agents--kwin-p ()
  "Return non-nil if the desktop is KDE's."
  (string-match-p "KDE" (or (getenv "XDG_CURRENT_DESKTOP") "")))

(defun fate-agents--kwin-call (path interface method handler &rest args)
  "Call METHOD of INTERFACE at PATH in KWin with ARGS, then HANDLER."
  (apply #'dbus-call-method-asynchronously :session "org.kde.KWin" path interface
         method handler :timeout 2000 args))

(defun fate-agents--kwin (script)
  "Run SCRIPT, JavaScript, in KWin, without waiting for it."
  (let ((name (format "fate-agents-%d-%d" (emacs-pid) (cl-incf fate-agents--script-count)))
        ;; Quietly, not to have "Wrote" replace what is in the echo area.
        (file (let ((coding-system-for-write 'utf-8)
                    (inhibit-message t)
                    (message-log-max nil))
                (make-temp-file "fate-agents" nil ".js" script)))
        (scripting "org.kde.kwin.Scripting"))
    (run-at-time 5 nil (lambda () (ignore-errors (delete-file file))))
    (ignore-errors
      (fate-agents--kwin-call
       "/Scripting" scripting "loadScript"
       (lambda (id)
         (fate-agents--kwin-call
          (format "/Scripting/Script%d" id) "org.kde.kwin.Script" "run"
          (lambda (&rest _)
            (fate-agents--kwin-call "/Scripting" scripting "unloadScript" #'ignore name))))
       file name))))

(defun fate-agents--raise (condition &optional title)
  "Raise the window for which CONDITION, JavaScript on w, holds.
If several do, take one with TITLE in its caption."
  (when (fate-agents--kwin-p)
    (fate-agents--kwin
     (format "var all = workspace.windowList().filter(w => w.normalWindow && %s);
var w = all.filter(w => w.caption.indexOf(%s) >= 0)[0] || all[0];
if (w) { w.minimized = false; workspace.activeWindow = w; }"
             condition (json-encode (or title ""))))))

(defun fate-agents--front (callback)
  "Call CALLBACK with (CLASS . CAPTION) of the window in front, or with nil.
Do nothing if KWin is still being asked."
  (cond
   (IS-MAC (funcall callback (fate-agents--mac-front)))
   ((not (fate-agents--kwin-p)) (funcall callback nil))
   ((not fate-agents--front-callback)
    (unless fate-agents--front-object
      (setq fate-agents--front-object
            (dbus-register-method
             :session (dbus-get-unique-name :session) fate-agents--dbus-path
             fate-agents--dbus-interface "Front"
             (lambda (class caption)
               (when fate-agents--front-callback
                 (funcall fate-agents--front-callback (cons class caption)))
               :ignore)
             t)))
    (let (timer)
      (setq fate-agents--front-callback
            (lambda (front)
              (cancel-timer timer)
              (setq fate-agents--front-callback nil)
              (funcall callback front))
            timer (run-at-time 1.5 nil fate-agents--front-callback nil))
      (fate-agents--kwin
       (format "var w = workspace.activeWindow;
callDBus(%s, %s, %s, 'Front', w ? String(w.resourceClass) : '', w ? String(w.caption) : '');"
               (json-encode (dbus-get-unique-name :session))
               (json-encode fate-agents--dbus-path)
               (json-encode fate-agents--dbus-interface)))))))

(defun fate-agents--first-p ()
  "Return non-nil if no other Emacs is to notify.
The next in line takes over when the first one exits."
  (condition-case nil
      (or (not (featurep 'dbusbind))
          (progn
            (dbus-register-service :session fate-agents--dbus-interface)
            (equal (dbus-get-name-owner :session fate-agents--dbus-interface)
                   (dbus-get-unique-name :session))))
    ;; Without D-Bus there are no others to know of.
    (dbus-error t)))

(defun fate-agents--focused-p ()
  "Return non-nil if Emacs has the keyboard."
  (seq-some (lambda (frame) (eq (frame-focus-state frame) t)) (frame-list)))

(defun fate-agents--in-front (front focused)
  "Return a function that says if a session is what the user looks at.
FRONT is the window in front, as (CLASS . CAPTION) or as of
`fate-agents--mac-front', FOCUSED is non-nil if that is Emacs."
  (let* ((class (or (car front) ""))
         (caption (or (cdr front) ""))
         (tty (cond ((equal class "com.github.wez.wezterm") caption)
                    ((string-match-p "wezterm" class)
                     (fate-agents--front-tty caption (fate-agents--panes))))))
    (lambda (session)
      (pcase (fate-agents--place session)
        (`(desktop ,id)
         (pcase class
           ("com.anthropic.claudefordesktop" (equal id caption))
           ;; shortcut: goes by the name, as nothing else of the session shows
           ;; from outside, until Claude has its id in the title.
           ("com.anthropic.Claude"
            (string-prefix-p (concat (fate-agents--name session) " — ") caption))))
        (`(emacs ,process)
         (and focused (eq (window-buffer (selected-window)) (process-buffer process))))
        (`(wezterm ,its) (equal its tty))))))


;;; Telling

(defun fate-agents--sentence (session)
  "Return what there is to tell of SESSION."
  (format "%s %s" (fate-agents--name session)
          (cond ((fate-agents--done-p session) "is done")
                ((fate-agents--reminded session) "is still waiting")
                ((fate-agents--question session)
                 (concat "asks: " (fate-agents--question session)))
                ((equal (fate-agents--need session) "permission prompt") "needs approval")
                (t "asks you"))))

(defun fate-agents--echo (sessions)
  "Tell of SESSIONS in the echo area, unless it is in use."
  (when (and sessions (not (active-minibuffer-window)))
    (let* ((session (car sessions))
           (more (length (cdr sessions)))
           (text (format "%s %s (%s)%s   M-m a"
                         (if (fate-agents--done-p session) "✓" "●")
                         (fate-agents--sentence session)
                         (fate-agents--project session)
                         (if (> more 0) (format " and %d more" more) ""))))
      (message "%s" text)
      (run-at-time 5 nil (lambda ()
                           (when (equal (current-message) text) (message nil)))))))

(defun fate-agents--popup-text (kind sessions)
  "Return (TITLE . BODY) of the notification of KIND on SESSIONS."
  (let ((mark (if (eq kind 'done) "✓" "●"))
        (session (car sessions)))
    (if (cdr sessions)
        (cons (format "%s %d sessions %s" mark (length sessions)
                      (if (eq kind 'done) "are done" "need you"))
              (mapconcat #'fate-agents--sentence sessions "\n"))
      (cons (format "%s %s" mark (fate-agents--sentence session))
            (string-join
             (delq nil (list (fate-agents--project session)
                             (and (fate-agents--place session)
                                  (concat "in " (fate-agents--where session)))
                             (and (eq kind 'done)
                                  (format "worked for %s" (fate-agents--duration
                                                           (fate-agents--worked session))))))
             ", ")))))

(defun fate-agents--popup-action (kind key)
  "Do what KEY of the notification of KIND stands for."
  (let ((sessions (cddr (assq kind fate-agents--popups))))
    (setf (alist-get kind fate-agents--popups nil t) nil)
    (if (equal key "later")
        (dolist (session sessions)
          (setf (fate-agents--popped session) nil
                (fate-agents--remind session) (+ (float-time) fate-agents--snooze)))
      ;; The next check has the others in a notification again.
      (setf (fate-agents--popped (car sessions)) nil)
      (fate-agents--open (car sessions)))))

(defun fate-agents--popup-closed (kind id reason)
  "Forget the notification ID of KIND, that was closed for REASON."
  (when-let* ((popup (alist-get kind fate-agents--popups))
              ((eql (car popup) id)))
    (setf (alist-get kind fate-agents--popups nil t) nil)
    (dolist (session (cdr popup))
      (setf (fate-agents--popped session) nil)
      (when (eq reason 'dismissed)
        (setf (fate-agents--remind session) nil)))))

(defun fate-agents--popup (kind new)
  "Have the notification of KIND show the sessions it is to have.
NEW is non-nil if there is something to tell that it did not have."
  (let* ((sessions (seq-filter
                    (lambda (s) (and (fate-agents--popped s)
                                     (if (eq kind 'done) (fate-agents--done-p s)
                                       (fate-agents--needs-p s))))
                    fate-agents--sessions))
         (popup (alist-get kind fate-agents--popups)))
    (cond
     (IS-MAC
      ;; It can not be changed later, so each one has only what is new.
      (when (and sessions new)
        (pcase-let ((`(,title . ,body) (fate-agents--popup-text kind sessions)))
          (unless (fate-agents--mac-notify title body
                                           (and (eq kind 'waiting) fate-agents-sound))
            (fate-agents--echo sessions))))
      (dolist (session sessions) (setf (fate-agents--popped session) nil)))
     ((and (null sessions) popup)
      (setf (alist-get kind fate-agents--popups nil t) nil)
      (ignore-errors (notifications-close-notification (car popup))))
     ((and sessions (or new (not (equal (mapcar #'fate-agents--key sessions)
                                        (mapcar #'fate-agents--key (cdr popup))))))
      (pcase-let* ((`(,title . ,body) (fate-agents--popup-text kind sessions))
                   (loud (and new (not popup) (eq kind 'waiting) fate-agents-sound))
                   (open (if (cdr sessions)
                             (concat "Open " (fate-agents--name (car sessions)))
                           "Open"))
                   (id (apply
                        #'notifications-notify
                        :title title :body (xml-escape-string body t) :app-name "Emacs" :app-icon 'emacs
                        :replaces-id (car popup)
                        :actions `("default" ,open "open" ,open
                                   ,@(when (eq kind 'waiting) '("later" "Later")))
                        :timeout (if (eq kind 'done) 8000 0)
                        :on-action (lambda (_ key) (fate-agents--popup-action kind key))
                        :on-close (lambda (id reason)
                                    (fate-agents--popup-closed kind id reason))
                        (if loud '(:sound-name "message-new-instant")
                          '(:suppress-sound t)))))
        (if (integerp id)
            (setf (alist-get kind fate-agents--popups) (cons id sessions))
          ;; Nobody to show it.
          (dolist (session sessions) (setf (fate-agents--popped session) nil))
          (fate-agents--echo sessions)))))))

(defun fate-agents--tell (front)
  "Tell what there is to tell, with FRONT being the window in front."
  (when fate-agents-mode
    (let* ((now (float-time))
           ;; Another Emacs tells of it itself.
           (focused (or (fate-agents--focused-p)
                        (string-match-p "\\`\\(org\\.gnu\\.\\)?[Ee]macs" (or (car front) ""))))
           (first (fate-agents--first-p))
           (looking (fate-agents--in-front front (fate-agents--focused-p)))
           echo waiting done)
      (dolist (session fate-agents--sessions)
        (pcase (fate-agents--decide session (funcall looking session) focused now)
          ('echo (push session echo))
          ('popup (setf (fate-agents--popped session) first)
                  (if (fate-agents--done-p session) (setq done t) (setq waiting t)))))
      (fate-agents--echo (nreverse echo))
      (fate-agents--popup 'waiting waiting)
      (fate-agents--popup 'done done)
      (fate-agents--redisplay))))


;;; Checking

(defun fate-agents--fail (reason)
  "Note that a check failed for REASON."
  (cl-incf fate-agents--failures)
  (setq fate-agents--failure reason)
  (fate-agents--redisplay))

(defun fate-agents--receive (output)
  "Take in OUTPUT of claude agents --json."
  (let ((raws (condition-case nil
                  (json-parse-string output :object-type 'alist :array-type 'list
                                     :null-object nil)
                (error 'invalid))))
    (if (not (and (listp raws) (seq-every-p (lambda (raw) (consp (car-safe raw))) raws)))
        (fate-agents--fail "Claude's answer was not understood")
      (setq fate-agents--failures 0
            fate-agents--checked t)
      (fate-agents--merge raws (float-time))
      (if (seq-some (lambda (s) (or (fate-agents--needs-p s) (fate-agents--done-p s)))
                    fate-agents--sessions)
          (fate-agents--front #'fate-agents--tell)
        (fate-agents--tell nil)))))

(defun fate-agents--check ()
  "Ask Claude how the sessions are doing, unless it is still being asked."
  (if (process-live-p fate-agents--process)
      (when (> (- (float-time) (process-get fate-agents--process 'started)) 10)
        (delete-process fate-agents--process))
    (condition-case err
        (let ((default-directory temporary-file-directory)
              (buffer (generate-new-buffer " *fate-agents-check*" t)))
          (setq fate-agents--process
                (make-process
                 :name "fate-agents" :buffer buffer :noquery t :connection-type 'pipe
                 :coding 'utf-8
                 ;; What it says besides is not JSON.
                 :command '("sh" "-c" "exec claude agents --json 2>/dev/null")
                 :sentinel
                 (lambda (process _)
                   (unless (process-live-p process)
                     (let ((output (and (buffer-live-p buffer)
                                        (with-current-buffer buffer (buffer-string)))))
                       (kill-buffer buffer)
                       (cond
                        ((not fate-agents-mode))
                        ((eq (process-status process) 'signal)
                         (fate-agents--fail "Claude did not answer within 10 seconds"))
                        ((/= (process-exit-status process) 0)
                         (fate-agents--fail (format "claude agents --json failed with %d"
                                                    (process-exit-status process))))
                        (t (fate-agents--receive output))))))))
          (process-put fate-agents--process 'started (float-time)))
      (error (fate-agents--fail (error-message-string err))))))


;;; Going there

(defun fate-agents--open (session)
  "Go to SESSION, wherever it is."
  (pcase (fate-agents--place session)
    (`(desktop ,id)
     (call-process (if IS-MAC "open" "xdg-open") nil 0 nil (concat "claude://code/continue?session=" id))
     (fate-agents--raise "w.resourceClass == 'com.anthropic.Claude'"))
    ((and `(emacs ,process) (guard (buffer-live-p (process-buffer process))))
     (pop-to-buffer (process-buffer process))
     (unless (fate-agents--focused-p)
       (when IS-MAC (select-frame-set-input-focus (selected-frame)))
       (fate-agents--raise (format "w.pid == %d" (emacs-pid))
                           (frame-parameter nil 'name))))
    ((and `(wezterm ,tty)
          (let pane (fate-agents--pane tty (fate-agents--panes)))
          (guard pane))
     (fate-agents--wezterm "activate-pane" "--pane-id"
                           (number-to-string (alist-get 'pane_id pane)))
     (when IS-MAC
       (call-process "open" nil 0 nil "-b" "com.github.wez.wezterm"))
     (fate-agents--raise "/wezterm/i.test(w.resourceClass)" (alist-get 'title pane)))
    (_
     (kill-new (format "cd %s && claude --resume %s"
                       (shell-quote-argument (fate-agents--cwd session))
                       (shell-quote-argument (fate-agents--id session))))
     (message "No window found for %s, in %s.  Copied the command to resume it"
              (fate-agents--name session)
              (abbreviate-file-name (fate-agents--cwd session))))))


;;; Sending

(defun fate-agents-choose (directory new)
  "Ask for a session to send to, or for NEW, the name of a new one.
Return the session, or nil for a new one, as without asking if none runs.
Those in the checkout of DIRECTORY come first."
  (let* ((root (lambda (dir)
                 (and dir (file-truename (or (locate-dominating-file dir ".git") dir)))))
         (here (funcall root directory))
         (here-p (lambda (s) (equal (funcall root (fate-agents--cwd s)) here)))
         (sessions (append (seq-filter here-p fate-agents--sessions)
                           (seq-remove here-p fate-agents--sessions)))
         (names (mapcar #'fate-agents--name sessions))
         (choices (append
                   (mapcar (lambda (s)
                             (let ((name (fate-agents--name s)))
                               (cons (if (> (seq-count (lambda (other) (equal other name)) names) 1)
                                         (format "%s <%d>" name (car (fate-agents--key s)))
                                       name)
                                     s)))
                           sessions)
                   (list (list new))))
         (columns (lambda (s)
                    (list (fate-agents--project s)
                          (string-trim (fate-agents--state-text s) "[ ●✓]+")
                          (fate-agents--where s))))
         (rows (mapcar columns sessions))
         (width (lambda (texts) (apply #'max 0 (mapcar #'string-width texts))))
         (widths (cons (funcall width (mapcar #'car choices))
                       (mapcar (lambda (n) (funcall width (mapcar (lambda (row) (nth n row)) rows)))
                               '(0 1))))
         (annotate
          (lambda (choice)
            (when-let* ((session (cdr (assoc choice choices))))
              (concat
               (make-string (- (car widths) (string-width choice)) ?\s)
               (propertize
                (cl-loop for text in (funcall columns session)
                         for width in (append (cdr widths) '(0))
                         concat "  " concat (string-pad (substring-no-properties text) width))
                'face 'completions-annotations)))))
         (group (lambda (choice transform)
                  (let ((session (cdr (assoc choice choices))))
                    (cond (transform choice)
                          ((not session) "New")
                          ((funcall here-p session) "This checkout")
                          (t "Other projects")))))
         ;; Nothing here: not to have RET send it to another project.
         (default (if (and sessions (funcall here-p (car sessions)))
                      (caar choices)
                    new)))
    (when sessions
      (cdr (assoc (completing-read
                   "Send to: "
                   (lambda (string predicate action)
                     (if (eq action 'metadata)
                         `(metadata (display-sort-function . identity)
                                    (annotation-function . ,annotate)
                                    (group-function . ,group))
                       (complete-with-action action choices string predicate)))
                   nil t nil nil default)
                  choices)))))

(defun fate-agents--mac-paste (id &optional tries)
  "Press Command-V in the desktop app once it shows the session ID.
Give up after TRIES, 20 if nil.  macOS has to allow Emacs to do that, under
Device Control and Data Access, which was Accessibility before macOS 27."
  (let ((tries (or tries 20))
        (by-hand (lambda (why) (message "Press ⌘V in Claude to paste it%s" why))))
    (cond
     ((equal (fate-agents--mac-front) (cons "com.anthropic.claudefordesktop" id))
      (make-process
       :name "fate-agents-paste" :noquery t :connection-type 'pipe
       :buffer (generate-new-buffer " *fate-agents-paste*" t)
       :command
       ;; Not by `ns-do-applescript', as Emacs hangs while macOS asks to allow it.
       (list "osascript"
             "-e" "delay 0.5"
             "-e" "tell application \"System Events\""
             ;; It may be another one by now.
             "-e" "if (bundle identifier of first process whose frontmost is true) is not \"com.anthropic.claudefordesktop\" then error \"not in front\""
             "-e" "keystroke \"v\" using command down"
             "-e" "end tell")
       :sentinel
       (lambda (process _)
         (unless (process-live-p process)
           (let ((said (with-current-buffer (process-buffer process)
                         (string-trim (buffer-string)))))
             (kill-buffer (process-buffer process))
             (unless (eql 0 (process-exit-status process))
               (funcall by-hand
                        (if (string-match-p "(-?\\(1002\\|1719\\|1743\\|25211\\))" said)
                            "; for Emacs to do so, allow it in System Settings, \
Privacy & Security, Device Control and Data Access, and Automation"
                          (concat ": " said)))))))))
     ((> tries 0) (run-at-time 0.25 nil #'fate-agents--mac-paste id (1- tries)))
     (t (funcall by-hand "")))))

(defun fate-agents-send (session text)
  "Go to SESSION and paste TEXT there, for you to send it.
TEXT is on the kill ring as well.  Return a note on what is left to do."
  ;; Else it would get to the question.
  (when (fate-agents--need session)
    (user-error "%s waits for an answer first" (fate-agents--name session)))
  ;; ESC [ 200 ~ and ESC [ 201 ~ tell a terminal where a paste starts and
  ;; ends.  With an escape of its own (ESC, or CSI: U+009B is ESC [ in one
  ;; character) TEXT could end the paste, and go on as if typed.
  (let ((text (replace-regexp-in-string "[\e\u009b]" "" (substring-no-properties text)))
        (note "press RET there to send it"))
    (kill-new text)
    (pcase (fate-agents--place session)
      ((and `(emacs ,process) (guard (process-live-p process)))
       (process-send-string process (concat "\e[200~" text "\e[201~"))
       ;; Later, for the caller to be done with its own buffer and window.
       (run-at-time 0 nil #'fate-agents--open session)
       note)
      ((and `(wezterm ,tty)
            (let pane (fate-agents--pane tty (fate-agents--panes)))
            (guard pane))
       ;; shortcut: as an argument, which Linux has end at 128 KB.
       (unless (fate-agents--wezterm "send-text" "--pane-id"
                                     (number-to-string (alist-get 'pane_id pane))
                                     "--" text)
         (user-error "WezTerm did not take it; it is on the kill ring"))
       (fate-agents--open session)
       note)
      (`(desktop ,id)
       (fate-agents--open session)
       (if (not IS-MAC)
           ;; Wayland lets no program press keys in another.
           "paste it there to send it"
         (fate-agents--mac-paste id)
         note))
      (_ (user-error "No window found for %s; it is on the kill ring"
                     (fate-agents--name session))))))


;;; The mode line

(defvar fate-agents--mode-line-map
  (define-keymap "<mode-line> <mouse-1>" #'fate/agents)
  "The keys of the count in the mode line.")

(defun fate-agents-mode-line (active)
  "Return the count for the mode line of a window that is selected if ACTIVE.
It is always as wide, for nothing to move when it changes."
  (when fate-agents-mode
    (let* ((waiting (seq-count #'fate-agents--needs-p fate-agents--sessions))
           (done (seq-count #'fate-agents--done-p fate-agents--sessions))
           (working (seq-count (lambda (s) (eq (fate-agents--state s) 'working))
                               fate-agents--sessions))
           (failed (>= fate-agents--failures 3))
           (count (cond ((> waiting 0) waiting) ((> done 0) done) (t working)))
           (face (cond ((or failed (not active) (= count 0)) 'shadow)
                       ((> waiting 0) 'fate-agents-waiting)
                       ((> done 0) 'fate-agents-done)
                       ;; As in the list.
                       (t 'font-lock-keyword-face)))
           (icon (if (fboundp 'nerd-icons-mdicon) (nerd-icons-mdicon "nf-md-robot") "A"))
           (text (concat " " icon " "
                         (cond (failed "?") ((= count 0) " ") ((> count 9) "+")
                               (t (number-to-string count)))
                         " ")))
      ;; After the face of the icon, which has its font.
      (add-face-text-property 0 (length text) face nil text)
      (propertize text
                  'help-echo (if failed fate-agents--failure
                               (format "%d need you, %d done, %d working\nmouse-1: list the sessions"
                                       waiting done working))
                  'mouse-face 'mode-line-highlight
                  'local-map fate-agents--mode-line-map))))


;;; The list

(defun fate-agents--duration (seconds)
  "Return SECONDS in short."
  (let ((seconds (max 0 (truncate seconds))))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun fate-agents--state-text (session)
  "Return the state of SESSION in words."
  (pcase (fate-agents--state session)
    ('waiting (propertize (if (equal (fate-agents--need session) "permission prompt")
                              "● needs approval" "● asks you")
                          'face '(bold warning)))
    ('done (propertize "✓ done" 'face '(bold success)))
    ('working (propertize "  working" 'face 'font-lock-keyword-face))
    (_ (propertize "  idle" 'face 'shadow))))

(defun fate-agents-items ()
  "Return a list (KEY NAME PROJECT STATE OPEN) for each session.
Those that need you come first.  OPEN is a function that goes there."
  (mapcar (lambda (session)
            (list (fate-agents--key session) (fate-agents--name session)
                  (fate-agents--project session)
                  (string-trim (fate-agents--state-text session))
                  (lambda () (fate-agents--open session))))
          fate-agents--sessions))

(defun fate-agents--match (texts)
  "Return TEXTS with what matches the filter highlighted, or nil if none does.
They are matched as one, by `completion-styles'."
  (if (string-empty-p fate-agents--filter)
      texts
    (let* ((completion-ignore-case t)
           (completion-lazy-hilit nil)
           (found (completion-all-completions fate-agents--filter
                                              (list (string-join texts " ")) nil
                                              (length fate-agents--filter)))
           (start 0))
      (when (consp found)
        (mapcar (lambda (text)
                  (prog1 (substring (car found) start (+ start (length text)))
                    (cl-incf start (1+ (length text)))))
                texts)))))

(defun fate-agents--entry (session)
  "Return the row of SESSION, or nil if it does not match the filter."
  (let ((face (and (eq (fate-agents--state session) 'idle) 'shadow)))
    (pcase (fate-agents--match
            (cons (fate-agents--state-text session)
                  (mapcar (lambda (text) (propertize text 'face face))
                          (list (fate-agents--project session)
                                (fate-agents--name session)
                                (fate-agents--where session)))))
      (`(,state . ,texts)
       (list (fate-agents--key session)
             (vconcat (list state
                            (propertize (fate-agents--duration
                                         (- (float-time) (fate-agents--since session)))
                                        'face face))
                      texts))))))

(defvar-keymap fate-agents-list-mode-map
  :parent tabulated-list-mode-map
  "RET" #'fate/agents-open
  "<mouse-2>" #'fate/agents-open
  "d" #'fate/agents-clear
  "x" #'fate/agents-stop
  "SPC" #'fate/agents-peek
  "f" #'fate/agents-folder
  "/" #'fate/agents-search
  ;; That loses the lines it found when the list is drawn anew.
  "<remap> <consult-line>" #'fate/agents-search
  "g" #'fate/agents-refresh)

(define-derived-mode fate-agents-list-mode tabulated-list-mode "Agents"
  "The Claude sessions of this machine."
  (setq tabulated-list-format [("  State" 18 nil)
                               ("For" 4 nil :right-align t)
                               ("Project" 16 nil)
                               ("Session" 44 nil)
                               ("Where" 14 nil)]
        tabulated-list-padding 1
        mode-line-format
        (list
         '(:eval (unless (string-empty-p fate-agents--filter)
                   (concat "  " (propertize (string-replace "%" "%%" fate-agents--filter)
                                            'face 'warning))))
         (mapconcat (pcase-lambda (`(,key . ,what))
                      (concat "  " (propertize key 'face 'help-key-binding) " " what))
                    '(("RET" . "open") ("SPC" . "peek") ("f" . "folder")
                      ("d" . "clear") ("x" . "stop") ("/" . "search")
                      ("g" . "refresh") ("q" . "close"))
                    "")))
  (setq-local cursor-type nil)
  (tabulated-list-init-header)
  (hl-line-mode))

(defun fate-agents--print ()
  "Draw the list, in the current buffer."
  (setq tabulated-list-entries (delq nil (mapcar #'fate-agents--entry
                                                 fate-agents--sessions)))
  (let ((key (tabulated-list-get-id))
        (line (line-number-at-pos)))
    (tabulated-list-print t)
    ;; Below the last session, or on one that is gone, that goes to the top.
    (unless (and key (equal key (tabulated-list-get-id)))
      (goto-char (point-min))
      (forward-line (1- line))
      (when (eobp) (forward-line -1))))
  (when (null tabulated-list-entries)
    (let ((inhibit-read-only t))
      (insert (cond (fate-agents--sessions "  No session matches.")
                    (fate-agents--checked "  No Claude sessions are running.")
                    ((> fate-agents--failures 0) (concat "  " fate-agents--failure "."))
                    (t "  Checking…")))
      (goto-char (point-min))))
  (when hl-line-mode (hl-line-highlight)))

(defun fate-agents--redisplay ()
  "Show how the sessions are doing now, where that is shown."
  (when-let* ((window (get-buffer-window fate-agents--buffer t)))
    ;; The point to keep is that of the window.
    (with-selected-window window (fate-agents--print)))
  (run-hooks 'fate-agents-update-hook)
  (force-mode-line-update t))

(defun fate-agents--at-point ()
  "Return the session at point."
  (let ((key (tabulated-list-get-id)))
    (or (seq-find (lambda (s) (equal (fate-agents--key s) key)) fate-agents--sessions)
        (user-error "No session here"))))

(defun fate/agents-open (&optional event)
  "Close the list and go to the session at point, or at EVENT."
  (interactive (list last-nonmenu-event) fate-agents-list-mode)
  (when (mouse-event-p event) (mouse-set-point event))
  (let ((session (fate-agents--at-point)))
    (quit-window)
    (fate-agents--open session)))

(defun fate/agents-clear ()
  "Take the session at point, which is done or ended with a question, as seen."
  (interactive nil fate-agents-list-mode)
  (let ((session (fate-agents--at-point)))
    (unless (or (fate-agents--done-p session) (fate-agents--question session))
      (user-error "Only a session whose turn is over can be cleared"))
    (fate-agents--enter session 'idle (float-time))
    (fate-agents--popup 'done nil)
    (fate-agents--popup 'waiting nil)
    (fate-agents--redisplay)))

(defun fate/agents-peek ()
  "Say in short what the session at point did last, and what it asks."
  (interactive nil fate-agents-list-mode)
  (let* ((session (fate-agents--at-point))
         (question (fate-agents--question session))
         (recap (fate-agents--read-transcript session #'fate-agents--last-recap))
         (message-log-max nil))
    (message "%s" (string-join
                   (delq nil (list (propertize (fate-agents--name session) 'face 'bold)
                                   (or recap "Claude has said nothing lately.")
                                   (and question
                                        (propertize (concat "● " question) 'face 'warning))))
                   "\n"))))

(defun fate/agents-folder ()
  "Close the list and show the directory of the session at point.
In Magit if it is in a repository, and else in Dired."
  (interactive nil fate-agents-list-mode)
  (let ((directory (fate-agents--cwd (fate-agents--at-point))))
    (unless (and directory (file-directory-p directory))
      (user-error "There is no directory %s" directory))
    (quit-window)
    (if (locate-dominating-file directory ".git")
        (magit-status-setup-buffer directory)
      (dired directory))))

(defun fate/agents-stop ()
  "End the process of the session at point, and keep the conversation.
An idle session still watches files and takes memory."
  (interactive nil fate-agents-list-mode)
  (let* ((session (fate-agents--at-point))
         (pid (car (fate-agents--key session))))
    (when (eq (fate-agents--state session) 'working)
      (user-error "This session is still working"))
    (when (y-or-n-p (format "Stop %s, and what it runs in the background? "
                            (fate-agents--name session)))
      ;; It may have ended by now, and its PID be that of another program.
      (unless (equal (alist-get 'sessionId (fate-agents--file pid))
                     (fate-agents--id session))
        (user-error "This session is gone already"))
      (unless (eql 0 (signal-process pid 'SIGTERM))
        (user-error "Could not stop process %d" pid))
      (message "Stopped %s; its conversation is kept" (fate-agents--name session)))))

(defun fate-agents--set-filter (filter)
  "Show only the sessions that match FILTER, in the current buffer."
  (unless (equal filter fate-agents--filter)
    (setq fate-agents--filter filter)
    (fate-agents--print)
    (goto-char (point-min))
    (when hl-line-mode (hl-line-highlight))
    (force-mode-line-update)))

(defun fate/agents-search ()
  "Narrow the list while typing, by state, project, name and place.
It stays so until it is searched for nothing, or opened anew."
  (interactive nil fate-agents-list-mode)
  (let ((window (selected-window))
        (before fate-agents--filter)
        done)
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (add-hook 'post-command-hook
                        (lambda ()
                          (let ((filter (minibuffer-contents-no-properties)))
                            (with-selected-window window
                              (fate-agents--set-filter filter))))
                        nil t))
          (read-from-minibuffer "Search: " before)
          (setq done t))
      (unless done
        (with-selected-window window (fate-agents--set-filter before))))))

(defun fate/agents-refresh ()
  "Check on the sessions now."
  (interactive nil fate-agents-list-mode)
  (fate-agents--check))

;;;###autoload
(defun fate/agents ()
  "List the Claude sessions of this machine, those that need you first."
  (interactive)
  (unless fate-agents-mode (fate-agents-mode 1))
  (let ((buffer (get-buffer-create fate-agents--buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'fate-agents-list-mode) (fate-agents-list-mode))
      (setq fate-agents--filter "")
      (fate-agents--print)
      (goto-char (point-min)))
    (select-window
     (display-buffer buffer '((display-buffer-reuse-window display-buffer-at-bottom)
                              (window-height . (lambda (window)
                                                 (fit-window-to-buffer window 15 6))))))
    (goto-char (point-min))
    (hl-line-highlight)))

;;;###autoload
(define-minor-mode fate-agents-mode
  "Tell when a Claude session of this machine needs you or is done."
  :global t
  (when fate-agents--timer
    (cancel-timer fate-agents--timer)
    (setq fate-agents--timer nil))
  (if fate-agents-mode
      (if (not (executable-find "claude"))
          (progn (setq fate-agents-mode nil)
                 (user-error "Claude Code (claude) is not installed"))
        (add-hook 'kill-emacs-hook #'fate-agents--stop)
        (setq fate-agents--timer
              (run-with-timer 0 fate-agents-interval #'fate-agents--check)))
    (remove-hook 'kill-emacs-hook #'fate-agents--stop)
    (fate-agents--stop))
  (fate-agents--redisplay))

(defun fate-agents--stop ()
  "Take back all that is shown outside of Emacs, and forget the sessions."
  (pcase-dolist (`(,_ . (,id . ,_)) fate-agents--popups)
    (ignore-errors (notifications-close-notification id)))
  (ignore-errors (dbus-unregister-service :session fate-agents--dbus-interface))
  (setq fate-agents--popups nil
        fate-agents--sessions nil
        fate-agents--checked nil
        fate-agents--failures 0))

(provide 'fate-agents)
;;; fate-agents.el ends here
