;;; test-fate-agents.el --- Tests for fate-agents -*- lexical-binding: t; -*-

;; Run with `make test'.  Nothing here asks Claude, KWin or WezTerm.

;;; Code:

(require 'ert)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(load (expand-file-name "../core/fate-const" (file-name-directory
                                              (or load-file-name buffer-file-name)))
      nil t)
(require 'fate-agents)

(defun fa-test--raw (status &optional need pid)
  "Return what Claude says of session PID in STATUS, waiting for NEED."
  `((pid . ,(or pid 1)) (startedAt . 1) (sessionId . "id") (cwd . "/src/emacs/")
    (name . ,(format "Session %s" (or pid 1))) (status . ,status)
    ,@(and need `((waitingFor . ,need)))))

(defmacro fa-test--with (&rest body)
  "Run BODY with no sessions, none of which can be found anywhere."
  `(let (fate-agents--sessions fate-agents--popups)
     (cl-letf (((symbol-function 'fate-agents--discover) #'identity))
       ,@body)))

(defun fa-test--run (steps &optional looking focused)
  "Check on one session at each of STEPS, (TIME STATUS NEED).
Return how each was told of.  LOOKING and FOCUSED are as for
`fate-agents--decide'."
  (mapcar (pcase-lambda (`(,time ,status ,need))
            (fate-agents--merge (list (fa-test--raw status need)) time)
            (fate-agents--decide (car fate-agents--sessions) looking focused time))
          steps))

(ert-deftest fa-test-question ()
  "A question is told of at its second check, and once more later."
  (let ((steps '((0 "busy") (2 "waiting" "permission prompt")
                 (4 "waiting" "permission prompt") (6 "waiting" "permission prompt")
                 (303 "waiting" "permission prompt") (304 "waiting" "permission prompt")
                 (900 "waiting" "permission prompt"))))
    (fa-test--with
     (should (equal (fa-test--run steps) '(nil nil popup nil nil popup nil))))
    ;; The reminder is a notification in Emacs as well.
    (fa-test--with
     (should (equal (fa-test--run steps nil t) '(nil nil echo nil nil popup nil))))
    (fa-test--with
     (should (equal (delq nil (fa-test--run steps t)) nil))
     (should (fate-agents--needs-p (car fate-agents--sessions))))))

(ert-deftest fa-test-question-answered ()
  "An answer ends it, and another question is told of anew."
  (fa-test--with
   (should (equal (fa-test--run '((0 "waiting" "permission prompt")
                                  (2 "busy")
                                  (4 "waiting" "input needed") (6 "waiting" "input needed")
                                  (8 "idle") (10 "idle")))
                  '(nil nil nil popup nil nil)))
   ;; Declined: that is no work done.
   (should (eq (fate-agents--state (car fate-agents--sessions)) 'idle))))

(ert-deftest fa-test-done ()
  "Work is done once, told of if it was long, and over once seen."
  (fa-test--with
   (should (equal (fa-test--run '((0 "idle") (2 "busy") (40 "idle") (42 "idle")))
                  '(nil nil popup nil)))
   (should (fate-agents--done-p (car fate-agents--sessions)))
   (should (= (fate-agents--worked (car fate-agents--sessions)) 38))
   (should-not (fate-agents--decide (car fate-agents--sessions) t nil 44))
   (should (eq (fate-agents--state (car fate-agents--sessions)) 'idle)))
  (fa-test--with
   (should (equal (fa-test--run '((0 "busy") (10 "idle"))) '(nil nil)))
   (should (fate-agents--done-p (car fate-agents--sessions))))
  ;; The time a question took belongs to the work.
  (fa-test--with
   (should (equal (fa-test--run '((0 "busy") (20 "waiting" "x") (38 "busy") (40 "idle")))
                  '(nil nil nil popup))))
  ;; Idle from the start is not done.
  (fa-test--with
   (fa-test--run '((0 "idle")))
   (should-not (fate-agents--done-p (car fate-agents--sessions)))))

(ert-deftest fa-test-ended-with-question ()
  "A question at the end of a turn counts until answered, but is told of once."
  (cl-letf (((symbol-function 'fate-agents--read-question) (lambda (_) "Commit?")))
    (fa-test--with
     (should (equal (fa-test--run '((0 "busy") (2 "idle") (4 "idle"))) '(nil popup nil)))
     (let ((session (car fate-agents--sessions)))
       (should (fate-agents--needs-p session))
       (should (equal (fate-agents--sentence session) "Session 1 asks: Commit?"))
       ;; Once seen it still counts, but there is no reminder.
       (should-not (fate-agents--decide session t nil 6))
       (should-not (fate-agents--decide session nil nil 900))
       (should (fate-agents--needs-p session))
       (fa-test--run '((902 "busy")))
       (should-not (fate-agents--needs-p session))
       (should-not (fate-agents--question session))))
    (fa-test--with
     (should (equal (fa-test--run '((0 "busy") (2 "idle")) t) '(nil nil)))
     (should (fate-agents--needs-p (car fate-agents--sessions)))
     (should-not (fate-agents--decide (car fate-agents--sessions) nil nil 4)))))

(ert-deftest fa-test-last-question ()
  "The question is that of the last turn, if it had one and has no answer."
  (let ((ask "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"tool_use\",\"name\":\"mcp__ccd_turn__wrap_up\",\"input\":{\"ask\":\"Commit?\"}}]}}\n")
        (none "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"tool_use\",\"name\":\"mcp__ccd_turn__wrap_up\",\"input\":{\"recap\":\"x\"}}]}}\n")
        (result "{\"type\":\"user\",\"message\":{\"content\":[{\"type\":\"tool_result\",\"content\":\"ok\"}]}}\n")
        (text "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Done\"}]}}\n")
        (user "{\"type\":\"user\",\"message\":{\"content\":\"yes\"}}\n"))
    (dolist (case `((,(concat "cut\"}\n" ask result text) . "Commit?")
                    (,(concat ask result text user text) . nil)
                    (,(concat ask user none result) . nil)
                    ("" . nil)))
      (with-temp-buffer
        (insert (car case))
        (should (equal (fate-agents--last-question) (cdr case)))))))

(ert-deftest fa-test-read-question-cut ()
  "The question is found wherever the end of the transcript starts."
  (let* ((directory (make-temp-file "fate-agents" t))
         (process-environment (cons (concat "CLAUDE_CONFIG_DIR=" directory)
                                    process-environment))
         (file (expand-file-name "projects/p/id.jsonl" directory))
         (coding-system-for-write 'utf-8))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          ;; The start is in the middle of a character for some of these, and at
          ;; a number for others.
          (dotimes (n 8)
            (with-temp-file file
              (insert "{\"type\":\"system\",\"content\":"
                      (if (< n 4) (concat "\"" (make-string 110000 ?●) "\"")
                        (mapconcat #'identity (make-list 80000 "1234") ","))
                      "}\n"
                      "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"tool_use\","
                      "\"name\":\"mcp__ccd_turn__wrap_up\",\"input\":{\"ask\":\"Commit… ●?\"}}]}}\n"
                      (make-string n ?\s) "\n"))
            (should (equal (fate-agents--read-question (make-fate-agents-session :id "id"))
                           "Commit… ●?"))))
      (delete-directory directory t))))

(ert-deftest fa-test-order ()
  "Those that need you come first, the longest first; what ended is gone."
  (fa-test--with
   (fate-agents--merge (list (fa-test--raw "idle" nil 1) (fa-test--raw "busy" nil 2)
                             (fa-test--raw "busy" nil 3) (fa-test--raw "waiting" "x" 4)) 0)
   (fate-agents--merge (list (fa-test--raw "idle" nil 1) (fa-test--raw "busy" nil 2)
                             (fa-test--raw "waiting" "x" 3) (fa-test--raw "waiting" "x" 4)) 2)
   (should (equal (mapcar (lambda (s) (car (fate-agents--key s))) fate-agents--sessions)
                  '(4 3 2 1)))
   (fate-agents--merge (list (fa-test--raw "idle" nil 1)) 4)
   (should (length= fate-agents--sessions 1))))

(ert-deftest fa-test-order-idle ()
  "The latest idle session comes first, but the longest working one."
  (dolist (case '(("idle" 3 2 1) ("busy" 1 2 3)))
    (fa-test--with
     (let (raws)
       (dotimes (n 3)
         (setq raws (append raws (list (fa-test--raw (car case) nil (1+ n)))))
         (fate-agents--merge raws n)))
     (should (equal (mapcar (lambda (s) (car (fate-agents--key s))) fate-agents--sessions)
                    (cdr case))))))

(ert-deftest fa-test-popups ()
  "Sessions share a notification, that follows them and does what it says."
  (fa-test--with
   (let (IS-MAC shown closed opened)
     (cl-letf (((symbol-function 'notifications-notify)
                (lambda (&rest params) (push params shown) 7))
               ((symbol-function 'notifications-close-notification)
                (lambda (id &rest _) (push id closed)))
               ((symbol-function 'fate-agents--open)
                (lambda (s) (push (car (fate-agents--key s)) opened))))
       (dolist (now '(0 2))
         (fate-agents--merge (list (fa-test--raw "waiting" "permission prompt" 1)
                                   (fa-test--raw "waiting" "input needed" 2)) now))
       (setf (fate-agents--popped (car fate-agents--sessions)) t)
       (fate-agents--popup 'waiting t)
       (should (equal (plist-get (car shown) :title) "● Session 1 needs approval"))
       (should (plist-get (car shown) :sound-name))
       ;; Nothing new, nothing sent.
       (fate-agents--popup 'waiting nil)
       (should (length= shown 1))
       (setf (fate-agents--popped (cadr fate-agents--sessions)) t)
       (fate-agents--popup 'waiting t)
       (should (equal (plist-get (car shown) :title) "● 2 sessions need you"))
       (should (equal (plist-get (car shown) :replaces-id) 7))
       (should-not (plist-get (car shown) :sound-name))
       ;; To open one leaves the other to be shown again, without a sound.
       (fate-agents--popup-action 'waiting "open")
       (should (equal opened '(1)))
       (fate-agents--popup 'waiting nil)
       (should (equal (plist-get (car shown) :title) "● Session 2 asks you"))
       (should-not (plist-get (car shown) :sound-name))
       (fate-agents--popup-action 'waiting "later")
       (should (> (fate-agents--remind (cadr fate-agents--sessions)) (+ (float-time) 500)))
       ;; Answered while it shows.
       (setf (fate-agents--popped (car fate-agents--sessions)) t)
       (fate-agents--popup 'waiting t)
       (fate-agents--merge (list (fa-test--raw "busy" nil 1)) 4)
       (fate-agents--popup 'waiting nil)
       (should (equal closed '(7)))
       (should-not fate-agents--popups)))))

(ert-deftest fa-test-popup-dismissed ()
  "A notification that was dismissed is the last one of a question."
  (fa-test--with
   (cl-letf ((IS-MAC nil)
             ((symbol-function 'notifications-notify) (lambda (&rest _) 7)))
     (fa-test--run '((0 "waiting" "x") (2 "waiting" "x")))
     (let ((session (car fate-agents--sessions)))
       (setf (fate-agents--popped session) t)
       (fate-agents--popup 'waiting t)
       (fate-agents--popup-closed 'waiting 6 'dismissed)
       (should (fate-agents--remind session))
       (fate-agents--popup-closed 'waiting 7 'dismissed)
       (should-not (fate-agents--remind session))
       (should-not (fate-agents--popped session))))))

(defconst fa-test--panes
  '(((window_id . 0) (tab_id . 0) (pane_id . 1) (title . "zsh") (tab_title . "")
     (is_active . t) (tty_name . "/dev/pts/1"))
    ((window_id . 0) (tab_id . 5) (pane_id . 6) (title . "claude") (tab_title . "mine")
     (is_active . t) (tty_name . "/dev/pts/2"))
    ((window_id . 0) (tab_id . 5) (pane_id . 7) (title . "logs") (tab_title . "mine")
     (is_active) (tty_name . "/dev/pts/3"))
    ((window_id . 2) (tab_id . 8) (pane_id . 9) (title . "vim") (tab_title . "")
     (is_active . t) (tty_name . "/dev/pts/4"))))

(ert-deftest fa-test-front-tty ()
  "The caption of a WezTerm window says which terminal it shows."
  (should (equal (fate-agents--front-tty "[2/2] claude" fa-test--panes) "pts2"))
  (should (equal (fate-agents--front-tty "[1/2] zsh" fa-test--panes) "pts1"))
  (should (equal (fate-agents--front-tty "vim" fa-test--panes) "pts4"))
  (should-not (fate-agents--front-tty "[1/3] zsh" fa-test--panes))
  (should-not (fate-agents--front-tty "[1/2] something" fa-test--panes)))

(ert-deftest fa-test-in-front ()
  "A session is in front if its window is, on that session."
  (let ((desktop (make-fate-agents-session :name "Fix it" :place '(desktop "local_1")))
        (terminal (make-fate-agents-session :name "Tests" :place '(wezterm "pts2"))))
    (cl-letf (((symbol-function 'fate-agents--panes) (lambda () fa-test--panes)))
      (let ((in-front (fate-agents--in-front '("com.anthropic.Claude" . "Fix it — Claude") nil)))
        (should (funcall in-front desktop))
        (should-not (funcall in-front terminal)))
      (should-not (funcall (fate-agents--in-front
                            '("com.anthropic.Claude" . "Fix it all — Claude") nil)
                           desktop))
      (should (funcall (fate-agents--in-front
                        '("org.wezfurlong.wezterm" . "[2/2] claude") nil)
                       terminal))
      (should-not (funcall (fate-agents--in-front nil t) desktop)))))

(ert-deftest fa-test-mode-line ()
  "The count is always as wide: of questions, else what is done, else work."
  (fa-test--with
   (let ((fate-agents-mode t) (fate-agents--failures 0) texts)
     (push (fate-agents-mode-line t) texts)
     (fa-test--run '((0 "busy")))
     (push (fate-agents-mode-line t) texts)
     (should (string-search "1" (car texts)))
     (should (string-search "0 done, 1 working" (get-text-property 0 'help-echo (car texts))))
     (fa-test--run '((2 "idle")))
     (push (fate-agents-mode-line t) texts)
     (should (string-search "1" (car texts)))
     (fa-test--run '((4 "waiting" "x") (6 "waiting" "x")))
     (push (fate-agents-mode-line t) texts)
     (should (string-search "1 need you, 0 done" (get-text-property 0 'help-echo (car texts))))
     (setq fate-agents--failures 3)
     (push (fate-agents-mode-line t) texts)
     (should (string-search "?" (car texts)))
     (should (length= (seq-uniq (mapcar #'length texts)) 1)))))

(ert-deftest fa-test-receive ()
  "An answer that is not a list of sessions is a failure, and no sessions."
  (fa-test--with
   (let ((fate-agents--failures 0) fate-agents--failure fate-agents--checked fate-agents-mode)
     (fa-test--run '((0 "idle")))
     (dolist (output '("" "oops" "{\"error\": 1}" "[1]"))
       (fate-agents--receive output))
     (should (= fate-agents--failures 4))
     (should (length= fate-agents--sessions 1))
     (fate-agents--receive "[]")
     (should (= fate-agents--failures 0))
     (should-not fate-agents--sessions))))

(ert-deftest fa-test-no-process ()
  "A stopped background session has no process, and does not hide the others."
  (let (fate-agents--sessions)
    (cl-letf (((symbol-function 'fate-agents--panes) #'ignore))
      (fate-agents--merge (list '((id . "a") (kind . "background") (startedAt . 1)
                                  (sessionId . "a") (cwd . "/src") (state . "blocked"))
                                (fa-test--raw "busy"))
                          0))
    (should (equal (mapcar #'fate-agents--key fate-agents--sessions) '((1 . 1))))))

(ert-deftest fa-test-list ()
  "The list keeps to the session at point, and clears what is done."
  (fa-test--with
   (let ((fate-agents--checked t) (fate-agents-mode t) opened)
     (cl-letf (((symbol-function 'fate-agents--open)
                (lambda (s) (setq opened (car (fate-agents--key s))))))
       (save-window-excursion
         (fate/agents)
         (should (string-search "No Claude sessions" (buffer-string)))
         (fate-agents--merge (list (fa-test--raw "busy" nil 1) (fa-test--raw "busy" nil 2)) 0)
         (fate-agents--redisplay)
         (goto-char (point-min))
         (forward-line 1)
         (let ((pid (car (tabulated-list-get-id))))
           (fate-agents--merge (list (fa-test--raw (if (= pid 1) "idle" "busy") nil 1)
                                     (fa-test--raw (if (= pid 2) "idle" "busy") nil 2)) 2)
           (fate-agents--redisplay)
           (should (= (line-number-at-pos) 1))
           (should (equal (car (tabulated-list-get-id)) pid))
           (should (string-search "✓ done" (buffer-string)))
           (fate/agents-clear)
           (should-not (string-search "✓ done" (buffer-string)))
           (fate/agents-open)
           (should (equal opened pid))
           (should-not (get-buffer-window fate-agents--buffer))))))))

(ert-deftest fa-test-list-keeps-line ()
  "A refresh does not go to the top if there is no session at point to keep to."
  (fa-test--with
   (let ((fate-agents--checked t) (fate-agents-mode t))
     (cl-flet ((show (&rest pids)
                 (fate-agents--merge (mapcar (lambda (pid) (fa-test--raw "idle" nil pid)) pids) 0)
                 (fate-agents--redisplay)
                 (car (tabulated-list-get-id))))
       (save-window-excursion
         (fate/agents)
         (show 1 2 3 4)
         ;; Below the last one
         (goto-char (point-max))
         (should (equal (show 1 2 3 4) 4))
         ;; On one that is gone, in the middle and at the end
         (goto-char (point-min))
         (forward-line 1)
         (should (equal (show 1 3 4) 3))
         (goto-char (point-max))
         (forward-line -1)
         (should (equal (show 1 3) 3))
         (should-not (show)))))))

(ert-deftest fa-test-stop ()
  "Only the process of a session that is not working is stopped, once confirmed."
  (fa-test--with
   (let ((fate-agents--checked t) (fate-agents-mode t) (id "id") (yes t) stopped)
     (cl-letf (((symbol-function 'signal-process)
                (lambda (pid signal) (push (list pid signal) stopped) 0))
               ((symbol-function 'fate-agents--file) (lambda (_) `((sessionId . ,id))))
               ((symbol-function 'y-or-n-p) (lambda (_) yes)))
       (save-window-excursion
         (fate/agents)
         (fate-agents--merge (list (fa-test--raw "busy" nil 7)) 0)
         (fate-agents--redisplay)
         (should-error (fate/agents-stop) :type 'user-error)
         (fate-agents--merge (list (fa-test--raw "idle" nil 7)) 2)
         (setq yes nil)
         (fate/agents-stop)
         ;; Another program has the PID by now.
         (setq yes t id "other")
         (should-error (fate/agents-stop) :type 'user-error)
         (should-not stopped)
         (setq id "id")
         (fate/agents-stop)
         (should (equal stopped '((7 SIGTERM)))))))))

(ert-deftest fa-test-filter ()
  "The list shows what matches, also once drawn anew, and all when opened."
  (fa-test--with
   (let ((fate-agents--checked t) (fate-agents-mode t) (fate-agents--filter "")
         (completion-styles '(substring)))
     (cl-flet ((shown () (mapcar #'caar tabulated-list-entries)))
       (save-window-excursion
         (fate/agents)
         (fate-agents--merge (mapcar (lambda (pid) (fa-test--raw "busy" nil pid)) '(1 2 3)) 0)
         (fate-agents--set-filter "session 2")
         (should (equal (shown) '(2)))
         (should (equal (car (tabulated-list-get-id)) 2))
         ;; What matches is highlighted, in its own column.
         (pcase-let ((`[,_ ,_ ,project ,name ,_] (cadar tabulated-list-entries)))
           (should (equal (substring-no-properties name) "Session 2"))
           (should (get-text-property 0 'face name))
           (should-not (get-text-property 0 'face project)))
         (fate-agents--redisplay)
         (should (equal (shown) '(2)))
         (fate-agents--set-filter "nothing")
         (should (string-search "No session matches" (buffer-string)))
         (fate/agents)
         (should (equal (shown) '(1 2 3))))))))

(ert-deftest fa-test-last-recap ()
  "The recap of the last turn is what it says, or else how its last text begins."
  (let* ((assistant "{\"type\":\"assistant\",\"message\":{\"content\":[%s]}}\n")
         (text (lambda (what)
                 (format assistant (format "{\"type\":\"text\",\"text\":\"%s\"}" what))))
         (recap (format assistant "{\"type\":\"tool_use\",\"name\":\"mcp__ccd_turn__wrap_up\",\"input\":{\"recap\":\"Recap\"}}"))
         (tool (format assistant "{\"type\":\"tool_use\",\"name\":\"Bash\"}"))
         (user "{\"type\":\"user\",\"message\":{\"content\":\"yes\"}}\n"))
    (dolist (case `((,(concat user recap (funcall text "Long")) . "Recap")
                    ;; Of an earlier turn
                    (,(concat recap (funcall text "Old") user (funcall text "New") tool) . "New")
                    ;; Nothing was said in this turn yet.
                    (,(concat recap (funcall text "Old") user tool "cut") . "Recap")
                    (,(string-trim (funcall text "**One** `x`\\n\\nTwo")) . "One x")
                    (,user . nil)
                    ("" . nil)))
      (with-temp-buffer
        (insert (car case))
        (should (equal (fate-agents--last-recap) (cdr case)))))
    (with-temp-buffer
      (insert (funcall text (make-string 1000 ?a)))
      (should (length= (fate-agents--last-recap) 300)))))

(ert-deftest fa-test-folder ()
  "The directory of the session is shown in Magit, or in Dired without a repository."
  (fa-test--with
   (let ((fate-agents--checked t) (fate-agents-mode t)
         (directory (file-name-as-directory (make-temp-file "fate-agents" t))) shown)
     (cl-letf (((symbol-function 'magit-status-setup-buffer) (lambda (dir) (push (list 'magit dir) shown)))
               ((symbol-function 'dired) (lambda (dir) (push (list 'dired dir) shown))))
       (save-window-excursion
         (fate/agents)
         (fate-agents--merge (list `((cwd . ,directory) ,@(fa-test--raw "idle"))) 0)
         (fate-agents--redisplay)
         (fate/agents-folder)
         (make-directory (expand-file-name ".git" directory))
         (fate/agents)
         (fate/agents-folder)
         (delete-directory directory t)
         (fate/agents)
         (should-error (fate/agents-folder) :type 'user-error)
         (should (equal shown `((magit ,directory) (dired ,directory)))))))))

;;; macOS

(ert-deftest fa-test-tty ()
  "A terminal is the same in the words of WezTerm and of `process-attributes'."
  (should (equal (fate-agents--tty "/dev/pts/9") (fate-agents--tty "/dev/pts9")))
  (should (equal (fate-agents--tty "/dev/ttys001") (fate-agents--tty "ttys001"))))

(ert-deftest fa-test-mac-front ()
  "What is in front on macOS is the session shown last, or the focused pane."
  (let* ((home (make-temp-file "fate-agents" t))
         (process-environment (cons (concat "HOME=" home) process-environment))
         (log (expand-file-name "Library/Logs/Claude/main.log" home))
         (desktop (make-fate-agents-session :place '(desktop "local_2")))
         (terminal (make-fate-agents-session :place '(wezterm "pts2")))
         (bundle "com.anthropic.claudefordesktop"))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-command-to-string)
                   (lambda (_) (format "    bundleID=\"%s\"\n" bundle)))
                  ((symbol-function 'fate-agents--panes)
                   (lambda (&optional what)
                     (if what '(((focused_pane_id . 1) (idle_time (secs . 9)))
                                ((focused_pane_id . 6) (idle_time (secs . 2))))
                       fa-test--panes))))
          (should-not (fate-agents--mac-session))
          (make-directory (file-name-directory log) t)
          (dolist (id '("local_1" "null" "local_2"))
            (write-region (format "2026 [info] setFocusedSession: sessionId=%s\nother\n" id)
                          nil log t 'quiet))
          (let ((in-front (fate-agents--in-front (fate-agents--mac-front) nil)))
            (should (funcall in-front desktop))
            (should-not (funcall in-front terminal)))
          (setq bundle "com.github.wez.wezterm")
          (let ((in-front (fate-agents--in-front (fate-agents--mac-front) nil)))
            (should (funcall in-front terminal))
            (should-not (funcall in-front desktop)))
          ;; The app shows something else than a session.
          (write-region "setFocusedSession: sessionId=null\n" nil log t 'quiet)
          (should-not (fate-agents--mac-session)))
      (delete-directory home t))))

(ert-deftest fa-test-mac-popup ()
  "On macOS each notification has what is new, once, and quotes it."
  (fa-test--with
   (let ((IS-MAC t) scripts)
     (cl-letf (((symbol-function 'ns-do-applescript) (lambda (s) (push s scripts))))
       (fa-test--run '((0 "waiting" "x") (2 "waiting" "x")))
       (let ((session (car fate-agents--sessions)))
         (setf (fate-agents--name session) "a \"b\" \\ & c"
               (fate-agents--popped session) t)
         (fate-agents--popup 'waiting t)
         (fate-agents--popup 'waiting nil)
         (should (equal scripts '("display notification \"emacs\" with title \"● a \\\"b\\\" \\\\ & c asks you\" sound name \"Glass\"")))
         (should-not (fate-agents--popped session))
         (should (fate-agents--needs-p session)))))))

;;; Sending

(ert-deftest fa-test-choose ()
  "The sessions of the checkout come first, and a new one if it has none."
  (fa-test--with
   (let ((here (make-temp-file "fate-agents" t)) default choices notes groups)
     (unwind-protect
         (cl-letf (((symbol-function 'completing-read)
                    (lambda (_ table &rest args)
                      (setq default (nth 4 args) choices (all-completions "" table))
                      (let ((metadata (completion-metadata "" table nil)))
                        (setq notes (mapcar (completion-metadata-get
                                             metadata 'annotation-function)
                                            choices)
                              groups (mapcar (lambda (choice)
                                               (funcall (completion-metadata-get
                                                         metadata 'group-function)
                                                        choice nil))
                                             choices)))
                      default)))
           (should-not (fate-agents-choose here "New"))
           (should-not choices)
           (make-directory (expand-file-name ".git" here))
           (make-directory (expand-file-name "sub" here))
           (fate-agents--merge (list (fa-test--raw "busy" nil 1)) 0)
           (should-not (fate-agents-choose here "New"))
           (should (equal default "New"))
           (fate-agents--merge
            (list (fa-test--raw "busy" nil 1)
                  `((cwd . ,(expand-file-name "sub" here)) ,@(fa-test--raw "idle" nil 2)))
            2)
           (should (equal (car (fate-agents--key (fate-agents-choose here "New"))) 2))
           (should (equal choices '("Session 2" "Session 1" "New")))
           (should (equal groups '("This checkout" "Other projects" "New")))
           ;; In columns
           (should (equal (mapcar (lambda (note) (and note (substring-no-properties note)))
                                  notes)
                          '("  sub    idle     Unknown" "  emacs  working  Unknown" nil)))
           ;; Two with the same name are told apart.
           (dolist (session fate-agents--sessions)
             (setf (fate-agents--name session) "Same"))
           (should (equal (car (fate-agents--key (fate-agents-choose here "New"))) 2))
           (should (equal choices '("Same <2>" "Same <1>" "New"))))
       (delete-directory here t)))))

(ert-deftest fa-test-send ()
  "The text is pasted where the session is, and can not end the paste itself."
  (let ((text "a\n\e[201~b") (clean "a\n[201~b") kill-ring opened sent)
    (cl-letf (((symbol-function 'kill-new) (lambda (text) (push text kill-ring)))
              ((symbol-function 'fate-agents--open) (lambda (_) (setq opened t)))
              ((symbol-function 'fate-agents--panes) (lambda () fa-test--panes))
              ((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'process-send-string) (lambda (_ text) (push text sent)))
              ((symbol-function 'fate-agents--mac-paste) (lambda (id) (push id sent)))
              ((symbol-function 'fate-agents--wezterm)
               (lambda (&rest args) (push args sent) "")))
      (pcase-dolist (`(,place ,mac ,expected)
                     `(((emacs process) nil ,(concat "\e[200~" clean "\e[201~"))
                       ((wezterm "pts2") nil ("send-text" "--pane-id" "6" "--" ,clean))
                       ((desktop "local_1") t "local_1")
                       ((desktop "local_1") nil nil)))
        (let ((IS-MAC mac))
          (setq sent nil opened nil)
          (should (stringp (fate-agents-send (make-fate-agents-session :place place) text)))
          (with-timeout (2) (while (not opened) (sit-for 0.01)))
          (should opened)
          (should (equal (car sent) expected))
          (should (equal (car kill-ring) clean))))
      ;; Not into a question, and not nowhere.
      (setq sent nil opened nil)
      (should-error (fate-agents-send (make-fate-agents-session
                                       :place '(wezterm "pts2") :need "permission prompt")
                                      text)
                    :type 'user-error)
      (should-error (fate-agents-send (make-fate-agents-session) text) :type 'user-error)
      (should-not (or sent opened)))))

;; Only that it is what it should be: to run it would press the keys.
(ert-deftest fa-test-mac-paste ()
  "The script asks if the application in front is Claude, and not if true is."
  (skip-unless (executable-find "osadecompile"))
  (let ((file (make-temp-file "fate-agents" nil ".scpt")) command)
    (unwind-protect
        (cl-letf (((symbol-function 'fate-agents--mac-front)
                   (lambda () '("com.anthropic.claudefordesktop" . "local_1")))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (kill-buffer (plist-get args :buffer))
                     (setq command (plist-get args :command)))))
          (fate-agents--mac-paste "local_1")
          (should (eql 0 (apply #'call-process "osacompile" nil nil nil "-o" file
                                (cdr command))))
          (should-not (string-search "(true is not"
                                     (shell-command-to-string
                                      (concat "osadecompile " file)))))
      (delete-file file))))

;;; test-fate-agents.el ends here
