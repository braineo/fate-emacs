;;; fate-rg.el --- VSCode-like project search & replace panel -*- lexical-binding: t; -*-

;;; Commentary:

;; `fate/rg' opens a side panel that works like VSCode's search view.
;;
;; - rg runs with --json (no shell), so every match comes back with its
;;   replacement already expanded by rg itself: capture groups use rg syntax,
;;   $1, ${1}x, ${name}, $$ for a literal $.  An empty replacement deletes.
;; - Results stream into a plain buffer file by file, the replacement is
;;   previewed inline (old text struck through, new text next to it).
;; - n / p move between matches, SPC previews one in the other window, RET
;;   opens it, TAB folds a file (outline-minor-mode).
;; - `k' dismisses a file or line from the results, like VSCode's X: it is
;;   left out of replace-all until the search term or options change.
;; - `d' / `D' preview the change as a diff (Emacs 31
;;   `multi-file-diff-no-select'); drop hunks with M-k, apply with C-c RET a.
;; - `a' / `A' replace directly; lines changed since the search are skipped.
;; - `<' / `>' show context lines before / after each match (rg -B / -A).
;; - Results refresh on `g' and whenever a file under the search dir is saved.
;; - Like VSCode, results stop at `fate-rg-max-results'.
;;
;; Files keep their encoding and line endings: CRLF, mixed endings, UTF-8 BOM,
;; UTF-16 and legacy encodings such as GBK are edited through Emacs' own
;; decoding of the file, so what is written back is what Emacs would save.
;;
;; The panel itself is fate-panel.el, which the list of references
;; (fate-refs.el) shares; both can be open together.
;;
;; `?' in the panel opens a transient with all options, their state and actions.
;; Tests: .github/test-fate-rg.el

;;; Code:

(require 'fate-panel)
(require 'project)
(require 'transient)
(require 'diff-mode)
(require 'misearch)                     ; `multi-file-diff-no-select'

(defvar diff--coding-system-for-buffer)

(defgroup fate-rg nil
  "VSCode-like search & replace panel."
  :group 'matching)

(defcustom fate-rg-max-results 20000
  "Stop collecting results after this many matching lines."
  :type 'natnum)

(defface fate-rg-toggle-on '((t :inherit (highlight bold)))
  "An option that is on, in the header.")

(defface fate-rg-toggle-off '((t :inherit shadow))
  "An option that is off, in the header.")

(defvar fate-rg-buffer "*fate-rg*")

(defvar fate-rg--keyword nil)
(defvar fate-rg--replace nil
  "Replacement string, nil when not replacing.  \"\" deletes the matches.")
(defvar fate-rg--dir nil)
(defvar fate-rg--case nil)
(defvar fate-rg--word nil)
(defvar fate-rg--regexp nil)
(defvar fate-rg--include nil)
(defvar fate-rg--exclude nil)
(defvar fate-rg--before nil "Context lines shown before each match, nil for none.")
(defvar fate-rg--after nil "Context lines shown after each match, nil for none.")
(defvar fate-rg--proc nil)
(defvar fate-rg--replacing nil
  "Non-nil while replacing, so our own saves don't trigger a refresh.")
(defvar fate-rg--status nil
  "Shown instead of the hit count: \"searching...\" or an rg error.")

;;; Search

(defun fate/rg--globs (patterns prefix)
  (mapcar (lambda (p) (concat "--glob=" prefix p))
          (split-string (or patterns "") "," t "[ \t]+")))

(defun fate/rg--args ()
  "The rg command line, as a list: no shell, no quoting."
  (append
   (list "rg" "--json" "--crlf"
         (if fate-rg--case "--case-sensitive" "--ignore-case"))
   ;; Multiline makes rg read whole files, only pay for it when needed.
   (when (string-match-p "\n\\|\\\\n" fate-rg--keyword) '("--multiline"))
   (unless fate-rg--regexp '("--fixed-strings"))
   (when fate-rg--word '("--word-regexp"))
   (fate/rg--globs fate-rg--include "")
   (fate/rg--globs fate-rg--exclude "!")
   (when fate-rg--before (list (format "--before-context=%d" fate-rg--before)))
   (when fate-rg--after (list (format "--after-context=%d" fate-rg--after)))
   (when fate-rg--replace (list (concat "--replace=" fate-rg--replace)))
   (list (concat "--regexp=" fate-rg--keyword)
         "--" (file-local-name fate-rg--dir))))

(defun fate/rg--file-coding (file)
  "The coding system Emacs uses (or would use) for FILE."
  (if-let* ((buf (find-buffer-visiting file)))
      (buffer-local-value 'buffer-file-coding-system buf)
    (with-temp-buffer
      (insert-file-contents file)
      last-coding-system-used)))

(defun fate/rg--parse (line cache)
  "Return (FILE LINE TEXT SPANS) for an rg --json match LINE, else nil.
A context line gives (FILE LINE TEXT nil context).
CACHE is a hash table for per-file values."
  (let ((json (ignore-errors
                (json-parse-string line :object-type 'alist :array-type 'list
                                   :null-object nil :false-object nil))))
    (when-let* ((type (car (member (alist-get 'type json) '("match" "context")))))
      (let-alist (alist-get 'data json)
        (when .path.text
          (let* ((file (with-memoization (gethash .path.text cache)
                         (concat (file-remote-p fate-rg--dir)
                                 (expand-file-name .path.text fate-rg--dir))))
                 (m (if .lines.text
                        (fate/rg--parse-text file .line_number .lines.text .submatches)
                      ;; Not valid UTF-8 (GBK...): rg sends base64 bytes, decode
                      ;; them the way Emacs decodes the file.
                      (fate/rg--parse-bytes
                       file .line_number (base64-decode-string .lines.bytes) .submatches
                       (with-memoization (gethash (cons 'coding file) cache)
                         (coding-system-change-eol-conversion
                          (fate/rg--file-coding file) 'unix))))))
            (if (equal type "match") m (append m '(context)))))))))

(defun fate/rg--rep (m)
  "Replacement of submatch M as rg sent it, raw bytes if not UTF-8."
  (let ((r (alist-get 'replacement m)))
    (or (alist-get 'text r)
        (and (alist-get 'bytes r) (base64-decode-string (alist-get 'bytes r))))))

(defun fate/rg--parse-text (file line text submatches)
  ;; rg offsets are UTF-8 bytes.  Up to the first non-ASCII char bytes and
  ;; chars agree, which covers most matches without any decoding.
  (let* ((ascii (or (string-match-p "[^[:ascii:]]" text) (length text)))
         bytes
         (char (lambda (b)
                 (if (<= b ascii) b
                   (length (decode-coding-string
                            (substring (or bytes (setq bytes (encode-coding-string text 'utf-8 t)))
                                       0 b)
                            'utf-8-unix t))))))
    (list file line text
          (mapcar (lambda (m)
                    (list (funcall char (alist-get 'start m))
                          (funcall char (alist-get 'end m))
                          (let ((r (fate/rg--rep m)))
                            (if (multibyte-string-p r) r
                              (and r (decode-coding-string r 'utf-8-unix t))))))
                  submatches))))

(defun fate/rg--parse-bytes (file line bytes submatches coding)
  (let ((decode (lambda (b) (decode-coding-string b coding t))))
    (list file line (funcall decode bytes)
          (mapcar (lambda (m)
                    (let ((r (fate/rg--rep m)))
                      (list (length (funcall decode (substring bytes 0 (alist-get 'start m))))
                            (length (funcall decode (substring bytes 0 (alist-get 'end m))))
                            ;; Literal parts of the replacement are UTF-8 text.
                            (cond ((null r) nil)
                                  ((multibyte-string-p r) r)
                                  (t (funcall decode r))))))
                  submatches))))

(defun fate/rg--show ()
  "Display the panel, return its window."
  (let ((buf (get-buffer-create fate-rg-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'fate-rg-mode) (fate-rg-mode)))
    ;; Where it shows up is up to `display-buffer-alist'.
    (or (get-buffer-window buf) (display-buffer buf))))

(defun fate/rg--results ()
  "The results of the search, whatever buffer is current."
  (when-let* ((buf (get-buffer fate-rg-buffer)))
    (buffer-local-value 'fate-panel--results buf)))

(defun fate/rg--search (&optional fresh)
  "Run rg with the search state, results stream into the panel file by file.
FRESH non-nil forgets what was dismissed from the results."
  (when (string-empty-p (or fate-rg--keyword ""))
    (user-error "No search term"))
  (unless (executable-find "rg" t)
    (user-error "ripgrep (rg) is not installed"))
  (when (process-live-p fate-rg--proc)
    (delete-process fate-rg--proc))
  (let* ((win (fate/rg--show))
         (buf (window-buffer win))
         (cache (make-hash-table :test #'equal))
         (restore (with-current-buffer buf (line-number-at-pos (window-point win))))
         (count 0) (group nil) (errors nil) (partial "") (stopped nil)
         (flush (lambda ()
                  (when group
                    (fate/panel--add-group (cons (car group) (nreverse (cdr group))))
                    (setq group nil)))))
    (with-current-buffer buf
      (setq fate-panel--results nil
            fate-panel--context (make-hash-table :test #'equal)
            fate-panel--dir fate-rg--dir)
      (when fresh (setq fate-panel--dismissed nil))
      (let ((inhibit-read-only t)) (erase-buffer))
      (let ((default-directory fate-rg--dir))
        (setq fate-rg--proc
              (make-process
               :name "fate-rg" :command (fate/rg--args)
               :connection-type 'pipe :coding 'utf-8-unix :noquery t :file-handler t
               :filter
               (lambda (p out)
                 ;; Output arrives while any buffer may be current, another
                 ;; panel for one: the results are those of this panel.
                 (when (and (eq p fate-rg--proc) (buffer-live-p buf))
                   (with-current-buffer buf
                     (let ((lines (split-string (concat partial out) "\n")))
                       (setq partial (car (last lines)))
                       ;; Output can still arrive after rg exited, so don't test
                       ;; `process-live-p' here, only whether we stopped it.
                       (dolist (l (butlast lines))
                         (if-let* ((m (and (not stopped) (fate/rg--parse l cache))))
                             (cond
                              ((nth 4 m) (push m (gethash (car m) fate-panel--context)))
                              ((not (fate/panel--dismissed-p m))
                               ;; rg prints each file's matches together.
                               (unless (equal (car m) (car group))
                                 (funcall flush)
                                 (setq group (list (car m))))
                               (setcdr group (cons m (cdr group)))
                               (when (>= (cl-incf count) fate-rg-max-results)
                                 (push (format "stopped at %d results, refine the search" count) errors)
                                 (setq stopped t)
                                 (delete-process p))))
                           (unless (or (string-empty-p l) (string-prefix-p "{" l))
                             (push l errors))))
                       (fate/rg--update-header)))))
               :sentinel
               (lambda (p _)
                 (when (and (eq p fate-rg--proc) (buffer-live-p buf)
                            (memq (process-status p) '(exit signal)))
                   (with-current-buffer buf
                     (funcall flush)
                     ;; rg searches in parallel and prints files in any order.
                     (fate/panel--sort)
                     (setq fate-rg--status (and errors (string-join (nreverse errors) " ")))
                     (unless fate-panel--results
                       (let ((inhibit-read-only t))
                         (insert "\n  " (if fate-rg--status
                                            (propertize fate-rg--status 'face 'error)
                                          (propertize "No results" 'face 'shadow))
                                 "\n")))
                     (fate/rg--update-header)
                     ;; After a refresh, stay where you were unless you moved.
                     (dolist (w (get-buffer-window-list nil nil t))
                       (when (= (window-point w) (point-min))
                         (set-window-point w (save-excursion (goto-char (point-min))
                                                             (forward-line (1- restore))
                                                             (point)))))))))))))
  (setq fate-rg--status "searching...")
  (fate/rg--update-header))

(defun fate/rg--after-save ()
  "Refresh the results when a file under the search directory is saved."
  (when (and (not fate-rg--replacing)
             fate-rg--dir
             buffer-file-name
             (get-buffer-window fate-rg-buffer t)
             (file-in-directory-p buffer-file-name fate-rg--dir))
    (fate/rg--search)))

(add-hook 'after-save-hook #'fate/rg--after-save)

(defun fate/rg--update-header ()
  (when-let* ((buf (get-buffer fate-rg-buffer)))
    (with-current-buffer buf
      ;;  foo → bar   Aa  ab  .*   +*.el            12 results in 3 files  ?
      (let* ((toggle (lambda (on s)
                       (propertize (concat " " s " ") 'face (if on 'fate-rg-toggle-on 'fate-rg-toggle-off))))
             (plural (lambda (n s) (format "%d %s%s" n s (if (= n 1) "" "s"))))
             (left (concat
                    " "
                    (propertize (or fate-rg--keyword "") 'face 'fate-panel-match)
                    (when fate-rg--replace
                      (concat (propertize " → " 'face 'shadow)
                              (if (string-empty-p fate-rg--replace)
                                  (propertize "delete" 'face 'fate-panel-removed)
                                (propertize fate-rg--replace 'face 'fate-panel-added))))
                    "   "
                    (funcall toggle fate-rg--case "Aa")
                    (funcall toggle fate-rg--word "ab")
                    (funcall toggle fate-rg--regexp ".*")
                    (when fate-rg--include
                      (propertize (concat "  +" fate-rg--include) 'face 'shadow))
                    (when fate-rg--exclude
                      (propertize (concat "  −" fate-rg--exclude) 'face 'shadow))
                    (when (or fate-rg--before fate-rg--after)
                      (propertize (format "  ↑%d ↓%d" (or fate-rg--before 0) (or fate-rg--after 0))
                                  'face 'shadow))))
             (right (concat
                     (cond ((equal fate-rg--status "searching...") "searching…")
                           ((and fate-rg--status (not fate-panel--results)) "rg error")
                           (t (concat (funcall plural (fate/panel--count) "result") " in "
                                      (funcall plural (length fate-panel--results) "file")
                                      (and fate-rg--status " (limited)"))))
                     (propertize "  ?" 'face 'shadow) " ")))
        (setq header-line-format
              (list (string-replace "%" "%%" left) ; header-line treats % as a format char
                    (propertize " " 'display `(space :align-to (- right ,(string-width right))))
                    (propertize (string-replace "%" "%%" right) 'face 'shadow)))
        (force-mode-line-update)))))

;;; Replace and preview

(defun fate/rg--apply-here (matches)
  "Apply MATCHES, all from the current buffer's file, bottom-up.
Matches whose text changed since the search are skipped.  Return how
many were applied."
  (let ((done 0))
    (save-excursion
      (save-restriction
        (widen)
        (pcase-dolist (`(,_ ,line ,text ,spans) (reverse matches))
          (pcase-let ((`(,text ,spans) (fate/panel--for-buffer text spans)))
            (goto-char (point-min))
            (when (zerop (forward-line (1- line)))
              (let* ((beg (point))
                     (end (min (point-max) (+ beg (length text)))))
                (when (equal (buffer-substring-no-properties beg end) text)
                  (replace-region-contents
                   beg end (fate/panel--splice text spans (lambda (_ new) new)))
                  (cl-incf done))))))))
    done))

(defun fate/rg--ready ()
  (unless fate-rg--replace
    (user-error "Set a replacement first (r)"))
  (when (process-live-p fate-rg--proc)
    (user-error "Search still running")))

(defun fate/rg--groups-at-point ()
  "Results for the file or line at point, as a list of (FILE . MATCHES)."
  (let ((item (fate/panel--item)))
    (cond ((consp item) (list (list (car item) item)))
          ((stringp item) (list (assoc item fate-panel--results)))
          (t (user-error "No result at point")))))

(defun fate/rg--replace (groups)
  (fate/rg--ready)
  (let ((done 0) (total 0) (fate-rg--replacing t))
    (pcase-dolist (`(,file . ,matches) groups)
      (with-current-buffer (find-file-noselect file)
        (cl-incf done (fate/rg--apply-here matches))
        (cl-incf total (length matches))
        (save-buffer)))
    (message "Replaced %d of %d lines%s" done total
             (if (< done total) ", the rest changed since the search" "")))
  (fate/rg--search))

(defun fate/rg--diff (groups)
  "Show the replacements in GROUPS as a diff, without touching any file."
  (fate/rg--ready)
  (let ((buf (get-buffer-create "*fate-rg-diff*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t)) (erase-buffer))
      (diff-mode)
      (setq buffer-read-only t))
    (pcase-dolist (`(,file . ,matches) groups)
      (let* ((visiting (find-buffer-visiting file))
             (old (if (and visiting (buffer-modified-p visiting)) visiting file)))
        (with-temp-buffer
          (if visiting
              (progn (insert-buffer-substring visiting)
                     (setq buffer-file-coding-system
                           (buffer-local-value 'buffer-file-coding-system visiting)))
            (insert-file-contents file)
            (setq buffer-file-coding-system last-coding-system-used))
          (fate/rg--apply-here matches)
          ;; Write the new side with the file's own encoding and line
          ;; endings, so only the replaced lines show up in the diff.
          (let ((diff--coding-system-for-buffer buffer-file-coding-system))
            (multi-file-diff-no-select old (current-buffer) nil buf file file)))))
    (with-current-buffer buf
      (diff-setup-whitespace)
      (diff-setup-buffer-type)
      (goto-char (point-min)))
    (pop-to-buffer buf)
    (message "M-k drops a hunk, C-c C-a applies one, C-c RET a applies all")))

(defun fate/rg-replace-at-point ()
  "Replace the match at point, or every match in the file at point."
  (interactive)
  (fate/rg--replace (fate/rg--groups-at-point)))

(defun fate/rg-replace-all ()
  "Replace every match in the results."
  (interactive)
  (fate/rg--ready)
  (when (yes-or-no-p (format "Replace %d lines in %d files? "
                             (apply #'+ (mapcar (lambda (f) (length (cdr f))) (fate/rg--results)))
                             (length (fate/rg--results))))
    (fate/rg--replace (fate/rg--results))))

(defun fate/rg-diff-at-point ()
  "Preview the replacement of the match or file at point as a diff."
  (interactive)
  (fate/rg--diff (fate/rg--groups-at-point)))

(defun fate/rg-diff-all ()
  "Preview every replacement as a diff."
  (interactive)
  (fate/rg--diff (fate/rg--results)))

;;; Commands

(defmacro fate/rg--defset (name var prompt &optional toggle)
  `(defun ,name ()
     ,(format "%s and search again." (if toggle (format "Toggle %s" prompt) prompt))
     (interactive)
     (setq ,var ,(pcase toggle
                   ('number `(let ((n (read-number ,(concat prompt ": ") (or ,var 0))))
                               (and (> n 0) n)))
                   ('nil `(let ((s (read-string ,(concat prompt ": ") ,var)))
                            (unless (string-empty-p s) s)))
                   (_ `(not ,var))))
     (fate/rg--search t)))

(fate/rg--defset fate/rg-set-search fate-rg--keyword "Search")
(fate/rg--defset fate/rg-set-include fate-rg--include "Files to include")
(fate/rg--defset fate/rg-set-exclude fate-rg--exclude "Files to exclude")
(fate/rg--defset fate/rg-set-before fate-rg--before "Context lines before" number)
(fate/rg--defset fate/rg-set-after fate-rg--after "Context lines after" number)
(fate/rg--defset fate/rg-toggle-case fate-rg--case "match case" t)
(fate/rg--defset fate/rg-toggle-word fate-rg--word "whole word" t)
(fate/rg--defset fate/rg-toggle-regexp fate-rg--regexp "regexp" t)

(defun fate/rg-set-replace ()
  "Set the replacement and search again.  Empty deletes the matches."
  (interactive)
  (setq fate-rg--replace
        (read-string "Replace with ($1, ${name}; empty deletes): " fate-rg--replace))
  (fate/rg--search))

(defun fate/rg-replace-off ()
  "Stop replacing, show plain search results.  Does nothing when not replacing."
  (interactive)
  (when fate-rg--replace
    (setq fate-rg--replace nil)
    (fate/rg--search)))

(defun fate/rg-refresh ()
  "Run the search again, keeping dismissed results out."
  (interactive)
  (fate/rg--search))

(defun fate/rg--desc (label value)
  (concat label " "
          (cond ((equal value "") (propertize "\"\" (delete matches)" 'face 'transient-value))
                ((stringp value) (propertize value 'face 'transient-value))
                (value (propertize "on" 'face 'transient-value))
                (t (propertize "off" 'face 'transient-inactive-value)))))

;;;###autoload (autoload 'fate/rg-menu "fate-rg" nil t)
(transient-define-prefix fate/rg-menu ()
  "Options, their state and actions of fate-rg."
  :refresh-suffixes t                   ; re-check what is inapt after each key
  [:description
   (lambda () (concat "Search in " (abbreviate-file-name (or fate-rg--dir default-directory))))
   ("s" fate/rg-set-search :transient t
    :description (lambda () (fate/rg--desc "Search " fate-rg--keyword)))
   ("r" fate/rg-set-replace :transient t
    :description (lambda () (fate/rg--desc "Replace" fate-rg--replace)))
   ("R" "Stop replacing" fate/rg-replace-off :transient t
    :inapt-if-not (lambda () fate-rg--replace))]
  [["Options"
    ("c" fate/rg-toggle-case :transient t
     :description (lambda () (fate/rg--desc "Match case" fate-rg--case)))
    ("w" fate/rg-toggle-word :transient t
     :description (lambda () (fate/rg--desc "Whole word" fate-rg--word)))
    ("x" fate/rg-toggle-regexp :transient t
     :description (lambda () (fate/rg--desc "Regexp    " fate-rg--regexp)))]
   ["Files"
    ("i" fate/rg-set-include :transient t
     :description (lambda () (fate/rg--desc "Include" fate-rg--include)))
    ("e" fate/rg-set-exclude :transient t
     :description (lambda () (fate/rg--desc "Exclude" fate-rg--exclude)))
    ("k" "Dismiss at point" fate/panel-dismiss)]
   ["Context"
    ("<" fate/rg-set-before :transient t
     :description (lambda () (fate/rg--desc "Before" (and fate-rg--before (number-to-string fate-rg--before)))))
    (">" fate/rg-set-after :transient t
     :description (lambda () (fate/rg--desc "After " (and fate-rg--after (number-to-string fate-rg--after)))))]]
  [["Preview"
    ("d" "Diff at point" fate/rg-diff-at-point)
    ("D" "Diff all" fate/rg-diff-all)]
   ["Replace"
    ("a" "At point" fate/rg-replace-at-point)
    ("A" "All" fate/rg-replace-all)]
   ["Panel"
    ("g" "Refresh results" fate/rg-refresh)
    ("q" "Close" fate/panel-close)]])

(defvar-keymap fate-rg-mode-map
  "?" #'fate/rg-menu
  "s" #'fate/rg-set-search
  "r" #'fate/rg-set-replace
  "R" #'fate/rg-replace-off
  "i" #'fate/rg-set-include
  "e" #'fate/rg-set-exclude
  "<" #'fate/rg-set-before
  ">" #'fate/rg-set-after
  "c" #'fate/rg-toggle-case
  "w" #'fate/rg-toggle-word
  "x" #'fate/rg-toggle-regexp
  "d" #'fate/rg-diff-at-point
  "D" #'fate/rg-diff-all
  "a" #'fate/rg-replace-at-point
  "A" #'fate/rg-replace-all
  "g" #'fate/rg-refresh)

(define-derived-mode fate-rg-mode fate-panel-mode "fate-rg"
  "VSCode-like search results.  \\[fate/rg-menu] shows every key."
  (setq-local fate-panel-header-function #'fate/rg--update-header
              revert-buffer-function (lambda (&rest _) (fate/rg--search))))

;;;###autoload
(defun fate/rg (keyword &optional dir regexp)
  "Search KEYWORD in DIR (default: project root) in a VSCode-like panel.
REGEXP non-nil switches the panel to regexp mode."
  (interactive
   (list (read-string "Search: "
                      (if (use-region-p)
                          (buffer-substring-no-properties (region-beginning) (region-end))
                        (thing-at-point 'symbol t)))))
  (setq fate-rg--keyword keyword
        fate-rg--dir (expand-file-name
                                (or dir (when-let* ((p (project-current))) (project-root p))
                                    default-directory)))
  (when regexp (setq fate-rg--regexp t))
  (select-window (fate/rg--show))
  (fate/rg--search t))

(provide 'fate-rg)
;;; fate-rg.el ends here
