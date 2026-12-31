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
;; `fate/rg-show-xrefs' shows a list of places it is given, the references
;; of a symbol for one, in a second panel of the same kind: set
;; `xref-show-xrefs-function' to it.  A search and a list of references can
;; be open together; a list has no search options and no replace.
;;
;; `?' in the panel opens a transient with all options, their state and actions.
;; Tests: .github/test-fate-rg.el

;;; Code:

(require 'outline)
(require 'hl-line)
(require 'project)
(require 'transient)
(require 'diff-mode)
(require 'xref)
(require 'misearch)                     ; `multi-file-diff-no-select'

(defvar diff--coding-system-for-buffer)
(declare-function nerd-icons-icon-for-file "nerd-icons")

(defgroup fate-rg nil
  "VSCode-like search & replace panel."
  :group 'matching)

(defcustom fate-rg-max-results 20000
  "Stop collecting results after this many matching lines."
  :type 'natnum)

;; Faces inherit from the theme, so the panel follows it without config.
(defface fate-rg-file '((t :inherit font-lock-function-name-face :weight bold))
  "File names in the results.")

(defface fate-rg-dir '((t :inherit shadow :height 0.9))
  "Directory next to a file name.")

(defface fate-rg-count '((t :inherit shadow :height 0.9))
  "Number of matches in a file.")

(defface fate-rg-chevron '((t :inherit shadow))
  "Fold indicator of a file.")

(defface fate-rg-line-number '((t :inherit line-number))
  "Line numbers in the results.")

(defface fate-rg-match '((t :inherit lazy-highlight))
  "Matched text.")

(defface fate-rg-removed
  '((t :inherit diff-removed :strike-through t))
  "Matched text that will be replaced.")

(defface fate-rg-added '((t :inherit diff-added))
  "Replacement text preview.")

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
(defvar fate-rg--context nil
  "Hash table FILE -> context lines, each (FILE LINE TEXT nil), display only.")
(defvar fate-rg--dismissed nil
  "Files and (FILE . TEXT) lines left out of the results.")
(defvar fate-rg--proc nil)
(defvar fate-rg--preview-buffer nil
  "Buffer opened only to preview a match, killed when no longer previewed.")
(defvar fate-rg--replacing nil
  "Non-nil while replacing, so our own saves don't trigger a refresh.")
(defvar fate-rg--status nil
  "Shown instead of the hit count: \"searching...\" or an rg error.")
(defvar fate-rg--results nil
  "List of (FILE . MATCHES), each match being (FILE LINE TEXT SPANS).
TEXT is the matched line(s) starting at LINE as stored on disk (CRLF kept,
trailing newline included), SPANS a list of (BEG END REPLACEMENT) in
characters relative to TEXT.")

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

(defun fate/rg--dismissed-p (m)
  (or (member (car m) fate-rg--dismissed)
      (member (cons (car m) (nth 2 m)) fate-rg--dismissed)))

(defun fate/rg--show ()
  "Display the panel, return its window."
  (let ((buf (get-buffer-create fate-rg-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'fate-rg-mode) (fate-rg-mode)))
    ;; Where it shows up is up to `display-buffer-alist'.
    (or (get-buffer-window buf) (display-buffer buf))))

(defun fate/rg--search ()
  "Run rg with the panel state, results stream into the panel file by file."
  (when (string-empty-p (or fate-rg--keyword ""))
    (user-error "No search term"))
  (unless (executable-find "rg" t)
    (user-error "ripgrep (rg) is not installed"))
  (when (process-live-p fate-rg--proc)
    (delete-process fate-rg--proc))
  (let* ((win (fate/rg--show))
         (default-directory fate-rg--dir)
         (cache (make-hash-table :test #'equal))
         (restore (with-current-buffer fate-rg-buffer
                    (line-number-at-pos (window-point win))))
         (count 0) (group nil) (errors nil) (partial "") (stopped nil)
         (flush (lambda ()
                  (when group
                    (fate/rg--add-group (cons (car group) (nreverse (cdr group))))
                    (setq group nil)))))
    (setq fate-rg--results nil
          fate-rg--context (make-hash-table :test #'equal))
    (with-current-buffer fate-rg-buffer
      (let ((inhibit-read-only t)) (erase-buffer)))
    (setq fate-rg--proc
          (make-process
           :name "fate-rg" :command (fate/rg--args)
           :connection-type 'pipe :coding 'utf-8-unix :noquery t :file-handler t
           :filter
           (lambda (p out)
             (when (eq p fate-rg--proc)
               (let ((lines (split-string (concat partial out) "\n")))
                 (setq partial (car (last lines)))
                 ;; Output can still arrive after rg exited, so don't test
                 ;; `process-live-p' here, only whether we stopped it.
                 (dolist (l (butlast lines))
                   (if-let* ((m (and (not stopped) (fate/rg--parse l cache))))
                       (cond
                        ((nth 4 m) (push m (gethash (car m) fate-rg--context)))
                        ((not (fate/rg--dismissed-p m))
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
                 (fate/rg--update-header))))
           :sentinel
           (lambda (p _)
             (when (and (eq p fate-rg--proc)
                        (memq (process-status p) '(exit signal)))
               (funcall flush)
               (fate/rg--sort)
               (setq fate-rg--status (and errors (string-join (nreverse errors) " ")))
               (unless fate-rg--results
                 (with-current-buffer fate-rg-buffer
                   (let ((inhibit-read-only t))
                     (insert "\n  " (if fate-rg--status
                                        (propertize fate-rg--status 'face 'error)
                                      (propertize "No results" 'face 'shadow))
                             "\n"))))
               (fate/rg--update-header)
               ;; After a refresh, stay where you were unless you moved.
               (with-current-buffer fate-rg-buffer
                 (dolist (w (get-buffer-window-list nil nil t))
                   (when (= (window-point w) (point-min))
                     (set-window-point w (save-excursion (goto-char (point-min))
                                                         (forward-line (1- restore))
                                                         (point)))))))))))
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

;;; Text helpers

(defun fate/rg--splice (text spans fn)
  "Return TEXT with each span replaced by (FN MATCHED REPLACEMENT)."
  (let ((pos 0) out)
    (pcase-dolist (`(,beg ,end ,new) spans)
      (push (substring text pos beg) out)
      (push (funcall fn (substring text beg end) new) out)
      (setq pos end))
    (push (substring text pos) out)
    (apply #'concat (nreverse out))))

(defun fate/rg--for-buffer (text spans)
  "TEXT and SPANS as they appear in the current buffer.
A buffer decoded with DOS line endings holds \\r\\n as \\n, so drop the
\\r and shift the spans.  Unix buffers (mixed endings) keep the \\r."
  (let ((crs (and (eq (coding-system-eol-type buffer-file-coding-system) 1)
                  (let ((i 0) acc)
                    (while (setq i (string-search "\r\n" text i))
                      (push i acc)
                      (cl-incf i))
                    acc))))
    (if (null crs)
        (list text spans)
      (let ((fix (lambda (o) (- o (cl-count-if (lambda (cr) (< cr o)) crs)))))
        (list (string-replace "\r\n" "\n" text)
              (mapcar (lambda (s) (list (funcall fix (nth 0 s)) (funcall fix (nth 1 s)) (nth 2 s)))
                      spans))))))

(defun fate/rg--preview (text spans)
  "One-line label for TEXT with the replacement previewed."
  (truncate-string-to-width
   (string-replace
    "\n" "⏎"
    (string-trim
     (string-replace
      "\r" ""
      (fate/rg--splice
       text spans
       (lambda (old new)
         (if new
             (concat (propertize old 'face 'fate-rg-removed)
                     (propertize new 'face 'fate-rg-added))
           (propertize old 'face 'fate-rg-match)))))
     "[ \t]+" "\n+"))
   300 nil nil "…"))

;;; Results buffer

(defun fate/rg--item ()
  "The match (a list) or file (a string) on the current line."
  (get-text-property (line-beginning-position) 'fate-rg-item))

(defun fate/rg--icon (file)
  "A nerd-icons file icon for FILE when nerd-icons is installed."
  (if (require 'nerd-icons nil t)
      (concat (nerd-icons-icon-for-file file) " ")
    ""))

(defun fate/rg--insert-group (group)
  ;; ▾ icon name  dir                    3
  ;;      12  matched line
  (pcase-let* ((`(,file . ,matches) group)
               (rows (sort (append matches (and fate-rg--context
                                                 (gethash file fate-rg--context)))
                           :key #'cadr))
               (name (file-name-nondirectory file))
               (dir (directory-file-name
                     (file-relative-name (file-name-directory file) fate-rg--dir)))
               (count (number-to-string (length matches)))
               (width (length (number-to-string (apply #'max (mapcar #'cadr rows))))))
    (insert (propertize
             (concat (propertize "▾" 'face 'fate-rg-chevron) " "
                     (fate/rg--icon name)
                     (propertize name 'face 'fate-rg-file)
                     (unless (equal dir ".") (concat "  " (propertize dir 'face 'fate-rg-dir)))
                     (propertize " " 'display `(space :align-to (- right ,(1+ (length count)))))
                     (propertize count 'face 'fate-rg-count))
             'fate-rg-item file)
            ;; A taller file line puts a little air between files.
            (if (bobp) "\n" (propertize "\n" 'line-height 1.6)))
    (dolist (m rows)
      (let ((num (format (format "    %%%dd  " width) (nth 1 m))))
        (insert (propertize
                 (concat (propertize num 'face 'fate-rg-line-number)
                         (if (nth 4 m)
                             (propertize (fate/rg--preview (nth 2 m) nil) 'face 'shadow)
                           (fate/rg--preview (nth 2 m) (nth 3 m))))
                 ;; Context lines open like matches but aren't results.
                 (if (nth 4 m) 'fate-rg-context 'fate-rg-item) m
                 ;; Wrapped lines continue under the text, not the number.
                 'wrap-prefix (make-string (length num) ?\s))
                "\n")))))

(defun fate/rg--add-group (group)
  "Append GROUP, (FILE . MATCHES), to the results and to the panel."
  (setq fate-rg--results (nconc fate-rg--results (list group)))
  (with-current-buffer fate-rg-buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (fate/rg--insert-group group)))))

(defun fate/rg--render ()
  "Redraw the panel from `fate-rg--results', keeping your place."
  (with-current-buffer fate-rg-buffer
    (let* ((inhibit-read-only t)
           (win (get-buffer-window))
           (pt (if win (window-point win) (point)))
           ;; At the top you haven't moved yet: stay at the top.
           (item (and (> pt (point-min)) (get-text-property pt 'fate-rg-item)))
           (line (line-number-at-pos pt)))
      (erase-buffer)
      (mapc #'fate/rg--insert-group fate-rg--results)
      (goto-char (point-min))
      (if-let* ((m (and item (text-property-search-forward 'fate-rg-item item #'equal t))))
          (goto-char (prop-match-beginning m))
        (forward-line (1- line)))
      (dolist (w (get-buffer-window-list nil nil t))
        (set-window-point w (point)))))
  (fate/rg--update-header))

(defun fate/rg--sort ()
  "Sort the files by path; rg searches in parallel and prints them in any order."
  (let ((sorted (sort fate-rg--results :key #'car :lessp #'string-version-lessp)))
    (unless (equal (mapcar #'car sorted) (mapcar #'car fate-rg--results))
      (setq fate-rg--results sorted)
      (fate/rg--render))))

(defun fate/rg--goto-match (match)
  "Show MATCH in the main window, return that window."
  (pcase-let* ((`(,file ,line ,text ,spans) match)
               (win (get-mru-window nil nil t))
               (buf (or (find-buffer-visiting file)
                        (let ((new (find-file-noselect file)))
                          (unless (eq new fate-rg--preview-buffer)
                            (fate/rg--drop-preview)
                            (setq fate-rg--preview-buffer new))
                          new))))
    (set-window-buffer win buf)
    (with-selected-window win
      (widen)
      (goto-char (point-min))
      (forward-line (1- line))
      (if spans
          (forward-char (car (car (nth 1 (fate/rg--for-buffer text spans)))))
        (back-to-indentation))
      (recenter)
      (pulse-momentary-highlight-one-line))
    win))

(defun fate/rg--drop-preview ()
  "Kill the buffer opened only for previewing, unless it was edited."
  (when (and (buffer-live-p fate-rg--preview-buffer)
             (not (buffer-modified-p fate-rg--preview-buffer)))
    (kill-buffer fate-rg--preview-buffer))
  (setq fate-rg--preview-buffer nil))

(defun fate/rg-toggle ()
  "Fold or unfold the file at point."
  (interactive)
  (outline-back-to-heading t)
  (outline-toggle-children)
  (let ((inhibit-read-only t))
    (put-text-property (point) (1+ (point)) 'display
                       (if (outline-invisible-p (line-end-position)) "▸" "▾"))))

(defun fate/rg--line ()
  "The match or context line at point, nil on a file line."
  (or (get-text-property (line-beginning-position) 'fate-rg-context)
      (and (consp (fate/rg--item)) (fate/rg--item))))

(defun fate/rg-preview ()
  "Show the match at point in the other window, stay in the panel."
  (interactive)
  (if-let* ((m (fate/rg--line)))
      (fate/rg--goto-match m)
    (fate/rg-toggle)))

(defun fate/rg-open ()
  "Open the match at point and go there."
  (interactive)
  (if (not (fate/rg--line))
      (fate/rg-toggle)
    (let ((win (fate/rg--goto-match (fate/rg--line))))
      (when (eq (window-buffer win) fate-rg--preview-buffer)
        (setq fate-rg--preview-buffer nil)) ; opened for real now
      (select-window win))))

(defun fate/rg-next (&optional n)
  "Move to the Nth next visible match line (previous when N is negative)."
  (interactive "p")
  (let ((step (if (< (or n 1) 0) -1 1)))
    (dotimes (_ (abs (or n 1)))
      (let ((start (point)) found)
        (while (and (not found) (zerop (forward-line step)) (not (eobp)))
          (setq found (and (consp (fate/rg--item)) (not (invisible-p (point))))))
        (unless found (goto-char start))))))

(defun fate/rg-previous (&optional n)
  "Move to the Nth previous visible match line."
  (interactive "p")
  (fate/rg-next (- (or n 1))))

(defun fate/rg--count ()
  (apply #'+ (mapcar (lambda (f) (length (cdr f))) fate-rg--results)))

(defun fate/rg--update-header ()
  (when-let* ((buf (get-buffer fate-rg-buffer)))
    (with-current-buffer buf
     (if (derived-mode-p 'fate-rg-refs-mode)
         (fate/rg--refs-header)
      ;;  foo → bar   Aa  ab  .*   +*.el            12 results in 3 files  ?
      (let* ((toggle (lambda (on s)
                       (propertize (concat " " s " ") 'face (if on 'fate-rg-toggle-on 'fate-rg-toggle-off))))
             (plural (lambda (n s) (format "%d %s%s" n s (if (= n 1) "" "s"))))
             (left (concat
                    " "
                    (propertize (or fate-rg--keyword "") 'face 'fate-rg-match)
                    (when fate-rg--replace
                      (concat (propertize " → " 'face 'shadow)
                              (if (string-empty-p fate-rg--replace)
                                  (propertize "delete" 'face 'fate-rg-removed)
                                (propertize fate-rg--replace 'face 'fate-rg-added))))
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
                           ((and fate-rg--status (not fate-rg--results)) "rg error")
                           (t (concat (funcall plural (fate/rg--count) "result") " in "
                                      (funcall plural (length fate-rg--results) "file")
                                      (and fate-rg--status " (limited)"))))
                     (propertize "  ?" 'face 'shadow) " ")))
        (setq header-line-format
              (list (string-replace "%" "%%" left) ; header-line treats % as a format char
                    (propertize " " 'display `(space :align-to (- right ,(string-width right))))
                    (propertize (string-replace "%" "%%" right) 'face 'shadow)))
        (force-mode-line-update))))))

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
          (pcase-let ((`(,text ,spans) (fate/rg--for-buffer text spans)))
            (goto-char (point-min))
            (when (zerop (forward-line (1- line)))
              (let* ((beg (point))
                     (end (min (point-max) (+ beg (length text)))))
                (when (equal (buffer-substring-no-properties beg end) text)
                  (replace-region-contents
                   beg end (fate/rg--splice text spans (lambda (_ new) new)))
                  (cl-incf done))))))))
    done))

(defun fate/rg--ready ()
  (unless fate-rg--replace
    (user-error "Set a replacement first (r)"))
  (when (process-live-p fate-rg--proc)
    (user-error "Search still running")))

(defun fate/rg--groups-at-point ()
  "Results for the file or line at point, as a list of (FILE . MATCHES)."
  (let ((item (fate/rg--item)))
    (cond ((consp item) (list (list (car item) item)))
          ((stringp item) (list (assoc item fate-rg--results)))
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
                             (fate/rg--count) (length fate-rg--results)))
    (fate/rg--replace fate-rg--results)))

(defun fate/rg-diff-at-point ()
  "Preview the replacement of the match or file at point as a diff."
  (interactive)
  (fate/rg--diff (fate/rg--groups-at-point)))

(defun fate/rg-diff-all ()
  "Preview every replacement as a diff."
  (interactive)
  (fate/rg--diff fate-rg--results))

(defun fate/rg-dismiss ()
  "Leave the file or line at point out of the results (and of replace-all).
Dismissals last until the search term or an option changes."
  (interactive)
  (let ((item (fate/rg--item)))
    (cond ((consp item) (push (cons (car item) (nth 2 item)) fate-rg--dismissed))
          ((stringp item) (push item fate-rg--dismissed))
          (t (user-error "No result at point")))
    (setq fate-rg--results
          (seq-filter #'cdr (mapcar (lambda (f)
                                      (cons (car f) (seq-remove #'fate/rg--dismissed-p
                                                                (cdr f))))
                                    (seq-remove (lambda (f) (member (car f) fate-rg--dismissed))
                                                fate-rg--results))))
    (fate/rg--render)))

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
                   (_ `(not ,var)))
           fate-rg--dismissed nil)
     (fate/rg--search)))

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

(defun fate/rg-close ()
  "Close the panel."
  (interactive)
  (fate/rg--drop-preview)
  (when-let* ((win (get-buffer-window fate-rg-buffer)))
    (delete-window win)))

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
    ("k" "Dismiss at point" fate/rg-dismiss)]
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
    ("q" "Close" fate/rg-close)]])

(defvar-keymap fate-rg-mode-map
  "?" #'fate/rg-menu
  "SPC" #'fate/rg-preview
  "RET" #'fate/rg-open
  "TAB" #'fate/rg-toggle
  "n" #'fate/rg-next
  "p" #'fate/rg-previous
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
  "k" #'fate/rg-dismiss
  "d" #'fate/rg-diff-at-point
  "D" #'fate/rg-diff-all
  "a" #'fate/rg-replace-at-point
  "A" #'fate/rg-replace-all
  "g" #'fate/rg-refresh
  "q" #'fate/rg-close)

(define-derived-mode fate-rg-mode special-mode "fate-rg"
  "VSCode-like search results.  \\[fate/rg-menu] shows every key."
  ;; Long lines are cut off; C-x x t (`toggle-truncate-lines') wraps them,
  ;; and wrapped lines continue under the text.
  (setq-local truncate-lines t
              truncate-partial-width-windows nil ; follow `truncate-lines'
              word-wrap t
              global-hl-line-mode nil   ; the local `hl-line-mode' below is enough
              line-spacing 0.15
              cursor-type nil           ; the highlighted line is the cursor
              mode-line-format nil      ; the header line says it all
              fringe-indicator-alist (cons '(continuation nil nil) fringe-indicator-alist)
              outline-regexp "[^ \n]"
              outline-level (lambda () 1)
              revert-buffer-function (lambda (&rest _) (fate/rg--search)))
  (outline-minor-mode 1)
  ;; Folded files show ▸ instead of outline's "...".
  (remove-from-invisibility-spec '(outline . t))
  (add-to-invisibility-spec 'outline)
  (hl-line-mode 1)
  (add-hook 'post-command-hook #'fate/rg--highlight-matches nil t))

(defvar-local fate-rg--match-overlays nil)

(defun fate/rg--highlight-matches ()
  "Keep match colors visible on the highlighted current line.
`hl-line' is an overlay and overlays beat text faces, so copy the match
faces of this one line into overlays drawn above it."
  (mapc #'delete-overlay fate-rg--match-overlays)
  (setq fate-rg--match-overlays nil)
  (let ((pos (line-beginning-position))
        (end (line-end-position)))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'face nil end))
            (face (get-text-property pos 'face)))
        (when (memq face '(fate-rg-match fate-rg-removed fate-rg-added))
          (let ((ov (make-overlay pos next)))
            (overlay-put ov 'face face)
            (overlay-put ov 'priority (1+ hl-line-overlay-priority))
            (push ov fate-rg--match-overlays)))
        (setq pos next)))))

;;; A list of places from elsewhere: references

(defvar fate-rg-refs-buffer "*fate-rg references*")
(defvar-local fate-rg--refs-fetcher nil "Returns the places again, for `g'.")

(defun fate/rg--refs-header ()
  ;;  area                                   5 references in 2 files
  (let ((right (format "%d reference%s in %d file%s "
                       (fate/rg--count) (if (= (fate/rg--count) 1) "" "s")
                       (length fate-rg--results) (if (= (length fate-rg--results) 1) "" "s"))))
    (setq header-line-format
          (list " " (propertize (string-replace "%" "%%" (or fate-rg--keyword "")) 'face 'fate-rg-match)
                (propertize " " 'display `(space :align-to (- right ,(string-width right))))
                (propertize right 'face 'shadow)))
    (force-mode-line-update)))

(defun fate/rg--from-xrefs (xrefs)
  "Return XREFS as results, (FILE . MATCHES), files in the order they come.
The text of each line is read from its buffer or file, so that the place
in the line is right whatever the summary of the xref left out."
  (let (groups)
    (dolist (xref xrefs)
      (let* ((loc (xref-item-location xref))
             (file (expand-file-name (xref-location-group loc)))
             (group (or (assoc file groups) (car (push (list file) groups)))))
        (push (list (xref-file-location-line loc) (or (xref-file-location-column loc) 0)
                    (and (xref-match-item-p xref) (xref-match-length xref)))
              (cdr group))))
    (mapcar
     (lambda (group)
       (let ((file (car group)) (visiting (find-buffer-visiting (car group))))
         (with-temp-buffer
           (if visiting (insert-buffer-substring-no-properties visiting)
             (ignore-errors (insert-file-contents file)))
           (cons file
                 (mapcar
                  (pcase-lambda (`(,line ,col ,len))
                    (goto-char (point-min))
                    (forward-line (1- line))
                    (let* ((text (buffer-substring (point) (min (point-max) (1+ (pos-eol)))))
                           (col (min col (max 0 (1- (length text)))))
                           ;; Without a length, the place is the symbol there.
                           (end (cond (len (min (length text) (+ col len)))
                                      ((eq (string-match "\\(?:\\sw\\|\\s_\\)+" text col) col)
                                       (match-end 0)))))
                      (list file line text (and end (list (list col end nil))))))
                  (sort (cdr group) :key (lambda (m) (list (car m) (cadr m)))))))))
     (nreverse groups))))

(defun fate/rg-refs-refresh ()
  "Ask again for the places of the list."
  (interactive)
  (let ((xrefs (condition-case nil (funcall fate-rg--refs-fetcher)
                 (error (user-error "This list cannot be asked for again")))))
    (setq fate-rg--results (fate/rg--from-xrefs xrefs))
    (fate/rg--render)))

(defun fate/rg-refs-not-here ()
  "Say that the key is for a search, not for a list of places."
  (interactive)
  (user-error "A list of references has no search options; `s' in *fate-rg* searches"))

(defvar-keymap fate-rg-refs-mode-map
  :parent fate-rg-mode-map
  "?" #'describe-mode
  "g" #'fate/rg-refs-refresh)
(dolist (key '("s" "r" "R" "i" "e" "<" ">" "c" "w" "x" "d" "D" "a" "A"))
  (keymap-set fate-rg-refs-mode-map key #'fate/rg-refs-not-here))

(define-derived-mode fate-rg-refs-mode fate-rg-mode "fate-rg-refs"
  "A list of places, the references of a symbol for one, shown like search results.
\\<fate-rg-refs-mode-map>\\[fate/rg-next] and \\[fate/rg-previous] move between them, \\[fate/rg-preview] shows one in the other
window, \\[fate/rg-open] goes there, \\[fate/rg-toggle] folds a file, \\[fate/rg-dismiss] drops a file or a line from
the list, \\[fate/rg-refs-refresh] asks for the list again and \\[fate/rg-close] closes it."
  ;; Its own state, so that a search can stay open beside it: everything
  ;; the panel reads is local here.
  (setq-local fate-rg-buffer (buffer-name)
              fate-rg--results nil fate-rg--context nil fate-rg--dismissed nil
              fate-rg--keyword nil fate-rg--replace nil fate-rg--status nil
              fate-rg--dir default-directory
              revert-buffer-function (lambda (&rest _) (fate/rg-refs-refresh))))

;;;###autoload
(defun fate/rg-show-xrefs (fetcher alist)
  "Show the places FETCHER returns in a panel like the one of `fate/rg'.
A value for `xref-show-xrefs-function'; ALIST is what xref passes."
  (let ((xrefs (funcall fetcher))
        (symbol (thing-at-point 'symbol t))
        (dir (expand-file-name (or (when-let* ((p (project-current))) (project-root p))
                                   default-directory))))
    (if (not (cl-every (lambda (x) (xref-file-location-p (xref-item-location x))) xrefs))
        ;; Places that are not in files: the plain list knows how to show them.
        (xref--show-xref-buffer (lambda () xrefs) alist)
      (with-current-buffer (get-buffer-create fate-rg-refs-buffer)
        (setq default-directory dir)
        (fate-rg-refs-mode)
        (setq fate-rg--keyword symbol
              fate-rg--refs-fetcher fetcher
              fate-rg--results (fate/rg--from-xrefs xrefs))
        (fate/rg--render)
        (goto-char (point-min))
        (fate/rg-next)
        (let ((win (or (get-buffer-window) (display-buffer (current-buffer)))))
          (set-window-point win (point))
          (select-window win))
        (current-buffer)))))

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
                                    default-directory))
        fate-rg--dismissed nil)
  (when regexp (setq fate-rg--regexp t))
  (select-window (fate/rg--show))
  (fate/rg--search))

(provide 'fate-rg)
;;; fate-rg.el ends here
