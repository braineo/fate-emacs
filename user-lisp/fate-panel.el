;;; fate-panel.el --- Places in files, in a side panel -*- lexical-binding: t; -*-

;;; Commentary:

;; What `fate/rg' and the list of references have in common: a panel of
;; lines grouped by file, to move through, preview, open, fold and dismiss.
;;
;; A mode for a panel derives from `fate-panel-mode', sets
;; `fate-panel-header-function' and `fate-panel--dir', and fills
;; `fate-panel--results'; `fate/panel--render' draws them.  All of that is
;; local to the buffer of the panel, so that several can be open at once:
;; the functions here are to be called with that buffer current.
;;
;; A match can carry a replacement, which is shown beside the old text.
;; Tests: .github/test-fate-rg.el

;;; Code:

(require 'cl-lib)
(require 'hl-line)
(require 'outline)
(require 'pulse)
(require 'seq)
(require 'subr-x)
(require 'text-property-search)

(declare-function nerd-icons-icon-for-file "nerd-icons")

(defgroup fate-panel nil
  "Places in files, in a side panel."
  :group 'matching)

;; Faces inherit from the theme, so the panel follows it without config.
(defface fate-panel-file '((t :inherit font-lock-function-name-face :weight bold))
  "File names in the results.")

(defface fate-panel-dir '((t :inherit shadow :height 0.9))
  "Directory next to a file name.")

(defface fate-panel-count '((t :inherit shadow :height 0.9))
  "Number of matches in a file.")

(defface fate-panel-chevron '((t :inherit shadow))
  "Fold indicator of a file.")

(defface fate-panel-line-number '((t :inherit line-number))
  "Line numbers in the results.")

(defface fate-panel-match '((t :inherit lazy-highlight))
  "Matched text.")

(defface fate-panel-removed
  '((t :inherit diff-removed :strike-through t))
  "Matched text that will be replaced.")

(defface fate-panel-added '((t :inherit diff-added))
  "Replacement text preview.")

(defvar-local fate-panel-header-function #'ignore
  "Called without arguments to set the header line after the panel is drawn.")

(defvar-local fate-panel--dir nil
  "The directory that files are shown relative to.")

(defvar-local fate-panel--results nil
  "List of (FILE . MATCHES), each match being (FILE LINE TEXT SPANS).
TEXT is the matched line(s) starting at LINE as stored on disk (CRLF kept,
trailing newline included), SPANS a list of (BEG END REPLACEMENT) in
characters relative to TEXT.")

(defvar-local fate-panel--context nil
  "Hash table FILE -> context lines, each (FILE LINE TEXT nil), display only.")

(defvar-local fate-panel--dismissed nil
  "Files and (FILE . TEXT) lines left out of the results.")

(defvar-local fate-panel--match-overlays nil)

;; Not local: all panels preview in the same window.
(defvar fate-panel--preview-buffer nil
  "Buffer opened only to preview a match, killed when no longer previewed.")

;;; Text helpers

(defun fate/panel--splice (text spans fn)
  "Return TEXT with each span replaced by (FN MATCHED REPLACEMENT)."
  (let ((pos 0) out)
    (pcase-dolist (`(,beg ,end ,new) spans)
      (push (substring text pos beg) out)
      (push (funcall fn (substring text beg end) new) out)
      (setq pos end))
    (push (substring text pos) out)
    (apply #'concat (nreverse out))))

(defun fate/panel--for-buffer (text spans)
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

(defun fate/panel--preview (text spans)
  "One-line label for TEXT with the replacement previewed."
  (truncate-string-to-width
   (string-replace
    "\n" "⏎"
    (string-trim
     (string-replace
      "\r" ""
      (fate/panel--splice
       text spans
       (lambda (old new)
         (if new
             (concat (propertize old 'face 'fate-panel-removed)
                     (propertize new 'face 'fate-panel-added))
           (propertize old 'face 'fate-panel-match)))))
     "[ \t]+" "\n+"))
   300 nil nil "…"))

;;; Drawing

(defun fate/panel--item ()
  "The match (a list) or file (a string) on the current line."
  (get-text-property (line-beginning-position) 'fate-panel-item))

(defun fate/panel--icon (file)
  "A nerd-icons file icon for FILE when nerd-icons is installed."
  (if (require 'nerd-icons nil t)
      (concat (nerd-icons-icon-for-file file) " ")
    ""))

(defun fate/panel--insert-group (group)
  ;; ▾ icon name  dir                    3
  ;;      12  matched line
  (pcase-let* ((`(,file . ,matches) group)
               (rows (sort (append matches (and fate-panel--context
                                                 (gethash file fate-panel--context)))
                           :key #'cadr))
               (name (file-name-nondirectory file))
               (dir (directory-file-name
                     (file-relative-name (file-name-directory file) fate-panel--dir)))
               (count (number-to-string (length matches)))
               (width (length (number-to-string (apply #'max (mapcar #'cadr rows))))))
    (insert (propertize
             (concat (propertize "▾" 'face 'fate-panel-chevron) " "
                     (fate/panel--icon name)
                     (propertize name 'face 'fate-panel-file)
                     (unless (equal dir ".") (concat "  " (propertize dir 'face 'fate-panel-dir)))
                     (propertize " " 'display `(space :align-to (- right ,(1+ (length count)))))
                     (propertize count 'face 'fate-panel-count))
             'fate-panel-item file)
            ;; A taller file line puts a little air between files.
            (if (bobp) "\n" (propertize "\n" 'line-height 1.6)))
    (dolist (m rows)
      (let ((num (format (format "    %%%dd  " width) (nth 1 m))))
        (insert (propertize
                 (concat (propertize num 'face 'fate-panel-line-number)
                         (if (nth 4 m)
                             (propertize (fate/panel--preview (nth 2 m) nil) 'face 'shadow)
                           (fate/panel--preview (nth 2 m) (nth 3 m))))
                 ;; Context lines open like matches but aren't results.
                 (if (nth 4 m) 'fate-panel-context 'fate-panel-item) m
                 ;; Wrapped lines continue under the text, not the number.
                 'wrap-prefix (make-string (length num) ?\s))
                "\n")))))

(defun fate/panel--add-group (group)
  "Append GROUP, (FILE . MATCHES), to the results and to the panel."
  (setq fate-panel--results (nconc fate-panel--results (list group)))
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-max))
      (fate/panel--insert-group group))))

(defun fate/panel--render ()
  "Redraw the panel from `fate-panel--results', keeping your place."
  (let* ((inhibit-read-only t)
         (win (get-buffer-window))
         (pt (if win (window-point win) (point)))
         ;; At the top you haven't moved yet: stay at the top.
         (item (and (> pt (point-min)) (get-text-property pt 'fate-panel-item)))
         (line (line-number-at-pos pt)))
    (erase-buffer)
    (mapc #'fate/panel--insert-group fate-panel--results)
    (goto-char (point-min))
    (if-let* ((m (and item (text-property-search-forward 'fate-panel-item item #'equal t))))
        (goto-char (prop-match-beginning m))
      (forward-line (1- line)))
    (dolist (w (get-buffer-window-list nil nil t))
      (set-window-point w (point))))
  (funcall fate-panel-header-function))

(defun fate/panel--sort ()
  "Sort the files of the panel by path."
  (let ((sorted (sort fate-panel--results :key #'car :lessp #'string-version-lessp)))
    (unless (equal (mapcar #'car sorted) (mapcar #'car fate-panel--results))
      (setq fate-panel--results sorted)
      (fate/panel--render))))

(defun fate/panel--count ()
  "The number of matches in this panel."
  (apply #'+ (mapcar (lambda (f) (length (cdr f))) fate-panel--results)))

(defun fate/panel--highlight-matches ()
  "Keep match colors visible on the highlighted current line.
`hl-line' is an overlay and overlays beat text faces, so copy the match
faces of this one line into overlays drawn above it."
  (mapc #'delete-overlay fate-panel--match-overlays)
  (setq fate-panel--match-overlays nil)
  (let ((pos (line-beginning-position))
        (end (line-end-position)))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'face nil end))
            (face (get-text-property pos 'face)))
        (when (memq face '(fate-panel-match fate-panel-removed fate-panel-added))
          (let ((ov (make-overlay pos next)))
            (overlay-put ov 'face face)
            (overlay-put ov 'priority (1+ hl-line-overlay-priority))
            (push ov fate-panel--match-overlays)))
        (setq pos next)))))

;;; Commands

(defun fate/panel--goto-match (match)
  "Show MATCH in the main window, return that window."
  (pcase-let* ((`(,file ,line ,text ,spans) match)
               (win (get-mru-window nil nil t))
               (buf (or (find-buffer-visiting file)
                        (let ((new (find-file-noselect file)))
                          (unless (eq new fate-panel--preview-buffer)
                            (fate/panel--drop-preview)
                            (setq fate-panel--preview-buffer new))
                          new))))
    (set-window-buffer win buf)
    (with-selected-window win
      (widen)
      (goto-char (point-min))
      (forward-line (1- line))
      (if spans
          (forward-char (car (car (nth 1 (fate/panel--for-buffer text spans)))))
        (back-to-indentation))
      (recenter)
      (pulse-momentary-highlight-one-line))
    win))

(defun fate/panel--drop-preview ()
  "Kill the buffer opened only for previewing, unless it was edited."
  (when (and (buffer-live-p fate-panel--preview-buffer)
             (not (buffer-modified-p fate-panel--preview-buffer)))
    (kill-buffer fate-panel--preview-buffer))
  (setq fate-panel--preview-buffer nil))

(defun fate/panel-toggle ()
  "Fold or unfold the file at point."
  (interactive)
  (outline-back-to-heading t)
  (outline-toggle-children)
  (let ((inhibit-read-only t))
    (put-text-property (point) (1+ (point)) 'display
                       (if (outline-invisible-p (line-end-position)) "▸" "▾"))))

(defun fate/panel--line ()
  "The match or context line at point, nil on a file line."
  (or (get-text-property (line-beginning-position) 'fate-panel-context)
      (and (consp (fate/panel--item)) (fate/panel--item))))

(defun fate/panel-preview ()
  "Show the match at point in the other window, stay in the panel."
  (interactive)
  (if-let* ((m (fate/panel--line)))
      (fate/panel--goto-match m)
    (fate/panel-toggle)))

(defun fate/panel-open ()
  "Open the match at point and go there."
  (interactive)
  (if (not (fate/panel--line))
      (fate/panel-toggle)
    (let ((win (fate/panel--goto-match (fate/panel--line))))
      (when (eq (window-buffer win) fate-panel--preview-buffer)
        (setq fate-panel--preview-buffer nil)) ; opened for real now
      (select-window win))))

(defun fate/panel-next (&optional n)
  "Move to the Nth next visible match line (previous when N is negative)."
  (interactive "p")
  (let ((step (if (< (or n 1) 0) -1 1)))
    (dotimes (_ (abs (or n 1)))
      (let ((start (point)) found)
        (while (and (not found) (zerop (forward-line step)) (not (eobp)))
          (setq found (and (consp (fate/panel--item)) (not (invisible-p (point))))))
        (unless found (goto-char start))))))

(defun fate/panel-previous (&optional n)
  "Move to the Nth previous visible match line."
  (interactive "p")
  (fate/panel-next (- (or n 1))))

(defun fate/panel--dismissed-p (m)
  "Whether the match M was dismissed from this panel."
  (or (member (car m) fate-panel--dismissed)
      (member (cons (car m) (nth 2 m)) fate-panel--dismissed)))

(defun fate/panel-dismiss ()
  "Leave the file or line at point out of the results (and of what acts on them).
What fills the panel again is to ask `fate/panel--dismissed-p'."
  (interactive)
  (let ((item (fate/panel--item)))
    (cond ((consp item) (push (cons (car item) (nth 2 item)) fate-panel--dismissed))
          ((stringp item) (push item fate-panel--dismissed))
          (t (user-error "No result at point")))
    (setq fate-panel--results
          (seq-filter #'cdr (mapcar (lambda (f)
                                      (cons (car f) (seq-remove #'fate/panel--dismissed-p
                                                                (cdr f))))
                                    (seq-remove (lambda (f) (member (car f) fate-panel--dismissed))
                                                fate-panel--results))))
    (fate/panel--render)))

(defun fate/panel-close ()
  "Close the panel."
  (interactive)
  (fate/panel--drop-preview)
  (when-let* ((win (get-buffer-window)))
    (delete-window win)))

;;; Mode

(defvar-keymap fate-panel-mode-map
  "SPC" #'fate/panel-preview
  "RET" #'fate/panel-open
  "TAB" #'fate/panel-toggle
  "n" #'fate/panel-next
  "p" #'fate/panel-previous
  "k" #'fate/panel-dismiss
  "q" #'fate/panel-close)

(define-derived-mode fate-panel-mode special-mode "fate-panel"
  "Places in files, grouped by file.  Modes that fill a panel derive from it."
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
              outline-level (lambda () 1))
  (outline-minor-mode 1)
  ;; Folded files show ▸ instead of outline's "...".
  (remove-from-invisibility-spec '(outline . t))
  (add-to-invisibility-spec 'outline)
  (hl-line-mode 1)
  (add-hook 'post-command-hook #'fate/panel--highlight-matches nil t))

(provide 'fate-panel)
;;; fate-panel.el ends here
