;;; fate-path-bar.el --- Where one is, at the top of a window -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; `global-fate-path-bar-mode' gives each window with a file or a directory a
;; bar at its top that says where one is: from the project down to the file,
;; and in it down to the function or heading point is in.  It stays while the
;; text scrolls below it.
;;
;; What is in the file comes from the breadcrumb of lsp-bridge where there is
;; one, else from the headings of Org and Markdown or from the mode.  A click
;; on a directory lists the files in it, to visit one.  A buffer
;; with a header line of its own keeps that.  The mode line, with the path
;; gone from it, has room for how the buffer stands.

;;; Code:

(require 'seq)
(require 'subr-x)

(defvar doom-modeline-buffer-file-name-style)
(declare-function doom-modeline-update-buffer-file-name "doom-modeline-segments")
(declare-function lsp-bridge-breadcrumb--header-line "lsp-bridge-breadcrumb")
(declare-function org-get-outline-path "org")
(declare-function org-before-first-heading-p "org")
(declare-function project-root "project")

(defconst fate-path-bar--format '(:eval (fate-path-bar--string))
  "What the bar is in `header-line-format'.")

;; What `lsp-bridge-breadcrumb-mode' puts into `header-line-format'.
(defconst fate-path-bar--breadcrumb-format '(:eval (lsp-bridge-breadcrumb--header-line)))

(defconst fate-path-bar--separator (propertize " › " 'face 'shadow))

(defvar-local fate-path-bar--path nil
  "The file the bar is of, the directories on the way to it and its name.")

(defvar-local fate-path-bar--trail nil
  "Names of what point is in, from outside to inside.")

(defvar-local fate-path-bar--breadcrumb nil
  "Whether the breadcrumb of lsp-bridge would be in the header line.")

(defvar-local fate-path-bar--trail-at nil
  "Where and of what state of the buffer `fate-path-bar--trail' is.")

(defvar fate-path-bar--timer nil)

(defun fate-path-bar--file ()
  "Return the file or directory of this buffer."
  (or buffer-file-name
      (and (derived-mode-p 'dired-mode) (expand-file-name default-directory))))

(defun fate-path-bar--markdown-headings ()
  "Return the Markdown headings point is under, from outside to inside."
  (save-excursion
    (let ((level 7) headings)
      (end-of-line)
      (while (and (> level 1)
                  (re-search-backward "^\\(#\\{1,6\\}\\)[ \t]+\\(.*?\\)[ \t#]*$" nil t))
        (let ((this (length (match-string 1)))
              (heading (match-string-no-properties 2)))
          (when (and (< this level)
                     ;; Not a comment in a block of code.
                     (zerop (% (count-matches "^[ \t]*```" (point-min) (point)) 2)))
            (push heading headings)
            (setq level this))))
      headings)))

(defun fate-path-bar--trail ()
  "Return the names of what point is in, from outside to inside."
  (ignore-errors
    (save-match-data
      (cond ((derived-mode-p 'org-mode)
             (unless (org-before-first-heading-p)
               (mapcar #'substring-no-properties (org-get-outline-path t))))
            ((derived-mode-p 'markdown-mode 'markdown-ts-mode)
             (fate-path-bar--markdown-headings))
            ((derived-mode-p 'prog-mode)
             (and-let* ((name (add-log-current-defun)))
               (list (substring-no-properties name))))))))

(defun fate-path-bar--breadcrumb-p ()
  "Return non-nil if what point is in comes from lsp-bridge."
  (and fate-path-bar--breadcrumb (bound-and-true-p lsp-bridge-breadcrumb-mode)))

(defun fate-path-bar--breadcrumb-parts ()
  "Return the names in the breadcrumb of lsp-bridge, from outside to inside.
Each is still a button that goes there."
  (let ((parts (split-string (or (lsp-bridge-breadcrumb--header-line) "") "\u200b")))
    ;; Before the first name is no more than a separator, or a sign that
    ;; some are left out already.
    (append (and (cdr parts) (string-search "…" (car parts)) '("…"))
            (mapcar (lambda (part)
                      (string-trim part nil "[ ›]+"))
                    (cdr parts)))))

(defun fate-path-bar--update ()
  "Find out anew what point is in, if it moved."
  (when (and (bound-and-true-p fate-path-bar-mode)
             (not (fate-path-bar--breadcrumb-p)))
    (let ((at (list (pos-bol) (buffer-chars-modified-tick))))
      (unless (equal at fate-path-bar--trail-at)
        (setq fate-path-bar--trail-at at)
        (let ((trail (fate-path-bar--trail)))
          (unless (equal trail fate-path-bar--trail)
            (setq fate-path-bar--trail trail)
            (force-mode-line-update)))))))

(defun fate-path-bar-find-file (event)
  "Visit a file from the directory in the bar that EVENT clicked on."
  (interactive "e")
  (pcase-let* ((start (event-start event))
               (`(,string . ,at) (posn-string start)))
    (when-let* ((directory (and string (get-text-property at 'fate-path-bar-directory string))))
      (select-window (posn-window start))
      (let ((default-directory directory)
            ;; A click would have the dialog of the system ask.
            (use-file-dialog nil))
        (call-interactively #'find-file)))))

(defvar-keymap fate-path-bar-directory-map
  :doc "Keymap of a directory in the bar."
  "<header-line> <mouse-1>" #'fate-path-bar-find-file)

(defun fate-path-bar--make-buttons (names file)
  "Return NAMES of the directories down to FILE as buttons."
  (let ((directory file))
    (nreverse
     (mapcar (lambda (name)
               (setq directory (file-name-directory (directory-file-name directory)))
               (propertize name
                           'fate-path-bar-directory directory
                           'mouse-face 'highlight
                           'help-echo (concat (abbreviate-file-name directory)
                                              "\nmouse-1: List files")
                           'local-map fate-path-bar-directory-map))
             (reverse names)))))

(defun fate-path-bar--make-path (file)
  "Return FILE, the directories to it from its project on, and its name."
  (let* ((root (and-let* (((not (file-remote-p file)))
                          (project (project-current)))
                 (expand-file-name (project-root project))))
         (path (if (and root (string-prefix-p root file))
                   (file-relative-name file (file-name-parent-directory root))
                 (abbreviate-file-name file)))
         (parts (or (split-string path "/" t) '("/"))))
    (list file
          (fate-path-bar--make-buttons (butlast parts) file)
          (propertize (car (last parts)) 'help-echo (abbreviate-file-name file)))))

(defun fate-path-bar--directories (directories width)
  "Return DIRECTORIES for display in at most WIDTH columns.
Those in the middle give way first: the project and what is next to the
file say most.  In the end the project does, and then all."
  (let* ((columns (lambda (parts)
                    (apply #'+ (mapcar (lambda (part) (+ 3 (string-width part))) parts))))
         (shown (if (<= (funcall columns directories) width)
                    directories
                  (let ((head (list (car directories) "…"))
                        (tail (cddr directories)))
                    (while (and tail (> (funcall columns (append head tail)) width))
                      (pop tail))
                    (unless tail
                      (setq head (list "…")
                            tail (last directories)))
                    (append head tail)))))
    (if (> (funcall columns shown) width)
        ""
      (mapconcat (lambda (part)
                   (concat (propertize part 'face 'shadow) fate-path-bar--separator))
                 shown ""))))

(defun fate-path-bar--names (names width)
  "Return NAMES of what point is in for display in at most WIDTH columns.
Those outside give way first, and in the end the innermost is cut."
  (let* ((columns (lambda (names)
                    (apply #'+ (mapcar (lambda (name) (+ 3 (string-width name))) names))))
         (shown names))
    (while (and (cdr shown) (> (funcall columns shown) width))
      ;; The first one left out makes room for a sign that it is.
      (setq shown (if (equal (car shown) "…")
                      (if (cddr shown) (cons "…" (cddr shown)) (cdr shown))
                    (cons "…" (cdr shown)))))
    (when (> (funcall columns shown) width)
      (setq shown (and (> width 6)
                       (list (truncate-string-to-width (car (last shown)) (- width 3)
                                                       nil nil "…")))))
    (mapconcat (lambda (name) (concat fate-path-bar--separator name)) shown "")))

(defun fate-path-bar--string ()
  "Return the bar of the selected window.
Where that is too narrow for all, directories give way first, then the
names of what is around the innermost thing point is in."
  (let ((file (fate-path-bar--file)))
    (unless (equal (car fate-path-bar--path) file)
      (setq fate-path-bar--path (fate-path-bar--make-path file)))
    (pcase-let* ((`(,_ ,directories ,name) fate-path-bar--path)
                 (width (- (window-width) (string-width name) 1))
                 (names (fate-path-bar--names (if (fate-path-bar--breadcrumb-p)
                                                  (fate-path-bar--breadcrumb-parts)
                                                fate-path-bar--trail)
                                              width)))
      (concat (propertize " " 'display '(space :align-to 0))
              ;; A header line treats % as a format character.
              (string-replace "%" "%%"
                              (concat (fate-path-bar--directories
                                       directories (- width (string-width names)))
                                      name names))))))

(defun fate-path-bar--take-breadcrumb ()
  "Show the breadcrumb of lsp-bridge as a part of the bar, not after it."
  (when (and (bound-and-true-p fate-path-bar-mode) (consp header-line-format)
             (member fate-path-bar--breadcrumb-format header-line-format))
    (setq fate-path-bar--breadcrumb t
          header-line-format (list fate-path-bar--format))))

;;;###autoload
(define-minor-mode fate-path-bar-mode
  "Show at the top of the window where one is."
  :lighter nil
  (if fate-path-bar-mode
      (progn
        (fate-path-bar--take-breadcrumb)
        (setq header-line-format (list fate-path-bar--format))
        (setq-local doom-modeline-buffer-file-name-style 'file-name)
        (unless fate-path-bar--timer
          (setq fate-path-bar--timer
                (run-with-idle-timer 0.2 t #'fate-path-bar--update))))
    (setq header-line-format (and (fate-path-bar--breadcrumb-p)
                                  (list fate-path-bar--breadcrumb-format))
          fate-path-bar--breadcrumb nil)
    (kill-local-variable 'doom-modeline-buffer-file-name-style))
  (when (fboundp 'doom-modeline-update-buffer-file-name)
    (doom-modeline-update-buffer-file-name)))

(defun fate-path-bar--turn-on ()
  "Turn the bar on if this buffer has a place and no header line yet."
  (when-let* (;; The breadcrumb may have come first.
              ((or (not header-line-format)
                   (equal header-line-format (list fate-path-bar--breadcrumb-format))))
              (file (fate-path-bar--file))
              ;; Messages of commits and reviews are no place to be.
              ((not (string-match-p "/\\.git/" file))))
    (fate-path-bar-mode)))

;;;###autoload
(define-globalized-minor-mode global-fate-path-bar-mode
  fate-path-bar-mode fate-path-bar--turn-on
  :group 'convenience
  (if global-fate-path-bar-mode
      (add-hook 'lsp-bridge-breadcrumb-mode-hook #'fate-path-bar--take-breadcrumb)
    (remove-hook 'lsp-bridge-breadcrumb-mode-hook #'fate-path-bar--take-breadcrumb)))

(provide 'fate-path-bar)
;;; fate-path-bar.el ends here
