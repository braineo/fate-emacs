;;; fate-path-bar.el --- Where one is, at the top of a window -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; `global-fate-path-bar-mode' gives each window with a file or a directory a
;; bar at its top that says where one is: from the project down to the file,
;; and in it down to the function or heading point is in.  It stays while the
;; text scrolls below it.
;;
;; What is in the file comes from the breadcrumb of lsp-bridge where there is
;; one, else from the headings of Org and Markdown or from the mode.  A buffer
;; with a header line of its own keeps that.  The mode line, with the path
;; gone from it, has room for how the buffer stands.

;;; Code:

(require 'seq)
(require 'subr-x)

(defvar doom-modeline-buffer-file-name-style)
(declare-function doom-modeline-update-buffer-file-name "doom-modeline-segments")
(declare-function org-get-outline-path "org")
(declare-function org-before-first-heading-p "org")
(declare-function project-root "project")

(defconst fate-path-bar--format '(:eval (fate-path-bar--string))
  "What the bar is in `header-line-format'.")

;; What `lsp-bridge-breadcrumb-mode' puts into `header-line-format'.
(defconst fate-path-bar--breadcrumb '(:eval (lsp-bridge-breadcrumb--header-line)))

(defconst fate-path-bar--separator (propertize " › " 'face 'shadow))

(defvar-local fate-path-bar--path nil
  "The file the bar is of, the directories on the way to it and its name.")

(defvar-local fate-path-bar--trail nil
  "Names of what point is in, from outside to inside.")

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
  "Return non-nil if the breadcrumb of lsp-bridge is in the bar."
  (and (consp header-line-format)
       (member fate-path-bar--breadcrumb header-line-format)))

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
          (butlast parts)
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

(defun fate-path-bar--string ()
  "Return the bar of the selected window.
Where that is too narrow for all, directories give way."
  (let ((file (fate-path-bar--file)))
    (unless (equal (car fate-path-bar--path) file)
      (setq fate-path-bar--path (fate-path-bar--make-path file)))
    (pcase-let* ((`(,_ ,directories ,name) fate-path-bar--path)
                 (breadcrumb (and (fate-path-bar--breadcrumb-p)
                                  (window-parameter
                                   nil 'lsp-bridge-breadcrumb--last-header-line)))
                 (trail (if (fate-path-bar--breadcrumb-p)
                            ""
                          (mapconcat (lambda (part) (concat fate-path-bar--separator part))
                                     fate-path-bar--trail "")))
                 (width (- (window-width) (string-width name) (string-width trail)
                           (string-width (or breadcrumb "")) 1)))
      (concat (propertize " " 'display '(space :align-to 0))
              ;; A header line treats % as a format character.
              (string-replace "%" "%%" (concat (fate-path-bar--directories directories width)
                                               name trail))))))

(defun fate-path-bar--go-first ()
  "Have the path precede the breadcrumb that lsp-bridge put into the bar."
  (when (and (bound-and-true-p fate-path-bar-mode) (consp header-line-format))
    (setq header-line-format
          (cons fate-path-bar--format
                (remove fate-path-bar--format header-line-format)))))

;;;###autoload
(define-minor-mode fate-path-bar-mode
  "Show at the top of the window where one is."
  :lighter nil
  (if fate-path-bar-mode
      (progn
        (if (fate-path-bar--breadcrumb-p)
            (fate-path-bar--go-first)
          (setq header-line-format (list fate-path-bar--format)))
        (setq-local doom-modeline-buffer-file-name-style 'file-name)
        (unless fate-path-bar--timer
          (setq fate-path-bar--timer
                (run-with-idle-timer 0.2 t #'fate-path-bar--update))))
    (when (consp header-line-format)
      (setq header-line-format (remove fate-path-bar--format header-line-format)))
    (kill-local-variable 'doom-modeline-buffer-file-name-style))
  (when (fboundp 'doom-modeline-update-buffer-file-name)
    (doom-modeline-update-buffer-file-name)))

(defun fate-path-bar--turn-on ()
  "Turn the bar on if this buffer has a place and no header line yet."
  (when-let* (;; The breadcrumb may have come first.
              ((or (not header-line-format)
                   (equal header-line-format (list fate-path-bar--breadcrumb))))
              (file (fate-path-bar--file))
              ;; Messages of commits and reviews are no place to be.
              ((not (string-match-p "/\\.git/" file))))
    (fate-path-bar-mode)))

;;;###autoload
(define-globalized-minor-mode global-fate-path-bar-mode
  fate-path-bar-mode fate-path-bar--turn-on
  :group 'convenience
  (if global-fate-path-bar-mode
      (add-hook 'lsp-bridge-breadcrumb-mode-hook #'fate-path-bar--go-first)
    (remove-hook 'lsp-bridge-breadcrumb-mode-hook #'fate-path-bar--go-first)))

(provide 'fate-path-bar)
;;; fate-path-bar.el ends here
