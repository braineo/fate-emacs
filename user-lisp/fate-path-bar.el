;;; fate-path-bar.el --- Where one is, at the top of a window -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; `global-fate-path-bar-mode' gives each window with a file or a directory a
;; bar at its top that says where one is: from the project down to the file,
;; and in it down to the function or heading point is in.  It stays while the
;; text scrolls below it.
;;
;; What is in the file comes from the language server where fate-lsp runs,
;; else from the headings of Org and Markdown or from the mode.  A click on a
;; directory lists the files in it, to visit one; a click on a name from the
;; server goes there.  A buffer with a header line of its own keeps that.
;; The mode line, with the path gone from it, has room for how the buffer
;; stands.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(defvar doom-modeline-buffer-file-name-style)
(declare-function doom-modeline-update-buffer-file-name "doom-modeline-segments")
(defvar fate-lsp-mode)
(declare-function fate-lsp-symbol-trail "fate-lsp-mode")
(declare-function nerd-icons-codicon "nerd-icons")
(declare-function org-get-outline-path "org")
(declare-function org-before-first-heading-p "org")
(declare-function project-root "project")

(defconst fate-path-bar--format '(:eval (fate-path-bar--string))
  "What the bar is in `header-line-format'.")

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

(defconst fate-path-bar--kinds
  '(("File" "file" shadow)
    ("Module" "namespace" font-lock-type-face)
    ("Namespace" "namespace" font-lock-type-face)
    ("Package" "namespace" font-lock-type-face)
    ("Class" "class" font-lock-type-face)
    ("Interface" "interface" font-lock-type-face)
    ("Struct" "structure" font-lock-type-face)
    ("Enum" "enum" font-lock-type-face)
    ("TypeParameter" "parameter" font-lock-type-face)
    ("Method" "method" font-lock-function-name-face)
    ("Function" "method" font-lock-function-name-face)
    ("Constructor" "method" font-lock-function-name-face)
    ("Property" "property" font-lock-variable-name-face)
    ("Field" "field" font-lock-variable-name-face)
    ("Variable" "variable" font-lock-variable-name-face)
    ("Constant" "constant" font-lock-constant-face)
    ("EnumMember" "enum_member" font-lock-constant-face)
    ("String" "string" font-lock-string-face)
    ("Number" "numeric" font-lock-constant-face)
    ("Boolean" "boolean" font-lock-constant-face)
    ("Array" "array" font-lock-variable-name-face)
    ("Object" "namespace" font-lock-variable-name-face)
    ("Key" "key" font-lock-keyword-face)
    ("Event" "event" font-lock-keyword-face)
    ("Operator" "operator" font-lock-keyword-face))
  "For a kind of symbol, as fate-lsp names it: its codicon and its face.")

(defun fate-path-bar--icon (kind)
  "Return the icon of a symbol of KIND followed by a space, or an empty string."
  (pcase-let ((`(,icon ,face) (alist-get kind fate-path-bar--kinds '("misc" shadow) nil #'equal)))
    (if (fboundp 'nerd-icons-codicon)
        (concat (nerd-icons-codicon (concat "nf-cod-symbol_" icon) :face face) " ")
      "")))

(defun fate-path-bar--refresh ()
  "Have the bar ask anew what point is in: the server has a new answer."
  (setq fate-path-bar--trail-at nil)
  (fate-path-bar--update))

(defun fate-path-bar--symbols ()
  "Return what point is in as the language server has it, as buttons.
Nil where fate-lsp does not run or its server lists no symbols."
  (when (bound-and-true-p fate-lsp-mode)
    (mapcar (pcase-lambda ((map :name :kind :point))
              (concat (fate-path-bar--icon kind)
                      (fate-path-bar--button
                       name (concat name "\nmouse-1: Go there")
                       (lambda () (push-mark) (goto-char point)))))
            (fate-lsp-symbol-trail #'fate-path-bar--refresh))))

(defun fate-path-bar--trail ()
  "Return the names of what point is in, from outside to inside."
  (ignore-errors
    (save-match-data
      (cond ((fate-path-bar--symbols))
            ((derived-mode-p 'org-mode)
             (unless (org-before-first-heading-p)
               (mapcar #'substring-no-properties (org-get-outline-path t))))
            ((derived-mode-p 'markdown-mode 'markdown-ts-mode)
             (fate-path-bar--markdown-headings))
            ((derived-mode-p 'prog-mode)
             (and-let* ((name (add-log-current-defun)))
               (list (substring-no-properties name))))))))

(defun fate-path-bar--button (text help command)
  "Return TEXT with HELP that calls COMMAND in its window when clicked on."
  (propertize
   text 'mouse-face 'highlight 'help-echo help
   'local-map (define-keymap "<header-line> <mouse-1>"
                (lambda (event)
                  (interactive "e")
                  (select-window (posn-window (event-start event)))
                  (funcall command)))))

(defun fate-path-bar--update ()
  "Find out anew what point is in, if it moved."
  (when (bound-and-true-p fate-path-bar-mode)
    (let ((at (list (pos-bol) (buffer-chars-modified-tick))))
      (unless (equal at fate-path-bar--trail-at)
        (setq fate-path-bar--trail-at at)
        (let ((trail (fate-path-bar--trail)))
          ;; Names from the server may be the same and yet go elsewhere.
          (unless (equal-including-properties trail fate-path-bar--trail)
            (setq fate-path-bar--trail trail)
            (force-mode-line-update)))))))

(defun fate-path-bar--find-file (directory)
  "Visit a file from DIRECTORY."
  (let ((default-directory directory)
        ;; A click would have the dialog of the system ask.
        (use-file-dialog nil))
    (call-interactively #'find-file)))

(defun fate-path-bar--make-buttons (names file)
  "Return NAMES of the directories down to FILE as buttons."
  (nreverse
   (mapcar (lambda (name)
             (let ((directory (file-name-parent-directory file)))
               (setq file directory)
               (fate-path-bar--button
                name (concat (abbreviate-file-name directory) "\nmouse-1: List files")
                (lambda () (fate-path-bar--find-file directory)))))
           (reverse names))))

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

(defun fate-path-bar--fit (width candidates)
  "Return the first of CANDIDATES that fits WIDTH, separators included.
Each is a list of names."
  (seq-find (lambda (names)
              (<= (apply #'+ (mapcar (lambda (name) (+ 3 (string-width name))) names))
                  width))
            candidates))

(defun fate-path-bar--directories (directories width)
  "Return DIRECTORIES for display in at most WIDTH columns.
Those in the middle give way first: the project and what is next to the
file say most.  In the end the project does, and then all."
  (mapconcat
   (lambda (name) (concat (propertize name 'face 'shadow) fate-path-bar--separator))
   (fate-path-bar--fit
    width `(,directories
            ,@(cl-loop for tail on (cddr directories)
                       collect `(,(car directories) "…" ,@tail))
            ("…" ,@(last directories))))))

(defun fate-path-bar--names (names width)
  "Return NAMES of what point is in for display in at most WIDTH columns.
Those outside give way first, and in the end the innermost is cut."
  (mapconcat
   (lambda (name) (concat fate-path-bar--separator name))
   (fate-path-bar--fit
    width `(,names
            ,@(cl-loop for tail on (cdr names) collect `("…" ,@tail))
            ,(last names)
            ,(and names (> width 6)
                  (list (truncate-string-to-width (car (last names)) (- width 3)
                                                  nil nil "…")))))))

(defun fate-path-bar--string ()
  "Return the bar of the selected window.
Where that is too narrow for all, directories give way first, then the
names of what is around the innermost thing point is in."
  (let ((file (fate-path-bar--file)))
    (unless (equal (car fate-path-bar--path) file)
      (setq fate-path-bar--path (fate-path-bar--make-path file)))
    (pcase-let* ((`(,_ ,directories ,name) fate-path-bar--path)
                 (width (- (window-width) (string-width name) 1))
                 (names (fate-path-bar--names fate-path-bar--trail width)))
      (concat (propertize " " 'display '(space :align-to 0))
              ;; A header line treats % as a format character.
              (string-replace "%" "%%"
                              (concat (fate-path-bar--directories
                                       directories (- width (string-width names)))
                                      name names))))))

;;;###autoload
(define-minor-mode fate-path-bar-mode
  "Show at the top of the window where one is."
  :lighter nil
  (if fate-path-bar-mode
      (progn
        (setq header-line-format (list fate-path-bar--format))
        (setq-local doom-modeline-buffer-file-name-style 'file-name)
        (unless fate-path-bar--timer
          (setq fate-path-bar--timer
                (run-with-idle-timer 0.2 t #'fate-path-bar--update))))
    (setq header-line-format nil)
    (kill-local-variable 'doom-modeline-buffer-file-name-style))
  (when (fboundp 'doom-modeline-update-buffer-file-name)
    (doom-modeline-update-buffer-file-name)))

(defun fate-path-bar--turn-on ()
  "Turn the bar on if this buffer has a place and no header line yet."
  (when-let* (((not header-line-format))
              (file (fate-path-bar--file))
              ;; Messages of commits and reviews are no place to be.
              ((not (string-match-p "/\\.git/" file))))
    (fate-path-bar-mode)))

;;;###autoload
(define-globalized-minor-mode global-fate-path-bar-mode
  fate-path-bar-mode fate-path-bar--turn-on
  :group 'convenience)

(provide 'fate-path-bar)
;;; fate-path-bar.el ends here
