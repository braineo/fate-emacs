;;; test-fate-path-bar.el --- Tests for fate-path-bar -*- lexical-binding: t; -*-

;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'org)
(require 'dired)
(require 'project)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(require 'fate-path-bar)

(defmacro fpb-test--with-file (name text &rest body)
  "Visit a file NAME holding TEXT in a project and run BODY there."
  (declare (indent 2))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "fpb" t))))
          (project-find-functions
           (list (lambda (_) (cons 'transient (file-name-concat dir "lab/")))))
          (file (file-name-concat dir "lab" ,name)))
     (unwind-protect
         (progn
           (make-directory (file-name-directory file) t)
           (write-region ,text nil file nil 'silent)
           (with-current-buffer (find-file-noselect file)
             (unwind-protect (progn ,@body)
               (set-buffer-modified-p nil)
               (kill-buffer))))
       (delete-directory dir t))))

(defun fpb-test--bar ()
  "Return the text of the bar as displayed."
  (fate-path-bar--update)
  (string-trim (substring-no-properties
                (string-replace "%%" "%" (fate-path-bar--string)))))

(defun fpb-test--click (text)
  "Click on TEXT in the bar, and return non-nil if that is a button."
  (set-window-buffer nil (current-buffer))
  (let ((bar (fate-path-bar--string)))
    (when-let* ((map (get-text-property (string-search text bar) 'local-map bar)))
      (funcall (keymap-lookup map "<header-line> <mouse-1>")
               `(mouse-1 (,(selected-window) header-line (0 . 0) 0)))
      t)))

(ert-deftest fpb-test-headings ()
  "The bar goes from the project down to the heading point is under."
  (fpb-test--with-file "docs/a.org" "Intro\n* One\n** TODO Two\ntext\n* Three\n"
    (fate-path-bar-mode)
    (should (equal (fpb-test--bar) "lab › docs › a.org"))
    (search-forward "text")
    (should (equal (fpb-test--bar) "lab › docs › a.org › One › Two"))
    (goto-char (point-max))
    (should (equal (fpb-test--bar) "lab › docs › a.org › Three"))))

(ert-deftest fpb-test-markdown ()
  "A comment in a block of code is no heading."
  (with-temp-buffer
    (insert "# One\n## Two\n```sh\n# not this\n```\ntext\n")
    (should (equal (fate-path-bar--markdown-headings) '("One" "Two")))))

(ert-deftest fpb-test-defun-and-percent ()
  "Code shows the function; a percent sign in a name is shown as it is."
  (fpb-test--with-file "50%.el" "(defun foo-bar ()\n  nil)\n"
    (fate-path-bar-mode)
    (goto-char (+ (point-min) 20))
    (should (string-match-p "50%%" (fate-path-bar--string)))
    (should (equal (fpb-test--bar) "lab › 50%.el › foo-bar"))))

(ert-deftest fpb-test-narrow ()
  "In a narrow window the directories give way, not what point is in."
  (fpb-test--with-file (concat (make-string 200 ?d) "/a.org") "* One\n"
    (fate-path-bar-mode)
    (should (equal (fpb-test--bar) "a.org › One"))))

(ert-deftest fpb-test-deep ()
  "Of a deep path the middle gives way, then the project, then all."
  (let* ((directories '("app" "src" "routes" "robot" "$id" "views"))
         (bar (lambda (width)
                (let ((text (substring-no-properties
                             (fate-path-bar--directories directories width))))
                  (should (<= (string-width text) width))
                  text))))
    (should (equal (funcall bar 99) "app › src › routes › robot › $id › views › "))
    (should (equal (funcall bar 43) "app › src › routes › robot › $id › views › "))
    (should (equal (funcall bar 42) "app › … › routes › robot › $id › views › "))
    (should (equal (funcall bar 30) "app › … › $id › views › "))
    (should (equal (funcall bar 18) "app › … › views › "))
    (should (equal (funcall bar 17) "… › views › "))
    (should (equal (funcall bar 11) ""))
    (should (equal (fate-path-bar--directories nil 20) ""))
    (should (equal (substring-no-properties (fate-path-bar--directories '("app") 3)) ""))))

(ert-deftest fpb-test-buttons ()
  "Each directory in the bar is a button that lists its own files."
  (fpb-test--with-file "src/deep/a.el" ""
    (let (asked)
      (cl-letf (((symbol-function 'find-file)
                 (lambda ()
                   (interactive)
                   (setq asked (cons (file-relative-name default-directory dir)
                                     use-file-dialog)))))
        (pcase-dolist (`(,name . ,directory)
                       '(("lab" . "lab/") ("src" . "lab/src/") ("deep" . "lab/src/deep/")))
          (should (fpb-test--click name))
          (should (equal asked (list directory))))
        (should-not (fpb-test--click "a.el"))
        ;; A directory, as in Dired
        (setq buffer-file-name nil major-mode 'dired-mode
              default-directory (file-name-directory file))
        (should (fpb-test--click "src"))
        (should (equal asked '("lab/src/")))
        (should-not (fpb-test--click "deep"))))))

(ert-deftest fpb-test-turn-on ()
  "Files and directories get the bar, other buffers and header lines do not."
  (fpb-test--with-file "a.org" ""
    (setq header-line-format "mine")
    (fate-path-bar--turn-on)
    (should (equal header-line-format "mine"))
    (setq header-line-format nil)
    (fate-path-bar--turn-on)
    (should fate-path-bar-mode)
    (fate-path-bar-mode -1)
    (should-not header-line-format))
  (with-temp-buffer
    (fate-path-bar--turn-on)
    (should-not fate-path-bar-mode))
  (fpb-test--with-file ".git/COMMIT_EDITMSG" ""
    (fate-path-bar--turn-on)
    (should-not fate-path-bar-mode)))

(defvar lsp-bridge-breadcrumb-mode nil)
(defvar lsp-bridge-breadcrumb--last-response '((:name "Outer" :kind "Class" :pos 1)
                                               (:name "inner" :kind "Method" :pos 4)))

(ert-deftest fpb-test-breadcrumb ()
  "The bar takes the breadcrumb in, whichever of the two comes first."
  (let ((bar (list fate-path-bar--format))
        (theirs (list fate-path-bar--breadcrumb-format)))
    (cl-letf (((symbol-function 'lsp-bridge-breadcrumb--header-line) #'ignore)
              ((symbol-function 'lsp-bridge-breadcrumb--icon) (lambda (&rest _) " "))
              ((symbol-function 'acm-backend-lsp-position-to-point) #'identity))
      (dolist (first '(ours theirs))
        (fpb-test--with-file "a.el" ";; a b"
          (setq-local lsp-bridge-breadcrumb-mode t)
          (when (eq first 'ours) (fate-path-bar--turn-on))
          (push (car theirs) header-line-format)
          (if (eq first 'ours) (fate-path-bar--take-breadcrumb) (fate-path-bar--turn-on))
          (should (equal header-line-format bar))
          (should (equal (fpb-test--bar) "lab › a.el › Outer › inner"))
          (should (fpb-test--click "inner"))
          (should (= (point) 4))
          ;; Without lsp-bridge the mode of the buffer says where point is.
          (setq lsp-bridge-breadcrumb-mode nil)
          (should (equal (fpb-test--bar) "lab › a.el"))
          (setq lsp-bridge-breadcrumb-mode t)
          (fate-path-bar-mode -1)
          (should (equal header-line-format theirs)))))))

(ert-deftest fpb-test-names ()
  "What is outside gives way first, and the innermost is cut at last."
  (let* ((names '("Component" "handler" "toggle"))
         (bar (lambda (names width)
                (let ((text (substring-no-properties (fate-path-bar--names names width))))
                  (should (<= (string-width text) width))
                  text))))
    (should (equal (funcall bar names 31) " › Component › handler › toggle"))
    (should (equal (funcall bar names 30) " › … › handler › toggle"))
    (should (equal (funcall bar names 22) " › … › toggle"))
    (should (equal (funcall bar names 12) " › toggle"))
    (should (equal (funcall bar names 8) " › togg…"))
    (should (equal (funcall bar names 5) ""))
    (should (equal (funcall bar '("…" "handler" "toggle") 22) " › … › toggle"))
    (should (equal (funcall bar nil 5) ""))))

;;; test-fate-path-bar.el ends here
