;;; test-fate-todos.el --- Tests for fate-todos -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when magit, rg or git is not installed (CI).

;;; Code:

(require 'ert)
(require 'subr-x)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(defconst ftd-test--usable (and (executable-find "rg") (executable-find "git")
                                (require 'magit nil t)))
(when ftd-test--usable
  (let ((load-prefer-newer t)) (require 'fate-todos)))

(defmacro ftd-test--with-repo (files &rest body)
  "Make a git repo of FILES, an alist of (NAME . TEXT), on branch master.
BODY runs in it, with `default-directory' and `root' bound to it."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (make-temp-file "ftd test " t)))
          (default-directory root)
          (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                         "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                       process-environment)))
     (skip-unless ftd-test--usable)
     (unwind-protect
         (progn
           (ftd-test--git "init" "-q" "-b" "master")
           (ftd-test--write ,files)
           (ftd-test--git "add" "-A")
           (ftd-test--git "commit" "-qm" "base")
           ,@body)
       (clrhash fate-todos--states)
       (delete-directory root t))))

(defun ftd-test--git (&rest args)
  (unless (zerop (apply #'call-process "git" nil nil nil args))
    (error "git %S failed" args)))

(defun ftd-test--write (files)
  (pcase-dolist (`(,name . ,text) files)
    (let ((f (expand-file-name name)))
      (make-directory (file-name-directory f) t)
      (with-temp-file f (insert text)))))

(defun ftd-test--scan (root)
  "Scan ROOT to completion and return its state."
  (let* ((st (fate/todos--state root)) (done nil)
         (fate-todos-after-scan-functions (list (lambda (_) (setq done t))))
         (deadline (+ (float-time) 30)))
    (fate/todos--request-scan root st)
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should done)
    st))

(defun ftd-test--locations (items)
  (sort (mapcar (lambda (it) (format "%s:%d" (nth 0 it) (nth 1 it))) items) #'string<))

(ert-deftest ftd-test-parse ()
  "Keyword, suffix and description, as magit-todos splits them."
  (skip-unless ftd-test--usable)
  (let* ((fate-todos-keywords '("TODO" "FIXME" "XXXX*"))
         (re (fate/todos--elisp-re (fate/todos--keywords)))
         (acc (cons (make-hash-table :test #'equal) 0)))
    (dolist (line '("a.el\0003:;; TODO(me): first thing"
                    "b.c\00010:/* FIXME: second */"
                    "c.org\0001:** TODO an org heading"
                    "d.el\0002:;; XXX: hl-todo's XXXX* is a regexp"
                    "e.el\0004:;; not a TODO here"
                    "f.el\0005:;; FIXME: Now offer to disable THEME."))
      (fate/todos--parse-line line re acc))
    (should (= (cdr acc) 5))
    (should (equal (car (gethash "TODO" (car acc)))
                   '("c.org" 1 "TODO" nil "an org heading" "**" "** TODO an org heading")))
    (should (equal (seq-take (car (last (gethash "TODO" (car acc)))) 5)
                   '("a.el" 3 "TODO" "(me):" "first thing")))
    (should (gethash "XXX" (car acc)))
    ;; The first keyword followed by a colon names the TODO, not THEM.
    (should (= (length (gethash "FIXME" (car acc))) 2))))

(ert-deftest ftd-test-parse-diff ()
  "Added lines per file; deleted files and pure renames add none."
  (skip-unless ftd-test--usable)
  (let ((h (fate/todos--parse-diff "\
diff --git a/x.el b/x.el
--- a/x.el
+++ b/x.el
@@ -1,0 +2,2 @@
+a
+b
@@ -9 +11 @@
-c
+d
diff --git a/gone.el b/gone.el
--- a/gone.el
+++ /dev/null
@@ -1,3 +0,0 @@
diff --git a/old.el b/new.el
similarity index 100%
rename from old.el
rename to new.el
")))
    (should (equal (sort (hash-table-keys (gethash "x.el" h)) #'<) '(2 3 11)))
    (should-not (gethash "gone.el" h))
    (should-not (gethash "new.el" h))))

(ert-deftest ftd-test-scan-and-branch ()
  "TODOs found, and those added since master: committed, staged,
unstaged, untracked and in a non-ASCII path, but not in a renamed file."
  (ftd-test--with-repo '(("old.el" . ";; TODO: old one\n;; FIXME: old two\n")
                         ("keep.el" . ";; HACK: kept\n"))
    (ftd-test--git "checkout" "-q" "-b" "topic")
    (ftd-test--git "mv" "old.el" "moved.el")
    (ftd-test--write '(("tést.el" . ";; TODO: non-ascii path\n")))
    (ftd-test--git "add" "-A")
    (ftd-test--git "commit" "-qm" "topic")
    (ftd-test--write '(("keep.el" . ";; HACK: kept\n;; FIXME: unstaged\n")
                       ("staged.el" . ";; TODO: staged\n")
                       ("new.el" . ";; XXX: untracked\n")))
    (ftd-test--git "add" "staged.el")
    (let ((st (ftd-test--scan root)))
      (should (= (fate/todos--state-count st) 7))
      (should (equal (fate/todos--state-base-name st) "master"))
      (should (equal (ftd-test--locations (fate/todos--state-branch st))
                     '("keep.el:2" "new.el:1" "staged.el:1" "tést.el:1")))
      (let ((fate-todos-branch-include-untracked nil))
        (should (equal (ftd-test--locations (fate/todos--state-branch (ftd-test--scan root)))
                       '("keep.el:2" "staged.el:1" "tést.el:1"))))
      ;; The full list marks exactly the branch TODOs.
      (with-temp-buffer
        (insert (fate/todos--list-text st))
        (should (equal (sort (cl-loop for p = (text-property-any (point-min) (point-max) 'fate-todos-new t)
                                      then (text-property-any (1+ (pos-eol)) (point-max) 'fate-todos-new t)
                                      while p
                                      collect (progn (goto-char p)
                                                     (looking-at "[^:]+:[0-9]+")
                                                     (match-string-no-properties 0)))
                             #'string<)
                       ;; State of the last scan, without untracked files.
                       '("keep.el:2" "staged.el:1" "tést.el:1"))))
      ;; A base ref that does not exist: no branch TODOs, untracked included.
      (setf (fate/todos--state-base-ref st) "no-such-ref")
      (ftd-test--scan root)
      (should-not (fate/todos--state-branch st))
      (should-not (fate/todos--state-base-name st)))))

(ert-deftest ftd-test-unchanged-scan ()
  "A rescan with the same results touches no buffer; a changed one does."
  (ftd-test--with-repo '(("a.el" . ";; TODO: one\n"))
    (let ((st (ftd-test--scan root)) (redrawn 0))
      (cl-letf (((symbol-function 'fate/todos--replace-section)
                 (lambda (&rest _) (cl-incf redrawn))))
        (push (current-buffer) (fate/todos--state-buffers st))
        (ftd-test--scan root)
        (should (= redrawn 0))
        (ftd-test--write '(("a.el" . ";; TODO: one, edited\n")))
        (ftd-test--scan root)
        (should (= redrawn 1))
        (should (equal (nth 4 (car (gethash "TODO" (fate/todos--state-items st))))
                       "one, edited"))))))

(ert-deftest ftd-test-status-section ()
  "The status buffer shows magit-todos' layout, with a section per keyword."
  (ftd-test--with-repo
      (list (cons "many.el" (mapconcat (lambda (i) (format ";; TODO: item %d\n" i))
                                       (number-sequence 1 25) ""))
            (cons "fix.el" ";; FIXME: one\n"))
    (let ((fate-todos-after-scan-functions nil) (done nil))
      (fate-todos-mode 1)
      (unwind-protect
          (progn
            (add-hook 'fate-todos-after-scan-functions (lambda (_) (setq done t)))
            (magit-status-setup-buffer root)
            (while (not done) (accept-process-output nil 0.05))
            (let* ((top (seq-find (lambda (s) (eq (oref s type) 'fate-todos))
                                  (oref magit-root-section children))))
              (should top)
              (should (string-match-p "^TODOs (26)"
                                      (buffer-substring (oref top start) (oref top content))))
              (magit-section-show top)
              (should (equal (mapcar (lambda (s) (oref s value)) (oref top children))
                             '("TODO" "FIXME")))))
        (fate-todos-mode -1)
        (when-let ((b (magit-get-mode-buffer 'magit-status-mode))) (kill-buffer b))))))

;;; test-fate-todos.el ends here
