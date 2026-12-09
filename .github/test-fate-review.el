;;; test-fate-review.el --- Tests for fate-review -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when forge is not installed (CI).

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(defconst frv-test--usable (and (executable-find "git") (require 'forge nil t)))
(when frv-test--usable (require 'fate-review))

(ert-deftest frv-test-diff-positions ()
  "Diff lines map to the positions Github and Gitlab expect."
  (skip-unless frv-test--usable)
  (let* ((dir (file-name-as-directory (make-temp-file "frv test " t)))
         (default-directory dir)
         (process-environment
          (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                    "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                  process-environment))
         (magit-display-buffer-function #'display-buffer))
    (unwind-protect
        (progn
          (call-process "git" nil nil nil "init" "-q")
          (write-region "a\nb\nc\nd\n" nil "f.txt")
          (call-process "git" nil nil nil "add" "f.txt")
          (call-process "git" nil nil nil "commit" "-qm" "one")
          ;; b is replaced by two lines, so later lines shift by one.
          (write-region "a\nB1\nB2\nc\nd\n" nil "f.txt")
          (call-process "git" nil nil nil "commit" "-qam" "two")
          (with-current-buffer
              (magit-diff-setup-buffer "HEAD~1...HEAD" nil nil nil 'committed t)
            (cl-flet ((at (text)
                        (goto-char (point-min))
                        (re-search-forward (concat "^" (regexp-quote text) "$"))
                        (take 3 (fate/review--line (point)))))
              (should (equal (at " a")  '(?\s 1 1)))
              (should (equal (at "-b")  '(?- 2 2)))
              (should (equal (at "+B1") '(?+ 3 2)))
              (should (equal (at "+B2") '(?+ 3 3)))
              (should (equal (at " c")  '(?\s 3 4)))
              (should (equal (fate/review--github-line (at "-b") "start_")
                             '((start_line . 2) (start_side . "LEFT"))))
              (should (equal (fate/review--github-line (at "+B2") "")
                             '((line . 3) (side . "RIGHT"))))
              (should (equal (fate/review--gitlab-line (at " c"))
                             '((old_line . 3) (new_line . 4))))
              (should (equal (fate/review--gitlab-range (at "+B1") "f.txt")
                             `((line_code . ,(concat (sha1 "f.txt") "_3_2"))
                               (type . "new")
                               (new_line . 2))))
              (goto-char (point-min))
              (should-error (fate/review--line (point)) :type 'user-error))))
      (delete-directory dir t))))

;;; test-fate-review.el ends here
