;;; test-fate-review.el --- Tests for fate-review -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when forge or delta is not installed (CI).

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(defconst frv-test--usable (and (executable-find "git") (executable-find "delta")
                                (require 'forge nil t)))
(when frv-test--usable
  (let ((load-prefer-newer t)) (require 'fate-review)))

(defconst frv-test--patch "\
diff --git a/f.txt b/f.txt
index 1111111..2222222 100644
--- a/f.txt
+++ b/f.txt
@@ -1,4 +1,5 @@
 a
-b
+B1
+B2
 c
 d
diff --git a/old name.el b/new name.el
similarity index 90%
rename from old name.el
rename to new name.el
index 3333333..4444444 100644
--- a/old name.el\t
+++ b/new name.el\t
@@ -10,2 +10,2 @@
 keep
-(old)
+(new)
diff --git a/gone.txt b/gone.txt
deleted file mode 100644
index 5555555..0000000
--- a/gone.txt
+++ /dev/null
@@ -1 +0,0 @@
-bye
diff --git a/pic.png b/pic.png
new file mode 100644
index 0000000..6666666
Binary files /dev/null and b/pic.png differ
")

(ert-deftest frv-test-parse-diff ()
  "A patch is parsed into files and the positions the forges expect."
  (skip-unless frv-test--usable)
  (pcase-let ((`(,f ,renamed ,gone ,pic) (fate/review--parse-diff frv-test--patch)))
    (should (equal (mapcar (lambda (file)
                             (mapcar (lambda (key) (plist-get file key))
                                     '(:path :old-path :status :blob :added :removed)))
                           (list f renamed gone pic))
                   '(("f.txt" "f.txt" "M" "2222222" 2 1)
                     ("new name.el" "old name.el" "R" "4444444" 1 1)
                     ("gone.txt" "gone.txt" "D" "0000000" 0 1)
                     ("pic.png" "pic.png" "A" "6666666" 0 0))))
    (should (plist-get pic :binary))
    (let ((lines (plist-get f :lines)))
      (should (equal (gethash '(old . 1) lines) '(?\s 1 1 "a")))
      (should (eq (gethash '(old . 1) lines) (gethash '(new . 1) lines)))
      (should (equal (gethash '(old . 2) lines) '(?- 2 2 "b")))
      (should (equal (gethash '(new . 2) lines) '(?+ 3 2 "B1")))
      (should (equal (gethash '(new . 3) lines) '(?+ 3 3 "B2")))
      (should (equal (gethash '(new . 4) lines) '(?\s 3 4 "c")))
      (should-not (gethash '(new . 9) lines))
      (should (equal (fate/review--github-line (gethash '(old . 2) lines) "start_")
                     '((start_line . 2) (start_side . "LEFT"))))
      (should (equal (fate/review--github-line (gethash '(new . 3) lines) "")
                     '((line . 3) (side . "RIGHT"))))
      (should (equal (fate/review--gitlab-line (gethash '(new . 4) lines))
                     '((old_line . 3) (new_line . 4))))
      (should (equal (fate/review--gitlab-range (gethash '(new . 2) lines) "f.txt")
                     `((line_code . ,(concat (sha1 "f.txt") "_3_2"))
                       (type . "new")
                       (new_line . 2)))))
    (should (equal (gethash '(old . 11) (plist-get renamed :lines))
                   '(?- 11 11 "(old)")))))

(ert-deftest frv-test-render ()
  "Files are shown side by side with their threads below the right lines."
  (skip-unless frv-test--usable)
  (with-temp-buffer
    (magit-section-mode)
    (setq fate-review--rendered (make-hash-table :test #'equal)
          fate-review--width 80
          fate-review--files (fate/review--parse-diff frv-test--patch)
          fate-review--store '(:viewed (("gone.txt" . "0000000")
                                        ("new name.el" . "stale"))))
    (let ((inhibit-read-only t)
          (items (list '(:id "1" :path "f.txt" :side old :line 2
                         :comments (("al" "2026-01-01T00:00:00Z" "on old b")))
                       '(:id "2" :path "f.txt" :side new :line 3 :resolved t
                         :comments (("bo" "2026-01-01T00:00:00Z" "on B2")))
                       '(:id "3" :draft t :path "f.txt" :side new :line 3
                         :body "my draft"))))
      (magit-insert-section (root)
        (dolist (file fate-review--files)
          (fate/review--insert-file file items (fate/review--viewed-p file)))))
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      ;; Headings, viewed marks (a stale blob does not count), counts.
      (should (string-match-p "^○ M f.txt  \\+2 −1  1 open of 2 threads  ✎ 1$" text))
      (should (string-match-p "^○ R old name.el → new name.el  \\+1 −1$" text))
      (should (string-match-p "^✓ D gone.txt" text))
      (should (string-match-p "(binary file)" text))
      ;; Each thread follows the row that shows its line.
      (should (string-match-p
               "2│b +│ +│ *\n● Thread · al · 1 comment\n[^z]*?on old b[^z]*? 3│B2 *\n✓ Resolved · bo[^z]*?✎ Draft\nyou draft, not sent\nmy draft"
               text)))
    (cl-flet ((row (re &optional right)
                (goto-char (point-min))
                (re-search-forward re)
                (when right (end-of-line))
                (pcase-let ((`(,file ,side ,line) (fate/review--row (point))))
                  (list (plist-get file :path) side line))))
      (should (equal (row "│keep") '("new name.el" old 10)))
      (should (equal (row "│keep" t) '("new name.el" new 10)))
      (should (equal (row "│(old)") '("new name.el" old 11)))
      (should (equal (row "│(old)" t) '("new name.el" new 11)))
      ;; Only one side shows a line, so either column means that side.
      (should (equal (row "│b") '("f.txt" old 2)))
      (should (equal (row "│b" t) '("f.txt" old 2)))
      (should (equal (row "^ +│ +│ +3│B2") '("f.txt" new 3)))
      (goto-char (point-min))
      (should-not (fate/review--row (point)))
      (search-forward "my draft")
      (should (equal (plist-get (fate/review--thread-at-point) :id) "3")))))

(ert-deftest frv-test-diff-quality ()
  "Moved lines are dimmed and changed words stand out in their lines."
  (skip-unless frv-test--usable)
  (let* ((dir (file-name-as-directory (make-temp-file "frv test " t)))
         (default-directory dir)
         (process-environment
          (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                    "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                  process-environment))
         (moved "(defun a-function-that-moves ()\n  (message \"it is long enough to count\"))\n")
         (filler (mapconcat (lambda (n) (format "line %d\n" n))
                            (number-sequence 1 12) "")))
    (unwind-protect
        (progn
          (call-process "git" nil nil nil "init" "-q")
          (write-region (concat moved filler "(setq value 1)\n") nil "f.el")
          (call-process "git" nil nil nil "add" "f.el")
          (call-process "git" nil nil nil "commit" "-qm" "one")
          (write-region (concat filler "(setq value 2)\n" moved) nil "f.el")
          (call-process "git" nil nil nil "commit" "-qam" "two")
          (with-temp-buffer
            (setq fate-review--rendered (make-hash-table :test #'equal)
                  fate-review--width 120)
            (let* ((file (car (fate/review--diff
                               (forge-pullreq
                                :base-rev (magit-rev-parse "HEAD~1")
                                :head-rev (magit-rev-parse "HEAD")))))
                   (rows (mapcar #'car (fate/review--delta file))))
              (cl-flet ((faces (re)
                          (let* ((row (seq-find (##string-match re %) rows))
                                 (pos (match-beginning 0)) faces)
                            (while (< pos (match-end 0))
                              (cl-pushnew (get-text-property pos 'font-lock-face row)
                                          faces :test #'equal)
                              (setq pos (1+ pos)))
                            faces)))
                (should (= (plist-get file :added) 3))
                ;; Both the old and the new place of the moved function.
                (should (= 2 (seq-count (##string-match-p "a-function-that-moves" %)
                                        (split-string (mapconcat #'identity rows "\n")
                                                      "│"))))
                (should (seq-every-p (##memq 'ansi-color-faint (ensure-list %))
                                     (faces "a-function-that-moves")))
                (should-not (seq-some (##memq 'ansi-color-faint (ensure-list %))
                                      (faces "(setq value 2)")))
                ;; The changed digit is set apart from the rest of its line.
                (should (cdr (cl-remove-duplicates
                              (mapcar (lambda (face)
                                        (plist-get (cl-find-if #'plistp (ensure-list face))
                                                   :background))
                                      (faces "(setq value 2)"))
                              :test #'equal)))))))
      (delete-directory dir t))))

;;; test-fate-review.el ends here
