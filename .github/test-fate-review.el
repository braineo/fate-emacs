;;; test-fate-review.el --- Tests for fate-review -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when forge or codediff is not installed (CI).

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(defconst frv-test--usable (and (executable-find "git") (require 'forge nil t)
                                (ignore-errors (require 'codediff-core)
                                               (codediff--load) t)))
(when frv-test--usable
  (let ((load-prefer-newer t)) (require 'fate-review)))

(defvar IS-MAC)                         ; in fate-const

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

(ert-deftest frv-test-fontify-long-line ()
  "Code is colored, but not a hunk with a line so long that it is cut."
  (skip-unless frv-test--usable)
  (let* ((code "(defun f ())")
         (long (concat "(defun g () \"" (make-string 3000 ?x) "\")"))
         (lines (fate/review--fontify-code (concat code "\n" long "\n")
                                           'emacs-lisp-mode '((0 . 1) (1 . 2))
                                           nil nil)))
    (should (get-text-property 1 'font-lock-face (aref lines 0)))
    (should-not (get-text-property 1 'font-lock-face (aref lines 1)))
    (should (string-suffix-p "more characters" (aref lines 1)))))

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
    ;; What git would show of each version, there being no repository.
    (let ((above (mapconcat (##format "%d\n" %) (number-sequence 1 9))))
      (cl-mapc (##nconc %1 (list :texts %2))
               fate-review--files
               `(("a\nb\nc\nd\n" "a\nB1\nB2\nc\nd\n")
                 (,(concat above "keep\n(old)\n") ,(concat above "keep\n(new)\n"))
                 ("bye\n" "")
                 nil)))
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
               "2 b +2 B1 *\n +┃ ● Thread · al · 1 comment\n[^z]*?┃ on old b[^z]*? 3 B2 *\n +┃ ✓ Resolved · bo[^z]*?┃ ✎ Draft\n +┃ you draft, not sent\n +┃ my draft"
               text)))
    ;; The right column begins at its column, whatever the font makes of
    ;; the characters before it.
    (goto-char (point-min))
    (re-search-forward "2 b ")
    (let ((right (text-property-any (pos-bol) (pos-eol) 'fate-review-right t)))
      (should (equal (get-text-property (1- right) 'display)
                     '(space :align-to 40))))
    (cl-flet ((row (re &optional right)
                (goto-char (point-min))
                (re-search-forward re)
                ;; Inside the right column, not merely at the end of the line.
                (when right
                  (re-search-forward "  *[0-9]* " (pos-eol))
                  (unless (eolp) (forward-char 1)))
                (pcase-let ((`(,file ,side ,line) (fate/review--row (point))))
                  (list (plist-get file :path) side line))))
      (should (equal (row " keep") '("new name.el" old 10)))
      (should (equal (row " keep" t) '("new name.el" new 10)))
      (should (equal (row " (old)") '("new name.el" old 11)))
      (should (equal (row " (old)" t) '("new name.el" new 11)))
      (should (equal (row " b") '("f.txt" old 2)))
      (should (equal (row " b" t) '("f.txt" new 2)))
      ;; Only one side shows a line, so either column means that side.
      (should (equal (row "^ +3 B2") '("f.txt" new 3)))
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
            (let* ((pullreq (forge-pullreq
                             :base-rev (magit-rev-parse "HEAD~1")
                             :head-rev (magit-rev-parse "HEAD")))
                   (file (car (fate/review--diff pullreq)))
                   ;; Not the lines that begin hunks, named by the function.
                   (rows (let ((forge-buffer-topic pullreq))
                           (mapcar #'car (seq-filter #'cadr
                                                     (fate/review--rows file))))))
              (cl-flet ((faces (re)
                          (let* ((row (seq-find (##string-match re %) rows))
                                 (pos (match-beginning 0)) faces)
                            (while (< pos (match-end 0))
                              (dolist (face (ensure-list
                                             (get-text-property pos 'font-lock-face row)))
                                (cl-pushnew face faces :test #'equal))
                              (setq pos (1+ pos)))
                            faces)))
                (should (= (plist-get file :added) 3))
                ;; Both the old and the new place of the moved function,
                ;; which git found moved.
                (should (= 2 (seq-count (##string-match-p "a-function-that-moves" %)
                                        rows)))
                (should (memq 'fate-review-moved (faces "a-function-that-moves")))
                (should-not (memq 'fate-review-moved (faces "(setq value 2)")))
                ;; The changed digit is set apart from the rest of its line.
                (should (memq 'fate-review-added-refine (faces "2)")))
                (should-not (memq 'fate-review-added-refine (faces "(setq value")))))))
      (delete-directory dir t))))

(ert-deftest frv-test-wrap ()
  "Long lines of a comment are broken; hidden markup takes no room."
  (skip-unless frv-test--usable)
  (should (equal (fate/review--wrap "aaa bbb ccc ddd\n\n  indented eee\nxxxxxxxxxxxx" 8)
                 "aaa bbb\nccc ddd\n\n  indent\ned eee\nxxxxxxxx\nxxxx"))
  (should (equal (fate/review--wrap "short" 8) "short"))
  (let ((link (concat "see " (propertize "(https://example.com/a/very/long/url)"
                                         'invisible t)
                      "it now")))
    (should (equal (fate/review--wrap link 12) link)))
  ;; In a thread, lines fit between its prefix and the edge of the window.
  (with-temp-buffer
    (magit-section-mode)
    (setq fate-review--width 60)
    (let ((inhibit-read-only t))
      (magit-insert-section (root)
        (fate/review--insert-thread
         (list :id "1" :path "f" :side 'new
               :comments `(("al" "2026-01-01T00:00:00Z"
                            ,(mapconcat #'identity (make-list 30 "word") " ")))))))
    (goto-char (point-min))
    (while (not (eobp))
      (should (<= (+ (length (get-text-property (point) 'line-prefix))
                     (- (pos-eol) (point)))
                  60))
      (forward-line))
    (should (= 30 (how-many "word" (point-min))))))

(ert-deftest frv-test-fold-reason ()
  "Generated and very large files start out folded."
  (skip-unless frv-test--usable)
  (let ((fate/review-large-diff 5))
    (pcase-let ((`(,f ,renamed) (fate/review--parse-diff frv-test--patch)))
      (should (equal (fate/review--fold-reason f) "large diff"))
      (should-not (fate/review--fold-reason renamed))
      (dolist (path '("Cargo.lock" "web/package-lock.json" "a/b/go.sum"
                      "static/app.min.js" "locale/zh_CN/messages.po"))
        (should (equal (fate/review--fold-reason
                        (plist-put (copy-sequence renamed) :path path))
                       "generated")))
      (dolist (path '("Cargo.lock.rs" "src/unlock.rs" "admin.js" "repo.py"))
        (should-not (fate/review--fold-reason
                     (plist-put (copy-sequence renamed) :path path))))
      ;; What the repository says about a file counts for more.
      (should (equal (fate/review--fold-reason
                      (append '(:generated t) renamed))
                     "generated"))
      (should-not (fate/review--fold-reason
                   (append '(:generated no :path "Cargo.lock") renamed))))))

(ert-deftest frv-test-generated-attributes ()
  "The attributes of the head commit say which files are generated."
  (skip-unless frv-test--usable)
  (let* ((dir (file-name-as-directory (make-temp-file "frv test " t)))
         (default-directory dir)
         (process-environment
          (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                    "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                  process-environment))
         (paths '("api.ts" "blob.dat" "gen/types.ts" "package-lock.json"
                  "plain.c" "quiet.ts")))
    (unwind-protect
        (progn
          (call-process "git" nil nil nil "init" "-q")
          (make-directory "gen")
          (dolist (path paths) (write-region "one\n" nil path))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-qm" "one")
          (dolist (path paths) (write-region "two\n" nil path))
          (write-region "gen/* linguist-generated=true
api.ts gitlab-generated
package-lock.json -linguist-generated
quiet.ts -diff
blob.dat binary
" nil ".gitattributes")
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-qm" "two")
          ;; They are read from the commit, not from the worktree.
          (delete-file ".gitattributes")
          (should (equal (mapcar (lambda (file)
                                   (cons (plist-get file :path)
                                         (fate/review--fold-reason file)))
                                 (fate/review--diff
                                  (forge-pullreq
                                   :id "P" :number 7 :slug "#7"
                                   :base-rev (magit-rev-parse "HEAD~1")
                                   :head-rev (magit-rev-parse "HEAD"))))
                         ;; Without a diff a text file is generated too,
                         ;; a binary one is just that.
                         '((".gitattributes") ("api.ts" . "generated")
                           ("blob.dat") ("gen/types.ts" . "generated")
                           ("package-lock.json") ("plain.c")
                           ("quiet.ts" . "generated")))))
      (delete-directory dir t))))

(ert-deftest frv-test-submodule ()
  "A submodule is shown as the commits it moves between, without lines."
  (skip-unless frv-test--usable)
  (pcase-let ((`(,moved ,gone)
               (fate/review--parse-diff "\
diff --git a/sub b/sub
index 6c81b4d..0a1b2c3 160000
--- a/sub
+++ b/sub
@@ -1 +1 @@
-Subproject commit 6c81b4d7678859a80a3bdc0a664efa4635be24d6
+Subproject commit 0a1b2c37678859a80a3bdc0a664efa4635be24d6
diff --git a/dead b/dead
deleted file mode 160000
index 6c81b4d..0000000
--- a/dead
+++ /dev/null
@@ -1 +0,0 @@
-Subproject commit 6c81b4d7678859a80a3bdc0a664efa4635be24d6
")))
    (should (equal (plist-get moved :submodule)
                   "6c81b4d7678859a80a3bdc0a664efa4635be24d6 → \
0a1b2c37678859a80a3bdc0a664efa4635be24d6"))
    (should (equal (plist-get gone :submodule)
                   "6c81b4d7678859a80a3bdc0a664efa4635be24d6"))
    (should (equal (plist-get gone :status) "D"))
    (should (= 0 (hash-table-count (plist-get moved :lines))))
    (with-temp-buffer
      (magit-section-mode)
      (setq fate-review--rendered (make-hash-table :test #'equal)
            fate-review--width 80)
      (let ((inhibit-read-only t))
        (magit-insert-section (root)
          (fate/review--insert-file moved nil nil)))
      (should (string-match-p "(submodule 6c81b4d[0-9a-f]+ → 0a1b2c3[0-9a-f]+)"
                              (buffer-string))))))

(ert-deftest frv-test-odd-content ()
  "Lines keep their numbers after bytes that are not UTF-8, and CRLF."
  (skip-unless frv-test--usable)
  (let* ((dir (file-name-as-directory (make-temp-file "frv test " t)))
         (default-directory dir)
         (coding-system-for-write 'no-conversion)
         (process-environment
          (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                    "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                  process-environment)))
    (unwind-protect
        (progn
          (call-process "git" nil nil nil "init" "-q")
          (write-region "one\r\ncopyright \251 2003\r\nthree\r\nfour\r\n"
                        nil "f.txt")
          (call-process "git" nil nil nil "add" "f.txt")
          (call-process "git" nil nil nil "commit" "-qm" "one")
          (write-region "one\ncopyright \251 2003\nthree\nFOUR\n" nil "f.txt")
          (call-process "git" nil nil nil "commit" "-qam" "two")
          (with-temp-buffer
            (setq fate-review--rendered (make-hash-table :test #'equal)
                  fate-review--width 120)
            (let* ((forge-buffer-topic (forge-pullreq
                                        :base-rev (magit-rev-parse "HEAD~1")
                                        :head-rev (magit-rev-parse "HEAD")))
                   (file (car (fate/review--diff forge-buffer-topic)))
                   (rows (fate/review--rows file))
                   (case-fold-search nil)
                   (shown (lambda (re)
                            (nth 1 (seq-find (##string-match-p re (car %))
                                             rows)))))
              (should (= 8 (hash-table-count (plist-get file :lines))))
              ;; Every line of the patch is shown under its own number.
              (dolist (side '(old new))
                (dolist (n '(1 2 3 4))
                  (should (seq-find (##eql n (if (eq side 'old)
                                                 (car (nth 1 %))
                                               (cdr (nth 1 %))))
                                    rows))))
              ;; No filler before the first line of the file.
              (should (equal (nth 1 (car rows)) '(1 . 1)))
              ;; Decoded as visiting the file would: Latin-1, the old
              ;; version without its carriage returns.
              (should (seq-find (##string-search "copyright © 2003" (car %)) rows))
              (should-not (seq-find (##string-search "\r" (car %)) rows))
              (should (eql 4 (car (funcall shown "four"))))
              (should (eql 4 (cdr (funcall shown "FOUR")))))))
      (delete-directory dir t))))

;;; A whole review, with the forge stubbed out

(defvar frv-test--requests nil "What would have been sent, newest first.")

(defun frv-test--post-buffer ()
  (or (seq-find (##with-current-buffer % (derived-mode-p 'forge-post-mode))
                (buffer-list))
      (error "No post buffer")))

(defun frv-test--write (text &optional now)
  "Replace the text of the post buffer by TEXT and finish it."
  (with-current-buffer (frv-test--post-buffer)
    (erase-buffer)
    (insert text)
    (let ((current-prefix-arg (and now '(4))))
      (forge-post-submit))))

(defun frv-test--goto (re &optional right)
  "Go to the row matching RE, into its right column if RIGHT."
  (goto-char (point-min))
  (re-search-forward re)
  (if right
      (let ((gutter nil) (pos (pos-bol)))
        (while (setq pos (text-property-any pos (pos-eol) 'fate-review-code t))
          (setq gutter pos pos (1+ pos)))
        (goto-char gutter)
        (forward-char (if (eolp) 1 2)))
    (goto-char (match-beginning 0))))

(defmacro frv-test--with-review (&rest body)
  "Run BODY in the review of a pull-request that changes two files.
`repo', `pullreq' and `review', its buffer, are bound.  Nothing reaches
a forge: requests end up in `frv-test--requests'."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory
                (file-truename (make-temp-file "frv test " t))))
          (default-directory dir)
          (process-environment
           (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                     "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                   process-environment))
          (filler (mapconcat (##format "line %d\n" %) (number-sequence 1 12) ""))
          (frv-test--requests nil)
          (magit-display-buffer-function #'display-buffer)
          (forge-post-mode-hook nil)
          repo pullreq review
          (threads (list (list :id "T1" :reply-id 11 :path "f.el" :side 'new
                               :line 13 :orig-line 13
                               :comments '(("al" "2026-01-01T00:00:00Z"
                                            "why two?"))))))
     (unwind-protect
         (progn
           (call-process "git" nil nil nil "init" "-q")
           (write-region (concat filler "(setq value 1)\n") nil "f.el")
           (write-region "gone\n" nil "g.txt")
           (call-process "git" nil nil nil "add" ".")
           (call-process "git" nil nil nil "commit" "-qm" "one")
           (write-region (concat filler "(setq value 2)\n(setq more 3)\n")
                         nil "f.el")
           (write-region "here\n" nil "g.txt")
           (call-process "git" nil nil nil "commit" "-qam" "two")
           (setq repo (forge-github-repository
                       :id "R" :owner "o" :name "n"
                       :apihost "api.github.com" :githost "github.com"))
           (setq pullreq (forge-pullreq
                          :id "P" :number 7 :slug "#7" :title "A change"
                          :author "al" :state 'open :draft-p nil
                          :body "The description."
                          :base-ref "main" :head-ref "topic"
                          :base-rev (magit-rev-parse "HEAD~1")
                          :head-rev (magit-rev-parse "HEAD")))
           ;; As Forge keeps them; unset, they are read from its database.
           (oset pullreq review-requests '(("1" "bo" "Bo") ("2" "di" nil)))
           (cl-letf (((symbol-function 'forge-get-repository)
                      (lambda (&rest _) repo))
                     ((symbol-function 'forge-get-worktree) (lambda (_) dir))
                     ((symbol-function 'forge--post-expand-file-name)
                      (lambda (file _)
                        (expand-file-name (concat ".git/magit/posts/" file)
                                          dir)))
                     ((symbol-function 'forge-set-buffer-repository) #'ignore)
                     ((symbol-function 'closql-reload) #'identity)
                     ((symbol-function 'ghub--username) (lambda (&rest _) "me"))
                     ((symbol-function 'forge--rest)
                      (cl-function
                       (lambda (_obj method resource &optional params
                                     &key callback &allow-other-keys)
                         (push (list method resource params)
                               frv-test--requests)
                         ;; A new draft note is numbered by the request.
                         (let ((value (and (equal method "POST")
                                           (string-suffix-p "draft_notes"
                                                            resource)
                                           `((id . ,(length
                                                     frv-test--requests))))))
                           (if callback (funcall callback value) value)))))
                     ((symbol-function 'fate/review--status) #'ignore)
                     ((symbol-function 'fate/review--sync)
                      (lambda (pullreq then) (funcall then pullreq)))
                     ((symbol-function 'fate/review--threads)
                      (lambda (_repo _pullreq then _fail)
                        (funcall then (copy-tree threads))))
                     ((symbol-function 'fate/review--resolve)
                      (lambda (_repo _pullreq thread resolved)
                        (push (list 'resolve (plist-get thread :id) resolved)
                              frv-test--requests))))
             (setq review (fate/review pullreq))
             (set-buffer review)
             (while fate-review--pending
               (fate/review--render-pending review))
             ,@body))
       (dolist (buffer (buffer-list))
         (when (string-prefix-p dir (or (buffer-local-value 'default-directory
                                                            buffer)
                                        ""))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t))))

(ert-deftest frv-test-sync-and-worktree ()
  "Missing commits are fetched, when opening and following; RET fast-forwards."
  (skip-unless frv-test--usable)
  (let* ((root (file-name-as-directory (make-temp-file "frv-sync" t)))
         (origin (concat root "origin/"))
         (clone (concat root "clone/"))
         (wt (concat root "wt/"))
         (git (lambda (dir &rest args)
                (let ((default-directory dir))
                  (apply #'call-process "git" nil nil nil args))))
         (commit (lambda (dir text)
                   (write-region text nil (expand-file-name "f.txt" dir))
                   (funcall git dir "add" ".")
                   (funcall git dir "commit" "-qm" text)
                   (let ((default-directory dir)) (magit-rev-parse "HEAD"))))
         base head got)
    (unwind-protect
        (progn
          (make-directory origin)
          (funcall git origin "init" "-q" "-b" "main")
          (setq base (funcall commit origin "one"))
          (funcall commit origin "two")
          (funcall git root "clone" "-q" origin clone)
          (setq head (funcall commit origin "three"))
          (funcall git clone "branch" "topic" "origin/main")
          (funcall git clone "worktree" "add" "-q" wt "topic")
          (let* ((default-directory clone)
                 (repo (forge-gitlab-repository :id "R" :remote "origin"))
                 (pullreq (forge-pullreq :id "P" :number 7 :slug "!7"
                                         :head-ref "topic"
                                         :base-rev base :head-rev head)))
            (cl-letf (((symbol-function 'forge-get-repository)
                       (lambda (&rest _) repo))
                      ((symbol-function 'forge-get-worktree) (lambda (_) clone)))
              (should-not (magit-commit-p head))
              (fate/review--sync pullreq (lambda (p) (setq got p)))
              (with-timeout (20 (error "No fetch"))
                (while (not got) (accept-process-output nil 0.1)))
              (should (eq got pullreq))
              (should (magit-commit-p head))
              ;; A push the forge tells of later is fetched and followed.
              (let ((later (funcall commit origin "four")))
                (fate/review--follow pullreq base later)
                (with-timeout (20 (error "No follow"))
                  (while (not (equal (oref pullreq head-rev) later))
                    (accept-process-output nil 0.1)))
                (should (magit-commit-p later))
                (setq head later)))
            ;; The branch is not the pull-request's until Forge says so;
            ;; nor is it checked out here when that would lose something.
            (cl-letf (((symbol-function 'y-or-n-p) #'ignore)
                      ((symbol-function 'fate/review--checkout-safe-p) #'ignore))
              (should-not (fate/review--worktree pullreq)))
            (funcall git clone "config" "branch.topic.pullRequest" "7")
            (should (equal (file-truename (fate/review--worktree pullreq))
                           (file-truename wt)))
            (should (equal (let ((default-directory wt))
                             (magit-rev-parse "HEAD"))
                           head))))
      (delete-directory root t))))

(ert-deftest frv-test-session-cache-and-news ()
  "Threads are shown as last fetched at once, and what is new is marked
until it is looked at."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    ;; The first time, all there is is not news.
    (should (equal (plist-get fate-review--store :threads) threads))
    (should (assoc "T1" (plist-get fate-review--store :seen)))
    (should-not (string-match-p "✦" (buffer-string)))
    ;; Reopened, the threads are there before the forge answers.
    (kill-buffer review)
    (cl-letf (((symbol-function 'fate/review--threads) #'ignore))
      (setq review (fate/review pullreq))
      (set-buffer review)
      (should (string-match-p "● Thread · al · 1 comment" (buffer-string)))
      (should (string-match-p "↻ 1 open thread" (fate/review--header-line))))
    ;; Others reply and start a thread; one's own reply is not news.
    (setq threads
          (list (list :id "T1" :reply-id 11 :path "f.el" :side 'new
                      :line 13 :orig-line 13
                      :comments '(("al" "2026-01-01T00:00:00Z" "why two?")
                                  ("bo" "2026-01-02T00:00:00Z" "agreed")
                                  ("me" "2026-01-03T00:00:00Z" "fine")))
                (list :id "T2" :reply-id 12 :path "f.el" :side 'new
                      :line 14 :orig-line 14
                      :comments '(("cy" "2026-01-02T00:00:00Z" "and this")))))
    (should (string-match-p
             "#7: 1 new thread, 1 reply"
             (ert-with-message-capture said
               (fate/review-refresh)
               said)))
    (should (string-match-p "al · 3 comments ✦ 1 new" (buffer-string)))
    (should (string-match-p "cy · 1 comment ✦ new" (buffer-string)))
    (should (string-match-p "✦2" (fate/review--header-line)))
    ;; Looked at, a thread is seen; the other stays news, reopened too.
    (frv-test--goto "Thread · al")
    (fate/review--see)
    (should-not (string-match-p "✦ 1 new" (buffer-string)))
    (should (string-match-p "✦1" (fate/review--header-line)))
    (should (equal (nth 1 (assoc "T1" (plist-get fate-review--store :seen))) 3))
    (kill-buffer review)
    (setq review (fate/review pullreq))
    (set-buffer review)
    (should-not (string-match-p "✦ 1 new" (buffer-string)))
    (should (string-match-p "cy · 1 comment ✦ new" (buffer-string)))
    ;; An edit is news too.
    (frv-test--goto "Thread · cy")
    (fate/review--see)
    (setf (caddr (car (plist-get (cadr threads) :comments))) "and that")
    (setq threads (copy-tree threads))
    (fate/review-refresh)
    (should (string-match-p "cy · 1 comment ✦ edited" (buffer-string)))))

(ert-deftest frv-test-session-plain-comment ()
  "A plain comment is not an open thread, and is gone to only while new."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (setq threads (append threads
                          (list (list :id "P1" :plain t
                                      :comments '(("cy" "2026-01-02T00:00:00Z"
                                                   "/test"))))))
    (fate/review-refresh)
    (should (string-match-p "1 open thread" (fate/review--header-line)))
    (cl-flet ((stops ()
                (goto-char (point-min))
                (let (ids)
                  (ignore-error user-error
                    (while t
                      (fate/review-next-thread)
                      (push (plist-get (fate/review--thread-at-point) :id) ids)))
                  (nreverse ids))))
      (should (equal (stops) '("T1" "P1")))
      (fate/review--see)
      (should (equal (stops) '("T1"))))))

(ert-deftest frv-test-session-drafts ()
  "Comments are drafts until submitted, and survive reopening."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (should (string-prefix-p "Description · 1 line\nThe description.\n\n"
                             (buffer-string)))
    (should (string-match-p "#7 A change · al · topic → main"
                            (fate/review--tab-line)))
    (should (string-match-p "● Thread · al · 1 comment" (buffer-string)))
    ;; A comment on the right column is about the new line.
    (frv-test--goto " (setq more 3)" t)
    (fate/review-comment)
    (frv-test--write "a draft")
    (set-buffer review)
    (let ((draft (car (plist-get fate-review--store :drafts))))
      (should (equal (seq-map (##plist-get draft %) '(:path :side :line :body))
                     '("f.el" new 14 "a draft")))
      (should (equal (plist-get draft :suggestion) "(setq more 3)")))
    (should-not frv-test--requests)
    (should (plist-get (fate/review--thread-at-point) :draft))
    (should (string-match-p "✎ 1 to submit" (fate/review--header-line)))
    ;; On the draft, the same key edits it.
    (fate/review-comment)
    (should (equal (with-current-buffer (frv-test--post-buffer)
                     (buffer-string))
                   "a draft"))
    (frv-test--write "a better draft")
    (set-buffer review)
    (should (equal (mapcar (##plist-get % :body)
                           (plist-get fate-review--store :drafts))
                   '("a better draft")))
    ;; A reply is a draft too, shown in its thread.
    (goto-char (point-min))
    (fate/review-next-thread)
    (should (equal (plist-get (fate/review--thread-at-point) :id) "T1"))
    (fate/review-comment)
    (frv-test--write "because")
    (set-buffer review)
    (should (plist-get (fate/review--thread-at-point) :reply-draft))
    (should-not frv-test--requests)
    ;; Reopened, the drafts are still there.
    (kill-buffer review)
    (setq review (fate/review pullreq))
    (set-buffer review)
    (should (= 2 (length (plist-get fate-review--store :drafts))))
    (should (string-match-p "a better draft" (buffer-string)))
    ;; Deleting a draft leaves point on the line it was about.
    (goto-char (point-min))
    (search-forward "a better draft")
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (fate/review-delete-draft))
    (should (equal (cdr (fate/review--row (point))) '(new 14)))
    (should (= 1 (length (plist-get fate-review--store :drafts))))
    (should-not frv-test--requests)))

(ert-deftest frv-test-session-submit ()
  "Submitting sends the drafts as one review, replies after it."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    ;; The old side of a changed line, and three lines of the new side.
    (frv-test--goto " (setq value 1)")
    (forward-char 2)
    (fate/review-comment)
    (frv-test--write "old remark")
    (set-buffer review)
    (frv-test--goto " line 12" t)
    (push-mark (point) t t)
    (frv-test--goto " (setq more 3)" t)
    (activate-mark)
    (fate/review-comment)
    (with-current-buffer (frv-test--post-buffer)
      (fate/review-insert-suggestion)
      (should (equal (buffer-string) "```suggestion
line 12
\(setq value 2)
\(setq more 3)
```
")))
    (frv-test--write "range remark")
    (set-buffer review)
    (goto-char (point-min))
    (fate/review-next-thread)
    (while (plist-get (fate/review--thread-at-point) :draft)
      (fate/review-next-thread))
    (fate/review-comment)
    (frv-test--write "a reply")
    (set-buffer review)
    (should-not frv-test--requests)
    ;; One's own pull-request can only be commented on, so nothing is asked.
    (oset pullreq author "me")
    (fate/review-submit)
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (&rest _) (error "Asked for a verdict"))))
      (frv-test--write "all in all"))
    (set-buffer review)
    (should-not (plist-get fate-review--store :drafts))
    (pcase-let ((`((,m2 ,r2 ,p2) (,m1 ,r1 ,p1)) frv-test--requests))
      (should (equal (list m1 r1) '("POST" "/repos/:owner/:repo/pulls/:number/reviews")))
      (should (equal (alist-get 'event p1) "COMMENT"))
      (should (equal (alist-get 'body p1) "all in all"))
      (should (equal (alist-get 'commit_id p1) (oref pullreq head-rev)))
      (should (equal (append (alist-get 'comments p1) nil)
                     '(((body . "old remark") (path . "f.el")
                        (line . 13) (side . "LEFT"))
                       ((body . "range remark") (path . "f.el")
                        (line . 14) (side . "RIGHT")
                        (start_line . 12) (start_side . "RIGHT")))))
      (should (equal (list m2 r2 p2)
                     '("POST" "/repos/:owner/:repo/pulls/:number/comments/11/replies"
                       ((body . "a reply"))))))
    ;; Someone else's can be approved.
    (setq frv-test--requests nil)
    (oset pullreq author "al")
    (fate/review-submit)
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (_prompt choices &rest _) (assq ?a choices))))
      (frv-test--write ""))
    (should (equal (mapcar (##alist-get 'event (nth 2 %)) frv-test--requests)
                   '("APPROVE")))))

(ert-deftest frv-test-session-failure ()
  "A refused review loses neither the drafts nor the summary."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (frv-test--goto " (setq more 3)" t)
    (fate/review-comment)
    (frv-test--write "a draft")
    (set-buffer review)
    (fate/review-submit)
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (_prompt choices &rest _) (assq ?a choices)))
              ((symbol-function 'forge--rest)
               (lambda (&rest _) (error "Refused"))))
      (should-error (frv-test--write "the summary")))
    (should (equal (with-current-buffer (frv-test--post-buffer)
                     (string-trim (buffer-string)))
                   "the summary"))
    (set-buffer review)
    (should (= 1 (length (plist-get fate-review--store :drafts))))
    ;; The buffer still works: this used to fail on the unfetched threads.
    (frv-test--goto " line 12" t)
    (fate/review-comment)
    (with-current-buffer (seq-find (##string-match-p "review-[0-9a-f]"
                                                     (buffer-name %))
                                   (buffer-list))
      (erase-buffer)
      (insert "another")
      (forge-post-submit))
    (set-buffer review)
    (should (= 2 (length (plist-get fate-review--store :drafts))))))

(ert-deftest frv-test-session-colors-and-copy ()
  "In a file the diff keeps its colors, and a region is the code of one side."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    ;; Magit paints the current section, but here only the heading of a file.
    (frv-test--goto " (setq more 3)" t)
    (magit-section-update-highlight t)
    (should-not (overlays-at (point)))
    (should (overlays-at (oref (fate/review--file-section) start)))
    ;; Over several lines, a region is the lines of the side point is on.
    (frv-test--goto " line 12" t)
    (push-mark (point) t t)
    (frv-test--goto " (setq more 3)" t)
    (activate-mark)
    (should (equal (funcall region-extract-function nil)
                   "line 12\n(setq value 2)\n(setq more 3)"))
    (fate/review--highlight-region (region-beginning) (region-end)
                                   (selected-window) nil)
    (should (equal (mapcar (lambda (ov)
                             (string-trim (buffer-substring-no-properties
                                           (overlay-start ov) (overlay-end ov))))
                           (reverse magit-section--region-overlays))
                   '("line 12" "(setq value 2)" "(setq more 3)")))
    (frv-test--goto " (setq value 1)")
    (should (equal (funcall region-extract-function nil)
                   "line 12\n(setq value 1)"))
    ;; Within a line it is the text it covers, as anywhere.
    (push-mark (point) t t)
    (forward-char 5)
    (should (equal (funcall region-extract-function nil) " (set"))
    (fate/review--highlight-region (region-beginning) (region-end)
                                   (selected-window) nil)
    (should-not magit-section--region-overlays)
    ;; A thread is indented with text, which is not part of what it says:
    ;; point goes past it, and it is neither copied nor highlighted.
    (deactivate-mark)
    (goto-char (point-min))
    (fate/review-next-thread)
    (should (looking-at "● Thread · al · 1 comment"))
    (should (string-match-p "\\` +┃ \\'"
                            (buffer-substring (pos-bol) (point))))
    (setq magit-section-highlight-overlays nil)
    (magit-section-highlight (magit-current-section))
    (should (equal (mapcar (##buffer-substring-no-properties
                            (overlay-start %) (overlay-end %))
                           (reverse magit-section-highlight-overlays))
                   (list "● Thread · al · 1 comment\n"
                         (format-time-string "al %F %R\n"
                                             (date-to-time
                                              "2026-01-01T00:00:00Z"))
                         "why two?\n" "\n")))
    (push-mark (pos-bol) t t)
    (forward-line 3)
    (should (string-match-p
             "\\`● Thread · al · 1 comment\nal [^\n]*\nwhy two\\?\n\\'"
             (funcall region-extract-function nil)))))

(ert-deftest frv-test-session-keys ()
  "Files are a key apart, and a review starts where no pull-request is."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (should (eq (keymap-lookup fate-review-mode-map "M-n")
                'fate/review-next-file))
    ;; Changes are a key apart too, and point stays in its column.
    (frv-test--goto " line 10" t)
    (let ((column (current-column)))
      (execute-kbd-macro (kbd "n"))
      (should (equal (cdr (fate/review--row (point))) '(new 13)))
      (should (= (current-column) column))
      ;; Past the thread, which is not one, to the next file's heading,
      ;; as Magit's n, and into the file, where a line that is gone and
      ;; the one in its place are one.
      (execute-kbd-macro (kbd "n"))
      (should (equal (cdr (fate/review--row (point))) '(new 14)))
      (execute-kbd-macro (kbd "n"))
      (should (string-match-p "\\`○ M g\\.txt" (thing-at-point 'line)))
      (execute-kbd-macro (kbd "n"))
      (should (equal (fate/review--row (point) 'old)
                     (list (fate/review--file "g.txt") 'old 1)))
      (should-error (fate/review-next-change) :type 'user-error)
      ;; Back to where this one begins, its heading, then the ones before.
      (forward-line 1)
      (move-to-column column)
      (execute-kbd-macro (kbd "p"))
      (should (equal (cdr (fate/review--row (point) 'old)) '(old 1)))
      (execute-kbd-macro (kbd "p"))
      (should (string-match-p "\\`○ M g\\.txt" (thing-at-point 'line)))
      (execute-kbd-macro (kbd "p"))
      (should (equal (cdr (fate/review--row (point))) '(new 14)))
      ;; In the first column, which there is the old side: both lines
      ;; are on one row.
      (execute-kbd-macro (kbd "p"))
      (should (equal (cdr (fate/review--row (point))) '(old 13)))
      (execute-kbd-macro (kbd "p"))
      (should (string-match-p "\\`○ M f\\.el" (thing-at-point 'line)))
      (should-error (fate/review-previous-change) :type 'user-error)
      (should (string-match-p "\\`○ M f\\.el" (thing-at-point 'line)))
      ;; Rows reach across the window, so point keeps its column, and
      ;; a short line on the way, a heading too, would not take it out
      ;; of it either.
      (execute-kbd-macro (kbd "n"))
      (move-to-column column)
      (execute-kbd-macro (kbd "n n n"))
      (should (equal (cdr (fate/review--row (point) 'old)) '(old 1)))
      (should (= (current-column) column))
      (execute-kbd-macro (kbd "p p p"))
      (should (equal (cdr (fate/review--row (point))) '(new 13)))
      (move-to-column column)
      (execute-kbd-macro (kbd "n n p p"))
      (should (equal (cdr (fate/review--row (point))) '(new 13)))
      (should (= (current-column) column)))
    ;; From file to file, not stopping at the thread in the first.
    (goto-char (point-min))
    (fate/review-next-file)
    (should (looking-at "○ M f.el"))
    (fate/review-next-file)
    (should (looking-at "○ M g.txt"))
    (should-error (fate/review-next-file) :type 'user-error)
    ;; Back to the heading of the file point is in, then to the one before.
    (frv-test--goto " here" t)
    (fate/review-previous-file)
    (should (looking-at "○ M g.txt"))
    (fate/review-previous-file)
    (should (looking-at "○ M f.el"))
    (should-error (fate/review-previous-file) :type 'user-error)
    ;; With no pull-request at point, one is asked for.
    (kill-buffer review)
    (with-temp-buffer
      (cl-letf (((symbol-function 'forge-current-pullreq) #'ignore)
                ((symbol-function 'forge-read-pullreq) (lambda (_) "P"))
                ((symbol-function 'forge-get-pullreq)
                 (lambda (id) (and (equal id "P") pullreq))))
        (setq review (call-interactively #'fate/review))))
    (should (string-match-p "#7 A change"
                            (with-current-buffer review
                              (fate/review--tab-line))))))

(ert-deftest frv-test-upload-github ()
  "On Github an image is attached, with the token kept off the command line."
  (skip-unless frv-test--usable)
  (let ((repo (forge-github-repository
               :id "R" :owner "o" :name "n"
               :apihost "api.github.com" :githost "github.com"))
        (fate/review-github-image-repo nil)
        sent stdin args)
    (cl-letf (((symbol-function 'ghub--username) (lambda (&rest _) "me"))
              ((symbol-function 'ghub--token) (lambda (&rest _) "sesame"))
              ((symbol-function 'forge--rest)
               (lambda (_obj method resource &rest _)
                 (should (equal (list method resource)
                                '("GET" "/repos/:owner/:repo")))
                 '((id . 42))))
              ((symbol-function 'call-process-region)
               (lambda (_start _end program _delete _buffer _display &rest rest)
                 (should (equal program "curl"))
                 (setq stdin (buffer-string))
                 (setq args rest)
                 (let ((file (substring (cadr (member "--data-binary" rest)) 1)))
                   (setq sent (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally file)
                                (buffer-string))))
                 (erase-buffer)
                 (insert "{\"url\":\"https://github.com/user-attachments/assets/1\"}")
                 0)))
      (should (equal (fate/review--upload repo "shot.png" "\211PNG\0\377")
                     "![image](https://github.com/user-attachments/assets/1)")))
    (should (equal sent "\211PNG\0\377"))
    (should (equal stdin "header = \"Authorization: Bearer sesame\"\n"))
    (should-not (seq-some (##string-match-p "sesame" %) args))
    (should (equal (car (last args))
                   "https://uploads.github.com/user-attachments/assets\
?name=shot.png&content_type=image/png&repository_id=42"))
    (should (member "Content-Type: application/octet-stream" args))))

(ert-deftest frv-test-yank-image ()
  "Yanking uploads an image, unless the clipboard holds text as well."
  (skip-unless frv-test--usable)
  (with-temp-buffer
    (let (targets called)
      (cl-letf (((symbol-function 'gui-get-selection)
                 (lambda (&rest _) targets))
                ((symbol-function 'yank-media)
                 (lambda (&rest _) (setq called 'media)))
                ((symbol-function 'yank)
                 (lambda (&rest _) (setq called 'text))))
        (pcase-dolist (`(,these ,expected)
                       '(([TARGETS image/png] media)
                         ([TARGETS text/html image/png] media)
                         ;; A table cell of a spreadsheet comes with a picture.
                         ([TARGETS UTF8_STRING image/png] text)
                         ([TARGETS text/plain\;charset=utf-8 image/png] text)
                         ([TARGETS UTF8_STRING STRING] text)
                         (nil text)))
          (setq targets these)
          (fate/review-yank)
          (should (eq called expected))))
      (should (eq (keymap-lookup forge-post-mode-map "<remap> <yank>")
                  'fate/review-yank)))))

(ert-deftest frv-test-github-threads-arrive ()
  "The diff does not wait for the threads, which Github places in the
pull-request as it is now, so that is what is shown once they are here."
  (skip-unless frv-test--usable)
  (let ((real (symbol-function 'fate/review--threads)))
    (frv-test--with-review
      (let* ((base (oref pullreq base-rev))
             (head (oref pullreq head-rev))
             asked
             (answer
              (lambda (head)
                (funcall
                 (plist-get asked :callback)
                 `(data
                   (repository
                    (pullRequest
                     (baseRefOid . ,base) (headRefOid . ,head)
                     (reviewThreads
                      ((id . "T") (path . "f.el") (diffSide . "RIGHT")
                       (line . 14) (originalLine . 13)
                       (comments
                        ((databaseId . 1) (author (login . "al"))
                         (body . "hm")
                         (createdAt . "2026-01-01T00:00:00Z"))))))))))))
        (cl-letf (((symbol-function 'fate/review--threads) real)
                  ((symbol-function 'ghub-query)
                   (lambda (_query _variables &rest args)
                     (setq asked args))))
          ;; Forge last pulled before the second commit was pushed.
          (oset pullreq head-rev base)
          (fate/review-refresh)
          (should (string-match-p "↻" (fate/review--header-line)))
          (should-not (string-match-p "(setq more 3)" (buffer-string)))
          (funcall answer head)
          (should (equal (oref pullreq head-rev) head))
          (should-not (string-match-p "↻" (fate/review--header-line)))
          (should (string-match-p
                   "(setq more 3) *\n +┃ ● Thread · al · 1 comment ✦ new\n +┃ al [^\n]*\n +┃ hm"
                   (buffer-string)))
          ;; An answer nobody waits for any more is dropped.
          (fate/review-refresh)
          (let ((late asked))
            (fate/review-refresh)
            (let ((current asked))
              (setq asked late)
              (funcall answer head)
              (setq asked current)))
          (should (string-match-p "↻" (fate/review--header-line)))
          ;; What a fetch does not bring cannot be shown.
          (let (fetched)
            (cl-letf (((symbol-function 'fate/review--git-fetch)
                       (lambda (_repo then) (setq fetched t) (funcall then))))
              (should (string-match-p
                       "#7 is at dddddddd"
                       (ert-with-message-capture said
                         (funcall answer (make-string 40 ?d))
                         said))))
            (should fetched))
          (should (equal (oref pullreq head-rev) head))
          ;; A failure is reported, and what was there stays.
          (fate/review-refresh)
          (should (string-match-p
                   "Cannot fetch review threads: (error http 502)"
                   (ert-with-message-capture said
                     (funcall (plist-get asked :errorback)
                              '(error http 502) nil nil nil)
                     said)))
          (should-not (string-match-p "↻" (fate/review--header-line)))
          (should (string-match-p "● Thread · al · 1 comment"
                                  (buffer-string))))))))

(ert-deftest frv-test-header-line ()
  "The tab line says how the review stands, the header line names the file."
  (skip-unless frv-test--usable)
  (let ((github (cl-find-method 'fate/review--status nil
                                '(forge-github-repository t t)))
        (real (symbol-function 'fate/review--status)))
    (should github)
    (frv-test--with-review
      (should (string-match-p
               "\\` #7 A change · al · topic → main +viewed 0/2 files · \\+3 −2\\'"
               (fate/review--tab-line)))
      ;; In a narrow window it is the title that gives way.
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 61))
                ((oref pullreq title) "A change of many words"))
        (should (string-match-p "\\` #7 A change … · al · topic → main +viewed"
                                (fate/review--tab-line))))
      ;; Above the files, and while the heading of a file is in sight,
      ;; the header line says how the pull-request stands.
      (should (string-match-p
               "\\` open · waiting on bo, di +1 open thread · \\? keys\\'"
               (fate/review--header-line (point-min))))
      (setq fate-review--status '(:ci failed :approved ("bo" "cy")))
      (let ((line (fate/review--header-line (point-min))))
        (should (string-match-p
                 "\\` open · ✗ CI · ✓ bo, cy · waiting on di +1 open thread · "
                 line))
        (should (eq (get-text-property (string-match "✗ CI" line) 'face line)
                    'error)))
      (let ((section (fate/review--section 'fate-review-file-section "g.txt")))
        (should (string-match-p "\\` open · "
                                (fate/review--header-line (oref section start))))
        ;; Then the heading of that file, with what is left to do.
        (let ((line (fate/review--header-line (oref section content))))
          (should (string-match-p
                   "\\` ○ M g.txt  \\+1 −1 · 2/2 +1 open thread · \\? keys\\'"
                   line))
          (should-not (text-property-not-all 0 (length line)
                                             'magit-section nil line))))
      ;; Asked of the forge without waiting, each in its own words.
      (let (asked said)
        (cl-letf (((symbol-function 'ghub-query)
                   (lambda (_query _variables &rest args) (setq asked args)))
                  ((symbol-function 'forge--rest)
                   (lambda (_obj _method resource _params &rest args)
                     (funcall
                      (plist-get args :callback)
                      (if (string-suffix-p "approvals" resource)
                          '((approved_by ((user (username . "dee")))))
                        '((head_pipeline (status . "running"))))))))
          (funcall real repo pullreq (lambda (status) (setq said status)))
          (should-not said)
          (funcall (plist-get asked :callback)
                   '(data
                     (repository
                      (pullRequest
                       (commits (nodes ((commit (statusCheckRollup
                                                 (state . "SUCCESS"))))))
                       (latestOpinionatedReviews
                        (nodes ((state . "APPROVED") (author (login . "bo")))
                               ((state . "CHANGES_REQUESTED")
                                (author (login . "cy")))))))))
          (should (equal said '(:ci success :approved ("bo") :changes ("cy"))))
          (funcall real
                   (forge-gitlab-repository
                    :id "R" :owner "o" :name "n"
                    :apihost "gitlab.com/api/v4" :githost "gitlab.com")
                   pullreq (lambda (status) (setq said status)))
          (should (equal said '(:ci running :approved ("dee")))))))))

(ert-deftest frv-test-pictures ()
  "Images the forge keeps and diagrams are shown below their comment."
  (skip-unless frv-test--usable)
  (should (equal (fate/review--media
                  "see ![shot](https://github.com/user-attachments/assets/1)\r
<img width=\"10\" alt=\"x\" src=\"/uploads/0123abcd/a b.png\">\r
```mermaid\r\ngraph TD\r\n  A --> B\r\n```\r\n```elisp\n(a)\n```")
                 '((image "https://github.com/user-attachments/assets/1")
                   (image "/uploads/0123abcd/a b.png")
                   (mermaid "graph TD\r\n  A --> B\r\n"))))
  (let ((github (forge-github-repository
                 :id "R" :owner "o" :name "n"
                 :apihost "api.github.com" :githost "github.com"))
        (gitlab (forge-gitlab-repository
                 :id "R" :owner "group" :name "n"
                 :apihost "gitlab.example/api/v4" :githost "gitlab.example"))
        (fate-review--media (make-hash-table :test #'equal))
        fetched)
    (cl-letf (((symbol-function 'ghub--username) (lambda (&rest _) "me"))
              ((symbol-function 'ghub--token) (lambda (&rest _) "sesame"))
              ((symbol-function 'fate/review--download)
               (lambda (url header then) (setq fetched (list url header then)))))
      ;; The token only goes to the forge, and nobody else is asked at all.
      (should (equal (fate/review--image-request
                      github "https://github.com/user-attachments/assets/1")
                     '("https://github.com/user-attachments/assets/1"
                       . "Authorization: Bearer sesame")))
      (should (equal (fate/review--image-request
                      github "https://user-images.githubusercontent.com/1/a.png")
                     '("https://user-images.githubusercontent.com/1/a.png")))
      (should-not (fate/review--image-request github "https://evil.example/a.png"))
      (should-not (fate/review--image-request github "http://github.com/a.png"))
      (should (equal (fate/review--image-request gitlab "/uploads/0123abcd/a.png")
                     '("https://gitlab.example/api/v4/projects/group%2Fn/uploads/0123abcd/a.png"
                       . "PRIVATE-TOKEN: sesame")))
      (should (fate/review--image-request
               gitlab "https://gitlab.example/group/n/uploads/0123abcd/a.png"))
      (should-not (fate/review--image-request
                   gitlab "https://evil.example/uploads/0123abcd/a.png"))
      ;; Markup is hidden, the end of its line is not.
      (cl-letf (((symbol-function 'fate/review--fontify)
                 (lambda (text) (propertize text 'invisible t))))
        (let ((text (fate/review--markdown "```\ncode" 40)))
          (should (get-text-property 0 'invisible text))
          (should-not (get-text-property 3 'invisible text))))
      ;; What nobody is asked for is not marked.  The rest is marked
      ;; where it is written, and fetched once.
      (cl-letf (((symbol-function 'display-graphic-p) #'always)
                ((symbol-function 'fate/review--fontify) #'identity))
        (should (equal (fate/review--markdown
                        "a ![x](https://evil.example/a.png) b" 40 github)
                       "a ![x](https://evil.example/a.png) b"))
        (should-not fetched)
        (let* ((url "https://github.com/user-attachments/assets/1")
               (body (format "see ![shot](%s) here" url))
               (text (fate/review--markdown body 80 github)))
          (should (equal (substring-no-properties text)
                         (format "see ▨ ![shot](%s) here" url)))
          (should-not (get-text-property 3 'fate-review-picture text))
          (should (equal (get-text-property 4 'fate-review-picture text) url))
          (should (equal (get-text-property (+ 13 (length url))
                                            'fate-review-picture text)
                         url))
          (should-not (get-text-property (+ 14 (length url))
                                         'fate-review-picture text))
          (should (equal (take 2 fetched)
                         (list url "Authorization: Bearer sesame")))
          (should (eq (gethash url fate-review--media) 'pending))
          (let ((then (nth 2 fetched)))
            (setq fetched nil)
            (fate/review--markdown body 80 github)
            (should-not fetched)
            (funcall then "bytes")
            (should (equal (gethash url fate-review--media)
                           '(nil . "bytes")))
            ;; RET on it shows it in a buffer of its own.
            (puthash url '(svg . "<svg/>") fate-review--media)
            (with-temp-buffer
              (insert text)
              (goto-char 6)
              (save-window-excursion
                (fate/review-visit)
                (should (equal (buffer-name) "*forge-review-picture*"))
                (should (equal (plist-get (cdr (get-text-property
                                                (point) 'display))
                                          :data)
                               "<svg/>"))
                (kill-buffer)))))))))

(ert-deftest frv-test-gitlab-revs ()
  "Forge stores no commits for a merge-request, so Gitlab is asked for them."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (kill-buffer review)
    (let ((base (oref pullreq base-rev))
          (head (oref pullreq head-rev)))
      (setq repo (forge-gitlab-repository
                  :id "R" :owner "o" :name "n"
                  :apihost "gitlab.com/api/v4" :githost "gitlab.com"))
      (oset pullreq base-rev nil)
      (oset pullreq head-rev nil)
      (cl-letf (((symbol-function 'forge--rest)
                 (lambda (_obj method resource &rest _)
                   (push (list method resource) frv-test--requests)
                   `((diff_refs (start_sha . ,base) (head_sha . ,head))))))
        (setq review (fate/review pullreq)))
      (should (equal frv-test--requests
                     '(("GET" "/projects/:project/merge_requests/:number"))))
      (should (equal (oref pullreq head-rev) head))
      (should (string-match-p "(setq more 3)"
                              (with-current-buffer review (buffer-string))))
      ;; A commit that was never fetched is named instead of given to git.
      (oset pullreq head-rev (make-string 40 ?d))
      (should (string-match-p
               "dddddddd"
               (cadr (should-error (fate/review pullreq) :type 'user-error)))))))

(ert-deftest frv-test-session-gitlab ()
  "On Gitlab a review is draft notes that are published together."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (kill-buffer review)
    (setq repo (forge-gitlab-repository
                :id "R" :owner "o" :name "n"
                :apihost "gitlab.com/api/v4" :githost "gitlab.com"))
    (setq review (fate/review pullreq))
    (set-buffer review)
    (frv-test--goto " (setq value 1)")
    (forward-char 2)
    (fate/review-comment)
    (frv-test--write "old remark")
    (set-buffer review)
    (frv-test--goto " line 12" t)
    (push-mark (point) t t)
    (frv-test--goto " (setq more 3)" t)
    (activate-mark)
    (fate/review-comment)
    (frv-test--write "range remark")
    (set-buffer review)
    (goto-char (point-min))
    (fate/review-next-thread)
    (while (plist-get (fate/review--thread-at-point) :draft)
      (fate/review-next-thread))
    (fate/review-comment)
    (frv-test--write "a reply")
    (set-buffer review)
    ;; Each draft went up on saving, as on Gitlab's page.
    (should (equal (mapcar (##plist-get % :note-id)
                           (plist-get fate-review--store :drafts))
                   '(1 2 3)))
    (fate/review-submit)
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (_prompt choices &rest _)
                 (should (equal (mapcar #'car choices) '(?c ?a ?r)))
                 (assq ?a choices))))
      (frv-test--write "all in all"))
    (set-buffer review)
    (should-not (plist-get fate-review--store :drafts))
    (let* ((requests (reverse frv-test--requests))
           (notes "/projects/:project/merge_requests/:number/draft_notes")
           (base (oref pullreq base-rev))
           (head (oref pullreq head-rev))
           (code (lambda (old new) (format "%s_%d_%d" (sha1 "f.el") old new))))
      (should (equal (mapcar (##take 2 %) requests)
                     `(("POST" ,notes) ("POST" ,notes) ("POST" ,notes)
                       ("POST" ,notes)
                       ("POST" ,(concat notes "/bulk_publish"))
                       ("POST" "/projects/:project/merge_requests/:number/approve"))))
      (should (equal (nth 2 (nth 0 requests))
                     `((note . "old remark")
                       (position (position_type . "text")
                                 (base_sha . ,base) (start_sha . ,base)
                                 (head_sha . ,head)
                                 (new_path . "f.el") (old_path . "f.el")
                                 (old_line . 13)
                                 ;; A draft note without a range is an
                                 ;; internal server error.
                                 (line_range
                                  (start (line_code . ,(funcall code 13 13))
                                         (type . "old") (old_line . 13))
                                  (end (line_code . ,(funcall code 13 13))
                                       (type . "old") (old_line . 13)))))))
      (should (equal (nth 2 (nth 1 requests))
                     `((note . "range remark")
                       (position
                        (position_type . "text")
                        (base_sha . ,base) (start_sha . ,base)
                        (head_sha . ,head)
                        (new_path . "f.el") (old_path . "f.el")
                        (new_line . 14)
                        (line_range
                         (start (line_code . ,(funcall code 12 12))
                                (type . "old")
                                (old_line . 12) (new_line . 12))
                         (end (line_code . ,(funcall code 14 14))
                              (type . "new")
                              (new_line . 14)))))))
      (should (equal (nth 2 (nth 2 requests))
                     '((note . "a reply") (in_reply_to_discussion_id . 11))))
      (should (equal (nth 2 (nth 3 requests)) '((note . "all in all")))))))

(ert-deftest frv-test-session-gitlab-request-changes ()
  "On Gitlab changes are requested while publishing the draft notes."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (kill-buffer review)
    (setq repo (forge-gitlab-repository
                :id "R" :owner "o" :name "n"
                :apihost "gitlab.com/api/v4" :githost "gitlab.com"))
    (setq review (fate/review pullreq))
    (set-buffer review)
    (fate/review-submit)
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (_prompt choices &rest _) (assq ?r choices))))
      (frv-test--write "needs work"))
    (let ((notes "/projects/:project/merge_requests/:number/draft_notes"))
      (should (equal (reverse frv-test--requests)
                     `(("POST" ,notes ((note . "needs work")))
                       ("POST" ,(concat notes "/bulk_publish")
                        ((reviewer_state . "requested_changes")))))))))

(ert-deftest frv-test-session-gitlab-error ()
  "Drafts written offline are sent on submitting; a server error once more."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (kill-buffer review)
    (setq repo (forge-gitlab-repository
                :id "R" :owner "o" :name "n"
                :apihost "gitlab.com/api/v4" :githost "gitlab.com"))
    (setq review (fate/review pullreq))
    (set-buffer review)
    (let ((fails '(("one" . 1) ("two" . 2))))
      (cl-letf (((symbol-function 'forge--rest)
                 (cl-function
                  (lambda (_obj method resource &optional params
                                &key errorback &allow-other-keys)
                    (if errorback
                        (funcall errorback '(error "offline")) ;no network
                      (push (list method resource params) frv-test--requests)
                      (let ((fail (assoc (alist-get 'note params) fails)))
                        (when (and fail (> (cdr fail) 0))
                          (cl-decf (cdr fail))
                          (signal 'ghub-http-error
                                  (list 500 "Internal" "u" nil))))))))
                ((symbol-function 'read-multiple-choice)
                 (lambda (_prompt choices &rest _) (assq ?c choices))))
        (dolist (remark '("one" "two" "three"))
          (frv-test--goto " (setq more 3)" t)
          (fate/review-comment)
          (frv-test--write remark)
          (set-buffer review))
        (should (= fate-review--sending 0))
        (should-not (seq-some (##plist-get % :note-id)
                              (plist-get fate-review--store :drafts)))
        (fate/review-submit)
        (should-error (frv-test--write "") :type 'ghub-http-error)))
    (set-buffer review)
    ;; "one" went through when tried again, "two" failed twice.
    (should (equal (mapcar (##plist-get % :body)
                           (plist-get fate-review--store :drafts))
                   '("two" "three")))
    (should (equal (mapcar (##alist-get 'note (nth 2 %))
                           (reverse frv-test--requests))
                   '("one" "one" "two" "two")))))

(ert-deftest frv-test-session-gitlab-upload ()
  "An uploaded draft is changed and deleted on Gitlab along with it."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (kill-buffer review)
    (setq repo (forge-gitlab-repository
                :id "R" :owner "o" :name "n"
                :apihost "gitlab.com/api/v4" :githost "gitlab.com"))
    (setq review (fate/review pullreq))
    (set-buffer review)
    (let ((notes "/projects/:project/merge_requests/:number/draft_notes"))
      (dolist (remark '("first" "second"))
        (frv-test--goto " (setq more 3)" t)
        (fate/review-comment)
        (frv-test--write remark)
        (set-buffer review))
      (frv-test--goto "first")
      (fate/review-comment)
      (frv-test--write "first, better")
      (set-buffer review)
      (should (equal (car frv-test--requests)
                     `("PUT" ,(concat notes "/1") ((note . "first, better")))))
      (frv-test--goto "second")
      ;; Deleting it on Gitlab fails: it is deleted before submitting.
      (cl-letf* ((rest (symbol-function 'forge--rest))
                 ((symbol-function 'forge--rest)
                  (cl-function
                   (lambda (obj method resource &optional params
                                &rest keys &key errorback &allow-other-keys)
                     (if (and errorback (equal method "DELETE"))
                         (funcall errorback '(error "offline"))
                       (apply rest obj method resource params keys)))))
                 ((symbol-function 'y-or-n-p) #'always))
        (fate/review-delete-draft))
      (should (equal (plist-get fate-review--store :orphans) '(2)))
      (setq frv-test--requests nil)
      (fate/review-submit)
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (_prompt choices &rest _) (assq ?c choices))))
        (frv-test--write ""))
      (set-buffer review)
      (should-not (plist-get fate-review--store :orphans))
      (should-not (plist-get fate-review--store :drafts))
      ;; The draft that is left was sent as it is now: no request for it.
      (should (equal (mapcar (##take 2 %) (reverse frv-test--requests))
                     `(("DELETE" ,(concat notes "/2"))
                       ("POST" ,(concat notes "/bulk_publish"))))))))

(ert-deftest frv-test-session-resize ()
  "The diffs are rendered again for a window that changed its width."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (set-frame-width nil 200)
    (delete-other-windows)
    (switch-to-buffer review)
    (fate/review-refresh)
    (let ((wide fate-review--width)
          (timers (copy-sequence timer-idle-list)))
      (frv-test--goto " (setq more 3)" t)
      (should (> (current-column) 90))
      (fate/review--fit (selected-window))
      (should (equal timer-idle-list timers)) ;nothing to do
      (split-window-right)
      (fate/review--fit (selected-window))
      (let ((timer (car (seq-difference timer-idle-list timers))))
        (should timer)
        (cancel-timer timer)
        (apply (timer--function timer) (timer--args timer)))
      (should (< fate-review--width (/ wide 2)))
      (should (= fate-review--width (1- (window-body-width))))
      ;; Point is on the same line, and that fits into the window now.
      (should (equal (cdr (fate/review--row (point))) '(new 14)))
      (end-of-line)
      (should (< (current-column) (window-body-width))))))

(ert-deftest frv-test-session-files ()
  "Viewed marks, resolving, visiting and moving between threads."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    ;; Viewed: folded, counted, remembered, and moved on to the next file.
    (frv-test--goto " (setq value 2)" t)
    (fate/review-toggle-viewed)
    (should (looking-at "○ M g.txt"))
    (should (string-match-p "viewed 1/2" (fate/review--tab-line)))
    (let ((section (fate/review--section 'fate-review-file-section "f.el")))
      (should (oref section hidden))
      (should (string-prefix-p "✓ M f.el"
                               (buffer-substring (oref section start)
                                                 (oref section content)))))
    (kill-buffer review)
    (setq review (fate/review pullreq))
    (set-buffer review)
    (should (oref (fate/review--section 'fate-review-file-section "f.el")
                  hidden))
    ;; A viewed file's threads are not inserted until it is opened, which
    ;; moving to one of them does, either way.
    (dolist (backward '(nil t))
      (kill-buffer review)
      (setq review (fate/review pullreq))
      (set-buffer review)
      (goto-char (if backward (point-max) (point-min)))
      (fate/review-next-thread backward)
      (should (equal (plist-get (fate/review--thread-at-point) :id) "T1")))
    (goto-char (oref (fate/review--section 'fate-review-file-section "f.el")
                     start))
    (fate/review-toggle-viewed)
    (should (string-match-p "viewed 0/2" (fate/review--tab-line)))
    (should-not (oref (fate/review--section 'fate-review-file-section "f.el")
                      hidden))
    ;; Resolving does not fetch anything, and folds the thread.
    (goto-char (point-min))
    (fate/review-next-thread)
    (cl-letf (((symbol-function 'fate/review--threads)
               (lambda (&rest _) (error "Fetched the threads again"))))
      (fate/review-toggle-resolved)
      (should (equal (car frv-test--requests) '(resolve "T1" t)))
      (should (plist-get (fate/review--thread-at-point) :resolved))
      (should (looking-at "✓ Resolved"))
      (should (oref (magit-current-section) hidden))
      (should-error (fate/review-next-thread) :type 'user-error)
      (fate/review-toggle-resolved)
      (should (equal (car frv-test--requests) '(resolve "T1" nil)))
      (should (looking-at "● Thread"))
      (should-not (oref (magit-current-section) hidden))
      ;; A folded body does not indent the row below it: redisplay takes
      ;; the prefix of a line from its first character, hidden or not.
      (should-not (get-text-property (oref (magit-current-section) content)
                                     'line-prefix)))
    ;; The new side is the real file, since this worktree has the head
    ;; checked out; the old side is a blob of the merge base.
    (frv-test--goto " (setq more 3)" t)
    (fate/review-visit)
    (should (equal buffer-file-name (expand-file-name "f.el" dir)))
    (should (= (line-number-at-pos) 14))
    (should (eq (window-buffer) (current-buffer)))
    (should (one-window-p))
    (set-buffer review)
    (frv-test--goto " (setq value 1)")
    (forward-char 2)
    (fate/review-visit)
    (should-not buffer-file-name)
    (should (equal (buffer-substring (pos-bol) (pos-eol)) "(setq value 1)"))
    (should (= (line-number-at-pos) 13))))

;; Where the grammars are missing only the fallback is tested (CI).
(ert-deftest frv-test-fontify ()
  "Markup is hidden but kept, links take no keys, and Forge is the fallback."
  (skip-unless frv-test--usable)
  (let* ((body "see **this** and [that](https://example.com/x)")
         (text (fate/review--fontify body)))
    (should (equal (substring-no-properties text) body))
    (should (get-text-property 6 'font-lock-face text))
    (should (get-text-property 4 'invisible text))
    (should-not (get-text-property 4 'invisible (fate/review--fontify "plain")))
    (should-not (text-property-not-all 0 (length text) 'category nil text))
    (should-not (text-property-not-all 0 (length text) 'keymap nil text)))
  (cl-letf (((symbol-function 'font-lock-ensure)
             (lambda (&rest _) (error "No tree-sitter today")))
            ((symbol-function 'forge--fontify-markdown) #'upcase))
    (should (equal (fate/review--fontify "as forge does") "AS FORGE DOES"))))

;; ponytail: timings are not tested; the script that measured them on a
;; real merge-request is not kept, write one when this gets slow again.
(ert-deftest frv-test-session-speed ()
  "Files share a run of git for their texts, and a description is
fontified once."
  (skip-unless frv-test--usable)
  (frv-test--with-review
    (let ((files (fate/review--diff pullreq))
          (runs 0))
      (clrhash fate-review--rendered)
      (setq fate-review--compared nil)
      (cl-letf* ((real (symbol-function 'call-process-region))
                 ((symbol-function 'call-process-region)
                  (lambda (&rest args) (incf runs) (apply real args)))
                 (fate-review--files files))
        (mapc #'fate/review--rows files))
      (should (= runs 1)))
    ;; Its first lines once, and then never again.
    (let ((fontified 0))
      (cl-letf (((symbol-function 'fate/review--fontify)
                 (lambda (text) (incf fontified) text)))
        (oset pullreq body "A description nobody else has.")
        (fate/review--refresh)
        (should (= fontified 1))
        (should (string-match-p "nobody else has" (buffer-string)))
        (fate/review--refresh)
        (fate/review--update "f.el")
        (should (string-match-p "nobody else has" (buffer-string)))
        (should (= fontified 1))
        ;; Of a long one the first lines are shown, the others when asked.
        (oset pullreq body (mapconcat (##format "para %d" %)
                                      (number-sequence 1 10) "\n\n"))
        (fate/review--refresh)
        (should (string-prefix-p
                 (concat "Description · 19 lines\npara 1\n\npara 2\n\npara 3\n"
                         "… 14 more lines, d to read them\n\n")
                 (buffer-string)))
        (should (= fontified 2))
        (goto-char (point-max))
        (fate/review-description)
        (should (bobp))
        (should (= fontified 3))
        (should (string-match-p "more lines, d to read them\npara 4\n"
                                (buffer-string)))
        (should (string-match-p "para 10\n\n" (buffer-string)))))))

;;; test-fate-review.el ends here

(ert-deftest frv-test-codediff ()
  "Codediff pairs lines as VS Code does, wraps at words, shows git's lines."
  (skip-unless (and frv-test--usable (require 'codediff-core nil t)
                    (ignore-errors (codediff--load) t)))
  (let* ((lines (make-hash-table :test #'equal))
         (file (list :path "x.txt" :lines lines))
         (old "a\nb\nc\nd\ne\nf\ng\nh\ni\nj\nk\n")
         (new (concat "a\nB\nc\nd\ne\nf\ng\nh\ni\nj\nk\n"
                      "lots of words that do not fit in a column\n"))
         (fate/review-context 2)
         (texts (lambda (hunks)
                  (mapcar (##mapcar (pcase-lambda (`(,o ,n ,c ,ot ,nt . ,_))
                                      (list o n c (and ot (substring-no-properties ot))
                                            (and nt (substring-no-properties nt))))
                                    (cdr %))
                          hunks))))
    ;; A change, the lines around it; the line added at the end, but
    ;; not the empty one codediff sees after it.
    (should (equal (funcall texts (fate/review--compare file (list old new)))
                   '(((0 0 nil "a" "a") (1 1 t "b" "B") (2 2 nil "c" "c")
                      (3 3 nil "d" "d"))
                     ((9 9 nil "j" "j") (10 10 nil "k" "k")
                      (nil 11 t nil "lots of words that do not fit in a column")))))
    ;; Git's colors say what was moved, from another file or this one.
    (let ((file (append (list :patch "@@ -2 +2 @@\n\e[1;35m-b\e[m\n\e[1;32m+B\e[m")
                        file)))
      ;; Removed b was moved, added B not.
      (should (equal (nth 5 (nth 2 (car (fate/review--compare file (list old new)))))
                     '(t))))
    ;; A raw byte, of text not valid in its encoding, is one character
    ;; to codediff too: what changed after it is marked, not before.
    (let* ((raw (lambda (s) (decode-coding-string s 'utf-8)))
           (row (seq-find #'caddr (cdar (fate/review--compare
                                         file (list (funcall raw "\251a\n")
                                                    (funcall raw "\251b\n")))))))
      (should-not (memq 'fate-review-added-refine
                        (ensure-list (get-text-property 0 'font-lock-face (nth 4 row)))))
      (should (memq 'fate-review-added-refine
                    (ensure-list (get-text-property 1 'font-lock-face (nth 4 row))))))
    ;; Hunks that are all in the same function are all shown.
    (should (equal (mapcar #'length
                           (fate/review--compare
                            (append '(:headers ((9 . "a") (1 . "a"))) file)
                            (list old new)))
                   '(5 4)))
    ;; And what git shows, which can be commented on.
    (puthash '(old . 7) '(?\s 7 7 "g") lines)
    (let* ((hunks (fate/review--compare
                   (append '(:headers ((8 . "(defun g ()"))) file)
                   (list old new)))
           (rows (fate/review--lay-out hunks 60))
           (text (##substring-no-properties (car %))))
      (should (equal (mapcar (##car (cadr %)) hunks) '(0 6 9)))
      ;; Each hunk after the first is introduced by where it begins, and
      ;; by what git names the hunk of git's it is in.
      (should (equal (mapcar (##string-trim-right (funcall text %))
                             (seq-remove #'cadr rows))
                     '("     ⋯" "     ⋯ (defun g ()")))
      ;; A name that changed too is only a hint, not marked as changed.
      (let* ((name (propertize "(defun g ()" 'font-lock-face
                               '(font-lock-keyword-face fate-review-removed-refine)))
             (band (car (car (fate/review--lay-out
                              `((,name (5 5 nil "a" "a"))) 60)))))
        (should (equal (get-text-property 0 'font-lock-face name)
                       '(font-lock-keyword-face fate-review-removed-refine)))
        (should-not (seq-some (##memq 'fate-review-removed-refine
                                      (ensure-list (get-text-property
                                                    % 'font-lock-face band)))
                              (number-sequence 0 (1- (length band))))))
      ;; A name the band before said is not said again: the header line
      ;; finds it on the rows.
      (let ((rows (fate/review--lay-out '(("class A" (5 5 nil "a" "a"))
                                          ("class A" (9 9 nil "b" "b")))
                                        60)))
        (should (equal (mapcar (##string-trim-right (funcall text %))
                               (seq-remove #'cadr rows))
                       '("     ⋯ class A" "     ⋯")))
        (with-temp-buffer
          (insert "heading\n")
          (dolist (row rows) (insert (car row) "\n"))
          (should-not (fate/review--hunk-name 1 1))
          (should (equal (fate/review--hunk-name (1- (point-max)) 1) "class A"))))
      ;; Both sides on one line, the new one at the middle.
      (should (equal (nth 1 (nth 1 rows)) '(2 . 2)))
      (should (string-match-p "\\`     2 b +2 B *\\'" (funcall text (nth 1 rows))))
      (should (= (next-single-property-change 0 'fate-review-right (car (nth 1 rows)))
                 (length "     2 b ")))
      ;; A long line goes on below, at a word.
      (pcase-let ((`(,first ,second) (last rows 2)))
        (should (equal (cdr first) '((nil . 12) nil)))
        (should (equal (cdr second) '((nil . 12) t)))
        (should (string-match-p "  12 lots of words that do\\'"
                                (string-trim-right (funcall text first))))
        (should (string-match-p "\\`  +not fit in a column\\'"
                                (string-trim-right (funcall text second))))))))

(ert-deftest frv-test-checkout-and-worktree-place ()
  "RET checks out here when nothing is lost, else in .worktree/, unseen."
  (skip-unless frv-test--usable)
  (let* ((dir (file-name-as-directory
               (file-truename (make-temp-file "frv-place" t))))
         (default-directory dir)
         (process-environment
          (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                    "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                  process-environment)))
    (unwind-protect
        (progn
          (call-process "git" nil nil nil "init" "-q" "-b" "main")
          (write-region "a\n" nil "f.txt")
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-qm" "one")
          (should (fate/review--checkout-safe-p))
          (write-region "b\n" nil "f.txt")
          (should-not (fate/review--checkout-safe-p))
          (call-process "git" nil nil nil "checkout" "-q" "f.txt")
          ;; Detached on a commit no ref has would leave it dangling.
          (call-process "git" nil nil nil "checkout" "-q" "--detach")
          (should (fate/review--checkout-safe-p))
          (call-process "git" nil nil nil "commit" "-q" "--allow-empty" "-m" "x")
          (should-not (fate/review--checkout-safe-p))
          (call-process "git" nil nil nil "checkout" "-q" "main")
          (write-region "# mine" nil ".git/info/exclude")
          (let ((pullreq (forge-pullreq :id "P" :number 7 :head-ref "fix/it")))
            (should (equal (fate/review--worktree-directory pullreq)
                           (expand-file-name ".worktree/7-fix-it" dir)))
            (fate/review--worktree-directory pullreq)
            (should (equal (with-temp-buffer
                             (insert-file-contents ".git/info/exclude")
                             (buffer-string))
                           "# mine\n/.worktree/\n"))
            (make-directory ".worktree/7-fix-it" t)
            (write-region "x" nil ".worktree/7-fix-it/y")
            (should-not (magit-git-string "status" "--porcelain"))))
      (delete-directory dir t))))

(ert-deftest frv-test-local-review ()
  "Local changes, committed or not, are reviewed and handed to an agent."
  (skip-unless frv-test--usable)
  (let* ((root (file-name-as-directory
                (file-truename (make-temp-file "frv-local" t))))
         (origin (concat root "origin/"))
         (dir (concat root "clone/"))
         (default-directory root)
         (process-environment
          (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                    "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                  process-environment))
         (magit-display-buffer-function #'display-buffer)
         (forge-database-file (concat root "forge.sqlite"))
         (prompts nil)
         (fate/review-agent (lambda (prompt) (push (cons default-directory prompt)
                                                   prompts)))
         review)
    (unwind-protect
        (progn
          (make-directory origin)
          (let ((default-directory origin))
            (call-process "git" nil nil nil "init" "-q" "-b" "main")
            (write-region "one\ntwo\n" nil "a.txt")
            (call-process "git" nil nil nil "add" ".")
            (call-process "git" nil nil nil "commit" "-qm" "one"))
          (call-process "git" nil nil nil "clone" "-q" origin dir)
          (let ((default-directory dir))
            (write-region "one\nTWO\n" nil "a.txt")
            (call-process "git" nil nil nil "commit" "-qam" "unpushed")
            (write-region "staged\n" nil "s.txt")
            (call-process "git" nil nil nil "add" "s.txt")
            (write-region "one\nTWO\nthree\n" nil "a.txt")
            (write-region "new\n" nil "u.txt")
            (let ((index (magit-git-string "write-tree")))
              (setq review (fate/review-local "origin/main"))
              (set-buffer review)
              (while fate-review--pending
                (fate/review--render-pending review))
              ;; The index is as it was.
              (should (equal (magit-git-string "write-tree") index)))
            (should (equal (mapcar (##plist-get % :path) fate-review--files)
                           '("a.txt" "s.txt" "u.txt")))
            (should (string-match-p "local 1 commit and"
                                    (fate/review--tab-line)))
            (should (string-match-p "main → origin/main" (fate/review--tab-line)))
            (should-not (string-match-p "thread" (fate/review--header-line)))
            ;; The same tree is the same commit.
            (should (equal (oref forge-buffer-topic head-rev)
                           (fate/review--snapshot)))
            ;; A comment is written in a plain buffer, and kept as a draft.
            (frv-test--goto "three" t)
            (fate/review-comment)
            (with-current-buffer (seq-find (##buffer-local-value
                                             'fate-review-note-mode %)
                                           (buffer-list))
              (insert "count to four")
              (fate/review-note-done))
            (set-buffer review)
            (should (string-match-p "✎ 1 for the agent" (fate/review--header-line)))
            (should (string-match-p "count to four" (buffer-string)))
            ;; RET is the working tree itself.
            (frv-test--goto "three" t)
            (save-window-excursion
              (fate/review-visit)
              (should (equal buffer-file-name (expand-file-name "a.txt" dir)))
              (should (= (line-number-at-pos) 3))
              (kill-buffer))
            ;; Handed to the agent, the draft is done with.
            (goto-char (point-min))
            (search-forward "count to four")
            (fate/review-send-to-agent)
            (pcase-let ((`(,where . ,prompt) (car prompts)))
              (should (equal where dir))
              (should (string-match-p "since origin/main" prompt))
              (should (string-match-p "## a.txt:3\n```\nthree\n```\n.*: count to four"
                                      prompt)))
            (should-not (plist-get fate-review--store :drafts))
            (should-not (string-match-p "count to four" (buffer-string)))
            ;; Point stays on the line it was about.
            (should (equal (get-text-property (pos-bol) 'fate-review-row) '(nil . 3)))
            ;; g takes the working tree as it is now.
            (write-region "one\nTWO\nthree\nfour\n" nil "a.txt")
            (fate/review-refresh)
            (should (string-match-p "four" (buffer-string)))
            ;; And so does coming back to it, edited meanwhile or not.
            (write-region "one\nTWO\nthree\nfive\n" nil "a.txt")
            (set-window-buffer (selected-window) review)
            (fate/review--catch-up (selected-window))
            (should (string-match-p "five" (buffer-string)))
            ;; A line that is gone leaves point on the next one, not at the top.
            (frv-test--goto "three" t)
            (let ((where (fate/review--where)))
              (setf (nth 2 where) '(nil . 2.5))
              (goto-char (point-min))
              (fate/review--goto where)
              (should (equal (get-text-property (pos-bol) 'fate-review-row) '(nil . 3))))
            (let ((tick (buffer-modified-tick)))
              (fate/review--catch-up (selected-window))
              (should (= tick (buffer-modified-tick))))))
      (when (buffer-live-p review) (kill-buffer review))
      (delete-directory root t))))

(ert-deftest frv-test-one-sided-layout ()
  "A file only on one side takes the whole width, on that side."
  (skip-unless frv-test--usable)
  (pcase-let ((`((,added ,row)) (fate/review--lay-out
                                '((nil (nil 0 t nil "abc" nil))) 100 'new))
              (`((,removed ,_)) (fate/review--lay-out
                                 '((nil (0 nil t "abc" nil nil))) 100 'old)))
    (should (equal row '(nil . 1)))
    (should (string-prefix-p "     1 abc" added))
    (should (get-text-property 0 'fate-review-right added))
    (should (string-prefix-p "     1 abc" removed))
    (should-not (text-property-any 0 (length removed) 'fate-review-right t
                                   removed))))

(ert-deftest frv-test-claude-desktop ()
  "The app gets the prompt and the folder, and a file for what it would cut."
  (skip-unless frv-test--usable)
  (let ((default-directory "/src/a b/") (IS-MAC t) kill-ring url)
    (cl-letf (((symbol-function 'call-process)
               (lambda (program &rest args)
                 (should (equal program "open"))
                 (setq url (car (last args)))))
              ((symbol-function 'kill-new) (lambda (text) (push text kill-ring))))
      (fate/review-agent-claude-desktop "é & b=1\n#2")
      (should (equal url "claude://code/new?folder=%2Fsrc%2Fa%20b&q=%C3%A9%20%26%20b%3D1%0A%232"))
      (let ((long (make-string 14001 ?é)))
        (fate/review-agent-claude-desktop long)
        (should (equal (car kill-ring) long))
        (let ((prompt (url-unhex-string (cadr (split-string url "&q=")))))
          (should (string-match "\\`Read \\(.+\\.md\\) and do" prompt))
          (let ((file (match-string 1 prompt)))
            (unwind-protect
                (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                               long))
              (delete-file file))))))))
