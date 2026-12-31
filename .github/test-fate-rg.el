;;; test-fate-rg.el --- Tests for fate/rg -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when rg is not installed (CI).

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(defconst frg-test--usable (executable-find "rg"))
(when frg-test--usable (require 'fate-rg))

(defvar frg-test--dir nil "Temp dir of the running test.")

(defmacro frg-test--with-files (files &rest body)
  "Write FILES, an alist of (NAME . BYTES), into a temp dir bound to `dir'."
  (declare (indent 1))
  `(let* ((frg-test--dir (file-name-as-directory (make-temp-file "frg test " t)))
          (dir frg-test--dir))
     (skip-unless frg-test--usable)
     (unwind-protect
         (progn
           (pcase-dolist (`(,name . ,bytes) ,files)
             (let ((f (expand-file-name name dir))
                   (coding-system-for-write 'no-conversion))
               (make-directory (file-name-directory f) t)
               (with-temp-file f (set-buffer-multibyte nil) (insert bytes))))
           ,@body)
       (dolist (b (buffer-list))
         (when (string-prefix-p dir (or (buffer-file-name b) ""))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(defun frg-test--bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (expand-file-name file frg-test--dir))
    (buffer-string)))

(defun frg-test--enc (string coding)
  (encode-coding-string string coding))

(defun frg-test--wait ()
  (with-timeout (10 (error "Search timed out"))
    (while (equal fate-rg--status "searching...")
      (accept-process-output nil 0.05))))

(cl-defun frg-test--search (keyword &key replace regexp case word include exclude before after)
  (setq fate-rg--keyword keyword
        fate-rg--before before
        fate-rg--after after
        fate-rg--dir frg-test--dir
        fate-rg--replace replace
        fate-rg--regexp regexp
        fate-rg--case case
        fate-rg--word word
        fate-rg--include include
        fate-rg--exclude exclude)
  (fate/rg--search)
  (frg-test--wait)
  (should-not fate-rg--status))

(defun frg-test--replace-all ()
  (fate/rg--replace fate-rg--results)
  (frg-test--wait))

(defun frg-test--count ()
  (apply #'+ (mapcar (lambda (f) (length (cdr f))) fate-rg--results)))

(defun frg-test--labels ()
  (mapcan (lambda (f)
            (mapcar (lambda (m) (substring-no-properties
                                 (fate/rg--preview (nth 2 m) (nth 3 m))))
                    (cdr f)))
          fate-rg--results))

(ert-deftest frg-capture-groups ()
  (frg-test--with-files `(("a.txt" . ,(frg-test--enc "foo_bar = 1\n  中文 abc_def\n" 'utf-8)))
    (frg-test--search "([a-z]+)_([a-z]+)" :regexp t :replace "${2}_$1")
    (should (equal (frg-test--labels) '("foo_barbar_foo = 1" "中文 abc_defdef_abc")))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt")
                   (frg-test--enc "bar_foo = 1\n  中文 def_abc\n" 'utf-8)))))

(ert-deftest frg-empty-replacement-deletes ()
  (frg-test--with-files '(("a.txt" . "keep DEBUG(x) keep\nDEBUG(x) \n"))
    (frg-test--search "DEBUG(x) " :replace "")
    (let ((m (cadr (car fate-rg--results))))
      (should (equal (nth 2 (car (nth 3 m))) ""))
      (should (eq (get-text-property 5 'face (fate/rg--preview (nth 2 m) (nth 3 m)))
                  'fate-rg-removed)))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "keep keep\n\n"))))

(ert-deftest frg-replace-off ()
  (frg-test--with-files '(("a.txt" . "foo\n"))
    (frg-test--search "foo" :replace "bar")
    (fate/rg-replace-off)
    (frg-test--wait)
    (should-not (nth 2 (car (nth 3 (cadr (car fate-rg--results))))))
    (should-error (fate/rg-replace-all) :type 'user-error)
    ;; Already off: no new search.
    (let ((proc fate-rg--proc))
      (fate/rg-replace-off)
      (should (eq fate-rg--proc proc))
      (should-not fate-rg--status))))

(ert-deftest frg-shell-special-characters ()
  (frg-test--with-files '(("sub dir/a b.txt" . "x a'b\"c$d%e!f^g&h x\n"))
    ;; rg replacement syntax: $$ is a literal $.
    (frg-test--search "a'b\"c$d%e!f^g&h" :replace "$$HOME 100% 'q' \"d\" !x")
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "sub dir/a b.txt") "x $HOME 100% 'q' \"d\" !x x\n"))))

(ert-deftest frg-options ()
  (frg-test--with-files '(("a.txt" . "Foo foo food\n") ("b.el" . "foo\n") ("skip.txt" . "foo\n"))
    (frg-test--search "foo" :case t :include "*.txt, *.el" :exclude "skip*")
    (should (equal (mapcar (lambda (f) (file-name-nondirectory (car f))) fate-rg--results)
                   '("a.txt" "b.el")))
    (frg-test--search "foo" :word t :replace "X" :include "a.txt")
    (should (equal (frg-test--labels) '("FooX fooX food")))))

(ert-deftest frg-crlf ()
  (frg-test--with-files '(("a.txt" . "one foo\r\ntwo foo\r\nthree\r\n"))
    (frg-test--search "foo" :replace "bar")
    (should (equal (frg-test--labels) '("one foobar" "two foobar")))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "one bar\r\ntwo bar\r\nthree\r\n"))))

(ert-deftest frg-crlf-multiline ()
  (frg-test--with-files '(("a.txt" . "a\r\nb\r\nc\r\n"))
    (frg-test--search "a\\r?\\nb" :regexp t :replace "X")
    (should (equal (frg-test--labels) '("a⏎bX")))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "X\r\nc\r\n"))))

(ert-deftest frg-mixed-eol ()
  (frg-test--with-files '(("a.txt" . "foo lf\nfoo crlf\r\n"))
    (frg-test--search "foo" :replace "bar")
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "bar lf\nbar crlf\r\n"))))

(ert-deftest frg-utf8-bom ()
  (frg-test--with-files '(("a.txt" . "\xef\xbb\xbf\ foo bom\r\n"))
    (frg-test--search "foo" :replace "bar")
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "\xef\xbb\xbf\ bar bom\r\n"))))

(ert-deftest frg-utf16 ()
  (frg-test--with-files `(("a.txt" . ,(frg-test--enc "foo 十六\r\n" 'utf-16le-with-signature)))
    (frg-test--search "foo" :replace "bar")
    (should (equal (frg-test--labels) '("foobar 十六")))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt")
                   (frg-test--enc "bar 十六\r\n" 'utf-16le-with-signature)))))

(ert-deftest frg-gbk ()
  (frg-test--with-files `(("a.txt" . ,(frg-test--enc "foo 中文\r\nbar\r\n" 'chinese-gbk)))
    ;; Whatever Emacs detects, bytes round-trip; with GBK preferred the
    ;; preview is readable too.
    (with-coding-priority '(chinese-gbk)
      (frg-test--search "foo" :replace "baz")
      (should (equal (frg-test--labels) '("foobaz 中文")))
      (frg-test--replace-all))
    (should (equal (frg-test--bytes "a.txt") (frg-test--enc "baz 中文\r\nbar\r\n" 'chinese-gbk)))
    (frg-test--search "bar" :replace "qux")
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") (frg-test--enc "baz 中文\r\nqux\r\n" 'chinese-gbk)))))

(ert-deftest frg-stale-lines-skipped ()
  (frg-test--with-files '(("a.txt" . "foo 1\nfoo 2\n"))
    (frg-test--search "foo" :replace "bar")
    (let ((coding-system-for-write 'no-conversion))
      (with-temp-file (expand-file-name "a.txt" dir) (insert "foo 1\nfoo CHANGED\n")))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "bar 1\nfoo CHANGED\n"))))

(ert-deftest frg-diff-preview-and-apply ()
  (frg-test--with-files '(("a.txt" . "keep\r\nfoo here\r\nkeep\r\n"))
    (frg-test--search "foo" :replace "bar")
    (fate/rg-diff-all)
    (with-current-buffer "*fate-rg-diff*"
      (let ((changed (seq-filter (lambda (l) (string-match-p "^[-+][^-+]" l))
                                 (split-string (buffer-string) "\n"))))
        (should (equal changed '("-foo here" "+bar here")))))
    (should (equal (frg-test--bytes "a.txt") "keep\r\nfoo here\r\nkeep\r\n"))
    (with-current-buffer "*fate-rg-diff*" (diff-apply-buffer))
    (with-current-buffer (find-buffer-visiting (expand-file-name "a.txt" dir)) (save-buffer))
    (should (equal (frg-test--bytes "a.txt") "keep\r\nbar here\r\nkeep\r\n"))))

(ert-deftest frg-refresh-on-save ()
  (frg-test--with-files '(("a.txt" . "foo\n"))
    (frg-test--search "foo")
    (should (= (frg-test--count) 1))
    (with-current-buffer (find-file-noselect (expand-file-name "a.txt" dir))
      (goto-char (point-max))
      (insert "foo again\n")
      (save-buffer))
    (should (equal fate-rg--status "searching..."))
    (frg-test--wait)
    (should (= (frg-test--count) 2))))

(ert-deftest frg-dismiss ()
  (frg-test--with-files '(("a.txt" . "foo 1\nfoo 2\n") ("b.txt" . "foo b\n"))
    (frg-test--search "foo" :replace "bar")
    (let ((fate-rg-buffer (get-buffer-create fate-rg-buffer)))
      (with-current-buffer fate-rg-buffer
        (goto-char (point-min))
        (search-forward "b.txt")
        (fate/rg-dismiss)
        (goto-char (point-min))
        (search-forward "foobar 2")
        (fate/rg-dismiss)))
    (should (equal (frg-test--labels) '("foobar 1")))
    ;; Refresh (and saves) keep dismissals, replace-all leaves them alone.
    (fate/rg-refresh)
    (frg-test--wait)
    (should (equal (frg-test--labels) '("foobar 1")))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "bar 1\nfoo 2\n"))
    (should (equal (frg-test--bytes "b.txt") "foo b\n"))
    ;; Changing an option starts over.
    (fate/rg-toggle-word)
    (frg-test--wait)
    (should (= (frg-test--count) 2))))

(ert-deftest frg-fold-indicator-and-empty-state ()
  (frg-test--with-files '(("a.txt" . "foo\n"))
    (frg-test--search "foo")
    (with-current-buffer fate-rg-buffer
      (goto-char (point-min))
      (fate/rg-toggle)
      (should (equal (get-text-property (point) 'display) "▸"))
      (fate/rg-toggle)
      (should (equal (get-text-property (point) 'display) "▾")))
    (frg-test--search "nothing-matches-this")
    (with-current-buffer fate-rg-buffer
      (should (string-match-p "No results" (buffer-string))))
    (setq fate-rg--regexp t fate-rg--keyword "([bad")
    (fate/rg--search)
    (frg-test--wait)
    (with-current-buffer fate-rg-buffer
      (should (string-match-p "regex parse error" (buffer-string))))))

(ert-deftest frg-stable-sorted-order ()
  (frg-test--with-files
      (append '(("f10.txt" . "foo\n") ("f2.txt" . "foo\n") ("B/x.txt" . "foo\n"))
              (mapcar (lambda (i) (cons (format "d%d/sub/file%d.txt" (% i 7) i) "foo\n"))
                      (number-sequence 1 200)))
    (let ((expected nil))
      (dotimes (i 4)
        (frg-test--search "foo" :regexp (cl-oddp i))
        (let ((files (mapcar #'car fate-rg--results))
              (shown (with-current-buffer fate-rg-buffer
                       (let (acc)
                         (goto-char (point-min))
                         (while (not (eobp))
                           (when (stringp (fate/rg--item)) (push (fate/rg--item) acc))
                           (forward-line 1))
                         (nreverse acc)))))
          (should (equal shown files))
          (should (equal files (sort (copy-sequence files) #'string-version-lessp)))
          (if expected (should (equal files expected)) (setq expected files))))
      ;; Natural order: f2 before f10.
      (should (< (cl-position (expand-file-name "f2.txt" dir) expected :test #'equal)
                 (cl-position (expand-file-name "f10.txt" dir) expected :test #'equal))))
    ;; A refresh keeps the cursor on the same match.
    (let ((win (fate/rg--show)))
      (with-current-buffer fate-rg-buffer
        (goto-char (point-min))
        (search-forward "file150.txt")
        (fate/rg-next)
        (set-window-point win (point)))
      (fate/rg-refresh)
      (frg-test--wait)
      (with-current-buffer fate-rg-buffer
        (should (equal (car (get-text-property (window-point win) 'fate-rg-item))
                       (expand-file-name "d3/sub/file150.txt" dir)))))))

(ert-deftest frg-current-line-keeps-match-colors ()
  (frg-test--with-files '(("a.txt" . "x foo y foo\n"))
    (frg-test--search "foo" :replace "bar")
    (with-current-buffer fate-rg-buffer
      (goto-char (point-min))
      (fate/rg-next)
      (fate/rg--highlight-matches)
      ;; Two matches, each struck through and replaced, above hl-line.
      (should (equal (sort (mapcar (lambda (o) (overlay-get o 'face)) fate-rg--match-overlays))
                     '(fate-rg-added fate-rg-added fate-rg-removed fate-rg-removed)))
      (should (cl-every (lambda (o) (> (overlay-get o 'priority) hl-line-overlay-priority))
                        fate-rg--match-overlays))
      ;; Moving to the file line drops them.
      (forward-line -1)
      (fate/rg--highlight-matches)
      (should-not fate-rg--match-overlays))))

(ert-deftest frg-panel-defaults ()
  (frg-test--with-files '(("a.txt" . "foo\n"))
    (frg-test--search "foo")
    (with-current-buffer fate-rg-buffer
      (should truncate-lines)
      (should-not global-hl-line-mode)
      (should hl-line-mode))))

(ert-deftest frg-max-results ()
  (frg-test--with-files `(("a.txt" . ,(apply #'concat (make-list 50 "foo\n"))))
    (let ((fate-rg-max-results 10))
      (setq fate-rg--keyword "foo" fate-rg--dir dir
            fate-rg--replace nil fate-rg--regexp nil
            fate-rg--include nil fate-rg--exclude nil)
      (fate/rg--search)
      (frg-test--wait)
      (should (= (frg-test--count) 10))
      (should (string-match-p "stopped at 10" fate-rg--status)))))

(ert-deftest frg-preview-and-open ()
  (frg-test--with-files '(("a.txt" . "x\nfoo a\n") ("b.txt" . "foo b\n"))
    (frg-test--search "foo")
    (let ((panel (fate/rg--show)))
      (select-window panel)
      (with-current-buffer fate-rg-buffer
        (goto-char (point-min))
        (search-forward "foo a")
        (fate/rg-preview)
        (should (eq (selected-window) panel))
        (let ((a (find-buffer-visiting (expand-file-name "a.txt" dir))))
          (should (eq a fate-rg--preview-buffer))
          (should (= (with-current-buffer a (line-number-at-pos)) 2))
          ;; Previewing another file drops the first preview buffer.
          (goto-char (point-min))
          (search-forward "foo b")
          (fate/rg-preview)
          (should-not (buffer-live-p a))))
      ;; RET opens for real: selected, and no longer a throwaway preview.
      (with-current-buffer fate-rg-buffer
        (fate/rg-open))
      (should-not (eq (selected-window) panel))
      (should (equal (buffer-file-name (window-buffer (selected-window))) (expand-file-name "b.txt" dir)))
      (should-not fate-rg--preview-buffer))))

(ert-deftest frg-navigation-and-folding ()
  (frg-test--with-files '(("a.txt" . "foo 1\nx\nfoo 2\n") ("b.txt" . "foo b\n"))
    (frg-test--search "foo")
    (with-current-buffer fate-rg-buffer
      (should (equal (mapcar (lambda (l) (string-trim (replace-regexp-in-string "[^ -~]" "" l)))
                             (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))
                     '("a.txt 2" "1  foo 1" "3  foo 2" "b.txt 1" "1  foo b")))
      (goto-char (point-min))
      (fate/rg-next)
      (should (equal (nth 1 (fate/rg--item)) 1))
      (fate/rg-next 2)            ; skips the b.txt header
      (should (equal (fate/rg--item)
                     (cadr (assoc (expand-file-name "b.txt" dir) fate-rg--results))))
      (fate/rg-previous)
      (should (equal (nth 2 (fate/rg--item)) "foo 2\n"))
      ;; TAB on a match folds its file, n then skips the hidden lines.
      (fate/rg-toggle)
      (should (equal (fate/rg--item) (expand-file-name "a.txt" dir)))
      (fate/rg-next)
      (should (equal (nth 2 (fate/rg--item)) "foo b\n"))
      (fate/rg-next)               ; last match: stays put
      (should (equal (nth 2 (fate/rg--item)) "foo b\n")))))

(ert-deftest frg-context-lines ()
  (frg-test--with-files '(("a.txt" . "a\nb\nfoo\nc\nd\ne\n"))
    (frg-test--search "foo" :before 1 :after 2 :replace "X")
    (should (= (frg-test--count) 1))    ; context lines are not results
    (with-current-buffer fate-rg-buffer
      (should (equal (mapcar (lambda (l) (string-trim (replace-regexp-in-string "[^ -~]" "" l)))
                             (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))
                     '("a.txt 1" "2  b" "3  fooX" "4  c" "5  d")))
      (goto-char (point-min))
      (fate/rg-next)
      (should (equal (nth 1 (fate/rg--item)) 3)))
    (frg-test--replace-all)
    (should (equal (frg-test--bytes "a.txt") "a\nb\nX\nc\nd\ne\n"))))

(ert-deftest frg-references-beside-a-search ()
  (frg-test--with-files '(("a.txt" . "one foo\n  call(foo_bar, 1)\n") ("sub/b.txt" . "x\n\tfoo_bar here\n"))
    (frg-test--search "foo")
    (let* ((searched fate-rg--results)
           (a (expand-file-name "a.txt" dir)) (b (expand-file-name "sub/b.txt" dir))
           ;; As a language server client gives them: the summary trimmed,
           ;; the column counted in the whole line, files in any order.
           (xrefs (list (xref-make "foo_bar here" (xref-make-file-location b 2 1))
                        (xref-make "call(foo_bar, 1)" (xref-make-file-location a 2 7))))
           (default-directory dir)
           (buf (fate/rg-show-xrefs (lambda () xrefs) nil)))
      (unwind-protect
          (with-current-buffer buf
            (should (equal (buffer-name) "*fate-rg references*"))
            ;; The search is as it was, in its own buffer.
            (should (eq fate-rg--results (buffer-local-value 'fate-rg--results (current-buffer))))
            (should (equal (default-value 'fate-rg--results) searched))
            (should (get-buffer "*fate-rg*"))
            (should (equal (mapcar (lambda (l) (string-trim (replace-regexp-in-string "[^ -~]" "" l)))
                                   (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))
                           '("b.txt  sub 1" "2  foo_bar here" "a.txt 1" "2  call(foo_bar, 1)")))
            ;; The symbol at the place is what is marked, from the line itself.
            (should (equal (fate/rg--item) (list b 2 "\tfoo_bar here\n" '((1 8 nil)))))
            (fate/rg-next)
            (should (equal (nth 3 (fate/rg--item)) '((7 14 nil))))
            (with-selected-window (fate/rg--goto-match (fate/rg--item))
              (should (equal (buffer-file-name) a))
              (should (looking-at "foo_bar, 1")))
            ;; Keys of the search say so; the list can be asked for again.
            (should-error (fate/rg-refs-not-here) :type 'user-error)
            (setq xrefs (cdr xrefs))
            (fate/rg-refs-refresh)
            (should (= (fate/rg--count) 1)))
        (kill-buffer buf)))))

(provide 'test-fate-rg)
;;; test-fate-rg.el ends here
