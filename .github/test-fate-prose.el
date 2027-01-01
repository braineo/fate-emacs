;;; test-fate-prose.el --- Tests for fate-prose -*- lexical-binding: t; -*-

;; Run with `make test'.  The model is not called: the tests give the
;; corrections it would make to the part of fate-prose that needs
;; neither it nor flycheck.  The Markdown ones are skipped when its
;; grammars are not installed, but not in CI, which installs them.

;;; Code:

(require 'ert)
(require 'org)
(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path (expand-file-name "../user-lisp" dir))
  (add-to-list 'treesit-extra-load-path (expand-file-name "../tree-sitter" dir)))
(let ((load-prefer-newer t)) (require 'fate-prose-text))
(defconst fpr-test--markdown
  (and (treesit-language-available-p 'markdown)
       (treesit-language-available-p 'markdown-inline)))
(when (and (getenv "CI") (not fpr-test--markdown))
  (error "fate-prose's tests need the Markdown grammars"))

(defun fpr-test--fixes (text correction &optional kind)
  "Return the fixes CORRECTION makes to TEXT of KIND, as \"old → new\"."
  (with-temp-buffer
    (insert text)
    (mapcar (pcase-lambda (`(,start ,stop ,suggestion))
              (format "%s → %s" (buffer-substring start stop) suggestion))
            (fate-prose--edits (point-min) (point-max) correction
                               (or kind 'paragraph) nil))))

(defun fpr-test--pieces (text &optional org)
  "Return (KIND TEXT PROTECTED) for each piece of TEXT that is sent.
TEXT is Markdown, or Org if ORG.  PROTECTED lists its syntax."
  (with-temp-buffer
    (insert text)
    (when org (org-mode))
    (cl-loop for (beg end kind syntax) in (fate-prose--pieces)
             collect (list kind
                           (buffer-substring beg end)
                           (mapcar (pcase-lambda (`(,b . ,e)) (buffer-substring b e))
                                   (sort (copy-sequence syntax) :key #'car))))))

;;;; Diff

(ert-deftest fpr-test-fixes-words ()
  (should (equal (fpr-test--fixes "We reveiw teh patch."
                                  "We review the patch.")
                 '("reveiw → review" "teh → the"))))

(ert-deftest fpr-test-fixes-insertion-with-neighbour ()
  "An added word is shown with the word before it."
  (should (equal (fpr-test--fixes "I opened file and read it."
                                  "I opened the file and read it.")
                 '("opened → opened the"))))

(ert-deftest fpr-test-fixes-deletion-at-start ()
  "A word taken out first is shown with the word after it."
  (should (equal (fpr-test--fixes "The the logs are noisy here."
                                  "The logs are noisy here.")
                 '("The the → The"))))

(ert-deftest fpr-test-fixes-swap ()
  (should (equal (fpr-test--fixes "I don't know what is it, really."
                                  "I don't know what it is, really.")
                 '("is it → it is"))))

(ert-deftest fpr-test-fixes-joined-words ()
  "Words that spell the same without spaces are one fix."
  (should (equal (fpr-test--fixes "I can not see it, more over today."
                                  "I cannot see it, moreover today.")
                 '("can not → cannot" "more over → moreover"))))

(ert-deftest fpr-test-fixes-unlike-words-together ()
  "Unlike words replaced side by side are one fix."
  (should (equal (fpr-test--fixes "He will buy a milk on the way."
                                  "He will buy milk on the way.")
                 '("buy a → buy"))))

(ert-deftest fpr-test-fixes-cjk ()
  "Han characters are words of their own."
  (should (equal (fpr-test--fixes "我们与且他们一起去。" "我们与他们一起去。")
                 '("与且 → 与"))))

(ert-deftest fpr-test-drops-rewrite ()
  "A correction that changes most of the text is not one."
  (should-not (fpr-test--fixes "The cat sat on the mat today."
                               "A dog lay under a rug yesterday.")))

(ert-deftest fpr-test-drops-spelled-out-symbol ()
  (should-not (fpr-test--fixes "Press a → then b to go on."
                               "Press a $\\rightarrow$ then b to go on.")))

(ert-deftest fpr-test-drops-heading-case ()
  "The case of a heading is its writer's choice, its spelling is not."
  (should (equal (fpr-test--fixes "Setting up teh font backend"
                                  "Setting Up the font backend" 'heading)
                 '("teh → the"))))

(ert-deftest fpr-test-answer ()
  (should (equal (fate-prose--answer "<text>\nThe cat.\n</text>" "Teh cat.")
                 "The cat."))
  (should-not (fate-prose--answer "The  cat." "The cat.")))

;;;; Markdown

(ert-deftest fpr-test-markdown-kinds ()
  (skip-unless fpr-test--markdown)
  (should (equal (mapcar (lambda (piece) (list (nth 0 piece) (nth 1 piece)))
                         (fpr-test--pieces "\
---
title: Shaping teh text
---

# Setting up teh shaper

Underlined headings count as well
=================================

A paragraph with a few words in it.

- an item with a few words
- ok

| a cell with a few words | ok |
|---|---|

```
code is never sent at all
```
"))
                 '((title "title: Shaping teh text")
                   (heading "# Setting up teh shaper\n")
                   (heading "Underlined headings count as well\n")
                   (paragraph "A paragraph with a few words in it.\n")
                   (item "an item with a few words\n")
                   (cell "a cell with a few words ")))))

(ert-deftest fpr-test-markdown-syntax ()
  "Syntax is protected, but for the prose it holds."
  (skip-unless fpr-test--markdown)
  (should (equal (nth 2 (car (fpr-test--pieces "\
See **teh _bold_ `code`**, [teh docs](https://x.org \"T\") and $x$ at \
https://y.org, as noted[^1] in <kbd>C-x</kbd>.
")))
                 '("*" "*" "_" "_" "`code`" "*" "*" "[" "](https://x.org \"T\")"
                   ;; the bare URL's regexp finds it in the link too
                   "https://x.org" "$x$" "https://y.org" "[^1]" "<kbd>" "</kbd>"))))

(ert-deftest fpr-test-markdown-syntax-only ()
  "A paragraph of code or math alone is not sent."
  (skip-unless fpr-test--markdown)
  (should-not (fpr-test--pieces "`a` `b` `c` `d` `e`\n\n$$ a + b = c + d $$\n")))

;;;; Org

(ert-deftest fpr-test-blanks-non-ascii ()
  "Syntax that is not ASCII is blanked out, and the rest stays in place."
  (with-temp-buffer
    (insert "Press =é…= for café.")
    (should (equal (fate-prose--blanked (point-min) (point-max) '((7 . 11)))
                   "Press      for café.")))
  (should (equal (caar (fpr-test--pieces "Press the =é= key to go on with it.\n" t))
                 'paragraph)))

(ert-deftest fpr-test-org-kinds ()
  (should (equal (mapcar (lambda (piece) (list (nth 0 piece) (nth 1 piece)))
                         (fpr-test--pieces "\
#+TITLE: Shaping teh text

* TODO Setting up teh shaper  :tag:

A paragraph with a few words in it.

- an item with a few words

| a cell with a few words | ok |

#+begin_src elisp
(code is never sent at all)
#+end_src
" t))
                 '((title "#+TITLE: Shaping teh text")
                   (heading "Setting up teh shaper")
                   (paragraph "A paragraph with a few words in it.\n")
                   (item "an item with a few words\n")
                   (cell "a cell with a few words")))))

(ert-deftest fpr-test-org-syntax ()
  "Syntax is protected, but for the prose it holds."
  (should (equal (nth 2 (car (fpr-test--pieces "\
See *teh =code=* and [[https://x.org][teh docs]] on <2026-05-22 Fri>, \
src_elisp{(teh)} and {{{mac}}}, as noted[fn:1] in [fn::teh note].
" t)))
                 '("*" "=code=" "*" "[[https://x.org][" "]]" "<2026-05-22 Fri>"
                   "src_elisp{(teh)}" "{{{mac}}}" "[fn:1]" "[fn::" "]"))))

;;; test-fate-prose.el ends here
