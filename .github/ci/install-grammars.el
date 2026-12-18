;;; install-grammars.el --- Grammars the tests need in CI -*- lexical-binding: t; -*-

;; Run with `emacs --batch -l .github/ci/install-grammars.el'.
;; fate-proofread finds the prose of Markdown with its grammars.

;;; Code:

(setq treesit-language-source-alist
      (mapcar (lambda (language)
                (list language "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                      nil (format "tree-sitter-%s/src" language)))
              '(markdown markdown-inline)))
(mapc #'treesit-install-language-grammar '(markdown markdown-inline))

;;; install-grammars.el ends here
