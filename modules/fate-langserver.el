;;; fate-langserver.el ---                               -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Binbin Ye

;; Author: Binbin Ye
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:

(eval-when-compile
  (require 'core-load-paths)
  (require 'fate-flycheck)
  (require 'transient))


(defconst fate/langserver-modes
  '(rust-ts-mode rust-mode python-ts-mode python-mode c-ts-mode c++-ts-mode
    go-ts-mode go-mode typescript-ts-mode tsx-ts-mode js-ts-mode css-ts-mode
    css-mode scss-mode less-css-mode json-ts-mode yaml-ts-mode toml-ts-mode
    bash-ts-mode sh-mode web-mode)
  "Major modes whose files have a language server configured.
`fate-lsp-mode' takes over diagnostics and Imenu, so it is turned on only
where a server can answer.")

(defun fate/langserver-enable ()
  "Turn `fate-lsp-mode' on in a buffer that visits a file."
  (when buffer-file-name
    (fate-lsp-mode)
    ;; Names coloured by what the server knows them to be, as in VS Code.
    (when (fboundp 'fate-lsp-semantic-tokens-mode)
      (fate-lsp-semantic-tokens-mode))))

;; The package is called fate-lsp by coincidence: it is not part of this
;; configuration, and everything named `fate-lsp-' belongs to it.
(use-package fate-lsp-mode
  ;; The working copy, with the core built there by `cargo build --release'.
  :ensure nil
  :load-path "~/Develop/fate-lsp"
  :commands (fate-lsp-mode)
  :init
  (dolist (mode fate/langserver-modes)
    (add-hook (intern (format "%s-hook" mode)) #'fate/langserver-enable))
  :custom
  (fate-lsp-config-file (expand-file-name "langserver/fate-lsp.toml" fate-directory))
  ;; Imports sorted and the unused ones dropped before each save, where a
  ;; server offers it.
  (fate-lsp-code-actions-on-save '("source.organizeImports"))
  :bind
  (:map fate-lsp-mode-map
    ([remap view-hello-file] . fate-lsp-hover))
  :init
  (with-eval-after-load 'transient
    (transient-define-prefix lsp-transient ()
      "LSP Transient"

      [["Action"
        ("f" "Format" fate-lsp-format-buffer)
        ("r" "Rename" fate-lsp-rename)
        ("x" "Action" fate-lsp-code-actions)
        ("c" "Command" fate-lsp-run-command)]
       ["Code"
        ("i" "Implementation" fate-lsp-find-implementation)
        ("t" "Type definition" fate-lsp-find-type-definition)
        ("D" "Definition" xref-find-definitions)
        ("R" "References" xref-find-references)
        ("<" "Callers" fate-lsp-incoming-calls)
        (">" "Callees" fate-lsp-outgoing-calls)]
       ["Debug"
        ("o" "Documentation" fate-lsp-hover)
        ("d" "Diagnostic" flycheck-list-errors)
        ("s" "Servers" fate-lsp-describe)
        ("M-r" "Restart" fate-lsp-restart)]])))



(provide 'fate-langserver)
;;; fate-langserver.el ends here
