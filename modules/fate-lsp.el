;;; fate-lsp.el ---                                  -*- lexical-binding: t; -*-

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


(defun fate-lsp-bridge-ref-popup-window-handler ()
  "Show `lsp-bridge-ref-buffer' via `display-buffer' so
`display-buffer-alist' applies."
  (select-window (display-buffer lsp-bridge-ref-buffer))
  (goto-char (point-min)))

(defun fate/acm-icon-face (kind)
  "Return the face whose colour the completion icon of KIND takes."
  (pcase kind
    ((or "method" "function" "fun" "constructor" "ctor" "macro" "special form")
     'font-lock-function-name-face)
    ((or "class" "interface" "i/f" "struct" "enum" "module" "mod" "namespace"
         "package" "typedef" "type-parameter" "typeparameter" "prototype")
     'font-lock-type-face)
    ((or "variable" "var" "field" "property" "prop" "param" "member" "instance")
     'font-lock-variable-name-face)
    ((or "keyword" "k/w" "key" "operator" "op") 'font-lock-keyword-face)
    ((or "constant" "const" "value" "unit" "number" "enum-member" "enummember")
     'font-lock-constant-face)
    ((or "text" "string" "snippet" "yas-snippet" "template" "sn")
     'font-lock-string-face)
    (_ 'shadow)))

(defun fate/acm-follow-theme ()
  "Let the theme say what the completion popup and its icons look like."
  (dolist (icon acm-icon-alist)
    (setcdr icon (list (nth 1 icon) (nth 2 icon)
                       (fate/acm-icon-face (car icon)))))
  (define-advice acm-frame-init-colors (:around (init &rest args) follow-theme)
    "Mix colors as INIT does with ARGS only for a theme that has none."
    (if (seq-some (lambda (theme)
                    (assq theme (get 'acm-frame-select-face 'theme-face)))
                  custom-enabled-themes)
        (dolist (face '(acm-frame-default-face acm-frame-select-face))
          ;; Undo what was mixed for the theme before.
          (set-face-attribute face nil
                              :foreground 'unspecified :background 'unspecified)
          (face-spec-recalc face nil)
          (dolist (frame (frame-list))
            (face-spec-recalc face frame)))
      (apply init args)))
  (acm-frame-init-colors t)
  ;; Icons are kept as they were first drawn.
  (add-hook 'enable-theme-functions #'fate/acm-forget-icons))

(defun fate/acm-forget-icons (&rest _)
  "Have the completion icons drawn anew, in the colours of the theme."
  (clrhash acm-icon-cache)
  (clrhash lsp-bridge-breadcrumb--icon-cache)
  (setq lsp-bridge-breadcrumb--bar-img nil))

(use-package lsp-bridge
  :vc (:url "https://github.com/manateelazycat/lsp-bridge")
  ;; Load after 1s idle, off the startup path.  Buffers opened before then
  ;; don't get `lsp-bridge-mode' until reverted.
  :defer 1
  :config
  (global-lsp-bridge-mode)
  (add-to-list 'display-buffer-alist
             `(,(regexp-quote "*lsp-bridge-ref*")
               (display-buffer-in-side-window)
               (side . right)
               (window-width . 0.35)
               (window-parameters . ((no-other-window . t)
                                     (no-delete-other-windows . t)))))
  (add-to-list
    'lsp-bridge-single-lang-server-extension-list
    '(("less") . "vscode-css-language-server"))
  (fate/acm-follow-theme)
  (nconc acm-backend-capf-mode-list '(forge-post-mode))
  (add-hook 'lsp-bridge-mode-hook #'flycheck-lsp-bridge-setup)
  (setq lsp-bridge-breadcrumb-separator (propertize "›" 'face 'shadow)
        ;; The face of the header line gives it its height
        lsp-bridge-breadcrumb-bar-height 1
        ;; `fate-path-bar' shortens names where there is no room for them
        lsp-bridge-breadcrumb-max-segment-length 60)
  (add-hook 'lsp-bridge-mode-hook #'lsp-bridge-breadcrumb-mode)
  :custom
  (acm-enable-tabnine nil)
  (acm-enable-capf t)
  (acm-backend-lsp-match-mode "fuzzy")
  (lsp-bridge-user-langserver-dir (expand-file-name "langserver" fate-directory))
  (lsp-bridge-enable-completion-in-string t)
  (lsp-bridge-python-lsp-server "ty")
  (lsp-bridge-python-multi-lsp-server "ty_ruff")
  (lsp-bridge-ref-delete-other-windows nil)
  (lsp-bridge-ref-popup-window-handler #'fate-lsp-bridge-ref-popup-window-handler)
  :bind
  (:map lsp-bridge-mode-map
    ([remap xref-find-definitions] . lsp-bridge-find-def)
    ([remap xref-go-back] . lsp-bridge-find-def-return)
    ([remap xref-find-references] . lsp-bridge-find-references)
    ([remap view-hello-file] . lsp-bridge-popup-documentation))
  :init
  (with-eval-after-load 'transient
    (transient-define-prefix lsp-transient ()
      "LSP Transient"

      [["Action"
        ("f" "Format" lsp-bridge-code-format)
        ("r" "Rename" lsp-bridge-rename)
        ("x" "Action" lsp-bridge-code-action)]
       ["Code"
        ("i" "Implementation" lsp-bridge-find-impl)
        ("D" "Definition" lsp-bridge-find-def)
        ("R" "References" lsp-bridge-find-references)]
       ["Debug"
        ("o" "Documentation" lsp-bridge-popup-documentation)
        ("d" "Diagnostic" lsp-bridge-diagnostic-list)
        ("M-r" "Restrat" lsp-bridge-restart-process)]])))



(provide 'fate-lsp)
;;; fate-lsp.el ends here
