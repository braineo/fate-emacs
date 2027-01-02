;;; fate-vertico.el --- vertico related        -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Binbin Ye

;; Author: Binbin Ye
;; Keywords: completion, vertico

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

;; Persist minibuffer history; vertico sorts candidates by it
(use-package savehist
  :ensure nil
  :hook (after-init . savehist-mode)
  :custom
  (history-length 1000)
  (history-delete-duplicates t))

(use-package minibuffer
  :ensure nil
  :custom
  ;; allow M-: or consult-yank inside a prompt
  (enable-recursive-minibuffers t)
  ;; keep the cursor out of the prompt text
  (minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt))
  :hook (minibuffer-setup . cursor-intangible-mode)
  :config
  (minibuffer-depth-indicate-mode))

(use-package vertico
  :bind (:map vertico-map
          ("RET" . vertico-directory-enter)
          ("DEL" . vertico-directory-delete-char)
          ("M-DEL" . vertico-directory-delete-word)
          ("C-l" . vertico-directory-up))

  :hook ((after-init . vertico-mode)
         (rfn-eshadow-update-overlay . vertico-directory-tidy)))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package nerd-icons-completion
  :hook (vertico-mode . nerd-icons-completion-mode))

(use-package marginalia
  :hook (after-init . marginalia-mode))

(use-package consult
  :bind (

         ;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h"   . consult-history)
         ("C-c k"   . consult-kmacro)
         ("C-c m"   . consult-man)
         ("C-c i"   . consult-info)

         ([remap Info-search]        . consult-info)
         ([remap imenu]              . consult-imenu)
         ([remap recentf-open-files] . consult-recent-file)

         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b"   . consult-buffer)              ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer

         ;; Custom M-# bindings for fast register access
         ("M-#"   . consult-register-load)
         ("M-'"   . consult-register-store)        ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)

         ;; Other custom bindings
         ("s-r" . consult-recent-file)
         ("M-y" . consult-yank-pop)
         ("C-." . fate/consult-rg)

         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)
         ("M-g O" . consult-org-heading)
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)

         ;; M-s bindings in `search-map'
         ("M-s d" . consult-fd)
         ("C-," .   consult-fd)
         ("M-s D" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)

         :map isearch-mode-map
         ("M-e"   . consult-isearch-history)       ;; orig . isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig . isearch-edit-string
         ("M-i"   . consult-line)
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch

         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; The :init configuration is always executed (Not lazy)
  :init
  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setopt register-preview-delay 0.5)
  (setq register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (with-eval-after-load 'xref
    ;; Lists (references) in a panel like the search; a choice of
    ;; definitions in the minibuffer.
    (setq xref-show-xrefs-function #'fate/refs-show-xrefs
          xref-show-definitions-function #'consult-xref)
    ;; M-? takes the symbol at point without asking, as M-. does; with no
    ;; symbol there, or with C-u, it still asks.
    (when (eq (car-safe xref-prompt-for-identifier) 'not)
      (add-to-list 'xref-prompt-for-identifier 'xref-find-references t)))

  :config
  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  (setopt consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
    consult-goto-line
    consult-theme :preview-key '(:debounce 0.4 any))

  (defun fate/consult-to-rg ()
    "Send the current consult ripgrep input to fate-rg."
    (interactive)
    (let* ((input (minibuffer-contents))
           ;; get style (:initial 35 :function consult--split-perl)
           (style (alist-get (or consult-async-split-style 'none)
                             consult-async-split-styles-alist))
           (async-input (if style
                            ;; call (consult--split-perl input style)
                            (car (funcall (plist-get style :function) input style))
                          input)))
      (pcase-let* ((`(,arg . ,_opts) (consult--command-split async-input))
                   (`(,re . ,_hl) (funcall consult--regexp-compiler arg 'pcre nil)))
        (embark--quit-and-run
          (lambda ()
            (fate/rg (and re (consult--join-regexps re 'pcre)) nil t))))))

  (defvar-keymap fate/consult-rg-map
    "M-i" #'fate/consult-to-rg)

  (consult-customize
    fate/consult-rg consult-ripgrep consult-grep
    :keymap fate/consult-rg-map)

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setopt consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  (define-key consult-narrow-map (vconcat consult-narrow-key "?") #'consult-narrow-help)

  (setopt consult-ripgrep-args (concat consult-ripgrep-args " --hidden --glob \"!**/.git/**\""))

  (defun fate/consult-rg (&optional dir given-initial)
    (interactive "P")
    (let ((initial (or given-initial
                       (when (use-region-p)
                         (buffer-substring-no-properties (region-beginning) (region-end)))
                       (thing-at-point 'symbol))))
      (consult-ripgrep dir initial))))

(use-package consult-flycheck
  :bind
  ("M-g f" . consult-flycheck))

(use-package consult-jq
  :vc (:url "https://github.com/bigbuger/consult-jq")
  :custom
  (consult-jq-completion-styles '(basic partial-completion)))

(use-package wgrep
  :defer t)

(use-package embark
  :bind (("s-."   . embark-act)
         ([remap describe-bindings] . embark-bindings))
  :commands (embark--become-command)
  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))
  (with-eval-after-load 'which-key
    (defun embark-which-key-indicator ()
      "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
      (lambda (&optional keymap targets prefix)
        (if (null keymap)
            (which-key--hide-popup-ignore-command)
          (which-key--show-keymap
           (if (eq (plist-get (car targets) :type) 'embark-become)
               "Become"
             (format "Act on %s '%s'%s"
                     (plist-get (car targets) :type)
                     (embark--truncate-target (plist-get (car targets) :target))
                     (if (cdr targets) "…" "")))
           (if prefix
               (pcase (lookup-key keymap prefix 'accept-default)
                 ((and (pred keymapp) km) km)
                 (_ (key-binding prefix 'accept-default)))
             keymap)
           nil nil t (lambda (binding)
                       (not (string-suffix-p "-argument" (cdr binding))))))))

    (setopt embark-indicators
          '(embark-which-key-indicator
            embark-highlight-indicator
            embark-isearch-highlight-indicator))

    (defun embark-hide-which-key-indicator (fn &rest args)
      "Hide the which-key indicator when using the completing-read prompter.
FN is the prompter, called with ARGS."
      (which-key--hide-popup-ignore-command)
      (let ((embark-indicators
             (remq #'embark-which-key-indicator embark-indicators)))
        (apply fn args)))

    (advice-add #'embark-completing-read-prompter
                :around #'embark-hide-which-key-indicator)))


(use-package embark-consult)


(provide 'fate-vertico)
;;; fate-vertico.el ends here
