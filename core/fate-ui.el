;;; fate-ui.el --- Basic UI settings                 -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Binbin Ye

;; Author: Binbin Ye <braineo@Binbins-iMac.local>
;; Keywords: 

;;; Commentary:

;; 

;;; Code:

(require 'fate-const)
(require 'fate-hints)
(require 'fate-custom)
(eval-when-compile
 (require 'core-load-paths))

;; Minimal UI: menu/tool/scroll bars are disabled in early-init.el

;; the blinking cursor is nothing, but an annoyance
(blink-cursor-mode -1)
(setq-default cursor-type 'bar)

;; Turn on line numbers
(add-hook 'prog-mode-hook #'display-line-numbers-mode)

;; disable the annoying bell ring
;; disable startup screen
;; When emacs asks for "yes" or "no", let "y" or "n" suffice
(setopt ring-bell-function 'ignore
        inhibit-startup-screen t
        use-short-answers t)

;; highlight the current line
(global-hl-line-mode t)

;; right border takes 1 pixel on right split buffer, make fringe visible
(setopt window-divider-default-places t
        window-divider-default-bottom-width 1
        window-divider-default-right-width 1
        window-combination-resize t)
(window-divider-mode)

(when IS-MAC
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . dark)))

;; Theme
(defconst fate-ui--doom-theme
  (and fate/theme (string-prefix-p "doom-" (symbol-name fate/theme)))
  "Whether `fate/theme' is one of the doom themes.")

(use-package doom-themes
  :if fate-ui--doom-theme
  :config
  (load-theme fate/theme t)
  ;; new font-lock since 29.1 for tree sitter
  (custom-theme-set-faces
    fate/theme
    ;; '(font-lock-bracket-face) ;; punctuation
    ;; '(font-lock-delimiter-face) ;; punctuation
    '(font-lock-escape-face ((t (:inherit font-lock-keyword-face))))
    ;; '(font-lock-function-call-face) ;; function-name-face
    '(font-lock-misc-punctuation-face ((t (:inherit font-lock-keyword-face))))
    '(font-lock-number-face ((t (:inherit font-lock-constant-face))))
    '(font-lock-operator-face ((t (:inherit font-lock-keyword-face))))
    ;; '(font-lock-property-name-face) ;; defined
    '(font-lock-property-use-face ((t (:inherit font-lock-property-name-face :slant italic)))))
    ;; '(font-lock-punctuation-face) ;; dimmed
    ;; '(font-lock-regexp-face) ;; defined
    ;; '(font-lock-variable-use-face)) ;; variable-name

  (enable-theme fate/theme))

(defface fate-panel '((t))
  "Background of side panels and of the minibuffer.")

(defface fate-chip '((t :inherit highlight :weight bold))
  "Something that is on, or here, such as the number of this window.")

(defface fate-chip-inactive '((t :inherit shadow))
  "What `fate-chip' is for, elsewhere.")

;; Fate Ink and Fate Slate, in themes/, stand on top of the Modus themes.
(use-package modus-themes
  :if (not fate-ui--doom-theme)
  :init
  (add-to-list 'custom-theme-load-path (expand-file-name "themes" fate-directory))
  :config
  (setopt modus-themes-to-toggle '(fate-ink fate-slate)
        modus-themes-to-rotate (append '(fate-ink fate-slate) modus-themes-items)
        modus-themes-italic-constructs t
        ;; also makes completion matches and prompts bold
        modus-themes-bold-constructs t)

  ;; For the Modus themes themselves; the Fate themes have it all in their
  ;; palettes.
  (setopt modus-themes-common-palette-overrides
    '((string green-faint)
      (type yellow-cooler)
      (border-mode-line-active unspecified)
      (border-mode-line-inactive unspecified)
      (modeline-err err)
      (modeline-warning warning)
      (modeline-info info)
      (underline-warning warning)
      (fg-heading-1 blue-cooler)
      (fg-heading-2 cyan-intense)
      (fg-heading-3 yellow-warmer)))

  (defun fate/theme-p ()
    "Return non-nil if one of the Fate themes is on."
    (seq-intersection custom-enabled-themes '(fate-ink fate-slate)))

  (defun fate/parentheses-colors ()
    "Return the colors of parentheses around point, from inside to outside."
    (modus-themes-with-colors
      (list blue-cooler magenta-cooler magenta cyan green-faint fg-dim)))

  (defun fate/modus-themes-custom-faces (&rest _)
    "Set what follows the palette but is no face of the theme."
    (modus-themes-with-colors
      (custom-set-faces
        ;; font-lock, unless the theme has its own idea of it
        `(font-lock-escape-face ((,c :foreground ,(if (fate/theme-p) magenta green))))
        `(font-lock-regexp-face ((,c :foreground ,(if (fate/theme-p) string blue-faint))))
        `(font-lock-property-use-face ((,c :foreground ,(if (fate/theme-p) fg-main slate))))
        ;; forge
        `(forge-pullreq-merged ((,c :inherit default)))
        `(forge-pullreq-open ((,c :inherit bold)))
        `(forge-pullreq-rejected ((,c :inherit default)))
        ;; multiple-cursors.el
        `(mc/cursor-bar-face ((,c :background ,cursor)))
        `(mc/cursor-face ((,c :background ,cursor :foreground ,bg-main)))
        ;; A thin bar, see `fate-diff-hl-bar'
        `(diff-hl-insert ((,c :foreground ,bg-added-fringe :background ,fringe)))
        `(diff-hl-delete ((,c :foreground ,bg-removed-fringe :background ,fringe)))
        `(diff-hl-change ((,c :foreground ,bg-changed-fringe :background ,fringe))))
      (setopt highlight-parentheses-colors (fate/parentheses-colors))))

  (add-hook 'modus-themes-after-load-theme-hook #'fate/modus-themes-custom-faces)
  (modus-themes-load-theme (or fate/theme 'fate-ink)))

;; Menus end at the echo area, which needs no line of its own above it.
(setopt transient-mode-line-format nil)

(defun fate/panel-background ()
  "Set this buffer apart from code by the background of `fate-panel'."
  (face-remap-add-relative 'default 'fate-panel)
  (face-remap-add-relative 'fringe 'fate-panel)
  (face-remap-add-relative 'mode-line 'fate-panel)
  (face-remap-add-relative 'mode-line-active 'fate-panel)
  (face-remap-add-relative 'mode-line-inactive 'fate-panel))

(dolist (hook '(fate-rg-mode-hook fate-portfolio-view-mode-hook
                lsp-bridge-ref-mode-hook help-mode-hook
                helpful-mode-hook compilation-mode-hook
                flycheck-error-list-mode-hook minibuffer-setup-hook))
  (add-hook hook #'fate/panel-background))

(use-package solaire-mode
  :if fate-ui--doom-theme
  :config
  (solaire-global-mode +1))

(use-package doom-modeline
  :hook (after-init . doom-modeline-mode)
  :custom
  (doom-modeline-buffer-file-name-style 'truncate-upto-project)
  (doom-modeline-height (+ (frame-char-height) 10))
  (doom-modeline-vcs-max-length 28)
  ;; LF and UTF-8 go without saying; anything else is shown
  (doom-modeline-buffer-encoding 'nondefault)
  (doom-modeline-unicode-number nil)
  :config
  (define-advice doom-modeline-segment--window-number (:filter-return (number) chip)
    "Show the window NUMBER as a chip."
    (and number
         (concat " " (propertize number 'face (if (doom-modeline--active)
                                                  'fate-chip
                                                'fate-chip-inactive))))))

(use-package dashboard
  :custom
  (dashboard-center-content t)
  (dashboard-item-names '(("Recent Files:" . "Recent files")
                          ("Projects:" . "Projects")))
  (dashboard-heading-shorcut-format "  %s")
  (dashboard-set-file-icons t)
  (dashboard-projects-switch-function 'find-file)
  (dashboard-icon-type 'nerd-icons)
  (dashboard-projects-backend 'projectile)
  (dashboard-footer-messages fate/emacs-hints)
  (dashboard-items '((recents  . 10)
                     (projects . 10)))
  :config
  (defun fate/dashboard-insert-space ()
    "Begin the start page some way down the window."
    (insert (make-string (/ (window-height) 6) ?\n)))

  (defun fate/dashboard-goto-first (&rest _)
    "Start out on the first recent file, past the space above it."
    (when-let* ((buffer (get-buffer dashboard-buffer-name)))
      (with-current-buffer buffer
        (when (and (bobp) (dashboard--goto-section 'recents))
          (when-let* ((window (get-buffer-window)))
            (set-window-point window (point)))))))

  (advice-add 'dashboard-insert-startupify-lists :after #'fate/dashboard-goto-first)
  (add-hook 'dashboard-after-initialize-hook #'fate/dashboard-goto-first)

  (setq dashboard-startupify-list '(fate/dashboard-insert-space
                                    dashboard-insert-navigator
                                    dashboard-insert-newline
                                    dashboard-insert-init-info
                                    dashboard-insert-items
                                    dashboard-insert-newline
                                    dashboard-insert-footer)

        ;; Format: "(icon title help action face prefix suffix)"
        dashboard-navigator-buttons
        `(((,(when (display-graphic-p)
               (nerd-icons-codicon "nf-cod-github"))
             "Homepage" "Browse homepage"
             (lambda (&rest _) (browse-url FATE-HOME)) nil "" "  ")
           (,(when (display-graphic-p)
               (nerd-icons-mdicon "nf-md-update"))
             "Update" "Update Fate Emacs"
             (lambda (&rest _) (fate/update-configuration)) nil "" ""))))
  (dashboard-setup-startup-hook))

(use-package nerd-icons)

(use-package nerd-icons-dired
  :hook
  (dired-mode . nerd-icons-dired-mode))

;; Highlight nested parentheses
(use-package highlight-parentheses
  :custom
  (highlight-parentheses-delay 0.2 "delay of parentheses highlight")
  (highlight-parentheses-colors
    (if fate-ui--doom-theme
        '("IndianRed3" "goldenrod3" "Springgreen3"
          "DeepSkyBlue3" "RoyalBlue3" "DarkViolet")
      (fate/parentheses-colors))
    "colors from inside to outside")
  :custom-face
  (highlight-parentheses-highlight ((nil (:weight ultra-bold))))
  :hook
  (prog-mode . highlight-parentheses-mode))

;; Highlight number variables
(use-package highlight-numbers
  :hook
  (prog-mode . highlight-numbers-mode)
  (asm-mode . highlight-numbers--turn-off))

;; Highlight TODO keywords FIXME HACK DONE FAIL OKAY CR)
(use-package hl-todo
  :config
  (add-to-list 'hl-todo-keyword-faces '("CR"  . error))
  (global-hl-todo-mode))

;; Highlight operations
(use-package volatile-highlights
  :diminish
  :hook (after-init . volatile-highlights-mode))

(use-package symbol-overlay
  :diminish
  :defer t
  :init
  (with-eval-after-load 'transient
    (transient-define-prefix symbol-overlay-transient ()
      "Symbol overlay"
      :transient-suffix 'transient--do-stay
      [["Highlight"
        ("h" "Highlight symbol" symbol-overlay-put)
        ("t" "Toggle scope" symbol-overlay-toggle-in-scope)
        ("c" "Clear" symbol-overlay-remove-all)]

       ["Navigation"
        ("n" "Next" symbol-overlay-jump-next)
        ("p" "Previous" symbol-overlay-jump-prev)]

       ["Manipulate"
        ("s" "Search" symbol-overlay-isearch-literally :transient nil)
        ("r" "Replace" symbol-overlay-query-replace :transient nil)
        ("R" "Rename" symbol-overlay-rename :transient nil)]])))

;; Show color of color text #FFE4C4
(use-package colorful-mode
  :hook
  (prog-mode text-mode))

;; Show the line of an offscreen opening paren
(setopt show-paren-context-when-offscreen 'overlay)

(dolist (hook '(prog-mode-hook text-mode-hook))
  (add-hook hook (lambda () (setq-local show-trailing-whitespace t))))

(defun set-font-size ()
    "Set font size."
  (interactive)
  (set-face-attribute
   'default nil :height
   (string-to-number
    (read-string "Font size: " (number-to-string (face-attribute 'default :height nil))))))

;; Which Key
(use-package which-key
  :hook
  (after-init . which-key-mode)
  :custom
  (which-key-separator " ")
  (which-key-prefix-prefix "+"))

(provide 'fate-ui)
;;; fate-ui.el ends here
