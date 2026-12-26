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

(defconst fate-ui--doom-theme
  (and fate/theme (string-prefix-p "doom-" (symbol-name fate/theme)))
  "Whether `fate/theme' is one of the doom themes.")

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

;; A line between windows side by side, wide enough to be seen and dragged.
;; Of windows on top of each other the bars show where one ends.
(setopt window-divider-default-places (if fate-ui--doom-theme t 'right-only)
        window-divider-default-bottom-width 1
        window-divider-default-right-width (if fate-ui--doom-theme 1 3)
        window-combination-resize t)
(window-divider-mode)

;; Taller lines.  For the room beside them see `fate/fit-bars'.
(defun fate/roomy-lines ()
  "Spread the lines of this buffer, the text in the middle of each."
  (setq-local line-spacing '(0.1 . 0.1)))

(unless fate-ui--doom-theme
  (dolist (hook '(prog-mode-hook text-mode-hook conf-mode-hook magit-mode-hook
                  dired-mode-hook help-mode-hook helpful-mode-hook
                  dashboard-mode-hook))
    (add-hook hook #'fate/roomy-lines)))

(when IS-MAC
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . dark)))

;; Theme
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

(defface fate-chip-modified '((t :inherit fate-chip))
  "What `fate-chip' is for, in a file with changes that are not saved.")

(defface fate-chip-inactive '((t :inherit shadow))
  "What `fate-chip' is for, elsewhere.")

;; Fate Ink and Fate Slate, in themes/, stand on top of the Modus themes.
(use-package modus-themes
  :if (not fate-ui--doom-theme)
  :init
  (add-to-list 'custom-theme-load-path (expand-file-name "themes" fate-directory))
  :config
  ;; Not `setopt', which warns that these two know no themes but those of Modus.
  (setq modus-themes-to-toggle '(fate-ink fate-slate)
        modus-themes-to-rotate (append '(fate-ink fate-slate) modus-themes-items))
  (setopt modus-themes-headings '((0 . (1.5)) (1 . (1.35)) (2 . (1.15)) (t . (1.0)))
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
        ;; The line between windows is one with the bars
        `(window-divider ((,c :foreground ,bg-mode-line-active)))
        `(window-divider-first-pixel ((,c :foreground ,bg-mode-line-active)))
        `(window-divider-last-pixel ((,c :foreground ,bg-mode-line-active)))
        ;; A thin bar, see `fate-diff-hl-bar'
        `(diff-hl-insert ((,c :foreground ,bg-added-fringe :background ,fringe)))
        `(diff-hl-delete ((,c :foreground ,bg-removed-fringe :background ,fringe)))
        `(diff-hl-change ((,c :foreground ,bg-changed-fringe :background ,fringe))))
      (setopt highlight-parentheses-colors (fate/parentheses-colors))))

  (add-hook 'modus-themes-after-load-theme-hook #'fate/modus-themes-custom-faces)
  ;; Modus knows of a theme once it is loaded, and toggles none but those.
  (dolist (theme '(fate-ink fate-slate))
    (load-theme theme t t))
  (modus-themes-load-theme (or fate/theme 'fate-ink)))

;; Menus end at the echo area, which needs no line of its own above it.
(setopt transient-mode-line-format nil)

(defun fate/panel-background ()
  "Set this buffer apart from code by the background of `fate-panel'."
  (face-remap-add-relative 'default 'fate-panel)
  (face-remap-add-relative 'fringe 'fate-panel))

(defvar doom-modeline-height)

;; Bars.  The one at the top of a window says where its content is: the
;; breadcrumb, the search, the tabs, the file under review.  It stays while
;; that scrolls below it.  The one at the bottom, the mode line, says how the
;; buffer stands.  Both are of one color and one height, and what is on in
;; them is a chip.  They go from edge to edge, while the text between them
;; stands in by a character: below the path, above the number of the window.
(defun fate/fit-bars (&rest _)
  "Make the bars at the top of windows as tall as the mode line.
Make the fringes as wide as a character, for the text to be in line."
  (when (and (display-graphic-p) (not fate-ui--doom-theme))
    (let ((padding (round (* 0.3 (frame-char-height)))))
      (setq doom-modeline-height (+ (frame-char-height) (* 2 padding)))
      ;; and a pixel, as of `doom-modeline-bar-width'
      (set-fringe-mode (1+ (frame-char-width)))
      (dolist (face '(header-line tab-line))
        (set-face-attribute
         face nil :box `(:line-width (1 . ,padding)
                         :color ,(face-background face nil 'default)))))))

(add-hook 'after-init-hook #'global-fate-path-bar-mode)
(add-hook 'window-setup-hook #'fate/fit-bars)
(add-hook 'enable-theme-functions #'fate/fit-bars)

(dolist (hook '(fate-rg-mode-hook fate-portfolio-view-mode-hook
                fate-worldtime-mode-hook fate-currency-mode-hook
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
  (doom-modeline-bar-width 1)
  (doom-modeline-vcs-max-length 28)
  (doom-modeline-window-width-limit 70)
  (doom-modeline-position-column-line-format '("L%l:%c"))
  (doom-modeline-total-line-number t)
  (doom-modeline-indent-info t)
  (doom-modeline-enable-word-count t)
  (doom-modeline-continuous-word-count-modes
    '(markdown-mode markdown-ts-mode gfm-mode org-mode fate-portfolio-mode))
  (doom-modeline-unicode-number nil)
  :config
  (column-number-mode)
  ;; In a narrow window these make room for the branch and the diagnostics.
  (dolist (segment '(doom-modeline-segment--indent-info
                     doom-modeline-segment--buffer-encoding))
    (advice-add segment :before-while
                (lambda (&rest _) (> (window-total-width) 110))))
  ;; So does the name of the language, whose icon stays, in a narrower one.
  (dolist (segment '(doom-modeline-segment--misc-info
                     doom-modeline-segment--major-mode))
    (advice-add segment :before-while
                (lambda (&rest _)
                  (or (not buffer-file-name) (> (window-total-width) 95)))))
  (define-advice doom-modeline-segment--bar (:filter-return (bar) flush)
    "Have no space after BAR, for the number to be at the edge."
    (and bar (substring bar 0 -1)))
  (define-advice doom-modeline-segment--window-number (:override () chip)
    "Show the number of the window, and by its color how the buffer stands."
    (let ((number (if (fboundp 'winum-get-number-string)
                      (winum-get-number-string)
                    "")))
      (concat
       (propertize (if (string-empty-p (or number "")) " "
                     (format " %s " (substring-no-properties number)))
                   'face (cond ((not (doom-modeline--active)) 'fate-chip-inactive)
                               ((and (buffer-modified-p) buffer-file-name)
                                'fate-chip-modified)
                               (t 'fate-chip))
                   'help-echo "M-1 to M-9: go to the window of that number")
       (and (bound-and-true-p popper-popup-status)
            (propertize " popup" 'face 'shadow))
       " ")))
  ;; The number of the window is what changes color with the state.
  (define-advice doom-modeline-buffer-file-state-icon (:filter-args (args) quiet)
    "Show the lock and the like in no color of a warning."
    (append (butlast args) '(shadow)))
  (define-advice doom-modeline-update-flycheck (:after (&rest _) quiet)
    "Have a color only for the kinds of diagnostics there are."
    (when doom-modeline--flycheck
      (let ((text (copy-sequence doom-modeline--flycheck)))
        (pcase-dolist (`(,kind . ,count) (doom-modeline--flycheck-count-errors))
          (when (zerop count)
            (let ((face (pcase kind
                          ('error 'doom-modeline-urgent)
                          ('warning 'doom-modeline-warning)
                          ('info 'doom-modeline-info)))
                  (pos 0))
              (while (< pos (length text))
                (let ((next (next-single-property-change pos 'face text (length text)))
                      (value (get-text-property pos 'face text)))
                  (put-text-property pos next 'face
                                     (if (consp value)
                                         (cl-subst 'shadow face value)
                                       (if (eq value face) 'shadow value))
                                     text)
                  (setq pos next))))))
        (setq doom-modeline--flycheck text)))))

(defface fate-logo-name '((t :inherit shadow :height 1.3))
  "The name below the logo.")

(defun fate/logo (size)
  "Return the logo as an image SIZE pixels tall, in the colors of the theme.
Three blades turn around a point."
  (let* ((color (lambda (face) (or (face-foreground face nil t) "#888888")))
         (blade (lambda (angle from to id)
                  (format "<linearGradient id='%s' x1='0' y1='1' x2='1' y2='0'>
<stop offset='0' stop-color='%s'/><stop offset='1' stop-color='%s'/></linearGradient>
<path transform='rotate(%d 100 100)' fill='url(#%s)'
 d='M100 82 C96 52 108 24 140 6 C136 40 146 66 118 90 C113 85 107 82 100 82 Z'/>"
                          id from to angle id))))
    (create-image
     (concat "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 200 200'>"
             (funcall blade 0 (funcall color 'link) (funcall color 'font-lock-keyword-face) "a")
             (funcall blade 120 (funcall color 'font-lock-keyword-face)
                      (funcall color 'font-lock-function-name-face) "b")
             (funcall blade 240 (funcall color 'font-lock-function-name-face)
                      (funcall color 'link) "c")
             (format "<circle cx='100' cy='100' r='8' fill='%s'/></svg>"
                     (funcall color 'default)))
     'svg t :height size :scale 1 :ascent 'center)))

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
  (defun fate/dashboard-insert-logo ()
    "Insert the logo, some way down the window, and the name below it."
    (insert (make-string (max 1 (/ (- (window-height) 32) 3)) ?\n))
    (when (and (display-graphic-p) (image-type-available-p 'svg))
      (let ((logo (fate/logo (* 7 (frame-char-height)))))
        (insert (propertize " " 'display
                            `(space :align-to (- center (0.5 . ,logo))))
                (propertize " " 'display logo)
                "\n\n")))
    (dashboard-insert-center (propertize "f a t e" 'face 'fate-logo-name))
    (insert "\n\n"))

  (defun fate/dashboard-dim-directories (&rest _)
    "Have the name of each file stand out from where it is."
    (when-let* ((buffer (get-buffer dashboard-buffer-name)))
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-min))
          (while (re-search-forward "[~/][^ \n]*/\\(?:[^/ \n]+$\\)" nil t)
            (let ((ov (make-overlay (match-beginning 0)
                                    (save-excursion (search-backward "/") (1+ (point))))))
              (overlay-put ov 'evaporate t)
              (overlay-put ov 'face 'shadow)))))))

  (advice-add 'dashboard-insert-startupify-lists :after #'fate/dashboard-dim-directories)

  (defun fate/dashboard-goto-first (&rest _)
    "Start out on the first recent file, past the space above it."
    (when-let* ((buffer (get-buffer dashboard-buffer-name)))
      (with-current-buffer buffer
        (when (and (bobp) (dashboard--goto-section 'recents))
          (when-let* ((window (get-buffer-window)))
            (set-window-point window (point)))))))

  (defun fate/dashboard-line ()
    "Return where the item at point is, for `hl-line-range-function'."
    (save-excursion
      (let ((end (pos-eol)))
        (back-to-indentation)
        (if (get-char-property (point) 'button)
            (cons (max (pos-bol) (1- (point))) end)
          (cons end end)))))

  (add-hook 'dashboard-mode-hook
            (lambda ()
              (setq-local hl-line-range-function #'fate/dashboard-line)))

  (advice-add 'dashboard-insert-startupify-lists :after #'fate/dashboard-goto-first)
  (add-hook 'dashboard-after-initialize-hook #'fate/dashboard-goto-first)

  (setq dashboard-startupify-list '(fate/dashboard-insert-logo
                                    dashboard-insert-navigator
                                    dashboard-insert-newline
                                    dashboard-insert-items
                                    dashboard-insert-newline
                                    dashboard-insert-init-info
                                    dashboard-insert-newline
                                    dashboard-insert-footer)

        ;; Format: "(icon title help action face prefix suffix)"
        dashboard-navigator-buttons
        `(((,(when (display-graphic-p)
               (nerd-icons-codicon "nf-cod-folder"))
             "Projects" "Switch to a project"
             (lambda (&rest _) (call-interactively #'projectile-switch-project))
             nil "" "    ")
           (,(when (display-graphic-p)
               (nerd-icons-codicon "nf-cod-search"))
             "Search" "Search a directory"
             (lambda (&rest _) (call-interactively #'consult-ripgrep))
             nil "" "    ")
           (,(when (display-graphic-p)
               (nerd-icons-codicon "nf-cod-settings_gear"))
             "Settings" "Open the settings of Fate Emacs"
             (lambda (&rest _) (find-file custom-file)) nil "" "    ")
           (,(when (display-graphic-p)
               (nerd-icons-codicon "nf-cod-github"))
             "Homepage" "Browse homepage"
             (lambda (&rest _) (browse-url FATE-HOME)) nil "" "    ")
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
