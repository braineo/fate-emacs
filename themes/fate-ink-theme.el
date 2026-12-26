;;; fate-ink-theme.el --- A dark theme just off black  -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Code:

(require 'fate-themes
         (expand-file-name "fate-themes" (file-name-directory
                                          (or load-file-name buffer-file-name))))

(defconst fate-ink-palette
  (fate-themes-palette
   '((bg-main     "#0c0e13")
     (bg-dim      "#07090d")
     (bg-hl-line  "#171a1e")
     (bg-inactive "#171a1e")
     (bg-active   "#2b2e34")
     (bg-bar      "#1c2028")
     (bg-region   "#272e3b")
     (border      "#33353b")
     (fg-main     "#f4f5f8")
     (fg-quiet    "#a5acb7")))
  "The palette of `fate-ink'.")

(defvar fate-ink-palette-overrides
  (seq-filter (lambda (entry) (assq (car entry) modus-themes-common-palette-overrides))
              fate-ink-palette)
  "What `modus-themes-common-palette-overrides' must not change here.")

(modus-themes-theme
 'fate-ink
 'fate-themes
 "A dark theme just off black, legible at 7:1 (WCAG AAA) throughout."
 'dark
 'fate-ink-palette
 nil
 'fate-ink-palette-overrides
 'fate-themes-faces)

;;; fate-ink-theme.el ends here
