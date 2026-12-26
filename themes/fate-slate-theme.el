;;; fate-slate-theme.el --- A soft theme of dark slate  -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Code:

(require 'fate-themes
         (expand-file-name "fate-themes" (file-name-directory
                                          (or load-file-name buffer-file-name))))

(defconst fate-slate-palette
  (fate-themes-palette
   '((bg-main     "#1a1e25")
     (bg-dim      "#14171e")
     (bg-hl-line  "#23272d")
     (bg-inactive "#23272d")
     (bg-active   "#2b2f36")
     (bg-bar      "#282e38")
     (bg-region   "#262e3d")
     (border      "#3c4047")
     (fg-main     "#e8ebf1")
     (fg-quiet    "#bac1cc")
     (bg-added-faint   "#122519")
     (bg-removed-faint "#331516")))
  "The palette of `fate-slate'.")

(defvar fate-slate-palette-overrides
  (seq-filter (lambda (entry) (assq (car entry) modus-themes-common-palette-overrides))
              fate-slate-palette)
  "What `modus-themes-common-palette-overrides' must not change here.")

(modus-themes-theme
 'fate-slate
 'fate-themes
 "A soft theme of dark slate, legible at 7:1 (WCAG AAA) throughout."
 'dark
 'fate-slate-palette
 nil
 'fate-slate-palette-overrides
 'fate-themes-faces)

;;; fate-slate-theme.el ends here
