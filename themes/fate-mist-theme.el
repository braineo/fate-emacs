;;; fate-mist-theme.el --- A soft theme of pale slate  -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; The light counterpart of `fate-slate'.

;;; Code:

(require 'fate-themes
         (expand-file-name "fate-themes" (file-name-directory
                                          (or load-file-name buffer-file-name))))

(fate-themes-define fate-mist light
  "A soft theme of pale slate, with code legible at 7:1 (WCAG AAA)."
  (bg-main     "#edf0f5")
  (bg-dim      "#e4e8ef")
  (bg-hl-line  "#e3e8ee")
  (bg-inactive "#e3e8ee")
  (bg-active   "#d8dee7")
  (bg-bar      "#dde2ea")
  (bg-region   "#b9d5fa")
  (border      "#a9b2c0")
  (fg-main     "#1b2029")
  (fg-quiet    "#5e636e"))

;;; fate-mist-theme.el ends here
