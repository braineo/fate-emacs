;;; fate-paper-theme.el --- A light theme just off white  -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; The light counterpart of `fate-ink'.

;;; Code:

(require 'fate-themes
         (expand-file-name "fate-themes" (file-name-directory
                                          (or load-file-name buffer-file-name))))

(fate-themes-define fate-paper light
  "A light theme just off white, legible at 7:1 (WCAG AAA) throughout."
  (bg-main     "#fafbfd")
  (bg-dim      "#f1f3f7")
  (bg-hl-line  "#eff2f6")
  (bg-inactive "#eff2f6")
  (bg-active   "#dadfe6")
  (bg-bar      "#e4e8ee")
  (bg-region   "#d9e4f8")
  (border      "#b6bdc8")
  (fg-main     "#14171d")
  (fg-quiet    "#3f4650"))

;;; fate-paper-theme.el ends here
