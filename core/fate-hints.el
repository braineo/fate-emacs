;;; fate-hints.el --- hints                          -*- lexical-binding: t; -*-

;; Copyright (C) 2024  binbin

;; Author: Binbin Ye
;; Keywords: hints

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

;; Some useful hints / key bindings I ues less frequently and need some reminding.

;;; Code:


(defvar fate/emacs-hints
  '("Start and finish recording keyboard macros: \\`C-x (', \\`C-x )'"
    "Enable edit mode in occur mode: \\`e' (occur-edit-mode)"
    "Start wgrep in embark export: \\`C-c C-p'"
    "Open file in Hexl mode: \\`M-x hexl-find-file'"
    "Do more with the thing at point or a candidate: \\`s-.'"
    "Case, alignment, highlights, world time and more: \\`M-m'"
    "See which Claude sessions need you: \\`M-m a'"
    "Restore the windows that \\`C-x 1' closed: \\`C-x 1' again"
    "Go back to an earlier place in any file: \\`M-g k'"
    "Jump to a symbol in any open file of the project: \\`M-g I'"
    "Show only the lines that match: \\`M-s u', all again: \\`C-u M-s u'"
    "Pick a TODO of the project, with preview: \\`M-s t'"
    "Replace across files, with preview: \\`M-x fate/rg'"
    "Copy the permanent link of this line: \\`M-w p'"
    "Copy the region as a code block for GitHub: \\`C-c w g'"
    "Rename files by editing their names in dired: \\`C-x C-q'"
    "Regex cheat sheet during isearch: \\`C-c C-h'"
    "Run an earlier keyboard macro: \\`C-c k'"
    "Review a pull request from magit: \\`C-c C-d'"
    "Review your own changes before a push: \\`M-x fate/review-local'")
   "Hints to show at the bottom of the landing page.
Keys are marked up as in a docstring.")



(provide 'fate-hints)
;;; fate-hints.el ends here
