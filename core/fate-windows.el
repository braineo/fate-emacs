;;; fate-windows.el --- window management packages   -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Binbin Ye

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

(use-package winner
  :ensure nil
  :hook (after-init . winner-mode)
  :commands (winner-mode winner-undo)
  :init
  (defun toggle-delete-other-windows ()
   "Delete other windows in frame if any, or restore previous window config."
   (interactive)
   (if (and winner-mode
            (equal (selected-window) (next-window)))
       (winner-undo)
     (delete-other-windows)))
  :bind
  ([remap delete-other-windows] . toggle-delete-other-windows)
  :custom
  (winner-boring-buffers '("*Completions*"
                            "*Compile-Log*"
                            "*inferior-lisp*"
                            "*Fuzzy Completions*"
                            "*Apropos*"
                            "*Help*"
                            "*cvs*"
                            "*Buffer List*"
                            "*Ibuffer*"
                            "*esh command on file*")))

;; Core package winum. Easy navigation to different buffers
(use-package winum
  :hook (after-init . winum-mode)
  :bind
  (:map winum-keymap
        ("M-1" . winum-select-window-1)
        ("M-2" . winum-select-window-2)
        ("M-3" . winum-select-window-3)
        ("M-4" . winum-select-window-4)
        ("M-5" . winum-select-window-5)))

;; Select help windows and keep them selected when following links
(setopt help-window-select t
        help-window-keep-selected t)

(use-package shackle
  :commands shackle-mode
  :hook (after-init . shackle-mode)
  :custom
  (shackle-rules
    ;;   :regexp     :select  :custom  :inhibit-window-quit :ignore :other :popup :align :size :frame
    '((flycheck-error-list-mode  :select nil :size 0.2   :align bottom)
      (("*Compile-Log*" "*Messages*" "*Warnings*") :select nil :size 6 :align bottom)
      (calendar-mode :select t :size 0.2 :align bottom)
      ((help-mode helpful-mode)  :select t :size 80 :align right)
      ;; The search and the list of references take turns in one side window.
      (("*fate-rg*" "*fate-rg references*" "*fate-lsp calls*") :select t :size 0.35 :align right))))

(use-package popper
  :hook (after-init . popper-mode)
  :bind (("C-`"   . popper-toggle)
         ("M-`"   . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :custom
  (popper-display-control nil)
  ;; The mode line says so after the number of the window, see fate-ui.el
  (popper-mode-line "")
  (popper-reference-buffers '("\\*Messages\\*"
                              "\\*Warnings\\*"
                              "*Compile-Log*"
                              "Output\\*$"
                              "\\*Async Shell Command\\*"
                              "\\*fate-rg\\*"
                              "\\*fate-rg references\\*"
                              "\\*fate-lsp calls\\*"
                              help-mode  helpful-mode
                              compilation-mode)))

;; Ace window. specify which window to jump to
(use-package ace-window
  :bind
  ("s-w" . ace-window)
  ([remap other-window] . ace-window))

(provide 'fate-windows)
;;; fate-windows.el ends here
