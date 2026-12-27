;;; core-packages.el --- core package setup          -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Binbin Ye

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

;; Package configs
(require 'core-load-paths)
(require 'package)

(setopt package-archives '(("gnu"   . "https://elpa.gnu.org/packages/")
                           ("melpa" . "https://melpa.org/packages/")
                           ("etaf"  . "https://etaf.top/packages/"))
        ;; MELPA's date versions (2024…) outrank GNU's 3.x, so pin to GNU.
        package-pinned-packages '((which-key . "gnu"))
        use-package-always-ensure t
        use-package-vc-prefer-newest t)
(when (file-readable-p custom-file) (load custom-file))

(define-advice use-package-vc-install (:around (fn &rest args) warn)
  "Warn when a package can not be fetched, as `:ensure' does."
  (condition-case err
      (apply fn args)
    (error (display-warning 'use-package (error-message-string err) :error))))

;; Built-ins with newer ELPA releases.  `:ensure' and `package-install' never
;; replace an active built-in, `package-upgrade' does; `package-upgrade-all'
;; keeps them current afterwards.  Runs after custom-file so the selection sticks.
(defvar fate-upgraded-builtins '(which-key editorconfig xref tramp)
  "Built-ins kept on their ELPA release.  `make prune' keeps these too.")
(dolist (pkg fate-upgraded-builtins)
  (unless (assq pkg package-alist)
    (unless (assq pkg package-archive-contents) (package-refresh-contents))
    (package-upgrade pkg)))

;; Only enable for benchmarking
(use-package benchmark-init
  :disabled
  :config
  ;; To disable collection of benchmark data after init is done.
  (add-hook 'after-init-hook 'benchmark-init/deactivate))

(defun fate/update-configuration ()
  "Pull the configuration with git, then upgrade the packages."
  (interactive)
  (message "Pulling configuration update from git")
  (let ((default-directory fate-directory))
    (with-temp-buffer
      ;; Packages can be upgraded all the same, as on a branch of one's own
      (unless (eq 0 (process-file "git" nil t nil "pull" "--ff-only"))
        (display-warning 'fate (format "Configuration not updated: %s"
                                       (string-trim (buffer-string)))))))
  (package-upgrade-all t))


;; For user-lisp/
(use-package plz :defer t)
(unless user-lisp-auto-scrape
  (let ((autoloads (expand-file-name ".user-lisp-autoloads.el" user-lisp-directory)))
    (loaddefs-generate user-lisp-directory autoloads)
    (load autoloads nil t)))

(use-package no-littering
  :config
  ;; Auto-save to var/auto-save/ instead of #file# next to the file, so repos stay clean
  (no-littering-theme-backups)
  (with-eval-after-load 'recentf
    (add-to-list 'recentf-exclude (recentf-expand-file-name no-littering-var-directory))
    (add-to-list 'recentf-exclude (recentf-expand-file-name no-littering-etc-directory))))

(setopt native-comp-async-report-warnings-errors 'silent)

(provide 'core-packages)
;;; core-packages.el ends here
