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
;; package.el is activated before init.el (`package-enable-at-startup') and
;; use-package is built in, but Emacs does not even load package.el while
;; there is no elpa/ yet, on the first start.
(require 'core-load-paths)
(require 'package)
(unless package--initialized (package-initialize t))

(setopt package-archives '(("gnu"   . "https://elpa.gnu.org/packages/")
                           ("melpa" . "https://melpa.org/packages/")
                           ("etaf"  . "https://etaf.top/packages/"))
        ;; MELPA's date versions (2024…) outrank GNU's 3.x, so pin to GNU.
        package-pinned-packages '((which-key . "gnu"))
        use-package-always-ensure t
        use-package-vc-prefer-newest t)
(when (file-readable-p custom-file) (load custom-file))

(define-advice use-package-vc-install (:around (fn arg &rest args) keep-going)
  "Warn when the host of a package is out of reach, and go on with init.el.
Remove the empty checkout that is left, for the next start to try again."
  (condition-case-unless-debug err
      (apply fn arg args)
    (error
     (let ((dir (expand-file-name (symbol-name (car arg)) package-user-dir)))
       (when (and (file-directory-p dir) (directory-empty-p dir))
         (delete-directory dir)))
     (display-warning 'use-package
                      (format "Failed to install %s: %s"
                              (car arg) (error-message-string err))
                      :error))))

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
  "Update packages and configure repository."
  (when (executable-find "git")
    (message "Pulling configuration update from git")
    (let ((default-directory fate-directory))
      (call-process "git" nil nil t "pull")))
  (message "Upgrading packages")
  (package-upgrade-all))


;; The first start compiles user-lisp/ at the end of init.el, see early-init.el;
;; until then its autoloads will do.
(when (and fate-first-start (bound-and-true-p user-lisp-directory))
  (let ((autoloads (expand-file-name ".user-lisp-autoloads.el" user-lisp-directory)))
    (loaddefs-generate user-lisp-directory autoloads)
    (load autoloads nil t)))

;; What files in user-lisp/ need as soon as they load.  Emacs compiles those
;; before init.el, when `use-package-always-ensure' is not yet set, so their
;; own `use-package' forms do not install anything.
(use-package plz :defer t)
(use-package gptel :defer t)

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
