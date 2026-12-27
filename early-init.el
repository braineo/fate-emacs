;;; early-init.el ---                                -*- lexical-binding: t; -*-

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

(defvar fate-first-start (not (file-directory-p (locate-user-emacs-file "elpa/")))
  "Whether this start is the one that installs the packages.")

;; Speed up initialization. Suggestions taken from Doom emacs configs.
(setq gc-cons-threshold most-positive-fixnum ;; 2^61 bytes
  gc-cons-percentage 0.6)

(defvar custom--file-name-handler-alist file-name-handler-alist)
;; Not while installing packages, which has to read the .el.gz files of Emacs.
(unless fate-first-start
  (setq file-name-handler-alist nil))

(add-hook 'emacs-startup-hook
  (lambda ()
    (setq gc-cons-threshold 16777216 ;; 16mb
          gc-cons-percentage 0.1
          file-name-handler-alist custom--file-name-handler-alist)))

(when (featurep 'native-compile)
  (startup-redirect-eln-cache
   (convert-standard-filename (expand-file-name "var/eln-cache/" user-emacs-directory))))

(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)

;; maximize to full screen on start
(add-to-list 'initial-frame-alist '(fullscreen . maximized))

(setopt frame-inhibit-implied-resize t)
(setopt frame-resize-pixelwise t)
;; Always load newest byte code
(setopt load-prefer-newer t)

(setopt initial-scratch-message "")

;; Skip what is warned of while third-party packages in elpa/ are compiled, and
;; that their files have no `lexical-binding' cookie (Emacs 31).  Own files
;; still warn, and so does a package that fails to install.
(define-advice display-warning (:before-until (type &rest _) fate-skip-elpa)
  (when-let* ((file (if (eq (car-safe (cdr-safe type)) 'missing-lexbind-cookie)
                         (nth 2 type)
                       (bound-and-true-p byte-compile-current-file)))
              ((stringp file)))
    (file-in-directory-p file (locate-user-emacs-file "elpa/"))))

;; Emacs 31 compiles user-lisp/ before init.el.  On the first start the packages
;; it needs are not there yet, so leave it to the end of init.el.
(defvar user-lisp-auto-scrape)
(when fate-first-start
  (setq user-lisp-auto-scrape nil))

(provide 'early-init)
;;; early-init.el ends here
