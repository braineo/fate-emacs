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

;; Speed up initialization. Suggestions taken from Doom emacs configs.
(setq gc-cons-threshold most-positive-fixnum ;; 2^61 bytes
  gc-cons-percentage 0.6)

(defvar custom--file-name-handler-alist file-name-handler-alist)
;; In a fresh clone, init.el prepares user-lisp/ once its packages are there, and
;; installing those needs the handlers, to read .el.gz files.
(if (file-directory-p (locate-user-emacs-file "elpa"))
    (setq file-name-handler-alist nil)
  (setq user-lisp-auto-scrape nil))

(add-hook 'emacs-startup-hook
  (lambda ()
    (setq gc-cons-threshold (* 128 1024 1024)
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

;; Emacs 31 warns about files without a `lexical-binding' cookie.  Skip the
;; warning for third-party packages in elpa/ only; own files still warn.
(define-advice display-warning (:before-until (type &rest _) fate-skip-elpa-lexbind)
  (and (consp type)
       (eq (cadr type) 'missing-lexbind-cookie)
       (stringp (nth 2 type))
       (file-in-directory-p (nth 2 type) (locate-user-emacs-file "elpa/"))))

(provide 'early-init)
;;; early-init.el ends here
