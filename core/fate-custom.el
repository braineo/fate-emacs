;;; fate-custom.el --- custom settings               -*- lexical-binding: t; -*-

;; Copyright (C) 2021  Binbin Ye

;; Author: Binbin Ye
;; Keywords: setting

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

;; Custom settings for fate/emacs

;;; Code:

(defgroup fate nil
  "Customizations for fate/emacs."
  :group 'Convenience)

(defcustom fate/forge-alist
  nil
  "Private setting for forge alist."
  :group 'fate
  :type '(repeat (list (string :tag "Git host")
                     (choice (string :tag "API endpoint")
                             (const  :tag "No API" nil))
                     (string :tag "ID")
                     (symbol :tag "Repository class"))))

(defcustom fate/theme
  'fate-ink
  "Theme to load: `fate-ink' or `fate-slate', which are dark, `fate-paper' or
`fate-mist', which are light, a Modus theme or a doom theme.
Nil means `fate-ink'."
  :group 'fate
  :type '(choice (const nil) symbol))

(provide 'fate-custom)
;;; fate-custom.el ends here
