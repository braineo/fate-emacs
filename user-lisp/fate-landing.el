;;; fate-landing.el --- The page Emacs starts on -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; `fate-landing' shows the logo above the latest projects and files, a key
;; next to each, and the Claude sessions if `fate-agents-mode' is on.  In the
;; page:
;;
;; - 1 to 9 and 0 open the item with that key, RET or a click the one at point.
;; - n and p, j and k, TAB or the arrows move between items.
;; - a lists all sessions.
;; - DEL forgets the item at point, g draws the page anew
;;   with another hint, u updates Emacs.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'hl-line)
(require 'info) ; for `Info-quoted'
(require 'recentf)
(require 'seq)
(require 'svg)

(defvar fate/emacs-hints)
(defvar package-activated-list)
(defvar fate-agents-update-hook)
(declare-function fate-agents-items "fate-agents")
(declare-function fate/agents "fate-agents")
(declare-function fate-logo "fate-logo")
(declare-function fate/update-configuration "core-packages")
(declare-function nerd-icons-icon-for-file "nerd-icons")
(declare-function nerd-icons-codicon "nerd-icons")
(declare-function nerd-icons-mdicon "nerd-icons")
(declare-function projectile-load-known-projects "projectile")
(declare-function projectile-remove-known-project "projectile")
(declare-function projectile-switch-project-by-name "projectile")

(defface fate-landing-title '((t :inherit shadow :height 1.3))
  "The name below the logo." :group 'convenience)
(defface fate-landing-heading '((t :inherit bold))
  "Headings of the landing page." :group 'convenience)
(defface fate-landing-key '((t :inherit bold))
  "Keys on the landing page." :group 'convenience)

(defface fate-landing-cap '((t :inherit fate-chip-inactive :foreground unspecified))
  "Keycaps in the hint, whose edge has the color of `shadow'."
  :group 'convenience)

(defconst fate-landing--width 76 "Columns the page takes, in a window with room.")
(defconst fate-landing--count 5 "Number of projects, of files, and of agents.")

(defvar-local fate-landing--logo nil "The logo, kept as it may be moving.")
(defvar-local fate-landing--hint nil "The hint at the bottom.")
(defvar-local fate-landing--agents nil "The agents shown.")

(define-button-type 'fate-landing-item
  'face nil 'follow-link t 'help-echo nil
  'action (lambda (button) (funcall (button-get button 'open))))

;;; What to show

(defun fate-landing--existing (files)
  "Return the first of FILES that exist; remote ones are taken to."
  (cl-loop for file in files
           when (or (file-remote-p file) (file-exists-p file))
           collect file into found
           until (length= found fate-landing--count)
           finally return found))

(defun fate-landing--projects ()
  "Return the known projects."
  (when (require 'projectile nil t)
    (projectile-load-known-projects)))

(defun fate-landing--agents ()
  "Return the first of the agents, as `fate-agents-items' does."
  (when (bound-and-true-p fate-agents-mode)
    (seq-take (fate-agents-items) fate-landing--count)))

(defun fate-landing--shorten (text width)
  "Return TEXT in at most WIDTH columns, cut in the middle."
  (if (<= (string-width text) width)
      text
    (let ((head (/ (1- width) 2)))
      (concat (truncate-string-to-width text head)
              "…"
              (substring text (- (length text) (- width head 1)))))))

;;; Drawing

(defun fate-landing--at (column)
  "Return a space up to COLUMN, counted from the center of the window."
  (propertize " " 'display `(space :align-to (+ center ,column))))

(defun fate-landing--insert-center (text)
  "Insert TEXT as a line in the center."
  (insert (propertize " " 'display
                      `(space :align-to (- center (,(/ (string-pixel-width text) 2)))))
          text "\n"))

(defun fate-landing--cap (key)
  "Return KEY as a keycap, or as in a manual where there are no images."
  (if (not (and (display-graphic-p) (image-type-available-p 'svg)))
      (propertize key 'face 'Info-quoted)
    (let* ((width (+ (string-pixel-width key) 12))
           (height (+ (frame-char-height) 5))
           (edge (face-foreground 'shadow nil t))
           (svg (svg-create width height)))
      ;; The lower edge is thicker, as of a key seen from the front
      (svg-rectangle svg 0.5 1.5 (1- width) (- height 2) :rx 4
                     :fill edge :fill-opacity 0.6)
      (svg-rectangle svg 0.5 0.5 (1- width) (- height 3) :rx 4
                     :fill (face-background 'fate-landing-cap nil 'default)
                     :stroke edge :stroke-opacity 0.6)
      (svg-text svg key :x (/ width 2.0) :y (- (/ height 2.0) 1)
                :text-anchor "middle" :dominant-baseline "central"
                :font-family (face-attribute 'default :family)
                :font-size (aref (font-info (face-font 'default)) 2)
                :fill (face-foreground 'fate-landing-cap nil 'default))
      (propertize key 'display (svg-image svg :scale 1 :ascent 'center)))))

(defun fate-landing--caps (keys)
  "Return KEYS, such as \"C-x (\", with a cap for each; a command has none."
  (if (string-prefix-p "M-x " keys)
      (concat (fate-landing--cap "M-x") " "
              (propertize (substring keys 4) 'face 'Info-quoted))
    (mapconcat #'fate-landing--cap (split-string keys " ") " ")))

(defun fate-landing--insert-heading (heading width &optional key)
  "Insert HEADING, with KEY at its end, the page being WIDTH wide."
  (let* ((right (/ width 2)) (left (- right)))
    (insert (propertize " " 'line-prefix (fate-landing--at left))
            (propertize heading 'face 'fate-landing-heading)
            (if key
                (concat (fate-landing--at (- right 4))
                        (propertize (format " %s " key) 'face 'fate-landing-key))
              "")
            "\n")))

(defun fate-landing--insert-item (icon name where label width &rest properties)
  "Insert a line with ICON, NAME, WHERE and LABEL, the page being WIDTH wide.
It is a button with PROPERTIES."
  (let* ((right (/ width 2)) (left (- right)) (start (point)))
    (insert " " icon
            (fate-landing--at (+ left 5)) name
            (fate-landing--at (- right 5 (string-width where))) where
            (fate-landing--at (- right 4))
            (propertize label 'face 'fate-landing-key)
            (fate-landing--at right))
    (apply #'make-text-button start (point) 'type 'fate-landing-item properties)
    (put-text-property start (point) 'line-prefix (fate-landing--at left))
    (insert "\n")))

(defun fate-landing--insert-section (heading icon-fn files first-key width open forget)
  "Insert HEADING and an item for each of FILES, the page being WIDTH wide.
ICON-FN returns the icon of a file.  The keys count up from FIRST-KEY.
OPEN and FORGET are called with the file."
  (fate-landing--insert-heading heading width)
  (unless files
    (insert (propertize " " 'line-prefix (fate-landing--at (- (/ width 2))))
            (propertize "None yet" 'face 'shadow) "\n"))
  (cl-loop
   for file in files
   for key from first-key
   do (let* ((file file) ; `cl-loop' reuses the variable, and the buttons keep it
             (path (directory-file-name (abbreviate-file-name file)))
             (name (fate-landing--shorten (file-name-nondirectory path) (- width 14)))
             (room (- width 14 (string-width name)))
             (where (if (< room 8) ""
                      (fate-landing--shorten
                       (directory-file-name (or (file-name-directory path) "")) room))))
        (fate-landing--insert-item
         (if (and (display-graphic-p) (require 'nerd-icons nil t))
             (funcall icon-fn file)
           "")
         name (propertize where 'face 'shadow) (format " %d " (% key 10)) width
         'key (% key 10)
         'open (lambda () (funcall open file))
         'forget (lambda () (funcall forget file)))))
  (insert "\n"))

(defun fate-landing--insert-agents (width)
  "Insert the agents, if there are any, the page being WIDTH wide."
  (when fate-landing--agents
    (fate-landing--insert-heading "Agents" width "a")
    (pcase-dolist (`(,key ,name ,project ,state ,open) fate-landing--agents)
      (let ((where (concat (propertize project 'face 'shadow) "  " state)))
        (fate-landing--insert-item
         (if (and (display-graphic-p) (require 'nerd-icons nil t))
             (nerd-icons-mdicon "nf-md-robot" :face 'shadow)
           "")
         (fate-landing--shorten name (max 8 (- width 14 (string-width where))))
         where "" width 'key key 'open open)))
    (insert "\n")))

(defun fate-landing--insert-footer ()
  "Insert the button to update, some facts and a hint."
  (let ((keys (propertize " u " 'face 'fate-landing-key))
        (facts (propertize (format "   %d packages   started in %s"
                                   (length package-activated-list)
                                   (emacs-init-time "%.2f s"))
                           'face 'shadow)))
    (fate-landing--insert-center
     (concat (make-text-button (concat keys " Update") nil
                               'type 'fate-landing-item
                               'key 'update
                               'open (lambda ()
                                       (call-interactively #'fate/update-configuration)))
             facts)))
  (when fate-landing--hint
    (insert "\n")
    (fate-landing--insert-center
     (replace-regexp-in-string
      "\\\\`\\([^']+\\)'"
      (lambda (keys) (save-match-data (fate-landing--caps (substring keys 2 -1))))
      (propertize fate-landing--hint 'face '(italic shadow)) t t))))

(defun fate-landing--draw (&rest _)
  "Draw the page to fit its window, with point on the item it was on."
  (when-let* ((window (get-buffer-window nil t)))
    (let ((inhibit-read-only t)
          (width (min fate-landing--width (- (window-width window) 4)))
          (key (fate-landing--key))
          agents-start agents-height)
      (setq fate-landing--agents (fate-landing--agents))
      (erase-buffer)
      (when (and (display-graphic-p) (image-type-available-p 'svg))
        (unless fate-landing--logo
          (setq fate-landing--logo (fate-logo)))
        (insert (propertize " " 'display
                            `(space :align-to (- center (0.5 . ,fate-landing--logo))))
                (propertize " " 'display fate-landing--logo)
                "\n\n"))
      (fate-landing--insert-center (propertize "f a t e" 'face 'fate-landing-title))
      (insert "\n\n")
      (fate-landing--insert-section
       "Projects" (lambda (_) (nerd-icons-codicon "nf-cod-repo" :face 'shadow))
       (fate-landing--existing (fate-landing--projects))
       1 width #'projectile-switch-project-by-name #'projectile-remove-known-project)
      (fate-landing--insert-section
       "Recent files" #'nerd-icons-icon-for-file
       (fate-landing--existing recentf-list)
       (1+ fate-landing--count) width #'find-file
       (lambda (file) (setq recentf-list (delete file recentf-list))))
      (setq agents-start (point))
      (fate-landing--insert-agents width)
      (setq agents-height
            (if (= agents-start (point)) 0
              (cdr (window-text-pixel-size window agents-start (point)))))
      (fate-landing--insert-footer)
      ;; A third of the room that is left goes above.  The agents do not count,
      ;; for what is above them to stay in place as they come and go.
      (let ((room (- (window-body-height window t)
                     (cdr (window-text-pixel-size window (point-min) (point-max))))))
        (goto-char (point-min))
        (insert (make-string (max 1 (/ (min room (/ (+ room agents-height) 3))
                                       (window-default-line-height window)))
                             ?\n)))
      (fate-landing--goto (or key 1))
      (set-window-start window (point-min))
      (set-window-point window (point)))))

;;; Keys

(defun fate-landing--key ()
  "Return the key of the item at point."
  (when-let* ((button (button-at (point))))
    (button-get button 'key)))

(defun fate-landing--goto (key)
  "Go to the item with KEY, or else to the first, and return its button."
  (goto-char (point-min))
  (if-let* ((match (text-property-search-forward 'key key t)))
      (goto-char (prop-match-beginning match))
    (forward-button 1 t nil t))
  (button-at (point)))

(defun fate-landing-next (n)
  "Move N items down, around the end."
  (interactive "p")
  (forward-button n t))

(defun fate-landing-previous (n)
  "Move N items up, around the start."
  (interactive "p")
  (forward-button (- n) t))

(defun fate-landing-open ()
  "Open the item whose key was pressed."
  (interactive)
  (let ((key (- last-command-event ?0)))
    (unless (text-property-any (point-min) (point-max) 'key key)
      (user-error "No item %d" key))
    (push-button (button-start (fate-landing--goto key)))))

(defun fate-landing-update ()
  "Update Fate Emacs."
  (interactive)
  (call-interactively #'fate/update-configuration))

(defun fate-landing-forget ()
  "Drop the item at point from the list it is in.  No file is deleted."
  (interactive)
  (let* ((button (button-at (point)))
         (forget (and button (button-get button 'forget))))
    (unless forget (user-error "Nothing to forget here"))
    (funcall forget)
    (fate-landing--draw)))

(defvar-keymap fate-landing-mode-map
  :parent (make-composed-keymap button-buffer-map special-mode-map)
  "RET" #'push-button
  "n" #'fate-landing-next
  "j" #'fate-landing-next
  "<down>" #'fate-landing-next
  "C-n" #'fate-landing-next
  "TAB" #'fate-landing-next
  "p" #'fate-landing-previous
  "k" #'fate-landing-previous
  "<up>" #'fate-landing-previous
  "C-p" #'fate-landing-previous
  "<backtab>" #'fate-landing-previous
  "a" #'fate/agents
  "u" #'fate-landing-update
  "DEL" #'fate-landing-forget
  "<delete>" #'fate-landing-forget)

(dotimes (n 10)
  (keymap-set fate-landing-mode-map (number-to-string n) #'fate-landing-open))

(defun fate-landing--line ()
  "Return where the item at point is, for `hl-line-range-function'."
  (if-let* ((button (button-at (point))))
      (cons (button-start button) (button-end button))
    (cons (point) (point))))

(defun fate-landing--pick-hint ()
  "Pick a hint other than the one shown."
  (when-let* ((hints (remove fate-landing--hint (bound-and-true-p fate/emacs-hints))))
    (setq fate-landing--hint (seq-random-elt hints))))

(defun fate-landing--revert (&rest _)
  "Draw the page anew, with another hint."
  (fate-landing--pick-hint)
  (fate-landing--draw))

(defun fate-landing--follow-theme (&rest _)
  "Draw the page anew, as images do not follow the theme."
  (when-let* ((window (get-buffer-window "*fate*" t)))
    (with-selected-window window (fate-landing--draw))))

(defun fate-landing--follow-agents ()
  "Draw the page anew if the agents are not those shown."
  (when-let* ((window (get-buffer-window "*fate*" t)))
    (with-selected-window window
      ;; Without the functions, which are new ones each time
      (unless (equal (mapcar #'butlast (fate-landing--agents))
                     (mapcar #'butlast fate-landing--agents))
        (fate-landing--draw)))))

(define-derived-mode fate-landing-mode special-mode "Landing"
  "The page Emacs starts on."
  (setq-local cursor-type nil
              truncate-lines t
              line-spacing '(0.3 . 0.3)
              hl-line-range-function #'fate-landing--line
              revert-buffer-function #'fate-landing--revert)
  (fate-landing--pick-hint)
  (add-hook 'enable-theme-functions #'fate-landing--follow-theme)
  (add-hook 'fate-agents-update-hook #'fate-landing--follow-agents)
  (add-hook 'window-size-change-functions
            (lambda (window)
              (with-selected-window window (fate-landing--draw)))
            nil t))

;;;###autoload
(defun fate-landing ()
  "Show the latest projects and files, and the Claude sessions."
  (interactive)
  (switch-to-buffer (get-buffer-create "*fate*"))
  (unless (derived-mode-p 'fate-landing-mode)
    (fate-landing-mode))
  (fate-landing--draw))

(provide 'fate-landing)
;;; fate-landing.el ends here
