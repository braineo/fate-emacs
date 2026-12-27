;;; fate-logo.el --- Two swords that cross as Emacs starts -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; `fate-logo' is the logo as an image.  The first time it is shown, its swords
;; swing in from the sides and cross; on a dark background they light up as
;; they meet.

;;; Code:

(defvar fate-directory)

(defconst fate-logo--swing 0.5 "Seconds the swords take to cross.")
(defconst fate-logo--glow 0.6 "Seconds they glow after that.")

(defvar fate-logo--shown nil "Non-nil once the swords have begun to move.")

(defun fate-logo--image (&optional time)
  "Return the logo TIME seconds into the swing, or at rest without TIME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "asset/fate-logo.svg" fate-directory))
    (when time
      (let ((away (expt (max 0 (- 1 (/ time fate-logo--swing))) 3)) ; 1 to 0
            (glow (if (or (< time fate-logo--swing)
                          (eq (frame-parameter nil 'background-mode) 'light))
                      0
                    (max 0 (- 1 (/ (- time fate-logo--swing) fate-logo--glow))))))
        (pcase-dolist
            (`(,from . ,to)
             `(;; Room at the sides, three times the width.
               ("viewBox=\"-560 -474 1120 " . "viewBox=\"-1680 -474 3360 ")
               ("rotate(40)" . ,(format "translate(%f 0) rotate(%f)"
                                        (* -900 away) (+ 40 (* 50 away))))
               ("rotate(-40)" . ,(format "translate(%f 0) rotate(%f)"
                                         (* 900 away) (- -40 (* 50 away))))
               ("</defs>" . ,(format "<filter id=\"glow\"><feGaussianBlur stdDeviation=\"%f\"/>\
<feMerge><feMergeNode/><feMergeNode/><feMergeNode in=\"SourceGraphic\"/></feMerge></filter></defs>\
<g opacity=\"%f\" %s>"
                                     (* 24 glow) (- 1 away)
                                     (if (> glow 0) "filter=\"url(#glow)\"" "")))
               ("</svg>" . "</g></svg>")))
          (goto-char (point-min))
          (while (search-forward from nil t)
            (replace-match to t t)))))
    (create-image (buffer-string) 'svg t :height (* 7 (frame-char-height))
                  :scale 1 :ascent 'center)))

(defun fate-logo--move (logo buffer start)
  "Draw the next frame of LOGO in BUFFER, whose swords began to move at START."
  (let* ((time (- (float-time) start))
         (moving (and (< time (+ fate-logo--swing fate-logo--glow))
                      (get-buffer-window buffer))))
    (image-flush logo)
    (setcdr logo (cdr (fate-logo--image (and moving time))))
    (force-window-update buffer)
    (when moving
      (run-with-timer 0.02 nil #'fate-logo--move logo buffer start))))

;;;###autoload
(defun fate-logo ()
  "Return the logo, to show in the current buffer."
  (if fate-logo--shown
      (fate-logo--image)
    (setq fate-logo--shown t)
    (let ((logo (fate-logo--image 0)))
      (run-with-idle-timer 0 nil (lambda (buffer)
                                   (fate-logo--move logo buffer (float-time)))
                           (current-buffer))
      logo)))

(provide 'fate-logo)
;;; fate-logo.el ends here
