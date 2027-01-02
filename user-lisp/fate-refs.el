;;; fate-refs.el --- References of a symbol in a side panel -*- lexical-binding: t; -*-

;;; Commentary:

;; `fate/refs-show-xrefs' shows a list of places it is given, the references
;; of a symbol for one, in a panel like the one of `fate/rg': set
;; `xref-show-xrefs-function' to it.  `g' asks for the list again.
;; Tests: .github/test-fate-rg.el

;;; Code:

(require 'fate-panel)
(require 'project)
(require 'xref)

(defvar fate-refs-buffer "*fate references*")
(defvar-local fate-refs--symbol nil "What the list is about, for the header.")
(defvar-local fate-refs--fetcher nil "Returns the places again, for `g'.")

(defun fate/refs--update-header ()
  ;;  area                                   5 references in 2 files
  (let* ((count (fate/panel--count))
         (files (length fate-panel--results))
         (right (format "%d reference%s in %d file%s "
                        count (if (= count 1) "" "s") files (if (= files 1) "" "s"))))
    (setq header-line-format
          (list " " (propertize (string-replace "%" "%%" (or fate-refs--symbol "")) 'face 'fate-panel-match)
                (propertize " " 'display `(space :align-to (- right ,(string-width right))))
                (propertize right 'face 'shadow)))
    (force-mode-line-update)))

(defun fate/refs--from-xrefs (xrefs)
  "Return XREFS as results, (FILE . MATCHES), files in the order they come.
The text of each line is read from its buffer or file, so that the place
in the line is right whatever the summary of the xref left out."
  (let (groups)
    (dolist (xref xrefs)
      (let* ((loc (xref-item-location xref))
             (file (expand-file-name (xref-location-group loc)))
             (group (or (assoc file groups) (car (push (list file) groups)))))
        (push (list (xref-file-location-line loc) (or (xref-file-location-column loc) 0)
                    (and (xref-match-item-p xref) (xref-match-length xref)))
              (cdr group))))
    (mapcar
     (lambda (group)
       (let ((file (car group)) (visiting (find-buffer-visiting (car group))))
         (with-temp-buffer
           (if visiting (insert-buffer-substring-no-properties visiting)
             (ignore-errors (insert-file-contents file)))
           (cons file
                 (mapcar
                  (pcase-lambda (`(,line ,col ,len))
                    (goto-char (point-min))
                    (forward-line (1- line))
                    (let* ((text (buffer-substring (point) (min (point-max) (1+ (pos-eol)))))
                           (col (min col (max 0 (1- (length text)))))
                           ;; Without a length, the place is the symbol there.
                           (end (cond (len (min (length text) (+ col len)))
                                      ((eq (string-match "\\(?:\\sw\\|\\s_\\)+" text col) col)
                                       (match-end 0)))))
                      (list file line text (and end (list (list col end nil))))))
                  (sort (cdr group) :key (lambda (m) (list (car m) (cadr m)))))))))
     (nreverse groups))))

(defun fate/refs--refresh (&rest _)
  "Ask again for the places of the list."
  (let ((xrefs (condition-case nil (funcall fate-refs--fetcher)
                 (error (user-error "This list cannot be asked for again")))))
    (setq fate-panel--results (fate/refs--from-xrefs xrefs))
    (fate/panel--render)))

(define-derived-mode fate-refs-mode fate-panel-mode "fate-refs"
  "A list of places, the references of a symbol for one.
\\{fate-refs-mode-map}"
  (setq-local fate-panel-header-function #'fate/refs--update-header
              fate-panel--dir default-directory
              revert-buffer-function #'fate/refs--refresh))

;;;###autoload
(defun fate/refs-show-xrefs (fetcher alist)
  "Show the places FETCHER returns in a side panel.
A value for `xref-show-xrefs-function'; ALIST is what xref passes."
  (let ((xrefs (funcall fetcher))
        (symbol (thing-at-point 'symbol t))
        (dir (expand-file-name (or (when-let* ((p (project-current))) (project-root p))
                                   default-directory))))
    (if (not (cl-every (lambda (x) (xref-file-location-p (xref-item-location x))) xrefs))
        ;; Places that are not in files: the plain list knows how to show them.
        (xref--show-xref-buffer (lambda () xrefs) alist)
      (with-current-buffer (get-buffer-create fate-refs-buffer)
        (setq default-directory dir)
        (fate-refs-mode)
        (setq fate-refs--symbol symbol
              fate-refs--fetcher fetcher
              fate-panel--results (fate/refs--from-xrefs xrefs))
        (fate/panel--render)
        (goto-char (point-min))
        (fate/panel-next)
        (let ((win (or (get-buffer-window) (display-buffer (current-buffer)))))
          (set-window-point win (point))
          (select-window win))
        (current-buffer)))))

(provide 'fate-refs)
;;; fate-refs.el ends here
