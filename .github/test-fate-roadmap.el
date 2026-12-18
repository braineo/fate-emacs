;;; test-fate-roadmap.el --- Tests for fate-roadmap -*- lexical-binding: t; -*-

;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(require 'org-capture)
(require 'fate-roadmap)

(defun frm-test--org ()
  "A small roadmap; its dated lines are relative to today."
  (format "\
#+TODO: BACKLOG IMPLEMENT BLOCK | DONE
#+PROPERTY: CAPACITY 3m

* Projects
** IMPLEMENT Alpha
:PROPERTIES:
:ASSIGNEE: Ann
:EFFORT:   4m
:END:
<2020-01-01 Wed> Old news
%s Fresh news
** IMPLEMENT Beta
:PROPERTIES:
:ASSIGNEE: Bob
:EFFORT:   2m
:TEAM:     Ann 1m, Cy
:END:
*** Notes
Not an initiative.
** BLOCK Gamma
:PROPERTIES:
:ASSIGNEE: Bob
:EFFORT:   10d
:END:
** IMPLEMENT Delta
** BACKLOG Epsilon
** DONE Zeta
:PROPERTIES:
:ASSIGNEE: Ann
:EFFORT:   5m
:END:
** Archive                                                          :ARCHIVE:
*** DONE Old
:PROPERTIES:
:ASSIGNEE: Bob
:EFFORT:   9m
:END:
" (format-time-string "<%Y-%m-%d %a>")))

(defmacro frm-test--with-roadmap (&rest body)
  "Run BODY in an Org buffer holding the test roadmap."
  `(with-temp-buffer
     (insert (frm-test--org))
     (org-mode)
     (set-buffer-modified-p nil)
     ,@body))

(ert-deftest frm-read ()
  "Initiatives get their state, order, DRI and latest dated line."
  (frm-test--with-roadmap
   (let* ((text (buffer-string))
          (model (fate/roadmap-read))
          (items (plist-get model :items))
          (item (lambda (title)
                  (seq-find (lambda (item) (equal (plist-get item :title) title)) items))))
     ;; Blocked first, the unowned next, the quiet one, the healthy one,
     ;; then what is not started or done; the archive is left out.
     (should (equal (mapcar (lambda (item) (plist-get item :title)) items)
                    '("Gamma" "Delta" "Beta" "Alpha" "Epsilon" "Zeta")))
     (should (equal (mapcar (lambda (item) (plist-get item :state)) items)
                    '(blocked unowned stale ok backlog done)))
     ;; The newest dated line wins, wherever it stands.
     (should (equal (plist-get (funcall item "Alpha") :age) 0))
     (should (equal (plist-get (funcall item "Alpha") :note) "Fresh news"))
     ;; Bob leads Beta; Ann's month on it is hers, and Cy's is not said.
     (should (equal (fate/roadmap-owner (funcall item "Beta")) "Bob +2"))
     (should (equal (fate/roadmap-effort (plist-get (funcall item "Beta") :effort)) "3m"))
     (should (equal (fate/roadmap-owner (funcall item "Delta")) "no DRI"))
     ;; Load counts started, unfinished work: not Zeta, not the archive.
     (should (equal (mapcar (lambda (person)
                              (list (car person) (fate/roadmap-effort (cadr person))))
                            (plist-get model :people))
                    '(("Ann" "5m") ("Bob" "2.3m") ("Cy" "–"))))
     (should (equal (fate/roadmap-effort (plist-get model :capacity)) "3m"))
     (should (equal (mapcar #'cadr (fate/roadmap-tiles model)) '(4 1 0 1 1 0)))
     (should-not (buffer-modified-p))
     (should (equal (buffer-string) text)))))

(ert-deftest frm-nested ()
  "A project's parts stand under it and add up into it."
  (with-temp-buffer
    (insert (format "\
#+TODO: BACKLOG IMPLEMENT BLOCK | DONE

* Projects
** IMPLEMENT Calm
:PROPERTIES:
:ASSIGNEE: Ann
:END:
<2020-01-01 Wed> Fine
*** Old                                                            :ARCHIVE:
%s Archived news
** BACKLOG Big
:PROPERTIES:
:ASSIGNEE: Ann
:EFFORT:   1m
:HEALTH:   At-Risk
:END:
<2020-01-01 Wed> Kicked off
*** IMPLEMENT Part one
SCHEDULED: <2030-02-01 Fri>
:PROPERTIES:
:ASSIGNEE: Bob
:EFFORT:   2m
:END:
%s Going
*** Notes
**** BLOCK Part two
DEADLINE: <2030-06-30 Sun>
:PROPERTIES:
:ASSIGNEE: Cy
:EFFORT:   3m
:END:
" (format-time-string "<%Y-%m-%d %a>") (format-time-string "<%Y-%m-%d %a>")))
    (org-mode)
    (let* ((model (fate/roadmap-read))
           (items (plist-get model :items))
           (big (seq-find (lambda (item) (equal (plist-get item :title) "Big")) items)))
      ;; Big is not started, but its blocked part puts it first, its parts
      ;; under it: a heading between them that is no initiative is skipped.
      (should (equal (mapcar (lambda (item)
                               (list (plist-get item :title) (plist-get item :depth)))
                             items)
                     '(("Big" 0) ("Part two" 1) ("Part one" 1) ("Calm" 0))))
      (should (equal (fate/roadmap-effort (plist-get big :effort)) "6m"))
      (should (equal (list (plist-get big :start) (plist-get big :deadline))
                     '("2030-02-01" "2030-06-30")))
      ;; A part's news keeps Big fresh, but Big's note is its own.
      (should (equal (plist-get big :age) 0))
      (should (equal (plist-get big :note) "Kicked off"))
      ;; Nor is what is archived under Calm news of it.
      (let ((calm (seq-find (lambda (item) (equal (plist-get item :title) "Calm")) items)))
        (should (equal (plist-get calm :note) "Fine"))
        (should (> (plist-get calm :age) 0)))
      ;; Big's health is its own: Part one is not at risk for it.
      (should (equal (plist-get (seq-find (lambda (item)
                                            (equal (plist-get item :title) "Part one"))
                                          items)
                                :state)
                     'ok))
      ;; The counts are of wholes: Big once, not once per part.
      (should (equal (mapcar #'cadr (fate/roadmap-tiles model)) '(2 1 0 1 0 0)))
      ;; Load is each initiative's own share, not counted twice.
      (should (equal (mapcar (lambda (person)
                               (list (car person) (fate/roadmap-effort (cadr person))))
                             (plist-get model :people))
                     '(("Cy" "3m") ("Bob" "2m") ("Ann" "–"))))
      (with-temp-buffer
        (fate/roadmap--draw model)
        (goto-char (point-min))
        (should (search-forward "Big" nil t))
        (should (search-forward "   ● Part two" nil t))
        (should-not (search-forward "Not started" nil t))))
    ;; The menu is about the part point is in.
    (goto-char (point-min))
    (search-forward "Part two")
    (forward-line 2)
    (should (equal (org-with-point-at (fate/roadmap--find-target)
                     (org-get-heading t t t t))
                   "Part two"))))

(ert-deftest frm-draw ()
  "The panel draws every initiative and can find it again."
  (frm-test--with-roadmap
   (let ((model (fate/roadmap-read)))
     (with-temp-buffer
       (fate/roadmap--draw model)
       (goto-char (point-min))
       (should (search-forward "Ann" nil t))
       (should (search-forward "5m / 3m" nil t))
       (should (search-forward "Gamma" nil t))
       (should (integerp (get-text-property (point) 'fate-roadmap-pos)))
       (should (search-forward "Fresh news" nil t))
       (should (search-forward "Not started" nil t))))))

(ert-deftest frm-update ()
  "An update lands dated at the end of the picked initiative's own text."
  (let ((file (make-temp-file "frm" nil ".org" (frm-test--org)))
        (today (format-time-string "<%Y-%m-%d %a>")))
    (unwind-protect
        (let ((fate-roadmap-file file)
              (org-capture-entry `(,@(take 4 fate-roadmap-capture-template)
                                   "%t Shipped" :empty-lines 1 :immediate-finish t)))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt table &rest _)
                       ;; Blocked first; what is done is not offered.
                       (should (equal (all-completions "" table)
                                      '("Gamma" "Delta" "Beta" "Alpha" "Epsilon")))
                       "Alpha")))
            (org-capture))
          (with-current-buffer (find-buffer-visiting file)
            (should-not (buffer-modified-p))
            (should (string-search (concat today " Fresh news\n\n" today
                                           " Shipped\n\n** IMPLEMENT Beta\n")
                                   (buffer-string)))
            (kill-buffer)))
      (delete-file file))))

(ert-deftest frm-mode ()
  "The major mode brings the phases; a file's own lines still win."
  (with-temp-buffer
    (insert "* Projects\n** REVIEW Alpha\n** DROPPED Beta\nStill BLOCKED\n")
    (fate-roadmap-mode)
    (should (derived-mode-p 'org-mode))
    (should (equal (mapcar (lambda (item) (plist-get item :state))
                           (plist-get (fate/roadmap-read) :items))
                   '(unowned done)))
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "REVI")
    (should (memq 'org-todo (ensure-list (get-text-property (point) 'face))))
    (search-forward "BLOCK")
    (should (equal (plist-get (get-text-property (point) 'face) :foreground) "red"))
    (should (member "Blocked" (org-property-get-allowed-values nil "HEALTH"))))
  (frm-test--with-roadmap
   (fate-roadmap-mode)
   (should (equal org-todo-keywords-1 '("BACKLOG" "IMPLEMENT" "BLOCK" "DONE")))))

(defmacro frm-test--answering (answers &rest body)
  "Run BODY with the minibuffer giving ANSWERS in turn."
  (declare (indent 1))
  `(let ((answers ,answers))
     (cl-letf* ((answer (lambda (&rest _) (pop answers)))
                ((symbol-function 'completing-read) answer)
                ((symbol-function 'read-string) answer)
                ((symbol-function 'org-read-date) answer))
       ,@body)))

(defun frm-test--item (title)
  "The initiative named TITLE of the current roadmap."
  (seq-find (lambda (item) (equal (plist-get item :title) title))
            (plist-get (fate/roadmap-read) :items)))

(ert-deftest frm-menu ()
  "The menu's commands change the initiative around point."
  (frm-test--with-roadmap
   (fate-roadmap-mode)
   ;; From a heading below it, the initiative is the one above.
   (goto-char (point-min))
   (search-forward "*** Notes")
   (should (equal (org-with-point-at (fate/roadmap--find-target)
                    (org-get-heading t t t t))
                  "Beta"))
   (goto-char (point-min))
   (search-forward "** IMPLEMENT Delta")
   (frm-test--answering '("Ann" "2m" "2030-01-01" "2030-03-31" "BLOCK")
     (fate/roadmap-set-owner)
     (fate/roadmap-set-effort)
     (fate/roadmap-set-start)
     (fate/roadmap-set-deadline)
     (fate/roadmap-set-phase))
   (let ((delta (frm-test--item "Delta")))
     (should (equal (plist-get delta :owner) "Ann"))
     (should (equal (fate/roadmap-effort (plist-get delta :effort)) "2m"))
     (should (equal (plist-get delta :phase) "BLOCK"))
     (should (equal (list (plist-get delta :start) (plist-get delta :deadline))
                    '("2030-01-01" "2030-03-31"))))
   ;; A team member is added with an effort, changed, and taken off.
   (frm-test--answering '("Bob" "1m" "Cy" "2w" "Bob" "3m" "Cy" "")
     (dotimes (_ 4) (fate/roadmap-set-member)))
   (should (equal (org-entry-get nil "TEAM") "Bob 3m"))
   (should (equal (fate/roadmap-owner (frm-test--item "Delta")) "Ann +1"))
   (should (equal (fate/roadmap-effort (plist-get (frm-test--item "Delta") :effort)) "5m"))
   (frm-test--answering '("Bob" "")
     (fate/roadmap-set-member))
   (should-not (org-entry-get nil "TEAM"))
   ;; An empty answer clears the field.
   (frm-test--answering '("")
     (fate/roadmap-set-owner))
   (should (equal (fate/roadmap-owner (frm-test--item "Delta")) "no DRI"))
   ;; Outside an initiative there is nothing to change.
   (goto-char (point-min))
   (should-error (fate/roadmap--find-target) :type 'user-error)))

(ert-deftest frm-summary ()
  "Each heading shows what its folded drawer says."
  (frm-test--with-roadmap
   (fate-roadmap-mode)
   (let ((summary (lambda (heading)
                    (goto-char (point-min))
                    (search-forward heading)
                    (when-let* ((overlay (seq-find
                                          (lambda (o) (overlay-get o 'fate-roadmap-summary))
                                          (overlays-in (line-end-position)
                                                       (line-end-position)))))
                      (string-trim (overlay-get overlay 'after-string))))))
     (should (equal (funcall summary "** IMPLEMENT Alpha") "Ann · 4m"))
     (should (equal (funcall summary "** IMPLEMENT Beta") "Bob +2 · 3m"))
     (should-not (funcall summary "*** Notes"))
     (should-not (funcall summary "* Projects"))
     ;; The cursor at the end of a heading sits before its summary.
     (funcall summary "** IMPLEMENT Alpha")
     (should (get-text-property
              0 'cursor
              (seq-some (lambda (o) (overlay-get o 'after-string))
                        (overlays-in (line-end-position) (line-end-position)))))
     ;; The drawer is folded away.
     (funcall summary "** IMPLEMENT Alpha")
     (forward-line 1)
     (should (org-fold-folded-p (line-end-position) 'drawer))
     ;; Dates join the summary once set.
     (frm-test--answering '("2030-01-01" "2030-03-31")
       (fate/roadmap-set-start)
       (fate/roadmap-set-deadline))
     (should (equal (funcall summary "** IMPLEMENT Alpha") "Ann · 4m · Jan–Mar")))))

(ert-deftest frm-show-panel ()
  "A closed panel comes back, whether or not the mode has noticed."
  (frm-test--with-roadmap
   (let ((panel (fate/roadmap--panel-name (current-buffer))))
     (save-window-excursion
       (switch-to-buffer (current-buffer))
       (fate-roadmap-panel-mode 1)
       (delete-windows-on panel)
       (fate/roadmap-show-panel)
       (should (get-buffer-window panel))
       (kill-buffer panel)
       (fate/roadmap-show-panel)
       (should (get-buffer-window panel))
       (should (with-current-buffer panel (> (buffer-size) 0)))
       (fate-roadmap-panel-mode -1)))))

(ert-deftest frm-working-months ()
  "Effort is counted in the outline's own months and days."
  (frm-test--with-roadmap
   ;; As a notes folder may set them: a month of 20 days of 8 hours.
   (setq-local org-duration-units '(("h" . 60) ("d" . 480) ("m" . 9600)))
   (should (equal (mapcar (lambda (person)
                            (list (car person) (fate/roadmap-effort (cadr person))))
                          (plist-get (fate/roadmap-read) :people))
                  '(("Ann" "5m") ("Bob" "2.5m") ("Cy" "–"))))
   (should (equal (fate/roadmap-effort (org-duration-to-minutes "10d")) "10d"))))

(ert-deftest frm-months ()
  "Dated work is spread over its months, drawn, and flagged when late."
  (with-temp-buffer
    (insert (string-replace
             "** BLOCK Gamma\n" "** BLOCK Gamma\nDEADLINE: <2030-01-15 Tue>\n"
             (string-replace
              "** IMPLEMENT Alpha\n"
              "** IMPLEMENT Alpha\nSCHEDULED: <2030-02-01 Fri> DEADLINE: <2030-03-31 Sun>\n"
              (frm-test--org))))
    (org-mode)
    (cl-letf (((symbol-function 'org-today)
               (lambda () (org-time-string-to-absolute "2030-02-10"))))
      (let* ((model (fate/roadmap-read))
             (months (fate/roadmap-months)))
        (should (equal (mapcar #'caddr months) '("Dec" "Jan" "Feb" "Mar" "Apr" "May")))
        ;; Ann's 4m over February and March is two people in each;
        ;; undated work, hers on Beta and Bob's, is not counted.
        (pcase-let ((`((,who . ,loads)) (fate/roadmap-month-loads model months)))
          (should (equal who "Ann"))
          (should (equal (mapcar (lambda (load) (/ (round (* load 10)) 10.0)) loads)
                         '(0.0 0.0 2.0 2.0 0.0 0.0))))
        (should (equal (cadr (assoc "Overdue" (fate/roadmap-tiles model))) 1))
        (with-temp-buffer
          (fate/roadmap--draw model 'timeline)
          (goto-char (point-min))
          ;; The timeline is a tab of its own, under the same counts.
          (should (search-forward "Overdue" nil t))
          (should-not (save-excursion (search-forward "most pressing" nil t)))
          (search-forward "Timeline")
          ;; Gamma is a mark in January, Alpha a bar over February and March.
          (search-forward "Gamma")
          (should (looking-at ".*?·\\{7\\}·*█·* "))
          (search-forward "Alpha")
          (should (looking-at ".*?·\\{14\\}█\\{14\\}·\\{14\\} "))
          (should (search-forward "active without both dates" nil t))
          (should (search-forward "Load per month" nil t))
          (should (search-forward " 2.0" nil t)))))))

;;; test-fate-roadmap.el ends here
