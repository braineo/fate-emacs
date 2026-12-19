;;; test-fate-portfolio.el --- Tests for fate-portfolio -*- lexical-binding: t; -*-

;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(require 'org-capture)
(require 'fate-portfolio)

(defun fpf-test--org ()
  "A small portfolio; its dated lines are relative to today."
  (format "\
#+TODO: BACKLOG IMPLEMENT | DONE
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
** IMPLEMENT Gamma
:PROPERTIES:
:ASSIGNEE: Bob
:EFFORT:   10d
:HEALTH:   Blocked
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

(defmacro fpf-test--with-portfolio (&rest body)
  "Run BODY in an Org buffer holding the test portfolio."
  `(with-temp-buffer
     (insert (fpf-test--org))
     (org-mode)
     (set-buffer-modified-p nil)
     ,@body))

(ert-deftest fpf-read ()
  "Initiatives get their state, order, DRI and latest dated line."
  (fpf-test--with-portfolio
   (let* ((text (buffer-string))
          (model (fate/portfolio-read))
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
     (should (equal (fate/portfolio-owner (funcall item "Beta")) "Bob +2"))
     (should (equal (fate/portfolio-effort (plist-get (funcall item "Beta") :effort)) "3m"))
     (should (equal (fate/portfolio-owner (funcall item "Delta")) "no DRI"))
     ;; Load counts started, unfinished work: not Zeta, not the archive.
     (should (equal (mapcar (lambda (person)
                              (list (car person) (fate/portfolio-effort (cadr person))))
                            (plist-get model :people))
                    '(("Ann" "5m") ("Bob" "2.3m") ("Cy" "–"))))
     (should (equal (fate/portfolio-effort (plist-get model :capacity)) "3m"))
     (should (equal (mapcar #'cadr (fate/portfolio-tiles model)) '(4 1 0 1 1 0)))
     (should-not (buffer-modified-p))
     (should (equal (buffer-string) text)))))

(ert-deftest fpf-nested ()
  "A project's parts stand under it and add up into it."
  (with-temp-buffer
    (insert (format "\
#+TODO: BACKLOG IMPLEMENT | DONE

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
**** IMPLEMENT Part two
DEADLINE: <2030-06-30 Sun>
:PROPERTIES:
:ASSIGNEE: Cy
:EFFORT:   3m
:HEALTH:   Blocked
:END:
" (format-time-string "<%Y-%m-%d %a>") (format-time-string "<%Y-%m-%d %a>")))
    (org-mode)
    (let* ((model (fate/portfolio-read))
           (items (plist-get model :items))
           (big (seq-find (lambda (item) (equal (plist-get item :title) "Big")) items)))
      ;; Big is not started, but its blocked part puts it first, its parts
      ;; under it: a heading between them that is no initiative is skipped.
      (should (equal (mapcar (lambda (item)
                               (list (plist-get item :title) (plist-get item :depth)))
                             items)
                     '(("Big" 0) ("Part two" 1) ("Part one" 1) ("Calm" 0))))
      (should (equal (fate/portfolio-effort (plist-get big :effort)) "6m"))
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
      (should (equal (mapcar #'cadr (fate/portfolio-tiles model)) '(2 1 0 1 0 0)))
      ;; Load is each initiative's own share, not counted twice.
      (should (equal (mapcar (lambda (person)
                               (list (car person) (fate/portfolio-effort (cadr person))))
                             (plist-get model :people))
                     '(("Cy" "3m") ("Bob" "2m") ("Ann" "–"))))
      (with-temp-buffer
        (fate/portfolio--draw model)
        (goto-char (point-min))
        (should (search-forward "Big" nil t))
        (should (search-forward "   ● Part two" nil t))
        (should-not (search-forward "Not started" nil t))))
    ;; The menu is about the part point is in.
    (goto-char (point-min))
    (search-forward "Part two")
    (forward-line 2)
    (should (equal (org-with-point-at (fate/portfolio--find-target)
                     (org-get-heading t t t t))
                   "Part two"))))

(ert-deftest fpf-draw ()
  "The panel draws every initiative and can find it again."
  (fpf-test--with-portfolio
   (let ((model (fate/portfolio-read)))
     (with-temp-buffer
       (fate/portfolio--draw model)
       (goto-char (point-min))
       (should (search-forward "Ann" nil t))
       (should (search-forward "5m / 3m" nil t))
       (should (search-forward "Gamma" nil t))
       (should (integerp (get-text-property (point) 'fate-portfolio-pos)))
       (should (search-forward "Fresh news" nil t))
       (should (search-forward "Not started" nil t))))))

(ert-deftest fpf-update ()
  "An update lands dated at the end of the picked initiative's own text."
  (let ((file (make-temp-file "frm" nil ".org" (fpf-test--org)))
        (today (format-time-string "<%Y-%m-%d %a>")))
    (unwind-protect
        (let ((fate-portfolio-file file)
              (org-capture-entry `(,@(take 4 fate-portfolio-capture-template)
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

(ert-deftest fpf-mode ()
  "The major mode brings the phases; a file's own lines still win."
  (with-temp-buffer
    (insert "* Projects\n** REVIEW Alpha\n** DROPPED Beta\nStill BLOCKED\n")
    (fate-portfolio-mode)
    (should (derived-mode-p 'org-mode))
    (should (equal (mapcar (lambda (item) (plist-get item :state))
                           (plist-get (fate/portfolio-read) :items))
                   '(unowned done)))
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "REVI")
    (should (memq 'org-todo (ensure-list (get-text-property (point) 'face))))
    (search-forward "BLOCK")
    (should (equal (plist-get (get-text-property (point) 'face) :foreground) "red"))
    ;; Blocked is a health, not a phase.
    (should-not (member "BLOCK" org-todo-keywords-1))
    (should (equal (org-property-get-allowed-values nil "HEALTH")
                   '("On-Track" "At-Risk" "Blocked"))))
  (fpf-test--with-portfolio
   (fate-portfolio-mode)
   (should (equal org-todo-keywords-1 '("BACKLOG" "IMPLEMENT" "DONE")))))

(defmacro fpf-test--answering (answers &rest body)
  "Run BODY with the minibuffer giving ANSWERS in turn."
  (declare (indent 1))
  `(let ((answers ,answers))
     (cl-letf* ((answer (lambda (&rest _) (pop answers)))
                ((symbol-function 'completing-read) answer)
                ((symbol-function 'read-string) answer)
                ((symbol-function 'org-read-date) answer))
       ,@body)))

(defun fpf-test--item (title)
  "The initiative named TITLE of the current portfolio."
  (seq-find (lambda (item) (equal (plist-get item :title) title))
            (plist-get (fate/portfolio-read) :items)))

(ert-deftest fpf-menu ()
  "The menu's commands change the initiative around point."
  (fpf-test--with-portfolio
   (fate-portfolio-mode)
   ;; Above every initiative the menu still opens, about none of them.
   (goto-char (point-min))
   (cl-letf (((symbol-function 'transient-setup) #'ignore))
     (fate/portfolio-menu))
   (should-not (fate/portfolio--target-p))
   ;; From a heading below it, the initiative is the one above.
   (goto-char (point-min))
   (search-forward "*** Notes")
   (should (equal (org-with-point-at (fate/portfolio--find-target)
                    (org-get-heading t t t t))
                  "Beta"))
   (goto-char (point-min))
   (search-forward "** IMPLEMENT Delta")
   (fpf-test--answering '("Ann" "2m" "2030-01-01" "2030-03-31" "BACKLOG")
     (fate/portfolio-set-owner)
     (fate/portfolio-set-effort)
     (fate/portfolio-set-start)
     (fate/portfolio-set-deadline)
     (fate/portfolio-set-phase))
   (let ((delta (fpf-test--item "Delta")))
     (should (equal (plist-get delta :owner) "Ann"))
     (should (equal (fate/portfolio-effort (plist-get delta :effort)) "2m"))
     (should (equal (plist-get delta :phase) "BACKLOG"))
     (should (equal (list (plist-get delta :start) (plist-get delta :deadline))
                    '("2030-01-01" "2030-03-31"))))
   ;; A team member is added with an effort, changed, and taken off.
   (fpf-test--answering '("Bob" "1m" "Cy" "2w" "Bob" "3m" "Cy" "")
     (dotimes (_ 4) (fate/portfolio-set-member)))
   (should (equal (org-entry-get nil "TEAM") "Bob 3m"))
   (should (equal (fate/portfolio-owner (fpf-test--item "Delta")) "Ann +1"))
   (should (equal (fate/portfolio-effort (plist-get (fpf-test--item "Delta") :effort)) "5m"))
   (fpf-test--answering '("Bob" "")
     (fate/portfolio-set-member))
   (should-not (org-entry-get nil "TEAM"))
   ;; An empty answer clears the field.
   (fpf-test--answering '("")
     (fate/portfolio-set-owner))
   (should (equal (fate/portfolio-owner (fpf-test--item "Delta")) "no DRI"))
   ;; Outside an initiative there is nothing to change.
   (goto-char (point-min))
   (should-error (fate/portfolio--find-target) :type 'user-error)
   ;; The minibuffer can hand the outline its window's point back, here
   ;; under Beta; the answer still goes to the menu's initiative.
   (search-forward "** IMPLEMENT Gamma")
   (setq fate-portfolio--target (copy-marker (line-beginning-position)))
   (let ((transient-current-command 'fate/portfolio-menu)
         (notes (save-excursion (search-backward "*** Notes"))))
     (cl-letf (((symbol-function 'completing-read)
                (lambda (&rest _) (goto-char notes) "BACKLOG"))
               ((symbol-function 'org-read-date)
                (lambda (&rest _) (goto-char notes) "2030-05-01")))
       (fate/portfolio-set-phase)
       (fate/portfolio-set-owner)
       (fate/portfolio-set-start)
       (fate/portfolio-set-member)))
   (let ((gamma (fpf-test--item "Gamma")))
     (should (equal (plist-get gamma :phase) "BACKLOG"))
     (should (equal (plist-get gamma :owner) "BACKLOG"))
     (should (equal (plist-get gamma :start) "2030-05-01")))
   (goto-char (point-min))
   (search-forward "*** Notes")
   (should-not (org-get-todo-state))
   (should-not (org-entry-get nil "ASSIGNEE"))
   (should-not (org-entry-get nil "SCHEDULED"))
   (should-not (org-entry-get nil "TEAM"))))

(ert-deftest fpf-review ()
  "A review shows each started initiative, the quietest first, and files lines."
  (let ((file (make-temp-file "portfolio" nil ".org" (fpf-test--org))))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (fate-portfolio-mode)
          (let (shown)
            (cl-letf (((symbol-function 'fate/portfolio-menu)
                       (lambda ()
                         (interactive)
                         (setq fate-portfolio--target (fate/portfolio--find-target))
                         (push (org-get-heading t t t t) shown))))
              (fate/portfolio-review)
              ;; Never updated first, in the panel's order; Alpha, fresh, last.
              (should (equal shown '("Gamma")))
              (should (fate/portfolio--walking-p))
              (fpf-test--answering '("Unblocked by Ann")
                (fate/portfolio-walk-write))
              (fpf-test--answering '("")
                (fate/portfolio-walk-write))
              (fate/portfolio-walk-next)
              (should (equal (reverse shown) '("Gamma" "Delta" "Beta" "Alpha")))
              (fate/portfolio-walk-next)
              (should-not fate-portfolio--walk)
              (should-not (fate/portfolio--walking-p)))
            ;; The line is Gamma's news; an empty one filed nothing on Delta.
            (should (equal (plist-get (fpf-test--item "Gamma") :note) "Unblocked by Ann"))
            (should (equal (plist-get (fpf-test--item "Gamma") :age) 0))
            (should-not (plist-get (fpf-test--item "Delta") :note))
            (should-not (buffer-modified-p)))
          (kill-buffer))
      (delete-file file))))

(ert-deftest fpf-summary ()
  "Each heading shows what its folded drawer says."
  (fpf-test--with-portfolio
   (fate-portfolio-mode)
   (let ((summary (lambda (heading)
                    (goto-char (point-min))
                    (search-forward heading)
                    (when-let* ((overlay (seq-find
                                          (lambda (o) (overlay-get o 'fate-portfolio-summary))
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
     (fpf-test--answering '("2030-01-01" "2030-03-31")
       (fate/portfolio-set-start)
       (fate/portfolio-set-deadline))
     (should (equal (funcall summary "** IMPLEMENT Alpha") "Ann · 4m · Jan–Mar")))))

(ert-deftest fpf-show-panel ()
  "A closed panel comes back, whether or not the mode has noticed."
  (fpf-test--with-portfolio
   (let ((panel (fate/portfolio--panel-name (current-buffer))))
     (save-window-excursion
       (switch-to-buffer (current-buffer))
       (fate-portfolio-panel-mode 1)
       (delete-windows-on panel)
       (fate/portfolio-show-panel)
       (should (get-buffer-window panel))
       (kill-buffer panel)
       (fate/portfolio-show-panel)
       (should (get-buffer-window panel))
       (should (with-current-buffer panel (> (buffer-size) 0)))
       (fate-portfolio-panel-mode -1)))))

(ert-deftest fpf-panel-keys ()
  "n and p step over initiatives; SPC shows one and stays, RET goes."
  (fpf-test--with-portfolio
   (let* ((outline (current-buffer))
          (heading (lambda () (with-current-buffer outline (org-get-heading t t t t)))))
     (save-window-excursion
       (switch-to-buffer outline)
       (fate-portfolio-panel-mode 1)
       (select-window (get-buffer-window (fate/portfolio--panel-name outline)))
       (goto-char (point-min))
       (fate/portfolio-next)
       (let ((first (get-text-property (point) 'fate-portfolio-pos)))
         (should (looking-at " *●"))
         (fate/portfolio-next)
         (should (looking-at " *●"))
         (should-not (eql (get-text-property (point) 'fate-portfolio-pos) first))
         (fate/portfolio-previous)
         (should (eql (get-text-property (point) 'fate-portfolio-pos) first)))
       (let ((title (save-excursion (skip-chars-forward " ●")
                                    (buffer-substring (point) (line-end-position)))))
         (fate/portfolio-show)
         (should (eq (current-buffer) (get-buffer (fate/portfolio--panel-name outline))))
         (should (string-prefix-p (funcall heading) title))
         (fate/portfolio-goto)
         (should (eq (window-buffer) outline))
         (should (string-prefix-p (funcall heading) title)))
       (fate-portfolio-panel-mode -1)))))

(ert-deftest fpf-working-months ()
  "Effort is counted in the outline's own months and days."
  (fpf-test--with-portfolio
   ;; As a notes folder may set them: a month of 20 days of 8 hours.
   (setq-local org-duration-units '(("h" . 60) ("d" . 480) ("m" . 9600)))
   (should (equal (mapcar (lambda (person)
                            (list (car person) (fate/portfolio-effort (cadr person))))
                          (plist-get (fate/portfolio-read) :people))
                  '(("Ann" "5m") ("Bob" "2.5m") ("Cy" "–"))))
   (should (equal (fate/portfolio-effort (org-duration-to-minutes "10d")) "10d"))))

(ert-deftest fpf-months ()
  "Dated work is spread over its months, drawn, and flagged when late."
  (with-temp-buffer
    (insert (string-replace
             "** IMPLEMENT Gamma\n" "** IMPLEMENT Gamma\nDEADLINE: <2030-01-15 Tue>\n"
             (string-replace
              "** IMPLEMENT Alpha\n"
              "** IMPLEMENT Alpha\nSCHEDULED: <2030-02-01 Fri> DEADLINE: <2030-03-31 Sun>\n"
              (fpf-test--org))))
    (org-mode)
    (cl-letf (((symbol-function 'org-today)
               (lambda () (org-time-string-to-absolute "2030-02-10"))))
      (let* ((model (fate/portfolio-read))
             (months (fate/portfolio-months)))
        (should (equal (mapcar #'caddr months) '("Dec" "Jan" "Feb" "Mar" "Apr" "May")))
        ;; Ann's 4m over February and March is two people in each;
        ;; undated work, hers on Beta and Bob's, is not counted.
        (pcase-let ((`((,who . ,loads)) (fate/portfolio-month-loads model months)))
          (should (equal who "Ann"))
          (should (equal (mapcar (lambda (load) (/ (round (* load 10)) 10.0)) loads)
                         '(0.0 0.0 2.0 2.0 0.0 0.0))))
        (should (equal (cadr (assoc "Overdue" (fate/portfolio-tiles model))) 1))
        (with-temp-buffer
          (fate/portfolio--draw model 'timeline)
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

;;; test-fate-portfolio.el ends here
