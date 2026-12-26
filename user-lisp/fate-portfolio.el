;;; fate-portfolio.el --- Live panel beside an Org portfolio -*- lexical-binding: t; -*-

;;; Commentary:

;; A portfolio is an Org outline: an initiative is a heading with a TODO
;; keyword (its phase), ASSIGNEE and EFFORT properties, an optional
;; HEALTH of its own, not its parent's, and dated lines in its body ("<2026-10-13 Tue> Green light").
;; ASSIGNEE is the one person directly responsible, the DRI, and EFFORT
;; is that person's share.  Whoever else works on it is in TEAM, with
;; their own effort: ":TEAM: Zhangxi 3m, Liying 2w".
;;
;; A big project breaks down into initiatives under its heading, at any
;; depth.  Each part keeps its own DRI, team and phase; the whole shows
;; their effort added to its own, takes a missing start or deadline from
;; them, and stands in the panel as high as its most pressing part, with
;; the parts indented under it.
;;
;; A file in `fate-portfolio-mode', which is Org mode plus what every
;; portfolio shares, needs no setup lines and opens its panel by itself.
;; `fate-portfolio-panel-mode' is the panel alone, for any Org file.
;;
;; The panel stands beside the outline and is redrawn
;; after a pause in typing: what needs attention, each person's load, and
;; a timeline with each person's load per month, once initiatives have a
;; start (SCHEDULED) and a deadline, and the initiatives sorted by how
;; much they need you.  Effort is the total and is spread evenly from
;; start to deadline.  Nothing is written
;; to the outline, so it needs no source blocks or stored tables.
;;
;; The panel is text with faces; the load bars are inline SVG.  In it,
;; TAB switches between its two tabs, the overview and the timeline; n
;; and p move between initiatives, SPC shows one in the outline and
;; stays, RET goes there, g redraws, u files an update on it, e opens
;; its menu and R starts a review.  Every key on a row first shows its
;; initiative in the outline, and then acts on what the outline shows.
;;
;; `fate/portfolio-review' is the weekly pass over the outline: it shows
;; each started initiative in turn, the quietest first, with its menu.
;; Change what has changed, then u writes a line on it and goes on, n
;; goes on without one and q stops.
;;
;; `fate/portfolio-menu' (C-c C-e in the outline, in place of export) sets the fields of the
;; initiative at point, each with completion, so no drawer is typed by
;; hand.  The major mode keeps the drawers folded and shows what they
;; say after each heading: "Jiajie · 5m · Oct–Jan".
;;
;; `fate/portfolio-update' is an Org capture: pick an initiative by name,
;; type a line, and it lands dated at the end of that initiative.  Away
;; from a portfolio and its panel it files into `fate-portfolio-file'.
;;
;; Conventions read from the outline:
;; - the first TODO keyword is "not started" (backlog); done keywords are done;
;; - HEALTH Blocked is blocked, whatever the phase; HEALTH At-Risk is at risk;
;; - "#+PROPERTY: CAPACITY 6m" sets what one person can carry.

;;; Code:

(require 'org)
(require 'svg)
(require 'color)
(require 'transient)

(defvar fate-portfolio-stale-days 30
  "Days without a dated line after which an active initiative is stale.")

(defvar fate-portfolio-file nil
  "The portfolio that updates go to when not captured from one or its panel.")

(defconst fate-portfolio-capture-template
  '("r" "Portfolio update" plain (function fate/portfolio-capture-target)
    "%t %?" :empty-lines 1)
  "Org capture template that files a dated line under an initiative.")

(defvar org-capture-entry)
(defvar org-capture-initial)

(defvar fate-portfolio--target nil
  "Marker at the initiative that the menu is about.")

(defvar fate-portfolio--capture-at nil
  "Marker at the initiative the next update goes to without asking.")

(defvar fate-portfolio--walk nil
  "Markers at the initiatives a review has yet to show, the one shown first.")

(defvar fate-portfolio--walk-size 0
  "How many initiatives the review shows in all.")

(defvar fate-portfolio-panel-mode)

(defvar-local fate-portfolio--timer nil
  "Idle timer of the pending redraw of this outline's panel.")

(defvar-local fate-portfolio--source nil
  "In a panel, the outline buffer it shows.")

;;; Reading the outline

(defun fate/portfolio--prop (name)
  "Property NAME of the entry at point, nil when blank."
  (let ((value (org-entry-get nil name)))
    (and value (not (string-blank-p value)) value)))

(defun fate/portfolio--minutes (effort)
  "EFFORT, an Org duration or nil, in minutes."
  (or (and effort (ignore-errors (org-duration-to-minutes effort))) 0))

(defun fate/portfolio--date (keyword)
  "The date of the planning KEYWORD of the entry at point, or nil."
  (when-let* ((stamp (org-entry-get nil keyword)))
    (and (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" stamp)
         (match-string 0 stamp))))

(defun fate/portfolio--team ()
  "The TEAM of the entry at point as ((NAME . EFFORT)...), EFFORT a string.
A member written without an effort has \"\"."
  (mapcar (lambda (member)
            (let ((words (split-string member)))
              (if (and (cdr words)
                       (ignore-errors (org-duration-to-minutes (car (last words)))))
                  (cons (string-join (butlast words) " ") (car (last words)))
                (cons (string-join words " ") ""))))
          (split-string (or (fate/portfolio--prop "TEAM") "") "," t "[ \t]+")))

(defun fate/portfolio--initiative ()
  "Position of the initiative that point is in, or nil."
  (save-excursion
    (when (ignore-errors (org-back-to-heading t))
      (while (and (not (org-get-todo-state)) (org-up-heading-safe)))
      (and (org-get-todo-state) (point)))))

(defun fate/portfolio--entry ()
  "The initiative at point as a plist, without its `:state'.
Dated lines anywhere below count for `:age'; `:note' is the newest of
its own, not one from an initiative under it."
  (let* ((pos (point))
         (end (save-excursion (org-end-of-subtree t)))
         (owner (fate/portfolio--prop "ASSIGNEE"))
         (own (fate/portfolio--minutes (fate/portfolio--prop "EFFORT")))
         (team (mapcar (pcase-lambda (`(,who . ,effort))
                         (cons who (fate/portfolio--minutes effort)))
                       (fate/portfolio--team)))
         updated noted note)
    (save-excursion
      (while (re-search-forward
              "^[ \t]*<\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[^>\n]*>[ \t]*\\(.*\\)"
              end t)
        (let ((date (match-string-no-properties 1))
              (text (match-string-no-properties 2)))
          ;; What is archived below it is no news of it.
          (unless (save-excursion (org-in-archived-heading-p))
            (unless (and updated (string< date updated))
              (setq updated date))
            (unless (or (and noted (string< date noted))
                        (/= (fate/portfolio--initiative) pos))
              (setq noted date note text))))))
    (list :title (substring-no-properties (org-get-heading t t t t))
          :phase (org-get-todo-state)
          :health (fate/portfolio--prop "HEALTH")
          :owner owner
          :shares (append (and owner (list (cons owner own))) team)
          :effort (apply #'+ own (mapcar #'cdr team))
          :age (and updated (- (org-today) (org-time-string-to-absolute updated)))
          :note (or (fate/portfolio--prop "REMARK") note)
          :start (fate/portfolio--date "SCHEDULED")
          :deadline (fate/portfolio--date "DEADLINE")
          :parent (save-excursion (and (org-up-heading-safe) (fate/portfolio--initiative)))
          :pos pos)))

(defun fate/portfolio--state (item backlog)
  "What ITEM needs, as a symbol; BACKLOG is the not-started keyword."
  (let ((phase (plist-get item :phase))
        (health (plist-get item :health))
        (age (plist-get item :age)))
    (cond ((member phase org-done-keywords) 'done)
          ((equal health "Blocked") 'blocked)
          ((equal phase backlog) 'backlog)
          ((equal health "At-Risk") 'risk)
          ((null (plist-get item :owner)) 'unowned)
          ((or (null age) (> age fate-portfolio-stale-days)) 'stale)
          (t 'ok))))

(defconst fate-portfolio--rank '(blocked risk unowned stale ok backlog done)
  "The states, most pressing first.")

(defun fate/portfolio--rank (state)
  "Where STATE stands in `fate-portfolio--rank'."
  (seq-position fate-portfolio--rank state))

(defun fate/portfolio--roll-up (item children)
  "Add to ITEM what the initiatives under it add up to, and return it.
CHILDREN maps a position to the initiatives right under it.  `:effort'
becomes the sum of all of them; a start or deadline ITEM lacks is the
earliest or latest below it; `:urgency' is the most pressing state below
it, its own included."
  (let* ((kids (mapcar (lambda (kid) (fate/portfolio--roll-up kid children))
                       (gethash (plist-get item :pos) children)))
         (of (lambda (key) (delq nil (mapcar (lambda (kid) (plist-get kid key)) kids)))))
    (setq item (plist-put item :effort (apply #'+ (plist-get item :effort)
                                              (funcall of :effort))))
    (unless (plist-get item :start)
      (setq item (plist-put item :start (car (sort (funcall of :start))))))
    (unless (plist-get item :deadline)
      (setq item (plist-put item :deadline (car (sort (funcall of :deadline) :reverse t)))))
    (plist-put item :urgency
               (car (sort (cons (plist-get item :state) (funcall of :urgency))
                          :key #'fate/portfolio--rank)))))

(defun fate/portfolio--tree (items key)
  "ITEMS sorted by KEY, each followed by those under it, given `:depth'.
An item whose parent is not among ITEMS stands at the top."
  (let ((sorted (sort items :key key))
        (here (mapcar (lambda (item) (plist-get item :pos)) items))
        result)
    (named-let walk ((parent nil) (depth 0))
      (dolist (item sorted)
        (when (if parent
                  (eql (plist-get item :parent) parent)
                (not (memql (plist-get item :parent) here)))
          (push (plist-put item :depth depth) result)
          (walk (plist-get item :pos) (1+ depth)))))
    (nreverse result)))

(defun fate/portfolio-read (&optional buffer)
  "Read the portfolio in BUFFER, by default the current one, into a plist.
`:items' are the initiatives, most pressing first, each a plist with
`:title' `:phase' `:state' `:owner' `:effort' `:age' `:note' `:start'
`:deadline' `:pos', and `:shares', (NAME . MINUTES) for the DRI and each
of the team.  An initiative under another one is part of it: it has the
other's position as `:parent', and comes right after it, one `:depth'
deeper.  `:effort' is what the DRI and team own, plus what the
initiatives under it add up to, and their dates fill in a missing start
or deadline.  A parent stands as high as the most pressing part of it.
`:people' are (NAME TOTAL (TITLE . MINUTES)...), heaviest first, counting
started and unfinished work only, each initiative's own shares.
`:capacity' is minutes or nil."
  (with-current-buffer (or buffer (current-buffer))
    (org-with-wide-buffer
     (let ((backlog (car org-todo-keywords-1))
           (children (make-hash-table))
           items people)
       (org-map-entries
        (lambda ()
          (when (org-get-todo-state)
            (let ((item (fate/portfolio--entry)))
              (push (plist-put item :state (fate/portfolio--state item backlog))
                    items))))
        nil nil 'archive)
       (dolist (item items)
         (push item (gethash (plist-get item :parent) children)))
       (dolist (root (gethash nil children))
         (fate/portfolio--roll-up root children))
       (dolist (item (reverse items))
         (unless (memq (plist-get item :state) '(backlog done))
           (pcase-dolist (`(,who . ,minutes) (plist-get item :shares))
             (push (cons (plist-get item :title) minutes)
                   (alist-get who people nil nil #'equal)))))
       (list :items (fate/portfolio--tree
                     items (lambda (item)
                             (list (fate/portfolio--rank (plist-get item :urgency))
                                   (fate/portfolio--rank (plist-get item :state))
                                   (- (or (plist-get item :age) 100000)))))
             :people (sort (mapcar (pcase-lambda (`(,who . ,shares))
                                     `(,who ,(apply #'+ (mapcar #'cdr shares))
                                            ,@(nreverse shares)))
                                   people)
                           :key #'cadr :reverse t)
             :capacity (when-let* ((capacity (cdr (assoc-string "CAPACITY"
                                                                 org-keyword-properties t))))
                         (fate/portfolio--minutes capacity)))))))

(defun fate/portfolio-months ()
  "The months the panel spans, two back to three ahead.
Each is (FROM TO NAME): its first day and the first day of the next
month, as absolute days, and its short name."
  (pcase-let ((`(,month ,_ ,year) (calendar-gregorian-from-absolute (org-today))))
    (let ((first (lambda (index)
                   (calendar-absolute-from-gregorian
                    (list (1+ (mod index 12)) 1 (/ index 12))))))
      (mapcar (lambda (offset)
                (let ((index (+ (* year 12) (1- month) offset)))
                  (list (funcall first index) (funcall first (1+ index))
                        (calendar-month-name (1+ (mod index 12)) t))))
              (number-sequence -2 3)))))

(defun fate/portfolio-active-p (item)
  "Non-nil when ITEM is started and unfinished."
  (not (memq (plist-get item :state) '(backlog done))))

(defun fate/portfolio-overdue-p (item)
  "Non-nil when ITEM is unfinished past its deadline."
  (and (plist-get item :deadline)
       (not (eq (plist-get item :state) 'done))
       (< (org-time-string-to-absolute (plist-get item :deadline)) (org-today))))

(defun fate/portfolio--months-between (from to)
  "Calendar months, with fractions, from day FROM up to day TO."
  (let ((total 0.0)
        (day from))
    (while (< day to)
      (pcase-let* ((`(,month ,_ ,year) (calendar-gregorian-from-absolute day))
                   (first (calendar-absolute-from-gregorian (list month 1 year)))
                   (next (+ first (calendar-last-day-of-month month year))))
        (setq total (+ total (/ (float (- (min to next) day)) (- next first)))
              day next)))
    total))

(defun fate/portfolio-month-loads (model months)
  "How many people each person's dated work in MODEL takes in each of MONTHS.
Effort is the total and is spread evenly from start to deadline.  Gives
(NAME LOAD...) per person, the most loaded first."
  (let (loads)
    (dolist (item (plist-get model :items))
      (when-let* (((fate/portfolio-active-p item))
                  (start (plist-get item :start))
                  (deadline (plist-get item :deadline))
                  (from (org-time-string-to-absolute start))
                  (to (1+ (org-time-string-to-absolute deadline)))
                  (span (fate/portfolio--months-between from to)))
        (pcase-dolist (`(,who . ,minutes) (plist-get item :shares))
          ;; Months of effort for each month of the span: people.
          (let ((rate (/ (/ minutes (org-duration-to-minutes "1m")) span)))
            (setf (alist-get who loads nil nil #'equal)
                  (cl-mapcar
                   #'+
                   (or (alist-get who loads nil nil #'equal)
                       (make-list (length months) 0.0))
                   (mapcar (pcase-lambda (`(,first ,next ,_))
                             (* rate (/ (float (max 0 (- (min to next) (max from first))))
                                        (- next first))))
                           months)))))))
    (sort loads :key (lambda (load) (apply #'max (cdr load))) :reverse t)))

(defun fate/portfolio-count (model test)
  "Number of top-level initiatives of MODEL where TEST holds of a part.
TEST is called on each initiative; a whole counts once, however many of
its parts, itself included, it holds of."
  (let (whole hits)
    (dolist (item (plist-get model :items))
      (when (zerop (plist-get item :depth))
        (setq whole item))
      (when (and (funcall test item) (not (memq whole hits)))
        (push whole hits)))
    (length hits)))

;;; Wording and colours

(defun fate/portfolio-effort (minutes)
  "MINUTES as months, or as days below a month; \"–\" for none.
How long a month and a day are is the outline's own `org-duration-units'."
  (let ((month (org-duration-to-minutes "1m")))
    (cond ((zerop minutes) "–")
          ((< minutes month)
           (format "%dd" (round (/ minutes (org-duration-to-minutes "1d")))))
          (t (format "%sm" (string-remove-suffix
                            ".0" (format "%.1f" (/ minutes month))))))))

(defun fate/portfolio-age (age)
  "AGE in days as words."
  (cond ((null age) "never")
        ((< age 1) "today")
        (t (format "%dd ago" age))))

(defun fate/portfolio-owner (item)
  "Who is directly responsible for ITEM, in words, and how many help."
  (let ((team (- (length (plist-get item :shares)) (if (plist-get item :owner) 1 0))))
    (concat (or (plist-get item :owner) "no DRI")
            (and (> team 0) (format " +%d" team)))))

(defun fate/portfolio-span (start deadline)
  "From START to DEADLINE, dates as \"2026-10-01\" or nil, as words."
  (let ((month (lambda (date)
                 (format-time-string "%b" (org-time-string-to-time date)))))
    (cond ((and start deadline)
           (format "%s–%s" (funcall month start) (funcall month deadline)))
          (start (concat "from " (funcall month start)))
          (deadline (concat "by " (funcall month deadline))))))

(defun fate/portfolio-tiles (model)
  "The counts at the top of the panel, as (LABEL COUNT STATE).
Each counts top-level initiatives, by what any part of them is."
  (let ((count (lambda (&rest states)
                 (fate/portfolio-count
                  model (lambda (item) (memq (plist-get item :state) states))))))
    `(("Active" ,(funcall count 'blocked 'risk 'unowned 'stale 'ok) ok)
      ("Blocked" ,(funcall count 'blocked) blocked)
      ("At risk" ,(funcall count 'risk) risk)
      (,(format "Quiet %dd" fate-portfolio-stale-days) ,(funcall count 'stale) stale)
      ("No DRI" ,(funcall count 'unowned) unowned)
      ("Overdue" ,(fate/portfolio-count model #'fate/portfolio-overdue-p)
       blocked))))

(defun fate/portfolio-color (state)
  "Colour of STATE in the current theme, as a hex string."
  (let ((color (face-foreground (pcase state
                                  ('blocked 'error)
                                  ((or 'risk 'stale 'unowned) 'warning)
                                  ('ok 'success)
                                  ('accent 'link)
                                  (_ 'shadow))
                                nil t)))
    (if (and color (color-defined-p color)) color "#888888")))

(defun fate/portfolio-tint (color &optional strength)
  "COLOR mixed into the default background, as a hex string."
  (let* ((strength (or strength 0.16))
         (background (face-background 'default nil t))
         (onto (or (and background (color-name-to-rgb background)) '(1.0 1.0 1.0)))
         (rgb (or (color-name-to-rgb color) '(0.5 0.5 0.5))))
    (apply #'color-rgb-to-hex
           (append (cl-mapcar (lambda (c o) (+ (* strength c) (* (- 1 strength) o)))
                              rgb onto)
                   '(2)))))

(defun fate/portfolio-phase-state (item)
  "The state whose colour the phase badge of ITEM takes."
  (pcase (plist-get item :state)
    ('blocked 'blocked)
    ((or 'backlog 'done) 'muted)
    (_ 'accent)))

;;; Drawing

(defun fate/portfolio--bar (shares total capacity scale)
  "A load bar for SHARES summing to TOTAL minutes, SCALE minutes wide.
Past CAPACITY the bar is in the blocked colour."
  (let* ((width 220) (height 12)
         (px (lambda (minutes) (round (* width (/ (float minutes) scale))))))
    (if (not (display-graphic-p))
        (let ((cells (round (* 24 (/ (float total) scale)))))
          (concat (make-string cells ?█) (make-string (- 24 cells) ?░)))
      (let ((svg (svg-create width height))
            (accent (fate/portfolio-color 'accent))
            (x 0) (odd nil))
        (svg-rectangle svg 0 0 width height :rx 3
                       :fill (fate/portfolio-tint (fate/portfolio-color 'muted) 0.25))
        (pcase-dolist (`(,_ . ,minutes) shares)
          (let ((w (funcall px minutes)))
            ;; Alternate two strengths so the shares can be told apart.
            (svg-rectangle svg x 0 (max 0 (1- w)) height :rx 2
                           :fill (if odd (fate/portfolio-tint accent 0.55) accent))
            (setq x (+ x w) odd (not odd))))
        (when (and capacity (> total capacity))
          (let ((from (funcall px capacity)))
            (svg-rectangle svg from 0 (- (funcall px total) from) height :rx 2
                           :fill (fate/portfolio-color 'blocked))))
        (when capacity
          (svg-line svg (funcall px capacity) 0 (funcall px capacity) height
                    :stroke (face-foreground 'default nil t) :stroke-width 1))
        (propertize " " 'display (svg-image svg :ascent 'center))))))

(defun fate/portfolio--to (column)
  "Space up to COLUMN."
  (propertize " " 'display `(space :align-to ,column)))

(defun fate/portfolio--badge (text state)
  "TEXT on a tint of the colour of STATE."
  (let ((color (fate/portfolio-color state)))
    (propertize (concat " " text " ")
                'face `(:foreground ,color :background ,(fate/portfolio-tint color)))))

(defun fate/portfolio--indent (item)
  "Columns ITEM is set in, for how deep it is under other initiatives."
  (* 2 (or (plist-get item :depth) 0)))

(defun fate/portfolio--heading (text)
  "Insert the section heading TEXT."
  (insert "\n" (propertize text 'face 'shadow) "\n"))

(defconst fate-portfolio--cell 7
  "Width in characters of a month in the panel.")

(defvar fate-portfolio--months-at 34
  "Column of the panel where the months start; the timeline widens it.")

(defun fate/portfolio--title-width (items room)
  "Columns for the titles of ITEMS, indented: the longest, within ROOM.
ROOM is what the panel's window leaves, but no less than 40 columns."
  (let ((room (if-let* ((window (get-buffer-window nil t)))
                  (max 40 (- (window-width window) room))
                40)))
    (min room (apply #'max 10 (mapcar (lambda (item)
                                        (+ (fate/portfolio--indent item)
                                           (string-width (plist-get item :title))))
                                      items)))))

(defun fate/portfolio--month-of (day months)
  "Where DAY falls in MONTHS, in months from their start, within them."
  (let ((at 0.0))
    (pcase-dolist (`(,first ,next ,_) months)
      (setq at (+ at (min 1.0 (max 0.0 (/ (float (- day first)) (- next first)))))))
    at))

(defun fate/portfolio--strip (months from to color)
  "A bar from day FROM to day TO across MONTHS, in COLOR.
One of the two may be nil: the other is then a mark."
  (let* ((cells (* fate-portfolio--cell (length months)))
         (a (fate/portfolio--month-of (or from to) months))
         (b (fate/portfolio--month-of (1+ (or to from)) months))
         (per-month (/ (float cells) (length months))))
    (if (not (display-graphic-p))
        (let ((first (floor (* a per-month)))
              (last (max (floor (* a per-month)) (1- (ceiling (* b per-month))))))
          (apply #'string (mapcar (lambda (cell)
                                    (if (and (<= first cell last) (< a (length months))
                                             (> b 0) (or (and from to) (= cell first)))
                                        ?█ ?·))
                                  (number-sequence 0 (1- cells)))))
      (let* ((unit (* fate-portfolio--cell (frame-char-width)))
             (width (* unit (length months)))
             (height 12)
             (svg (svg-create width height))
             (today (* unit (fate/portfolio--month-of (org-today) months)))
             (x (* unit a))
             (w (if (and from to) (- (* unit b) x) 3)))
        (dotimes (index (length months))
          (svg-rectangle svg (* index unit) 0 (1- unit) height :rx 2
                         :fill (fate/portfolio-tint (fate/portfolio-color 'muted) 0.18)))
        (when (and (< a (length months)) (> b 0))
          (svg-rectangle svg x 1 (max 3 w) (- height 2) :rx 2 :fill color))
        (svg-line svg today 0 today height
                  :stroke (face-foreground 'default nil t) :stroke-width 1)
        (propertize " " 'display (svg-image svg :ascent 'center))))))

(defun fate/portfolio--months-header (months)
  "Insert the names of MONTHS above their columns, this month standing out."
  (insert (fate/portfolio--to fate-portfolio--months-at))
  (pcase-dolist (`(,first ,next ,name) months)
    (insert (propertize (string-pad name fate-portfolio--cell)
                        'face (if (<= first (org-today) (1- next)) 'bold 'shadow))))
  (insert "\n"))

(defun fate/portfolio--draw-months (model)
  "Insert the timeline of MODEL and each person's load per month."
  (let* ((months (fate/portfolio-months))
         (dated (fate/portfolio--tree
                 (seq-filter (lambda (item)
                               (and (not (eq (plist-get item :state) 'done))
                                    (or (plist-get item :start)
                                        (plist-get item :deadline))))
                             (plist-get model :items))
                 (lambda (item)
                   (or (plist-get item :start) (plist-get item :deadline)))))
         (undated (seq-count (lambda (item)
                               (and (fate/portfolio-active-p item)
                                    (not (and (plist-get item :start)
                                              (plist-get item :deadline)))))
                             (plist-get model :items)))
         (day (lambda (date) (and date (org-time-string-to-absolute date))))
         ;; Months, then a DRI: what is left is for the titles.
         (fate-portfolio--months-at
          (max fate-portfolio--months-at
               (+ 3 (fate/portfolio--title-width
                     dated (+ 3 (* fate-portfolio--cell (length months)) 12))))))
    (fate/portfolio--heading " Timeline")
    (if (not dated)
        (insert (propertize " No initiative has dates yet; e on one sets its start and deadline.\n"
                            'face 'shadow))
      (fate/portfolio--months-header months)
      (dolist (item dated)
        (let ((from (point)))
          (insert " " (make-string (fate/portfolio--indent item) ?\s)
                  (truncate-string-to-width (plist-get item :title)
                                            (- fate-portfolio--months-at 3
                                               (fate/portfolio--indent item))
                                            nil nil "…")
                  (fate/portfolio--to fate-portfolio--months-at)
                  (fate/portfolio--strip
                   months (funcall day (plist-get item :start))
                   (funcall day (plist-get item :deadline))
                   (fate/portfolio-color (if (fate/portfolio-overdue-p item) 'blocked 'accent)))
                  " " (propertize (fate/portfolio-owner item) 'face 'shadow) "\n")
          (put-text-property from (point) 'fate-portfolio-pos (plist-get item :pos))))
      (when (> undated 0)
        (insert (propertize (format " %d active without both dates\n" undated)
                            'face 'shadow))))
    (when-let* ((loads (fate/portfolio-month-loads model months)))
      (fate/portfolio--heading " Load per month, in people")
      (fate/portfolio--months-header months)
      (pcase-dolist (`(,who . ,per-month) loads)
        (insert " " who (fate/portfolio--to fate-portfolio--months-at))
        (dolist (load per-month)
          (let* ((shown (/ (round (* load 10)) 10.0))
                 (color (fate/portfolio-color (cond ((> shown 1.0) 'blocked)
                                                  ((> shown 0) 'accent)
                                                  (t 'muted)))))
            (insert (propertize
                     (string-pad (if (> shown 0) (format " %.1f" shown) "  –")
                                 (1- fate-portfolio--cell))
                     'face `(:foreground ,color
                             :background ,(fate/portfolio-tint color (if (> shown 0) 0.16 0.06))))
                    " ")))
        (insert "\n")))))

(defun fate/portfolio--draw (model &optional tab)
  "Insert the TAB of MODEL into the current buffer as text.
TAB is `timeline', or anything else for the overview; the counts head both."
  (let* ((items (plist-get model :items))
         (people (plist-get model :people))
         (capacity (plist-get model :capacity))
         ;; Bullet, phase, DRI, effort and age: what is left is for the titles.
         (title-width (fate/portfolio--title-width items (+ 3 2 12 15 6 10)))
         (c-phase (+ 3 title-width 2))
         (c-owner (+ c-phase 12))
         (c-effort (+ c-owner 15))
         (c-age (+ c-effort 6)))
    (insert "\n ")
    (pcase-dolist (`(,label ,count ,state) (fate/portfolio-tiles model))
      (let ((color (fate/portfolio-color (if (zerop count) 'muted state))))
        (insert (propertize (format "  %s " label)
                            'face `(:foreground ,color :background ,(fate/portfolio-tint color)))
                (propertize (format "%d  " count)
                            'face `(:foreground ,color :background ,(fate/portfolio-tint color)
                                                :weight bold :height 1.3))
                "  ")))
    (insert "\n")
    (if (eq tab 'timeline)
        (fate/portfolio--draw-months model)
      (when people
        (fate/portfolio--heading (if capacity " People, load against capacity" " People, load"))
        (let ((scale (max (or capacity 0) (apply #'max (mapcar #'cadr people)))))
          (pcase-dolist (`(,who ,total . ,shares) people)
            (insert " " who (fate/portfolio--to 13)
                    (fate/portfolio--bar shares total capacity scale) " "
                    (propertize
                     (concat (fate/portfolio-effort total)
                             (and capacity (concat " / " (fate/portfolio-effort capacity))))
                     'face (if (and capacity (> total capacity)) 'error 'shadow))
                    "\n"))))
      (fate/portfolio--heading " Initiatives, most pressing first")
      (let ((section 'active))
        (dolist (item items)
          (let* ((state (plist-get item :state))
                 (quiet (memq state '(backlog done)))
                 (indent (fate/portfolio--indent item))
                 (from (point)))
            ;; A part stays under its whole, whatever section it would be in.
            (when-let* (((zerop indent))
                        (urgency (plist-get item :urgency))
                        ((memq urgency '(backlog done)))
                        ((not (eq section urgency))))
              (setq section urgency)
              (fate/portfolio--heading (if (eq urgency 'done) " Done" " Not started"))
              (setq from (point)))
            (insert " " (make-string indent ?\s)
                    (propertize "●" 'face `(:foreground ,(fate/portfolio-color state))) " "
                    (propertize (truncate-string-to-width (plist-get item :title)
                                                          (- title-width indent)
                                                          nil nil "…")
                                'face (if quiet 'shadow 'default))
                    (fate/portfolio--to c-phase)
                    (fate/portfolio--badge (capitalize (plist-get item :phase))
                                         (fate/portfolio-phase-state item))
                    (fate/portfolio--to c-owner)
                    (propertize (fate/portfolio-owner item)
                                'face (if (plist-get item :owner) 'default 'shadow))
                    (fate/portfolio--to c-effort) (fate/portfolio-effort (plist-get item :effort))
                    (fate/portfolio--to c-age)
                    (propertize (fate/portfolio-age (plist-get item :age))
                                'face (if (eq state 'stale) 'warning 'shadow))
                    "\n")
            (when-let* (((not quiet)) (note (plist-get item :note)))
              (insert "   " (make-string indent ?\s)
                      (propertize note 'face '(:inherit shadow :slant italic)) "\n"))
            (put-text-property from (point) 'fate-portfolio-pos (plist-get item :pos))))))))

;;; The panel

(defun fate/portfolio-visit (source pos)
  "Show POS of the outline SOURCE in its window; return a marker there."
  (with-selected-window (display-buffer source '(display-buffer-reuse-window))
    (goto-char pos)
    (org-fold-show-context)
    (recenter 2)
    (point-marker)))

(defun fate/portfolio--row ()
  "Marker at the initiative of this panel row, shown in the outline.
This is the one way from the panel to the outline: what a key does to
a row, it does to the initiative the outline now shows."
  (fate/portfolio-visit fate-portfolio--source
                        (or (get-text-property (point) 'fate-portfolio-pos)
                            (user-error "No initiative here"))))

(defun fate/portfolio-show ()
  "Show the initiative of this row in the outline; stay in the panel."
  (interactive)
  (fate/portfolio--row))

(defun fate/portfolio-goto ()
  "Go to the initiative of this row in the outline."
  (interactive)
  (pop-to-buffer (marker-buffer (fate/portfolio--row))))

(defun fate/portfolio-next ()
  "Move to the next initiative of the panel."
  (interactive)
  (when-let* ((match (text-property-search-forward 'fate-portfolio-pos nil nil t)))
    (goto-char (prop-match-beginning match))))

(defun fate/portfolio-previous ()
  "Move to the previous initiative of the panel."
  (interactive)
  (text-property-search-backward 'fate-portfolio-pos nil nil t))

(defun fate/portfolio-redraw ()
  "Redraw this panel from its outline."
  (interactive)
  (fate/portfolio--refresh fate-portfolio--source))

(defvar-local fate-portfolio--tab 'overview
  "The tab this panel shows: `overview' or `timeline'.")

(defun fate/portfolio-next-tab ()
  "Show the other tab of this panel."
  (interactive)
  (setq fate-portfolio--tab (if (eq fate-portfolio--tab 'overview) 'timeline 'overview))
  (goto-char (point-min))
  (set-window-start (selected-window) (point-min))
  (fate/portfolio-redraw)
  (force-mode-line-update))

(defface fate-portfolio-tab '((t :inherit bold :inverse-video t))
  "The tab a portfolio panel shows."
  :group 'org)

(defun fate/portfolio--tabs ()
  "The tabs of this panel, for its header line; a click switches."
  (mapconcat
   (pcase-lambda (`(,tab . ,label))
     (if (eq tab fate-portfolio--tab)
         (propertize (concat " " label " ") 'face 'fate-portfolio-tab)
       (propertize (concat " " label " ")
                   'face 'shadow 'mouse-face 'highlight
                   'help-echo "mouse-1 or TAB: show this tab"
                   'keymap (define-keymap
                             "<header-line> <mouse-1>" #'fate/portfolio-next-tab))))
   '((overview . "Overview") (timeline . "Timeline"))
   " "))

(defvar-keymap fate-portfolio-view-mode-map
  "TAB" #'fate/portfolio-next-tab
  "n" #'fate/portfolio-next
  "p" #'fate/portfolio-previous
  "SPC" #'fate/portfolio-show
  "RET" #'fate/portfolio-goto
  "g" #'fate/portfolio-redraw
  "u" #'fate/portfolio-update-here
  "e" #'fate/portfolio-menu
  "R" #'fate/portfolio-review)

(define-derived-mode fate-portfolio-view-mode special-mode "Portfolio-View"
  "Major mode of a portfolio panel."
  (setq truncate-lines t
        cursor-type nil
        header-line-format '(" " (:eval (fate/portfolio--tabs))))
  (hl-line-mode 1))

(defun fate/portfolio--panel-name (source)
  "Name of the panel buffer of SOURCE."
  (format "*portfolio: %s*" (buffer-name source)))

(defun fate/portfolio--refresh (source)
  "Redraw the panel of SOURCE, or turn the mode off once its window is gone."
  (when (buffer-live-p source)
    (let ((panel (get-buffer (fate/portfolio--panel-name source))))
      (if (not (and panel (get-buffer-window panel t)))
          (with-current-buffer source (fate-portfolio-panel-mode -1))
        (when-let* ((model (with-demoted-errors "fate-portfolio: %S"
                             (fate/portfolio-read source))))
          (with-current-buffer panel
            (let* ((inhibit-read-only t)
                   (line (line-number-at-pos))
                   (window (get-buffer-window panel t))
                   (start (window-start window)))
              (erase-buffer)
              (fate/portfolio--draw model fate-portfolio--tab)
              (goto-char (point-min))
              (forward-line (1- line))
              (set-window-point window (point))
              (set-window-start window (min start (point-max)) t))))))))

(defun fate/portfolio--summarize ()
  "Show after each heading what its folded drawer says."
  (org-with-wide-buffer
   (remove-overlays (point-min) (point-max) 'fate-portfolio-summary t)
   (let ((items (make-hash-table)))
     (dolist (item (plist-get (fate/portfolio-read) :items))
       (puthash (plist-get item :pos) item items))
     (org-map-entries
      (lambda ()
        (let* ((item (or (gethash (point) items) (fate/portfolio--entry)))
               (parts (delq nil
                            (list (and (plist-get item :shares) (fate/portfolio-owner item))
                                  (and (> (plist-get item :effort) 0)
                                       (fate/portfolio-effort (plist-get item :effort)))
                                  (fate/portfolio-span (plist-get item :start)
                                                     (plist-get item :deadline))))))
          (when parts
            (let ((overlay (make-overlay (line-end-position) (line-end-position))))
              (overlay-put overlay 'fate-portfolio-summary t)
              (overlay-put overlay 'after-string
                           (concat
                            ;; Point at the end of the heading shows the
                            ;; cursor here, before the summary, not after it.
                            (propertize " " 'cursor t)
                            (propertize (concat "  " (string-join parts " · "))
                                        'face 'shadow)))))))
      nil nil 'archive))))

(defun fate/portfolio--idle (source)
  "Bring what is derived from the outline SOURCE up to date."
  (when (buffer-live-p source)
    (with-current-buffer source
      (when (derived-mode-p 'fate-portfolio-mode)
        (with-demoted-errors "fate-portfolio: %S" (fate/portfolio--summarize)))
      (when fate-portfolio-panel-mode
        (fate/portfolio--refresh source)))))

(defun fate/portfolio--changed (&rest _)
  "Schedule an update of what is derived from this outline."
  (when (timerp fate-portfolio--timer)
    (cancel-timer fate-portfolio--timer))
  (setq fate-portfolio--timer
        ;; A capture edits the outline through an indirect buffer.
        (run-with-idle-timer 0.5 nil #'fate/portfolio--idle
                             (or (buffer-base-buffer) (current-buffer)))))

;;;###autoload
(define-minor-mode fate-portfolio-panel-mode
  "Show a live portfolio panel beside this Org outline.
The outline is only read.  Closing the panel's window turns the mode off."
  :lighter " Panel"
  (let ((panel (fate/portfolio--panel-name (current-buffer))))
    (if fate-portfolio-panel-mode
        (let ((source (current-buffer)))
          (add-hook 'after-change-functions #'fate/portfolio--changed nil t)
          (with-current-buffer (get-buffer-create panel)
            (fate-portfolio-view-mode)
            (setq fate-portfolio--source source)
            (display-buffer (current-buffer)
                            '((display-buffer-reuse-window display-buffer-in-direction)
                              (direction . right))))
          (fate/portfolio--refresh source))
      ;; The major mode keeps the hook for its summaries.
      (unless (derived-mode-p 'fate-portfolio-mode)
        (remove-hook 'after-change-functions #'fate/portfolio--changed t)
        (when (timerp fate-portfolio--timer)
          (cancel-timer fate-portfolio--timer)))
      (when (get-buffer panel)
        (ignore-errors (delete-windows-on panel))
        (kill-buffer panel)))))

;;; The major mode of a portfolio file

(defun fate/portfolio--shown (window)
  "Open the panel of the portfolio that WINDOW has just come to show."
  ;; A capture shows the portfolio through an indirect buffer; not there.
  (when buffer-file-name
    (remove-hook 'window-buffer-change-functions #'fate/portfolio--shown t)
    (let ((buffer (current-buffer)))
      ;; Not from inside redisplay, where this hook runs.
      (run-at-time 0 nil
                   (lambda ()
                     (when (and (window-live-p window)
                                (eq (window-buffer window) buffer))
                       (with-selected-window window
                         (fate-portfolio-panel-mode 1))))))))

;;;###autoload
(define-derived-mode fate-portfolio-mode org-mode "Portfolio"
  "Org mode for a portfolio file.
It brings the phases, the allowed values and the column view that every
portfolio shares, and opens the panel when the file is first shown.  It
keeps the property drawers folded and shows what they say after each
heading; \\[fate/portfolio-menu] sets the fields of an initiative.  A
file asks for it with \"mode: fate-portfolio\" in its local variables and
then needs no \"#+TODO:\" or \"#+COLUMNS:\" line; those it does have
still win.  \"#+PROPERTY: ASSIGNEE_ALL\" stays in the file: the people
are its own."
  (setq-local
   org-global-properties '(("HEALTH_ALL" . "On-Track At-Risk Blocked")
                           ("EFFORT_ALL" . "1d 2d 3d 1w 2w 1m 2m 3m 4m 5m"))
   org-columns-default-format
   "%ITEM(Initiative) %10TODO(Phase) %EFFORT(Effort){:} %HEALTH(Health) %ASSIGNEE(DRI)"
   org-duration-format '(("d" . nil) ("h" . nil)))
  ;; Org has read its keywords already, and reads the phases from the
  ;; global value alone; read them again with ours in its place.
  (cl-letf (((default-value 'org-todo-keywords)
             '((sequence "BACKLOG(b)" "CONCEPT(c)" "DESIGN(s)" "IMPLEMENT(i)"
                         "REVIEW(r)" "|" "DONE(d)" "DROPPED(x@!)"))))
    (org-set-regexps-and-options))
  (org-set-font-lock-defaults)
  (font-lock-refresh-defaults)
  (font-lock-add-keywords
   nil '(("\\<BLOCKED\\>" 0 '(:foreground "red" :weight bold :box t) t)) t)
  (org-fold-hide-drawer-all)
  (with-demoted-errors "fate-portfolio: %S" (fate/portfolio--summarize))
  (add-hook 'after-change-functions #'fate/portfolio--changed nil t)
  (add-hook 'window-buffer-change-functions #'fate/portfolio--shown nil t)
  ;; That hook only sees a window come to show the buffer.  When the mode
  ;; starts in a buffer already on screen (a revert, `normal-mode'), look.
  (let ((buffer (current-buffer)))
    (run-at-time 0 nil
                 (lambda ()
                   (when-let* (((buffer-live-p buffer))
                               (window (get-buffer-window buffer)))
                     (with-current-buffer buffer
                       (unless fate-portfolio-panel-mode
                         (fate/portfolio--shown window))))))))

(keymap-set fate-portfolio-mode-map "C-c C-e" #'fate/portfolio-menu)

;;; The menu of an initiative

(defun fate/portfolio--find-target ()
  "Marker at the initiative on this panel row or around point."
  (if fate-portfolio--source
      (fate/portfolio--row)
    (copy-marker (or (fate/portfolio--initiative)
                     (user-error "Not in an initiative")))))

(defun fate/portfolio--ensure-target ()
  "Outside the menu, make the initiative at point the one to change."
  (unless transient-current-command
    (setq fate-portfolio--target (fate/portfolio--find-target))))

(defun fate/portfolio--edited ()
  "Tidy up after a change to the initiative of the menu."
  (with-current-buffer (marker-buffer fate-portfolio--target)
    (org-with-point-at fate-portfolio--target
      (org-fold-hide-drawer-all (point) (save-excursion (org-end-of-subtree t))))
    (fate/portfolio--idle (current-buffer))))

(defun fate/portfolio--set (property prompt)
  "Read a value for PROPERTY of the initiative with PROMPT and set it.
The values that the outline allows complete; an empty one clears."
  (fate/portfolio--ensure-target)
  ;; Read before going to the initiative: while the minibuffer is up,
  ;; the outline's window can put its own point back into the buffer.
  (let ((value (completing-read (format "%s (empty to clear): " prompt)
                                (org-with-point-at fate-portfolio--target
                                  (org-property-get-allowed-values nil property)))))
    (org-with-point-at fate-portfolio--target
      (if (string-empty-p value)
          (org-entry-delete nil property)
        (org-entry-put nil property value))))
  (fate/portfolio--edited))

(defun fate/portfolio-set-owner ()
  "Set who is directly responsible for the initiative."
  (interactive)
  (fate/portfolio--set "ASSIGNEE" "DRI"))

(defun fate/portfolio-set-effort ()
  "Set the total effort of the initiative."
  (interactive)
  (fate/portfolio--set "EFFORT" "Effort"))

(defun fate/portfolio-set-health ()
  "Set the health of the initiative."
  (interactive)
  (fate/portfolio--set "HEALTH" "Health"))

(defun fate/portfolio-set-phase ()
  "Move the initiative to another phase."
  (interactive)
  (fate/portfolio--ensure-target)
  (let ((phase (completing-read "Phase: "
                                (buffer-local-value 'org-todo-keywords-1
                                                    (marker-buffer fate-portfolio--target))
                                nil t)))
    (org-with-point-at fate-portfolio--target
      (org-todo phase)))
  (fate/portfolio--edited))

(defun fate/portfolio-set-start ()
  "Set when work on the initiative starts."
  (interactive)
  (fate/portfolio--ensure-target)
  (let ((date (org-read-date nil nil nil "Start")))
    (org-with-point-at fate-portfolio--target
      (org-schedule nil date)))
  (fate/portfolio--edited))

(defun fate/portfolio-set-deadline ()
  "Set when the initiative should be done."
  (interactive)
  (fate/portfolio--ensure-target)
  (let ((date (org-read-date nil nil nil "Deadline")))
    (org-with-point-at fate-portfolio--target
      (org-deadline nil date)))
  (fate/portfolio--edited))

(defun fate/portfolio-set-member ()
  "Put someone on the team of the initiative, with their effort.
For someone already on it, change the effort; an empty one takes them off."
  (interactive)
  (fate/portfolio--ensure-target)
  (pcase-let* ((`(,team ,people ,efforts)
                (org-with-point-at fate-portfolio--target
                  (list (fate/portfolio--team)
                        (org-property-get-allowed-values nil "ASSIGNEE")
                        (org-property-get-allowed-values nil "EFFORT"))))
               (who (completing-read "Team member: "
                                     (seq-uniq (append (mapcar #'car team) people))))
               (effort (completing-read
                        (format "Effort of %s (empty to take off the team): " who)
                        efforts nil nil nil nil (alist-get who team nil nil #'equal))))
    (setf (alist-get who team nil t #'equal)
          (and (not (string-empty-p effort)) effort))
    (org-with-point-at fate-portfolio--target
      (if team
          (org-entry-put nil "TEAM"
                         (mapconcat (pcase-lambda (`(,name . ,share))
                                      (string-trim (concat name " " share)))
                                    team ", "))
        (org-entry-delete nil "TEAM"))))
  (fate/portfolio--edited))

(defun fate/portfolio-show-panel ()
  "Show the panel of this portfolio, again if it was closed."
  (interactive)
  (with-current-buffer (if (derived-mode-p 'fate-portfolio-view-mode)
                           fate-portfolio--source
                         (current-buffer))
    (fate-portfolio-panel-mode 1)))

(defun fate/portfolio-update-here ()
  "File a dated line under the initiative."
  (interactive)
  (fate/portfolio--ensure-target)
  (let ((fate-portfolio--capture-at fate-portfolio--target)
        (org-capture-entry fate-portfolio-capture-template))
    (org-capture)))

(defun fate/portfolio--field (label value)
  "The menu line of the field LABEL, now VALUE or nil."
  (format "%-8s  %s" label
          (if value
              (propertize value 'face 'transient-value)
            (propertize "–" 'face 'transient-inactive-value))))

(defun fate/portfolio--field-of (label property)
  "The menu line of the field LABEL, kept in PROPERTY of the initiative."
  (fate/portfolio--field
   label (org-with-point-at fate-portfolio--target
           (when-let* ((value (fate/portfolio--prop property)))
             (string-trim value "<" ">")))))

;;;###autoload (autoload 'fate/portfolio-menu "fate-portfolio" nil t)
(transient-define-prefix fate/portfolio-menu ()
  "Set the fields of the initiative at point or on this panel row.
Under it, apart, is what is about the whole portfolio: the review, an
update on an initiative picked by name and the panel.  Away from an
initiative only that part shows."
  [:if fate/portfolio--target-p
   :description
   (lambda ()
     (concat
      (org-with-point-at fate-portfolio--target
        (propertize (substring-no-properties (org-get-heading t t t t))
                    'face 'transient-heading))
      (and (fate/portfolio--walking-p)
           (propertize (format "  review %d of %d"
                               (1+ (- fate-portfolio--walk-size
                                      (length fate-portfolio--walk)))
                               fate-portfolio--walk-size)
                       'face 'shadow))))
   ["Status"
    ("p" fate/portfolio-set-phase
     :description (lambda () (fate/portfolio--field-of "Phase" "TODO")))
    ("h" fate/portfolio-set-health :transient t
     :description (lambda () (fate/portfolio--field-of "Health" "HEALTH")))]
   ["People"
    ("o" fate/portfolio-set-owner :transient t
     :description (lambda () (fate/portfolio--field-of "DRI" "ASSIGNEE")))
    ("e" fate/portfolio-set-effort :transient t
     :description (lambda () (fate/portfolio--field-of "Effort" "EFFORT")))
    ("t" fate/portfolio-set-member :transient t
     :description (lambda () (fate/portfolio--field-of "Team" "TEAM")))]
   ["Schedule"
    ("s" fate/portfolio-set-start :transient t
     :description (lambda () (fate/portfolio--field-of "Start" "SCHEDULED")))
    ("d" fate/portfolio-set-deadline :transient t
     :description (lambda () (fate/portfolio--field-of "Deadline" "DEADLINE")))]]
  [:class transient-row
   :if fate/portfolio--target-p
   ("u" "Write an update" fate/portfolio-update-here
    :if-not fate/portfolio--walking-p)
   ("u" "Write a line, next" fate/portfolio-walk-write
    :if fate/portfolio--walking-p)]
  [:class transient-row
   :description "Portfolio"
   :if-not fate/portfolio--walking-p
   ("R" "Review all" fate/portfolio-review)
   ("U" "Update by name" fate/portfolio-update)
   ("v" "View panel" fate/portfolio-show-panel)
   ("q" "Done" transient-quit-one)]
  [:class transient-row
   :description "Portfolio"
   :if fate/portfolio--walking-p
   ("n" "Next" fate/portfolio-walk-next)
   ("q" "Stop the review" fate/portfolio-walk-stop)]
  (interactive)
  (setq fate-portfolio--target (condition-case nil
                                   (fate/portfolio--find-target)
                                 (user-error nil)))
  (transient-setup 'fate/portfolio-menu))

;;; The weekly review

(defun fate/portfolio--target-p ()
  "Non-nil when the menu is about an initiative."
  (and fate-portfolio--target t))

(defun fate/portfolio--walking-p ()
  "Non-nil when the menu is about the initiative a review is at."
  (and fate-portfolio--walk fate-portfolio--target
       (equal (car fate-portfolio--walk) fate-portfolio--target)))

;;;###autoload
(defun fate/portfolio-review ()
  "Go through the started initiatives one by one, the quietest first.
Each is shown with its menu: change what has changed, then u writes a
line on it and goes on, n goes on without one, q stops."
  (interactive)
  (let* ((outline (fate/portfolio--outline))
         (items (seq-filter #'fate/portfolio-active-p
                            (plist-get (fate/portfolio-read outline) :items))))
    (unless items
      (user-error "No started initiative to review"))
    (setq fate-portfolio--walk
          (with-current-buffer outline
            ;; A line filed at the end of one initiative is not the next's.
            (mapcar (lambda (item) (copy-marker (plist-get item :pos) t))
                    ;; Never updated is the quietest.
                    (sort items :key (lambda (item)
                                       (- (or (plist-get item :age)
                                              most-positive-fixnum))))))
          fate-portfolio--walk-size (length fate-portfolio--walk))
    (fate/portfolio--walk-show)))

(defun fate/portfolio--walk-show ()
  "Show the initiative the review is at, with its menu."
  (if-let* ((marker (car fate-portfolio--walk)))
      (progn (fate/portfolio-visit (marker-buffer marker) marker)
             (pop-to-buffer (marker-buffer marker))
             (call-interactively #'fate/portfolio-menu))
    (message "Review done: %d initiatives" fate-portfolio--walk-size)))

(defun fate/portfolio-walk-next ()
  "Go on to the next initiative of the review."
  (interactive)
  (set-marker (pop fate-portfolio--walk) nil)
  (fate/portfolio--walk-show))

(defun fate/portfolio-walk-write ()
  "File a dated line under the initiative, then go on to the next one.
An empty line files nothing."
  (interactive)
  (let ((line (read-string "What changed: ")))
    (unless (string-blank-p line)
      (let ((fate-portfolio--capture-at fate-portfolio--target)
            (org-capture-entry `(,@(take 4 fate-portfolio-capture-template)
                                 "%t %i" :empty-lines 1 :immediate-finish t))
            (org-capture-initial line))
        (org-capture))))
  (fate/portfolio-walk-next))

(defun fate/portfolio-walk-stop ()
  "Stop the review where it is."
  (interactive)
  (mapc (lambda (marker) (set-marker marker nil)) fate-portfolio--walk)
  (setq fate-portfolio--walk nil))

;;; Filing an update

(defun fate/portfolio--outline ()
  "The portfolio buffer that a command called here is about."
  (cond (fate-portfolio--source)
        ((or fate-portfolio-panel-mode (derived-mode-p 'fate-portfolio-mode))
         (current-buffer))
        (fate-portfolio-file (find-file-noselect fate-portfolio-file))
        (t (user-error "Set `fate-portfolio-file', or call this from a portfolio"))))

;;;###autoload
(defun fate/portfolio-capture-target ()
  "Go to an unfinished initiative read from the minibuffer.
From the menu or a panel row it is that initiative, unasked.  A target
function for `org-capture', which then puts its text at the end of the
entry."
  (if-let* ((marker fate-portfolio--capture-at))
      (progn (set-buffer (marker-buffer marker))
             (widen)
             (goto-char marker))
    (fate/portfolio--ask-target)))

(defun fate/portfolio--ask-target ()
  "Go to an unfinished initiative read from the minibuffer."
  (let* ((outline (fate/portfolio--outline))
         (items (seq-remove (lambda (item) (eq (plist-get item :state) 'done))
                            (plist-get (fate/portfolio-read outline) :items)))
         (title (completing-read
                 "Update on: "
                 ;; Keep the panel's order: most pressing first.
                 (completion-table-with-metadata
                  (mapcar (lambda (item) (plist-get item :title)) items)
                  '((display-sort-function . identity)))
                 nil t)))
    (set-buffer outline)
    (widen)
    (goto-char (plist-get (seq-find (lambda (item) (equal (plist-get item :title) title))
                                    items)
                          :pos))))

;;;###autoload
(defun fate/portfolio-update ()
  "File a dated line under an initiative picked by name."
  (interactive)
  (let ((org-capture-entry fate-portfolio-capture-template))
    (org-capture)))

(provide 'fate-portfolio)
;;; fate-portfolio.el ends here
