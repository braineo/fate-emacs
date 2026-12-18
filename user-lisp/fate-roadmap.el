;;; fate-roadmap.el --- Live panel beside an Org roadmap -*- lexical-binding: t; -*-

;;; Commentary:

;; A roadmap is an Org outline: an initiative is a heading with a TODO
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
;; A file in `fate-roadmap-mode', which is Org mode plus what every
;; roadmap shares, needs no setup lines and opens its panel by itself.
;; `fate-roadmap-panel-mode' is the panel alone, for any Org file.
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
;; TAB switches between its two tabs, the overview and the timeline; RET
;; visits the initiative, g redraws, u files an update and e opens the
;; menu.
;;
;; `fate/roadmap-menu' (C-c C-e in the outline, in place of export) sets the fields of the
;; initiative at point, each with completion, so no drawer is typed by
;; hand.  The major mode keeps the drawers folded and shows what they
;; say after each heading: "Jiajie · 5m · Oct–Jan".
;;
;; `fate/roadmap-update' is an Org capture: pick an initiative by name,
;; type a line, and it lands dated at the end of that initiative.  Away
;; from a roadmap and its panel it files into `fate-roadmap-file'.
;;
;; Conventions read from the outline:
;; - the first TODO keyword is "not started" (backlog); done keywords are done;
;; - the keyword BLOCK, or HEALTH Blocked, is blocked; HEALTH At-Risk is at risk;
;; - "#+PROPERTY: CAPACITY 6m" sets what one person can carry.

;;; Code:

(require 'org)
(require 'svg)
(require 'color)
(require 'transient)

(defvar fate-roadmap-stale-days 30
  "Days without a dated line after which an active initiative is stale.")

(defvar fate-roadmap-file nil
  "The roadmap that updates go to when not captured from one or its panel.")

(defconst fate-roadmap-capture-template
  '("r" "Roadmap update" plain (function fate/roadmap-capture-target)
    "%t %?" :empty-lines 1)
  "Org capture template that files a dated line under an initiative.")

(defvar org-capture-entry)

(defvar fate-roadmap--target nil
  "Marker at the initiative that the menu is about.")

(defvar fate-roadmap--capture-at nil
  "Marker at the initiative the next update goes to without asking.")

(defvar fate-roadmap-panel-mode)

(defvar-local fate-roadmap--timer nil
  "Idle timer of the pending redraw of this outline's panel.")

(defvar-local fate-roadmap--source nil
  "In a panel, the outline buffer it shows.")

;;; Reading the outline

(defun fate/roadmap--prop (name)
  "Property NAME of the entry at point, nil when blank."
  (let ((value (org-entry-get nil name)))
    (and value (not (string-blank-p value)) value)))

(defun fate/roadmap--minutes (effort)
  "EFFORT, an Org duration or nil, in minutes."
  (or (and effort (ignore-errors (org-duration-to-minutes effort))) 0))

(defun fate/roadmap--date (keyword)
  "The date of the planning KEYWORD of the entry at point, or nil."
  (when-let* ((stamp (org-entry-get nil keyword)))
    (and (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" stamp)
         (match-string 0 stamp))))

(defun fate/roadmap--team ()
  "The TEAM of the entry at point as ((NAME . EFFORT)...), EFFORT a string.
A member written without an effort has \"\"."
  (mapcar (lambda (member)
            (let ((words (split-string member)))
              (if (and (cdr words)
                       (ignore-errors (org-duration-to-minutes (car (last words)))))
                  (cons (string-join (butlast words) " ") (car (last words)))
                (cons (string-join words " ") ""))))
          (split-string (or (fate/roadmap--prop "TEAM") "") "," t "[ \t]+")))

(defun fate/roadmap--initiative ()
  "Position of the initiative that point is in, or nil."
  (save-excursion
    (when (ignore-errors (org-back-to-heading t))
      (while (and (not (org-get-todo-state)) (org-up-heading-safe)))
      (and (org-get-todo-state) (point)))))

(defun fate/roadmap--entry ()
  "The initiative at point as a plist, without its `:state'.
Dated lines anywhere below count for `:age'; `:note' is the newest of
its own, not one from an initiative under it."
  (let* ((pos (point))
         (end (save-excursion (org-end-of-subtree t)))
         (owner (fate/roadmap--prop "ASSIGNEE"))
         (own (fate/roadmap--minutes (fate/roadmap--prop "EFFORT")))
         (team (mapcar (pcase-lambda (`(,who . ,effort))
                         (cons who (fate/roadmap--minutes effort)))
                       (fate/roadmap--team)))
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
                        (/= (fate/roadmap--initiative) pos))
              (setq noted date note text))))))
    (list :title (substring-no-properties (org-get-heading t t t t))
          :phase (org-get-todo-state)
          :health (fate/roadmap--prop "HEALTH")
          :owner owner
          :shares (append (and owner (list (cons owner own))) team)
          :effort (apply #'+ own (mapcar #'cdr team))
          :age (and updated (- (org-today) (org-time-string-to-absolute updated)))
          :note (or (fate/roadmap--prop "REMARK") note)
          :start (fate/roadmap--date "SCHEDULED")
          :deadline (fate/roadmap--date "DEADLINE")
          :parent (save-excursion (and (org-up-heading-safe) (fate/roadmap--initiative)))
          :pos pos)))

(defun fate/roadmap--state (item backlog)
  "What ITEM needs, as a symbol; BACKLOG is the not-started keyword."
  (let ((phase (plist-get item :phase))
        (health (plist-get item :health))
        (age (plist-get item :age)))
    (cond ((member phase org-done-keywords) 'done)
          ((or (equal phase "BLOCK") (equal health "Blocked")) 'blocked)
          ((equal phase backlog) 'backlog)
          ((equal health "At-Risk") 'risk)
          ((null (plist-get item :owner)) 'unowned)
          ((or (null age) (> age fate-roadmap-stale-days)) 'stale)
          (t 'ok))))

(defconst fate-roadmap--rank '(blocked risk unowned stale ok backlog done)
  "The states, most pressing first.")

(defun fate/roadmap--rank (state)
  "Where STATE stands in `fate-roadmap--rank'."
  (seq-position fate-roadmap--rank state))

(defun fate/roadmap--roll-up (item children)
  "Add to ITEM what the initiatives under it add up to, and return it.
CHILDREN maps a position to the initiatives right under it.  `:effort'
becomes the sum of all of them; a start or deadline ITEM lacks is the
earliest or latest below it; `:urgency' is the most pressing state below
it, its own included."
  (let* ((kids (mapcar (lambda (kid) (fate/roadmap--roll-up kid children))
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
                          :key #'fate/roadmap--rank)))))

(defun fate/roadmap--tree (items key)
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

(defun fate/roadmap-read (&optional buffer)
  "Read the roadmap in BUFFER, by default the current one, into a plist.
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
            (let ((item (fate/roadmap--entry)))
              (push (plist-put item :state (fate/roadmap--state item backlog))
                    items))))
        nil nil 'archive)
       (dolist (item items)
         (push item (gethash (plist-get item :parent) children)))
       (dolist (root (gethash nil children))
         (fate/roadmap--roll-up root children))
       (dolist (item (reverse items))
         (unless (memq (plist-get item :state) '(backlog done))
           (pcase-dolist (`(,who . ,minutes) (plist-get item :shares))
             (push (cons (plist-get item :title) minutes)
                   (alist-get who people nil nil #'equal)))))
       (list :items (fate/roadmap--tree
                     items (lambda (item)
                             (list (fate/roadmap--rank (plist-get item :urgency))
                                   (fate/roadmap--rank (plist-get item :state))
                                   (- (or (plist-get item :age) 100000)))))
             :people (sort (mapcar (pcase-lambda (`(,who . ,shares))
                                     `(,who ,(apply #'+ (mapcar #'cdr shares))
                                            ,@(nreverse shares)))
                                   people)
                           :key #'cadr :reverse t)
             :capacity (when-let* ((capacity (cdr (assoc-string "CAPACITY"
                                                                 org-keyword-properties t))))
                         (fate/roadmap--minutes capacity)))))))

(defun fate/roadmap-months ()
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

(defun fate/roadmap-active-p (item)
  "Non-nil when ITEM is started and unfinished."
  (not (memq (plist-get item :state) '(backlog done))))

(defun fate/roadmap-overdue-p (item)
  "Non-nil when ITEM is unfinished past its deadline."
  (and (plist-get item :deadline)
       (not (eq (plist-get item :state) 'done))
       (< (org-time-string-to-absolute (plist-get item :deadline)) (org-today))))

(defun fate/roadmap--months-between (from to)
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

(defun fate/roadmap-month-loads (model months)
  "How many people each person's dated work in MODEL takes in each of MONTHS.
Effort is the total and is spread evenly from start to deadline.  Gives
(NAME LOAD...) per person, the most loaded first."
  (let (loads)
    (dolist (item (plist-get model :items))
      (when-let* (((fate/roadmap-active-p item))
                  (start (plist-get item :start))
                  (deadline (plist-get item :deadline))
                  (from (org-time-string-to-absolute start))
                  (to (1+ (org-time-string-to-absolute deadline)))
                  (span (fate/roadmap--months-between from to)))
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

(defun fate/roadmap-count (model test)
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

(defun fate/roadmap-effort (minutes)
  "MINUTES as months, or as days below a month; \"–\" for none.
How long a month and a day are is the outline's own `org-duration-units'."
  (let ((month (org-duration-to-minutes "1m")))
    (cond ((zerop minutes) "–")
          ((< minutes month)
           (format "%dd" (round (/ minutes (org-duration-to-minutes "1d")))))
          (t (format "%sm" (string-remove-suffix
                            ".0" (format "%.1f" (/ minutes month))))))))

(defun fate/roadmap-age (age)
  "AGE in days as words."
  (cond ((null age) "never")
        ((< age 1) "today")
        (t (format "%dd ago" age))))

(defun fate/roadmap-owner (item)
  "Who is directly responsible for ITEM, in words, and how many help."
  (let ((team (- (length (plist-get item :shares)) (if (plist-get item :owner) 1 0))))
    (concat (or (plist-get item :owner) "no DRI")
            (and (> team 0) (format " +%d" team)))))

(defun fate/roadmap-span (start deadline)
  "From START to DEADLINE, dates as \"2026-10-01\" or nil, as words."
  (let ((month (lambda (date)
                 (format-time-string "%b" (org-time-string-to-time date)))))
    (cond ((and start deadline)
           (format "%s–%s" (funcall month start) (funcall month deadline)))
          (start (concat "from " (funcall month start)))
          (deadline (concat "by " (funcall month deadline))))))

(defun fate/roadmap-tiles (model)
  "The counts at the top of the panel, as (LABEL COUNT STATE).
Each counts top-level initiatives, by what any part of them is."
  (let ((count (lambda (&rest states)
                 (fate/roadmap-count
                  model (lambda (item) (memq (plist-get item :state) states))))))
    `(("Active" ,(funcall count 'blocked 'risk 'unowned 'stale 'ok) ok)
      ("Blocked" ,(funcall count 'blocked) blocked)
      ("At risk" ,(funcall count 'risk) risk)
      (,(format "Quiet %dd" fate-roadmap-stale-days) ,(funcall count 'stale) stale)
      ("No DRI" ,(funcall count 'unowned) unowned)
      ("Overdue" ,(fate/roadmap-count model #'fate/roadmap-overdue-p)
       blocked))))

(defun fate/roadmap-color (state)
  "Colour of STATE in the current theme, as a hex string."
  (let ((color (face-foreground (pcase state
                                  ('blocked 'error)
                                  ((or 'risk 'stale 'unowned) 'warning)
                                  ('ok 'success)
                                  ('accent 'link)
                                  (_ 'shadow))
                                nil t)))
    (if (and color (color-defined-p color)) color "#888888")))

(defun fate/roadmap-tint (color &optional strength)
  "COLOR mixed into the default background, as a hex string."
  (let* ((strength (or strength 0.16))
         (background (face-background 'default nil t))
         (onto (or (and background (color-name-to-rgb background)) '(1.0 1.0 1.0)))
         (rgb (or (color-name-to-rgb color) '(0.5 0.5 0.5))))
    (apply #'color-rgb-to-hex
           (append (cl-mapcar (lambda (c o) (+ (* strength c) (* (- 1 strength) o)))
                              rgb onto)
                   '(2)))))

(defun fate/roadmap-phase-state (item)
  "The state whose colour the phase badge of ITEM takes."
  (pcase (plist-get item :state)
    ('blocked 'blocked)
    ((or 'backlog 'done) 'muted)
    (_ 'accent)))

;;; Drawing

(defun fate/roadmap--bar (shares total capacity scale)
  "A load bar for SHARES summing to TOTAL minutes, SCALE minutes wide.
Past CAPACITY the bar is in the blocked colour."
  (let* ((width 220) (height 12)
         (px (lambda (minutes) (round (* width (/ (float minutes) scale))))))
    (if (not (display-graphic-p))
        (let ((cells (round (* 24 (/ (float total) scale)))))
          (concat (make-string cells ?█) (make-string (- 24 cells) ?░)))
      (let ((svg (svg-create width height))
            (accent (fate/roadmap-color 'accent))
            (x 0) (odd nil))
        (svg-rectangle svg 0 0 width height :rx 3
                       :fill (fate/roadmap-tint (fate/roadmap-color 'muted) 0.25))
        (pcase-dolist (`(,_ . ,minutes) shares)
          (let ((w (funcall px minutes)))
            ;; Alternate two strengths so the shares can be told apart.
            (svg-rectangle svg x 0 (max 0 (1- w)) height :rx 2
                           :fill (if odd (fate/roadmap-tint accent 0.55) accent))
            (setq x (+ x w) odd (not odd))))
        (when (and capacity (> total capacity))
          (let ((from (funcall px capacity)))
            (svg-rectangle svg from 0 (- (funcall px total) from) height :rx 2
                           :fill (fate/roadmap-color 'blocked))))
        (when capacity
          (svg-line svg (funcall px capacity) 0 (funcall px capacity) height
                    :stroke (face-foreground 'default nil t) :stroke-width 1))
        (propertize " " 'display (svg-image svg :ascent 'center))))))

(defun fate/roadmap--to (column)
  "Space up to COLUMN."
  (propertize " " 'display `(space :align-to ,column)))

(defun fate/roadmap--badge (text state)
  "TEXT on a tint of the colour of STATE."
  (let ((color (fate/roadmap-color state)))
    (propertize (concat " " text " ")
                'face `(:foreground ,color :background ,(fate/roadmap-tint color)))))

(defun fate/roadmap--indent (item)
  "Columns ITEM is set in, for how deep it is under other initiatives."
  (* 2 (or (plist-get item :depth) 0)))

(defun fate/roadmap--heading (text)
  "Insert the section heading TEXT."
  (insert "\n" (propertize text 'face 'shadow) "\n"))

(defconst fate-roadmap--cell 7
  "Width in characters of a month in the panel.")

(defvar fate-roadmap--months-at 34
  "Column of the panel where the months start; the timeline widens it.")

(defun fate/roadmap--title-width (items room)
  "Columns for the titles of ITEMS, indented: the longest, within ROOM.
ROOM is what the panel's window leaves, but no less than 40 columns."
  (let ((room (if-let* ((window (get-buffer-window nil t)))
                  (max 40 (- (window-width window) room))
                40)))
    (min room (apply #'max 10 (mapcar (lambda (item)
                                        (+ (fate/roadmap--indent item)
                                           (string-width (plist-get item :title))))
                                      items)))))

(defun fate/roadmap--month-of (day months)
  "Where DAY falls in MONTHS, in months from their start, within them."
  (let ((at 0.0))
    (pcase-dolist (`(,first ,next ,_) months)
      (setq at (+ at (min 1.0 (max 0.0 (/ (float (- day first)) (- next first)))))))
    at))

(defun fate/roadmap--strip (months from to color)
  "A bar from day FROM to day TO across MONTHS, in COLOR.
One of the two may be nil: the other is then a mark."
  (let* ((cells (* fate-roadmap--cell (length months)))
         (a (fate/roadmap--month-of (or from to) months))
         (b (fate/roadmap--month-of (1+ (or to from)) months))
         (per-month (/ (float cells) (length months))))
    (if (not (display-graphic-p))
        (let ((first (floor (* a per-month)))
              (last (max (floor (* a per-month)) (1- (ceiling (* b per-month))))))
          (apply #'string (mapcar (lambda (cell)
                                    (if (and (<= first cell last) (< a (length months))
                                             (> b 0) (or (and from to) (= cell first)))
                                        ?█ ?·))
                                  (number-sequence 0 (1- cells)))))
      (let* ((unit (* fate-roadmap--cell (frame-char-width)))
             (width (* unit (length months)))
             (height 12)
             (svg (svg-create width height))
             (today (* unit (fate/roadmap--month-of (org-today) months)))
             (x (* unit a))
             (w (if (and from to) (- (* unit b) x) 3)))
        (dotimes (index (length months))
          (svg-rectangle svg (* index unit) 0 (1- unit) height :rx 2
                         :fill (fate/roadmap-tint (fate/roadmap-color 'muted) 0.18)))
        (when (and (< a (length months)) (> b 0))
          (svg-rectangle svg x 1 (max 3 w) (- height 2) :rx 2 :fill color))
        (svg-line svg today 0 today height
                  :stroke (face-foreground 'default nil t) :stroke-width 1)
        (propertize " " 'display (svg-image svg :ascent 'center))))))

(defun fate/roadmap--months-header (months)
  "Insert the names of MONTHS above their columns, this month standing out."
  (insert (fate/roadmap--to fate-roadmap--months-at))
  (pcase-dolist (`(,first ,next ,name) months)
    (insert (propertize (string-pad name fate-roadmap--cell)
                        'face (if (<= first (org-today) (1- next)) 'bold 'shadow))))
  (insert "\n"))

(defun fate/roadmap--draw-months (model)
  "Insert the timeline of MODEL and each person's load per month."
  (let* ((months (fate/roadmap-months))
         (dated (fate/roadmap--tree
                 (seq-filter (lambda (item)
                               (and (not (eq (plist-get item :state) 'done))
                                    (or (plist-get item :start)
                                        (plist-get item :deadline))))
                             (plist-get model :items))
                 (lambda (item)
                   (or (plist-get item :start) (plist-get item :deadline)))))
         (undated (seq-count (lambda (item)
                               (and (fate/roadmap-active-p item)
                                    (not (and (plist-get item :start)
                                              (plist-get item :deadline)))))
                             (plist-get model :items)))
         (day (lambda (date) (and date (org-time-string-to-absolute date))))
         ;; Months, then a DRI: what is left is for the titles.
         (fate-roadmap--months-at
          (max fate-roadmap--months-at
               (+ 3 (fate/roadmap--title-width
                     dated (+ 3 (* fate-roadmap--cell (length months)) 12))))))
    (fate/roadmap--heading " Timeline")
    (if (not dated)
        (insert (propertize " No initiative has dates yet; e on one sets its start and deadline.\n"
                            'face 'shadow))
      (fate/roadmap--months-header months)
      (dolist (item dated)
        (let ((from (point)))
          (insert " " (make-string (fate/roadmap--indent item) ?\s)
                  (truncate-string-to-width (plist-get item :title)
                                            (- fate-roadmap--months-at 3
                                               (fate/roadmap--indent item))
                                            nil nil "…")
                  (fate/roadmap--to fate-roadmap--months-at)
                  (fate/roadmap--strip
                   months (funcall day (plist-get item :start))
                   (funcall day (plist-get item :deadline))
                   (fate/roadmap-color (if (fate/roadmap-overdue-p item) 'blocked 'accent)))
                  " " (propertize (fate/roadmap-owner item) 'face 'shadow) "\n")
          (put-text-property from (point) 'fate-roadmap-pos (plist-get item :pos))))
      (when (> undated 0)
        (insert (propertize (format " %d active without both dates\n" undated)
                            'face 'shadow))))
    (when-let* ((loads (fate/roadmap-month-loads model months)))
      (fate/roadmap--heading " Load per month, in people")
      (fate/roadmap--months-header months)
      (pcase-dolist (`(,who . ,per-month) loads)
        (insert " " who (fate/roadmap--to fate-roadmap--months-at))
        (dolist (load per-month)
          (let* ((shown (/ (round (* load 10)) 10.0))
                 (color (fate/roadmap-color (cond ((> shown 1.0) 'blocked)
                                                  ((> shown 0) 'accent)
                                                  (t 'muted)))))
            (insert (propertize
                     (string-pad (if (> shown 0) (format " %.1f" shown) "  –")
                                 (1- fate-roadmap--cell))
                     'face `(:foreground ,color
                             :background ,(fate/roadmap-tint color (if (> shown 0) 0.16 0.06))))
                    " ")))
        (insert "\n")))))

(defun fate/roadmap--draw (model &optional tab)
  "Insert the TAB of MODEL into the current buffer as text.
TAB is `timeline', or anything else for the overview; the counts head both."
  (let* ((items (plist-get model :items))
         (people (plist-get model :people))
         (capacity (plist-get model :capacity))
         ;; Bullet, phase, DRI, effort and age: what is left is for the titles.
         (title-width (fate/roadmap--title-width items (+ 3 2 12 15 6 10)))
         (c-phase (+ 3 title-width 2))
         (c-owner (+ c-phase 12))
         (c-effort (+ c-owner 15))
         (c-age (+ c-effort 6)))
    (insert "\n ")
    (pcase-dolist (`(,label ,count ,state) (fate/roadmap-tiles model))
      (let ((color (fate/roadmap-color (if (zerop count) 'muted state))))
        (insert (propertize (format "  %s " label)
                            'face `(:foreground ,color :background ,(fate/roadmap-tint color)))
                (propertize (format "%d  " count)
                            'face `(:foreground ,color :background ,(fate/roadmap-tint color)
                                                :weight bold :height 1.3))
                "  ")))
    (insert "\n")
    (if (eq tab 'timeline)
        (fate/roadmap--draw-months model)
      (when people
        (fate/roadmap--heading (if capacity " People, load against capacity" " People, load"))
        (let ((scale (max (or capacity 0) (apply #'max (mapcar #'cadr people)))))
          (pcase-dolist (`(,who ,total . ,shares) people)
            (insert " " who (fate/roadmap--to 13)
                    (fate/roadmap--bar shares total capacity scale) " "
                    (propertize
                     (concat (fate/roadmap-effort total)
                             (and capacity (concat " / " (fate/roadmap-effort capacity))))
                     'face (if (and capacity (> total capacity)) 'error 'shadow))
                    "\n"))))
      (fate/roadmap--heading " Initiatives, most pressing first")
      (let ((section 'active))
        (dolist (item items)
          (let* ((state (plist-get item :state))
                 (quiet (memq state '(backlog done)))
                 (indent (fate/roadmap--indent item))
                 (from (point)))
            ;; A part stays under its whole, whatever section it would be in.
            (when-let* (((zerop indent))
                        (urgency (plist-get item :urgency))
                        ((memq urgency '(backlog done)))
                        ((not (eq section urgency))))
              (setq section urgency)
              (fate/roadmap--heading (if (eq urgency 'done) " Done" " Not started")))
            (insert " " (make-string indent ?\s)
                    (propertize "●" 'face `(:foreground ,(fate/roadmap-color state))) " "
                    (propertize (truncate-string-to-width (plist-get item :title)
                                                          (- title-width indent)
                                                          nil nil "…")
                                'face (if quiet 'shadow 'default))
                    (fate/roadmap--to c-phase)
                    (fate/roadmap--badge (capitalize (plist-get item :phase))
                                         (fate/roadmap-phase-state item))
                    (fate/roadmap--to c-owner)
                    (propertize (fate/roadmap-owner item)
                                'face (if (plist-get item :owner) 'default 'shadow))
                    (fate/roadmap--to c-effort) (fate/roadmap-effort (plist-get item :effort))
                    (fate/roadmap--to c-age)
                    (propertize (fate/roadmap-age (plist-get item :age))
                                'face (if (eq state 'stale) 'warning 'shadow))
                    "\n")
            (when-let* (((not quiet)) (note (plist-get item :note)))
              (insert "   " (make-string indent ?\s)
                      (propertize note 'face '(:inherit shadow :slant italic)) "\n"))
            (put-text-property from (point) 'fate-roadmap-pos (plist-get item :pos))))))))

;;; The panel

(defun fate/roadmap-visit (source pos)
  "Show the initiative at POS of the outline SOURCE."
  (pop-to-buffer source)
  (goto-char pos)
  (org-fold-show-context)
  (recenter 2))

(defun fate/roadmap-visit-at-point ()
  "Show the initiative on this line in the outline."
  (interactive)
  (fate/roadmap-visit fate-roadmap--source
                      (or (get-text-property (point) 'fate-roadmap-pos)
                          (user-error "No initiative here"))))

(defun fate/roadmap-redraw ()
  "Redraw this panel from its outline."
  (interactive)
  (fate/roadmap--refresh fate-roadmap--source))

(defvar-local fate-roadmap--tab 'overview
  "The tab this panel shows: `overview' or `timeline'.")

(defun fate/roadmap-next-tab ()
  "Show the other tab of this panel."
  (interactive)
  (setq fate-roadmap--tab (if (eq fate-roadmap--tab 'overview) 'timeline 'overview))
  (goto-char (point-min))
  (set-window-start (selected-window) (point-min))
  (fate/roadmap-redraw)
  (force-mode-line-update))

(defun fate/roadmap--tabs ()
  "The tabs of this panel, for its header line; a click switches."
  (mapconcat
   (pcase-lambda (`(,tab . ,label))
     (if (eq tab fate-roadmap--tab)
         (propertize (concat " " label " ") 'face '(:inherit bold :inverse-video t))
       (propertize (concat " " label " ")
                   'face 'shadow 'mouse-face 'highlight
                   'help-echo "mouse-1 or TAB: show this tab"
                   'keymap (define-keymap
                             "<header-line> <mouse-1>" #'fate/roadmap-next-tab))))
   '((overview . "Overview") (timeline . "Timeline"))
   " "))

(defvar-keymap fate-roadmap-view-mode-map
  "TAB" #'fate/roadmap-next-tab
  "RET" #'fate/roadmap-visit-at-point
  "g" #'fate/roadmap-redraw
  "u" #'fate/roadmap-update
  "e" #'fate/roadmap-menu)

(define-derived-mode fate-roadmap-view-mode special-mode "Roadmap-View"
  "Major mode of a roadmap panel."
  (setq truncate-lines t
        cursor-type nil
        header-line-format '(" " (:eval (fate/roadmap--tabs))))
  (hl-line-mode 1))

(defun fate/roadmap--panel-name (source)
  "Name of the panel buffer of SOURCE."
  (format "*roadmap: %s*" (buffer-name source)))

(defun fate/roadmap--refresh (source)
  "Redraw the panel of SOURCE, or turn the mode off once its window is gone."
  (when (buffer-live-p source)
    (let ((panel (get-buffer (fate/roadmap--panel-name source))))
      (if (not (and panel (get-buffer-window panel t)))
          (with-current-buffer source (fate-roadmap-panel-mode -1))
        (when-let* ((model (with-demoted-errors "fate-roadmap: %S"
                             (fate/roadmap-read source))))
          (with-current-buffer panel
            (let* ((inhibit-read-only t)
                   (line (line-number-at-pos))
                   (window (get-buffer-window panel t))
                   (start (window-start window)))
              (erase-buffer)
              (fate/roadmap--draw model fate-roadmap--tab)
              (goto-char (point-min))
              (forward-line (1- line))
              (set-window-point window (point))
              (set-window-start window (min start (point-max)) t))))))))

(defun fate/roadmap--summarize ()
  "Show after each heading what its folded drawer says."
  (org-with-wide-buffer
   (remove-overlays (point-min) (point-max) 'fate-roadmap-summary t)
   (let ((items (make-hash-table)))
     (dolist (item (plist-get (fate/roadmap-read) :items))
       (puthash (plist-get item :pos) item items))
     (org-map-entries
      (lambda ()
        (let* ((item (or (gethash (point) items) (fate/roadmap--entry)))
               (parts (delq nil
                            (list (and (plist-get item :shares) (fate/roadmap-owner item))
                                  (and (> (plist-get item :effort) 0)
                                       (fate/roadmap-effort (plist-get item :effort)))
                                  (fate/roadmap-span (plist-get item :start)
                                                     (plist-get item :deadline))))))
          (when parts
            (let ((overlay (make-overlay (line-end-position) (line-end-position))))
              (overlay-put overlay 'fate-roadmap-summary t)
              (overlay-put overlay 'after-string
                           (concat
                            ;; Point at the end of the heading shows the
                            ;; cursor here, before the summary, not after it.
                            (propertize " " 'cursor t)
                            (propertize (concat "  " (string-join parts " · "))
                                        'face 'shadow)))))))
      nil nil 'archive))))

(defun fate/roadmap--idle (source)
  "Bring what is derived from the outline SOURCE up to date."
  (when (buffer-live-p source)
    (with-current-buffer source
      (when (derived-mode-p 'fate-roadmap-mode)
        (with-demoted-errors "fate-roadmap: %S" (fate/roadmap--summarize)))
      (when fate-roadmap-panel-mode
        (fate/roadmap--refresh source)))))

(defun fate/roadmap--changed (&rest _)
  "Schedule an update of what is derived from this outline."
  (when (timerp fate-roadmap--timer)
    (cancel-timer fate-roadmap--timer))
  (setq fate-roadmap--timer
        ;; A capture edits the outline through an indirect buffer.
        (run-with-idle-timer 0.5 nil #'fate/roadmap--idle
                             (or (buffer-base-buffer) (current-buffer)))))

;;;###autoload
(define-minor-mode fate-roadmap-panel-mode
  "Show a live roadmap panel beside this Org outline.
The outline is only read.  Closing the panel's window turns the mode off."
  :lighter " Panel"
  (let ((panel (fate/roadmap--panel-name (current-buffer))))
    (if fate-roadmap-panel-mode
        (let ((source (current-buffer)))
          (add-hook 'after-change-functions #'fate/roadmap--changed nil t)
          (with-current-buffer (get-buffer-create panel)
            (fate-roadmap-view-mode)
            (setq fate-roadmap--source source)
            (display-buffer (current-buffer)
                            '((display-buffer-reuse-window display-buffer-in-direction)
                              (direction . right))))
          (fate/roadmap--refresh source))
      ;; The major mode keeps the hook for its summaries.
      (unless (derived-mode-p 'fate-roadmap-mode)
        (remove-hook 'after-change-functions #'fate/roadmap--changed t)
        (when (timerp fate-roadmap--timer)
          (cancel-timer fate-roadmap--timer)))
      (when (get-buffer panel)
        (ignore-errors (delete-windows-on panel))
        (kill-buffer panel)))))

;;; The major mode of a roadmap file

(defun fate/roadmap--shown (window)
  "Open the panel of the roadmap that WINDOW has just come to show."
  ;; A capture shows the roadmap through an indirect buffer; not there.
  (unless (buffer-base-buffer)
    (remove-hook 'window-buffer-change-functions #'fate/roadmap--shown t)
    (let ((buffer (current-buffer)))
      ;; Not from inside redisplay, where this hook runs.
      (run-at-time 0 nil
                   (lambda ()
                     (when (and (window-live-p window)
                                (eq (window-buffer window) buffer))
                       (with-selected-window window
                         (fate-roadmap-panel-mode 1))))))))

;;;###autoload
(define-derived-mode fate-roadmap-mode org-mode "Roadmap"
  "Org mode for a roadmap file.
It brings the phases, the allowed values and the column view that every
roadmap shares, and opens the panel when the file is first shown.  It
keeps the property drawers folded and shows what they say after each
heading; \\[fate/roadmap-menu] sets the fields of an initiative.  A
file asks for it with \"mode: fate-roadmap\" in its local variables and
then needs no \"#+TODO:\" or \"#+COLUMNS:\" line; those it does have
still win.  \"#+PROPERTY: ASSIGNEE_ALL\" stays in the file: the people
are its own."
  (setq-local
   org-global-properties '(("HEALTH_ALL" . "Normal At-Risk Blocked")
                           ("EFFORT_ALL" . "1d 2d 3d 1w 2w 1m 2m 3m 4m 5m"))
   org-columns-default-format
   "%ITEM(Initiative) %10TODO(Phase) %EFFORT(Effort){:} %HEALTH(Health) %ASSIGNEE(DRI)"
   org-duration-format '(("d" . nil) ("h" . nil)))
  ;; Org has read its keywords already, and reads the phases from the
  ;; global value alone; read them again with ours in its place.
  (cl-letf (((default-value 'org-todo-keywords)
             '((sequence "BACKLOG(b)" "CONCEPT(c)" "DESIGN(s)" "IMPLEMENT(i)"
                         "REVIEW(r)" "BLOCK(l)" "|" "DONE(d)" "DROPPED(x@!)"))))
    (org-set-regexps-and-options))
  (org-set-font-lock-defaults)
  (font-lock-refresh-defaults)
  (font-lock-add-keywords
   nil '(("\\<BLOCKED\\>" 0 '(:foreground "red" :weight bold :box t) t)) t)
  (org-fold-hide-drawer-all)
  (with-demoted-errors "fate-roadmap: %S" (fate/roadmap--summarize))
  (add-hook 'after-change-functions #'fate/roadmap--changed nil t)
  (add-hook 'window-buffer-change-functions #'fate/roadmap--shown nil t)
  ;; That hook only sees a window come to show the buffer.  When the mode
  ;; starts in a buffer already on screen (a revert, `normal-mode'), look.
  (let ((buffer (current-buffer)))
    (run-at-time 0 nil
                 (lambda ()
                   (when-let* (((buffer-live-p buffer))
                               (window (get-buffer-window buffer)))
                     (with-current-buffer buffer
                       (unless fate-roadmap-panel-mode
                         (fate/roadmap--shown window))))))))

(keymap-set fate-roadmap-mode-map "C-c C-e" #'fate/roadmap-menu)

;;; The menu of an initiative

(defun fate/roadmap--find-target ()
  "Marker at the initiative on this panel row or around point."
  (if-let* ((source fate-roadmap--source))
      (let ((pos (or (get-text-property (point) 'fate-roadmap-pos)
                     (user-error "No initiative here"))))
        (with-current-buffer source (copy-marker pos)))
    (copy-marker (or (fate/roadmap--initiative)
                     (user-error "Not in an initiative")))))

(defun fate/roadmap--ensure-target ()
  "Outside the menu, make the initiative at point the one to change."
  (unless transient-current-command
    (setq fate-roadmap--target (fate/roadmap--find-target))))

(defun fate/roadmap--edited ()
  "Tidy up after a change to the initiative of the menu."
  (with-current-buffer (marker-buffer fate-roadmap--target)
    (org-with-point-at fate-roadmap--target
      (org-fold-hide-drawer-all (point) (save-excursion (org-end-of-subtree t))))
    (fate/roadmap--idle (current-buffer))))

(defun fate/roadmap--set (property prompt)
  "Read a value for PROPERTY of the initiative with PROMPT and set it.
The values that the outline allows complete; an empty one clears."
  (fate/roadmap--ensure-target)
  (org-with-point-at fate-roadmap--target
    (let ((value (completing-read (format "%s (empty to clear): " prompt)
                                  (org-property-get-allowed-values nil property))))
      (if (string-empty-p value)
          (org-entry-delete nil property)
        (org-entry-put nil property value))))
  (fate/roadmap--edited))

(defun fate/roadmap-set-owner ()
  "Set who is directly responsible for the initiative."
  (interactive)
  (fate/roadmap--set "ASSIGNEE" "DRI"))

(defun fate/roadmap-set-effort ()
  "Set the total effort of the initiative."
  (interactive)
  (fate/roadmap--set "EFFORT" "Effort"))

(defun fate/roadmap-set-health ()
  "Set the health of the initiative."
  (interactive)
  (fate/roadmap--set "HEALTH" "Health"))

(defun fate/roadmap-set-phase ()
  "Move the initiative to another phase."
  (interactive)
  (fate/roadmap--ensure-target)
  (org-with-point-at fate-roadmap--target
    (org-todo (completing-read "Phase: " org-todo-keywords-1 nil t)))
  (fate/roadmap--edited))

(defun fate/roadmap-set-start ()
  "Set when work on the initiative starts."
  (interactive)
  (fate/roadmap--ensure-target)
  (org-with-point-at fate-roadmap--target
    (org-schedule nil (org-read-date nil nil nil "Start")))
  (fate/roadmap--edited))

(defun fate/roadmap-set-deadline ()
  "Set when the initiative should be done."
  (interactive)
  (fate/roadmap--ensure-target)
  (org-with-point-at fate-roadmap--target
    (org-deadline nil (org-read-date nil nil nil "Deadline")))
  (fate/roadmap--edited))

(defun fate/roadmap-set-member ()
  "Put someone on the team of the initiative, with their effort.
For someone already on it, change the effort; an empty one takes them off."
  (interactive)
  (fate/roadmap--ensure-target)
  (org-with-point-at fate-roadmap--target
    (let* ((team (fate/roadmap--team))
           (who (completing-read
                 "Team member: "
                 (seq-uniq (append (mapcar #'car team)
                                   (org-property-get-allowed-values nil "ASSIGNEE")))))
           (effort (completing-read
                    (format "Effort of %s (empty to take off the team): " who)
                    (org-property-get-allowed-values nil "EFFORT")
                    nil nil nil nil (alist-get who team nil nil #'equal))))
      (setf (alist-get who team nil t #'equal)
            (and (not (string-empty-p effort)) effort))
      (if team
          (org-entry-put nil "TEAM"
                         (mapconcat (pcase-lambda (`(,name . ,share))
                                      (string-trim (concat name " " share)))
                                    team ", "))
        (org-entry-delete nil "TEAM"))))
  (fate/roadmap--edited))

(defun fate/roadmap-show-panel ()
  "Show the panel of this roadmap, again if it was closed."
  (interactive)
  (with-current-buffer (if (derived-mode-p 'fate-roadmap-view-mode)
                           fate-roadmap--source
                         (current-buffer))
    (fate-roadmap-panel-mode 1)))

(defun fate/roadmap-update-here ()
  "File a dated line under the initiative."
  (interactive)
  (fate/roadmap--ensure-target)
  (let ((fate-roadmap--capture-at fate-roadmap--target)
        (org-capture-entry fate-roadmap-capture-template))
    (org-capture)))

(defun fate/roadmap--field (label value)
  "The menu line of the field LABEL, now VALUE or nil."
  (format "%-8s  %s" label
          (if value
              (propertize value 'face 'transient-value)
            (propertize "–" 'face 'transient-inactive-value))))

(defun fate/roadmap--field-of (label property)
  "The menu line of the field LABEL, kept in PROPERTY of the initiative."
  (fate/roadmap--field
   label (org-with-point-at fate-roadmap--target
           (when-let* ((value (fate/roadmap--prop property)))
             (string-trim value "<" ">")))))

;;;###autoload (autoload 'fate/roadmap-menu "fate-roadmap" nil t)
(transient-define-prefix fate/roadmap-menu ()
  "Set the fields of the initiative at point or on this panel row."
  [:description
   (lambda ()
     (org-with-point-at fate-roadmap--target
       (propertize (substring-no-properties (org-get-heading t t t t))
                   'face 'transient-heading)))
   ["Status"
    ("p" fate/roadmap-set-phase
     :description (lambda () (fate/roadmap--field-of "Phase" "TODO")))
    ("h" fate/roadmap-set-health :transient t
     :description (lambda () (fate/roadmap--field-of "Health" "HEALTH")))]
   ["People"
    ("o" fate/roadmap-set-owner :transient t
     :description (lambda () (fate/roadmap--field-of "DRI" "ASSIGNEE")))
    ("e" fate/roadmap-set-effort :transient t
     :description (lambda () (fate/roadmap--field-of "Effort" "EFFORT")))
    ("t" fate/roadmap-set-member :transient t
     :description (lambda () (fate/roadmap--field-of "Team" "TEAM")))]
   ["Schedule"
    ("s" fate/roadmap-set-start :transient t
     :description (lambda () (fate/roadmap--field-of "Start" "SCHEDULED")))
    ("d" fate/roadmap-set-deadline :transient t
     :description (lambda () (fate/roadmap--field-of "Deadline" "DEADLINE")))]]
  [:class transient-row
   ("u" "Write an update" fate/roadmap-update-here)
   ("v" "View panel" fate/roadmap-show-panel)
   ("q" "Done" transient-quit-one)]
  (interactive)
  (setq fate-roadmap--target (fate/roadmap--find-target))
  (transient-setup 'fate/roadmap-menu))

;;; Filing an update

(defun fate/roadmap--outline ()
  "The roadmap buffer that a command called here is about."
  (cond (fate-roadmap--source)
        ((or fate-roadmap-panel-mode (derived-mode-p 'fate-roadmap-mode))
         (current-buffer))
        (fate-roadmap-file (find-file-noselect fate-roadmap-file))
        (t (user-error "Set `fate-roadmap-file', or call this from a roadmap"))))

;;;###autoload
(defun fate/roadmap-capture-target ()
  "Go to an unfinished initiative read from the minibuffer.
In a panel the default is the initiative at point; from the menu it is
the menu's initiative, unasked.  A target function for `org-capture',
which then puts its text at the end of the entry."
  (if-let* ((marker fate-roadmap--capture-at))
      (progn (set-buffer (marker-buffer marker))
             (widen)
             (goto-char marker))
    (fate/roadmap--ask-target)))

(defun fate/roadmap--ask-target ()
  "Go to an unfinished initiative read from the minibuffer."
  (let* ((here (get-text-property (point) 'fate-roadmap-pos))
         (outline (fate/roadmap--outline))
         (items (seq-remove (lambda (item) (eq (plist-get item :state) 'done))
                            (plist-get (fate/roadmap-read outline) :items)))
         (titles (mapcar (lambda (item) (plist-get item :title)) items))
         (default (and here (plist-get (seq-find (lambda (item)
                                                   (eql (plist-get item :pos) here))
                                                 items)
                                       :title)))
         (title (completing-read
                 (format-prompt "Update on" default)
                 ;; Keep the panel's order: most pressing first.
                 (completion-table-with-metadata
                  titles '((display-sort-function . identity)))
                 nil t nil nil default)))
    (set-buffer outline)
    (widen)
    (goto-char (plist-get (seq-find (lambda (item) (equal (plist-get item :title) title))
                                    items)
                          :pos))))

;;;###autoload
(defun fate/roadmap-update ()
  "File a dated line under an initiative picked by name."
  (interactive)
  (let ((org-capture-entry fate-roadmap-capture-template))
    (org-capture)))

(provide 'fate-roadmap)
;;; fate-roadmap.el ends here
