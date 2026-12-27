;;; fate-calendar.el --- Calendar with China/Japan public holidays -*- lexical-binding: t -*-

;;; Commentary:
;; Pull China and Japan public holidays from Google's public holiday
;; calendars, and China's 调休 make-up working days (上班) from
;; NateScarlet/holiday-cn, as iCal feeds.  Cache them under
;; `fate-cache-directory', list them with the other holidays (`h' / `a'
;; in the calendar), and mark them in the calendar with a per-feed face.
;; Observances are skipped.

;;; Code:

(require 'cl-lib)
(require 'time-date)
;; calendar, holidays and icalendar-parser load lazily (see `use-package
;; calendar' and `fate-calendar--feed'); the macros are compile-time only.
(eval-when-compile
  (require 'icalendar-parser)           ; the macros check its types while expanding
  (require 'icalendar-macs))

(use-package plz :defer t)
(declare-function plz "plz")
(declare-function plz-error-curl-error "plz" t t)
(declare-function plz-error-message "plz" t t)
(declare-function plz-error-response "plz" t t)
(declare-function plz-response-status "plz" t t)
(declare-function calendar-cursor-to-nearest-date "cal-move")
(declare-function calendar-cursor-to-visible-date "cal-move")
(declare-function calendar-date-string "calendar")
(declare-function calendar-get-buffer "calendar")
(declare-function calendar-get-month-range "calendar")
(declare-function calendar-goto-today "cal-move")
(declare-function calendar-gregorian-from-absolute "calendar")
(declare-function calendar-month-name "calendar")
(declare-function calendar-redraw "calendar")
(declare-function calendar-goto-info-node "calendar")
(declare-function calendar-other-month "calendar")
(declare-function calendar-scroll-left "cal-move")
(declare-function calendar-scroll-right "cal-move")
(declare-function holiday-filter-visible-calendar "holidays")
(declare-function icalendar-parse "icalendar-parser")
(declare-function icalendar-ast-node-children-of "icalendar-ast")
(declare-function icalendar-ast-node-first-child-of "icalendar-ast")
(declare-function icalendar-ast-node-p "icalendar-ast")
(declare-function icalendar-ast-node-type "icalendar-ast")
(declare-function fate/panel-background "fate-ui")
(defvar fate-cache-directory)
(defvar calendar-holidays)
(defvar org-date-ovl)

(defface fate-calendar-cn-holiday
  '((t :inherit error :weight bold))
  "Face for China public holidays in the calendar."
  :group 'calendar-faces)

(defface fate-calendar-cn-workday
  '((t :inherit shadow :weight bold :box (:line-width -1)))
  "Face for China 调休 make-up working days in the calendar."
  :group 'calendar-faces)

(defface fate-calendar-jp-holiday
  '((t :inherit success :weight bold))
  "Face for Japan public holidays in the calendar."
  :group 'calendar-faces)

(defface fate-calendar-shared-holiday
  '((t :inherit fate-calendar-cn-holiday :underline t))
  "Face for days that are public holidays in both China and Japan."
  :group 'calendar-faces)

(defconst fate-calendar-feeds
  '((cn-holiday "CN" "https://calendar.google.com/calendar/ical/zh_cn.china%23holiday%40group.v.calendar.google.com/public/basic.ics"
                fate-calendar-cn-holiday (description . "公众假期"))
    (jp-holiday "JP" "https://calendar.google.com/calendar/ical/ja.japanese%23holiday%40group.v.calendar.google.com/public/basic.ics"
                fate-calendar-jp-holiday (description . "祝日"))
    (cn-workday "CN" "https://cdn.jsdelivr.net/gh/NateScarlet/holiday-cn@master/holiday-cn.ics"
                fate-calendar-cn-workday (summary . "上班")))
  "Feeds as (NAME LABEL URL FACE (PROPERTY . PREFIX)).
Only events whose PROPERTY (`summary' or `description') starts with
PREFIX are kept.  The Google URLs' locale prefix (zh_cn., ja.) sets the
language of the names, and with it how public holidays are tagged.")

(defvar fate-calendar--holidays nil
  "Alist of (NAME . ((DATE TEXT) ...)) parsed from the cached feeds.")

(defvar fate-calendar-hidden-countries nil
  "Labels (see `fate-calendar-feeds') whose entries are neither marked nor listed.")

(defun fate-calendar--shown ()
  "Entries of `fate-calendar--holidays' whose country is not hidden."
  (seq-remove (lambda (e)
                (member (nth 1 (assq (car e) fate-calendar-feeds))
                        fate-calendar-hidden-countries))
              fate-calendar--holidays))

(defun fate-calendar--cache-file (name)
  (expand-file-name (format "holidays-%s.ics" name) fate-cache-directory))

(defun fate-calendar--parse (file label filter)
  "Return the events in iCal FILE matching FILTER as ((M D Y) TEXT) entries.
An event spanning several days yields one entry per day."
  (when-let* ((cal (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8))
                       (insert-file-contents file))
                     (icalendar-parse))))
    (icalendar-with-component cal ((icalendar-vevent :all events))
      (let (res)
        (dolist (ev events res)
          (icalendar-with-component ev
              ((icalendar-dtstart :value start :value-type type)
               (icalendar-dtend :value end)
               (icalendar-summary :value summary)
               (icalendar-description :value desc))
            (when (and (eq type 'icalendar-date)
                       (string-prefix-p (cdr filter)
                                        (or (if (eq (car filter) 'summary) summary desc) "")))
              ;; DTEND is exclusive.
              (let ((a (calendar-absolute-from-gregorian start)))
                (dotimes (i (if end (- (calendar-absolute-from-gregorian end) a) 1))
                  (push (list (calendar-gregorian-from-absolute (+ a i))
                              (format "[%s] %s" label summary))
                        res))))))))))

(defun fate-calendar--feed (feed)
  "Entries of FEED from its cached .ics.
Parsing is slow (~0.2s per feed), so the result is kept in a .eld file
next to the .ics and reused until the .ics is re-downloaded or FEED changes."
  (pcase-let* ((`(,name ,label ,_ ,_ ,filter) feed)
               (ics (fate-calendar--cache-file name))
               (eld (concat (file-name-sans-extension ics) ".eld"))
               (coding-system-for-read 'utf-8)
               (coding-system-for-write 'utf-8))
    (cond
     ((not (file-exists-p ics)) nil)
     ((and (file-newer-than-file-p eld ics)
           (let ((cached (with-temp-buffer
                           (insert-file-contents eld)
                           (ignore-errors (read (current-buffer))))))
             (and (equal (car cached) feed) (cdr cached)))))
     (t (require 'icalendar-parser)
        (let ((entries (fate-calendar--parse ics label filter)))
          (with-temp-file eld
            (let ((print-length nil) (print-level nil))
              (prin1 (cons feed entries) (current-buffer))))
          entries)))))

(defun fate-calendar--load ()
  "Load every cached feed and redraw the calendar if it is open."
  (setq fate-calendar--holidays
        (mapcar (lambda (feed) (cons (car feed) (fate-calendar--feed feed)))
                fate-calendar-feeds))
  (when-let* ((buf (get-buffer calendar-buffer)))
    (with-current-buffer buf (calendar-redraw))))

(defun fate-calendar-update-holidays (&optional force)
  "Download holiday feeds older than 30 days (all of them with FORCE)."
  (interactive (list t))
  (require 'plz)
  (pcase-dolist (`(,name ,_ ,url . ,_) fate-calendar-feeds)
    (let ((file (fate-calendar--cache-file name)))
      (when (or force
                (not (file-exists-p file))
                (time-less-p (file-attribute-modification-time (file-attributes file))
                             (time-subtract nil (days-to-time 30))))
        (plz 'get url
          :as 'file
          :then (lambda (tmp)
                  (rename-file tmp file t)
                  (fate-calendar--load))
          :else (lambda (err)
                  (message "Holiday feed %s failed: %s" name
                           (or (plz-error-message err)
                               (plz-error-curl-error err)
                               (plz-response-status (plz-error-response err))))))))))

(defun fate-calendar-holiday-list ()
  "Feed entries visible in the calendar, for `calendar-holidays'."
  (holiday-filter-visible-calendar
   (apply #'append (mapcar #'cdr (fate-calendar--shown)))))

(defun fate-calendar-mark-holidays (&rest _)
  "Re-mark feed entries with their feed's face over the generic one.
Runs after `calendar-mark-holidays', i.e. on every redraw and on \\`x'."
  (with-current-buffer (calendar-get-buffer)
    (let ((days (make-hash-table :test #'equal)))
      (pcase-dolist (`(,name . ,hs) (fate-calendar--shown))
        (let ((face (nth 3 (assq name fate-calendar-feeds))))
          (dolist (h (holiday-filter-visible-calendar hs))
            (cl-pushnew face (gethash (car h) days)))))
      (maphash
       (lambda (date faces)
         (save-excursion
           (calendar-cursor-to-visible-date date)
           (let ((ov (make-overlay (1- (point)) (1+ (point)))))
             ;; Beat the `holiday' overlay `calendar-mark-holidays' left here.
             (overlay-put ov 'priority 10)
             ;; Delete it once a redraw erases the buffer under it.
             (overlay-put ov 'evaporate t)
             (overlay-put ov 'face
                          (cond ((memq 'fate-calendar-cn-workday faces)
                                 'fate-calendar-cn-workday)
                                ((cdr faces) 'fate-calendar-shared-holiday)
                                (t (car faces)))))))
       days))))

(defun fate-calendar-toggle-country (label)
  "Show or hide the holidays of country LABEL, then redraw the calendar."
  (setq fate-calendar-hidden-countries
        (if (member label fate-calendar-hidden-countries)
            (delete label fate-calendar-hidden-countries)
          (cons label fate-calendar-hidden-countries)))
  ;; US holidays are Emacs's built-in `holiday-general-holidays'.
  (when (equal label "US")
    (setq calendar-holidays
          (if (member label fate-calendar-hidden-countries)
              (seq-difference calendar-holidays holiday-general-holidays)
            (append holiday-general-holidays calendar-holidays))))
  (with-current-buffer (calendar-get-buffer) (calendar-redraw)))

;; The bar at the top says which months these are, what the colors of days
;; mean and what one can do; the mode line is that of any other buffer.

(defun fate-calendar--button (text command help &optional face)
  "Return TEXT, in FACE, that calls COMMAND when clicked in the header line."
  (propertize text 'face face 'help-echo (concat "mouse-1: " help)
              'mouse-face 'mode-line-highlight
              'local-map (let ((map (make-sparse-keymap)))
                           (define-key map [header-line mouse-1]
                                       (lambda (event)
                                         (interactive "e")
                                         (with-selected-window (posn-window (event-start event))
                                           (call-interactively command))))
                           map)))

(defun fate-calendar--legend ()
  "Return the names of the countries, each as its holidays are marked."
  (concat
   (mapconcat (pcase-lambda (`(,label ,name ,face))
                (let ((hidden (member label fate-calendar-hidden-countries)))
                  (fate-calendar--button
                   name (lambda () (interactive) (fate-calendar-toggle-country label))
                   (format "%s the holidays of %s" (if hidden "show" "hide") name)
                   (if hidden '(:inherit shadow :strike-through t) face))))
              '(("CN" "China" fate-calendar-cn-holiday)
                ("JP" "Japan" fate-calendar-jp-holiday)
                ("US" "US" holiday))
              "  ")
   (unless (member "CN" fate-calendar-hidden-countries)
     (concat "  " (propertize "□ 上班" 'face '(:inherit fate-calendar-cn-workday :box nil)
                              'help-echo "A working day in China to make up for a holiday")))))

(defun fate-calendar--bar ()
  "Return what the bar at the top of the calendar says."
  (pcase-let* ((`(,m1 ,y1 ,m2 ,y2) (calendar-get-month-range))
               (date (save-excursion (ignore-errors (calendar-cursor-to-nearest-date))))
               (months (concat (calendar-month-name m1 t)
                               (unless (= y1 y2) (format " %d" y1))
                               (format " – %s %d" (calendar-month-name m2 t) y2)))
               (keys (concat (fate-calendar--button ". today" #'calendar-goto-today
                                                    "go to today" 'shadow)
                             "  "
                             (fate-calendar--button "o other" #'calendar-other-month
                                                    "choose another month" 'shadow)
                             "  "
                             (fate-calendar--button "? info" #'calendar-goto-info-node
                                                    "read about the calendar" 'shadow)
                             " "))
               (left (concat " " (fate-calendar--button "‹" #'calendar-scroll-right
                                                        "previous month" 'shadow)
                             " " (propertize months 'face 'bold) " "
                             (fate-calendar--button "›" #'calendar-scroll-left
                                                    "next month" 'shadow)
                             (when date
                               (concat (propertize " · " 'face 'shadow)
                                       (calendar-date-string date t)))
                             "    " (fate-calendar--legend))))
    (if (> (+ (string-width left) (string-width keys) 2) (window-width))
        left
      (concat left
              (propertize " " 'display `(space :align-to (- right ,(string-width keys))))
              keys))))

(defun fate-calendar--title (title)
  "Have TITLE at the top of the window of a list, not between dashes below it."
  (setq header-line-format
        (concat " " (propertize (string-replace "%" "%%" (string-remove-suffix "%-" title))
                                'face 'bold)))
  (fate/panel-background))

(defun fate-calendar--color-list (&rest _)
  "Have the holidays stand out from their dates, in the color of their country."
  (when-let* ((buffer (get-buffer holiday-buffer)))
    (with-current-buffer buffer
      (remove-overlays)
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^\\([^:\n]+:\\) \\(\\[\\([A-Z]+\\)\\]\\)?" nil t)
          (overlay-put (make-overlay (match-beginning 1) (match-end 1)) 'face 'shadow)
          (when-let* ((label (match-string 3))
                      (feed (seq-find (lambda (feed) (equal (nth 1 feed) label))
                                      fate-calendar-feeds)))
            (overlay-put (make-overlay (match-beginning 2) (match-end 2))
                         'face (nth 3 feed))))))))

(defun fate-calendar--toggle-description (label name)
  (format "%s %s" (if (member label fate-calendar-hidden-countries) "[ ]" "[x]") name))

(use-package calendar
  :ensure nil
  ;; A lambda in :hook doesn't imply deferral.
  :defer t
  :custom
  (calendar-mark-holidays-flag t)
  ;; `fate-calendar--bar' has what was there.
  (calendar-mode-line-format nil)
  ;; nano-calendar look: month name on a full-width bar.
  (calendar-month-header
   '(let* ((s (format "%s %d" (calendar-month-name month) year))
           (pad (- 20 (length s))))
      (propertize (concat (make-string (/ pad 2) ?\s) s
                          (make-string (- pad (/ pad 2)) ?\s))
                  'font-lock-face 'calendar-month-header)))
  :custom-face
  (calendar-month-header ((t :inherit (bold highlight))))
  (calendar-weekday-header ((t :inherit default :underline t)))
  (calendar-weekend-header ((t :inherit shadow :underline t)))
  (calendar-today ((t :inverse-video t :weight bold)))
  :hook
  (calendar-today-visible . calendar-mark-today)
  ;; `calendar-mode' runs before the window is fitted, so the fit sees this.
  (calendar-mode . (lambda ()
                     (setq header-line-format '(:eval (fate-calendar--bar)))
                     ;; A line across three months says nothing.
                     (setq-local global-hl-line-mode nil)
                     (text-scale-set 1.1)
                     (setq-local line-spacing 0.1)))
  :config
  (require 'holidays)
  (advice-add 'calendar-mark-holidays :after #'fate-calendar-mark-holidays)
  (advice-add 'calendar-list-holidays :after #'fate-calendar--color-list)
  (advice-add 'calendar-set-mode-line :before-until
              (lambda (title) (unless buffer-file-name (fate-calendar--title title) t)))
  ;; Only US (general) holidays from Emacs; the feeds cover CN/JP.  Drops
  ;; the religious, Chinese and solar groups (e.g. a duplicate 春节).
  (setq calendar-holidays
        (append holiday-general-holidays '((fate-calendar-holiday-list))))
  (fate-calendar--load)
  (fate-calendar-update-holidays))

;; The day one picks for Org shows over what else the day is.
(with-eval-after-load 'org
  (overlay-put org-date-ovl 'priority 20))

(use-package casual-calendar
  :ensure nil
  ;; `calendar-mode-map' must exist for :bind.
  :after calendar
  :bind (:map calendar-mode-map ("C-o" . casual-calendar))
  :config
  (transient-append-suffix 'casual-calendar-tmenu "u"
    '("C" (lambda () (interactive) (fate-calendar-toggle-country "CN"))
      :description (lambda () (fate-calendar--toggle-description "CN" "China"))
      :transient t))
  (transient-append-suffix 'casual-calendar-tmenu "C"
    '("J" (lambda () (interactive) (fate-calendar-toggle-country "JP"))
      :description (lambda () (fate-calendar--toggle-description "JP" "Japan"))
      :transient t))
  (transient-append-suffix 'casual-calendar-tmenu "J"
    '("U" (lambda () (interactive) (fate-calendar-toggle-country "US"))
      :description (lambda () (fate-calendar--toggle-description "US" "US"))
      :transient t)))

(provide 'fate-calendar)
;;; fate-calendar.el ends here
