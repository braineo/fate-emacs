;;; fate-todos.el --- TODOs in magit-status without lag -*- lexical-binding: t; -*-

;;; Commentary:

;; `fate-todos-mode' adds magit-todos' TODO sections to `magit-status',
;; with its layout, hl-todo colours and keys, but without its lag.
;;
;; - "TODOs (N)": keyword -> file -> "KEYWORD: description", grouped
;;   above 20 items, collapsed by magit-todos' rules (10 / 5 / 2 items
;;   by depth).  Each level is only inserted when expanded, and at most
;;   `fate-todos-section-limit' file groups or items per level; "… N
;;   more" opens the full list there.
;; - "TODOs (branched from master)": TODOs on lines added since the
;;   merge-base with the base ref (`git diff -U0' of the working tree,
;;   renames followed, so commits, staged and unstaged edits count) and
;;   in untracked files (`fate-todos-branch-include-untracked').
;;   Shown when not on the base ref (`fate-todos-branch-list').
;; - RET on a TODO visits it at the keyword, found again if the file
;;   changed since the scan; SPC peeks in another window.  RET on a
;;   keyword, file, "… more" or branch heading opens the full list.
;; - b hides / shows the branch section, B picks another base ref
;;   (per repo).  j T jumps to TODOs, j l opens the full list.
;; - The full list (`fate/todos-list') is a grep-mode buffer grouped
;;   like the section, TODOs new on the branch marked "+", TAB folds a
;;   keyword, g rescans.
;; - `fate/todos-consult' picks a TODO in the minibuffer from the same
;;   results, grouped by keyword, with preview; narrow by a keyword's
;;   letter or "+" for those new on the branch.
;;
;; Why magit-todos lags (emacs.git, 2,891 TODOs: ~2.2 s blocked per
;; refresh, ~49 s at 13k): its sentinel makes a magit section of every
;; TODO, each with 3 buffer markers and a visibility-cache `assoc', so
;; inserting them is O(N^2).  It also runs rg on a pty (it binds
;; `process-connection-type' to `pipe', which is non-nil), slower, and
;; coloured when TERM has colours, which then parses to zero TODOs.
;;
;; Here a refresh costs a few ms whatever the count:
;; - rg runs on a pipe, its output is parsed as it arrives, chunk by
;;   chunk in the process filter, never all at once;
;; - a refresh draws from the last results and never kills a running
;;   scan; it rescans once after;
;; - an order-independent fingerprint of rg's lines tells when nothing
;;   changed: then nothing is regrouped or redrawn.  Grouping happens
;;   on first expand or list, not per scan;
;; - the full list is plain text, redrawn only when shown, and outside
;;   the scan's sentinel.

;;; Code:

(require 'cl-lib)
(require 'magit)
(require 'grep)
(require 'hl-todo nil t)
(require 'outline)

(defgroup fate-todos nil
  "Lag-free TODO section for magit-status."
  :group 'magit)

(defcustom fate-todos-keywords nil
  "Keywords to list (each an Emacs/PCRE-compatible regexp fragment).
When nil, use the keys of `hl-todo-keyword-faces' if available,
minus `fate-todos-ignored-keywords'."
  :type '(repeat string))

(defcustom fate-todos-ignored-keywords '("NOTE" "DONE")
  "Keywords not listed."
  :type '(repeat string))

(defcustom fate-todos-section-limit 100
  "Maximum file groups inserted under one keyword group, and maximum
items inserted under one file group (or in the flat list).  The rest
is reachable through a \"… N more\" line that opens the full list.
nil means no limit (exactly like magit-todos, but expanding a keyword
with many files then costs more)."
  :type '(choice (const :tag "No limit" nil) natnum))

(defcustom fate-todos-max-items 10
  "Collapse a section with more items than this.
Like `magit-todos-max-items': the threshold is halved per group depth."
  :type 'natnum)

(defcustom fate-todos-auto-group-items 20
  "Group items by keyword, then file, when there are more than this.
Like `magit-todos-auto-group-items'."
  :type 'natnum)

(defcustom fate-todos-branch-list 'branch
  "When to show TODOs added since the merge-base with the base ref.
`branch': only when the current branch is not the base ref (like
magit-todos).  t: always (on the base branch itself this shows
uncommitted TODOs).  nil: never.  Toggle per repo with \"b\"."
  :type '(choice (const :tag "When not on the base branch" branch)
                 (const :tag "Always" t)
                 (const :tag "Never" nil)))

(defcustom fate-todos-branch-include-untracked t
  "Whether TODOs in untracked (not ignored) files count as added.
magit-todos does not count them, as `git diff' does not show
untracked files; but a TODO in a file you created on this branch and
have not staged yet is new all the same."
  :type 'boolean)

(defcustom fate-todos-branch-ref nil
  "Ref whose merge-base defines \"branch\" TODOs.  nil: `magit-main-branch'.
Override per repo with \"B\" on a TODOs section."
  :type '(choice (const nil) string))

(defcustom fate-todos-rg-extra-args '("--max-columns=300" "--max-columns-preview")
  "Extra arguments for rg."
  :type '(repeat string))

(defvar fate-todos-after-scan-functions nil
  "Abnormal hook run with the repo toplevel after each scan is applied.")

;;;; State

(cl-defstruct (fate/todos--state (:constructor fate/todos--state-create))
  ;; An item is (FILE LINE KEYWORD SUFFIX DESCRIPTION ORG-STARS TEXT).
  (items nil)      ; hash KEYWORD -> list of items
  (count 0)
  (groups nil)     ; ((KEYWORD COUNT (FILE . ITEMS)...)...) sorted like magit-todos
  (branch nil)     ; list of items on lines added since merge-base
  (branch-groups nil)
  (scanned nil)    ; non-nil once a scan completed
  proc diff-proc   ; running processes
  stale            ; a refresh happened while scanning
  pending          ; accumulator during a scan: (HASH . COUNT)
  (pending-sum 0)  ; order-independent fingerprint of this scan's rg lines
  (sum nil)        ; fingerprint of the applied results
  (branch-sum nil) ; fingerprint of the applied branch set
  leftover         ; partial line from the filter
  added            ; hash FILE -> hash LINE -> t (or t: whole file), from git diff
  untracked untracked-proc  ; untracked files, and the process listing them
  (branch-mode 'default) ; per-repo override of `fate-todos-branch-list'
  base-ref         ; per-repo override of `fate-todos-branch-ref'
  base-name        ; base ref name used by the applied scan, for headings
  main-branch      ; cached `magit-main-branch'
  consult          ; (GROUPS KEYS CANDIDATES BLAMES) of `fate/todos-consult'
  buffers)         ; status buffers to update

(defvar fate-todos--states (make-hash-table :test #'equal))
(defvar-local fate-todos--list-root nil)
(defvar-local fate-todos--list-stale nil)

(defun fate/todos--state (root)
  (or (gethash root fate-todos--states)
      (puthash root (fate/todos--state-create) fate-todos--states)))

;;;; Regexps

(defun fate/todos--keywords ()
  (cl-set-difference
   (or fate-todos-keywords
       (and (boundp 'hl-todo-keyword-faces) (mapcar #'car hl-todo-keyword-faces))
       '("TODO" "FIXME" "HACK" "XXX+" "KLUDGE"))
   fate-todos-ignored-keywords :test #'equal))

(defun fate/todos--pcre (kws)
  ;; KEYWORD optionally followed by (who) or [who], then ":"; or an Org heading.
  (let ((alt (string-join kws "|")))
    (format "(?:^|\\s)(?:%s)(?:[(\\[][^)\\]]+[)\\]])?:|^\\*+\\s+(?:%s)\\s" alt alt)))

(defun fate/todos--elisp-re (kws)
  ;; Groups: 1 org stars, 2 org keyword, 3 org description;
  ;; 4 keyword, 5 suffix incl. colon, 6 description.
  (let ((alt (concat "\\(?:" (mapconcat #'identity kws "\\|") "\\)")))
    (concat "^\\(?1:\\*+\\)[[:blank:]]+\\(?2:" alt "\\)[[:blank:]]+\\(?3:.*\\)"
            "\\|\\(?:^\\|[[:blank:]]\\)\\(?4:" alt "\\)"
            "\\(?5:\\(?:[[(][^])]+[])]\\)?:\\)[[:blank:]]*\\(?6:.*\\)")))

;;;; Scanning

(defun fate/todos--parse-line (line re acc)
  "Parse one rg --null line into ACC (HASH . COUNT)."
  (let ((nul (string-search "\0" line)))
    (when nul
      (let* ((file (substring line (if (string-prefix-p "./" line) 2 0) nul))
             (colon (string-search ":" line nul))
             (lnum (and colon (string-to-number (substring line (1+ nul) colon))))
             (text (and colon (substring line (1+ colon)))))
        (when (and lnum (let ((case-fold-search nil)) (string-match re text)))
          (let* ((org (match-string 1 text))
                 (kw (if org (match-string 2 text) (match-string 4 text))))
            (puthash kw (cons (list file lnum kw (match-string 5 text)
                                    (string-trim-right (match-string (if org 3 6) text))
                                    org (string-trim text))
                              (gethash kw (car acc)))
                     (car acc))
            (setcdr acc (1+ (cdr acc)))))))))

(defsubst fate/todos--add-sum (st line)
  ;; Sum of line hashes: independent of rg's (multi-threaded) output order.
  (setf (fate/todos--state-pending-sum st)
        (logand (+ (fate/todos--state-pending-sum st) (sxhash-equal line))
                most-positive-fixnum)))

(defun fate/todos--filter (st re)
  (lambda (_proc chunk)
    (let* ((s (if (fate/todos--state-leftover st)
                  (concat (fate/todos--state-leftover st) chunk)
                chunk))
           (start 0) nl
           (acc (fate/todos--state-pending st)))
      (while (setq nl (string-search "\n" s start))
        (let ((line (substring s start nl)))
          (fate/todos--add-sum st line)
          (fate/todos--parse-line line re acc))
        (setq start (1+ nl)))
      (setf (fate/todos--state-leftover st)
            (and (< start (length s)) (substring s start))))))

(defun fate/todos--busy-p (st)
  (or (fate/todos--state-proc st) (fate/todos--state-diff-proc st)
      (fate/todos--state-untracked-proc st)))

(defun fate/todos--parse-diff (out)
  "Return hash FILE -> hash of added LINE numbers from `git diff -U0' OUT."
  (let ((files (make-hash-table :test #'equal)) cur)
    (with-temp-buffer
      (insert out)
      (goto-char (point-min))
      ;; The command forces a/ b/ prefixes and unquoted paths, so this
      ;; works whatever diff.noprefix / mnemonicPrefix / core.quotePath say.
      (while (re-search-forward "^\\(?:\\(?4:diff --git \\)\\|+++ \\(?:b/\\(?1:.*\\)\\|/dev/null\\)\\|@@ -[0-9,]+ \\+\\(?2:[0-9]+\\)\\(?:,\\(?3:[0-9]+\\)\\)? @@\\)" nil t)
        (cond
         ((match-beginning 4) (setq cur nil))          ; new file section
         ((string-prefix-p "+++" (match-string 0))     ; target path (or deleted)
          (setq cur (and (match-beginning 1)
                         (puthash (match-string 1) (make-hash-table) files))))
         (cur
            (let ((b (string-to-number (match-string 2)))
                  (n (if (match-beginning 3) (string-to-number (match-string 3)) 1)))
              (dotimes (i n) (puthash (+ b i) t cur)))))))
    files))

(defun fate/todos--branch-base (st)
  "Return the base ref for branch TODOs, or nil when not shown.
Runs in every refresh, so no git call but the (refresh-cached) current
branch: the merge-base is left to `git diff --merge-base'."
  (let ((mode (if (eq (fate/todos--state-branch-mode st) 'default)
                  fate-todos-branch-list
                (fate/todos--state-branch-mode st)))
        (ref (or (fate/todos--state-base-ref st) fate-todos-branch-ref
                 ;; shortcut: cached until the diff against it fails, so a
                 ;; main branch created later is not picked up before then.
                 (with-memoization (fate/todos--state-main-branch st)
                   (magit-main-branch)))))
    (when (and mode ref
               (or (eq mode t) (not (equal ref (magit-get-current-branch)))))
      ref)))

(defun fate/todos--start-scan (root st)
  (let* ((default-directory root)
         (kws (fate/todos--keywords))
         (re (fate/todos--elisp-re kws))
         (base (fate/todos--branch-base st)))
    (setf (fate/todos--state-pending st) (cons (make-hash-table :test #'equal) 0)
          (fate/todos--state-leftover st) nil
          (fate/todos--state-pending-sum st) 0
          (fate/todos--state-added st) nil
          (fate/todos--state-untracked st) nil
          (fate/todos--state-base-name st) base
          (fate/todos--state-stale st) nil)
    (when base
      (let ((buf (generate-new-buffer " *fate-todos-diff*")))
        (setf (fate/todos--state-diff-proc st)
              (make-process
               :name "fate-todos-diff" :buffer buf :noquery t :connection-type 'pipe
               :coding 'utf-8-unix
               :command (list "git" "-c" "core.quotePath=false" "--no-pager" "diff"
                              "--no-ext-diff" "--no-color" "--find-renames"
                              "--src-prefix=a/" "--dst-prefix=b/" "-U0"
                              "--merge-base" base)
               :sentinel (lambda (p _)
                           (unless (process-live-p p)
                             (when (buffer-live-p buf)
                               (if (zerop (process-exit-status p))
                                   (setf (fate/todos--state-added st)
                                         (fate/todos--parse-diff
                                          (with-current-buffer buf (buffer-string))))
                                 ;; No such ref or no merge-base: no branch section.
                                 (setf (fate/todos--state-base-name st) nil
                                       (fate/todos--state-main-branch st) nil))
                               (kill-buffer buf))
                             (setf (fate/todos--state-diff-proc st) nil)
                             (fate/todos--maybe-finish root st)))))
        (when fate-todos-branch-include-untracked
          (let ((ubuf (generate-new-buffer " *fate-todos-untracked*")))
            (setf (fate/todos--state-untracked-proc st)
                  (make-process
                   :name "fate-todos-untracked" :buffer ubuf :noquery t :connection-type 'pipe
                   :coding 'utf-8-unix
                   :command (list "git" "ls-files" "-z" "--others" "--exclude-standard")
                   :sentinel (lambda (p _)
                               (unless (process-live-p p)
                                 (when (buffer-live-p ubuf)
                                   (setf (fate/todos--state-untracked st)
                                         (split-string (with-current-buffer ubuf (buffer-string))
                                                       "\0" t))
                                   (kill-buffer ubuf))
                                 (setf (fate/todos--state-untracked-proc st) nil)
                                 (fate/todos--maybe-finish root st)))))))))
    (setf (fate/todos--state-proc st)
          (make-process
           :name "fate-todos-rg" :noquery t :connection-type 'pipe
           :coding 'utf-8-unix
           :command (append (list "rg" "--no-config" "--color=never" "--no-heading"
                                  "--line-number" "--null" "--no-messages"
                                  "--glob=!.git/")
                            fate-todos-rg-extra-args
                            (list "-e" (fate/todos--pcre kws) "--" "."))
           :filter (fate/todos--filter st re)
           :sentinel (lambda (p _)
                       (unless (process-live-p p)
                         (when-let* ((tail (fate/todos--state-leftover st)))
                           (fate/todos--add-sum st tail)
                           (fate/todos--parse-line tail re (fate/todos--state-pending st)))
                         (setf (fate/todos--state-proc st) nil)
                         (fate/todos--maybe-finish root st)))))))

(defun fate/todos--kw-index (kw)
  "Position of KW in the keyword list (keywords are regexps, as in hl-todo)."
  (or (cl-position-if (lambda (re) (string-match-p (concat "\\`\\(?:" re "\\)\\'") kw))
                      (fate/todos--keywords))
      most-positive-fixnum))

(defun fate/todos--group (items)
  "Group ITEMS like magit-todos: by keyword (keyword-list order), then file.
Return ((KEYWORD COUNT (FILE . ITEMS)...)...)."
  (let ((by-kw (make-hash-table :test #'equal)) groups)
    (dolist (it items) (push it (gethash (nth 2 it) by-kw)))
    (maphash
     (lambda (kw its)
       (let (files cur)
         (dolist (it (sort its #'fate/todos--item<))
           (if (and cur (equal (car cur) (car it)))
               (push it (cdr cur))
             (when cur (setcdr cur (nreverse (cdr cur))) (push cur files))
             (setq cur (list (car it) it))))
         (when cur (setcdr cur (nreverse (cdr cur))) (push cur files))
         (push (list kw (length its) (nreverse files)) groups)))
     by-kw)
    (sort groups (lambda (a b)
                   (let ((ia (fate/todos--kw-index (car a)))
                         (ib (fate/todos--kw-index (car b))))
                     (if (= ia ib) (string< (car a) (car b)) (< ia ib)))))))

(defun fate/todos--groups (st)
  "Main groups, built on first use after a scan (expand, list), not per scan."
  (let ((g (fate/todos--state-groups st)))
    (if (not (eq g :stale)) g
      (setf (fate/todos--state-groups st)
            (fate/todos--group
             (let (all)
               (maphash (lambda (_ v) (setq all (nconc (copy-sequence v) all)))
                        (fate/todos--state-items st))
               all))))))

(defun fate/todos--branch-groups (st)
  (let ((g (fate/todos--state-branch-groups st)))
    (if (not (eq g :stale)) g
      (setf (fate/todos--state-branch-groups st)
            (fate/todos--group (fate/todos--state-branch st))))))

(defun fate/todos--item< (a b)
  (let ((fa (car a)) (fb (car b)))
    (if (string= fa fb) (< (nth 1 a) (nth 1 b)) (string< fa fb))))

(defun fate/todos--maybe-finish (root st)
  (unless (fate/todos--busy-p st)
    (let* ((acc (fate/todos--state-pending st))
           (sum (fate/todos--state-pending-sum st))
           (added (fate/todos--state-added st))
           (branch-sum 0)
           branch)
      (when (and (fate/todos--state-untracked st) (fate/todos--state-base-name st))
        (unless added (setq added (make-hash-table :test #'equal)))
        (dolist (f (fate/todos--state-untracked st)) (puthash f t added)))
      (when added
        (maphash (lambda (_kw items)
                   (dolist (it items)
                     (when-let* ((lines (gethash (car it) added)))
                       (when (or (eq lines t) (gethash (nth 1 it) lines))
                         (push it branch)
                         (setq branch-sum (logand (+ branch-sum (sxhash-equal (nth 6 it))
                                                     (sxhash-equal (car it)) (nth 1 it))
                                                  most-positive-fixnum))))))
                 (car acc)))
      (setf (fate/todos--state-pending st) nil
            (fate/todos--state-added st) nil
            (fate/todos--state-untracked st) nil)
      (unless (and (fate/todos--state-scanned st)
                   (eql sum (fate/todos--state-sum st))
                   (eql branch-sum (fate/todos--state-branch-sum st)))
        ;; Results changed (or first scan): regroup and redraw.  When
        ;; nothing changed -- the usual case -- no buffer is touched.
        (setf (fate/todos--state-items st) (car acc)
              (fate/todos--state-count st) (cdr acc)
              (fate/todos--state-sum st) sum
              (fate/todos--state-branch-sum st) branch-sum
              (fate/todos--state-groups st) :stale
              (fate/todos--state-branch st) branch
              (fate/todos--state-branch-groups st) :stale
              (fate/todos--state-scanned st) t)
        (setf (fate/todos--state-buffers st)
              (cl-remove-if-not #'buffer-live-p (fate/todos--state-buffers st)))
        (dolist (buf (fate/todos--state-buffers st))
          (fate/todos--replace-section buf st))
        (when-let* ((lb (get-buffer (fate/todos--list-buffer-name root))))
          (with-current-buffer lb
            ;; Never inside this sentinel: a visible list is redrawn in its
            ;; own step once Emacs is idle, a hidden one when next shown.
            (setq fate-todos--list-stale t)
            (when (get-buffer-window lb t)
              (run-with-idle-timer
               0.05 nil
               (lambda ()
                 (when (buffer-live-p lb)
                   (with-current-buffer lb
                     (when fate-todos--list-stale
                       (fate/todos--render-list root st))))))))))
      (if (fate/todos--state-stale st)
          (fate/todos--start-scan root st)
        (run-hook-with-args 'fate-todos-after-scan-functions root)))))

(defun fate/todos--request-scan (root st)
  (if (fate/todos--busy-p st)
      (setf (fate/todos--state-stale st) t) ; never kill: rescan once afterwards
    (fate/todos--start-scan root st)))

;;;; Rendering (cost is O(#keywords + limit), independent of match count)

(defvar fate-todos--face-cache (make-hash-table :test #'equal))

(defun fate/todos--keyword-face (kw)
  "Face for KW, from `hl-todo-keyword-faces' (as `magit-todos--keyword-face')."
  (with-memoization (gethash kw fate-todos--face-cache)
    (let ((face (and (boundp 'hl-todo-keyword-faces)
                     (cdr (cl-find-if (lambda (e) (string-match-p (concat "\\`\\(?:" (car e) "\\)\\'") kw))
                                      hl-todo-keyword-faces)))))
      (cond ((stringp face) (list :inherit 'hl-todo :foreground face))
            (face)
            (t 'font-lock-warning-face)))))

(defun fate/todos--hide-p (n depth)
  "Collapse rule of `magit-todos--set-visibility'."
  (> n (if (= depth 0) fate-todos-max-items
         (/ fate-todos-max-items (* depth 2)))))

(defun fate/todos--width (depth)
  (- (let ((w (get-buffer-window (current-buffer) t)))
       (if w (window-text-width w) 80))
     depth))

(defun fate/todos--format-item (it)
  "Like `magit-todos--format-plain': KEYWORD (in its face) SUFFIX DESCRIPTION."
  (let ((kw (propertize (nth 2 it) 'font-lock-face (fate/todos--keyword-face (nth 2 it)))))
    (if (nth 5 it)
        (concat (nth 5 it) " " kw " " (nth 4 it))
      (concat kw (or (nth 3 it) "") " " (nth 4 it)))))

(defun fate/todos--insert-more (n what indent &optional where)
  "Insert a \"… N more\" line; WHERE is (KEYWORD . FILE) for `fate/todos-list'."
  (magit-insert-section (fate-todos-more where)
    (insert indent (propertize (format "… %d more %s — RET: full list" n what)
                               'font-lock-face 'shadow)
            "\n")))

(defun fate/todos--insert-items (items indent show-file depth &optional where)
  (let ((width (fate/todos--width depth))
        (n 0) (limit fate-todos-section-limit))
    (cl-loop for it in items
             while (or (null limit) (< n limit))
             do (cl-incf n)
             (magit-insert-section (fate-todos-item it)
               (insert (truncate-string-to-width
                        (concat indent
                                (when show-file
                                  (concat (propertize (car it) 'font-lock-face 'magit-filename) " "))
                                (fate/todos--format-item it))
                        width)
                       "\n")))
    (when (> (length items) n)
      (fate/todos--insert-more (- (length items) n) "items" indent where))))

(defun fate/todos--count (n)
  (propertize (format " (%d)" n) 'font-lock-face 'magit-section-child-count))

(defun fate/todos--insert-todos (type heading count groups-fn)
  "Insert a magit-todos-style section.
Groups are only built when expanded (`magit-insert-section-body'), so
a refresh costs O(1) for a collapsed section and O(#keywords) for an
expanded one."
  (magit-insert-section ((eval type) nil (fate/todos--hide-p count 0))
    (magit-insert-heading heading)
    (magit-insert-section-body
     (let ((groups (funcall groups-fn)))
      (if (<= count fate-todos-auto-group-items)
          ;; Few items: flat list with filenames, like magit-todos.
          (fate/todos--insert-items
           (cl-loop for (_kw _n files) in groups
                    nconc (cl-loop for f in files append (cdr f)))
           "  " t 1)
        (pcase-dolist (`(,kw ,n ,files) groups)
          (magit-insert-section (fate-todos-group kw (fate/todos--hide-p n 1))
            (magit-insert-heading
              (concat "  " (propertize kw 'font-lock-face (fate/todos--keyword-face kw))
                      (format " (%d)" n)))
            (magit-insert-section-body
              (let ((i 0) (limit fate-todos-section-limit))
                (cl-loop for f in files
                         while (or (null limit) (< i limit))
                         do (cl-incf i)
                         ;; Fresh bindings: the deferred body closes over them.
                         (let ((file (car f)) (its (cdr f)))
                           (magit-insert-section (fate-todos-file (cons kw file)
                                                                  (fate/todos--hide-p (length its) 2))
                             (magit-insert-heading
                               (propertize (concat "    " file) 'font-lock-face 'magit-section-heading)
                               (fate/todos--count (length its)))
                             (magit-insert-section-body
                               (fate/todos--insert-items its "      " nil 3 (cons kw file))))))
                (when (> (length files) i)
                  (fate/todos--insert-more (- (length files) i) "files" "    " (list kw)))))))
        ;; Blank line only after a grouped body, as magit-todos does.
        (insert "\n"))))))

(defun fate/todos--insert-section-1 (st)
  (let ((branch (fate/todos--state-branch st))
        (count (fate/todos--state-count st))
        )
    (when branch
      (fate/todos--insert-todos
       'fate-todos-branch
       (concat (propertize (format "TODOs (branched from %s)"
                                   (fate/todos--state-base-name st))
                           'font-lock-face 'magit-section-heading)
               (format " (%d)" (length branch)))
       (length branch) (lambda () (fate/todos--branch-groups st))))
    ;; No section in a repo without TODOs (like magit-todos).
    (when (or (> count 0) (not (fate/todos--state-scanned st)))
     (fate/todos--insert-todos
     'fate-todos
     (concat (propertize "TODOs" 'font-lock-face 'magit-section-heading)
             (if (fate/todos--state-scanned st) (format " (%d)" count) " (scanning…)"))
     count (lambda () (fate/todos--groups st))))))

(defun fate/todos-insert ()
  "Magit status section inserter.  Never waits for the scan."
  (when-let* ((root (magit-toplevel)))
    (let ((st (fate/todos--state root)))
      (cl-pushnew (current-buffer) (fate/todos--state-buffers st))
      (fate/todos--request-scan root st)
      (fate/todos--insert-section-1 st))))

(defun fate/todos--replace-section (buf st)
  "Re-render our sections in BUF without a full magit refresh."
  (with-current-buffer buf
    (let* ((inhibit-read-only t)
           (kids (oref magit-root-section children))
           (ours (cl-remove-if-not (lambda (s) (memq (oref s type) '(fate-todos fate-todos-branch))) kids)))
      (if (not ours)
          ;; No section to swap (the repo had no TODOs): let magit place it.
          (when (> (fate/todos--state-count st) 0) (magit-refresh-buffer))
        (save-excursion
          (let* ((beg (oref (car ours) start))
                 (end (oref (car (last ours)) end))
                 (pos (cl-position (car ours) kids))
                 (magit-insert-section--parent magit-root-section)
                 (magit-insert-section--oldroot nil)
                 new)
            ;; Remember visibility so the swap is invisible to the user.
            (dolist (s ours) (magit-section-cache-visibility s)
                    (dolist (c (oref s children)) (magit-section-cache-visibility c)))
            (delete-region beg end)
            (goto-char beg)
            (let ((before (oref magit-root-section children)))
              (oset magit-root-section children nil)
              (fate/todos--insert-section-1 st)
              (setq new (oref magit-root-section children))
              (oset magit-root-section children
                    (let ((rest (cl-remove-if (lambda (s) (memq s ours)) before)))
                      (append (cl-subseq rest 0 (min pos (length rest)))
                              new
                              (nthcdr pos rest))))))
          (magit-section-update-highlight))))))

;;;; Visiting (all on demand: nothing here runs during a refresh)

(defun fate/todos--goto-item (it)
  "Move point to IT's keyword in the current buffer.
If the file changed since the scan and the line no longer holds the
item, use the occurrence of its text nearest to the old line."
  (goto-char (point-min))
  (forward-line (1- (nth 1 it)))
  (let ((text (nth 6 it)) (case-fold-search nil))
    (unless (save-excursion (search-forward text (line-end-position) t))
      (let* ((here (point))
             (fwd (save-excursion (and (search-forward text nil t) (match-beginning 0))))
             (bwd (save-excursion (and (search-backward text nil t) (match-beginning 0)))))
        (goto-char (cond ((and fwd bwd) (if (< (- fwd here) (- here bwd)) fwd bwd))
                         (fwd) (bwd) (t here)))))
    (beginning-of-line)
    (when (search-forward (nth 2 it) (line-end-position) t)
      (goto-char (match-beginning 0))))
  (when (derived-mode-p 'org-mode)
    (with-no-warnings (if (fboundp 'org-fold-show-entry) (org-fold-show-entry) (org-show-entry))))
  (when (fboundp 'reveal-post-command) (ignore-errors (reveal-post-command))))

(defvar fate-todos--peek-window nil "Window SPC peeks in, reused by the next peek.")
(defvar fate-todos--peek-buffer nil "Buffer opened only for a peek, killed by the next.")

(defun fate/todos--show-item (it peek)
  "Show IT.  With PEEK, display it in another window (never the status
window, even in a frame too small to split) and keep focus here.
Successive peeks reuse one window and keep at most one buffer that was
opened just for peeking, so SPC down a list neither splits the frame
again nor piles up file buffers."
  (let* ((file (expand-file-name (nth 0 it) (magit-toplevel)))
         (existing (get-file-buffer file))
         (buf (or existing (find-file-noselect file))))
    (if (not peek)
        (progn
          (when (eq buf fate-todos--peek-buffer) (setq fate-todos--peek-buffer nil)) ; keep it
          (pop-to-buffer buf) (fate/todos--goto-item it))
      (let ((old fate-todos--peek-buffer)
            (win (if (and (window-live-p fate-todos--peek-window)
                          (not (eq fate-todos--peek-window (selected-window)))
                          (eq (window-frame fate-todos--peek-window) (selected-frame)))
                     fate-todos--peek-window
                   (display-buffer buf '((display-buffer-reuse-window
                                          display-buffer-use-some-window
                                          display-buffer-pop-up-window)
                                         (inhibit-same-window . t)
                                         (window-min-height . 8))))))
        (unless win
          (setq win (split-window-below)))
        (set-window-buffer win buf)
        (setq fate-todos--peek-window win
              fate-todos--peek-buffer (and (or (not existing) (eq existing old)) buf))
        (when (and (buffer-live-p old) (not (eq old buf))
                   (not (buffer-modified-p old)) (not (get-buffer-window old t)))
          (kill-buffer old))
        (with-selected-window win
          (fate/todos--goto-item it)
          (recenter)
          (when (fboundp 'pulse-momentary-highlight-one-line)
            (pulse-momentary-highlight-one-line)))))))

(defun fate/todos-visit ()
  "Visit the TODO at point.  On a group, file or \"more\" line, open the
full list positioned there."
  (interactive)
  (let* ((s (magit-current-section)) (v (oref s value)))
    (pcase (oref s type)
      ('fate-todos-item (fate/todos--show-item v nil))
      ('fate-todos-file (fate/todos-list (car v) (cdr v)))
      ('fate-todos-group (fate/todos-list v))
      ('fate-todos-more (fate/todos-list (car v) (cdr v)))
      ('fate-todos-branch (fate/todos-list 'branch))
      (_ (fate/todos-list)))))

(defun fate/todos-peek ()
  "Show the TODO at point in another window, keeping focus here."
  (interactive)
  (let ((s (magit-current-section)))
    (if (eq (oref s type) 'fate-todos-item)
        (fate/todos--show-item (oref s value) t)
      (magit-section-toggle s))))

(defun fate/todos-branch-list-toggle ()
  "Show or hide the \"branched from\" section for this repo."
  (interactive)
  (let* ((st (fate/todos--state (magit-toplevel)))
         (cur (if (eq (fate/todos--state-branch-mode st) 'default)
                  fate-todos-branch-list
                (fate/todos--state-branch-mode st))))
    (setf (fate/todos--state-branch-mode st) (if cur nil t))
    (message "Branch TODOs %s" (if cur "hidden" "shown"))
    (magit-refresh)))

(defun fate/todos-branch-set-ref (ref)
  "Compare against the merge-base with REF (for this repo)."
  (interactive (list (magit-read-branch-or-commit "Show TODOs added since merge-base with")))
  (let ((st (fate/todos--state (magit-toplevel))))
    (setf (fate/todos--state-base-ref st) ref
          (fate/todos--state-branch-mode st) t)
    (magit-refresh)))

(defvar-keymap magit-fate-todos-section-map
  "<remap> <magit-visit-thing>" #'fate/todos-visit
  "b" #'fate/todos-branch-list-toggle
  "B" #'fate/todos-branch-set-ref)
(defvar-keymap magit-fate-todos-branch-section-map :parent magit-fate-todos-section-map)
(defvar-keymap magit-fate-todos-group-section-map  :parent magit-fate-todos-section-map)
(defvar-keymap magit-fate-todos-file-section-map   :parent magit-fate-todos-section-map)
(defvar-keymap magit-fate-todos-more-section-map   :parent magit-fate-todos-section-map
  "RET" #'fate/todos-visit)
(defvar-keymap magit-fate-todos-item-section-map   :parent magit-fate-todos-section-map
  "RET" #'fate/todos-visit
  "<remap> <magit-diff-show-or-scroll-up>" #'fate/todos-peek)

(magit-define-section-jumper fate/todos-jump "TODOs" fate-todos)

;;;; Full list: plain text in a grep-mode buffer (one insert, any size)

(defvar-keymap fate-todos-list-mode-map
  "g" #'fate/todos-list-refresh
  "TAB" #'outline-cycle
  "<backtab>" #'outline-cycle-buffer)

(define-derived-mode fate-todos-list-mode grep-mode "TODOs"
  "All TODOs of a repository, grouped by keyword.
RET/`next-error' visit items, TAB folds a group, g rescans."
  (setq-local outline-regexp "[^:\n]+ ([0-9]+)$")
  (setq-local outline-level (lambda () 1))
  (setq-local line-prefix "  ")     ; new TODOs override it with a green "+ "
  ;; Redrawn whole on each change: undo would keep a copy of every old list.
  (buffer-disable-undo)
  (add-hook 'window-buffer-change-functions #'fate/todos--list-shown nil t)
  (outline-minor-mode 1))

(defun fate/todos--list-buffer-name (root)
  (format "*todos: %s*" (abbreviate-file-name root)))


(defun fate/todos--list-shown (_window)
  "Redraw a list that went stale while hidden, when it is displayed."
  (when (and fate-todos--list-stale fate-todos--list-root)
    (fate/todos--render-list fate-todos--list-root
                                   (fate/todos--state fate-todos--list-root))))

(defun fate/todos--list-text (st)
  "Text of the full list.  TODOs added since the base are marked with a
green \"+\" (a display-only `line-prefix', so grep-mode parsing and
`next-error' are unaffected) instead of being listed twice."
  (let ((parts nil)
        (new (let ((h (make-hash-table :test #'equal)))
               (dolist (it (fate/todos--state-branch st)) (puthash (cons (car it) (nth 1 it)) t h))
               h))
        (plus (propertize "+ " 'face 'magit-diffstat-added)))
    (when (> (hash-table-count new) 0)
      (push (propertize (format "%d added since %s are marked %s\n" (hash-table-count new)
                                (fate/todos--state-base-name st) (string-trim plus))
                        'font-lock-face 'shadow)
            parts))
    (pcase-dolist (`(,kw ,n ,files) (fate/todos--groups st))
      (push (concat (propertize (format "%s (%d)" kw n)
                                'font-lock-face (fate/todos--keyword-face kw))
                    "\n")
            parts)
      (dolist (f files)
        (dolist (it (cdr f))
          (let* ((text (nth 6 it))
                 (pos (string-search (nth 2 it) text))
                 (line (concat (car it) ":" (number-to-string (nth 1 it)) ":" text "\n")))
            (when pos
              (let ((p (+ pos (length (car it)) (length (number-to-string (nth 1 it))) 2)))
                (put-text-property p (+ p (length (nth 2 it)))
                                   'font-lock-face (fate/todos--keyword-face (nth 2 it)) line)))
            ;; Unmarked lines get the buffer-local `line-prefix' for free.
            (when (gethash (cons (car it) (nth 1 it)) new)
              (add-text-properties 0 (length line)
                                   (list 'line-prefix plus 'fate-todos-new t) line))
            (push line parts)))))
    (apply #'concat (nreverse parts))))

(defun fate/todos--render-list (root st)
  (let ((inhibit-read-only t)
        (line (line-number-at-pos)))
    (erase-buffer)
    (setq default-directory root fate-todos--list-root root
          fate-todos--list-stale nil)
    (setq header-line-format
          (string-replace
           "%" "%%"
           (concat " " (propertize "TODOs" 'face 'bold)
                   (propertize " · " 'face 'shadow) (abbreviate-file-name root)
                   (propertize " · " 'face 'shadow)
                   (number-to-string (fate/todos--state-count st)))))
    (insert "\n")
    (insert (fate/todos--list-text st))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun fate/todos-list (&optional keyword file)
  "Show all TODOs of this repo, grouped like the status section.
With KEYWORD (or `branch') and FILE, put point on that group/file."
  (interactive)
  (let* ((root (or (magit-toplevel) fate-todos--list-root (user-error "Not in a git repo")))
         (st (fate/todos--state root))
         (buf (get-buffer-create (fate/todos--list-buffer-name root))))
    (unless (fate/todos--state-scanned st)
      (fate/todos--request-scan root st))
    (let ((pos (with-current-buffer buf
                 (unless (derived-mode-p 'fate-todos-list-mode) (fate-todos-list-mode))
                 (fate/todos--render-list root st)
                 (when keyword
                   (save-excursion
                     (goto-char (point-min))
                     (if (eq keyword 'branch)
                         ;; First TODO marked as added since the base.
                         (when-let* ((p (text-property-any (point-min) (point-max)
                                                          'fate-todos-new t)))
                           (goto-char p) (line-beginning-position))
                       (when (re-search-forward (concat "^" (regexp-quote keyword) " ([0-9]+)$") nil t)
                         (when file (re-search-forward (concat "^" (regexp-quote file) ":") nil t))
                         (line-beginning-position))))))))
      (pop-to-buffer buf)
      ;; Set point in the window too: if the list was already displayed,
      ;; its window keeps its own point otherwise.
      (when pos (goto-char pos) (set-window-point (selected-window) pos) (recenter 0)))))

(defun fate/todos-list-refresh ()
  "Rescan; the list re-renders itself if the results changed."
  (interactive)
  (let ((root fate-todos--list-root))
    (fate/todos--request-scan root (fate/todos--state root))
    (message "Rescanning TODOs…")))

;;;; Consult: the same results in the minibuffer

(declare-function consult--read "consult")
(declare-function consult--temporary-files "consult")
(declare-function consult--jump-state "consult")
(declare-function consult--lookup-member "consult")
(declare-function consult--tofu-encode "consult")
(declare-function vertico--exhibit "vertico")
(declare-function marginalia--time "marginalia")
(defvar consult--narrow)

(defun fate/todos--narrow-keys (groups)
  "Alist (CHAR . KEYWORD): a free letter of each keyword of GROUPS, the
most frequent keywords first (FIXME gets f before a rare FAIL)."
  (let ((used (list ?+)) keys)
    (dolist (kw (mapcar #'car (sort (copy-sequence groups) (lambda (a b) (> (nth 1 a) (nth 1 b))))))
      (when-let* ((c (cl-find-if (lambda (c) (and (<= ?a c ?z) (not (memq c used))))
                                (downcase kw))))
        (push c used)
        (push (cons c kw) keys)))
    (nreverse keys)))

;; Candidates are "PATH:LINE  KEYWORD: description", the path column
;; padded to one width so the TODOs line up (orderless matches both).
;; The margin shows, from `git blame', who and when -- run in the
;; background for the candidates on screen only, then redrawn.  Match the
;; margin with orderless' "&" prefix, e.g. "&Monnier".

(defconst fate-todos--path-width-max 60
  "Widest path column.  It fits 95% of the paths; the others show \"…\"
for their start (still matched: the text is only hidden).")

(defun fate/todos--path-cell (it width)
  "PATH:LINE of IT, WIDTH columns: directory dimmed, as consult-grep colours."
  (let* ((line (number-to-string (nth 1 it)))
         (path (car it))
         (room (- width (length line) 1))
         (cut (max 0 (- (length path) room -1)))
         (dir (or (file-name-directory path) ""))
         (cell (concat (propertize dir 'face 'shadow)
                       (propertize (file-name-nondirectory path) 'face 'consult-file))))
    (when (> (string-width path) room)
      (put-text-property 0 cut 'display "…" cell))
    (concat cell
            (propertize ":" 'face 'shadow)
            (propertize line 'face 'consult-line-number)
            (make-string (max 0 (- width (min room (string-width path)) 1 (length line))) ?\s))))

(defun fate/todos--consult-candidates (st keys root)
  (let ((new (let ((h (make-hash-table :test #'equal)))
               (dolist (it (fate/todos--state-branch st)) (puthash (cons (car it) (nth 1 it)) t h))
               h))
        (i -1)
        (width (let ((ws (sort (cl-loop for (_kw _n files) in (fate/todos--groups st)
                                        nconc (cl-loop for f in files nconc
                                                       (cl-loop for it in (cdr f)
                                                                collect (+ (string-width (car f)) 1
                                                                           (length (number-to-string (nth 1 it)))))))
                               #'<)))
                 (min fate-todos--path-width-max
                      (or (nth (floor (* 0.95 (1- (length ws)))) ws) 0)))))
    (cl-loop for (kw _n files) in (fate/todos--groups st)
             for type = (car (rassoc kw keys))
             nconc
             (cl-loop for f in files nconc
                      (cl-loop for it in (cdr f)
                               collect
                               (propertize
                                ;; Invisible index suffix: equal descriptions stay distinct.
                                (concat (fate/todos--path-cell it width) "  "
                                        (fate/todos--format-item it)
                                        (consult--tofu-encode (cl-incf i)))
                                'fate-todos-item it 'fate-todos-root root
                                'fate-todos-new (gethash (cons (car it) (nth 1 it)) new)
                                'consult--type type))))))

;;;;; Blame, for the margin

(defvar fate-todos--blame-queue nil "Pending (ROOT ITEM . CACHE), newest first.")
(defvar fate-todos--blame-running 0)
(defvar fate-todos--blame-redraw nil)
(defconst fate-todos--blame-max-running 4)
(defconst fate-todos--blame-max-queued 30
  "Older requests are dropped: orderless' \"&\" annotates every candidate,
but only those on screen are worth a blame (seconds in a large file).")

(defun fate/todos--blame-request (root it cache)
  (puthash (cons (car it) (nth 1 it)) 'pending cache)
  (push (cons root (cons it cache)) fate-todos--blame-queue)
  (let ((tail (nthcdr (1- fate-todos--blame-max-queued) fate-todos--blame-queue)))
    (when tail
      (dolist (r (cdr tail)) (remhash (cons (car (cadr r)) (nth 1 (cadr r))) (cddr r)))
      (setcdr tail nil)))
  (fate/todos--blame-next))

(defun fate/todos--blame-next ()
  (while (and fate-todos--blame-queue
              (< fate-todos--blame-running fate-todos--blame-max-running))
    (pcase-let* ((`(,root ,it . ,cache) (pop fate-todos--blame-queue))
                 (key (cons (car it) (nth 1 it)))
                 (buf (generate-new-buffer " *fate-todos-blame*"))
                 (default-directory root))
      (cl-incf fate-todos--blame-running)
      (make-process
       :name "fate-todos-blame" :buffer buf :noquery t :connection-type 'pipe
       :coding 'utf-8-unix
       :command (list "git" "--no-pager" "blame" "--porcelain"
                      "-L" (format "%d,%d" (nth 1 it) (nth 1 it)) "--" (car it))
       :sentinel
       (lambda (p _)
         (unless (process-live-p p)
           (cl-decf fate-todos--blame-running)
           (puthash key
                    (with-current-buffer buf
                      (goto-char (point-min))
                      (if (and (zerop (process-exit-status p))
                               (re-search-forward "^author \\(.*\\)$" nil t))
                          (let ((author (match-string 1)))
                            (cons (if (string-prefix-p "Not Committed" author) "uncommitted" author)
                                  (and (re-search-forward "^author-time \\([0-9]+\\)$" nil t)
                                       (string-to-number (match-string 1)))))
                        (cons "untracked" nil)))
                    cache)
           (kill-buffer buf)
           (fate/todos--blame-next)
           (unless fate-todos--blame-redraw
             (setq fate-todos--blame-redraw
                   (run-with-timer 0.05 nil #'fate/todos--blame-redraw)))))))))

(defun fate/todos--blame-redraw ()
  "Redraw the open minibuffer so the new blames show (vertico only)."
  (setq fate-todos--blame-redraw nil)
  (when-let* ((win (active-minibuffer-window)))
    (when (and (fboundp 'vertico--exhibit) (bound-and-true-p vertico-mode))
      (with-selected-window win (vertico--exhibit)))))

(defun fate/todos--age (time)
  (if (fboundp 'marginalia--time) (marginalia--time time)
    (format-time-string "%Y-%m-%d" time)))

(defun fate/todos--annotate (root cache)
  "Margin: [new] AUTHOR AGE, fixed width so it lines up, right-aligned."
  (lambda (cand)
    (when-let* ((it (get-text-property 0 'fate-todos-item cand)))
      (let* ((key (cons (car it) (nth 1 it)))
             (b (or (gethash key cache)
                    (progn (fate/todos--blame-request root it cache) 'pending)))
             (s (concat
                 (if (get-text-property 0 'fate-todos-new cand)
                     (propertize "new " 'face 'magit-diffstat-added) "    ")
                 (propertize (truncate-string-to-width (if (consp b) (car b) "…") 16 nil ?\s "…")
                             'face (if (facep 'marginalia-documentation) 'marginalia-documentation 'shadow))
                 " "
                 (propertize (truncate-string-to-width
                              (if (and (consp b) (cdr b)) (fate/todos--age (cdr b)) "") 12 nil ?\s "…")
                             'face (if (facep 'marginalia-date) 'marginalia-date 'shadow)))))
        (concat (propertize " " 'display `(space :align-to (- right ,(1+ (string-width s)))))
                s)))))

(defun fate/todos--consult-state (root)
  "Preview in temporary buffers, visit on return, at the item's keyword."
  (let ((open (consult--temporary-files))
        (jump (consult--jump-state)))
    (lambda (action cand)
      (unless cand (funcall open))
      (when (eq action 'exit) (setq fate-todos--blame-queue nil))
      (funcall jump action
               (when-let* ((it (and cand (get-text-property 0 'fate-todos-item cand)))
                           (buf (funcall (if (eq action 'return) #'find-file-noselect open)
                                         (expand-file-name (car it) root))))
                 (with-current-buffer buf
                   (save-excursion (fate/todos--goto-item it) (point-marker))))))))

(defun fate/todos--embark-export (cands)
  "Export CANDS (embark) to a grep-mode buffer."
  (let* ((root (get-text-property 0 'fate-todos-root (car cands)))
         (buf (generate-new-buffer "*TODOs export*")))
    (with-current-buffer buf
      (setq default-directory root)
      (insert (format "-*- TODOs in %s (%d) -*-\n" root (length cands)))
      (dolist (c cands)
        (let ((it (get-text-property 0 'fate-todos-item c)))
          (insert (car it) ":" (number-to-string (nth 1 it)) ":" (nth 6 it) "\n")))
      (grep-mode)
      (goto-char (point-min)))
    (pop-to-buffer buf)))

(defvar embark-exporters-alist)
(with-eval-after-load 'embark
  (add-to-list 'embark-exporters-alist '(fate-todo . fate/todos--embark-export)))
(defvar marginalia-annotators)
(with-eval-after-load 'marginalia
  ;; Our own annotation; M-A (`marginalia-cycle') can hide it.
  (add-to-list 'marginalia-annotators '(fate-todo builtin none)))

;;;###autoload
(defun fate/todos-consult ()
  "Jump to a TODO of this repo with consult, grouped by keyword.
Narrow with a keyword's letter, or \"+\" for TODOs added on the branch.
The margin shows who and when; \"&text\" matches it with orderless.
Uses the last scan (kept current by magit refreshes) and rescans in the
background; only a repo never scanned is waited for."
  (interactive)
  (require 'consult)
  (let* ((root (or (magit-toplevel) (user-error "Not in a git repo")))
         (st (fate/todos--state root))
         (deadline (+ (float-time) 30)))
    (fate/todos--request-scan root st)
    (unless (fate/todos--state-scanned st)
      (message "Scanning TODOs…")
      (while (and (not (fate/todos--state-scanned st)) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (let* ((groups (fate/todos--groups st))
           (cache (fate/todos--state-consult st))
           ;; Groups are rebuilt whenever the results change: reuse until then.
           (cache (if (eq (car cache) groups) cache
                    (let ((keys (fate/todos--narrow-keys groups)))
                      (setf (fate/todos--state-consult st)
                            (list groups keys (fate/todos--consult-candidates st keys root)
                                  (make-hash-table :test #'equal))))))
           (keys (nth 1 cache))
           (cands (or (nth 2 cache)
                      (user-error "No TODOs in %s" (abbreviate-file-name root)))))
      (consult--read
       cands
       :prompt "TODO: "
       :category 'fate-todo
       :require-match t
       :sort nil
       :lookup #'consult--lookup-member
       :annotate (fate/todos--annotate root (nth 3 cache))
       :group (lambda (cand transform)
                (if transform cand (nth 2 (get-text-property 0 'fate-todos-item cand))))
       :narrow (list :predicate
                     (lambda (cand)
                       (if (eq consult--narrow ?+)
                           (get-text-property 0 'fate-todos-new cand)
                         (eq (get-text-property 0 'consult--type cand) consult--narrow)))
                     :keys (if (fate/todos--state-branch st)
                               (cons (cons ?+ "Added on branch") keys)
                             keys))
       :state (fate/todos--consult-state root)))))

;;;; Mode

;;;###autoload
(define-minor-mode fate-todos-mode
  "Show TODOs in magit-status without blocking."
  :global t
  (if fate-todos-mode
      (progn
        ;; Last, below forge's sections whatever the load order, like
        ;; magit-todos: a redraw then moves nothing below it.  Forge adds
        ;; its sections when loaded; re-adding moves ours after them.
        (magit-add-section-hook 'magit-status-sections-hook #'fate/todos-insert nil t)
        (with-eval-after-load 'forge
          (when fate-todos-mode
            (magit-add-section-hook 'magit-status-sections-hook #'fate/todos-insert nil t)))
        ;; "j T" / "j l" in the status buffer, like magit-todos.
        (unless (ignore-errors (transient-get-suffix 'magit-status-jump 'fate/todos-jump))
          (transient-append-suffix 'magit-status-jump '(0 -1)
            '["TODOs"
              ("T" "Todos" fate/todos-jump)
              ("l" "List todos" fate/todos-list)])))
    (remove-hook 'magit-status-sections-hook #'fate/todos-insert)
    (ignore-errors (transient-remove-suffix 'magit-status-jump 'fate/todos-jump))
    (ignore-errors (transient-remove-suffix 'magit-status-jump 'fate/todos-list))))

(provide 'fate-todos)
;;; fate-todos.el ends here
