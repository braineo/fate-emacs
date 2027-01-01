;;; fate-review.el --- Review pull-requests inside Emacs -*- lexical-binding: t -*-

;;; Commentary:
;; Forge knows nothing about code review.  `fate/review' shows a
;; pull-request of GitHub or GitLab the way their "changes" pages do,
;; file by file and side by side, compared as VS Code does (by
;; codediff), with the review threads below the lines they are about.
;; It reviews the pull-request at point, in a list of them as well, and
;; else asks for one.  `fate/review-local' reviews one's own changes the
;; same way, what is not pushed and not committed, for a code agent.
;;
;;   c, C-c C-c  comment on the line at point or the lines in the region,
;;               on the side point is on; on a thread, reply; on a draft,
;;               edit it.  Comments are saved as drafts, nothing is sent
;;   k           delete the draft at point
;;   s           submit the review: all drafts, a summary and a verdict;
;;               of local changes, hand the drafts to the code agent
;;   a           hand the thread or draft at point to a code agent, which
;;               works in the checkout; elsewhere all that is open
;;   t           resolve or unresolve the thread at point
;;   v           mark the file as viewed, or not; it is unmarked again
;;               when a later push changes it
;;   RET         visit the line at point in the real file when the
;;               pull-request is checked out (so LSP works), else a blob;
;;               its worktree is fast-forwarded; else it is checked out
;;               here if nothing would be lost, or in .worktree/
;;   e           ediff the file at point
;;   M-w         copy the region; over several lines of a diff that is the
;;               code of the side point is on, without the other column
;;   n p         next and previous change, as in Ediff
;;   M-n M-p     next and previous file
;;   ] [         next and previous thread that still needs attention, or
;;               has what was not seen yet, marked ✦
;;   SPC DEL     scroll
;;   + -         more or less context
;;   d           go to the description and unfold it
;;   g           fetch the threads again; of local changes, read the
;;               working tree again, which coming back to the review does too
;;   ?           show all of this as a menu
;;
;; Drafts and viewed marks are kept in the repository's git directory.
;; Comments are written in `forge-post-mode' buffers, so user and topic
;; completion work as in any other post; with `fate/review-image-setup'
;; in `forge-post-mode-hook', C-y there uploads an image that is on the
;; clipboard and inserts a link to it.

;;; Code:

(require 'forge)

(declare-function posframe-show "ext:posframe")
(declare-function posframe-hide "ext:posframe")
(declare-function posframe-hidehandler-when-buffer-switch "ext:posframe")
(declare-function codediff-compute "codediff-core" (original modified &optional options))
(declare-function codediff--load "codediff-core" ())
(declare-function pele-render-async "ext:pele")
(declare-function markdown-ts-mode "markdown-ts-mode")
(declare-function magit-ediff-compare "magit-ediff" (revA revB fileA fileB))
(defvar markdown-ts-hide-markup)

(defcustom fate/review-github-image-repo nil
  "\"OWNER/NAME\" of a repository to commit pasted images to, or nil.
If nil, which is the default, an image is attached the way Github's
own page and command line do it.  Set this if Github refuses that,
which it does on Github Enterprise Server and for some kinds of token;
images then go to the directory review-images on its default branch."
  :type '(choice (const nil) string) :group 'forge)

(defcustom fate/review-large-diff 1500
  "Number of diff lines from which on a file is only shown on request.
Such a file starts out folded, like one that was viewed already."
  :type 'natnum :group 'forge)

(defcustom fate/review-generated-files
  (concat "\\(?:\\`\\|/\\)\\(?:"
          (regexp-opt '("Cargo.lock" "package-lock.json" "yarn.lock"
                        "pnpm-lock.yaml" "go.sum" "poetry.lock" "uv.lock"
                        "Gemfile.lock" "composer.lock" "flake.lock"))
          "\\|.*\\.\\(?:min\\.\\(?:js\\|css\\)\\|po\\)\\)\\'")
  "Regexp matching files nobody reads line by line, which start out folded.
What the repository says in its .gitattributes comes first: a file is
generated if linguist-generated (Github) or gitlab-generated is set
for it, and is not if one of them is unset or false.  So is a text
file whose diff is turned off with -diff, the older way to say it."
  :type 'regexp :group 'forge)

(defcustom fate/review-context 3
  "Number of unchanged lines shown around each change."
  :type 'natnum :group 'forge)

(defcustom fate/review-ignore-whitespace t
  "Non-nil if a change of indentation is not marked as a change.
Such a line is shown all the same, and can be commented on."
  :type 'boolean :group 'forge)

(defface fate-review-removed
  '((((background dark)) :background "#362020" :extend t)
    (t :background "#ffeaea" :extend t))
  "Face of a removed line."
  :group 'forge)

(defface fate-review-added
  '((((background dark)) :background "#203624" :extend t)
    (t :background "#e6f6e6" :extend t))
  "Face of an added line."
  :group 'forge)

(defface fate-review-moved
  '((((background dark)) :background "#22283a" :extend t)
    (t :background "#e8ecfa" :extend t))
  "Face of a line git found moved, from or to anywhere in the diff."
  :group 'forge)

(defface fate-review-hunk
  '((t :inherit magit-diff-hunk-heading :weight normal :extend t))
  "Face of the line that begins a hunk."
  :group 'forge)

(defface fate-review-removed-refine
  '((((background dark)) :background "#6e2b2b")
    (t :background "#ffc4c4"))
  "Face of the part of a removed line that changed."
  :group 'forge)

(defface fate-review-added-refine
  '((((background dark)) :background "#2b5e33")
    (t :background "#b8ecb8"))
  "Face of the part of an added line that changed."
  :group 'forge)

(defface fate-review-thread
  '((t :inherit magit-diff-context-highlight :extend t))
  "Face of the background of a thread, which sets it apart from the code."
  :group 'forge)

(defface fate-review-news
  '((((background dark)) :foreground "#8fb0c8")
    (t :foreground "#4a7090"))
  "Face of the mark on a thread with what was not seen yet."
  :group 'forge)

(defvar-local fate-review--target nil
  "In a post buffer, the draft being written.")
(defvar-local fate-review--threads nil "The review threads as last fetched.")
(defvar-local fate-review--news nil
  "Hash table of what was not seen yet in a thread, by its id.")
(defvar-local fate-review--me nil "Who reviews, by user name on the forge.")
(defvar-local fate-review--reviewers nil
  "Who was asked to review the pull-request.")
(defvar-local fate-review--status nil
  "Plist of how the pull-request stands: :ci, :approved and :changes.")
(defvar-local fate-review--fetch t
  "Non-nil if the threads are to be fetched: t, or the fetch under way.")
(defvar-local fate-review--files nil "The files of the diff, as plists.")
(defvar-local fate-review--store nil
  "Plist of local :drafts and :viewed, and :orphans, notes to delete.
Also the threads and status as last fetched, :threads, :revs and
:status, to show while they are fetched again, and :seen, an alist of
\(ID COUNT HASH RESOLVED) of the threads as they were last looked at.")
(defvar-local fate-review--sending 0 "Number of drafts being sent to the forge.")
(defvar-local fate-review--width nil "Width the diffs were rendered at.")
(defvar-local fate-review--rendered nil "Hash table of rendered diffs.")
(defvar-local fate-review--compared nil
  "Hash table of what codediff said of the files, at any width.")
(defvar-local fate-review--where nil "What point was on before a refresh.")
(defvar-local fate-review--winconf nil "Window configuration to go back to.")
(defvar-local fate-review--pending 'unset
  "Paths of the files whose diffs are still to be shown, when idle.")

(defclass fate-review-local ()
  ((base-ref :initarg :base-ref :documentation "What the changes are since.")
   (head-ref :initarg :head-ref :initform nil)
   (base-rev :initform nil) (head-rev :initform nil)
   (taken :initform nil :documentation "When the working tree was read.")
   (number :initarg :number) (slug :initform "local")
   (title :initarg :title) (author :initform nil) (body :initform nil)
   (state :initform 'local) (draft-p :initform nil)
   (review-requests :initform nil) (id :initform nil))
  "Local changes under review, with the slots of a pull-request it needs.")

(cl-defmethod forge-get-repository ((_ fate-review-local)) nil)

(defun fate/review--local-p ()
  (cl-typep forge-buffer-topic 'fate-review-local))

(defmacro fate/review--in (buffer &rest body)
  "Run BODY in BUFFER if it is still alive, as a callback must."
  (declare (indent 1))
  `(when (buffer-live-p ,buffer)
     (with-current-buffer ,buffer ,@body)))

(defun fate/review--count (n noun)
  "Return N NOUN, in the plural unless N is 1."
  (format "%d %s%s" n noun (if (= n 1) "" "s")))

;;; Diff

(defun fate/review--walk-patch (fn &optional on-hunk)
  "Call FN with (TYPE OLD NEW) for each line of the patch after point.
TYPE is ?+, ?- or ?\\s, OLD and NEW the line counters on reaching it,
and point is at TYPE, after any color.  ON-HUNK is called with the
name git gives a hunk, and the new line the hunk begins at."
  (let (old new)
    (while (not (eobp))
      (when (eq (char-after) ?\e)
        (re-search-forward "\\=\\(?:\e\\[[0-9;]*m\\)+" (pos-eol) t))
      (if (looking-at "@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)\\(?:,[0-9]+\\)? @@ ?\\(.*\\)")
          (progn
            (setq old (string-to-number (match-string 1))
                  new (string-to-number (match-string 2)))
            (when (and on-hunk (not (string-empty-p (match-string 3))))
              (funcall on-hunk (match-string 3) new)))
        (when-let* ((type (and old (car (memq (char-after) '(?+ ?- ?\s))))))
          (funcall fn type old new)
          (unless (eq type ?+) (incf old))
          (unless (eq type ?-) (incf new))))
      (forward-line))))

(defun fate/review--parse-diff (text)
  "Parse the patch TEXT into a list of file plists.
Keys are :path, :old-path, :status, :old-blob, :blob, :binary,
:submodule, :added, :removed, :patch, :headers and :lines.  :headers
maps the new line a hunk begins at to the line git names it by, the
function it is in, if any, the last first.  :lines maps (SIDE . LINE),
SIDE being `old' or `new', to (TYPE OLD NEW TEXT).  TYPE is ?+, ?-
or ?\\s.  OLD and NEW are the line counters on reaching that line, so
only one of them is the line's own number unless it is a context line;
Gitlab needs both."
  (mapcar
   (lambda (patch)
     (let ((lines (make-hash-table :test #'equal))
           (added 0) (removed 0) (status "M")
           path old-path old-blob blob binary submodule headers)
       (with-temp-buffer
         (insert "diff --git " patch)
         (goto-char (point-min))
         (while (not (or (eobp) (looking-at "@@")))
           (when (looking-at ".* mode 160000$\\|index .* 160000$")
             (setq submodule t))
           (cond ((looking-at "diff --git a/\\(.*\\) b/\\1$")
                  (setq path (match-string 1) old-path path))
                 ((looking-at "rename from \\(.*\\)")
                  (setq old-path (match-string 1) status "R"))
                 ((looking-at "rename to \\(.*\\)")
                  (setq path (match-string 1)))
                 ((looking-at "new file") (setq status "A"))
                 ((looking-at "deleted file") (setq status "D"))
                 ((looking-at "index \\([0-9a-f]+\\)\\.\\.\\([0-9a-f]+\\)")
                  (setq old-blob (match-string 1) blob (match-string 2)))
                 ((looking-at "Binary files") (setq binary t))
                 ((looking-at "--- a/\\(.*?\\)\t?$")
                  (setq old-path (match-string 1)))
                 ((looking-at "\\+\\+\\+ b/\\(.*?\\)\t?$")
                  (setq path (match-string 1))))
           (forward-line))
         (fate/review--walk-patch
          (lambda (type old new)
            (let ((entry (list type old new
                               (buffer-substring (1+ (point)) (pos-eol)))))
              (unless (eq type ?+) (puthash (cons 'old old) entry lines))
              (unless (eq type ?-) (puthash (cons 'new new) entry lines))
              (pcase type (?+ (incf added)) (?- (incf removed)))))
          (lambda (name new) (push (cons new name) headers))))
       ;; A submodule is a commit, there are no lines to comment on.
       (when submodule
         (setq submodule
               (mapconcat (##substring (nth 3 (gethash % lines "")) -40)
                          (seq-filter (##gethash % lines)
                                      '((old . 1) (new . 1)))
                          " → "))
         (clrhash lines))
       (list :path path :old-path old-path :status status
             :old-blob old-blob :blob blob
             :binary binary :submodule submodule
             :added added :removed removed
             :patch (concat "diff --git " patch) :lines lines
             :headers headers)))
   (cdr (split-string text "^diff --git "))))

(cl-defgeneric fate/review--fill-revs (_repo _pullreq)
  "Set the base and head commits of PULLREQ, which Forge did not store."
  nil)

(cl-defmethod fate/review--fill-revs ((_ forge-gitlab-repository) pullreq)
  ;; Forge pulls merge-requests as a list, but Gitlab only says which
  ;; commits one is about when asked for that one.  A pull that updates
  ;; it clears them again, so they are no staler than what Forge knows.
  (let-alist (forge--rest pullreq "GET"
               "/projects/:project/merge_requests/:number")
    (oset pullreq base-rev .diff_refs.start_sha)
    (oset pullreq head-rev .diff_refs.head_sha)))

(defun fate/review--follow (pullreq base head)
  "Review PULLREQ from BASE to HEAD, the commits the forge says it is about.
Forge knows what they were when it last pulled, but the forge
places the threads by the lines of what they are now.  Commits that
are not in this clone are fetched, and the reviews of PULLREQ then
redrawn."
  (with-slots (base-rev head-rev slug) pullreq
    (cond ((and (equal base base-rev) (equal head head-rev)))
          ((fate/review--commits-p base head)
           (setf base-rev base)
           (setf head-rev head))
          ((not (and base head)))
          ((let ((id (oref pullreq id)))
             (fate/review--git-fetch
              (forge-get-repository pullreq)
              (lambda ()
                (if (not (fate/review--commits-p base head))
                    (message "%s is at %s by now, which the fetch did \
not bring" slug (substring head 0 8))
                  (setf base-rev base)
                  (setf head-rev head)
                  (dolist (buffer (buffer-list))
                    (fate/review--in buffer
                      (when (and (derived-mode-p 'fate-review-mode)
                                 (equal (oref forge-buffer-topic id) id))
                        (fate/review-refresh))))))))))))

(defun fate/review--range (pullreq)
  "Return the range of commits PULLREQ is about, if they are here."
  (unless (oref pullreq head-rev)
    (fate/review--fill-revs (forge-get-repository pullreq) pullreq))
  (with-slots (base-rev head-rev slug) pullreq
    (unless (and base-rev head-rev)
      (user-error "The forge does not say which commits %s is about" slug))
    ;; Not `magit-rev-verify', which takes any full hash for granted.
    (when-let* ((missing (seq-remove #'magit-commit-p
                                     (list base-rev head-rev))))
      (user-error "Commit %s of %s is not in this clone; fetch (f a) and retry"
                  (string-join (mapcar (##substring % 0 8) missing) ", ")
                  slug))
    (concat base-rev "..." head-rev)))

(defun fate/review--merge-base (pullreq)
  (magit-git-string "merge-base"
                    (oref pullreq base-rev) (oref pullreq head-rev)))

(defun fate/review--mark-generated (files rev)
  "Note in FILES what the attributes at REV say about them being generated.
Their :generated becomes t, `no', or nil if nothing is said."
  (when files
    (let ((said (make-hash-table :test #'equal)))
      ;; ponytail: the paths are arguments, of which the system takes a
      ;; couple of megabytes; feed them to --stdin if that is ever short.
      (pcase-dolist (`(,path ,attribute ,value)
                     (seq-partition
                      (apply #'magit-git-items "check-attr" "-z"
                             (concat "--source=" rev)
                             "linguist-generated" "gitlab-generated"
                             "diff" "text" "--"
                             (mapcar (##plist-get % :path) files))
                      3))
        (push (cons attribute value) (gethash path said)))
      (dolist (file files)
        (let* ((said (gethash (plist-get file :path) said))
               (marks (list (cdr (assoc "linguist-generated" said))
                            (cdr (assoc "gitlab-generated" said)))))
          (plist-put
           file :generated
           (cond ((seq-intersection marks '("set" "true")) t)
                 ((seq-intersection marks '("unset" "false")) 'no)
                 ;; The binary macro turns off text as well.
                 ((and (equal (cdr (assoc "diff" said)) "unset")
                       (not (equal (cdr (assoc "text" said)) "unset")))
                  t))))))))

(defun fate/review--diff (pullreq)
  "Return the parsed diff of PULLREQ, as the forge sees it."
  (let ((range (fate/review--range pullreq)))
    (cl-flet ((diff (&rest args)
                (with-temp-buffer
                  (apply #'magit-git-insert
                         `("-c" "core.quotepath=false" ,@args
                           "--no-ext-diff" "-M" "--src-prefix=a/"
                           "--dst-prefix=b/"
                           ,(format "-U%d" fate/review-context) ,range))
                  (buffer-string))))
      ;; Git marks the lines moved from one file to another by color, so
      ;; each file's patch is kept with colors, for `fate/review--moved'.
      ;; What is parsed is a second, plain diff: that is several times
      ;; faster than stripping the colors from the first when a
      ;; pull-request is huge.
      (let ((files (fate/review--parse-diff (diff "diff" "--no-color"))))
        (cl-mapc (lambda (file patch)
                   (plist-put file :patch (concat "diff --git " patch)))
                 files
                 (cdr (split-string
                       (diff "-c" "color.diff.oldMoved=bold magenta"
                             "-c" "color.diff.newMoved=bold cyan"
                             "diff" "--color=always" "--color-moved=blocks"
                             "--color-moved-ws=allow-indentation-change")
                       "^\\(?:\e\\[[0-9;]*m\\)*diff --git ")))
        (fate/review--mark-generated files (oref pullreq head-rev))
        files))))

(defun fate/review--moved (file)
  "Return a hash table of the (SIDE . LINE)s of FILE git found moved.
From or to anywhere in the diff: git marks them in the patch of
`fate/review--diff' by color, which it computes for all files at once."
  (let ((moved (make-hash-table :test #'equal)))
    (with-temp-buffer
      (insert (or (plist-get file :patch) ""))
      (goto-char (point-min))
      (fate/review--walk-patch
       (lambda (type old new)
         (when (looking-back "\e\\[1;3\\([56]\\)m" (pos-bol))
           (pcase (cons type (match-string 1))
             ('(?- . "5") (puthash (cons 'old old) t moved))
             ('(?+ . "6") (puthash (cons 'new new) t moved)))))))
    moved))

;;; Layout

(defun fate/review--rows (file)
  "Return the diff of FILE laid out side by side, as (TEXT ROW CONT) lines.
ROW is (OLD . NEW), the numbers of the lines shown on that screen line,
and CONT is non-nil if it merely continues the previous screen line.
Codediff compares the file, VS Code's diff ported to Rust."
  (with-memoization (gethash (plist-get file :path) fate-review--rendered)
    (fate/review--lay-out
     ;; What codediff says, which a resize keeps.  A refresh parses the
     ;; diff anew, so it is kept by what it depends on: the two blobs,
     ;; which a push or an edit elsewhere in the tree leaves alone.
     (with-memoization
         (gethash (list (plist-get file :path) (plist-get file :old-path)
                        (plist-get file :old-blob) (plist-get file :blob)
                        fate/review-context fate/review-ignore-whitespace)
                  (with-memoization fate-review--compared
                    (make-hash-table :test #'equal)))
       (fate/review--compare file))
     fate-review--width
     ;; A file only on one side has the whole width for it.
     (pcase (plist-get file :status) ("A" 'new) ("D" 'old)))))

(defun fate/review--texts (file)
  "Return the old and the new text of FILE, as the forge compares them.
Those of the files shown after it come along: git takes longer to start
than to read a file."
  (or (plist-get file :texts)
      (let* ((pullreq forge-buffer-topic)
             (head (oref pullreq head-rev))
             ;; With the rendered diffs, which go when the commits move.
             (base (with-memoization (gethash :merge-base fate-review--rendered)
                     (fate/review--merge-base pullreq)))
             (files (cons file
                          (take 20 (seq-remove
                                    (##or (plist-get % :texts)
                                          (plist-get % :binary)
                                          (plist-get % :submodule)
                                          (fate/review--viewed-p %)
                                          (fate/review--fold-reason %))
                                    (cdr (memq file fate-review--files))))))
             (texts (fate/review--blobs
                     (mapcan (lambda (file)
                               (list (and (not (equal (plist-get file :status) "A"))
                                          (concat base ":"
                                                  (plist-get file :old-path)))
                                     (and (not (equal (plist-get file :status) "D"))
                                          (concat head ":"
                                                  (plist-get file :path)))))
                             files))))
        (dolist (file files)
          ;; Kept with the file, which a refresh makes anew.
          (nconc file (list :texts (list (or (pop texts) "")
                                         (or (pop texts) "")))))
        (plist-get file :texts))))

(defun fate/review--blobs (objects)
  "Return the contents of OBJECTS, each REV:PATH or nil, nil if missing.
They are decoded as visiting PATH would: its coding cookie, or the
encoding its bytes are detected to be in."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (encode-coding-string (mapconcat (##concat % "\n") objects) 'utf-8))
    (let ((coding-system-for-read 'binary)
          (coding-system-for-write 'binary))
      (call-process-region (point-min) (point-max) magit-git-executable
                           t t nil "cat-file" "--batch"))
    (goto-char (point-min))
    (mapcar
     (lambda (object)
       (if (not (looking-at "[0-9a-f]+ blob \\([0-9]+\\)\n"))
           (progn (forward-line) nil)
         (let ((beg (match-end 0)) (size (string-to-number (match-string 1))))
           (goto-char (+ beg size 1))
           (let ((bytes (buffer-substring beg (+ beg size))))
             (with-temp-buffer
               (insert bytes)
               (condition-case nil
                   (decode-coding-inserted-region
                    (point-min) (point-max)
                    (substring object (1+ (string-search ":" object))))
                 ;; A rule for the path that knows only files, as
                 ;; po-mode's, which takes (FILENAME . BUFFER) for one:
                 ;; the bytes tell then.
                 (error (decode-coding-region (point-min) (point-max)
                                              'undecided)))
               (buffer-substring-no-properties (point-min) (point-max)))))))
     objects)))

(defun fate/review--compare (file &optional texts)
  "Return the hunks of FILE as codediff sees them, of TEXTS if given.
A hunk is (NAME . ROWS), NAME the line git names it by, the function it
is in, if any.  A row is (OLD NEW CHANGED OLD-TEXT NEW-TEXT MOVED):
lines paired as in VS Code, OLD or NEW nil where the other side has
more lines there, and MOVED (OLD-MOVED . NEW-MOVED) if CHANGED.
Shown are the changes, the lines around them, and every line of git's
diff, for only those can be commented on."
  (require 'codediff-core)
  (pcase-let* ((`(,old ,new) (or texts (fate/review--texts file)))
               (changes (append (plist-get
                                 (codediff-compute
                                  old new (list :ignore_trim
                                                (and fate/review-ignore-whitespace
                                                     t)))
                                 :changes)
                                nil))
               (rows (fate/review--align changes old new))
               (lines (plist-get file :lines))
               (shown (make-bool-vector (length rows) nil))
               (inner (mapcan (##append (plist-get % :inner) nil) changes))
               (hunks nil) (hunk nil))
    (dotimes (k (length rows))
      (pcase-let ((`(,o ,n ,changed) (aref rows k)))
        (cond (changed
               (cl-loop for i from (max 0 (- k fate/review-context))
                        to (min (1- (length rows)) (+ k fate/review-context))
                        do (aset shown i t)))
              ((or (and o (gethash (cons 'old (1+ o)) lines))
                   (and n (gethash (cons 'new (1+ n)) lines)))
               (aset shown k t)))))
    (dotimes (k (1+ (length rows)))
      (cond ((and (< k (length rows)) (aref shown k)) (push (aref rows k) hunk))
            (hunk (push (nreverse hunk) hunks) (setq hunk nil))))
    (setq hunks (nreverse hunks))
    (let* ((mode (fate/review--mode (plist-get file :path)))
           ;; What git names each hunk of git's by, it takes from the old
           ;; file: the line, which is colored as it is there.
           (names (mapcar (lambda (hunk)
                            (let* ((row (car hunk))
                                   (line (1+ (or (nth 1 row) (nth 0 row)))))
                              (cdr (seq-find (##<= (car %) line)
                                             (plist-get file :headers)))))
                          hunks))
           (name-lines (fate/review--name-lines
                        old (mapcar (##car (seq-find #'car %)) hunks) names))
           ;; The (FROM . TO) lines the hunks show on SIDE.
           (spans (lambda (side)
                    (delq nil (mapcar
                               (lambda (hunk)
                                 (when-let* ((ns (delq nil (mapcar side hunk))))
                                   (cons (apply #'min ns)
                                         (1+ (apply #'max ns)))))
                               hunks))))
           (old-lines (fate/review--fontify-code
                       old mode
                       (append (mapcar (##cons % (1+ %)) (remq nil name-lines))
                               (funcall spans #'car))
                       (mapcar (##cons (aref % 0) (aref % 1)) inner)
                       'fate-review-removed-refine))
           (new-lines (fate/review--fontify-code
                       new mode (funcall spans #'cadr)
                       (mapcar (##cons (aref % 2) (aref % 3)) inner)
                       'fate-review-added-refine))
           (moved (fate/review--moved file)))
      (cl-mapcar
       (lambda (name line hunk)
         (cons (if line (aref old-lines line) name)
               (mapcar (pcase-lambda (`(,o ,n ,changed))
                         (list o n changed
                               (and o (aref old-lines o))
                               (and n (aref new-lines n))
                               (and changed
                                    (cons (and o (gethash (cons 'old (1+ o))
                                                          moved))
                                          (and n (gethash (cons 'new (1+ n))
                                                          moved))))))
                       hunk)))
       names name-lines hunks))))

(defun fate/review--name-lines (text starts names)
  "Return the line of TEXT each of NAMES is, as git finds it, or nil.
That is the last line that begins with it before the line of STARTS in
the same place, which ascend; lines count from zero."
  (let ((wanted (seq-uniq (remq nil names))) ; `remq' may return NAMES
        (seen (make-hash-table :test #'equal))
        (pos 0)
        (line 0))
    (cl-mapcar (lambda (start name)
                 (while (and pos start (< line start))
                   (dolist (want wanted)
                     (when (eq t (compare-strings
                                  want nil nil text pos
                                  (min (length text) (+ pos (length want)))))
                       (puthash want line seen)))
                   (setq pos (and-let* ((end (string-search "\n" text pos)))
                               (1+ end)))
                   (incf line))
                 (and name (gethash name seen)))
               starts names)))

(defun fate/review--align (changes old new)
  "Pair the lines of the texts OLD and NEW by codediff's CHANGES.
Return a vector of (OLD NEW CHANGED), zero-based line numbers of which
one is nil where the other side has more lines in a change.  Not the
empty line codediff sees after a final newline, which git does not."
  (cl-flet ((phantom (text)
              (and (or (string-empty-p text) (string-suffix-p "\n" text))
                   (cl-count ?\n text))))
    (let ((i 0) (j 0) rows
          (old-phantom (phantom old))
          (new-phantom (phantom new)))
      (cl-labels ((row (o n changed)
                    (let ((o (and (not (eql o old-phantom)) o))
                          (n (and (not (eql n new-phantom)) n)))
                      (when (or o n) (push (list o n changed) rows))))
                  (same (to)
                    (while (< i to) (row i j nil) (incf i) (incf j))))
        (dolist (change changes)
          (pcase-let ((`[,a0 ,a1 ,b0 ,b1] (plist-get change :lines)))
            (same a0)
            (dotimes (k (max (- a1 a0) (- b1 b0)))
              (row (and (< (+ a0 k) a1) (+ a0 k))
                   (and (< (+ b0 k) b1) (+ b0 k))
                   t))
            (setq i a1 j b1)))
        (same (1+ (cl-count ?\n old))))
      (vconcat (nreverse rows)))))

(defun fate/review--mode (path)
  "Return the major mode for a file at PATH, by `auto-mode-alist'."
  ;; ponytail: regexps only, not the functions in it, which may load a
  ;; package to answer (go-mode's does, in 60 ms), nor the contents
  ;; of the file; use `set-auto-mode' if a review ever needs those.
  (let* ((mode (cdr (seq-find (##and (stringp (car %))
                                     (string-match-p (car %) path))
                              auto-mode-alist)))
         ;; (REGEXP FUNCTION NON-NIL) is for a suffix such as .gz.
         (mode (if (functionp mode) mode 'fundamental-mode)))
    (if (fboundp 'major-mode-remap) (major-mode-remap mode) mode)))

(defun fate/review--runs (prop beg end object fn)
  "Call FN with the start, end and value of each run of PROP from BEG
to END in OBJECT, a string or nil for the current buffer."
  (while (< beg end)
    (let ((next (next-single-property-change beg prop object end)))
      (funcall fn beg next (get-text-property beg prop object))
      (setq beg next))))

(defun fate/review--map-face (fn beg end &optional object)
  "Set the `font-lock-face' from BEG to END in OBJECT to what FN makes of it.
FN gets it as a list of faces."
  (fate/review--runs 'font-lock-face beg end object
                     (lambda (b e was)
                       (put-text-property
                        b e 'font-lock-face
                        (funcall fn (if (keywordp (car-safe was))
                                        (list was)
                                      (ensure-list was)))
                        object))))

(defun fate/review--add-face (beg end face &optional object)
  "Add FACE below the `font-lock-face' from BEG to END in OBJECT.
Not as a `face', which would hide the `font-lock-face' of the text."
  (fate/review--map-face (##append % (list face)) beg end object))

(defun fate/review--unrefine (text)
  "Remove the faces of changed words from TEXT, and return it."
  (fate/review--map-face (##remq 'fate-review-added-refine
                                 (remq 'fate-review-removed-refine %))
                         0 (length text) text)
  text)

(defun fate/review--copy-face (beg end &optional object)
  "Copy the `face' from BEG to END in OBJECT to `font-lock-face'.
As Forge does: `face' does not last where font-lock is on."
  (fate/review--runs 'face beg end object
                     (lambda (b e face)
                       (when face
                         (put-text-property b e 'font-lock-face face object)))))

(defun fate/review--mode-buffer (mode)
  "Return the buffer for fontifying text as MODE does, emptied.
One buffer for each mode: in a new one a mode compiles its queries
again, which takes longer than fontifying a file."
  (let ((name (format " *fate-review-%s*" mode)))
    (with-current-buffer (or (get-buffer name)
                             ;; Set up once, even if that fails.
                             (with-current-buffer (get-buffer-create name)
                               ;; Quietly: on no text a mode may say it
                               ;; cannot guess, as Python its indentation.
                               (let ((inhibit-message t) (message-log-max nil))
                                 (ignore-errors
                                   (delay-mode-hooks (funcall mode))))
                               (current-buffer)))
      (let ((inhibit-read-only t)) (erase-buffer))
      (current-buffer))))

(defun fate/review--fontify-code (text mode spans inner refine)
  "Return a vector of the lines of TEXT, those in SPANS colored by MODE.
SPANS are (FROM . TO) zero-based lines, the others are nil.  INNER are
\(FROM . TO) UTF-16 offsets into TEXT of what changed, which get REFINE."
  (let ((lines (make-vector (1+ (cl-count ?\n text)) nil)))
    (with-current-buffer (fate/review--mode-buffer mode)
      (let ((inhibit-read-only t)) (insert text))
      ;; Codediff counts in UTF-16, where a character past the Basic
      ;; Multilingual Plane takes two, and a raw byte, one U+FFFD.
      (goto-char (point-min))
      (let ((unit (if (progn (skip-chars-forward "\u0000-￿") (eobp))
                      #'identity
                    (let ((table (make-hash-table)) (u 0))
                      (dotimes (i (length text))
                        (puthash u i table)
                        (incf u (if (<= #x10000 (aref text i) #x10FFFF) 2 1)))
                      (puthash u (length text) table)
                      (##gethash % table 0)))))
        (pcase-dolist (`(,from . ,to) spans)
          (goto-char (point-min))
          (forward-line from)
          (let ((beg (point)))
            (forward-line (- to from))
            ;; Not where a line is cut below: to color a minified file of
            ;; 2 MB takes seconds, in which no key is answered.
            (unless (save-excursion
                      (cl-loop while (> (point) beg)
                               do (forward-line -1)
                               thereis (> (- (pos-eol) (point)) 2000)))
              (ignore-errors (font-lock-ensure beg (point)))
              ;; As text properties of their own, which font-lock leaves be.
              (fate/review--copy-face beg (point)))))
        (pcase-dolist (`(,from . ,to) inner)
          (fate/review--add-face (1+ (funcall unit from)) (1+ (funcall unit to))
                                 refine)))
      (pcase-dolist (`(,from . ,to) spans)
        (goto-char (point-min))
        (forward-line from)
        (dotimes (k (- to from))
          (let ((line (buffer-substring (point) (pos-eol))))
            (remove-text-properties 0 (length line) '(face nil) line)
            ;; A line of a minified file can fill hundreds of screens,
            ;; and takes seconds to wrap.
            (when (> (length line) 2000)
              (setq line (concat (substring line 0 2000)
                                 (propertize (format " … %d more characters"
                                                     (- (length line) 2000))
                                             'font-lock-face 'shadow))))
            (aset lines (+ from k) (string-replace "\t" "    " line)))
          (forward-line))))
    lines))

(defun fate/review--lay-out (hunks width &optional alone)
  "Lay HUNKS out side by side in WIDTH columns, as (TEXT ROW CONT) lines.
See `fate/review--compare' for HUNKS.  ALONE is `old' or `new' if the
file is only on that side, which then has all of WIDTH."
  (let ((half (pcase alone ('old width) ('new 0) (_ (/ width 2))))
        result last)
    (cl-flet ((side (number piece face first end alone)
                (let ((piece (copy-sequence (or piece ""))))
                  ;; What a moved line is paired with here is not what it
                  ;; was, and in one alone each word is new, so no words
                  ;; are marked.
                  (when (or alone (eq face 'fate-review-moved))
                    (fate/review--unrefine piece))
                  (when face
                    (fate/review--add-face 0 (length piece) face piece))
                  (concat " "
                          (propertize (if (and number first)
                                          (format "%5d" (1+ number))
                                        "     ")
                                      'font-lock-face
                                      (pcase face
                                        ('fate-review-removed 'magit-diffstat-removed)
                                        ('fate-review-added 'magit-diffstat-added)
                                        (_ 'shadow)))
                          (propertize " " 'fate-review-code t)
                          piece
                          (apply #'propertize " "
                                 'display `(space :align-to ,end)
                                 (and face (list 'font-lock-face face)))))))
      (pcase-dolist (`(,name . ,hunk) hunks)
        ;; Only a hint where the code is, even if that line changed too.
        (setq name (and name (fate/review--unrefine (copy-sequence name))))
        (pcase-let ((`(,o ,n) (car hunk)))
          ;; A band across, the name where the code begins; not before
          ;; what begins at the beginning.
          (unless (and (memq o '(0 nil)) (memq n '(0 nil)) (not result))
            (let ((text (concat (propertize "     ⋯ " 'font-lock-face 'shadow)
                                ;; Unless the band before said it: the
                                ;; header line keeps it in sight.
                                (and name (not (equal name last))
                                     (copy-sequence
                                      (truncate-string-to-width
                                       name (- width 8))))
                                (propertize " " 'display
                                            `(space :align-to ,width)))))
              (fate/review--add-face 0 (length text) 'fate-review-hunk text)
              (push (list (propertize text 'fate-review-name name) nil nil)
                    result))))
        (setq last name)
        (pcase-dolist (`(,o ,n ,changed ,old ,new ,moved) hunk)
          (let ((left (and o (fate/review--pieces old (- half 8))))
                (right (and n (fate/review--pieces new (- width half 8)))))
            (dotimes (k (max (length left) (length right)))
              (push (list (propertize
                           (concat
                           (unless (eq alone 'new)
                           (side o (nth k left)
                                 (and changed o (if (car moved)
                                                    'fate-review-moved
                                                  'fate-review-removed))
                                 (= k 0) half (not n)))
                           (unless (eq alone 'old)
                           (propertize
                            (side n (nth k right)
                                  (and changed n (if (cdr moved)
                                                     'fate-review-moved
                                                   'fate-review-added))
                                  (= k 0) width (not o))
                            'fate-review-right t)))
                           'fate-review-name name)
                          (cons (and o (1+ o)) (and n (1+ n)))
                          (> k 0))
                    result))))))
    (nreverse result)))

(defun fate/review--pieces (text width)
  "Return TEXT in pieces no wider than WIDTH."
  (if (<= (string-width text) width)
      (list text)
    (split-string (fate/review--wrap text width) "\n")))

(defun fate/review--wrap (text width)
  "Break the lines of TEXT that are wider than WIDTH, at spaces if possible.
Lines are truncated in the review buffer, for the sake of the diff."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (not (eobp))
      (end-of-line)
      ;; Columns, not characters: hidden markup takes no room.
      (while (and (> (current-column) width)
                  (progn (move-to-column width) (not (bolp))))
        (if (re-search-backward "[^ \t\n]\\([ \t]+\\)" (pos-bol) t)
            (replace-match "\n" t t nil 1)
          (insert "\n"))
        (end-of-line))
      (forward-line))
    (buffer-string)))

;;; API

(defun fate/review--auth (repo)
  "Return the HTTP header that carries the token for the API of REPO."
  (let ((host (oref repo apihost)))
    (if (cl-typep repo 'forge-gitlab-repository)
        (concat "PRIVATE-TOKEN: "
                (ghub--token host (ghub--username host 'gitlab)
                             'forge nil 'gitlab))
      (concat "Authorization: Bearer "
              (ghub--token host (ghub--username host) 'forge)))))

(defun fate/review--gitlab-url (repo resource)
  "Return the address of RESOURCE of the Gitlab REPO, for curl."
  (let ((host (oref repo apihost)))
    (format "%s://%s%s"
            (if (member host ghub-insecure-hosts) "http" "https")
            host
            (forge--format-resource repo resource))))

(defun fate/review--github-query (repo pullreq fields then &optional fail)
  "Ask Github for FIELDS of PULLREQ and call THEN with the answer, an alist.
Do not wait for it.  If it cannot be had, call FAIL, if any, with the error."
  (ghub-query
    `(query
      (repository
       [(owner $owner String!) (name $name String!)]
       (pullRequest [(number $number Int!)] ,@fields)))
    `((owner . ,(oref repo owner))
      (name . ,(oref repo name))
      (number . ,(oref pullreq number)))
    :auth 'forge :host (oref repo apihost)
    :errorback (lambda (err &rest _) (when fail (funcall fail err)))
    :callback
    (lambda (data)
      ;; The value is the cons (data . ALIST), not an alist with a data key.
      (funcall then (let-alist (cdr data) .repository.pullRequest)))))

(defun fate/review--github-line (line prefix)
  (pcase-let ((`(,type ,old ,new) line))
    `((,(intern (concat prefix "line")) . ,(if (eq type ?-) old new))
      (,(intern (concat prefix "side")) . ,(if (eq type ?-) "LEFT" "RIGHT")))))

(defun fate/review--github-comment (draft)
  `((body . ,(plist-get draft :body))
    (path . ,(plist-get draft :path))
    ,@(fate/review--github-line (plist-get draft :end) "")
    ,@(and (plist-get draft :start)
           (fate/review--github-line (plist-get draft :start) "start_"))))

(defun fate/review--gitlab-line (line)
  (pcase-let ((`(,type ,old ,new) line))
    `(,@(unless (eq type ?+) `((old_line . ,old)))
      ,@(unless (eq type ?-) `((new_line . ,new))))))

(defun fate/review--gitlab-range (line path)
  (pcase-let ((`(,type ,old ,new) line))
    `((line_code . ,(format "%s_%d_%d" (sha1 path) old new))
      (type . ,(if (eq type ?+) "new" "old"))
      ,@(fate/review--gitlab-line line))))

(defun fate/review--gitlab-note (pullreq draft)
  "Return the parameters of a Gitlab note of PULLREQ for DRAFT."
  (let* ((path (plist-get draft :path))
         (end (plist-get draft :end))
         ;; A single line is a range too, as on Gitlab's own page: a
         ;; draft note without one is an internal server error (19.5).
         (start (or (plist-get draft :start) end)))
    `((note . ,(plist-get draft :body))
      ,@(if-let* ((id (plist-get draft :reply-id)))
            `((in_reply_to_discussion_id . ,id))
          `((position
             (position_type . "text")
             (base_sha  . ,(fate/review--merge-base pullreq))
             (start_sha . ,(oref pullreq base-rev))
             (head_sha  . ,(oref pullreq head-rev))
             (new_path  . ,path)
             (old_path  . ,(plist-get draft :old-path))
             ,@(fate/review--gitlab-line end)
             (line_range
              (start . ,(fate/review--gitlab-range start path))
              (end   . ,(fate/review--gitlab-range end path)))))))))

(cl-defgeneric fate/review--post (repo pullreq draft)
  "Post DRAFT right away, as a new thread or as a reply to one.")

(cl-defmethod fate/review--post ((_ forge-github-repository) pullreq draft)
  (if-let* ((id (plist-get draft :reply-id)))
      (forge--rest pullreq "POST"
        (format "/repos/:owner/:repo/pulls/:number/comments/%s/replies" id)
        `((body . ,(plist-get draft :body))))
    (forge--rest pullreq "POST" "/repos/:owner/:repo/pulls/:number/comments"
      `((commit_id . ,(oref pullreq head-rev))
        ,@(fate/review--github-comment draft)))))

(cl-defmethod fate/review--post ((_ forge-gitlab-repository) pullreq draft)
  (let ((body `((body . ,(plist-get draft :body))))
        (discussions "/projects/:project/merge_requests/:number/discussions"))
    (if-let* ((id (plist-get draft :reply-id)))
        (forge--rest pullreq "POST" (format "%s/%s/notes" discussions id) body)
      (forge--rest pullreq "POST" discussions
        ;; The position of a note, which here is the body.
        (append body (cdr (fate/review--gitlab-note pullreq draft)))))))

(defun fate/review--verdicts (repo pullreq)
  "Return the verdicts a review can have, for `read-multiple-choice'."
  ;; Github refuses a verdict on one's own pull-request.
  (if (and (cl-typep repo 'forge-github-repository)
           (equal (oref pullreq author)
                  (ghub--username (oref repo apihost))))
      '((?c "comment"))
    '((?c "comment") (?a "approve") (?r "request changes"))))

(cl-defgeneric fate/review--submit (repo pullreq drafts verdict body done)
  "Publish DRAFTS as one review with VERDICT, a character, and BODY.
Call DONE with each draft once it cannot be lost anymore.")

(cl-defmethod fate/review--submit ((repo forge-github-repository)
                                   pullreq drafts verdict body done)
  (let ((threads (seq-remove (##plist-get % :reply-id) drafts)))
    ;; First what can be refused, in one request; replies cannot be part
    ;; of it and are sent afterwards.
    (when (or threads (not (string-empty-p body)) (not (eq verdict ?c)))
      (forge--rest pullreq "POST" "/repos/:owner/:repo/pulls/:number/reviews"
        `((commit_id . ,(oref pullreq head-rev))
          (event . ,(pcase verdict
                      (?a "APPROVE") (?r "REQUEST_CHANGES") (_ "COMMENT")))
          ,@(unless (string-empty-p body) `((body . ,body)))
          ,@(and threads
                 `((comments
                    . ,(vconcat (mapcar #'fate/review--github-comment
                                        threads))))))))
    (mapc done threads)
    (dolist (reply (seq-filter (##plist-get % :reply-id) drafts))
      (fate/review--post repo pullreq reply)
      (funcall done reply))))

(defun fate/review--notes (&optional id)
  "Return the resource of Gitlab's draft notes, or of the one with ID."
  (concat "/projects/:project/merge_requests/:number/draft_notes"
          (and id (format "/%s" id))))

(defun fate/review--gitlab-send (pullreq method resource params)
  "Send PARAMS to RESOURCE of PULLREQ, trying again once on a server error.
Gitlab now and then fails one of several notes made in a row, and
the same note goes through when sent again."
  (condition-case err
      (forge--rest pullreq method resource params)
    (ghub-http-error
     (unless (eq (nth 1 err) 500)
       (signal (car err) (cdr err)))
     (forge--rest pullreq method resource params))))

(cl-defmethod fate/review--submit ((_ forge-gitlab-repository)
                                   pullreq drafts verdict body done)
  ;; A draft note on the server is not lost: if a later step fails, the
  ;; next attempt publishes it along with the rest, so it is done now.
  (dolist (draft drafts)
    (let ((id (plist-get draft :note-id)))
      (cond ((not id)
             (fate/review--gitlab-send pullreq "POST" (fate/review--notes)
                                       (fate/review--gitlab-note pullreq draft)))
            ((not (equal (plist-get draft :sent) (plist-get draft :body)))
             (fate/review--gitlab-send pullreq "PUT" (fate/review--notes id)
                                       `((note . ,(plist-get draft :body)))))))
    (funcall done draft))
  (unless (string-empty-p body)
    (fate/review--gitlab-send pullreq "POST" (fate/review--notes)
                              `((note . ,body))))
  (when (or drafts (not (string-empty-p body)) (eq verdict ?r))
    ;; A Gitlab that cannot request changes marks it reviewed instead.
    (forge--rest pullreq "POST" (fate/review--notes "bulk_publish")
      (and (eq verdict ?r) '((reviewer_state . "requested_changes")))))
  (when (eq verdict ?a)
    (forge--rest pullreq "POST"
      "/projects/:project/merge_requests/:number/approve")))

(cl-defgeneric fate/review--send-draft (_repo _pullreq _review _draft)
  "Start sending DRAFT of REVIEW to the forge, to wait there unpublished.
Do not wait for it: if it cannot be sent, submitting sends it."
  nil)

(cl-defmethod fate/review--send-draft ((_ forge-gitlab-repository)
                                       pullreq review draft)
  ;; As Gitlab's own page does on "Add to review", so that submitting
  ;; is one request instead of one per draft.  :note-id is the draft
  ;; note, :sent the body it has.
  (let ((id (plist-get draft :note-id))
        (body (plist-get draft :body)))
    (with-current-buffer review
      (incf fate-review--sending))
    (forge--rest pullreq (if id "PUT" "POST") (fate/review--notes id)
      (if id `((note . ,body)) (fate/review--gitlab-note pullreq draft))
      :errorback (lambda (&rest _) (fate/review--draft-sent review nil))
      :callback
      (lambda (value &rest _)
        (let ((note (or id (alist-get 'id value))))
          ;; Deleted, submitted or uploaded twice in the meantime.
          (unless (fate/review--draft-sent review draft note body)
            (fate/review--forget-note pullreq review note)))))))

(defun fate/review--draft-sent (review draft &optional note body)
  "Note that the forge has NOTE with BODY for DRAFT of REVIEW.
Return nil if DRAFT is not there anymore, or has another note."
  (fate/review--in review
    (decf fate-review--sending)
    (when-let* ((note)
                (current (fate/review--draft (plist-get draft :id)))
                (_(memq (plist-get current :note-id) (list nil note))))
      (fate/review--set-draft
       (plist-put (plist-put (copy-sequence current) :note-id note)
                  :sent body))
      t)))

(defun fate/review--forget-note (pullreq review note)
  "Delete the unpublished NOTE of PULLREQ, or else before REVIEW is submitted."
  (forge--rest pullreq "DELETE" (fate/review--notes note) nil
    :callback #'ignore
    :errorback
    (lambda (&rest _)
      (fate/review--in review
        (fate/review--store-put
         :orphans (cons note (plist-get fate-review--store :orphans)))))))

(cl-defgeneric fate/review--threads (repo pullreq then fail)
  "Fetch the review threads of PULLREQ and call THEN with them, as plists.
Do not wait for them.  If they cannot be had, call FAIL with the error.
Keys are :id, :reply-id, :resolved, :path, :side (`old' or `new'),
:line, which is nil unless the thread is on the current diff,
:orig-line, :start-line if it is about several lines, :hunk and
:comments, a list of (AUTHOR CREATED BODY).  :plain is non-nil for a
comment on the whole pull request, which cannot be resolved; one
without :reply-id cannot be replied to either.")

(cl-defmethod fate/review--threads ((repo forge-github-repository)
                                    pullreq then fail)
  (fate/review--github-query
   repo pullreq
   '(baseRefOid headRefOid
     (reviewThreads
      [(:edges t)]
      id isResolved path diffSide line originalLine startLine
      (comments
       [(:edges t)]
       databaseId (author login) body createdAt diffHunk))
     (comments
      [(:edges t)]
      id (author login) body createdAt))
   (lambda (data)
     (let-alist data
       (fate/review--follow pullreq .baseRefOid .headRefOid)
       (cl-flet ((comment (comment)
                   (let-alist comment
                     (list .author.login .createdAt .body))))
         (funcall
          then
          (nconc
           (mapcar (##list :id (alist-get 'id %) :plain t
                           :comments (list (comment %)))
                   .comments)
           (mapcar
            (lambda (thread)
              (let ((first (car (alist-get 'comments thread))))
                (let-alist thread
                  (list :id .id
                        :reply-id (alist-get 'databaseId first)
                        :resolved .isResolved
                        :path .path
                        :side (if (equal .diffSide "LEFT") 'old 'new)
                        :line .line
                        :orig-line .originalLine
                        :start-line .startLine
                        :hunk (alist-get 'diffHunk first)
                        :comments (mapcar #'comment .comments)))))
            .reviewThreads))))))
   fail))

(cl-defmethod fate/review--threads ((repo forge-gitlab-repository)
                                    pullreq then fail)
  ;; The threads are placed by the head the forge has now, so first
  ;; follow that.
  (forge--rest pullreq "GET" "/projects/:project/merge_requests/:number" nil
    :errorback (lambda (err &rest _) (funcall fail err))
    :callback
    (lambda (mr &rest _)
      (let-alist mr
        (fate/review--follow pullreq .diff_refs.start_sha .diff_refs.head_sha))
      (fate/review--gitlab-threads repo pullreq then fail))))

(defun fate/review--gitlab-threads (_repo pullreq then fail)
  (forge--rest pullreq "GET"
    "/projects/:project/merge_requests/:number/discussions"
    '((per_page . 100))
    :unpaginate t
    :errorback (lambda (err &rest _) (funcall fail err))
    :callback
    (lambda (discussions &rest _)
      (funcall
       then
       (mapcan
        (lambda (discussion)
          (let ((notes (seq-remove (##alist-get 'system %)
                                   (alist-get 'notes discussion))))
            (let-alist (car notes)
              ;; A plain comment is not resolvable, but is still shown.
              (and-let* ((_ (or .resolvable
                                (and notes (alist-get 'individual_note
                                                      discussion))))
                         (line (or .position.new_line .position.old_line t)))
                (list (list :id (alist-get 'id discussion)
                            :plain (not .resolvable)
                            :reply-id (alist-get 'id discussion)
                            :resolved .resolved
                            :path .position.new_path
                            :side (if .position.new_line 'new 'old)
                            :line (and (equal .position.head_sha
                                              (oref pullreq head-rev))
                                       (numberp line)
                                       line)
                            :orig-line (and (numberp line) line)
                            :start-line (or .position.line_range.start.new_line
                                            .position.line_range.start.old_line)
                            :comments
                            (mapcar (##let-alist %
                                      (list .author.username .created_at .body))
                                    notes)))))))
        discussions)))))

(cl-defgeneric fate/review--status (_repo _pullreq _then)
  "Find out how PULLREQ stands and call THEN with that, as a plist.
Do not wait for it.  :ci is `success', `failed', `running' or nil,
:approved and :changes are the names of who approved it and of who
wants it changed."
  nil)

(cl-defmethod fate/review--status ((repo forge-github-repository) pullreq then)
  (fate/review--github-query
   repo pullreq
   '((commits [(last 1)]
              (nodes (commit (statusCheckRollup state))))
     (latestOpinionatedReviews [(first 20)]
                               (nodes state (author login))))
   (lambda (data)
     (let-alist data
       (cl-flet ((by (state)
                   (mapcan (##let-alist %
                             (and (equal .state state)
                                  (list (or .author.login "(ghost)"))))
                           .latestOpinionatedReviews.nodes)))
         (funcall then
                  (list :ci (pcase (let-alist (car .commits.nodes)
                                     .commit.statusCheckRollup.state)
                              ("SUCCESS" 'success)
                              ((or "FAILURE" "ERROR") 'failed)
                              ((pred stringp) 'running))
                        :approved (by "APPROVED")
                        :changes (by "CHANGES_REQUESTED"))))))))

(cl-defmethod fate/review--status ((_ forge-gitlab-repository) pullreq then)
  (forge--rest pullreq "GET" "/projects/:project/merge_requests/:number" nil
    :errorback #'ignore
    :callback
    (lambda (mr &rest _)
      (let ((ci (pcase (let-alist mr .head_pipeline.status)
                  ("success" 'success)
                  ((or "failed" "canceled") 'failed)
                  ((or 'nil "skipped") nil)
                  (_ 'running))))
        (forge--rest pullreq "GET"
          "/projects/:project/merge_requests/:number/approvals" nil
          :errorback (lambda (&rest _) (funcall then (list :ci ci)))
          :callback
          (lambda (approvals &rest _)
            (funcall then
                     (list :ci ci
                           :approved
                           (mapcar (##let-alist % .user.username)
                                   (alist-get 'approved_by approvals))))))))))

(cl-defgeneric fate/review--resolve (repo pullreq thread resolved)
  "Mark THREAD as RESOLVED or, if that is nil, as unresolved.")

(cl-defmethod fate/review--resolve ((repo forge-github-repository)
                                    _pullreq thread resolved)
  (ghub-query (forge--prepare-mutation
               (if resolved 'resolveReviewThread 'unresolveReviewThread))
    `((input (threadId . ,(plist-get thread :id))))
    :synchronous t :auth 'forge :host (oref repo apihost)))

(cl-defmethod fate/review--resolve ((_ forge-gitlab-repository)
                                    pullreq thread resolved)
  (forge--rest pullreq "PUT"
    (format "/projects/:project/merge_requests/:number/discussions/%s"
            (plist-get thread :id))
    `((resolved . ,resolved))))

(cl-defgeneric fate/review--upload (repo name data)
  "Upload image DATA as NAME and return the markdown that shows it.")

(defun fate/review--curl (name data header url &rest args)
  "Send DATA to URL as a file called NAME and return the answer, an alist.
HEADER is the one with the token.  ARGS are more arguments for curl,
in which %s stands for the file."
  (let ((file (expand-file-name name (make-temp-file "fate-review" t))))
    (unwind-protect
        (with-temp-buffer
          (let ((coding-system-for-write 'binary))
            (write-region data nil file nil 'silent))
          ;; The token goes through stdin to keep it out of the process list.
          (insert (format "header = \"%s\"\n" header))
          (unless (zerop (apply #'call-process-region
                                nil nil "curl" t t nil "-sSf" "-K" "-"
                                `(,@(mapcar (##format % file) args) ,url)))
            (error "Image upload failed: %s" (string-trim (buffer-string))))
          (goto-char (point-min))
          (json-parse-buffer :object-type 'alist))
      (delete-directory (file-name-directory file) t))))

(cl-defmethod fate/review--upload ((repo forge-github-repository) name data)
  (if fate/review-github-image-repo
      (let-alist (forge--rest repo "PUT"
                   (format "/repos/%s/contents/review-images/%s"
                           fate/review-github-image-repo name)
                   `((message . ,(concat "Add " name))
                     (content . ,(base64-encode-string data t))))
        (format "![image](%s?raw=true)" .content.html_url))
    ;; What `gh pr comment --attach' does; there is no documented API.
    ;; Only who may see the repository can see the image.
    (let ((type (file-name-extension name)))
      (let-alist (fate/review--curl
                  name data (fate/review--auth repo)
                  (format "https://uploads.%s/user-attachments/assets?%s"
                          (oref repo githost)
                          (url-build-query-string
                           `((name ,name)
                             (content_type ,(if (equal type "svg")
                                                "image/svg+xml"
                                              (concat "image/" type)))
                             (repository_id
                              ,(alist-get 'id (forge--rest
                                               repo "GET"
                                               "/repos/:owner/:repo"))))))
                  "--data-binary" "@%s"
                  "-H" "Content-Type: application/octet-stream"
                  "-H" "Accept: application/vnd.github+json")
        (format "![image](%s)" .url)))))

(cl-defmethod fate/review--upload ((repo forge-gitlab-repository) name data)
  (alist-get 'markdown
             (fate/review--curl
              name data (fate/review--auth repo)
              (fate/review--gitlab-url repo "/projects/:project/uploads")
              "-F" "file=@%s")))

;;; Local state

(defun fate/review--store-file ()
  (expand-file-name
   (format "magit/reviews/%s.eld" (oref forge-buffer-topic number))
   (expand-file-name (magit-rev-parse "--git-common-dir"))))

(defun fate/review--read-store ()
  (let ((file (fate/review--store-file)))
    (and (file-exists-p file)
         (with-temp-buffer
           (insert-file-contents file)
           (read (current-buffer))))))

(defun fate/review--store-put (key value)
  "Set KEY of the store to VALUE, and save it."
  (setq fate-review--store (plist-put fate-review--store key value))
  (let ((file (fate/review--store-file))
        (store fate-review--store))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (prin1 store (current-buffer)))))

(defun fate/review--draft (id)
  "Return the stored draft with ID."
  (seq-find (##equal (plist-get % :id) id)
            (plist-get fate-review--store :drafts)))

(defun fate/review--set-draft (draft &optional remove)
  "Save DRAFT, replacing its previous version, or REMOVE it."
  (fate/review--store-put
   :drafts (append (seq-remove (##equal (plist-get % :id) (plist-get draft :id))
                               (plist-get fate-review--store :drafts))
                   (and (not remove) (list draft)))))

(defun fate/review--fold-reason (file)
  "Return why FILE starts out folded though it was not viewed, if it does."
  (cond ((pcase (plist-get file :generated)
           ('nil (string-match-p fate/review-generated-files
                                 (plist-get file :path)))
           (said (eq said t)))
         "generated")
        ((> (hash-table-count (plist-get file :lines)) fate/review-large-diff)
         "large diff")))

(defun fate/review--viewed-p (file)
  (and-let* ((blob (cdr (assoc (plist-get file :path)
                               (plist-get fate-review--store :viewed)))))
    (equal blob (plist-get file :blob))))

;;;; What is new

;; A thread was seen as it is when point was last in it.  What came
;; since, from others, is marked with ✦ until point is there again.

(defun fate/review--fingerprint (thread)
  "Return (ID COUNT HASH RESOLVED) of THREAD, to tell what changes in it."
  (let ((comments (plist-get thread :comments)))
    (list (plist-get thread :id) (length comments)
          (md5 (prin1-to-string comments)) (plist-get thread :resolved))))

(defun fate/review--news-of (thread)
  "Return what was not seen of THREAD, as a short phrase, or nil."
  (pcase-let* ((`(,_ ,count ,hash ,resolved)
                (assoc (plist-get thread :id)
                       (plist-get fate-review--store :seen)))
               (comments (plist-get thread :comments))
               (new (seq-count (##not (equal (car %) fate-review--me))
                               (nthcdr (or count 0) comments))))
    (cond ((and (not count) (> new 0)) "new")
          ((not count) nil)
          ((> new 0) (format "%d new" new))
          ((and (= count (length comments))
                (not (equal hash (nth 2 (fate/review--fingerprint thread)))))
           "edited")
          ((not (eq resolved (plist-get thread :resolved)))
           (if resolved "reopened" "resolved")))))

(defun fate/review--set-threads (threads)
  "Show THREADS, and note what was not seen of them."
  (setq fate-review--threads threads)
  (let ((news (make-hash-table :test #'equal)))
    (dolist (thread threads)
      (when-let* ((said (fate/review--news-of thread)))
        (puthash (plist-get thread :id) said news)))
    (setq fate-review--news news)))

(defun fate/review--news-summary (old)
  "Say in a phrase what is new since OLD, the news before, or nil."
  (let ((threads 0) (replies 0) (other 0))
    (maphash (lambda (id said)
               (unless (equal said (and old (gethash id old)))
                 (pcase said
                   ("new" (cl-incf threads))
                   ((pred (string-match "\\`\\([0-9]+\\) new"))
                    (cl-incf replies (string-to-number (match-string 1 said))))
                   (_ (cl-incf other)))))
             fate-review--news)
    (string-join (delq nil (list (and (> threads 0)
                                      (fate/review--count threads "new thread"))
                                 (pcase replies
                                   (0 nil)
                                   (1 "1 reply")
                                   (_ (format "%d replies" replies)))
                                 (and (> other 0)
                                      (fate/review--count other "change"))))
                 ", ")))


(defun fate/review--see ()
  "Note that the thread point is in was seen, and take its mark away.
Run after each command."
  (when-let* ((thread (fate/review--thread-at-point))
              (id (plist-get thread :id))
              (_(and fate-review--news (gethash id fate-review--news)))
              (thread (seq-find (##equal (plist-get % :id) id)
                                fate-review--threads)))
    (remhash id fate-review--news)
    (fate/review--store-put
     :seen (cons (fate/review--fingerprint thread)
                 (seq-remove (##equal (car %) id)
                             (plist-get fate-review--store :seen))))
    (let ((inhibit-read-only t)
          (pos (point-min)))
      (while (setq pos (text-property-any pos (point-max)
                                          'fate-review-news id))
        (delete-region pos (or (next-single-property-change
                                pos 'fate-review-news)
                               (point-max)))))
    (force-mode-line-update)))

;;; Review buffer

(defclass fate-review-file-section (magit-section) ())
(defclass fate-review-thread-section (magit-section) ())

(cl-defmethod magit-section-ident-value ((section fate-review-thread-section))
  (plist-get (oref section value) :id))

(cl-defmethod magit-section-highlight ((section fate-review-file-section))
  "Highlight only the heading; on the diff it would hide what changed."
  (with-slots (start content end) section
    (magit-section-highlight-range start (or content end))))

(cl-defmethod magit-section-highlight ((section fate-review-thread-section))
  "Highlight the thread but not its indentation."
  (with-slots (start end) section
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (magit-section-highlight-range
         (next-single-property-change (point) 'fate-review-indent
                                      nil (pos-eol))
         (min end (1+ (pos-eol))))
        (forward-line)))))

(defvar-keymap fate-review-mode-map
  :parent magit-mode-map
  "RET"     #'fate/review-visit
  "c"       #'fate/review-comment
  "C-c C-c" #'fate/review-comment
  "k"       #'fate/review-delete-draft
  "s"       #'fate/review-submit
  "a"       #'fate/review-send-to-agent
  "t"       #'fate/review-toggle-resolved
  "v"       #'fate/review-toggle-viewed
  "e"       #'fate/review-ediff
  "E"       #'fate/review-ediff
  ;; In Magit these move by section: hunks and files.  Here n and p
  ;; stop at each run of changed lines and file heading, M-n and M-p
  ;; at files only.
  "n"       #'fate/review-next-change
  "p"       #'fate/review-previous-change
  "M-n"     #'fate/review-next-file
  "M-p"     #'fate/review-previous-file
  "]"       #'fate/review-next-thread
  "["       #'fate/review-previous-thread
  ;; Magit's commands for these keys ask for a commit to show.
  "SPC"     #'scroll-up-command
  "S-SPC"   #'scroll-down-command
  "DEL"     #'scroll-down-command
  "+"       #'fate/review-more-context
  "-"       #'fate/review-less-context
  "d"       #'fate/review-description
  "g"       #'fate/review-refresh
  "q"       #'fate/review-quit
  "?"       #'fate/review-menu)

(define-derived-mode fate-review-mode magit-mode "Review"
  "Mode for reviewing a pull-request.

\\{fate-review-mode-map}"
  :interactive nil
  (setq truncate-lines t)
  (setq-local display-line-numbers nil)
  (setq tab-line-format '(:eval (fate/review--tab-line)))
  (setq header-line-format '(:eval (fate/review--header-line)))
  (face-remap-set-base 'tab-line 'header-line) ;two bars that look alike
  (face-remap-add-relative 'header-line :overline nil) ;and as one
  (add-hook 'magit-section-set-visibility-hook #'fate/review--visibility -90 t)
  (add-hook 'magit-refresh-buffer-hook
            (lambda () (fate/review--goto fate-review--where)) nil t)
  (add-hook 'window-size-change-functions #'fate/review--fit nil t)
  (add-hook 'post-command-hook #'fate/review--peek nil t)
  (add-hook 'post-command-hook #'fate/review--see nil t)
  (add-hook 'window-selection-change-functions #'fate/review--catch-up nil t)
  (setq-local redisplay-highlight-region-function
              #'fate/review--highlight-region)
  (setq-local region-extract-function #'fate/review--region-extract)
  ;; Set here as well, for a `defvar' evaluated again keeps the default
  ;; an older version of this file gave it.
  (setq fate-review--threads nil)
  (setq fate-review--news nil)
  (setq fate-review--fetch t)
  (setq fate-review--rendered (make-hash-table :test #'equal)))

(defvar fate-review--hide nil
  "While a file section is inserted, whether to `hide' or `show' it.")

(defvar fate-review--toggled nil
  "The id of the thread that is being resolved or unresolved.")

(defun fate/review--visibility (section)
  "Decide whether SECTION is folded, instead of Magit's cache.
That only knows what was last seen, not what is still to be shown:
a file, or a thread that was just resolved or unresolved."
  (cond ((fate-review-file-section-p section) fate-review--hide)
        ((and fate-review--toggled
              (fate-review-thread-section-p section)
              (equal (plist-get (oref section value) :id)
                     fate-review--toggled))
         (if (plist-get (oref section value) :resolved) 'hide 'show))))

(defun fate/review--open-p (thread)
  "Return non-nil if THREAD is still to be resolved, as no plain comment is."
  (not (or (plist-get thread :resolved) (plist-get thread :plain))))

(defun fate/review--items ()
  "Return the threads, with their draft replies, and the draft threads."
  (let ((drafts (plist-get fate-review--store :drafts)))
    (append
     (mapcar (lambda (thread)
               (if-let* ((reply (seq-find (##equal (plist-get % :thread)
                                                   (plist-get thread :id))
                                          drafts)))
                   (append (list :reply-draft reply) thread)
                 thread))
             fate-review--threads)
     (mapcar (##append '(:draft t) %)
             (seq-remove (##plist-get % :thread) drafts)))))

(defun fate/review--item-file (item)
  "Return the file ITEM can be shown in, at its line, if any."
  (and-let* ((line (plist-get item :line))
             (file (fate/review--file (plist-get item :path)))
             (_(gethash (cons (plist-get item :side) line)
                        (plist-get file :lines))))
    file))

(defun fate/review--path (item)
  "Return the path of the file ITEM, a thread or draft, is shown in."
  (and-let* ((thread (if-let* ((id (plist-get item :thread)))
                         (seq-find (##equal (plist-get % :id) id)
                                   fate-review--threads)
                       item))
             (file (fate/review--item-file thread)))
    (plist-get file :path)))

;;;; Pictures

(defvar fate-review--media (make-hash-table :test #'equal)
  "The pictures of comments: images by address, diagrams by source.
A value is (TYPE . DATA) for `create-image', `pending' or `failed'.")

(defun fate/review--media (body)
  "Return the pictures the comment BODY has, in order.
Each is (image URL) or (mermaid SOURCE)."
  (let ((pos 0) found)
    (while (string-match
            (concat "!\\[[^]\n]*\\](\\([^) \n]+\\)[^)\n]*)"
                    "\\|<img[^>]*?src=\"\\([^\"]+\\)\""
                    "\\|^```mermaid[ \t\r]*\n\\(\\(?:.*\n\\)*?\\)```")
            body pos)
      (setq pos (match-end 0))
      (push (if-let* ((source (match-string 3 body)))
                (list 'mermaid source)
              (list 'image (or (match-string 1 body) (match-string 2 body))))
            found))
    (nreverse found)))

(cl-defgeneric fate/review--image-request (_repo _url)
  "Return (URL . HEADER) to fetch the image at URL of a comment with.
Return nil unless the forge itself keeps it: asking any other host
would tell it who reads the comment, and when."
  nil)

(cl-defmethod fate/review--image-request ((repo forge-github-repository) url)
  (let ((host (url-host (url-generic-parse-url url))))
    (cond ((not (string-prefix-p "https://" url)) nil)
          ((equal host (oref repo githost))
           (cons url (fate/review--auth repo)))
          ((string-suffix-p ".githubusercontent.com" (or host ""))
           (list url)))))

(cl-defmethod fate/review--image-request ((repo forge-gitlab-repository) url)
  ;; An upload is a path in the project, which only a browser that is
  ;; logged in may fetch, but the API hands it out for the token.
  (and (string-match "\\`\\(?:https?://\\([^/]+\\)\\)?/\\(?:.*/\\)?uploads/\\([0-9a-f]+\\)/\\([^?#]+\\)" url)
       (member (match-string 1 url) (list nil (oref repo githost)))
       (cons (fate/review--gitlab-url
              repo (format "/projects/:project/uploads/%s/%s"
                           (match-string 2 url) (match-string 3 url)))
             (fate/review--auth repo))))

(defun fate/review--download (url header then)
  "Fetch URL, sending HEADER if non-nil, and call THEN with the bytes.
Call it with nil if they cannot be had.  Do not wait."
  (let* ((buffer (generate-new-buffer " *fate-review-download*" t))
         (process
          (make-process
           :name "fate-review-download" :buffer buffer :noquery t
           :connection-type 'pipe :coding 'binary
           ;; The address comes out of a comment: it is taken as it is,
           ;; as an address only, and for no more than a picture.
           :command (list "curl" "-sSfLg" "--proto" "=https,http"
                          "--max-filesize" "20000000" "--max-time" "30"
                          "-K" "-" "--url" url)
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (funcall then (and (zerop (process-exit-status process))
                                  (with-current-buffer buffer
                                    (buffer-string))))
               (kill-buffer buffer))))))
    (with-current-buffer buffer
      (set-buffer-multibyte nil))
    ;; The token goes through stdin to keep it out of the process list.
    (process-send-string process (if header
                                     (format "header = \"%s\"\n" header)
                                   "\n"))
    (process-send-eof process)))

(defun fate/review--image (what &rest props)
  "Return the picture WHAT as an image with PROPS, or why there is none."
  (pcase (gethash what fate-review--media)
    (`(,type . ,data)
     ;; Of what is no image `create-image' makes nil, or an error.
     (or (ignore-errors (apply #'create-image data type t props))
         "not a picture Emacs can show"))
    ('pending "loading…")
    (_ "could not be loaded")))

(defun fate/review--peek ()
  "Show the picture point is on in a frame of its own below it, and
no other.  In the buffer a picture would push away what is being read,
when it arrives and whenever it is passed."
  (let ((what (get-text-property (point) 'fate-review-picture))
        (frame " *fate-review-picture*"))
    (if (not what)
        (when (featurep 'posframe)
          (posframe-hide frame))
      (require 'posframe)
      (let* ((image (fate/review--image
                     what
                     :max-width (/ (frame-pixel-width) 2)
                     :max-height (/ (frame-pixel-height) 2)))
             ;; A frame fitted to its buffer is as narrow as it was before.
             (size (and (consp image) (image-size image t))))
        (posframe-show
         frame
         :string (if size (propertize " " 'display image) image)
         :width (and size (ceiling (car size) (frame-char-width)))
         :height (and size (ceiling (cdr size) (frame-char-height)))
         ;; Where the picture is written, not wherever in it point is.
         :position (or (previous-single-property-change
                        (1+ (point)) 'fate-review-picture nil (pos-bol))
                       (point))
         :border-width 1
         :border-color (face-foreground 'shadow nil t)
         :hidehandler #'posframe-hidehandler-when-buffer-switch)))))

(defun fate/review--picture-wanted (repo kind what)
  "Return non-nil if the picture WHAT of KIND is one to show.
If it is not here yet it is fetched or drawn, without waiting."
  (unless (gethash what fate-review--media)
    (let ((done (lambda (value)
                  (puthash what (or value 'failed) fate-review--media)
                  (with-current-buffer (window-buffer)
                    (when (derived-mode-p 'fate-review-mode)
                      (fate/review--peek))))))
      (puthash what
               (condition-case nil
                   (pcase kind
                     ('image
                      (pcase (fate/review--image-request repo what)
                        (`(,url . ,header)
                         (fate/review--download
                          url header
                          (lambda (data)
                            (funcall done (and data (cons nil data)))))
                         'pending)))
                     ('mermaid
                      (when (fboundp 'pele-render-async)
                        (pele-render-async
                         what
                         (lambda (result)
                           (funcall done
                                    (and (plist-get result :ok)
                                         (cons 'svg
                                               (plist-get result :svg))))))
                        'pending)))
                 (error 'failed))
               fate-review--media)))
  (gethash what fate-review--media))

;;;; Comments

(defun fate/review--markdown-ts-p ()
  "Whether `markdown-ts-mode' works.
Without its grammars it would offer to install them."
  (and (fboundp 'markdown-ts-mode)
       (treesit-language-available-p 'markdown)
       (treesit-language-available-p 'markdown-inline)))

(defun fate/review--fontify (body)
  "Return the markdown BODY fontified, with its markup hidden.
By `markdown-ts-mode' where that works, which takes a tenth of the
time for a long description, and else the way Forge does it."
  (let ((text (or (and (fate/review--markdown-ts-p)
                       (ignore-errors
                         (with-current-buffer (fate/review--mode-buffer 'markdown-ts-mode)
                           (setq-local markdown-ts-hide-markup t)
                           (insert body)
                           (font-lock-ensure)
                           (let ((text (buffer-string)))
                             (fate/review--copy-face 0 (length text) text)
                             (remove-text-properties 0 (length text) '(face nil) text)
                             text))))
                  (forge--fontify-markdown body))))
    ;; Links are buttons, or have a keymap, which would take RET from the
    ;; review.
    (remove-list-of-text-properties
     0 (length text) '(button category action keymap mouse-face help-echo) text)
    text))

(defvar fate-review--markdown (make-hash-table :test #'equal)
  "What `fate/review--markdown' returned, by what it was called with.")

(defun fate/review--markdown (body width &optional repo)
  "Return the markdown BODY as it is shown, no wider than WIDTH.
If REPO, where it is from, is given, its pictures are marked with ▨,
for `fate/review--peek' to show them."
  ;; Fontifying a long description takes a second, and the header it is
  ;; in is drawn again after every comment.
  ;; ponytail: never emptied; evict by age if a session ever gets too big.
  (with-memoization (gethash (list body width (and repo t))
                             fate-review--markdown)
    (with-temp-buffer
      (insert (string-trim-right (fate/review--fontify body)))
      (goto-char (point-min))
      ;; The line of a fence is hidden with its end, which here would put
      ;; the first line of the code behind the indentation of its own.
      (while (search-forward "\n" nil t)
        (remove-text-properties (1- (point)) (point) '(invisible nil)))
      (goto-char (point-min))
      ;; What they are is read from BODY, which nothing has filled.
      (pcase-dolist (`(,kind ,what)
                     (and repo (display-graphic-p) (fate/review--media body)))
        (when (and (if (eq kind 'image)
                       (re-search-forward
                        (concat "\\(?:!\\[[^]]*\\](\\|<img[^>]*?\\)?"
                                (regexp-quote what))
                        nil t)
                     (re-search-forward "^```mermaid\\(?:.*\n\\)*?```" nil t))
                   (save-match-data
                     (fate/review--picture-wanted repo kind what)))
          (put-text-property (match-beginning 0) (match-end 0)
                             'fate-review-picture what)
          (save-excursion
            (goto-char (match-beginning 0))
            (insert (propertize "▨ " 'font-lock-face 'shadow
                                'fate-review-picture what)))))
      (fate/review--wrap (buffer-string) width))))

(defun fate/review--insert-comment (author note body width repo old)
  "Insert the comment BODY by AUTHOR, with NOTE, no wider than WIDTH.
Its pictures are marked if REPO, where they are from, is given.
Its suggestions are shown as a diff, of the lines that OLD returns;
OLD is called with the lines above and below the one commented on
that the fence names, as Gitlab's ```suggestion:-1+0 does, or nil."
  (insert (propertize author 'font-lock-face 'forge-post-author)
          " " note "\n"
          (fate/review--markdown
           (replace-regexp-in-string
            "^```suggestion\\(?::-\\([0-9]+\\)\\+\\([0-9]+\\)\\)?[ \t]*\n\
\\(\\(?:.*\n\\)*?\\)```"
            (lambda (fence)
              (let ((above (match-string 1 fence))
                    (below (match-string 2 fence))
                    (new (match-string 3 fence)))
                (concat "```diff\n"
                        (mapconcat (##concat "-" % "\n")
                                   (funcall old
                                            (and above
                                                 (string-to-number above))
                                            (and below
                                                 (string-to-number below))))
                        (mapconcat (##concat "+" % "\n") (string-lines new))
                        "```")))
            body t t)
           width repo)
          "\n\n"))

(defun fate/review--indented (prefix fn)
  "Return what FN inserts, each line after PREFIX on a thread's background.
The indentation is text marked `fate-review-indent', for point, the
highlight and copying to skip.  It is not a `line-prefix': a screen line
takes that from its first character even if that is hidden, so whatever
follows a folded thread would be indented like the thread instead of
like itself."
  (with-temp-buffer
    (funcall fn)
    (goto-char (point-min))
    (while (not (eobp))
      (insert (propertize prefix 'fate-review-indent t))
      ;; From the rule on to the edge of the window.
      (fate/review--add-face (- (point) 2) (min (point-max) (1+ (pos-eol)))
                             'fate-review-thread)
      (forward-line))
    (buffer-string)))

(defun fate/review--goto-thread (section)
  "Move point to the thread SECTION, past its indentation."
  (goto-char (oref section start))
  (skip-chars-forward " ┃"))

(defun fate/review--insert-thread (thread)
  "Insert THREAD, which may also be a draft of one, as a section at point."
  (let* ((repo (forge-get-repository forge-buffer-topic))
         (local (fate/review--local-p))
         (draft (plist-get thread :draft))
         (reply (plist-get thread :reply-draft))
         (comments (plist-get thread :comments))
         (resolved (plist-get thread :resolved))
         (side (plist-get thread :side))
         (line (plist-get thread :line))
         (file (fate/review--item-file thread))
         ;; Below the side it is about, if that leaves enough room.
         (prefix (concat
                  (make-string (if (and (eq side 'new) file
                                        (not (equal (plist-get file :status)
                                                    "A"))
                                        (> (or fate-review--width 0) 160))
                                   (+ 6 (/ fate-review--width 2))
                                 6)
                               ?\s)
                  (propertize "┃ " 'font-lock-face
                              (cond ((or draft reply) 'warning)
                                    (resolved 'shadow)
                                    ('magit-section-heading)))))
         (width (max 20 (- (or fate-review--width 80) (length prefix) 1)))
         ;; The lines a suggestion replaces: those the fence names, or
         ;; else on Github all the thread is about, on Gitlab its last.
         (old (lambda (above below)
                (and-let* ((file)
                           (_(eq side 'new))
                           (line)
                           (lines
                            (cl-loop
                             for n from (cond
                                         (above (- line above))
                                         ((cl-typep repo 'forge-gitlab-repository)
                                          line)
                                         ((or (plist-get thread :start-line)
                                              (nth 2 (plist-get thread :start))
                                              line)))
                             to (+ line (or below 0))
                             collect (nth 3 (gethash (cons 'new n)
                                                     (plist-get file :lines))))))
                  (and (not (memq nil lines)) lines))))
         (start (or (plist-get thread :start-line)
                    (nth (if (eq side 'old) 1 2) (plist-get thread :start))))
         (end (or line (plist-get thread :orig-line)))
         (news (and fate-review--news
                    (gethash (plist-get thread :id) fate-review--news))))
    (magit-insert-section (fate-review-thread-section
                           thread (and resolved (not reply)))
      (magit-insert-heading
        (fate/review--indented
         prefix
         (lambda ()
           (insert
            (cond (draft (propertize "✎ Draft" 'font-lock-face 'warning))
                  (resolved (propertize "✓ Resolved" 'font-lock-face 'shadow))
                  ((propertize "● Thread"
                               'font-lock-face 'magit-section-heading)))
            (propertize
             (concat
              (and comments
                   (format " · %s · %s" (or (caar comments) "(ghost)")
                           (fate/review--count (length comments) "comment")))
              (and start end (/= start end)
                   (format " · lines %s–%s" start end))
              (and (not file)
                   (plist-get thread :path)
                   (format " · %s:%s (outdated)"
                           (plist-get thread :path) (or end ""))))
             'font-lock-face 'shadow)
            (if reply
                (propertize " · ✎ draft reply" 'font-lock-face 'warning)
              "")
            (if news
                (propertize (concat " ✦ " news)
                            'font-lock-face 'fate-review-news
                            'fate-review-news (plist-get thread :id))
              "")
            "\n"))))
      (insert
       (fate/review--indented
        prefix
        (lambda ()
          (when-let* ((_(not line))
                      (hunk (plist-get thread :hunk)))
            (insert (propertize
                     (string-join (last (split-string hunk "\n") 4) "\n")
                     'font-lock-face 'magit-diff-context)
                    "\n\n"))
          (pcase-dolist (`(,author ,created ,body) comments)
            (fate/review--insert-comment
             (or author "(ghost)")
             (propertize (format-time-string "%F %R" (date-to-time created))
                         'font-lock-face 'forge-post-date)
             body width repo old))
          (when-let* ((mine (or reply (and draft thread))))
            (fate/review--insert-comment
             "you" (propertize (if local
                                   "draft, for the agent"
                                 "draft, not sent")
                               'font-lock-face 'warning)
             (plist-get mine :body) width repo old))))))))

(defun fate/review--insert-file (file items hide)
  "Insert FILE as a section, with those of ITEMS that belong into it.
Do not insert its diff yet if HIDE is non-nil."
  (let* ((at (make-hash-table :test #'equal))
         (mine (seq-filter (##eq (fate/review--item-file %) file) items))
         (threads (seq-remove (##plist-get % :draft) mine))
         (open (seq-count #'fate/review--open-p threads))
         (drafts (seq-count (##or (plist-get % :draft)
                                  (plist-get % :reply-draft))
                            mine))
         (lines (plist-get file :lines))
         (fate-review--hide (if hide 'hide 'show)))
    (dolist (item mine)
      (let ((key (cons (plist-get item :side) (plist-get item :line))))
        (puthash key (append (gethash key at) (list item)) at)))
    (magit-insert-section (fate-review-file-section (plist-get file :path)
                                                    hide)
      (magit-insert-heading
        (if (fate/review--viewed-p file)
            (propertize "✓ " 'font-lock-face 'success)
          (propertize "○ " 'font-lock-face 'shadow))
        (propertize (concat (plist-get file :status) " "
                            (and (equal (plist-get file :status) "R")
                                 (concat (plist-get file :old-path) " → "))
                            (plist-get file :path))
                    'font-lock-face 'magit-diff-file-heading)
        (propertize (format "  +%d" (plist-get file :added))
                    'font-lock-face 'magit-diffstat-added)
        (propertize (format " −%d" (plist-get file :removed))
                    'font-lock-face 'magit-diffstat-removed)
        (and threads
             (propertize (format "  %d open of %s" open
                                 (fate/review--count (length threads)
                                                     "thread"))
                         'font-lock-face 'shadow))
        (and (> drafts 0)
             (propertize (format "  ✎ %d" drafts) 'font-lock-face 'warning))
        (and-let* ((reason (fate/review--fold-reason file)))
          (propertize (concat "  " reason) 'font-lock-face 'shadow)))
      (magit-insert-section-body
        (cond
          ((plist-get file :binary)
           (insert (if (eq (plist-get file :generated) t)
                       "      (no diff, see .gitattributes)\n"
                     "      (binary file)\n")))
          ((plist-get file :submodule)
           (insert "      (submodule " (plist-get file :submodule) ")\n"))
          ((= 0 (hash-table-count lines))
           (insert "      (no changes to the content)\n"))
          (t
           (let (row)
             (cl-flet ((threads ()
                         (dolist (key (list (cons 'old (car row))
                                            (cons 'new (cdr row))))
                           (mapc #'fate/review--insert-thread
                                 (gethash key at)))))
               (pcase-dolist (`(,text ,this ,cont) (fate/review--rows file))
                 (unless cont
                   (threads)
                   (setq row this))
                 (insert
                  (propertize
                   text 'fate-review-row row
                   ;; Context is on both sides, and the same on both;
                   ;; or outside git's diff.
                   'fate-review-change
                   (and row
                        (not (and (car row) (cdr row)
                                  (memq (car (gethash (cons 'old (car row))
                                                      lines))
                                        '(?\s nil))))))
                  "\n"))
               (threads)))))
        (insert "\n")))))

(defun fate/review--insert-description ()
  "Insert the description: its first lines, and the others folded."
  (when-let* ((pullreq forge-buffer-topic)
              (body (oref pullreq body))
              (_(not (string-blank-p body)))
              (lines (split-string (string-trim body) "\n")))
    (let* ((pictures (length (fate/review--media body)))
           (show (lambda (lines)
                   (insert (fate/review--markdown
                            (string-trim (string-join lines "\n"))
                            (or fate-review--width 80)
                            (forge-get-repository pullreq))
                           "\n")))
           ;; Three lines that say something; a few more are not folded.
           ;; ponytail: cut where the text is, not where markdown allows,
           ;; so a fence or a table that begins up here is drawn in two
           ;; halves.  Fontify it whole and cut that if it ever shows; it
           ;; costs 0.2 s for a long description each time one is opened.
           (shown (cl-loop for line in lines
                           for n from 1
                           count (not (string-blank-p line)) into said
                           when (= said 3) return n))
           (more (and shown (length> lines (+ shown 3)) (nthcdr shown lines))))
      (magit-insert-section (fate-review-description)
        (magit-insert-heading
          (propertize "Description" 'font-lock-face 'magit-section-heading)
          (propertize
           (concat " · " (fate/review--count (length lines) "line")
                   (and (> pictures 0)
                        (concat " · " (fate/review--count pictures "picture"))))
           'font-lock-face 'shadow))
        (funcall show (butlast lines (length more)))
        (when more
          (magit-insert-section (fate-review-description-more nil t)
            (magit-insert-heading
              (propertize
               (format "… %d more lines, %s to read them" (length more)
                       (substitute-command-keys
                        "\\<fate-review-mode-map>\\[fate/review-description]"))
               'font-lock-face 'shadow))
            ;; Not fontified until it is looked at.
            (magit-insert-section-body (funcall show more))))
        (insert "\n")))))

(defun fate/review--section (type &optional value)
  "Return the top-level section of TYPE, and with VALUE if non-nil."
  (seq-find (##and (eq (oref % type) type)
                   (or (not value) (equal (oref % value) value)))
            (oref magit-root-section children)))

(defun fate/review--find-row (section pred)
  "Return where the first diff line in SECTION is whose row PRED accepts."
  (save-excursion
    (goto-char (oref section start))
    (and-let* ((match (text-property-search-forward
                       'fate-review-row nil
                       (lambda (_ row) (and row (funcall pred row)))))
               (_(< (prop-match-beginning match) (oref section end))))
      (prop-match-beginning match))))

(defun fate/review--where ()
  "Return what point is on, for `fate/review--goto'."
  (let* ((file (fate/review--file-section))
         ;; Below a line, as in a thread, that line: the thread may go.
         (row (and file
                   (if (get-text-property (pos-bol) 'fate-review-row)
                       (pos-bol)
                     (let ((end (previous-single-property-change
                                 (pos-bol) 'fate-review-row nil (oref file start))))
                       (and (> end (oref file start))
                            (save-excursion (goto-char (1- end)) (pos-bol)))))))
         ;; How far down the window it is, to redraw it right there.
         (down (lambda (pos)
                 (and-let* ((pos)
                            (window (get-buffer-window))
                            (_(pos-visible-in-window-p pos window)))
                   (with-selected-window window
                     (count-screen-lines (window-start) pos))))))
    (list (and file (oref file value))
          (plist-get (fate/review--thread-at-point) :id)
          (and row (get-text-property row 'fate-review-row))
          (current-column)
          (funcall down (pos-bol))
          (funcall down row))))

(defun fate/review--goto (where)
  "Move point back to WHERE it was: the same thread, or line of the diff,
and as far down the window.  A thread that is gone leaves the line it was
on, and a line that is gone the next one.  Magit only gets as far as the
section, which here is a whole file."
  (pcase-let* ((`(,path ,id ,row ,column ,down ,row-down) where)
               (file (and path (fate/review--section 'fate-review-file-section
                                                     path)))
               (thread nil))
    (when id
      (magit-map-sections
       (lambda (section)
         (when (and (fate-review-thread-section-p section)
                    (equal (plist-get (oref section value) :id) id))
           (setq thread section)))))
    (if thread
        (fate/review--goto-thread thread)
      (if-let* ((pos (and file row
                          (or (fate/review--find-row file (##equal % row))
                              (fate/review--find-row
                               file (##if-let* ((new (cdr row)))
                                        (>= (or (cdr %) -1) new)
                                      (>= (or (car %) -1) (car row))))))))
          (progn (goto-char pos)
                 (if id
                     (setq down (or row-down down))
                   (move-to-column column)))
        (when file
          (goto-char (oref file start)))))
    ;; What was being read stays where it was on the screen, however
    ;; much has come or gone above it.
    (when-let* ((down)
                (window (get-buffer-window)))
      (set-window-point window (point))
      (with-selected-window window
        (recenter down)))))

(defun fate/review--render-pending (buffer)
  "Show the diff of one more file in BUFFER, and then of the next.
Rendering everything at once makes opening a big pull-request slow.
It waits for a pause in what is typed: a file can take a few tenths of
a second, in which no key is answered."
  (when (buffer-live-p buffer)
    ;; Through its window, if any, for that has a point of its own.
    (with-selected-window (or (get-buffer-window buffer t) (selected-window))
      (with-current-buffer buffer
        (when (consp fate-review--pending)
          (unless (or (input-pending-p)
                      (and-let* ((idle (current-idle-time)))
                        (< (float-time idle) 0.3)))
            (when-let* ((section (fate/review--section
                                  'fate-review-file-section
                                  (pop fate-review--pending)))
                        (_(oref section hidden)))
              ;; Right after it point would end up before what is
              ;; inserted, that is in this file instead of the next.
              (let ((after (= (point) (oref section end))))
                (magit-section-show section)
                (when after
                  (goto-char (oref section end))))))
          (when fate-review--pending
            (run-with-timer 0.02 nil
                            #'fate/review--render-pending buffer)))))))

(defun fate/review--bar (left right)
  "Return a bar with the strings LEFT at its left and RIGHT at its right.
Both are lists, of which nil is left out."
  ;; With a space of its own, so that the two never touch.
  (let ((right (concat " " (string-join (delq nil right)
                                        (propertize " · " 'face 'shadow)))))
    (concat (propertize " " 'display '(space :align-to 0))
            (string-join (delq nil left) (propertize " · " 'face 'shadow))
            (propertize " " 'display
                        `(space :align-to (- right ,(1+ (string-width right)))))
            right)))

(defun fate/review--tab-line ()
  "Return the tab line: what the pull-request is, and how big.
It stays in sight, above the header line, while the buffer scrolls."
  (let* ((files fate-review--files)
         (right
          (list (format "viewed %d/%s"
                        (seq-count #'fate/review--viewed-p files)
                        (fate/review--count (length files) "file"))
                (concat
                 (propertize
                  (format "+%d" (apply #'+ (mapcar (##plist-get % :added)
                                                   files)))
                  'face 'magit-diffstat-added)
                 " "
                 (propertize
                  (format "−%d" (apply #'+ (mapcar (##plist-get % :removed)
                                                   files)))
                  'face 'magit-diffstat-removed)))))
    (with-slots (slug title author head-ref base-ref) forge-buffer-topic
      (cl-flet ((bar (title)
                  (fate/review--bar
                   (list (concat (propertize slug 'face 'magit-dimmed) " "
                                 (propertize title 'face 'bold))
                         author
                         (concat (propertize (or head-ref "a deleted branch")
                                             'face 'magit-branch-remote)
                                 ;; Local changes since HEAD are on it.
                                 (and (not (equal base-ref "HEAD"))
                                      (concat
                                       (propertize " → " 'face 'shadow)
                                       (propertize (or base-ref "?")
                                                   'face 'magit-branch-remote)))))
                   right)))
        ;; The title is what gives way in a narrow window.
        (bar (truncate-string-to-width
              title (max 8 (- (window-width) (string-width (bar "")) 1))
              nil nil "…"))))))

(defun fate/review--hunk-name (pos start)
  "Return the name of the hunk of the line at POS, not looking before START."
  (let ((p (min (1+ pos) (point-max))) name)
    (while (and (> p start)
                (not (setq name (get-text-property (1- p) 'fate-review-name))))
      (setq p (previous-single-property-change p 'fate-review-name nil start)))
    name))

(defun fate/review--header-line (&optional pos)
  "Return the header line: how the pull-request stands and, at its right,
what is left to do in it.  Once the heading of the file at the top of
the window, or at POS, has scrolled out of sight, that heading is shown
instead of how the pull-request stands."
  (let* ((pos (or pos (window-start)))
         (section (fate/review--file-section pos))
         (status fate-review--status)
         (open (seq-count #'fate/review--open-p fate-review--threads))
         (drafts (length (plist-get fate-review--store :drafts))))
    (fate/review--bar
     (if (and section (> pos (oref section start)))
         (list
          ;; As it is in the buffer, but for what Magit put on it.
          (let ((heading (save-excursion
                           (goto-char (oref section start))
                           (buffer-substring (point) (pos-eol)))))
            (remove-list-of-text-properties
             0 (length heading) '(magit-section keymap) heading)
            heading)
          ;; And the name of the hunk there, which its band may not say.
          (and-let* ((name (fate/review--hunk-name pos (oref section start))))
            (let ((name (copy-sequence name)))
              ;; A header line knows `face', not `font-lock-face'.
              (dotimes (i (length name))
                (put-text-property i (1+ i) 'face
                                   (get-text-property i 'font-lock-face name)
                                   name))
              (concat (propertize "⋯ " 'face 'shadow) name)))
          (propertize
           (format "%d/%d"
                   (1+ (seq-position fate-review--files (oref section value)
                                     (##equal (plist-get %1 :path) %2)))
                   (length fate-review--files))
           'face 'shadow))
       (if (fate/review--local-p)
           (list (format "working tree as of %s"
                         (format-time-string
                          "%H:%M" (oref forge-buffer-topic taken)))
                 (propertize (substitute-command-keys
                              "\\<fate-review-mode-map>\\[fate/review-refresh] \
reads it again")
                             'face 'shadow))
	 (with-slots (state draft-p) forge-buffer-topic
		     (list (format "%s%s" state (if draft-p ", draft" ""))
			   (pcase (plist-get status :ci)
			     ('success (propertize "✓ CI" 'face 'success))
			     ('failed (propertize "✗ CI" 'face 'error))
			     ('running (propertize "● CI" 'face 'warning)))
			   (and-let* ((names (plist-get status :approved)))
			     (propertize (concat "✓ " (string-join names ", "))
					 'face 'success))
			   (and-let* ((names (plist-get status :changes)))
			     (propertize (concat "✗ " (string-join names ", "))
					 'face 'error))
			   (and-let* ((names (seq-difference
					      fate-review--reviewers
					      (append (plist-get status :approved)
						      (plist-get status :changes)))))
			     (concat (propertize "waiting on " 'face 'shadow)
				     (string-join names ", ")))))))
     (list (unless (fate/review--local-p)
             (concat
              (and fate-review--fetch
                   (plist-member fate-review--store :threads)
                   (propertize "↻ " 'face 'shadow))
              (cond ((and fate-review--fetch
                          (not (plist-member fate-review--store :threads)))
                     (propertize "fetching threads…" 'face 'shadow))
                    ((> open 0)
                     (propertize (fate/review--count open "open thread")
				 'face 'warning))
                    ((propertize "no open threads" 'face 'shadow)))
              (and fate-review--news
                   (> (hash-table-count fate-review--news) 0)
                   (propertize (format " · ✦%d"
                                       (hash-table-count fate-review--news))
                               'face 'fate-review-news))))
           (and (> drafts 0)
                (propertize (format (if (fate/review--local-p)
                                        "✎ %d for the agent"
                                      "✎ %d to submit")
                                    drafts)
                            'face 'warning))
           (substitute-command-keys
            "\\<fate-review-mode-map>\\[fate/review-menu] keys")))))

(defun fate/review--me (repo)
  "Return the user name of whoever reviews on the forge of REPO, if known."
  (ignore-errors
    (let ((host (oref repo apihost)))
      (if (cl-typep repo 'forge-gitlab-repository)
          (ghub--username host 'gitlab)
        (ghub--username host)))))

(defun fate/review--fetched (pullreq threads revs)
  "Show THREADS, just fetched, keep them, and say briefly what is new.
REVS are the base and head PULLREQ was at before they were fetched."
  (let ((old fate-review--news)
        (first (not (plist-member fate-review--store :seen)))
        (now (list (oref pullreq base-rev) (oref pullreq head-rev))))
    (when first
      ;; Nothing is new the first time, it is all there is.
      (fate/review--store-put :seen (mapcar #'fate/review--fingerprint threads)))
    (unless (and (equal threads (plist-get fate-review--store :threads))
                 (equal now (plist-get fate-review--store :revs)))
      (fate/review--store-put :threads threads)
      (fate/review--store-put :revs now))
    (fate/review--set-threads threads)
    (let* ((pushed (and (not (equal revs now))
                        (fate/review--commits-p (cadr revs))
                        (magit-git-string "rev-list" "--count"
                                          (concat (cadr revs) ".." (cadr now)))))
           (said (string-join
                  (delete "" (delq nil
                                   (list (and (not first)
                                              (fate/review--news-summary old))
                                         (and pushed (not (equal pushed "0"))
                                              (concat "pushed "
                                                      (fate/review--count
                                                       (string-to-number pushed)
                                                       "commit"))))))
                  ", ")))
      (unless (string-empty-p said)
        (message "%s: %s" (oref pullreq slug) said)))))

(defun fate/review--fetch-threads (repo pullreq)
  "Fetch the review threads of PULLREQ and show them once they are here.
Until then the diff can be read, which is all some reviews need."
  (let* ((buffer (current-buffer))
         (fetch (setq fate-review--fetch (list pullreq)))
         (revs (list (oref pullreq base-rev) (oref pullreq head-rev)))
         (drawing t)
         (done
          (lambda (threads &optional failure)
            (fate/review--in buffer
              ;; Unless they were asked for again in the meantime.
              (when (eq fate-review--fetch fetch)
                (setq fate-review--fetch nil)
                (let ((moved (not (equal revs (list (oref pullreq base-rev)
                                                    (oref pullreq head-rev)))))
                      (same (equal threads fate-review--threads)))
                  (when moved
                    (clrhash fate-review--rendered))
                  (if failure
                      (message "Cannot fetch review threads: %s"
                               (if (stringp failure)
                                   failure
                                 (format "%S" failure)))
                    (fate/review--fetched pullreq threads revs))
                  (cond (drawing) ;answered at once, the caller draws
                        ((or moved (not (or failure same)))
                         (fate/review--refresh))
                        ((force-mode-line-update)))))))))
    (condition-case err
        (fate/review--threads repo pullreq done
                              (lambda (err) (funcall done nil err)))
      (error (funcall done nil (error-message-string err))))
    (setq drawing nil)))

(defun fate-review-refresh-buffer ()
  (let* ((local (fate/review--local-p))
         (pullreq (cond ((not local) (closql-reload forge-buffer-topic))
                        ;; g takes the working tree as it is now.
                        ((eq fate-review--fetch t)
                         (setq fate-review--fetch nil)
                         (fate/review--local-update forge-buffer-topic))
                        (forge-buffer-topic)))
         (repo (forge-get-repository pullreq))
         (revs (list (oref pullreq base-rev) (oref pullreq head-rev)))
         (buffer (current-buffer))
         (width (1- (window-body-width (get-buffer-window nil t))))
         (old (and (not (eq fate-review--pending 'unset)) magit-root-section))
         ;; Folded only until their turn comes, not by the user.
         (waiting (and (consp fate-review--pending) fate-review--pending))
         (current (car fate-review--where))
         (budget 150))
    (setq forge-buffer-topic pullreq)
    ;; Of the rows Forge keeps, (ID LOGIN NAME), only who it is.
    (setq fate-review--reviewers (mapcar #'cadr (oref pullreq review-requests)))
    (unless (and (eql width fate-review--width)
                 (equal revs (gethash :revs fate-review--rendered)))
      (setq fate-review--width width)
      (clrhash fate-review--rendered)
      (puthash :revs revs fate-review--rendered))
    (setq fate-review--store (fate/review--read-store))
    (when (eq fate-review--pending 'unset)
      ;; Shown at once as last fetched, while they are fetched again.
      (setq fate-review--me (fate/review--me repo))
      (setq fate-review--status (plist-get fate-review--store :status))
      (fate/review--set-threads
       (if (equal (plist-get fate-review--store :revs)
                  (list (oref pullreq base-rev) (oref pullreq head-rev)))
           (plist-get fate-review--store :threads)
         ;; Placed on lines of other commits, so by their file only.
         (mapcar (##plist-put (copy-sequence %) :line nil)
                 (plist-get fate-review--store :threads)))))
    (when (eq fate-review--fetch t)
      ;; If this fails so does fetching the threads, which says so.
      (ignore-errors
        (fate/review--status repo pullreq
                             (lambda (status)
                               (fate/review--in buffer
                                 (unless (equal status fate-review--status)
                                   (setq fate-review--status status)
                                   (fate/review--store-put :status status))
                                 (force-mode-line-update)))))
      (fate/review--fetch-threads repo pullreq))
    (setq fate-review--files (fate/review--diff pullreq))
    (setq fate-review--pending nil)
    (let* ((items (fate/review--items))
           (other (seq-remove #'fate/review--item-file items)))
      (magit-insert-section (fate-review-root)
        (fate/review--insert-description)
        (dolist (file fate-review--files)
          ;; Files stay as they were, folded or not, but only the first
          ;; few are shown right away, the others by and by.
          (let* ((path (plist-get file :path))
                 (was (and old (seq-find (##equal (oref % value) path)
                                         (oref old children))))
                 (fold (if (and was (not (member path waiting)))
                           (oref was hidden)
                         (or (fate/review--viewed-p file)
                             (fate/review--fold-reason file))))
                 ;; The first file is shown right away, whatever its size.
                 (later (and (not fold)
                             ;; What was rendered before costs nothing.
                             (not (consp (gethash path fate-review--rendered)))
                             (prog1 (<= budget 0)
                               (decf budget (hash-table-count
                                             (plist-get file :lines))))
                             ;; Point is to stay where it is.
                             (not (equal path current)))))
            (when later
              (push path fate-review--pending))
            (fate/review--insert-file file items (or fold later))))
        (when other
          (magit-insert-section (fate-review-other)
            (magit-insert-heading "Threads outside this diff")
            (mapc #'fate/review--insert-thread other)))))
    (when fate-review--pending
      (setq fate-review--pending (nreverse fate-review--pending))
      (run-with-timer 0.02 nil #'fate/review--render-pending buffer))))

(defun fate/review--fit (window)
  "Render the diffs again if the width of WINDOW is not what they are for.
Lines are not wrapped, so in a narrower window the right column, or
part of it, would be out of sight."
  (let ((buffer (window-buffer window)))
    (when (and (window-live-p window)
               fate-review--width
               (/= fate-review--width (1- (window-body-width window))))
      ;; Not while the window is still being dragged or laid out.
      (run-with-idle-timer
       0.2 nil
       (lambda ()
         (when (and (window-live-p window)
                    (eq (window-buffer window) buffer))
           (with-selected-window window
             (when (/= fate-review--width (1- (window-body-width)))
               (fate/review--refresh)))))))))

(defun fate/review--refresh ()
  "Refresh the buffer, keeping point on the diff line or thread it is on.
When Magit calls the refresh function the buffer is empty already."
  (setq fate-review--where (fate/review--where))
  (magit-refresh-buffer))

(defun fate/review--update (&optional path id)
  "Show a local change to the file at PATH, then go to the thread ID.
Only that file is redrawn, which is instant however big the
pull-request is.  Without PATH refresh the whole buffer."
  (if-let* ((section (and path (fate/review--section
                                'fate-review-file-section path))))
      (let* ((where (fate/review--where))
             (parent (oref section parent))
             (lineage (magit-section-lineage parent t))
             (magit-insert-section--parent parent)
             (inhibit-read-only t))
        (save-excursion
          (goto-char (oref section start))
          ;; Else sections that end here would not grow to hold the new one.
          (dolist (ancestor lineage)
            (set-marker-insertion-type (oref ancestor end) t))
          (delete-region (oref section start) (oref section end))
          (fate/review--insert-file (fate/review--file path)
                                    (fate/review--items)
                                    (oref section hidden))
          (dolist (ancestor lineage)
            (set-marker-insertion-type (oref ancestor end) nil)))
        (oset parent children
              (sort (delq section (oref parent children))
                    (lambda (a b) (< (oref a start) (oref b start)))))
        (fate/review--goto where))
    (fate/review--refresh))
  (when id
    (fate/review--goto (list nil id))))

;;;###autoload
(defun fate/review (pullreq)
  "Review PULLREQ: its changes side by side, with the review threads."
  (interactive
   (list (or (forge-current-pullreq)
             (forge-get-pullreq (forge-read-pullreq "Review pull-request")))))
  (unless (ignore-errors (require 'codediff-core) (codediff--load) t)
    (user-error "Reviewing needs codediff, see https://github.com/braineo/codediff"))
  (let* ((repo (forge-get-repository pullreq))
         (default-directory (or (forge-get-worktree repo)
                                (user-error "No local clone of %s"
                                            (oref repo slug))))
         (winconf (current-window-configuration)))
    (fate/review--sync
     pullreq
     (lambda (pullreq)
       (fate/review--range pullreq)     ;fail before there is a buffer
       ;; Magit carries the section at point over as the previous
       ;; section, but cannot repaint a section of another buffer in
       ;; the new one.
       (let (;; Two columns of code need all the width there is.
             (magit-display-buffer-function
              (lambda (buffer)
                (display-buffer buffer '(display-buffer-full-frame)))))
         (with-temp-buffer
           (magit-setup-buffer #'fate-review-mode nil
             :buffer (format "*forge-review: %s %s*"
                             (oref repo slug) (oref pullreq slug))
             :directory default-directory
             (forge-buffer-topic pullreq)
             (fate-review--winconf winconf))))))))

(defun fate/review--sync (pullreq then)
  "Call THEN with PULLREQ once its commits are in this clone.
They are what Forge knew when it last pulled; the review follows
where the forge says the pull-request is now once it is open.  The
remote is fetched first only if the commits are not here."
  (let ((repo (forge-get-repository pullreq)))
    (unless (oref pullreq head-rev)
      (fate/review--fill-revs repo pullreq))
    (if (fate/review--commits-p (oref pullreq base-rev)
                                (oref pullreq head-rev))
        (funcall then pullreq)
      ;; A failed fetch is reported by THEN not finding the commits.
      (fate/review--git-fetch repo (lambda () (funcall then pullreq))))))

(defun fate/review--commits-p (&rest revs)
  "Return non-nil if REVS are all commits in this clone, or nil."
  (seq-every-p (##or (null %) (magit-commit-p %)) revs))

(defun fate/review--git-fetch (repo then)
  "Fetch the remote of REPO, then call THEN in this directory."
  (let ((dir (or (forge-get-worktree repo) default-directory)))
    (set-process-sentinel
     (let ((default-directory dir))
       (magit-run-git-async "fetch" (oref repo remote)))
     (lambda (process event)
       (magit-process-sentinel process event)
       (when (eq (process-status process) 'exit)
         (let ((default-directory dir))
           (funcall then)))))))

;;;; Local changes

;; Changes of one's own, not pushed or not even committed, are reviewed
;; the same way: as if they were a pull-request from BASE to a commit
;; of the working tree.  That commit is made with a copy of the index,
;; so the one that is staged is left alone, and with a fixed author and
;; date, so the same tree is the same commit.  There is no forge to send
;; the comments to; they go to a code agent instead.

(defun fate/review--snapshot ()
  "Return a commit of the working tree as it is, untracked files included.
Ignored files are not, as git does not see them."
  (let* ((index (make-temp-name
                 (expand-file-name "fate-review-index" temporary-file-directory)))
         (process-environment
          (append (list (concat "GIT_INDEX_FILE=" index)
                        "GIT_AUTHOR_NAME=fate-review"
                        "GIT_AUTHOR_EMAIL=fate-review@localhost"
                        "GIT_AUTHOR_DATE=@0 +0000"
                        "GIT_COMMITTER_NAME=fate-review"
                        "GIT_COMMITTER_EMAIL=fate-review@localhost"
                        "GIT_COMMITTER_DATE=@0 +0000")
                  process-environment)))
    (unwind-protect
        (progn
          ;; Copied, git trusts what it knows of the files that did not
          ;; change since: else it reads them all.
          (when-let* ((real (expand-file-name "index" (magit-gitdir)))
                      (_(file-exists-p real)))
            (copy-file real index))
          (or (and (magit-git-success "add" "--all")
                   (magit-git-string "commit-tree" (magit-git-string "write-tree")
                                     "-p" "HEAD" "-m" "Working tree"))
              (user-error "Cannot take a snapshot of the working tree: %s"
                          (magit-git-string "status" "--short"))))
      (when (file-exists-p index)
        (delete-file index)))))

(defun fate/review--local-update (local)
  "Point LOCAL at its base and at the working tree as they are now."
  (oset local base-rev (or (magit-rev-parse (concat (oref local base-ref)
                                                    "^{commit}"))
                           (user-error "No commit %s" (oref local base-ref))))
  (oset local head-rev (fate/review--snapshot))
  (oset local taken (current-time))
  local)

;;;###autoload
(defun fate/review--catch-up (window)
  "Show the working tree as it is now on coming back to a local review.
Edits made meanwhile, in Emacs or by an agent, are shown without g."
  (with-current-buffer (window-buffer window)
    (when (and (eq window (selected-window)) (fate/review--local-p))
      (when-let* ((head (ignore-errors (fate/review--snapshot))))
        (oset forge-buffer-topic taken (current-time))
        (if (equal head (oref forge-buffer-topic head-rev))
            (force-mode-line-update)
          (oset forge-buffer-topic head-rev head)
          (fate/review--refresh))))))

;;;###autoload
(defun fate/review-local (base)
  "Review the changes of the working tree since BASE, committed or not.
BASE is the upstream of the branch, so what is not pushed yet is
reviewed with what is not committed, else HEAD.  With a prefix
argument, ask for BASE.  Comments go to a code agent; see
`fate/review-agent'."
  (interactive
   (list (if current-prefix-arg
             (magit-read-branch-or-commit "Review changes since"
                                          (magit-get-upstream-branch))
           (or (magit-get-upstream-branch) "HEAD"))))
  (unless (ignore-errors (require 'codediff-core) (codediff--load) t)
    (user-error "Reviewing needs codediff, see https://github.com/braineo/codediff"))
  (let* ((default-directory (or (magit-toplevel)
                                (user-error "Not in a git repository")))
         (branch (magit-get-current-branch))
         (local (fate-review-local
                 :base-ref base :head-ref (or branch "HEAD")
                 :number (concat "local-" (string-replace
                                           "/" "-" (format "%s-%s"
                                                           (or branch "HEAD")
                                                           base)))
                 :title (if (equal base "HEAD")
                            "Uncommitted changes"
                          (let ((n (string-to-number
                                    (magit-git-string "rev-list" "--count"
                                                      (concat base "..HEAD")))))
                            (if (= n 0)
                                "Uncommitted changes"
                              (format "%s and uncommitted changes"
                                      (fate/review--count n "commit")))))))
         (winconf (current-window-configuration))
         (magit-display-buffer-function
          (lambda (buffer) (display-buffer buffer '(display-buffer-full-frame)))))
    (fate/review--local-update local)   ;fail before there is a buffer
    (magit-setup-buffer #'fate-review-mode nil
      :buffer (format "*forge-review: %s local*"
                      (file-name-nondirectory
                       (directory-file-name default-directory)))
      :directory default-directory
      (forge-buffer-topic local)
      (fate-review--winconf winconf))))

(defun fate/review-quit ()
  "Bury the review and go back to the windows there were before it."
  (interactive)
  (let ((winconf fate-review--winconf))
    (bury-buffer)
    (when (window-configuration-p winconf)
      (set-window-configuration winconf))))

;;; Point

(defun fate/review--thread-at-point ()
  (let ((section (magit-current-section)))
    (and (fate-review-thread-section-p section)
         (oref section value))))

(defun fate/review--file-section (&optional pos)
  (let ((section (magit-section-at pos)))
    (while (and section (not (fate-review-file-section-p section)))
      (setq section (oref section parent)))
    section))

(defun fate/review--file (path)
  (seq-find (##equal (plist-get % :path) path) fate-review--files))

(defun fate/review--side-at (pos)
  "Return the side of the diff POS is on, if it is on a line of one."
  (save-excursion
    (goto-char pos)
    (and (get-text-property (pos-bol) 'fate-review-row)
         ;; At the end of a line, by what it ends with.
         (if (get-text-property (if (and (eolp) (not (bolp))) (1- pos) pos)
                                'fate-review-right)
             'new
           'old))))

(defun fate/review--side-number (side)
  "Return the number of the line shown on SIDE of the line at point, if any."
  (and-let* ((row (get-text-property (pos-bol) 'fate-review-row)))
    (if (eq side 'old) (car row) (cdr row))))

(defun fate/review--row (pos &optional side)
  "Return (FILE SIDE LINE) for the diff line shown at POS.
SIDE is the one POS is on, or optional SIDE, if it shows a line there."
  (save-excursion
    (goto-char pos)
    (and-let* ((row (get-text-property (pos-bol) 'fate-review-row))
               (section (fate/review--file-section pos))
               (side (or side (fate/review--side-at pos)))
               (side (cond ((and (eq side 'new) (cdr row)) 'new)
                           ((car row) 'old)
                           ('new))))
      (list (fate/review--file (oref section value))
            side
            (fate/review--side-number side)))))

;;; Region

(defun fate/review--region-side (beg end)
  "Return the side whose code a region from BEG to END selects, if any.
Within one line a region is the text it covers, as anywhere.  Over
several lines of a diff that would be both columns and their line
numbers, so there it is the whole lines of the side point is on."
  (and (not (bound-and-true-p rectangle-mark-mode))
       (save-excursion (goto-char beg) (< (pos-eol) end))
       (or (fate/review--side-at (point))
           (fate/review--side-at (if (= (point) beg) end beg)))))

(defun fate/review--region-lines (beg end side fn)
  "Call FN on each line from BEG to END that shows a line on SIDE."
  (save-excursion
    (goto-char beg)
    (while (< (point) end)
      (when (fate/review--side-number side)
        (funcall fn))
      (forward-line))))

(defun fate/review--highlight-region (start end window rol)
  "Highlight only the code the region selects, if it selects one side."
  (if-let* ((side (fate/review--region-side start end)))
      (progn
        ;; ponytail: made anew on each redisplay; keep them while START,
        ;; END and SIDE are the same if selecting thousands of lines lags.
        (magit-section--unhighlight-region rol)
        (fate/review--region-lines
         start end side
         (lambda ()
           (when-let* ((right (text-property-any (pos-bol) (pos-eol)
                                                 'fate-review-right t))
                       ;; The code begins after the line number.
                       (gutter (text-property-any
                                (if (eq side 'old) (pos-bol) (1+ right))
                                (pos-eol) 'fate-review-code t))
                       ;; On the right up to the edge of the window,
                       ;; which takes the newline.
                       (ov (make-overlay (1+ gutter)
                                         (if (eq side 'old)
                                             right
                                           (min (1+ (pos-eol)) (point-max))))))
             (overlay-put ov 'face 'region)
             (overlay-put ov 'window window)
             (push ov magit-section--region-overlays))))
        nil)
    (magit-section--highlight-region start end window rol)))

(defun fate/review--region-extract (method)
  "Return only the code the region selects, if it selects one side.
The lines are as they are in the file, not wrapped, cut or padded."
  (let* ((beg (region-beginning))
         (end (region-end))
         (side (and (not method) (fate/review--region-side beg end)))
         last lines)
    (when side
      (fate/review--region-lines
       beg end side
       (lambda ()
         (let ((n (fate/review--side-number side))
               (file (fate/review--file
                      (oref (fate/review--file-section) value))))
           ;; A wrapped line is shown on several.
           (unless (or (invisible-p (pos-bol))
                       (equal last (cons file n)))
             (setq last (cons file n))
             (push (nth 3 (gethash (cons side n) (plist-get file :lines)))
                   lines))))))
    (cond
      (lines (string-join (nreverse lines) "\n"))
      ;; A comment as it was written, not as it is indented here.
      ((and (not method)
            (not (bound-and-true-p rectangle-mark-mode))
            (text-property-any beg end 'fate-review-indent t))
       (let (parts)
         (fate/review--runs 'fate-review-indent beg end nil
                            (lambda (b e indent)
                              (unless indent
                                (push (buffer-substring-no-properties b e)
                                      parts))))
         (apply #'concat (nreverse parts))))
      ((funcall (default-value 'region-extract-function) method)))))

;;; Drafts

(defun fate/review--write (target header &optional body)
  "Pop up a buffer to write TARGET in, below the diff so that stays visible.
For local changes a plain one, as there is no forge to post to."
  (let ((display-buffer-overriding-action
         '(display-buffer-below-selected (window-height . 0.3))))
    (if (fate/review--local-p)
        (let ((review (current-buffer))
              (winconf (current-window-configuration)))
          (pop-to-buffer (generate-new-buffer "*review-comment*"))
          ;; As `forge-post-mode' would, which this config bases on it.
          (if (fate/review--markdown-ts-p) (markdown-ts-mode) (gfm-mode))
          (fate-review-note-mode)
          (setq-local fate-review--target target
                      forge--pre-post-buffer review
                      forge--pre-post-winconf winconf
                      header-line-format header)
          (when body (insert body)))
      (forge--setup-post-buffer forge-buffer-topic #'fate/review--save
				(format "%%i;review-%s" (or (plist-get target :id) "summary"))
				(string-replace "%" "%%" header)
				`((fate-review--target ,target))
				(lambda ()
				  (when (and body (= (point-min) (point-max)))
				    (insert body)))))))

(defun fate/review--edit-draft (draft header)
  (fate/review--write
   draft
   (if (fate/review--local-p)
       (format "%s — C-c C-c saves a draft, C-c C-k cancels" header)
     (format "%s of %s — C-c C-c saves a draft, C-u C-c C-c posts right away"
             header (oref forge-buffer-topic slug)))
   (plist-get draft :body)))

(defvar-keymap fate-review-note-mode-map
  "C-c C-c" #'fate/review-note-done
  "C-c C-k" #'fate/review-note-cancel)

(define-minor-mode fate-review-note-mode
  "Minor mode for writing a comment on local changes.")

(defun fate/review-note-cancel ()
  "Leave the comment unsaved."
  (interactive)
  (let ((winconf forge--pre-post-winconf))
    (kill-buffer)
    (set-window-configuration winconf)))

(defun fate/review-note-done ()
  "Save the comment as a draft or, for the summary, hand all to the agent."
  (interactive)
  (let ((body (string-trim (buffer-substring-no-properties
                            (point-min) (point-max))))
        (review forge--pre-post-buffer)
        (target fate-review--target))
    (with-current-buffer review
      (cond ((plist-get target :summary)
             (fate/review--agent
              (or (seq-filter (##plist-get % :draft) (fate/review--items))
                  (and (string-empty-p body) (user-error "Nothing to send")))
              body))
            ((string-empty-p body) (user-error "Empty comment"))
            ((fate/review--set-draft (plist-put (copy-sequence target)
                                                :body body)))))
    (fate/review-note-cancel)
    (fate/review--in review
      (fate/review--update (fate/review--path target)
                           (plist-get target :id)))))

(defun fate/review-comment ()
  "Write a comment; it is saved as a draft until the review is submitted.
On a thread reply to it, on a draft edit that, and else comment on the
line at point or on the lines in the region, on the side point is on."
  (interactive)
  (let ((thread (fate/review--thread-at-point)))
    (cond
      ((plist-get thread :draft)
       (fate/review--edit-draft (cddr thread) "Draft comment"))
      ((plist-get thread :reply-draft)
       (fate/review--edit-draft (plist-get thread :reply-draft) "Draft reply"))
      ((and thread (not (plist-get thread :reply-id)))
       (user-error "This comment cannot be replied to here"))
      (thread
       (fate/review--edit-draft
        (list :id (forge--uuid) :thread (plist-get thread :id)
              :reply-id (plist-get thread :reply-id))
        "Reply to review thread"))
      ((pcase-let*
           ((`(,file ,side ,line)
             (or (fate/review--row (if (use-region-p)
                                       (max (region-beginning)
                                            (1- (region-end)))
                                     (point))
                                   (nth 1 (fate/review--row (point))))
                 (user-error
                  (substitute-command-keys "Not on a diff line; \\<fate-review-mode-map>\
\\[fate/review-next-change] goes to the next change"))))
            (`(,start-file ,_ ,start-line)
             (and (use-region-p)
                  (fate/review--row (region-beginning) side)))
            (lines (plist-get file :lines))
            (end (or (gethash (cons side line) lines)
                     (user-error "Not in git's diff, so the forge takes no \
comment on it")))
            (start (and start-line
                        (/= start-line line)
                        (gethash (cons side start-line) lines))))
         (when (and start-file (not (eq start-file file)))
           (user-error "Region spans several files"))
         (deactivate-mark)
         (fate/review--edit-draft
          (list :id (forge--uuid)
                :path (plist-get file :path)
                :old-path (plist-get file :old-path)
                :side side :line line
                :start (take 3 start) :end (take 3 end)
                :suggestion
                (and (eq side 'new)
                     (string-join
                      (cl-loop for n from (if start start-line line) to line
                               collect (nth 3 (gethash (cons 'new n) lines)))
                      "\n")))
          (format "Comment on %s:%s%d" (plist-get file :path)
                  (if start (format "%d–" start-line) "")
                  line)))))))

(defun fate/review-insert-suggestion ()
  "Insert a suggestion to change the lines being commented on."
  (interactive)
  (let ((lines (or (plist-get fate-review--target :suggestion)
                   (user-error "Only lines of the new side can be suggested on"))))
    ;; Gitlab replaces only the line commented on, the last, unless told
    ;; how many lines above it the suggestion starts.
    (insert "```suggestion"
            (if (and (cl-typep (forge-get-repository forge--buffer-post-object)
                               'forge-gitlab-repository)
                     (string-search "\n" lines))
                (format ":-%d+0" (cl-count ?\n lines))
              "")
            "\n" lines "\n```\n")))

(keymap-set forge-post-mode-map "C-c C-s" #'fate/review-insert-suggestion)

(defun fate/review--save (repo pullreq)
  "Save the draft in the current post buffer; used as its submit function."
  (let ((body (string-trim (buffer-substring-no-properties
                            (point-min) (point-max))))
        (review forge--pre-post-buffer)
        (winconf forge--pre-post-winconf)
        (target fate-review--target)
        (now current-prefix-arg))
    (if (plist-get target :summary)
        (fate/review--publish repo pullreq review body)
      (when (string-empty-p body)
        (user-error "Empty comment"))
      (with-current-buffer review
        ;; The stored draft, not TARGET: since this buffer was opened its
        ;; upload may have given it a note, which must be edited, not
        ;; doubled.  Saved first, so that it survives a failure to post.
        (let ((draft (plist-put (copy-sequence
                                 (or (fate/review--draft (plist-get target :id))
                                     target))
                                :body body)))
          (fate/review--set-draft draft)
          (if (not now)
              (fate/review--send-draft repo pullreq review draft)
            (fate/review--post repo pullreq draft)
            (fate/review--set-draft draft t)
            (setq fate-review--fetch t)
            (when-let* ((note (plist-get draft :note-id)))
              (fate/review--forget-note pullreq review note))))))
    (delete-file buffer-file-name)
    (magit-mode-bury-buffer 'kill)
    (forge--maybe-restore-winconf winconf)
    (fate/review--in review
      (if (or now (plist-get target :summary))
          (fate/review--refresh)
        (fate/review--update (fate/review--path target)
                             (or (plist-get target :thread)
                                 (plist-get target :id)))))))

(defun fate/review-delete-draft ()
  "Delete the draft at point."
  (interactive)
  (let* ((thread (fate/review--thread-at-point))
         (draft (or (plist-get thread :reply-draft)
                    (and (plist-get thread :draft) thread)
                    (user-error "No draft at point"))))
    (when (y-or-n-p "Delete this draft? ")
      (fate/review--set-draft draft t)
      (when-let* ((note (plist-get draft :note-id)))
        (fate/review--forget-note forge-buffer-topic (current-buffer) note))
      (fate/review--update (fate/review--path draft)
                           ;; Stay on the thread of a reply.
                           (plist-get draft :thread))
      ;; And else on the line the draft was about.
      (when-let* ((line (plist-get draft :line))
                  (section (fate/review--section 'fate-review-file-section
                                                 (plist-get draft :path)))
                  (pos (fate/review--find-row
                        section
                        (if (eq (plist-get draft :side) 'old)
                            (lambda (row) (eql line (car row)))
                          (lambda (row) (eql line (cdr row)))))))
        (goto-char pos)))))

(defun fate/review-submit ()
  "Submit the review: all drafts, a summary and a verdict.
The summary is written first; the verdict is asked for on finishing it,
unless there is none to choose, as on a pull-request of your own."
  (interactive)
  (fate/review--write
   '(:summary t)
   (if (fate/review--local-p)
       (format "What else the agent is to know, may be empty — C-c C-c \
hands it this with %d draft(s)"
               (length (plist-get fate-review--store :drafts)))
   (format "Summary of the review of %s, may be empty — C-c C-c %s \
with %d draft(s)"
           (oref forge-buffer-topic slug)
           (if (cdr (fate/review--verdicts
                     (forge-get-repository forge-buffer-topic)
                     forge-buffer-topic))
               "asks for the verdict and submits it"
             "submits it as a comment")
           (length (plist-get fate-review--store :drafts))))))

(defun fate/review--publish (repo pullreq review body)
  (with-current-buffer review
    ;; A draft still on its way would be sent a second time.
    (with-timeout (30 (user-error "Drafts are still being uploaded, \
submit again later"))
      (while (> fate-review--sending 0)
        (accept-process-output nil 0.1)))
    ;; Notes of deleted drafts that could not be deleted then: else they
    ;; would be published too.
    (while-let ((note (car (plist-get fate-review--store :orphans))))
      (condition-case err
          (forge--rest pullreq "DELETE" (fate/review--notes note))
        (ghub-http-error                ;gone already is as good
         (unless (eq (nth 1 err) 404)
           (signal (car err) (cdr err)))))
      (fate/review--store-put
       :orphans (cdr (plist-get fate-review--store :orphans))))
    (let* ((drafts (plist-get fate-review--store :drafts))
           (verdicts (fate/review--verdicts repo pullreq))
           (verdict (car (if (cdr verdicts)
                             (read-multiple-choice
                              (format "Submit %s and"
                                      (fate/review--count (length drafts)
                                                          "draft"))
                              verdicts)
                           (car verdicts)))))
      (condition-case err
          (fate/review--submit repo pullreq drafts verdict body
                               (lambda (draft)
                                 (fate/review--in review
                                   (fate/review--set-draft draft t))))
        ;; Part of it may have been sent: show what the server has now and
        ;; keep the summary buffer open for another attempt.
        (error (setq fate-review--fetch t)
               (fate/review--refresh)
               (signal (car err) (cdr err))))
      (setq fate-review--fetch t))))

;;; Code agent

(defcustom fate/review-agent #'fate/review-agent-claude
  "Function that hands a code agent a prompt, the comments to address.
It is called with the prompt, in the checkout the comments are about,
so that an agent can be found by its project.  It may return a note
on how that went, shown after what was handed.  `kill-new' leaves the
prompt to be pasted into any agent."
  :type '(choice (function-item fate/review-agent-claude)
                 (function-item fate/review-agent-claude-desktop)
                 (function-item fate/review-agent-claude-code-ide)
                 (function-item kill-new)
                 function)
  :group 'forge)

(defvar IS-MAC)                         ; in fate-const

(declare-function fate-agents-choose "fate-agents")
(declare-function fate-agents-send "fate-agents")

(defun fate/review-agent-claude (prompt)
  "Paste PROMPT in a running Claude session, be it in the desktop app or not.
Or open a new one in the desktop app, as when `fate-agents-mode' has none."
  (require 'fate-agents)
  (if-let* ((session (fate-agents-choose default-directory
                                         "New session in Claude desktop")))
      (fate-agents-send session prompt)
    (fate/review-agent-claude-desktop prompt)))

(defun fate/review-agent-claude-desktop (prompt)
  "Open a new session of the Claude desktop app here, with PROMPT filled in.
The app has you confirm the folder, and leaves it to you to send it.
PROMPT is on the kill ring as well.
See URL `https://support.claude.com/en/articles/14729294'."
  (kill-new prompt)
  ;; The app cuts what is longer than 14336 UTF-16 units, without a word.
  (when (> (length (encode-coding-string prompt 'utf-16le)) (* 2 14000))
    (let ((coding-system-for-write 'utf-8))
      (setq prompt (format "Read %s and do what it says."
                           (make-temp-file "fate-review" nil ".md" prompt)))))
  (call-process (if IS-MAC "open" "xdg-open") nil 0 nil
                (format "claude://code/new?folder=%s&q=%s"
                        (url-hexify-string
                         (directory-file-name (expand-file-name default-directory)))
                        (url-hexify-string prompt)))
  "press RET in Claude to send it")

(declare-function claude-code-ide--resolve-session "ext:claude-code-ide")
(declare-function claude-code-ide "ext:claude-code-ide" ())
(declare-function claude-code-ide-send-prompt "ext:claude-code-ide")
(declare-function claude-code-ide-mcp-session-client "ext:claude-code-ide-mcp")

(defun fate/review-agent-claude-code-ide (prompt)
  "Send PROMPT to the Claude Code of this project, by claude-code-ide.
With none running, one is started, and PROMPT sent once it is ready:
connected to Emacs, which it is only past its own questions, as
whether to trust the folder.  Till then PROMPT is on the kill ring."
  (require 'claude-code-ide)
  (let ((session (or (claude-code-ide--resolve-session 'auto)
                     (progn (call-interactively #'claude-code-ide)
                            (claude-code-ide--resolve-session 'auto))))
        (tries 600))
    (cl-labels
        ((send ()
           (cond ((claude-code-ide-mcp-session-client session)
                  ;; Pasted, bracketed, so that its newlines do not
                  ;; each send it.
                  (claude-code-ide-send-prompt
                   (concat "\e[200~" prompt "\e[201~") session))
                 ((> (decf tries) 0)
                  (run-with-timer 0.5 nil #'send))
                 ((message "Claude Code did not get ready; the review is \
on the kill ring")))))
      (if (claude-code-ide-mcp-session-client session)
          (send)
        (kill-new prompt)
        (run-with-timer 0.5 nil #'send)
        "which gets it once it is ready"))))

(defun fate/review--agent-item (item)
  "Return ITEM, a thread or a draft, as a part of a prompt."
  (let* ((side (plist-get item :side))
         (line (or (plist-get item :line) (plist-get item :orig-line)))
         (start (or (plist-get item :start-line)
                    (nth (if (eq side 'old) 1 2) (plist-get item :start))
                    line))
         (lines (plist-get (fate/review--item-file item) :lines))
         (rows (and lines line
                    (cl-loop for n from start to line
                             for row = (gethash (cons side n) lines)
                             when row collect row)))
         (removed (and rows (seq-every-p (##eq (car %) ?-) rows)))
         (draft (or (plist-get item :reply-draft)
                    (and (plist-get item :draft) item))))
    ;; The agent sees the new file: unchanged lines are numbered there.
    (when (and rows (eq side 'old) (not removed))
      (setq start (nth 2 (car rows)) line (nth 2 (car (last rows)))))
    (concat
     "## " (or (plist-get item :path) "On the whole")
     (cond ((not line) "")
           ((eql start line) (format ":%d" line))
           ((format ":%d-%d" start line)))
     (and removed " (removed lines, numbered as they were)")
     "\n"
     (and rows (format "```\n%s\n```\n"
                       (mapconcat (##nth 3 %) rows "\n")))
     (mapconcat (pcase-lambda (`(,author ,_ ,body))
                  (format "%s: %s\n" author (string-trim body)))
                (append (plist-get item :comments)
                        (and draft
                             (list (list (or fate-review--me "reviewer") nil
                                         (plist-get draft :body)))))))))

(defun fate/review--agent (items &optional note)
  "Hand ITEMS, threads and drafts, to the code agent, NOTE as well.
Drafts of local changes have nowhere else to go, so they are done with."
  (let* ((topic forge-buffer-topic)
         (local (fate/review--local-p))
         (prompt
          (concat
           (if local
               (format "Address these review comments on my changes since %s."
                       (oref topic base-ref))
             (format "Address these review comments on pull-request %s \
\"%s\", which is checked out here." (oref topic slug) (oref topic title)))
           "  Each gives the file and lines it is about, as they are now, \
and the code there.  Where a comment only asks something, answer it \
rather than change the code.\n\n"
           (and note (not (string-empty-p note)) (concat note "\n\n"))
           (mapconcat #'fate/review--agent-item items "\n")))
         (said (let ((default-directory
                      (if local
                          default-directory
                        (or (fate/review--worktree topic)
                            (user-error "The agent needs %s checked out"
                                        (oref topic slug))))))
                 (funcall fate/review-agent
                          (substring-no-properties prompt)))))
    (when local
      (dolist (item items)
        (when (plist-get item :draft)
          (fate/review--set-draft item t))))
    (message "Handed %s to the agent%s%s"
             (fate/review--count (length items) "comment")
             (if local "" "; drafts are still to submit")
             (if (stringp said) (concat ", " said) ""))))

(defun fate/review-send-to-agent (&optional all)
  "Hand the thread or draft at point to a code agent, to address it.
Elsewhere, or with a prefix argument ALL, hand it all that is open:
the threads not resolved, and the drafts.  The agent works in the
checkout; see `fate/review-agent'."
  (interactive "P")
  (let* ((item (and (not all) (fate/review--thread-at-point)))
         (items (if item
                    (list item)
                  (seq-filter (##or (plist-get % :draft)
                                    (plist-get % :reply-draft)
                                    (fate/review--open-p %))
                              (fate/review--items)))))
    (unless items
      (user-error "Nothing open to hand to the agent"))
    (when (or item (y-or-n-p (format "Hand %s to the agent? "
                                     (fate/review--count (length items)
                                                         "comment"))))
      (let ((path (and item (fate/review--path item))))
        (fate/review--agent items)
        (when (fate/review--local-p)
          (fate/review--update path))))))

;;; Commands

(defun fate/review-refresh ()
  "Fetch the review threads again and redisplay."
  (interactive)
  (setq fate-review--fetch t)
  (clrhash fate-review--rendered)
  (fate/review--refresh))

(defun fate/review-more-context (&optional less)
  "Show more unchanged lines around the changes."
  (interactive)
  (setq-local fate/review-context
              (max 0 (+ fate/review-context (if less -3 3))))
  (clrhash fate-review--rendered)
  (fate/review--refresh))

(defun fate/review-less-context ()
  "Show fewer unchanged lines around the changes."
  (interactive)
  (fate/review-more-context t))

(defun fate/review-toggle-resolved ()
  "Resolve the review thread at point and fold it, or undo that."
  (interactive)
  (let* ((thread (fate/review--thread-at-point))
         (id (plist-get thread :id))
         (resolved (not (plist-get thread :resolved))))
    (when (or (not thread) (plist-get thread :draft))
      (user-error "No review thread at point"))
    (when (plist-get thread :plain)
      (user-error "A plain comment cannot be resolved"))
    (fate/review--resolve (forge-get-repository forge-buffer-topic)
                          forge-buffer-topic thread resolved)
    ;; The section may hold a copy, so change the thread as fetched.
    (let ((fetched (seq-find (##equal (plist-get % :id) id)
                             fate-review--threads)))
      (plist-put fetched :resolved resolved)
      (fate/review--store-put :threads fate-review--threads)
      (unless (gethash id fate-review--news)
        (fate/review--store-put
         :seen (cons (fate/review--fingerprint fetched)
                     (seq-remove (##equal (car %) id)
                                 (plist-get fate-review--store :seen))))))
    (let ((fate-review--toggled id))
      (fate/review--update (fate/review--path thread) id))))

(defun fate/review-toggle-viewed ()
  "Mark the file at point as viewed and fold it, or undo that.
A viewed file is unmarked again once a later push changes it."
  (interactive)
  (let* ((section (or (fate/review--file-section)
                      (user-error "No file at point")))
         (file (fate/review--file (oref section value)))
         (path (plist-get file :path))
         (viewed (fate/review--viewed-p file)))
    (fate/review--store-put
     :viewed (append (and (not viewed)
                          (list (cons path (plist-get file :blob))))
                     (assoc-delete-all path
                                       (plist-get fate-review--store :viewed))))
    (goto-char (oref section start))
    (if viewed (magit-section-show section) (magit-section-hide section))
    (fate/review--update path)
    (unless viewed
      (ignore-errors (magit-section-forward-sibling)))))

(defun fate/review-next-file (&optional backward)
  "Move to the next file, and show as much of it as the window holds."
  (interactive)
  (let* ((files (seq-filter #'fate-review-file-section-p
                            (oref magit-root-section children)))
         (file (or (if backward
                       (seq-find (##< (oref % start) (point)) (reverse files))
                     (seq-find (##> (oref % start) (point)) files))
                   (user-error "No more files"))))
    (magit-section-goto file)
    ;; At the top of the window, unless all of it is in sight as it is.
    (unless (or (not (eq (window-buffer) (current-buffer)))
                (and (pos-visible-in-window-p (oref file start))
                     (pos-visible-in-window-p (oref file end))))
      (set-window-start nil (oref file start)))))

(defun fate/review-previous-file ()
  "Move to the file point is in, or from its heading to the previous one."
  (interactive)
  (fate/review-next-file t))

(defun fate/review-next-change (&optional backward)
  "Move to the next run of changed lines or file heading, as Magit's n."
  (interactive)
  (let ((start (point))
        ;; Kept from change to change, as lines keep it: a short line
        ;; on the way does not take point out of its column.
        (column (if (memq last-command '(fate/review-next-change
                                         fate/review-previous-change))
                    temporary-goal-column
                  (setq temporary-goal-column (current-column)))))
    (cl-flet* ((changed ()
                 (and (get-text-property (pos-bol) 'fate-review-change)
                      (not (invisible-p (pos-bol)))))
               (heading ()
                 (let ((section (magit-section-at (pos-bol))))
                   (and (fate-review-file-section-p section)
                        (= (oref section start) (pos-bol)))))
               (stop ()
                 (or (changed) (heading))))
      ;; Out of the run point is in, which backward is done by one line:
      ;; from its first to the one before, from any other into it.
      (cond (backward (forward-line -1))
            ((heading)
             ;; Into a file whose turn has not come yet: its changes are
             ;; not to be passed over.
             (let ((section (magit-section-at (pos-bol))))
               (when (and (consp fate-review--pending)
                          (oref section hidden)
                          (member (oref section value) fate-review--pending))
                 (setq fate-review--pending
                       (remove (oref section value) fate-review--pending))
                 (save-excursion (magit-section-show section))))
             (forward-line 1))
            (t (while (and (changed) (not (eobp)))
                 (forward-line 1))))
      (while (not (or (stop) (if backward (bobp) (eobp))))
        (forward-line (if backward -1 1)))
      (unless (stop)
        (goto-char start)
        (user-error "No more changes"))
      ;; To the first line of the run.
      (while (and backward
                  (changed)
                  (not (bobp))
                  (save-excursion (forward-line -1) (changed)))
        (forward-line -1)))
    ;; On the side point was on.
    (move-to-column column)))

(defun fate/review-previous-change ()
  "Move to the first line of this run of changed lines, or of the previous,
or to a file heading, whichever comes first, as Magit's p."
  (interactive)
  (fate/review-next-change t))

(defun fate/review-next-thread (&optional backward)
  "Move to the next thread that is unresolved, has a draft or news.
A plain comment, which cannot be resolved, is passed over once seen."
  (interactive)
  (let* ((attend (##or (fate/review--open-p %) (plist-get % :reply-draft)
                       (and fate-review--news
                            (gethash (plist-get % :id) fate-review--news))))
         ;; A file not yet opened, a viewed one, has no threads inserted.
         (closed (seq-uniq (seq-keep (##and (funcall attend %)
                                            (fate/review--item-file %))
                                     (fate/review--items))))
         (from (if backward (pos-bol) (point)))
         section)
    (while (progn
             (let (starts)
               (magit-map-sections
                (lambda (section)
                  (when (if (fate-review-thread-section-p section)
                            (funcall attend (oref section value))
                          (and (fate-review-file-section-p section)
                               (oref section washer)
                               (seq-find (##equal (plist-get % :path)
                                                  (oref section value))
                                         closed)))
                    (push section starts))))
               (setq section
                     (or (if backward
                             ;; On a heading point is past its indentation.
                             (seq-find (##< (oref % start) from) starts)
                           (seq-find (##> (oref % start) from) (reverse starts)))
                         (user-error "No more threads to attend to"))))
             ;; Open it, and look again: in it, from its heading.
             (when (fate-review-file-section-p section)
               (magit-section-show section)
               (setq from (if backward (oref section end) (oref section start)))
               t)))
    (goto-char (oref section start))
    (fate/review--goto-thread (magit-current-section))
    (magit-section-reveal (magit-current-section))))

(defun fate/review-previous-thread ()
  "Move to the previous thread that is unresolved, has a draft or news."
  (interactive)
  (fate/review-next-thread t))

(defun fate/review-description ()
  "Go to the description and unfold all of it."
  (interactive)
  (let ((section (or (fate/review--section 'fate-review-description)
                     (user-error "No description"))))
    (push-mark)
    (goto-char (oref section start))
    (mapc #'magit-section-show (oref section children))))

(defun fate/review--location ()
  "Return (PATH OLD-PATH SIDE LINE) for point."
  (let ((thread (fate/review--thread-at-point))
        (section (fate/review--file-section)))
    (pcase (fate/review--row (point))
      (`(,file ,side ,line)
       (list (plist-get file :path) (plist-get file :old-path) side line))
      ((guard (plist-get thread :path))
       (list (plist-get thread :path) (plist-get thread :path)
             (plist-get thread :side)
             (or (plist-get thread :line) (plist-get thread :orig-line))))
      ((guard section)
       (let ((file (fate/review--file (oref section value))))
         (list (plist-get file :path) (plist-get file :old-path)
               (if (equal (plist-get file :status) "D") 'old 'new)
               nil)))
      (_ (user-error "Nothing to visit here")))))

(defun fate/review--open-picture (what)
  "Show the picture WHAT at its full size, in a buffer of its own.
There `i +' and `i -' change its size, and `q' leaves."
  (let ((image (fate/review--image what)))
    (when (stringp image)
      (user-error "The picture: %s" image))
    (when (featurep 'posframe)
      (posframe-hide " *fate-review-picture*"))
    (pop-to-buffer-same-window (get-buffer-create "*forge-review-picture*"))
    ;; Not `image-mode': that guesses what the bytes are, and takes a
    ;; diagram for something it then fails to draw.
    (special-mode)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert-image image))
    (goto-char (point-min))))

(defun fate/review--worktree-directory (pullreq)
  "Return where to check PULLREQ out: in .worktree/ of the main worktree.
That folder is added to the clone's info/exclude, so git leaves it be."
  (let* ((main (car (car (magit-list-worktrees))))
         (exclude (expand-file-name "info/exclude" (magit-gitdir nil t))))
    (with-temp-buffer
      (when (file-exists-p exclude)
        (insert-file-contents exclude))
      (unless (re-search-forward "^/?\\.worktree/?$" nil t)
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert "/.worktree/\n")
        (make-directory (file-name-directory exclude) t)
        (write-region nil nil exclude nil 'silent)))
    (expand-file-name
     (with-slots (number head-ref) pullreq
       (if head-ref
           (format "%s-%s" number (string-replace "/" "-" head-ref))
         (format "%s" number)))
     (expand-file-name ".worktree" main))))

(defun fate/review--checkout-safe-p ()
  "Return non-nil if checking out another branch here loses nothing.
Nothing is modified or staged, nothing is under way, as a rebase, and
HEAD is on a branch or in some ref, so no commit is left dangling."
  (not (or (magit-anything-modified-p)
           (magit-rebase-in-progress-p) (magit-merge-in-progress-p)
           (magit-am-in-progress-p) (magit-sequencer-in-progress-p)
           (magit-bisect-in-progress-p)
           (and (not (magit-get-current-branch))
                (not (magit-git-string "for-each-ref" "--count=1"
                                       "--contains" "HEAD"))))))

(defun fate/review--worktree (pullreq)
  "Return the worktree that has PULLREQ checked out at its head, if any.
A worktree on its branch behind the head is fast-forwarded to it.
With none on its branch, check it out here if that is safe (see
`fate/review--checkout-safe-p'), and else offer a new worktree in
.worktree/ of the clone."
  (let ((head (oref pullreq head-rev)))
    (cl-flet ((find ()
                (let ((branch (forge--pullreq-branch-active pullreq))
                      (worktrees (magit-list-worktrees)))
                  (or (seq-find (##equal (nth 1 %) head) worktrees)
                      (and branch
                           (seq-find (##equal (nth 2 %) branch) worktrees))))))
      (unless (find)
        (if (fate/review--checkout-safe-p)
            (let ((was (or (magit-get-current-branch) "a detached HEAD")))
              (magit--checkout (forge--branch-pullreq pullreq))
              (message "Checked %s out in %s, which was on %s"
                       (oref pullreq slug) (abbreviate-file-name
                                            default-directory)
                       was))
          (when (y-or-n-p (format "%s has changes; check %s out in a new \
worktree? " (abbreviate-file-name default-directory) (oref pullreq slug)))
            ;; Magit shows the new worktree's status, not wanted here.
            (save-window-excursion
              (forge-checkout-worktree
               (fate/review--worktree-directory pullreq) pullreq)))))
      (when-let* ((wt (find)))
        (let ((default-directory (car wt)))
          (cond ((equal (nth 1 wt) head) (car wt))
                ((magit-git-success "merge" "--ff-only" head) (car wt))
                ((message "%s cannot be fast-forwarded to %s; showing a blob"
                          (nth 2 wt) (substring head 0 8))
                 nil)))))))

(defun fate/review-visit ()
  "Visit the line at point, of the thread or the file at point.
If the pull-request is checked out in some worktree, visit the file
there, where LSP and everything else works, else a blob of it.  A
worktree on its branch is fast-forwarded to its head first.  With
none, it is checked out here if nothing would be lost, and else in a
new worktree in .worktree/, if you will.  Local changes are visited
in the working tree.  The old side is always a blob.  The review
keeps the whole frame for when you come back to it; beside a file its
two columns would not fit.
On a picture of a comment, marked with ▨, show that at its full size."
  (interactive)
  (if-let* ((what (get-text-property (point) 'fate-review-picture)))
      (fate/review--open-picture what)
    (pcase-let* ((`(,path ,old-path ,side ,line) (fate/review--location))
                 (head (oref forge-buffer-topic head-rev))
                 (worktree (and (not (eq side 'old))
                                (if (fate/review--local-p)
                                    default-directory
                                  (fate/review--worktree forge-buffer-topic)))))
      (cond
        ((eq side 'old)
         (magit-find-file (fate/review--merge-base forge-buffer-topic)
                          old-path))
        (worktree
         (find-file (expand-file-name path worktree)))
        (t
         (magit-find-file head path)
         (message "Showing a blob; check the pull-request out \
\(`forge-checkout-worktree') to visit the real file")))
      (when line
        (goto-char (point-min))
        (forward-line (1- line))))))

(defun fate/review-ediff ()
  "Compare both versions of the file at point using Ediff."
  (interactive)
  (pcase-let ((`(,path ,old-path) (fate/review--location)))
    (magit-ediff-compare (fate/review--merge-base forge-buffer-topic)
                         ;; The working tree itself, to edit in Ediff.
                         (and (not (fate/review--local-p))
                              (oref forge-buffer-topic head-rev))
                         old-path path)))

(transient-define-prefix fate/review-menu ()
  "Show the commands for reviewing a pull-request."
  [["Comment"
    ("c" "comment, reply or edit draft" fate/review-comment)
    ("k" "delete draft" fate/review-delete-draft)
    ("t" "resolve or unresolve thread" fate/review-toggle-resolved
     :if-not fate/review--local-p)
    ("s" fate/review-submit
     :description (lambda () (if (fate/review--local-p)
                                  "hand drafts to agent"
                                "submit review")))
    ("a" "hand this, or all open, to agent" fate/review-send-to-agent)]
   ["File"
    ("v" "toggle viewed" fate/review-toggle-viewed)
    ("RET" "visit line in file" fate/review-visit)
    ("e" "ediff" fate/review-ediff)
    ("+" "more context" fate/review-more-context)
    ("-" "less context" fate/review-less-context)]
   ["Move"
    ("n" "next change or file" fate/review-next-change)
    ("p" "previous change or file" fate/review-previous-change)
    ("M-n" "next file" fate/review-next-file)
    ("M-p" "previous file" fate/review-previous-file)
    ("]" "next open thread" fate/review-next-thread)
    ("[" "previous open thread" fate/review-previous-thread)
    ("d" "description" fate/review-description :if-not fate/review--local-p)
    ("g" fate/review-refresh
     :description (lambda () (if (fate/review--local-p)
                                  "read working tree again"
                                "fetch threads again")))]])

;;; Images

(defun fate/review--yank-image (type data)
  (insert (fate/review--upload
           (forge-get-repository :tracked)
           (format "%s.%s" (format-time-string "%Y%m%d-%H%M%S")
                   (cadr (split-string (symbol-name type) "[/+]")))
           data)))

(defun fate/review-yank (&optional arg)
  "Yank as usual, but upload an image and insert a link to it.
That is done if the clipboard holds an image and no text.  ARG is as
for `yank'."
  (interactive "*P")
  (let ((types (mapcar #'symbol-name
                       (append (gui-get-selection 'CLIPBOARD 'TARGETS) nil))))
    ;; Plain `yank' would insert the bytes of the image, or nothing.
    (if (and (seq-some (##string-prefix-p "image/" %) types)
             (not (seq-some (##string-match-p
                             "\\`\\(?:UTF8_STRING\\|STRING\\|text/plain\\)" %)
                            types)))
        (yank-media)
      (yank arg))))

(keymap-set forge-post-mode-map "<remap> <yank>" #'fate/review-yank)

;;;###autoload
(defun fate/review-image-setup ()
  "Make yanking upload clipboard images and insert a link to them."
  (yank-media-handler "image/.*" #'fate/review--yank-image))

(provide 'fate-review)
;;; fate-review.el ends here
