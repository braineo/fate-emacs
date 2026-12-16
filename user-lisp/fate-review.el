;;; fate-review.el --- Review pull-requests inside Emacs -*- lexical-binding: t -*-

;;; Commentary:
;; Forge knows nothing about code review.  `fate/review' shows a
;; pull-request of GitHub or GitLab the way their "changes" pages do,
;; file by file and side by side (rendered by delta), with the review
;; threads below the lines they are about.  It reviews the pull-request
;; at point, in a list of them as well, and else asks for one.
;;
;;   c, C-c C-c  comment on the line at point or the lines in the region,
;;               on the side point is on; on a thread, reply; on a draft,
;;               edit it.  Comments are saved as drafts, nothing is sent
;;   k           delete the draft at point
;;   s           submit the review: all drafts, a summary and a verdict
;;   t           resolve or unresolve the thread at point
;;   v           mark the file as viewed, or not; it is unmarked again
;;               when a later push changes it
;;   RET         visit the line at point in the real file when the
;;               pull-request is checked out (so LSP works), else a blob
;;   e           ediff the file at point
;;   M-w         copy the region; over several lines of a diff that is the
;;               code of the side point is on, without the other column
;;   n p         next and previous change, as in Ediff
;;   M-n M-p     next and previous file
;;   ] [         next and previous thread that still needs attention
;;   SPC DEL     scroll
;;   + -         more or less context
;;   d           go to the description and unfold it
;;   g           fetch the threads again
;;   ?           show all of this as a menu
;;
;; Drafts and viewed marks are kept in the repository's git directory.
;; Comments are written in `forge-post-mode' buffers, so user and topic
;; completion work as in any other post; with `fate/review-image-setup'
;; in `forge-post-mode-hook', C-y there uploads an image that is on the
;; clipboard and inserts a link to it.

;;; Code:

(require 'forge)
(require 'ansi-color)

(declare-function posframe-show "ext:posframe")
(declare-function codediff-compute "codediff-core" (original modified &optional options))
(declare-function posframe-hide "ext:posframe")
(declare-function posframe-hidehandler-when-buffer-switch "ext:posframe")
(declare-function pele-render-async "ext:pele")
(declare-function markdown-ts-mode "markdown-ts-mode")
(defvar markdown-ts-hide-markup)

(defcustom fate/review-github-image-repo nil
  "\"OWNER/NAME\" of a repository to commit pasted images to, or nil.
If nil, which is the default, an image is attached the way Github's
own page and command line do it.  Set this if Github refuses that,
which it does on Github Enterprise Server and for some kinds of token;
images then go to the directory review-images on its default branch."
  :type '(choice (const nil) string)
  :group 'forge)

(defcustom fate/review-large-diff 1500
  "Number of diff lines from which on a file is only shown on request.
Such a file starts out folded, like one that was viewed already."
  :type 'natnum
  :group 'forge)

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
  :type 'regexp
  :group 'forge)

(defcustom fate/review-context 3
  "Number of unchanged lines shown around each change."
  :type 'natnum
  :group 'forge)

(defcustom fate/review-renderer 'delta
  "What lays the diffs out side by side.
`delta' runs delta, with the colors of its configuration.  `codediff'
compares the files with roife's port of VS Code's diff and lays them
out here: lines are paired as in VS Code, long lines wrap at words,
and the code has the colors of its major mode.  That needs codediff,
its module built."
  :type '(choice (const delta) (const codediff))
  :group 'forge)

(defcustom fate/review-ignore-whitespace t
  "Non-nil if the codediff renderer does not mark a change of indentation.
Such a line is shown all the same, and can be commented on."
  :type 'boolean
  :group 'forge)

(defface fate-review-removed
  '((((background dark)) :background "#362020" :extend t)
    (t :background "#ffeaea" :extend t))
  "Face of a removed line, as laid out by the codediff renderer."
  :group 'forge)

(defface fate-review-added
  '((((background dark)) :background "#203624" :extend t)
    (t :background "#e6f6e6" :extend t))
  "Face of an added line, as laid out by the codediff renderer."
  :group 'forge)

(defface fate-review-moved
  '((((background dark)) :background "#22283a" :extend t)
    (t :background "#e8ecfa" :extend t))
  "Face of a line git found moved, from or to anywhere in the diff."
  :group 'forge)

(defface fate-review-hunk
  '((t :inherit magit-diff-hunk-heading :extend t))
  "Face of the line that begins a hunk, as laid out by codediff."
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

(defvar-local fate-review--target nil
  "In a post buffer, the draft being written.")

(defvar-local fate-review--threads nil
  "The review threads as last fetched.")
(defvar-local fate-review--reviewers nil
  "Who was asked to review the pull-request.")

(defvar-local fate-review--status nil
  "Plist of how the pull-request stands: :ci, :approved and :changes.")
(defvar-local fate-review--fetch t
  "Non-nil if the threads are to be fetched: t, or the fetch under way.")
(defvar-local fate-review--files nil "The files of the diff, as plists.")
(defvar-local fate-review--store nil
  "Plist of local :drafts and :viewed, and :orphans, notes to delete.")
(defvar-local fate-review--sending 0 "Number of drafts being sent to the forge.")
(defvar-local fate-review--width nil "Width the diffs were rendered at.")
(defvar-local fate-review--rendered nil "Hash table of rendered diffs.")
(defvar-local fate-review--compared nil
  "Hash table of what codediff said of the files, at any width.")
(defvar-local fate-review--where nil "What point was on before a refresh.")
(defvar-local fate-review--winconf nil "Window configuration to go back to.")
(defvar-local fate-review--pending 'unset
  "Paths of the files whose diffs are still to be shown, when idle.")

;;; Diff

(defun fate/review--parse-diff (text)
  "Parse the patch TEXT into a list of file plists.
Keys are :path, :old-path, :status, :blob, :binary, :submodule, :added,
:removed, :patch, :headers and :lines.  :headers maps the new line a hunk
begins at to the line git names it by, the function it is in, if any,
the last first.  :lines maps (SIDE . LINE), SIDE being `old' or
`new', to (TYPE OLD NEW TEXT).  TYPE is ?+, ?- or ?\\s.  OLD and NEW are
the line counters on reaching that line, so only one of them is the
line's own number unless it is a context line; Gitlab needs both."
  (mapcar
   (lambda (patch)
     (let ((lines (make-hash-table :test #'equal))
           (added 0) (removed 0) (status "M")
           old new path old-path blob binary submodule headers)
       (with-temp-buffer
         (insert "diff --git " patch)
         (goto-char (point-min))
         (while (not (or (eobp) (looking-at "@@")))
           (when (looking-at ".* mode 160000$\\|index .* 160000$")
             (setq submodule t))
           (cond
             ((looking-at "diff --git a/\\(.*\\) b/\\1$")
              (setq path (match-string 1))
              (setq old-path path))
             ((looking-at "rename from \\(.*\\)")
              (setq old-path (match-string 1))
              (setq status "R"))
             ((looking-at "rename to \\(.*\\)") (setq path (match-string 1)))
             ((looking-at "new file") (setq status "A"))
             ((looking-at "deleted file") (setq status "D"))
             ((looking-at "index [0-9a-f]+\\.\\.\\([0-9a-f]+\\)")
              (setq blob (match-string 1)))
             ((looking-at "Binary files") (setq binary t))

             ((looking-at "--- a/\\(.*?\\)\t?$") (setq old-path (match-string 1)))
             ((looking-at "\\+\\+\\+ b/\\(.*?\\)\t?$") (setq path (match-string 1))))
           (forward-line))
         (while (not (eobp))
           (if (looking-at "@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)\\(?:,[0-9]+\\)? @@ ?\\(.*\\)")
               (progn
                 (setq old (string-to-number (match-string 1))
                       new (string-to-number (match-string 2)))
                 (unless (string-empty-p (match-string 3))
                   (push (cons new (match-string 3)) headers)))
             (when-let* ((type (car (memq (char-after) '(?+ ?- ?\s))))
                         (entry (list type old new
                                      (buffer-substring (1+ (point))
                                                        (pos-eol)))))
               (unless (eq type ?+)
                 (puthash (cons 'old old) entry lines)
                 (incf old))
               (unless (eq type ?-)
                 (puthash (cons 'new new) entry lines)
                 (incf new))
               (pcase type (?+ (incf added)) (?- (incf removed)))))
           (forward-line)))
       ;; A submodule is a commit, there are no lines to comment on.
       (when submodule
         (setq submodule
               (mapconcat (##substring (nth 3 (gethash % lines "")) -40)
                          (seq-filter (##gethash % lines) '((old . 1) (new . 1)))
                          " → "))
         (clrhash lines))
       (list :path path :old-path old-path :status status :blob blob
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
places the threads by the lines of what they are now."
  (with-slots (base-rev head-rev slug) pullreq
    (cond ((and (equal base base-rev) (equal head head-rev)))
          ((seq-every-p #'magit-commit-p (list base head))
           (setf base-rev base)
           (setf head-rev head))
          ((message "%s is at %s by now, which is not in this clone; \
fetch (f a) and refresh"
                    slug (substring head 0 8))))))

(defun fate/review--range (pullreq)
  "Return the range of commits PULLREQ is about, if they are here."
  (unless (oref pullreq head-rev)
    (fate/review--fill-revs (forge-get-repository pullreq) pullreq))
  (with-slots (base-rev head-rev slug) pullreq
    (unless (and base-rev head-rev)
      (user-error "The forge does not say which commits %s is about" slug))
    ;; Not `magit-rev-verify', which takes any full hash for granted.
    (when-let* ((missing (seq-remove #'magit-commit-p (list base-rev head-rev))))
      (user-error "Commit %s of %s is not in this clone; fetch (f a) and retry"
                  (string-join (mapcar (##substring % 0 8) missing) ", ")
                  slug))
    (concat base-rev "..." head-rev)))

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
        (let* ((attributes (gethash (plist-get file :path) said))
               (marks (list (cdr (assoc "linguist-generated" attributes))
                            (cdr (assoc "gitlab-generated" attributes)))))
          (plist-put
           file :generated
           (cond ((seq-intersection marks '("set" "true")) t)
                 ((seq-intersection marks '("unset" "false")) 'no)
                 ;; The binary macro turns off text as well.
                 ((and (equal (cdr (assoc "diff" attributes)) "unset")
                       (not (equal (cdr (assoc "text" attributes)) "unset")))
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
      ;; Git marks moved lines by color, which delta then dims, so each
      ;; file's patch is kept with colors.  What is parsed is a second,
      ;; plain diff: that is several times faster than stripping the
      ;; colors from the first when a pull-request is huge.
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

(defun fate/review--tame-patch ()
  "Change what delta chokes on in the patch in the current buffer."
  ;; It drops a colored line that is not valid UTF-8, and then numbers
  ;; all the lines after it wrongly.
  (goto-char (point-min))
  (while (re-search-forward "[\x3fff80-\x3fffff]+" nil t)
    (replace-match "\ufffd"))
  ;; It shows git's remark about a missing final newline across both
  ;; columns, and does not pair the lines around it anymore.  At the end
  ;; of the line it is about, the remark is just another difference.
  (goto-char (point-min))
  (while (re-search-forward "\n\\(?:\e\\[[0-9;]*m\\)*\\\\ " nil t)
    (replace-match " \\ " t t))
  ;; A line of a minified or generated file can fill hundreds of screens,
  ;; and take seconds to wrap.
  (goto-char (point-min))
  (while (not (eobp))
    (when (> (- (pos-eol) (point)) 2000)
      (forward-char 2000)
      (let ((more (- (pos-eol) (point))))
        (delete-region (point) (pos-eol))
        (when (looking-back "\e\\[[0-9;]*" (pos-bol)) ;half a color
          (replace-match ""))
        (insert (format "\e[m … %d more characters" more))))
    (forward-line)))

(defun fate/review--delta (file)
  "Return the diff of FILE rendered side by side, as (TEXT ROW CONT) lines.
ROW is (OLD . NEW), the numbers of the lines shown on that screen line,
and CONT is non-nil if it merely continues the previous screen line."
  (let ((rendered fate-review--rendered)
        (path (plist-get file :path))
        (coding-system-for-read 'utf-8)
        (coding-system-for-write 'utf-8)
        (width fate-review--width)
        (room 1000))
    (unless (gethash path rendered)
      ;; Delta takes longer to start than to render a file, so the files
      ;; that are shown after this one go with it, as many as do not
      ;; make it wait: about a thousand lines.
      (let ((files (cons file
                         (seq-take-while
                          (##>= (decf room (hash-table-count
                                            (plist-get % :lines)))
                                0)
                          (seq-remove
                           (##or (gethash (plist-get % :path) rendered)
                                 (fate/review--viewed-p %)
                                 (fate/review--fold-reason %)
                                 (= 0 (hash-table-count (plist-get % :lines))))
                           (cdr (memq file fate-review--files)))))))
        (with-temp-buffer
          ;; Private use characters end each file and delimit the line
          ;; numbers, since anything else can also appear in the code,
          ;; and the user's delta configuration can change everything
          ;; that is not given here.
          (dolist (file files)
            (insert (plist-get file :patch))
            (insert (if (bolp) "" "\n") "\ue004\n"))
          (fate/review--tame-patch)
          (unless (eq 0 (call-process-region
                         nil nil "delta" t t nil
                         "--side-by-side" "--line-numbers" "--paging=never"
                         "--true-color=always" "--file-style=omit"
                         "--hunk-header-decoration-style=none"
                         "--wrap-max-lines=unlimited"
                         ;; A wrapped line goes on below, unmarked, as
                         ;; text does on a page.
                         "--wrap-left-symbol= " "--wrap-right-symbol= "
                         "--wrap-right-prefix-symbol= "
                         "--map-styles=bold purple => dim syntax, \
bold cyan => dim syntax"
                         (format "--width=%d" width)
                         "--line-numbers-left-format=\ue000{nm:>5}\ue001"
                         "--line-numbers-right-format=\ue002{np:>5}\ue003"))
            (error "Cannot render diff: %s" (string-trim (buffer-string))))
          (cl-mapc (##puthash (plist-get %1 :path) %2 rendered)
                   files
                   (split-string (buffer-string) "^\ue004\n")))))
    ;; What delta said about a file is only made lines of once that file
    ;; is shown, for that takes its time as well.
    (let ((text (gethash path rendered))
          row lines)
      (if (listp text)
          text
        (dolist (line (split-string (ansi-color-apply text) "\n"))
          (let ((cont nil) pad right)
            (if (not (string-match
                      "^\ue000 *\\([0-9]*\\)\ue001.*?\\( *\\)\ue002 *\\([0-9]*\\)\ue003"
                      line))
                (setq row nil)
              (let ((old (string-to-number (match-string 1 line)))
                    (new (string-to-number (match-string 3 line))))
                (setq pad (match-beginning 2))
                (setq right (match-end 2))
                (if (= 0 old new)
                    (setq cont t)
                  (setq row (cons (and (> old 0) old) (and (> new 0) new))))))
            ;; No rules between the numbers and the code, nor between the
            ;; columns: the backgrounds and the gutter part them.
            (let ((ends (list (string-search "\ue001" line)
                              (string-search "\ue003" line))))
              (setq line (replace-regexp-in-string "[\ue000-\ue003]" " " line))
              ;; Only now, for replacing a character drops its properties.
              (dolist (end ends)
                (when end
                  (put-text-property end (1+ end) 'fate-review-code t line))))
            (when right
              (put-text-property right (length line) 'fate-review-right t line)
              ;; A character the font lacks is drawn with another, as wide
              ;; as that one likes, whatever delta and Emacs count it as.
              ;; So what pads the left column ends where the right one is
              ;; to begin, in columns of the font in use, scaled or not.
              (put-text-property
               pad right 'display
               `(space :align-to (,(string-width line 0 right) . width)) line))
            ;; Not the blank lines around the hunks, nor the header of a
            ;; hunk that only says it begins at the beginning.
            (unless (or (string-empty-p line)
                        (and (not row) (not lines)
                             (string-match-p "\\`• 1: *\\'" line)))
              (push (list line row cont) lines))))
        (puthash path (nreverse lines) rendered)))))

;;; Codediff

(defun fate/review--rows (file)
  "Return the diff of FILE laid out side by side, as (TEXT ROW CONT) lines.
See `fate/review--delta'; `fate/review-renderer' says which lays it out."
  (if (eq fate/review-renderer 'codediff)
      (with-memoization (gethash (plist-get file :path) fate-review--rendered)
        (fate/review--lay-out
         (fate/review--compared file) fate-review--width
         ;; In the colors of the code they are lines of.
         (and-let* ((headers (plist-get file :headers)))
           (cl-mapcar #'cons
                      (mapcar #'car headers)
                      (fate/review--fontify-code
                       (mapconcat #'cdr headers "\n")
                       (fate/review--mode (plist-get file :path))
                       (list (cons 0 (length headers))) nil nil)))))
    (fate/review--delta file)))

(defun fate/review--compared (file)
  "Return what `fate/review--compare' says of FILE, which a resize keeps.
A refresh parses the diff anew, so it is kept by what it depends on."
  (with-memoization
      (gethash (list (plist-get file :path) (plist-get file :old-path)
                     (oref forge-buffer-topic base-rev)
                     (oref forge-buffer-topic head-rev)
                     fate/review-context fate/review-ignore-whitespace)
               (with-memoization fate-review--compared
                 (make-hash-table :test #'equal)))
    (fate/review--compare file)))

(defun fate/review--texts (file)
  "Return the old and the new text of FILE, as the forge compares them.
Those of the files shown after it come along: git takes longer to start
than to read a file."
  (or (plist-get file :texts)
      (let* ((pullreq forge-buffer-topic)
             (head (oref pullreq head-rev))
             ;; With the rendered diffs, which go when the commits move.
             (base (with-memoization (gethash :merge-base fate-review--rendered)
                     (magit-git-string "merge-base" (oref pullreq base-rev)
                                       head)))
             (files (cons file
                          (take 20 (seq-remove
                                    (##or (plist-get % :texts)
                                          (plist-get % :binary)
                                          (plist-get % :submodule)
                                          (fate/review--viewed-p %)
                                          (fate/review--fold-reason %))
                                    (cdr (memq file fate-review--files))))))
             (texts (fate/review--blobs
                     (mapcan (##list (and (not (equal (plist-get % :status) "A"))
                                          (concat base ":" (plist-get % :old-path)))
                                     (and (not (equal (plist-get % :status) "D"))
                                          (concat head ":" (plist-get % :path))))
                             files))))
        (dolist (file files)
          ;; Kept with the file, which a refresh makes anew.
          (nconc file (list :texts (list (or (pop texts) "") (or (pop texts) "")))))
        (plist-get file :texts))))

(defun fate/review--blobs (objects)
  "Return the contents of OBJECTS, each REV:PATH or nil, nil if missing."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (encode-coding-string
             (mapconcat (##concat (or % "") "\n") objects) 'utf-8))
    (let ((coding-system-for-read 'binary)
          (coding-system-for-write 'binary))
      (call-process-region (point-min) (point-max) magit-git-executable
                           t t nil "cat-file" "--batch"))
    (goto-char (point-min))
    (mapcar (lambda (_)
              (if (looking-at "[0-9a-f]+ blob \\([0-9]+\\)\n")
                  (let ((beg (match-end 0))
                        (size (string-to-number (match-string 1))))
                    (goto-char (+ beg size 1))
                    (decode-coding-string (buffer-substring beg (+ beg size))
                                          'utf-8))
                (forward-line)
                nil))
            objects)))

(defun fate/review--compare (file &optional texts)
  "Return the hunks of FILE as codediff sees them, of TEXTS if given.
A hunk is a list of (OLD NEW CHANGED OLD-TEXT NEW-TEXT): lines paired as
in VS Code, OLD or NEW nil where the other side has more lines there.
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
               (count (length rows))
               (lines (plist-get file :lines))
               (shown (make-bool-vector count nil))
               (inner (mapcan (##append (plist-get % :inner) nil) changes))
               (hunks nil)
               (hunk nil))
    (dotimes (k count)
      (pcase-let ((`(,o ,n ,changed) (aref rows k)))
        (cond (changed
               (cl-loop for i from (max 0 (- k fate/review-context))
                        to (min (1- count) (+ k fate/review-context))
                        do (aset shown i t)))
              ((or (and o (gethash (cons 'old (1+ o)) lines))
                   (and n (gethash (cons 'new (1+ n)) lines)))
               (aset shown k t)))))
    (dotimes (k (1+ count))
      (cond ((and (< k count) (aref shown k)) (push (aref rows k) hunk))
            (hunk (push (nreverse hunk) hunks) (setq hunk nil))))
    (setq hunks (nreverse hunks))
    (let* ((mode (fate/review--mode (plist-get file :path)))
           (old-lines (fate/review--fontify-code
                       old mode (fate/review--spans hunks #'car)
                       (mapcar (##cons (aref % 0) (aref % 1)) inner)
                       'fate-review-removed-refine))
           (new-lines (fate/review--fontify-code
                       new mode (fate/review--spans hunks #'cadr)
                       (mapcar (##cons (aref % 2) (aref % 3)) inner)
                       'fate-review-added-refine)))
      (let ((moved (fate/review--moved file)))
        (mapcar (##mapcar (pcase-lambda (`(,o ,n ,changed))
                            (list o n changed
                                  (and o (aref old-lines o))
                                  (and n (aref new-lines n))
                                  (and changed
                                       (cons (and o (gethash (cons 'old (1+ o))
                                                             moved))
                                             (and n (gethash (cons 'new (1+ n))
                                                             moved))))))
                          %)
                hunks)))))

(defun fate/review--moved (file)
  "Return a hash table of the (SIDE . LINE)s of FILE git found moved.
From or to anywhere in the diff: git marks them in the patch of
`fate/review--diff' by color, which it computes for all files at once."
  (let ((moved (make-hash-table :test #'equal)) (old 0) (new 0))
    (dolist (line (split-string (or (plist-get file :patch) "") "\n"))
      (when (string-match "\\`\\(\e\\[[0-9;]*m\\)?\\([-+ @]\\)" line)
        (let ((color (match-string 1 line)))
          (pcase (aref line (match-beginning 2))
            (?@ (when (string-match "@@ -\\([0-9]+\\)[^+]*\\+\\([0-9]+\\)" line)
                  (setq old (string-to-number (match-string 1 line))
                        new (string-to-number (match-string 2 line)))))
            (?- (when (equal color "\e[1;35m")
                  (puthash (cons 'old old) t moved))
                (incf old))
            (?+ (when (equal color "\e[1;36m")
                  (puthash (cons 'new new) t moved))
                (incf new))
            (_ (incf old) (incf new))))))
    moved))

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
                    (when (or o n)
                      (push (list o n changed) rows))))
                (same (to)
                  (while (< i to)
                    (row i j nil)
                    (incf i) (incf j))))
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

(defun fate/review--spans (hunks side)
  "Return the (FROM . TO) lines HUNKS show on SIDE, `car' or `cadr'."
  (delq nil (mapcar (lambda (hunk)
                      (when-let* ((numbers (delq nil (mapcar side hunk))))
                        (cons (apply #'min numbers) (1+ (apply #'max numbers)))))
                    hunks)))

(defun fate/review--mode (path)
  "Return the major mode for a file at PATH, by `auto-mode-alist'."
  ;; ponytail: regexps only, not the functions in it, which may load a
  ;; package to answer (go-mode's does, in 60 ms), nor the contents
  ;; of the file; use `set-auto-mode' if a review ever needs those.
  (let* ((mode (cdr (seq-find (##and (stringp (car %))
                                     (string-match-p (car %) path))
                              auto-mode-alist)))
         ;; (REGEXP FUNCTION NON-NIL) is for a suffix such as .gz.
         (mode (or (and (functionp mode) mode) 'fundamental-mode)))
    (if (fboundp 'major-mode-remap) (major-mode-remap mode) mode)))

(defun fate/review--add-face (beg end face &optional object)
  "Add FACE below the `font-lock-face' from BEG to END in OBJECT.
Not as a `face', which would hide the `font-lock-face' of the text."
  (while (< beg end)
    (let ((next (next-single-property-change beg 'font-lock-face object end))
          (was (get-text-property beg 'font-lock-face object)))
      (put-text-property beg next 'font-lock-face
                         (append (if (keywordp (car-safe was))
                                     (list was)
                                   (ensure-list was))
                                 (list face))
                         object)
      (setq beg next))))

(defun fate/review--fontify-code (text mode spans inner refine)
  "Return a vector of the lines of TEXT, those in SPANS colored by MODE.
SPANS are (FROM . TO) zero-based lines, the others are nil.  INNER are
\(FROM . TO) UTF-16 offsets into TEXT of what changed, which get REFINE."
  (let ((lines (make-vector (1+ (cl-count ?\n text)) nil))
        unit)
    ;; One buffer for each mode: in a new one a mode compiles its
    ;; queries again, which takes longer than fontifying a file.
    (with-current-buffer (let ((name (format " *fate-review-%s*" mode)))
                           (or (get-buffer name)
                               ;; Once, even if it fails.
                               (with-current-buffer (get-buffer-create name)
                                 (ignore-errors
                                   (delay-mode-hooks (funcall mode)))
                                 (current-buffer))))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text))
      ;; Codediff counts in UTF-16, where a character past the Basic
      ;; Multilingual Plane takes two.
      (goto-char (point-min))
      (setq unit (if (progn (skip-chars-forward "\u0000-\uFFFF") (eobp))
                     #'identity
                   (let ((table (make-hash-table)) (u 0))
                     (dotimes (i (length text))
                       (puthash u i table)
                       (incf u (if (> (aref text i) #xFFFF) 2 1)))
                     (puthash u (length text) table)
                     (##gethash % table 0))))
      (pcase-dolist (`(,from . ,to) spans)
        (goto-char (point-min))
        (forward-line from)
        (let ((beg (point)))
          (forward-line (- to from))
          (ignore-errors (font-lock-ensure beg (point)))
          ;; As text properties of their own, which font-lock leaves be.
          (let ((pos beg))
            (while (< pos (point))
              (let ((next (next-single-property-change pos 'face nil (point))))
                (when-let* ((face (get-text-property pos 'face)))
                  (put-text-property pos next 'font-lock-face face))
                (setq pos next))))))
      (pcase-dolist (`(,from . ,to) inner)
        (fate/review--add-face (1+ (funcall unit from)) (1+ (funcall unit to))
                               refine))
      (pcase-dolist (`(,from . ,to) spans)
        (goto-char (point-min))
        (forward-line from)
        (dotimes (k (- to from))
          (let ((line (buffer-substring (point) (pos-eol))))
            (remove-text-properties 0 (length line) '(face nil) line)
            ;; Delta's limits: a line of a minified file can fill
            ;; hundreds of screens, and takes seconds to wrap.
            (when (> (length line) 2000)
              (setq line (concat (substring line 0 2000)
                                 (propertize (format " … %d more characters"
                                                     (- (length line) 2000))
                                             'font-lock-face 'shadow))))
            (aset lines (+ from k) (string-replace "\t" "    " line)))
          (forward-line))))
    lines))

(defun fate/review--lay-out (hunks width &optional headers)
  "Lay HUNKS out side by side in WIDTH columns, as (TEXT ROW CONT) lines.
HEADERS are those of git's hunks, see `fate/review--parse-diff'."
  (let* ((half (/ width 2))
         (rooms (list (- half 8) (- width half 8)))
         (result nil))
    (cl-flet ((pieces (text room)
                (if (<= (string-width text) room)
                    (list text)
                  (split-string (fate/review--wrap text room) "\n")))
              (side (number piece face first end &optional alone)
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
                        (let ((piece (copy-sequence (or piece ""))))
                          ;; What a moved line is paired with here is
                          ;; not what it was, and in one alone each word
                          ;; is new, so no words are marked.
                          (when (or alone (eq face 'fate-review-moved))
                            (let ((pos 0))
                              (while (< pos (length piece))
                                (let ((next (next-single-property-change
                                             pos 'font-lock-face piece
                                             (length piece)))
                                      (was (get-text-property
                                            pos 'font-lock-face piece)))
                                  (when (and (consp was)
                                             (not (keywordp (car was))))
                                    (put-text-property
                                     pos next 'font-lock-face
                                     (seq-difference
                                      was '(fate-review-removed-refine
                                            fate-review-added-refine))
                                     piece))
                                  (setq pos next)))))
                          (when face
                            (fate/review--add-face 0 (length piece) face piece))
                          piece)
                        (apply #'propertize " "
                               'display `(space :align-to ,end)
                               (and face (list 'font-lock-face face))))))
      (dolist (hunk hunks)
        (pcase-let ((`(,o ,n) (car hunk)))
          ;; Not before what begins at the beginning.
          (unless (and (memq o '(0 nil)) (memq n '(0 nil)) (not result))
            (let* ((line (1+ (or n o)))
                   ;; What git names the hunk this one begins in by.
                   (name (cdr (seq-find (##<= (car %) line) headers)))
                   ;; A band across, the name where the code begins.
                   (text (concat (propertize "     ⋯ " 'font-lock-face 'shadow)
                                 (and name (copy-sequence
                                            (truncate-string-to-width
                                             name (- width 8))))
                                 (propertize " " 'display
                                             `(space :align-to ,width)))))
              (fate/review--add-face 0 (length text) 'fate-review-hunk text)
              (push (list text nil nil) result))))
        (pcase-dolist (`(,o ,n ,changed ,old ,new ,moved) hunk)
          (let* ((left (and o (pieces old (nth 0 rooms))))
                 (right (and n (pieces new (nth 1 rooms))))
                 (row (cons (and o (1+ o)) (and n (1+ n)))))
            (dotimes (k (max (length left) (length right)))
              (push (list (concat
                           (side o (nth k left)
                                 (and changed o (if (car moved)
                                                    'fate-review-moved
                                                  'fate-review-removed))
                                 (= k 0) half (not n))
                           (propertize
                            (side n (nth k right)
                                  (and changed n (if (cdr moved)
                                                     'fate-review-moved
                                                   'fate-review-added))
                                  (= k 0) width (not o))
                            'fate-review-right t))
                          row (> k 0))
                    result))))))
    (nreverse result)))

;;; API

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

(defun fate/review--gitlab-position (pullreq draft)
  (let* ((path  (plist-get draft :path))
         (end   (plist-get draft :end))
         ;; A single line is a range too, as on Gitlab's own page: a
         ;; draft note without one is an internal server error (19.5).
         (start (or (plist-get draft :start) end)))
    (with-slots (base-rev head-rev) pullreq
      `((position_type . "text")
        (base_sha  . ,(magit-git-string "merge-base" base-rev head-rev))
        (start_sha . ,base-rev)
        (head_sha  . ,head-rev)
        (new_path  . ,path)
        (old_path  . ,(plist-get draft :old-path))
        ,@(fate/review--gitlab-line end)
        (line_range
         (start . ,(fate/review--gitlab-range start path))
         (end   . ,(fate/review--gitlab-range end path)))))))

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
  (if-let* ((id (plist-get draft :reply-id)))
      (forge--rest pullreq "POST"
        (format "/projects/:project/merge_requests/:number/discussions/%s/notes"
                id)
        `((body . ,(plist-get draft :body))))
    (forge--rest pullreq "POST"
      "/projects/:project/merge_requests/:number/discussions"
      `((body . ,(plist-get draft :body))
        (position . ,(fate/review--gitlab-position pullreq draft))))))

(cl-defgeneric fate/review--verdicts (repo pullreq)
  "Return the verdicts a review can have, for `read-multiple-choice'.")

(cl-defmethod fate/review--verdicts ((repo forge-github-repository) pullreq)
  ;; Github refuses a verdict on one's own pull-request.
  (if (equal (oref pullreq author)
             (ghub--username (oref repo apihost)))
      '((?c "comment"))
    '((?c "comment") (?a "approve") (?r "request changes"))))

(cl-defmethod fate/review--verdicts ((_ forge-gitlab-repository) _pullreq)
  '((?c "comment") (?a "approve") (?r "request changes")))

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

(defconst fate/review--gitlab-notes
  "/projects/:project/merge_requests/:number/draft_notes")

(defun fate/review--gitlab-note (pullreq draft)
  "Return the parameters of a draft note of PULLREQ for DRAFT."
  `((note . ,(plist-get draft :body))
    ,@(if-let* ((id (plist-get draft :reply-id)))
          `((in_reply_to_discussion_id . ,id))
        `((position . ,(fate/review--gitlab-position pullreq draft))))))

(defun fate/review--gitlab-send (pullreq method resource params)
  "Send PARAMS to RESOURCE of PULLREQ, trying again once on a server error.
Gitlab now and then fails one of several notes made in a row, and
the same note goes through when sent again."
  (condition-case err
      (forge--rest pullreq method resource params)
    (ghub-http-error
     (if (eq (nth 1 err) 500)
         (forge--rest pullreq method resource params)
       (signal (car err) (cdr err))))))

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
      (cl-incf fate-review--sending))
    (forge--rest pullreq (if id "PUT" "POST")
      (if id (format "%s/%s" fate/review--gitlab-notes id)
        fate/review--gitlab-notes)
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
  (when (buffer-live-p review)
    (with-current-buffer review
      (cl-decf fate-review--sending)
      (when-let* ((note)
                  (current (seq-find (##equal (plist-get % :id)
                                              (plist-get draft :id))
                                     (plist-get fate-review--store :drafts)))
                  (_(memq (plist-get current :note-id) (list nil note))))
        (fate/review--set-draft
         (plist-put (plist-put (copy-sequence current) :note-id note)
                    :sent body))
        t))))

(defun fate/review--forget-note (pullreq review note)
  "Delete the unpublished NOTE of PULLREQ, or else before REVIEW is submitted."
  (forge--rest pullreq "DELETE" (format "%s/%s" fate/review--gitlab-notes note)
    nil
    :callback #'ignore
    :errorback
    (lambda (&rest _)
      (when (buffer-live-p review)
        (with-current-buffer review
          (setq fate-review--store
                (plist-put fate-review--store :orphans
                           (cons note (plist-get fate-review--store
                                                 :orphans))))
          (fate/review--write-store))))))

(cl-defmethod fate/review--submit ((_ forge-gitlab-repository)
                                   pullreq drafts verdict body done)
  ;; A draft note on the server is not lost: if a later step fails, the
  ;; next attempt publishes it along with the rest, so it is done now.
  (dolist (draft drafts)
    (let ((id (plist-get draft :note-id)))
      (cond ((not id)
             (fate/review--gitlab-send pullreq "POST" fate/review--gitlab-notes
                                       (fate/review--gitlab-note pullreq draft)))
            ((not (equal (plist-get draft :sent) (plist-get draft :body)))
             (fate/review--gitlab-send
              pullreq "PUT" (format "%s/%s" fate/review--gitlab-notes id)
              `((note . ,(plist-get draft :body)))))))
    (funcall done draft))
  (unless (string-empty-p body)
    (fate/review--gitlab-send pullreq "POST" fate/review--gitlab-notes
                              `((note . ,body))))
  (when (or drafts (not (string-empty-p body)) (eq verdict ?r))
    ;; A Gitlab that cannot request changes marks it reviewed instead.
    (forge--rest pullreq "POST" (concat fate/review--gitlab-notes "/bulk_publish")
      (and (eq verdict ?r) '((reviewer_state . "requested_changes")))))
  (when (eq verdict ?a)
    (forge--rest pullreq "POST"
      "/projects/:project/merge_requests/:number/approve")))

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
  (ghub-query
    '(query
      (repository
       [(owner $owner String!) (name $name String!)]
       (pullRequest
        [(number $number Int!)]
        baseRefOid headRefOid
        (reviewThreads
         [(:edges t)]
         id isResolved path diffSide line originalLine startLine
         (comments
          [(:edges t)]
          databaseId (author login) body createdAt diffHunk))
        (comments
         [(:edges t)]
         id (author login) body createdAt))))
    `((owner . ,(oref repo owner))
      (name . ,(oref repo name))
      (number . ,(oref pullreq number)))
    :auth 'forge :host (oref repo apihost)
    :errorback (lambda (err &rest _) (funcall fail err))
    :callback
    (lambda (data)
      ;; The value is the cons (data . ALIST), not an alist with a data key.
      (let-alist (cdr data)
        (fate/review--follow pullreq
                             .repository.pullRequest.baseRefOid
                             .repository.pullRequest.headRefOid)
        (funcall
         then
         (nconc
          (mapcar
           (lambda (comment)
             (let-alist comment
               (list :id .id :plain t
                     :comments (list (list .author.login .createdAt .body)))))
           .repository.pullRequest.comments)
          (mapcar
           (lambda (thread)
             (let ((comments (alist-get 'comments thread)))
               (let-alist thread
                 (list :id .id
                       :reply-id (alist-get 'databaseId (car comments))
                       :resolved .isResolved
                       :path .path
                       :side (if (equal .diffSide "LEFT") 'old 'new)
                       :line .line
                       :orig-line .originalLine
                       :start-line .startLine
                       :hunk (alist-get 'diffHunk (car comments))
                       :comments
                       (mapcar (lambda (comment)
                                 (let-alist comment
                                   (list .author.login .createdAt .body)))
                               comments)))))
           .repository.pullRequest.reviewThreads)))))))

(cl-defmethod fate/review--threads ((_ forge-gitlab-repository)
                                    pullreq then fail)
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
                               (mapcar (lambda (note)
                                         (let-alist note
                                           (list .author.username .created_at .body)))
                                       notes)))))))
        discussions)))))

(cl-defgeneric fate/review--status (_repo _pullreq _then)
  "Find out how PULLREQ stands and call THEN with that, as a plist.
Do not wait for it.  :ci is `success', `failed', `running' or nil,
:approved and :changes are the names of who approved it and of who
wants it changed."
  nil)

(cl-defmethod fate/review--status ((repo forge-github-repository) pullreq then)
  (ghub-query
    '(query
      (repository
       [(owner $owner String!) (name $name String!)]
       (pullRequest
        [(number $number Int!)]
        (commits [(last 1)]
                 (nodes (commit (statusCheckRollup state))))
        (latestOpinionatedReviews [(first 20)]
                                  (nodes state (author login))))))
    `((owner . ,(oref repo owner))
      (name . ,(oref repo name))
      (number . ,(oref pullreq number)))
    :auth 'forge :host (oref repo apihost)
    :errorback #'ignore
    :callback
    (lambda (data)
      (let-alist (cdr data)
        (let ((by (lambda (state)
                    (mapcan (lambda (review)
                              (let-alist review
                                (and (equal .state state)
                                     (list (or .author.login "(ghost)")))))
                            .repository.pullRequest.latestOpinionatedReviews.nodes))))
          (funcall
           then
           (list :ci (pcase (let-alist
                                (car .repository.pullRequest.commits.nodes)
                              .commit.statusCheckRollup.state)
                       ("SUCCESS" 'success)
                       ((or "FAILURE" "ERROR") 'failed)
                       ((pred stringp) 'running))
                 :approved (funcall by "APPROVED")
                 :changes (funcall by "CHANGES_REQUESTED"))))))))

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
    (let* ((host (oref repo apihost))
           (type (file-name-extension name)))
      (let-alist (fate/review--curl
                  name data
                  (concat "Authorization: Bearer "
                          (ghub--token host (ghub--username host) 'forge))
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
  (let ((host (oref repo apihost)))
    (alist-get 'markdown
               (fate/review--curl
                name data
                (concat "PRIVATE-TOKEN: "
                        (ghub--token host (ghub--username host 'gitlab)
                                     'forge nil 'gitlab))
                (format "%s://%s%s"
                        (if (member host ghub-insecure-hosts) "http" "https")
                        host
                        (forge--format-resource repo
                                                "/projects/:project/uploads"))
                "-F" "file=@%s"))))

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

(defun fate/review--write-store ()
  (let ((file (fate/review--store-file))
        (store fate-review--store))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (prin1 store (current-buffer)))))

(defun fate/review--set-draft (draft &optional remove)
  "Save DRAFT, replacing its previous version, or REMOVE it."
  (setq fate-review--store
        (plist-put fate-review--store :drafts
                   (append (seq-remove (##equal (plist-get % :id)
                                                (plist-get draft :id))
                                       (plist-get fate-review--store :drafts))
                           (and (not remove) (list draft)))))
  (fate/review--write-store))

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
  "t"       #'fate/review-toggle-resolved
  "v"       #'fate/review-toggle-viewed
  "e"       #'fate/review-ediff
  "E"       #'fate/review-ediff
  ;; In Magit these move by section, here from file to file, and the
  ;; former from change to change.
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
  "L"       #'fate/review-toggle-renderer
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
  (add-hook 'magit-section-set-visibility-hook #'fate/review--visibility -90 t)
  (add-hook 'magit-refresh-buffer-hook
            (lambda () (fate/review--goto fate-review--where)) nil t)
  (add-hook 'window-size-change-functions #'fate/review--fit nil t)
  (add-hook 'post-command-hook #'fate/review--peek nil t)
  (setq-local redisplay-highlight-region-function
              #'fate/review--highlight-region)
  (setq-local region-extract-function #'fate/review--region-extract)
  ;; Set here as well, for a `defvar' evaluated again keeps the default
  ;; an older version of this file gave it.
  (setq fate-review--threads nil)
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
                  (progn (move-to-column width)
                         (not (bolp))))
        (if (re-search-backward "[^ \t\n]\\([ \t]+\\)" (pos-bol) t)
            (replace-match "\n" t t nil 1)
          (insert "\n"))
        (end-of-line))
      (forward-line))
    (buffer-string)))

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
           (let ((api (oref repo apihost)))
             (cons url (concat "Authorization: Bearer "
                               (ghub--token api (ghub--username api)
                                            'forge)))))
          ((string-suffix-p ".githubusercontent.com" (or host ""))
           (list url)))))

(cl-defmethod fate/review--image-request ((repo forge-gitlab-repository) url)
  ;; An upload is a path in the project, which only a browser that is
  ;; logged in may fetch, but the API hands it out for the token.
  (let ((api (oref repo apihost)))
    (and (string-match "\\`\\(?:https?://\\([^/]+\\)\\)?/\\(?:.*/\\)?uploads/\\([0-9a-f]+\\)/\\([^?#]+\\)" url)
         (member (match-string 1 url) (list nil (oref repo githost)))
         (cons (format "%s://%s%s"
                       (if (member api ghub-insecure-hosts) "http" "https")
                       api
                       (forge--format-resource
                        repo (format "/projects/:project/uploads/%s/%s"
                                     (match-string 2 url)
                                     (match-string 3 url))))
               (concat "PRIVATE-TOKEN: "
                       (ghub--token api (ghub--username api 'gitlab)
                                    'forge nil 'gitlab))))))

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
      (let* ((image
              (pcase (gethash what fate-review--media)
                (`(,type . ,data)
                 ;; Of what is no image `create-image' makes nil, or an
                 ;; error.
                 (or (ignore-errors
                       (create-image data type t
                                     :max-width (/ (frame-pixel-width) 2)
                                     :max-height (/ (frame-pixel-height) 2)))
                     "not a picture Emacs can show"))
                ('pending "loading…")
                (_ "could not be loaded")))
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

(defun fate/review--fontify (body)
  "Return the markdown BODY fontified, with its markup hidden.
By `markdown-ts-mode' where that works, which takes a tenth of the
time for a long description, and else the way Forge does it."
  (condition-case nil
      (with-current-buffer (get-buffer-create " *fate-review-markdown*")
        ;; One buffer for all there is to fontify: in a new one the mode
        ;; compiles its queries again, which takes longer than a comment.
        (unless (derived-mode-p 'markdown-ts-mode)
          (require 'markdown-ts-mode)
          ;; Without them the mode would offer to install them.
          (unless (seq-every-p #'treesit-language-available-p
                               '(markdown markdown-inline))
            (error "No grammar"))
          (delay-mode-hooks (markdown-ts-mode))
          (setq-local markdown-ts-hide-markup t))
        (erase-buffer)
        (insert body)
        (font-lock-ensure)
        (let ((text (buffer-string))
              (pos 0)
              next)
          ;; As Forge does: `face' does not last where font-lock is on.
          (while (< pos (length text))
            (setq next (next-single-property-change pos 'face text
                                                    (length text)))
            (put-text-property pos next 'font-lock-face
                               (get-text-property pos 'face text) text)
            (setq pos next))
          ;; Its links are buttons, which would take RET from the review.
          (remove-list-of-text-properties
           0 (length text) '(face button category action help-echo) text)
          text))
    (error (forge--fontify-markdown body))))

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

(defun fate/review--insert-comment (author note body width &optional repo)
  "Insert the comment BODY by AUTHOR, with NOTE, no wider than WIDTH.
Its pictures are marked if REPO, where they are from, is given."
  (insert (propertize author 'font-lock-face 'forge-post-author)
          " "
          note
          "\n"
          (fate/review--markdown body width repo)
          "\n\n"))

(defun fate/review--indented (prefix fn)
  "Return what FN inserts, with PREFIX before each of its lines.
A thread is indented with text, which is marked `fate-review-indent'
for what is to skip it: point, the highlight and copying.  It is not
a `line-prefix': a screen line takes that from its first character
even if that is hidden, so whatever follows a folded thread would be
indented like the thread instead of like itself."
  (let ((prefix (propertize prefix 'fate-review-indent t)))
    (with-temp-buffer
      (funcall fn)
      (goto-char (point-min))
      (while (not (eobp))
        (insert prefix)
        (forward-line))
      (buffer-string))))

(defface fate-review-thread
  '((t :inherit magit-diff-context-highlight :extend t))
  "Face of the background of a thread, which sets it apart from the code."
  :group 'faces)

(defun fate/review--card (beg end)
  "Lay the background of a thread under the lines from BEG to END.
From its rule on, to the edge of the window, not under its indentation."
  (save-excursion
    (goto-char beg)
    (while (< (point) end)
      (let ((pos (max (pos-bol)
                      (- (next-single-property-change
                          (pos-bol) 'fate-review-indent nil (pos-eol))
                         2)))
            (eol (min end (1+ (pos-eol)))))
        (fate/review--add-face pos eol 'fate-review-thread)
        (goto-char eol)))))

(defun fate/review--goto-thread (section)
  "Move point to the thread SECTION, past its indentation."
  (goto-char (oref section start))
  (skip-chars-forward " ┃"))

(defun fate/review--insert-thread (thread)
  "Insert THREAD, which may also be a draft of one, as a section at point."
  (let* ((repo (forge-get-repository forge-buffer-topic))
         (draft (plist-get thread :draft))
         (reply (plist-get thread :reply-draft))
         (comments (plist-get thread :comments))
         (resolved (plist-get thread :resolved))
         (unsent (propertize "draft, not sent" 'font-lock-face 'warning))
         ;; Below the side it is about, if that leaves enough room.
         (prefix (concat
                  (make-string
                   (if (and (eq (plist-get thread :side) 'new)
                            (fate/review--item-file thread)
                            (> (or fate-review--width 0) 160))
                       (+ 6 (/ fate-review--width 2))
                     6)
                   ?\s)
                  (propertize "┃ " 'font-lock-face
                              (cond ((or draft reply) 'warning)
                                    (resolved 'shadow)
                                    ('magit-section-heading)))))
         (width (max 20 (- (or fate-review--width 80) (length prefix) 1)))
         (beg (point)))
    (magit-insert-section (fate-review-thread-section
                           thread (and resolved (not reply)))
      (magit-insert-heading
        (concat
         (propertize prefix 'fate-review-indent t)
         (cond (draft (propertize "✎ Draft" 'font-lock-face 'warning))
               (resolved (propertize "✓ Resolved" 'font-lock-face 'shadow))
               ((propertize "● Thread"
                            'font-lock-face 'magit-section-heading)))
         (propertize
          (concat
           (and comments
                (format " · %s · %d comment%s"
                        (or (caar comments) "(ghost)")
                        (length comments)
                        (if (cdr comments) "s" "")))
           (and-let* ((start (or (plist-get thread :start-line)
                                 (nth (if (eq (plist-get thread :side) 'old)
                                          1 2)
                                      (plist-get thread :start))))
                      (end (or (plist-get thread :line)
                               (plist-get thread :orig-line)))
                      (_(/= start end)))
             (format " · lines %s–%s" start end))
           (and (not (fate/review--item-file thread))
                (plist-get thread :path)
                (format " · %s:%s (outdated)"
                        (plist-get thread :path)
                        (or (plist-get thread :line)
                            (plist-get thread :orig-line)
                            ""))))
          'font-lock-face 'shadow)
         (and reply (propertize " · ✎ draft reply" 'font-lock-face 'warning))))
      (insert
       (fate/review--indented
        prefix
        (lambda ()
          (when-let* ((_(not (plist-get thread :line)))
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
             body width repo))
          (when-let* ((mine (or reply (and draft thread))))
            (fate/review--insert-comment "you" unsent (plist-get mine :body)
                                         width repo))))))
    (fate/review--card beg (point))))

(defun fate/review--insert-file (file items hide)
  "Insert FILE as a section, with those of ITEMS that belong into it.
Do not insert its diff yet if HIDE is non-nil."
  (let ((at (make-hash-table :test #'equal))
        (viewed (fate/review--viewed-p file))
        (fate-review--hide (if hide 'hide 'show)))
    (dolist (item items)
      (when (eq (fate/review--item-file item) file)
        (let ((key (cons (plist-get item :side) (plist-get item :line))))
          (puthash key (append (gethash key at) (list item)) at))))
    (magit-insert-section (fate-review-file-section (plist-get file :path)
                                                    hide)
      (magit-insert-heading
        (concat
         (if viewed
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
         (let ((open 0) (drafts 0) (all 0))
           (maphash (lambda (_ items)
                      (dolist (item items)
                        (when (or (plist-get item :draft)
                                  (plist-get item :reply-draft))
                          (incf drafts))
                        (unless (plist-get item :draft)
                          (incf all)
                          (unless (plist-get item :resolved)
                            (incf open)))))
                    at)
           (concat
            (and (> all 0)
                 (propertize (format "  %d open of %d thread%s" open all
                                     (if (= all 1) "" "s"))
                             'font-lock-face 'shadow))
            (and (> drafts 0)
                 (propertize (format "  ✎ %d" drafts)
                             'font-lock-face 'warning))
            (and-let* ((reason (fate/review--fold-reason file)))
              (propertize (concat "  " reason) 'font-lock-face 'shadow))))))
      (magit-insert-section-body
        (cond
          ((plist-get file :binary)
           (insert (if (eq (plist-get file :generated) t)
                       "      (no diff, see .gitattributes)\n"
                     "      (binary file)\n")))
          ((plist-get file :submodule)
           (insert "      (submodule " (plist-get file :submodule) ")\n"))
          ((= 0 (hash-table-count (plist-get file :lines)))
           (insert "      (no changes to the content)\n"))
          (t
           (let (row change)
             (cl-flet ((flush ()
                         (dolist (key (list (cons 'old (car row))
                                            (cons 'new (cdr row))))
                           (mapc #'fate/review--insert-thread
                                 (gethash key at)))))
               (pcase-dolist (`(,text ,this ,cont) (fate/review--rows file))
                 (unless cont
                   (flush)
                   (setq row this)
                   ;; Context is on both sides, and the same on both.
                   (setq change
                         (and row
                              (not (and (car row) (cdr row)
                                        ;; Or outside git's diff.
                                        (memq (car (gethash
                                                    (cons 'old (car row))
                                                    (plist-get file :lines)))
                                              '(?\s nil)))))))
                 (insert (propertize text 'fate-review-row row
                                     'fate-review-change change)
                         "\n"))
               (flush)))))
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
           (concat (format " · %d line%s" (length lines) (if (cdr lines) "s" ""))
                   (and (> pictures 0)
                        (format " · %d picture%s" pictures
                                (if (= pictures 1) "" "s"))))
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

(defun fate/review-description ()
  "Go to the description and unfold all of it."
  (interactive)
  (let ((section (or (fate/review--section 'fate-review-description)
                     (user-error "No description"))))
    (push-mark)
    (goto-char (oref section start))
    (mapc #'magit-section-show (oref section children))))

(defun fate/review--section (type &optional value)
  "Return the top-level section of TYPE, and with VALUE if non-nil."
  (seq-find (##and (eq (oref % type) type)
                   (or (not value) (equal (oref % value) value)))
            (oref magit-root-section children)))

(defun fate/review--where ()
  "Return what point is on, for `fate/review--goto'."
  (let ((section (magit-current-section))
        (file (fate/review--file-section)))
    (list (and file (oref file value))
          (and (fate-review-thread-section-p section)
               (plist-get (oref section value) :id))
          (get-text-property (pos-bol) 'fate-review-row)
          (current-column)
          ;; How far down the window it is, to redraw it right there.
          (and-let* ((window (get-buffer-window))
                     (_(pos-visible-in-window-p (point) window)))
            (with-selected-window window
              (count-screen-lines (window-start) (pos-bol)))))))

(defun fate/review--goto (where)
  "Move point back to WHERE it was: the same thread, or line of the diff,
and as far down the window.  Magit only gets as far as the section,
which here is a whole file."
  (pcase-let* ((`(,path ,id ,row ,column ,down) where)
               (file (and path (fate/review--section 'fate-review-file-section
                                                     path))))
    (cond
      (id (magit-map-sections
           (lambda (section)
             (when (and (fate-review-thread-section-p section)
                        (equal (plist-get (oref section value) :id) id))
               (fate/review--goto-thread section)))))
      ((and file row)
       (goto-char (oref file start))
       (if-let* ((match (save-excursion
                          (text-property-search-forward
                           'fate-review-row row #'equal)))
                 (_(< (prop-match-beginning match) (oref file end))))
           (progn (goto-char (prop-match-beginning match))
                  (move-to-column column))
         (goto-char (oref file start))))
      (file (goto-char (oref file start))))
    ;; What was being read stays where it was on the screen, however
    ;; much has come or gone above it.
    (when-let* ((down)
                (window (get-buffer-window)))
      (set-window-point window (point))
      (with-selected-window window
        (recenter down)))))

(defun fate/review--render-pending (buffer)
  "Show the diff of one more file in BUFFER, and then of the next.
Rendering everything at once makes opening a big pull-request slow."
  (when (buffer-live-p buffer)
    ;; Through its window, if any, for that has a point of its own.
    (with-selected-window (or (get-buffer-window buffer t) (selected-window))
      (with-current-buffer buffer
        (when (consp fate-review--pending)
          (unless (input-pending-p)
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
          (list (format "viewed %d/%d file%s"
                        (seq-count #'fate/review--viewed-p files)
                        (length files) (if (cdr files) "s" ""))
                (concat
                 (propertize
                  (format "+%d" (apply #'+ (mapcar (##plist-get % :added) files)))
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
                                 (propertize " → " 'face 'shadow)
                                 (propertize (or base-ref "?")
                                             'face 'magit-branch-remote)))
                   right)))
        ;; The title is what gives way in a narrow window.
        (bar (truncate-string-to-width
              title (max 8 (- (window-width) (string-width (bar "")) 1))
              nil nil "…"))))))

(defun fate/review--header-line (&optional pos)
  "Return the header line: how the pull-request stands and, at its right,
what is left to do in it.  Once the heading of the file at the top of
the window, or at POS, has scrolled out of sight, that heading is shown
instead of how the pull-request stands."
  (let* ((pos (or pos (window-start)))
         (section (fate/review--file-section pos))
         (files fate-review--files)
         (status fate-review--status)
         (open (seq-count (##not (plist-get % :resolved)) fate-review--threads))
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
          (propertize
           (format "%d/%d"
                   (1+ (seq-position files (oref section value)
                                     (##equal (plist-get %1 :path) %2)))
                   (length files))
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
                         (string-join names ", "))))))
     (list (cond (fate-review--fetch
                  (propertize "fetching threads…" 'face 'shadow))
                 ((> open 0)
                  (propertize (format "%d open thread%s" open
                                      (if (= open 1) "" "s"))
                              'face 'warning))
                 ((propertize "no open threads" 'face 'shadow)))
           (and (> drafts 0)
                (propertize (format "✎ %d to submit" drafts) 'face 'warning))
           (substitute-command-keys
            "\\<fate-review-mode-map>\\[fate/review-menu] keys")))))

(defun fate/review--fetch-threads (repo pullreq)
  "Fetch the review threads of PULLREQ and show them once they are here.
Until then the diff can be read, which is all some reviews need."
  (let* ((buffer (current-buffer))
         (fetch (setq fate-review--fetch (list pullreq)))
         (revs (list (oref pullreq base-rev) (oref pullreq head-rev)))
         (drawing t)
         (done
          (lambda (threads &optional failure)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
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
                      (setq fate-review--threads threads))
                    (cond (drawing) ;answered at once, the caller draws
                          ((or moved (not (or failure same)))
                           (fate/review--refresh))
                          ((force-mode-line-update))))))))))
    (condition-case err
        (fate/review--threads repo pullreq done
                              (lambda (err) (funcall done nil err)))
      (error (funcall done nil (error-message-string err))))
    (setq drawing nil)))

(defun fate-review-refresh-buffer ()
  (let* ((pullreq (closql-reload forge-buffer-topic))
         (repo (forge-get-repository pullreq))
         (width (1- (window-body-width (get-buffer-window nil t))))
         (first (eq fate-review--pending 'unset))
         (old (and (not first) magit-root-section))
         ;; Folded only until their turn comes, not by the user.
         (waiting (and (consp fate-review--pending) fate-review--pending))
         (current (car fate-review--where))
         (budget 150))
    (setq forge-buffer-topic pullreq)
    ;; Of the rows Forge keeps, (ID LOGIN NAME), only who it is.
    (setq fate-review--reviewers (mapcar #'cadr (oref pullreq review-requests)))
    (unless (eql width fate-review--width)
      (setq fate-review--width width)
      (clrhash fate-review--rendered))
    (when (eq fate-review--fetch t)
      (let ((buffer (current-buffer)))
        ;; If this fails so does fetching the threads, which says so.
        (ignore-errors
          (fate/review--status
           repo pullreq
           (lambda (status)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq fate-review--status status)
                 (force-mode-line-update)))))))
      (fate/review--fetch-threads repo pullreq))
    (setq fate-review--files (fate/review--diff pullreq))
    (setq fate-review--store (fate/review--read-store))
    (setq fate-review--pending nil)
    (let* ((items (fate/review--items))
           (other (seq-remove #'fate/review--item-file items)))
      (magit-insert-section (fate-review-root)
        (fate/review--insert-description)
        (dolist (file fate-review--files)
          ;; Files stay as they were, folded or not, but only the first
          ;; few are shown right away, the others by and by.
          (let* ((was (and old (seq-find (##equal (oref % value)
                                                  (plist-get file :path))
                                         (oref old children))))
                 (fold (if (and was (not (member (plist-get file :path)
                                                 waiting)))
                           (oref was hidden)
                         (or (fate/review--viewed-p file)
                             (fate/review--fold-reason file))))
                 ;; The first file is shown right away, whatever its size.
                 (later (and (not fold)
                             ;; What was rendered before costs nothing.
                             (not (consp (gethash (plist-get file :path)
                                                  fate-review--rendered)))
                             (prog1 (<= budget 0)
                               (decf budget (hash-table-count
                                             (plist-get file :lines))))
                             ;; Point is to stay where it is.
                             (not (equal (plist-get file :path) current)))))
            (when later
              (push (plist-get file :path) fate-review--pending))
            (fate/review--insert-file file items (or fold later))))
        (when other
          (magit-insert-section (fate-review-other)
            (magit-insert-heading "Threads outside this diff")
            (mapc #'fate/review--insert-thread other)))))
    (when fate-review--pending
      (setq fate-review--pending (nreverse fate-review--pending))
      (run-with-timer 0.02 nil #'fate/review--render-pending
                      (current-buffer)))))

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

(defun fate/review--redraw (section fn)
  "Replace SECTION by what FN inserts, without refreshing the buffer."
  (let* ((parent (oref section parent))
         (lineage (magit-section-lineage parent t))
         (magit-insert-section--parent parent)
         (inhibit-read-only t))
    (save-excursion
      (goto-char (oref section start))
      ;; Else sections that end here would not grow to hold the new one.
      (dolist (ancestor lineage)
        (set-marker-insertion-type (oref ancestor end) t))
      (delete-region (oref section start) (oref section end))
      (funcall fn)
      (dolist (ancestor lineage)
        (set-marker-insertion-type (oref ancestor end) nil)))
    (oset parent children
          (sort (delq section (oref parent children))
                (lambda (a b) (< (oref a start) (oref b start)))))))

(defun fate/review--update (&optional path id)
  "Show a local change to the file at PATH, then go to the thread ID.
Only that file is redrawn, which is instant however big the
pull-request is.  Without PATH refresh the whole buffer."
  (let ((section (and path (fate/review--section 'fate-review-file-section
                                                 path)))
        (where (fate/review--where)))
    (if (not section)
        (fate/review--refresh)
      (let ((items (fate/review--items))
            (hidden (oref section hidden)))
        (fate/review--redraw
         section
         (lambda ()
           (fate/review--insert-file (fate/review--file path) items hidden))))
      (fate/review--goto where))
    (when id
      (fate/review--goto (list nil id)))))

(defun fate/review--path (item)
  "Return the path of the file ITEM, a thread or draft, is shown in."
  (and-let* ((thread (if-let* ((id (plist-get item :thread)))
                         (seq-find (##equal (plist-get % :id) id)
                                   fate-review--threads)
                       item))
             (file (fate/review--item-file thread)))
    (plist-get file :path)))

;;;###autoload
(defun fate/review (pullreq)
  "Review PULLREQ: its changes side by side, with the review threads."
  (interactive
   (list (or (forge-current-pullreq)
             (forge-get-pullreq (forge-read-pullreq "Review pull-request")))))
  (unless (or (eq fate/review-renderer 'codediff) (executable-find "delta"))
    (user-error "Reviewing needs delta, see https://github.com/dandavison/delta"))
  (let* ((repo (forge-get-repository pullreq))
         (default-directory (or (forge-get-worktree repo)
                                (user-error "No local clone of %s"
                                            (oref repo slug)))))
    (fate/review--range pullreq)        ;fail before there is a buffer
    ;; Magit carries the section at point over as the previous section,
    ;; but cannot repaint a section of another buffer in the new one.
    (let ((winconf (current-window-configuration))
          ;; Two columns of code need all the width there is.
          (magit-display-buffer-function
           (lambda (buffer)
             (display-buffer buffer '(display-buffer-full-frame)))))
      (with-temp-buffer
        (magit-setup-buffer #'fate-review-mode nil
          :buffer (format "*forge-review: %s %s*"
                          (oref repo slug) (oref pullreq slug))
          :directory default-directory
          (forge-buffer-topic pullreq)
          (fate-review--winconf winconf))))))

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
         (if (>= pos (next-single-property-change
                      (pos-bol) 'fate-review-right nil (pos-eol)))
             'new
           'old))))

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
            (if (eq side 'old) (car row) (cdr row))))))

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

(defun fate/review--side-number (side)
  "Return the number of the line shown on SIDE of the line at point, if any."
  (and-let* ((row (get-text-property (pos-bol) 'fate-review-row)))
    (if (eq side 'old) (car row) (cdr row))))

(defun fate/review--highlight-region (start end window rol)
  "Highlight only the code the region selects, if it selects one side."
  (if-let* ((side (fate/review--region-side start end)))
      (progn
        ;; ponytail: made anew on each redisplay; keep them while START,
        ;; END and SIDE are the same if selecting thousands of lines lags.
        (magit-section--unhighlight-region rol)
        (save-excursion
          (goto-char start)
          (while (< (point) end)
            (when-let* ((_(fate/review--side-number side))
                        (right (text-property-any (pos-bol) (pos-eol)
                                                  'fate-review-right t))
                        ;; The code begins after the line number.
                        (code (save-excursion
                                (goto-char (if (eq side 'old)
                                               (pos-bol)
                                             (1+ right)))
                                (when-let* ((gutter (text-property-any
                                                     (point) (pos-eol)
                                                     'fate-review-code t)))
                                  (1+ gutter))))
                        ;; On the right up to the edge of the window,
                        ;; which takes the newline.
                        (ov (make-overlay code (if (eq side 'old)
                                                   right
                                                 (min (1+ (pos-eol))
                                                      (point-max))))))
              (overlay-put ov 'face 'region)
              (overlay-put ov 'window window)
              (push ov magit-section--region-overlays))
            (forward-line)))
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
      (save-excursion
        (goto-char beg)
        (while (< (point) end)
          (when-let* ((n (fate/review--side-number side))
                      (_(not (invisible-p (pos-bol))))
                      (file (fate/review--file
                             (oref (fate/review--file-section) value)))
                      ;; A wrapped line is shown on several.
                      (_(not (and (eq file (car last)) (eql n (cdr last))))))
            (setq last (cons file n))
            (push (nth 3 (gethash (cons side n) (plist-get file :lines)))
                  lines))
          (forward-line))))
    (cond
      (lines (string-join (nreverse lines) "\n"))
      ;; A comment as it was written, not as it is indented here.
      ((and (not method)
            (not (bound-and-true-p rectangle-mark-mode))
            (text-property-any beg end 'fate-review-indent t))
       (let ((pos beg) parts)
         (while (< pos end)
           (let ((next (next-single-property-change
                        pos 'fate-review-indent nil end)))
             (unless (get-text-property pos 'fate-review-indent)
               (push (buffer-substring-no-properties pos next) parts))
             (setq pos next)))
         (apply #'concat (nreverse parts))))
      ((funcall (default-value 'region-extract-function) method)))))

;;; Drafts

(defun fate/review--write (target header &optional body)
  "Pop up a buffer to write TARGET in, below the diff so that stays visible."
  (let ((display-buffer-overriding-action
         '(display-buffer-below-selected (window-height . 0.3))))
    (forge--setup-post-buffer forge-buffer-topic #'fate/review--save
      (format "%%i;review-%s" (or (plist-get target :id) "summary"))
      (string-replace "%" "%%" header)
      `((fate-review--target ,target))
      (lambda ()
        (when (and body (= (point-min) (point-max)))
          (insert body))))))

(defun fate/review--edit-draft (draft header)
  (fate/review--write
   draft
   (format "%s of %s — C-c C-c saves a draft, C-u C-c C-c posts right away"
           header (oref forge-buffer-topic slug))
   (plist-get draft :body)))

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
                 (user-error "Not on a diff line")))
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
  (insert "```suggestion\n"
          (or (plist-get fate-review--target :suggestion)
              (user-error "Only lines of the new side can be suggested on"))
          "\n```\n"))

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
      (let ((draft (plist-put (copy-sequence target) :body body)))
        ;; Saved first, so that it survives a failure to post.
        (with-current-buffer review
          (fate/review--set-draft draft))
        (if (not now)
            (fate/review--send-draft repo pullreq review draft)
          (fate/review--post repo pullreq draft)
          (with-current-buffer review
            (fate/review--set-draft draft t)
            (setq fate-review--fetch t))
          (when-let* ((note (plist-get draft :note-id)))
            (fate/review--forget-note pullreq review note)))))
    (delete-file buffer-file-name)
    (magit-mode-bury-buffer 'kill)
    (forge--maybe-restore-winconf winconf)
    (when (buffer-live-p review)
      (with-current-buffer review
        (if (or now (plist-get target :summary))
            (fate/review--refresh)
          (fate/review--update (fate/review--path target)
                               (or (plist-get target :thread)
                                   (plist-get target :id))))))))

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
                  (match (save-excursion
                           (goto-char (oref section start))
                           (text-property-search-forward
                            'fate-review-row line
                            (if (eq (plist-get draft :side) 'old)
                                (lambda (line row) (eql line (car row)))
                              (lambda (line row) (eql line (cdr row)))))))
                  (_(< (prop-match-beginning match) (oref section end))))
        (goto-char (prop-match-beginning match))))))

(defun fate/review-submit ()
  "Submit the review: all drafts, a summary and a verdict.
The summary is written first; the verdict is asked for on finishing it,
unless there is none to choose, as on a pull-request of your own."
  (interactive)
  (fate/review--write
   '(:summary t)
   (format (if (cdr (fate/review--verdicts
                     (forge-get-repository forge-buffer-topic)
                     forge-buffer-topic))
               "Summary of the review of %s, may be empty — \
C-c C-c asks for the verdict and submits it with %d draft(s)"
             "Summary of the review of %s, may be empty — \
C-c C-c submits it as a comment with %d draft(s)")
           (oref forge-buffer-topic slug)
           (length (plist-get fate-review--store :drafts)))))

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
          (forge--rest pullreq "DELETE"
            (format "%s/%s" fate/review--gitlab-notes note))
        (ghub-http-error                ;gone already is as good
         (unless (eq (nth 1 err) 404)
           (signal (car err) (cdr err)))))
      (setq fate-review--store
            (plist-put fate-review--store :orphans
                       (cdr (plist-get fate-review--store :orphans))))
      (fate/review--write-store)))
  (let* ((drafts (buffer-local-value 'fate-review--store review))
         (drafts (plist-get drafts :drafts))
         (verdicts (fate/review--verdicts repo pullreq))
         (verdict (car (if (cdr verdicts)
                           (read-multiple-choice
                            (format "Submit %d draft%s and"
                                    (length drafts) (if (cdr drafts) "s" ""))
                            verdicts)
                         (car verdicts)))))
    (condition-case err
        (fate/review--submit repo pullreq drafts verdict body
                             (lambda (draft)
                               (with-current-buffer review
                                 (fate/review--set-draft draft t))))
      ;; Part of it may have been sent: show what the server has now and
      ;; keep the summary buffer open for another attempt.
      (error (with-current-buffer review
               (setq fate-review--fetch t)
               (fate/review--refresh))
             (signal (car err) (cdr err))))
    (with-current-buffer review
      (setq fate-review--fetch t))))

;;; Commands

(defun fate/review-refresh ()
  "Fetch the review threads again and redisplay."
  (interactive)
  (setq fate-review--fetch t)
  (clrhash fate-review--rendered)
  (fate/review--refresh))

(defun fate/review-toggle-renderer ()
  "Lay the diffs out with the other of delta and codediff, here."
  (interactive)
  (setq-local fate/review-renderer
              (if (eq fate/review-renderer 'codediff) 'delta 'codediff))
  (clrhash fate-review--rendered)
  (fate/review--refresh)
  (message "Diffs laid out by %s" fate/review-renderer))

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
  (let ((thread (fate/review--thread-at-point)))
    (when (or (not thread) (plist-get thread :draft))
      (user-error "No review thread at point"))
    (when (plist-get thread :plain)
      (user-error "A plain comment cannot be resolved"))
    (fate/review--resolve (forge-get-repository forge-buffer-topic)
                          forge-buffer-topic thread
                          (not (plist-get thread :resolved)))
    ;; The section may hold a copy, so change the thread as fetched.
    (plist-put (seq-find (##equal (plist-get % :id) (plist-get thread :id))
                         fate-review--threads)
               :resolved (not (plist-get thread :resolved)))
    (let ((fate-review--toggled (plist-get thread :id)))
      (fate/review--update (fate/review--path thread) (plist-get thread :id)))))

(defun fate/review-toggle-viewed ()
  "Mark the file at point as viewed and fold it, or undo that.
A viewed file is unmarked again once a later push changes it."
  (interactive)
  (let* ((section (or (fate/review--file-section)
                      (user-error "No file at point")))
         (file (fate/review--file (oref section value)))
         (viewed (fate/review--viewed-p file)))
    (setq fate-review--store
          (plist-put fate-review--store :viewed
                     (append (and (not viewed)
                                  (list (cons (plist-get file :path)
                                              (plist-get file :blob))))
                             (assoc-delete-all
                              (plist-get file :path)
                              (plist-get fate-review--store :viewed)))))
    (fate/review--write-store)
    (goto-char (oref section start))
    (if viewed (magit-section-show section) (magit-section-hide section))
    (fate/review--update (plist-get file :path))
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
  "Move to the next run of lines that the pull-request changes."
  (interactive)
  (let ((start (point))
        ;; Kept from change to change, as lines keep it: a short line
        ;; on the way does not take point out of its column.
        (column (if (memq last-command '(fate/review-next-change
                                         fate/review-previous-change))
                    temporary-goal-column
                  (setq temporary-goal-column (current-column))))
        (step (if backward -1 1))
        (changed (lambda ()
                   (and (get-text-property (pos-bol) 'fate-review-change)
                        (not (invisible-p (pos-bol)))))))
    ;; Out of the run point is in, which backward is done by one line:
    ;; from its first to the one before, from any other into it.
    (if backward
        (forward-line -1)
      (while (and (funcall changed) (not (eobp)))
        (forward-line 1)))
    (while (not (or (funcall changed) (if backward (bobp) (eobp))))
      (forward-line step))
    (unless (funcall changed)
      (goto-char start)
      (user-error "No more changes"))
    ;; To the first line of the run.
    (while (and backward
                (not (bobp))
                (save-excursion (forward-line -1) (funcall changed)))
      (forward-line -1))
    ;; On the side point was on.
    (move-to-column column)))

(defun fate/review-previous-change ()
  "Move to the first line of this run of changed lines, or of the previous."
  (interactive)
  (fate/review-next-change t))

(defun fate/review-next-thread (&optional backward)
  "Move to the next thread that is unresolved or has a draft."
  (interactive)
  (let (starts)
    (magit-map-sections
     (lambda (section)
       (when-let* ((_(fate-review-thread-section-p section))
                   (thread (oref section value))
                   (_(or (not (plist-get thread :resolved))
                         (plist-get thread :reply-draft))))
         (push (marker-position (oref section start)) starts))))
    (goto-char (or (if backward
                       ;; On a heading point is past its indentation.
                       (seq-find (##< % (pos-bol)) starts)
                     (seq-find (##> % (point)) (reverse starts)))
                   (user-error "No more threads to attend to")))
    (fate/review--goto-thread (magit-current-section))
    (magit-section-reveal (magit-current-section))))

(defun fate/review-previous-thread ()
  "Move to the previous thread that is unresolved or has a draft."
  (interactive)
  (fate/review-next-thread t))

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
  (pcase (gethash what fate-review--media)
    (`(,type . ,data)
     (when (featurep 'posframe)
       (posframe-hide " *fate-review-picture*"))
     (pop-to-buffer-same-window (get-buffer-create "*forge-review-picture*"))
     ;; Not `image-mode': that guesses what the bytes are, and takes a
     ;; diagram for something it then fails to draw.
     (special-mode)
     (let ((inhibit-read-only t))
       (erase-buffer)
       ;; Of what is no image `create-image' makes nil, or an error.
       (if-let* ((image (ignore-errors (create-image data type t))))
           (insert-image image)
         (insert "Not a picture Emacs can show")))
     (goto-char (point-min)))
    ('pending (user-error "The picture is still on its way"))
    (_ (user-error "The picture could not be loaded"))))

(defun fate/review-visit ()
  "Visit the line at point, of the thread or the file at point.
If the pull-request is checked out in some worktree, visit the file
there, where LSP and everything else works, else a blob of it.  The
old side is always a blob.  The review keeps the whole frame for when
you come back to it; beside a file its two columns would not fit.
On a picture of a comment, marked with ▨, show that at its full size."
  (interactive)
  (if-let* ((what (get-text-property (point) 'fate-review-picture)))
      (fate/review--open-picture what)
    (pcase-let ((`(,path ,old-path ,side ,line) (fate/review--location)))
      (with-slots (base-rev head-rev) forge-buffer-topic
        (let ((worktree (car (seq-find (##equal (nth 1 %) head-rev)
                                       (magit-list-worktrees)))))
          (cond
            ((eq side 'old)
             (magit-find-file
              (magit-git-string "merge-base" base-rev head-rev) old-path))
            (worktree
             (find-file (expand-file-name path worktree)))
            (t
             (magit-find-file head-rev path)
             (message "Showing a blob; check the pull-request out \
\(`forge-checkout-worktree') to visit the real file")))))
      (when line
        (goto-char (point-min))
        (forward-line (1- line))))))

(defun fate/review-ediff ()
  "Compare both versions of the file at point using Ediff."
  (interactive)
  (pcase-let ((`(,path ,old-path) (fate/review--location)))
    (with-slots (base-rev head-rev) forge-buffer-topic
      (magit-ediff-compare (magit-git-string "merge-base" base-rev head-rev)
                           head-rev old-path path))))

(transient-define-prefix fate/review-menu ()
  "Show the commands for reviewing a pull-request."
  [["Comment"
    ("c" "comment, reply or edit draft" fate/review-comment)
    ("k" "delete draft" fate/review-delete-draft)
    ("t" "resolve or unresolve thread" fate/review-toggle-resolved)
    ("s" "submit review" fate/review-submit)]
   ["File"
    ("v" "toggle viewed" fate/review-toggle-viewed)
    ("RET" "visit line in file" fate/review-visit)
    ("e" "ediff" fate/review-ediff)
    ("+" "more context" fate/review-more-context)
    ("-" "less context" fate/review-less-context)
    ("L" "delta or codediff" fate/review-toggle-renderer)]
   ["Move"
    ("n" "next change" fate/review-next-change)
    ("p" "previous change" fate/review-previous-change)
    ("M-n" "next file" fate/review-next-file)
    ("M-p" "previous file" fate/review-previous-file)
    ("]" "next open thread" fate/review-next-thread)
    ("[" "previous open thread" fate/review-previous-thread)
    ("d" "description" fate/review-description)
    ("g" "fetch threads again" fate/review-refresh)]])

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
