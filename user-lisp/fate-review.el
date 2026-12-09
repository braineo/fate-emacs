;;; fate-review.el --- Review threads for forge pull-requests -*- lexical-binding: t -*-

;;; Commentary:
;; Forge knows nothing about review threads.  `fate/review' shows the
;; diff of a pull-request with its threads inline, below the lines they
;; are about, for GitHub and GitLab:
;;
;;   c, C-c C-c  comment on the line at point or the lines in the region;
;;               on a thread, reply to it
;;   t           resolve or unresolve the thread at point
;;   M-n, M-p    next and previous thread
;;   RET         visit the file at that line
;;   TAB         fold or unfold; resolved threads start out folded
;;
;; Comments are written in ordinary `forge-post-mode' buffers, so user
;; and topic completion work as in any other post.  There
;; `fate/review-image-setup' makes `yank-media' upload clipboard images.

;;; Code:

(require 'forge)

(defcustom fate/review-github-image-repo nil
  "\"OWNER/NAME\" of the repository pasted images are committed to.
GitHub has no API for uploading comment attachments."
  :type '(choice (const nil) string)
  :group 'forge)

(defvar-local fate-review--target nil
  "In a post buffer, the thread replied to or the diff position commented on.")

;;; Diff positions

(defun fate/review--walk (hunk fn)
  "Call FN at each diff line of HUNK until it returns non-nil; return that.
FN gets TYPE, OLD and NEW: TYPE is ?+, ?- or ?\\s, OLD and NEW are the
line counters on reaching that line, so only one of them is the line's
own number unless it is a context line; Gitlab's line codes need both.
Lines of threads shown inside the hunk are skipped."
  (save-excursion
    (goto-char (oref hunk content))
    (let ((old (car (oref hunk from-range)))
          (new (car (oref hunk to-range)))
          found)
      (while (and (not found) (< (point) (oref hunk end)))
        (when-let* ((_(eq (magit-section-at) hunk))
                    (type (pcase (char-after)
                            (?+ ?+)
                            (?- ?-)
                            ((or ?\s ?\n) ?\s))))
          (setq found (funcall fn type old new))
          (unless (eq type ?+) (incf old))
          (unless (eq type ?-) (incf new)))
        (forward-line))
      found)))

(defun fate/review--line (pos)
  "Return (TYPE OLD NEW FILE-SECTION) for the diff line at POS."
  (let ((hunk (magit-section-at pos))
        (bol (save-excursion (goto-char pos) (pos-bol))))
    (or (and (magit-hunk-section-p hunk)
             (not (oref hunk combined))
             (fate/review--walk
              hunk (lambda (type old new)
                     (and (= (point) bol)
                          (list type old new (oref hunk parent))))))
        (user-error "Not on a diff line"))))

(defun fate/review--github-line (line prefix)
  (pcase-let ((`(,type ,old ,new) line))
    `((,(intern (concat prefix "line")) . ,(if (eq type ?-) old new))
      (,(intern (concat prefix "side")) . ,(if (eq type ?-) "LEFT" "RIGHT")))))

(defun fate/review--gitlab-line (line)
  (pcase-let ((`(,type ,old ,new) line))
    `(,@(unless (eq type ?+) `((old_line . ,old)))
      ,@(unless (eq type ?-) `((new_line . ,new))))))

(defun fate/review--gitlab-range (line path)
  (pcase-let ((`(,type ,old ,new) line))
    `((line_code . ,(format "%s_%d_%d" (sha1 path) old new))
      (type . ,(if (eq type ?+) "new" "old"))
      ,@(fate/review--gitlab-line line))))

;;; API

(cl-defgeneric fate/review--post (repo pullreq target body callback errorback)
  "Post BODY as a new thread at, or as a reply to, TARGET.")

(cl-defmethod fate/review--post ((_ forge-github-repository)
                                 pullreq target body callback errorback)
  (if-let* ((id (plist-get target :reply-id)))
      (forge--rest pullreq "POST"
        (format "/repos/:owner/:repo/pulls/:number/comments/%s/replies" id)
        `((body . ,body))
        :callback callback :errorback errorback)
    (forge--rest pullreq "POST" "/repos/:owner/:repo/pulls/:number/comments"
      `((body . ,body)
        (commit_id . ,(oref pullreq head-rev))
        (path . ,(plist-get target :path))
        ,@(fate/review--github-line (plist-get target :end) "")
        ,@(and (plist-get target :start)
               (fate/review--github-line (plist-get target :start) "start_")))
      :callback callback :errorback errorback)))

(cl-defmethod fate/review--post ((_ forge-gitlab-repository)
                                 pullreq target body callback errorback)
  (if-let* ((id (plist-get target :reply-id)))
      (forge--rest pullreq "POST"
        (format "/projects/:project/merge_requests/:number/discussions/%s/notes"
                id)
        `((body . ,body))
        :callback callback :errorback errorback)
    (let ((path  (plist-get target :path))
          (start (plist-get target :start))
          (end   (plist-get target :end)))
      (with-slots (base-rev head-rev) pullreq
        (forge--rest pullreq "POST"
          "/projects/:project/merge_requests/:number/discussions"
          `((body . ,body)
            (position
             (position_type . "text")
             (base_sha  . ,(magit-git-string "merge-base" base-rev head-rev))
             (start_sha . ,base-rev)
             (head_sha  . ,head-rev)
             (new_path  . ,path)
             (old_path  . ,(plist-get target :old-path))
             ,@(fate/review--gitlab-line end)
             ,@(and start
                    `((line_range
                       (start . ,(fate/review--gitlab-range start path))
                       (end   . ,(fate/review--gitlab-range end path)))))))
          :callback callback :errorback errorback)))))

(cl-defgeneric fate/review--threads (repo pullreq)
  "Return the review threads of PULLREQ as plists.
Keys are :id, :reply-id, :resolved, :path, :side (`old' or `new'),
:line, which is nil unless the thread is on the current diff,
:orig-line, :start-line if it is about several lines, :hunk and
:comments, a list of (AUTHOR CREATED BODY).")

(cl-defmethod fate/review--threads ((repo forge-github-repository) pullreq)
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
               :comments (mapcar (lambda (comment)
                                   (let-alist comment
                                     (list .author.login .createdAt .body)))
                                 comments)))))
   ;; The value is the cons (data . ALIST), not an alist with a data key.
   (let-alist (cdr
               (ghub-query
                '(query
                  (repository
                   [(owner $owner String!) (name $name String!)]
                   (pullRequest
                    [(number $number Int!)]
                    (reviewThreads
                     [(:edges t)]
                     id isResolved path diffSide line originalLine startLine
                     (comments
                      [(:edges t)]
                      databaseId (author login) body createdAt diffHunk)))))
                `((owner . ,(oref repo owner))
                  (name . ,(oref repo name))
                  (number . ,(oref pullreq number)))
                :synchronous t :auth 'forge :host (oref repo apihost)))
     .repository.pullRequest.reviewThreads)))

(cl-defmethod fate/review--threads ((_ forge-gitlab-repository) pullreq)
  (mapcan
   (lambda (discussion)
     (let ((notes (seq-remove (##alist-get 'system %)
                              (alist-get 'notes discussion))))
       (let-alist (car notes)
         (and-let* ((_ .resolvable)
                    (line (or .position.new_line .position.old_line t)))
              (list (list :id (alist-get 'id discussion)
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
   (forge--rest pullreq "GET"
     "/projects/:project/merge_requests/:number/discussions"
     '((per_page . 100)) :unpaginate t)))

(cl-defgeneric fate/review--resolve (repo pullreq thread resolved)
  "Mark THREAD as RESOLVED or, if that is nil, as unresolved.")

(cl-defmethod fate/review--resolve ((repo forge-github-repository)
                                    _pullreq thread resolved)
  (ghub-query (ghub--prepare-mutation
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

(cl-defmethod fate/review--upload ((repo forge-github-repository) name data)
  (unless fate/review-github-image-repo
    (user-error "Set `fate/review-github-image-repo' to paste images on Github"))
  (let-alist (forge--rest repo "PUT"
               (format "/repos/%s/contents/%s"
                       fate/review-github-image-repo name)
               `((message . ,(concat "Add " name))
                 (content . ,(base64-encode-string data t))))
    (format "![image](%s?raw=true)" .content.html_url)))

(cl-defmethod fate/review--upload ((repo forge-gitlab-repository) name data)
  (let* ((host (oref repo apihost))
         (token (ghub--token host (ghub--username host 'gitlab)
                             'forge nil 'gitlab))
         (file (expand-file-name name (make-temp-file "fate-review" t))))
    (unwind-protect
        (with-temp-buffer
          (let ((coding-system-for-write 'binary))
            (write-region data nil file nil 'silent))
          ;; The token goes through stdin to keep it out of the process list.
          (insert (format "header = \"PRIVATE-TOKEN: %s\"\n" token))
          (unless (zerop (call-process-region
                          nil nil "curl" t t nil "-sSf" "-K" "-"
                          "-F" (concat "file=@" file)
                          (format "%s://%s%s"
                                  (if (member host ghub-insecure-hosts)
                                      "http" "https")
                                  host
                                  (forge--format-resource
                                   repo "/projects/:project/uploads"))))
            (error "Image upload failed: %s" (string-trim (buffer-string))))
          (goto-char (point-min))
          (alist-get 'markdown (json-parse-buffer :object-type 'alist)))
      (delete-directory (file-name-directory file) t))))

;;; Review buffer

(defclass fate-review-thread-section (magit-section) ())

(cl-defmethod magit-section-ident-value ((section fate-review-thread-section))
  (plist-get (oref section value) :id))

(defvar-keymap fate-review-mode-map
  :parent magit-diff-mode-map
  ;; Bound directly, a remap would lose to the one in the hunk keymap.
  "RET"     #'fate/review-visit
  "c"       #'fate/review-comment
  "C-c C-c" #'fate/review-comment
  "t"       #'fate/review-toggle-resolved
  "M-n"     #'fate/review-next-thread
  "M-p"     #'fate/review-previous-thread)

(define-derived-mode fate-review-mode magit-diff-mode "Review"
  "Mode for reviewing a pull-request: its diff with the threads inline.

\\{fate-review-mode-map}"
  :interactive nil)

(defun fate/review--range (pullreq)
  "Return the range to diff for PULLREQ, as the forge sees it."
  (with-slots (base-rev head-rev) pullreq
    (unless (and base-rev head-rev
                 (magit-rev-verify base-rev)
                 (magit-rev-verify head-rev))
      (user-error "Pull-request commits are missing locally; pull it first"))
    (concat base-rev "..." head-rev)))

(defun fate/review--copy-face (beg end from to)
  (while (< beg end)
    (let ((next (next-single-property-change beg from nil end)))
      (put-text-property beg next to (get-text-property beg from))
      (setq beg next))))

(cl-defmethod magit-section-paint :after ((section magit-hunk-section)
                                          _highlight)
  "Give the review threads inside SECTION their faces back.
Painting a hunk sets `font-lock-face' on all lines up to its end, and
font-lock removes `face', so the faces can only be put back."
  (dolist (child (oref section children))
    (when (fate-review-thread-section-p child)
      (with-silent-modifications
        (fate/review--copy-face (oref child start) (oref child end)
                                'fate-review-face 'font-lock-face)))))

(defun fate/review--insert-thread (thread)
  "Insert THREAD as a section at point."
  (let* ((beg (point))
         (comments (plist-get thread :comments))
         (resolved (plist-get thread :resolved))
         (prefix (propertize "  │ " 'face 'shadow)))
    (magit-insert-section (fate-review-thread-section thread resolved)
      (magit-insert-heading
        (propertize
         (concat (if resolved "✓ Resolved" "● Thread")
                 (format " · %s · %d comment%s"
                         (or (caar comments) "(ghost)")
                         (length comments)
                         (if (cdr comments) "s" ""))
                 (and-let* ((start (plist-get thread :start-line))
                            (end (or (plist-get thread :line)
                                     (plist-get thread :orig-line)))
                            (_(/= start end)))
                   (format " · lines %s–%s" start end))
                 (and (not (plist-get thread :line))
                      (plist-get thread :path)
                      (format " · %s:%s (outdated)"
                              (plist-get thread :path)
                              (or (plist-get thread :orig-line) ""))))
         'font-lock-face (if resolved 'shadow 'magit-section-heading)))
      (when-let* ((_(not (plist-get thread :line)))
                  (hunk (plist-get thread :hunk)))
        (insert (propertize
                 (string-join (last (split-string hunk "\n") 4) "\n")
                 'font-lock-face 'magit-diff-context)
                "\n\n"))
      (pcase-dolist (`(,author ,created ,body) comments)
        (insert (propertize (or author "(ghost)")
                            'font-lock-face 'forge-post-author)
                " "
                (propertize (format-time-string "%F %R" (date-to-time created))
                            'font-lock-face 'forge-post-date)
                "\n"
                (forge--fontify-markdown body)
                "\n\n")))
    ;; Remembered for the `magit-section-paint' method below.
    (fate/review--copy-face beg (point) 'font-lock-face 'fate-review-face)
    (add-text-properties beg (point)
                         (list 'line-prefix prefix 'wrap-prefix prefix))))

(defun fate/review--insert-at (parent pos fn)
  "Call FN to insert a child of PARENT at POS, long after PARENT was."
  (let ((lineage (magit-section-lineage parent t))
        (magit-insert-section--parent parent))
    (goto-char pos)
    ;; Else sections that end at POS would not grow to hold the child.
    (dolist (section lineage)
      (set-marker-insertion-type (oref section end) t))
    (funcall fn)
    (dolist (section lineage)
      (set-marker-insertion-type (oref section end) nil))
    (oset parent children
          (sort (oref parent children)
                (lambda (a b) (< (oref a start) (oref b start)))))))

(defun fate/review--thread-place (thread)
  "Return (HUNK . POS) for where THREAD belongs, right below its line."
  (when-let* ((line (plist-get thread :line)))
    (cl-loop
     with old = (eq (plist-get thread :side) 'old)
     for file in (oref magit-root-section children)
     when (and (magit-file-section-p file)
               (equal (oref file value) (plist-get thread :path)))
     thereis
     (cl-loop
      for hunk in (oref file children)
      when (magit-hunk-section-p hunk)
      thereis (fate/review--walk
               hunk (lambda (type old-line new-line)
                      (and (if old
                               (and (not (eq type ?+)) (= old-line line))
                             (and (not (eq type ?-)) (= new-line line)))
                           (cons hunk (pos-bol 2)))))))))

(defun fate/review--insert-threads (threads)
  "Insert THREADS into the diff in the current buffer."
  (let (other)
    ;; Backwards, so that threads on the same line end up in order.
    (dolist (thread (reverse threads))
      (if-let* ((place (fate/review--thread-place thread)))
          (fate/review--insert-at
           (car place) (cdr place)
           (lambda () (fate/review--insert-thread thread)))
        (push thread other)))
    (when other
      (fate/review--insert-at
       magit-root-section (point-max)
       (lambda ()
         (magit-insert-section (fate-review-other)
           (magit-insert-heading "Threads outside this diff")
           (mapc #'fate/review--insert-thread other)))))))

(defun fate-review-refresh-buffer ()
  (let* ((pullreq (closql-reload forge-buffer-topic))
         (threads (condition-case err
                      (fate/review--threads (forge-get-repository pullreq)
                                            pullreq)
                    (error (message "Cannot fetch review threads: %s"
                                    (error-message-string err))
                           nil))))
    (setq forge-buffer-topic pullreq)
    (setq magit-buffer-diff-range (fate/review--range pullreq))
    (magit-diff-refresh-buffer)
    (fate/review--insert-threads threads)
    (magit-set-header-line-format
     (format "Review of %s %s · %d of %d threads unresolved"
             (oref pullreq slug) (oref pullreq title)
             (seq-count (##not (plist-get % :resolved)) threads)
             (length threads)))))

;;;###autoload
(defun fate/review (pullreq)
  "Review PULLREQ: show its diff with the review threads inline."
  (interactive (list (forge-current-pullreq t)))
  (let* ((repo (forge-get-repository pullreq))
         (default-directory (or (forge-get-worktree repo)
                                (user-error "No local clone of %s"
                                            (oref repo slug))))
         (range (fate/review--range pullreq))
         (args (car (magit-diff-arguments))))
    ;; Magit carries the section at point over as the previous section,
    ;; but cannot repaint a section of another buffer in the new one.
    (with-temp-buffer
      (magit-setup-buffer #'fate-review-mode nil
        :buffer (format "*forge-review: %s %s*"
                        (oref repo slug) (oref pullreq slug))
        :directory default-directory
        (forge-buffer-topic pullreq)
        (magit-buffer-diff-range range)
        (magit-buffer-diff-typearg nil)
        (magit-buffer-diff-type 'committed)
        (magit-buffer-diff-args args)
        (magit-buffer-diff-files nil)
        (magit-buffer-diff-files-suspended nil)))))

;;; Commands

(defun fate/review--thread-at-point ()
  (let ((section (magit-current-section)))
    (and (fate-review-thread-section-p section)
         (oref section value))))

(defun fate/review--submit (repo pullreq)
  (let ((body (string-trim (buffer-substring-no-properties
                            (point-min) (point-max))))
        (done (forge--post-submit-callback))
        (prev forge--pre-post-buffer))
    (when (string-empty-p body)
      (user-error "Empty comment"))
    (fate/review--post
     repo pullreq fate-review--target body
     (lambda (&rest args)
       (apply done args)
       (when (buffer-live-p prev)
         (with-current-buffer prev
           (magit-refresh-buffer))))
     (forge--post-submit-errorback))))

(defun fate/review-comment ()
  "Reply to the thread at point, or else comment on the diff.
The comment is on the line at point, or on the lines in the region."
  (interactive)
  (if-let* ((thread (fate/review--thread-at-point)))
      (forge--setup-post-buffer forge-buffer-topic #'fate/review--submit
        "%i;review-reply" "Reply to review thread on #%i of %p"
        `((fate-review--target ,thread)))
    (let* ((end (fate/review--line
                 (if (use-region-p)
                     (max (region-beginning) (1- (region-end)))
                   (point))))
           (start (and (use-region-p) (fate/review--line (region-beginning))))
           (file (nth 3 end)))
      (when (and start (not (eq (nth 3 start) file)))
        (user-error "Region spans several files"))
      (when (equal (take 3 start) (take 3 end))
        (setq start nil))
      (deactivate-mark)
      (forge--setup-post-buffer forge-buffer-topic #'fate/review--submit
        "%i;review-comment"
        (format "Comment on %s:%d of #%%i"
                (string-replace "%" "%%" (oref file value))
                (if (eq (car end) ?-) (nth 1 end) (nth 2 end)))
        `((fate-review--target
           (:path ,(oref file value)
            :old-path ,(or (oref file source) (oref file value))
            :start ,(take 3 start)
            :end ,(take 3 end))))))))

(defun fate/review-toggle-resolved ()
  "Resolve the review thread at point, or unresolve it."
  (interactive)
  (let ((thread (or (fate/review--thread-at-point)
                    (user-error "No review thread at point"))))
    (fate/review--resolve (forge-get-repository forge-buffer-topic)
                          forge-buffer-topic thread
                          (not (plist-get thread :resolved)))
    (magit-refresh-buffer)))

(defun fate/review-next-thread (&optional backward)
  "Move to the next review thread."
  (interactive)
  (let (starts)
    (magit-map-sections
     (lambda (section)
       (when (fate-review-thread-section-p section)
         (push (marker-position (oref section start)) starts))))
    (goto-char (or (if backward
                       (seq-find (##< % (point)) starts)
                     (seq-find (##> % (point)) (reverse starts)))
                   (user-error "No more review threads")))))

(defun fate/review-previous-thread ()
  "Move to the previous review thread."
  (interactive)
  (fate/review-next-thread t))

(defun fate/review-visit ()
  "Visit the file at the diff line at point, or at that of the thread there."
  (interactive)
  (pcase-let*
      ((thread (fate/review--thread-at-point))
       (`(,path ,old ,line)
        (if thread
            (list (plist-get thread :path)
                  (eq (plist-get thread :side) 'old)
                  (or (plist-get thread :line) (plist-get thread :orig-line)))
          (pcase (ignore-errors (fate/review--line (point)))
            (`(?- ,old ,_ ,file)
             (list (or (oref file source) (oref file value)) t old))
            (`(,_ ,_ ,new ,file)
             (list (oref file value) nil new))))))
    (cond
      (path
       (with-slots (base-rev head-rev) forge-buffer-topic
         (magit-find-file (if old
                              (magit-git-string "merge-base" base-rev head-rev)
                            head-rev)
                          path))
       (goto-char (point-min))
       (forward-line (1- (or line 1))))
      (thread (user-error "Thread is not about a file"))
      ((call-interactively #'magit-diff-visit-file)))))

;;; Images

(defun fate/review--yank-image (type data)
  (insert (fate/review--upload
           (forge-get-repository :tracked)
           (format "%s.%s" (format-time-string "%Y%m%d-%H%M%S")
                   (cadr (split-string (symbol-name type) "[/+]")))
           data)))

;;;###autoload
(defun fate/review-image-setup ()
  "Make `yank-media' upload clipboard images and insert a link to them."
  (yank-media-handler "image/.*" #'fate/review--yank-image))

(provide 'fate-review)
;;; fate-review.el ends here
