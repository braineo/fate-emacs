;;; fate-review.el --- Review threads for forge pull-requests -*- lexical-binding: t -*-

;;; Commentary:
;; Forge knows nothing about review threads, so this adds the minimum on
;; top of it, for GitHub and GitLab:
;;
;;   `fate/review-diff'     diff of a pull-request; `C-c C-c' comments on
;;                          the line at point or the lines in the region
;;   `fate/review-threads'  list the threads; `r' reply, `t' resolve or
;;                          unresolve, `RET' visit the file
;;   `fate/review-image-setup'  `yank-media' uploads clipboard images
;;
;; Comments are written in ordinary `forge-post-mode' buffers, so user
;; and topic completion work as in any other post.

;;; Code:

(require 'forge)

(defcustom fate/review-github-image-repo nil
  "\"OWNER/NAME\" of the repository pasted images are committed to.
GitHub has no API for uploading comment attachments."
  :type '(choice (const nil) string)
  :group 'forge)

(defvar-local fate-review--target nil
  "In a post buffer, the thread replied to or the diff position commented on.")

(defun fate/review--pullreq ()
  (if (forge-pullreq-p forge-buffer-topic)
      forge-buffer-topic
    (forge-current-pullreq t)))

;;; Diff positions

(defun fate/review--line (pos)
  "Return (TYPE OLD NEW FILE-SECTION) for the diff line at POS.
TYPE is ?+, ?- or ?\\s.  OLD and NEW are the line counters on reaching
that line, so only one of them is the line's own number unless it is
a context line; Gitlab's line codes need both."
  (let ((hunk (magit-section-at pos)))
    (unless (and hunk
                 (magit-section-match 'hunk hunk)
                 (not (oref hunk combined))
                 (>= pos (oref hunk content)))
      (user-error "Not on a diff line"))
    (save-excursion
      (goto-char pos)
      (let ((bol (pos-bol))
            (old (car (oref hunk from-range)))
            (new (car (oref hunk to-range))))
        (goto-char (oref hunk content))
        (while (< (point) bol)
          (pcase (char-after)
            (?+ (incf new))
            (?- (incf old))
            ((or ?\s ?\n) (incf old) (incf new)))
          (forward-line))
        (list (pcase (char-after)
                (?+ ?+)
                (?- ?-)
                ((or ?\s ?\n) ?\s)
                (_ (user-error "Not on a diff line")))
              old new (oref hunk parent))))))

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
Keys are :id, :reply-id, :resolved, :path, :line, :hunk and :comments,
a list of (AUTHOR CREATED BODY).")

(cl-defmethod fate/review--threads ((repo forge-github-repository) pullreq)
  (mapcar
   (lambda (thread)
     (let ((comments (alist-get 'comments thread)))
       (let-alist thread
         (list :id .id
               :reply-id (alist-get 'databaseId (car comments))
               :resolved .isResolved
               :path .path
               :line (or .line .originalLine)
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
                     id isResolved path line originalLine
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
         (and .resolvable
              (list (list :id (alist-get 'id discussion)
                          :reply-id (alist-get 'id discussion)
                          :resolved .resolved
                          :path .position.new_path
                          :line (or .position.new_line .position.old_line)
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

;;; Posting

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
           (when (derived-mode-p 'fate-review-mode)
             (magit-refresh-buffer)))))
     (forge--post-submit-errorback))))

(defun fate/review-comment ()
  "Comment on the diff line at point, or on the lines in the region."
  (interactive)
  (let* ((pullreq (fate/review--pullreq))
         (end (fate/review--line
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
    (forge--setup-post-buffer pullreq #'fate/review--submit
      "%i;review-comment"
      (format "Comment on %s:%d of #%%i"
              (string-replace "%" "%%" (oref file value))
              (if (eq (car end) ?-) (nth 1 end) (nth 2 end)))
      `((fate-review--target
         (:path ,(oref file value)
          :old-path ,(or (oref file source) (oref file value))
          :start ,(take 3 start)
          :end ,(take 3 end)))))))

(defvar-keymap fate-review-diff-mode-map
  "C-c C-c" #'fate/review-comment
  "C-c C-t" #'fate/review-threads)

(define-minor-mode fate-review-diff-mode
  "Comment on the pull-request whose diff is shown in this buffer."
  :lighter " Review")

;;;###autoload
(defun fate/review-diff (pullreq)
  "Show the diff of PULLREQ, as the forge sees it, for commenting."
  (interactive (list (fate/review--pullreq)))
  (with-slots (base-rev head-rev) pullreq
    (unless (and base-rev head-rev
                 (magit-rev-verify base-rev)
                 (magit-rev-verify head-rev))
      (user-error "Pull-request commits are missing locally; pull it first"))
    ;; Locked, so that no other diff ends up in this buffer.
    (with-current-buffer
        (magit-diff-setup-buffer (concat base-rev "..." head-rev) nil
                                 (car (magit-diff-arguments)) nil 'committed t)
      (setq forge-buffer-topic pullreq)
      (fate-review-diff-mode 1))))

;;; Threads

(defvar-keymap fate-review-mode-map
  :parent magit-mode-map
  "<remap> <magit-visit-thing>" #'fate/review-visit
  "r" #'fate/review-reply
  "t" #'fate/review-toggle-resolved)

(define-derived-mode fate-review-mode magit-mode "Review"
  "Mode for the review threads of a pull-request."
  :interactive nil)

(defun fate-review-refresh-buffer ()
  (let ((pullreq forge-buffer-topic))
    (magit-set-header-line-format
     (concat "Review threads of " (oref pullreq slug)))
    (magit-insert-section (review)
      (dolist (thread (fate/review--threads (forge-get-repository pullreq)
                                            pullreq))
        (magit-insert-section (review-thread thread (plist-get thread :resolved))
          (magit-insert-heading
            (format "%s:%s%s"
                    (or (plist-get thread :path) "(general)")
                    (or (plist-get thread :line) "")
                    (if (plist-get thread :resolved) " [resolved]" "")))
          (when-let* ((hunk (plist-get thread :hunk)))
            (insert (propertize
                     (string-join (last (split-string hunk "\n") 4) "\n")
                     'font-lock-face 'magit-diff-context)
                    "\n\n"))
          (pcase-dolist (`(,author ,created ,body) (plist-get thread :comments))
            (insert (propertize (or author "(ghost)")
                                'font-lock-face 'forge-post-author)
                    " "
                    (propertize created 'font-lock-face 'forge-post-date)
                    "\n"
                    (forge--fontify-markdown body)
                    "\n\n"))))
      (when (bobp)
        (insert "(no review threads)\n")))))

(defun fate/review--thread ()
  (or (magit-section-value-if 'review-thread)
      (user-error "No review thread at point")))

(defun fate/review-reply ()
  "Reply to the review thread at point."
  (interactive)
  (forge--setup-post-buffer forge-buffer-topic #'fate/review--submit
    "%i;review-reply" "Reply to review thread on #%i of %p"
    `((fate-review--target ,(fate/review--thread)))))

(defun fate/review-toggle-resolved ()
  "Resolve the review thread at point, or unresolve it."
  (interactive)
  (let ((thread (fate/review--thread)))
    (fate/review--resolve (forge-get-repository forge-buffer-topic)
                          forge-buffer-topic thread
                          (not (plist-get thread :resolved)))
    (magit-refresh-buffer)))

(defun fate/review-visit ()
  "Visit the line the review thread at point is about."
  (interactive)
  (let ((thread (fate/review--thread)))
    (unless (plist-get thread :path)
      (user-error "Thread is not about a file"))
    ;; shortcut: always the new side, upgrade when old-side threads matter.
    (magit-find-file (oref forge-buffer-topic head-rev) (plist-get thread :path))
    (goto-char (point-min))
    (forward-line (1- (or (plist-get thread :line) 1)))))

;;;###autoload
(defun fate/review-threads (pullreq)
  "List the review threads of PULLREQ."
  (interactive (list (fate/review--pullreq)))
  (let ((repo (forge-get-repository pullreq)))
    ;; Magit carries the section at point over as the previous section;
    ;; coming from the diff that is a hunk, which cannot be painted here.
    (with-temp-buffer
      (magit-setup-buffer #'fate-review-mode nil
        :buffer (format "*forge-review: %s %s*"
                        (oref repo slug) (oref pullreq slug))
        :directory (or (forge-get-worktree repo) "/")
        (forge-buffer-topic pullreq)))))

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
