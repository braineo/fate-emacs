;;; fate-git.el --- git related packages             -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Binbin Ye

;; Author: Binbin Ye
;; Keywords:


;;; Commentary:

;;

;;; Code:

(eval-when-compile
  (require 'core-load-paths)
  (require 'fate-custom))

(use-package magit
  :custom
  (magit-revision-show-gravatars '("^Author:     " . "^Commit:     "))
  (magit-display-buffer-function 'magit-display-buffer-fullcolumn-most-v1)
  (magit-diff-refine-hunk t "Show fine differences for the current diff hunk only.")
  :bind
  (("C-x g" . magit-status)
   ("s-m" . magit-file-dispatch)))

(use-package fate-todos
  :ensure nil
  :after magit
  :init
  ;; Not `:bind': that would defer the package past `:after magit'.
  (autoload 'fate/todos-consult "fate-todos" nil t)
  (keymap-global-set "M-s t" #'fate/todos-consult)
  :config (fate-todos-mode 1))

(use-package forge
  :after magit
  :config
  (setq forge-alist (append forge-alist fate/forge-alist))

  ;; A draft that has no git directory to go to is named "HOST_OWNER-NAME_
  ;; FILE", which two repositories can share when there is a "-" or "_" in
  ;; their names, and a Gitlab OWNER of nested groups, "a/b/c", splits
  ;; across directories in the middle of it.  Use HOST/OWNER/NAME/FILE:
  ;; no name has a "/" of its own.
  (define-advice forge--post-expand-file-name (:around (fn file repo) nest)
    (if (oref repo worktree)
        (funcall fn file repo)
      (expand-file-name (with-slots (githost owner name) repo
                          (file-name-concat githost owner name file))
                        forge-post-fallback-directory)))

  (defun fate/forge-topic-user-completion-at-point()
    ;; Grab the bounds before calling into forge: `forge-get-repository'
    ;; runs git and regexps of its own, clobbering the match data.
    (let ((beg (save-match-data
                 (and (looking-back "@\\([[:alnum:]._-]*\\)"
                        (line-beginning-position))
                      (match-beginning 1))))
          repo)
      (and
        beg
        (setq repo (forge-get-repository :tracked?))
        (list
          beg
          (point)
          (mapcar
            (lambda (row)
              ;; user id and user name
              (propertize (cadr row)
                :title (format " %s" (or (caddr row) ""))))
            (oref repo assignees))
          :annotation-function (##get-text-property 0 :title %)))))

  (defun fate/forge-user-reference-setup()
    (when (forge-get-repository :tracked?)
      (add-hook 'completion-at-point-functions
        #'fate/forge-topic-user-completion-at-point nil t)))
  (defun fate/forge-copy-topic-reference ()
    "Copy full reference of topic at point, e.g. owner/repo#7."
    (interactive)
    (let* ((topic (forge-current-topic t))
           (ref (concat (oref (forge-get-repository topic) slug)
                        (oref topic slug))))
      (kill-new ref)
      (message "Copied \"%s\"" ref)))
  (keymap-set magit-mode-map "C-c M-w" #'fate/forge-copy-topic-reference)
  ;; Code review, see user-lisp/fate-review.el.  In any Magit buffer, for
  ;; the pull-request at point if there is one.
  (keymap-set magit-mode-map "C-c C-d" #'fate/review)
  (transient-append-suffix 'forge-dispatch "v p"
    '("v r" "review" fate/review))
  (transient-append-suffix 'forge-dispatch "v r"
    '("v l" "review local changes" fate/review-local))

  ;; Write posts in `markdown-ts-mode', as other markdown is, instead of
  ;; Forge's `gfm-mode', which colours "Note: text" in a code block as
  ;; YAML metadata.
  (require 'markdown-ts-mode)
  (define-derived-mode forge-post-mode markdown-ts-mode "Forge-Post"
    "Major mode for editing topic posts."
    :interactive nil)

  ;; Add user name highlight
  (font-lock-add-keywords 'forge-post-mode
   '(("\\(?:^\\|[^[:alnum:]]\\)\\(@[[:alnum:]._-]+\\)" 1 'markdown-link-face)))
  :custom
  (forge-post-mode-hook '(visual-line-mode
                           lsp-bridge-mode
                           fate/forge-user-reference-setup
                           fate/review-image-setup) "exclude flyspell since jinx is running."))

(use-package codediff
  ;; VS Code's diff, which reviews (fate/review) lay the diffs out with.
  ;; Our fork: it compares any text, and downloads its prebuilt module
  ;; at first use (M-x codediff-download-module).
  :vc (:url "https://github.com/braineo/codediff")
  :defer t)

(use-package git-modes
  :defer t)

(use-package vc
  :ensure nil
  :custom
  (vc-follow-symlinks t)
  (vc-git-diff-switches '("--histogram"))
  (vc-git-print-log-follow t))

(use-package diff-hl
  :diminish
  :hook
  ((after-init . global-diff-hl-mode)
   (after-init . diff-hl-flydiff-mode)
   (magit-post-refresh . diff-hl-magit-post-refresh)
   (dired-mode . diff-hl-dired-mode))
  :custom
  (diff-hl-update-async t)
  (diff-hl-draw-borders nil)
  (diff-hl-fringe-bmp-function (lambda (&rest _) 'fate-diff-hl-bar))
  :config
  (when (fboundp 'define-fringe-bitmap)
    (define-fringe-bitmap 'fate-diff-hl-bar [#b1111] 1 4 '(center repeated)))
  (unless (display-graphic-p)
    ;; There's no fringe when Emacs is running in the console
    (diff-hl-margin-mode 1)))

(use-package blamer
  :bind (("C-c b" . blamer-show-posframe-commit-info))
  :defer t)

(use-package ediff
  :ensure nil
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-split-window-function 'split-window-horizontally)
  :hook (ediff-quit . winner-undo)
  :custom-face
  (ediff-current-diff-A ((t (:inherit diff-removed))))
  (ediff-fine-diff-A    ((t (:inherit diff-refine-removed))))
  (ediff-current-diff-B ((t (:inherit diff-added))))
  (ediff-fine-diff-B    ((t (:inherit diff-refine-added))))
  (ediff-current-diff-C ((t (:inherit diff-changed))))
  (ediff-fine-diff-C    ((t (:inherit diff-refine-changed)))))

(defun fate/diff-temp-buffers (&optional major-mode-name)
    "Open two temporary buffers, launch ediff to compare them, and clean up on exit."
  (interactive
    (list (let ((input (read-from-minibuffer "highlight major mode (press ENTER to skip): ")))
            (unless (string-empty-p input) input))))

  ;; Validate major mode name if provided
  (when (and major-mode-name
          (not (fboundp (intern (concat major-mode-name "-mode")))))
    (user-error "Invalid major mode: %s" major-mode-name))
  ;; Save current window configuration
  (let* ((buf1 (generate-new-buffer "*ediff-buffer-1*"))
         (buf2 (generate-new-buffer "*ediff-buffer-2*"))
         (mode-sym (and major-mode-name
                     (intern (concat major-mode-name "-mode"))))
         (original-window-config (current-window-configuration))
         (restore-fn (lambda ()
                        (set-window-configuration original-window-config)
                        (dolist (buf (list buf1 buf2))
                          (when (buffer-live-p buf) (kill-buffer buf))))))
    (unwind-protect
      (progn
        ;; Display the buffers side by side
        (delete-other-windows)
        (switch-to-buffer buf1)
        (message (concat "Buffer 1: Enter content and press "
                   (propertize "C-c C-c" 'face 'help-key-binding)
                   " to proceed to the next buffer."))
        (let ((buf1-map (make-sparse-keymap)))
          (keymap-set buf1-map "C-c C-c"
            (lambda  ()
              (interactive)
              (delete-other-windows)
              (switch-to-buffer buf2)
              (message (concat "Buffer 2: Enter content and press "
                         (propertize "C-c C-c" 'face 'help-key-binding)
                         " to start ediff."))
              (let ((buf2-map (make-sparse-keymap)))
                (keymap-set buf2-map "C-c C-c"
                  (lambda ()
                    (interactive)
                    (when mode-sym
                      (with-current-buffer buf1 (funcall mode-sym))
                      (with-current-buffer buf2 (funcall mode-sym))
                      (when (string-prefix-p "json" major-mode-name)
                        (dolist (buf (list buf1 buf2))
                          (with-current-buffer buf
                            (fate/json-pretty-print)))))
                    (ediff-buffers buf1 buf2)
                    (add-hook 'ediff-quit-hook restore-fn 'local)))
                (use-local-map buf2-map))))
          (use-local-map buf1-map)))
      ;; Cleanup form: ensure buffers are deleted if something goes wrong
      (unless (and (buffer-live-p buf1) (buffer-live-p buf2))
        (funcall restore-fn)))))

(provide 'fate-git)
;;; fate-git.el ends here
