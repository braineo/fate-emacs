;;; fate-writing.el --- org and markdown related settings  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  binbin

;; Author: binbin <binbin@BTSB25100GJU>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:


(use-package typst-ts-mode
  :defer t
  :vc (:url "https://codeberg.org/meow_king/typst-ts-mode.git"))

;; Markdown
(defun fate/markdown-pair-backticks ()
  "Let `electric-pair-mode' pair backticks and wrap the region in them."
  (setq-local electric-pair-pairs (append electric-pair-pairs '((?` . ?`))))
  (setq-local electric-pair-text-pairs '((?` . ?`))))

(defun fate/markdown-ts-view-from-top ()
  "Turn on `markdown-ts-view-mode' with point at the top.
lsp-bridge inserts its doc and leaves point at the end, which scrolls
its popup past the first lines."
  (markdown-ts-view-mode)
  (goto-char (point-min)))

(use-package markdown-mode
  :config
  (add-to-list 'markdown-code-lang-modes '("mermaid" . mermaid-mode))
  :custom
  (markdown-gfm-use-electric-backquote nil)
  (markdown-fontify-code-blocks-natively t)
  (markdown-enable-wiki-links t)
  (markdown-make-gfm-checkboxes-buttons t)
  (markdown-open-command "mdopen")
  :hook (markdown-mode . fate/markdown-pair-backticks))

(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.md\\'")
  :commands markdown-ts-view-mode
  :init
  ;; Also catches .markdown/.mkd and `mode: gfm' cookies.  Code that calls
  ;; `gfm-mode' directly (Forge fontify) is unaffected.
  (add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))
  (add-to-list 'major-mode-remap-alist '(gfm-mode . markdown-ts-mode))
  ;; lsp-bridge's doc popups call `gfm-view-mode' by name, which the remap
  ;; doesn't reach; replace it once markdown-mode has defined it.
  (with-eval-after-load 'markdown-mode
    (defalias 'gfm-view-mode #'fate/markdown-ts-view-from-top))
  :hook ((markdown-ts-mode . fate-currency-hover-mode)
         (markdown-ts-mode . fate/markdown-pair-backticks))
  :bind (:map markdown-ts-mode-map ("C-c C-l" . apheleia-format-buffer))
  :config
  ;; The inline parser only covers `inline' nodes, which table cells lack,
  ;; so `code', links and emphasis in tables go unparsed; parse cells too.
  (advice-add 'markdown-ts--range-settings :filter-return
              (lambda (rules)
                (append rules
                        (treesit-range-rules
                         :embed 'markdown-inline :host 'markdown :local t
                         '((pipe_table_cell) @markdown-inline))))))

(use-package mermaid-mode
  :defer)

(use-package etaf-md
  :commands (etaf-md-open etaf-md-preview))

(defvar fate--jinx-failed nil
  "Whether jinx could not start, as when its module does not compile.")

(defun fate/enable-jinx ()
  "Enable jinx only for writing modes.
Warn when it can not start, but only once, and without an error: that
would stop the hook, and the file would open without highlighting."
  (unless (or fate--jinx-failed
              (member major-mode '(yaml-ts-mode toml-ts-mode nxml-mode)))
    (condition-case-unless-debug err
        (jinx-mode)
      (error
       (setq fate--jinx-failed t)
       (jinx-mode -1)
       (display-warning 'jinx
                        (format "No spell checking: %s.
Run `make prepare', which installs what jinx needs, and restart Emacs."
                                (error-message-string err))
                        :error)))))

(use-package jinx
  :hook ((markdown-ts-mode markdown-mode text-mode) . fate/enable-jinx)
  :bind ([remap ispell-word] . jinx-correct)
  :config
  ;; disable checking spell of Chinses
  (add-to-list 'jinx-exclude-regexps '(t "\\cc"))
  ;; code blocks: native fontification drops `markdown-code-face' and
  ;; markdown-ts-mode uses an overlay, so exclude by property instead
  (add-to-list 'jinx-exclude-properties
               '(markdown-mode markdown-gfm-code markdown-fenced-code markdown-pre))
  (add-to-list 'jinx-exclude-properties '(markdown-ts-mode markdown-ts-code-block))
  (add-to-list 'jinx-exclude-faces
               '(markdown-ts-mode markdown-ts-code-span markdown-ts-indented-code-block
                                  markdown-ts-link-destination)))

;; Live panel beside an Org portfolio, see user-lisp/fate-portfolio.el.
(use-package fate-portfolio
  :ensure nil
  :commands (fate-portfolio-mode fate-portfolio-panel-mode fate/portfolio-update
             fate/portfolio-menu))

;; Proofreading, the checker `fate-prose': grammar and wrong words
;; in Markdown and Org, C-c ! f applying a fix.  By a local model
;; through gptel (user-lisp/fate-prose-lm.el), on save and after
;; a pause in typing; on macOS by the system checker instead
;; (user-lisp/fate-prose-ns.el), off until
;; M-x fate-prose-ns-download.  Spelling stays with jinx, whose
;; enchant uses AppleSpell first by ~/.config/enchant/enchant.ordering.
(use-package fate-prose-lm
  :ensure nil
  :unless (eq system-type 'darwin)
  :after flycheck
  :demand t)

(use-package fate-prose-ns
  :ensure nil
  :if (eq system-type 'darwin)
  :after flycheck
  :demand t
  :commands fate-prose-ns-download)

(use-package pele
  :vc (:url "https://github.com/LuciusChen/pele.el")
  :custom (pele-module-directory (no-littering-expand-var-file-name "pele/modules/"))
  :hook ((org-mode . pele-org-mode)
         (markdown-ts-mode . pele-markdown-mode)))

(use-package org
  ;; A lambda in :hook doesn't imply deferral; without this org loads at startup.
  :defer t
  :hook ((org-mode . (lambda () (setq-local fill-column 120)))
         (org-mode . fate-currency-hover-mode)
         ;; `showeverything' startup skips folding :ARCHIVE: trees; fold them anyway.
         (org-mode . (lambda () (org-fold-hide-archived-subtrees (point-min) (point-max)))))
  :config
  (add-to-list 'org-export-backends 'pandoc)
  (dolist (lang-mode '(("bash" . bash-ts)
                       ("python" . python-ts)
                       ("tsx" . jtsx-tsx)
                       ("typescript" . jtsx-typescript)
                       ("jsx" . jtsx-jsx)
                       ("javascript" . jtsx-jsx)))
    (add-to-list 'org-src-lang-modes lang-mode))

  (dolist (lang '(jsx javascript typescript tsx))
    (defalias (intern (format "org-babel-execute:%s" lang))
              'org-babel-execute:js
              (format "Execute %s code using org-babel-execute:js." lang)))
  :custom
  (org-babel-js-cmd "bun")
  (org-babel-python-command (if (executable-find "uv") "uv run python" "python3"))
  (org-babel-load-languages '((emacs-lisp . t)
                              (shell . t)
                              (js . t)
                              (python . t)))
  (org-replace-disputed-keys t)
  (org-hide-leading-stars t)
  (org-ellipsis " …")
  ;; The first priority alone calls for attention
  (org-priority-faces '((?A . error) (?B . shadow) (?C . shadow))))

(use-package etaf-org
  :commands (etaf-org-open etaf-org-preview))

(use-package ox-pandoc :defer t)

(use-package org-agenda
  :ensure nil
  :defer t
  :custom
  ;; Lines rather than rows of dots and dashes
  (org-agenda-time-grid '((daily today require-timed)
                          (800 1000 1200 1400 1600 1800 2000)
                          "" "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄"))
  (org-agenda-current-time-string "now ────────────────────")
  (org-agenda-block-separator ?─))

(use-package org-capture
  :ensure nil
  :bind
  (("C-c c" . org-capture))
  :init
  (defvar fate-code-capture-session-file nil
    "The file used for the active code capturing session.")

  (defun fate/start-code-capturing-session ()
    "Start or resume a code capturing session.

If creating a new session, it prompts for a title and a destination folder.
The filename is generated from the title by lowercasing it, replacing
non-alphanumeric characters with hyphens, and stripping leading/trailing
hyphens. If the title is empty or only special characters, it defaults
to `session.org`. If a file with the generated name already exists,
a timestamp suffix `YYYYMMDDHHMMSS` is appended to ensure uniqueness.

If resuming, it prompts to select an existing file."
    (interactive)
    (let ((action (completing-read "Session action: " '("Create new session" "Resume existing session") nil t)))
      (if (string= action "Create new session")
          (let* ((title (read-string "Session title: "))
                 (dir (read-directory-name "Select folder: " (or (bound-and-true-p org-directory) "~/")))
                 (slug (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase title)))
                 (slug (replace-regexp-in-string "^-\\|-$" "" slug))
                 (filename (if (string-empty-p slug) "session.org" (format "%s.org" slug)))
                 (filepath (expand-file-name filename dir)))
            (when (file-exists-p filepath)
              (setq filepath (expand-file-name (format "%s-%s.org" slug (format-time-string "%Y%m%d%H%M%S")) dir)))
            (with-temp-file filepath
              (insert (format "#+TITLE: %s\n#+DATE: %s\n\n" title (format-time-string "[%Y-%m-%d %a %H:%M]"))))
            (setq fate-code-capture-session-file filepath))
        (setq fate-code-capture-session-file
              (expand-file-name (read-file-name "Select session .org file: "
                                                (and fate-code-capture-session-file
                                                     (file-name-directory fate-code-capture-session-file))
                                                nil t nil
                                                (lambda (f) (or (file-directory-p f)
                                                                (string-match-p "\\.org\\'" f))))))))
    (message "Active code capturing session is now: %s" fate-code-capture-session-file))

  (defun fate/goto-code-capture-session ()
    "Navigate to the correct location in the active code capturing session."
    (unless fate-code-capture-session-file
      (user-error "No active code capturing session.  Run `fate/start-code-capturing-session' first."))
    (set-buffer (org-capture-target-buffer fate-code-capture-session-file))
    (goto-char (point-max)))

  :config
  ;; Define the "c" prefix group so standard org-capture menus render it properly
  (add-to-list 'org-capture-templates
               '("c" "Code Capturing Session Options"))

  (add-to-list 'org-capture-templates
               `("cf" "Code Reference with Comments to Current Session"
                 plain (function fate/goto-code-capture-session)
                 "%(fate/format-org-capture-code-block \"%F\")\n\n   %?"
                 :empty-lines 1))

  (add-to-list 'org-capture-templates
               `("cl" "Link to Code Reference to Current Session"
                 plain (function fate/goto-code-capture-session)
                 "%(fate/format-org-capture-code-block \"%F\")"
                 :empty-lines 1 :immediate-finish t))

  (require 'fate-portfolio)
  (add-to-list 'org-capture-templates fate-portfolio-capture-template)

  (add-to-list 'org-capture-templates
             `("b" "Backlog Task (Unassigned)" entry
               (file+headline ,(concat org-directory "/work/project/roadmap.org") "Backlog")
               "** %?\n"
               :empty-lines 1))

  ;; https://github.com/howardabrams/hamacs/blob/5182b352cd2d4e03d18b5a37505db64e1fdf1f62/ha-org-clipboard.org
  (defun fate/format-org-capture-code-block (filename)
    "Given a file, F, this captures the currently selected text
  within an Org SRC block with a language based on the current mode
  and a backlink to the function and the file."

    (require 'which-func)
    (require 'copy-as-format)
    (with-current-buffer (find-buffer-visiting filename)
      (let* ((mode-name-no-mode (intern (replace-regexp-in-string "-mode\\'" "" (symbol-name major-mode))))
             (org-src-mode (cond
                            ;; Shell scripts dynamically sniffed from shebang or extension
                            ((memq major-mode '(sh-mode bash-ts-mode))
                             (let ((ext (and buffer-file-name (file-name-extension buffer-file-name)))
                                   (shebang (save-excursion
                                              (goto-char (point-min))
                                              (when (looking-at "^#![ \t]*\\(?:/usr/bin/env +\\)?\\(?:.+/\\)?\\(bash\\|zsh\\|ksh\\|sh\\|fish\\)\\b")
                                                (match-string 1)))))
                               (cond (shebang shebang)
                                     ((member ext '("bash" "zsh" "ksh" "sh" "fish")) ext)
                                     (t "bash"))))
                            ;; jtsx-jsx-mode is a many-to-one mode for js/jsx, dynamically fetch from file extension
                            ((eq major-mode 'jtsx-jsx-mode)
                             (if (and buffer-file-name (string= (file-name-extension buffer-file-name) "jsx"))
                                 "jsx"
                               "javascript"))
                            ;; Otherwise do a reverse lookup
                            (t
                             (or (car (rassq mode-name-no-mode org-src-lang-modes))
                                 (symbol-name mode-name-no-mode)))))
             (func-name (which-function))
             (extracted-text (copy-as-format--extract-text))
             (file-name   (buffer-file-name))
             (file-base   (file-name-nondirectory file-name))
             (line-number (line-number-at-pos (region-beginning)))
             (initial-txt (if (null func-name)
                            (format "From [[file:%s::%s][%s]]:"
                              file-name line-number file-base)
                           (format "From ~%s~ (in [[file:%s::%s][%s]]):"
                             func-name file-name line-number
                             file-base))))

        (format " %s
#+begin_src %s
  %s
#+end_src" initial-txt org-src-mode extracted-text))))



  (defun fate/org-capture-code ()
    "Send the selected code to the active code capturing session."
    (interactive)
    (org-capture nil "cl"))

  (defun fate/org-capture-code-comment ()
    "Send the selected code (with comments) to the active code capturing session."
    (interactive)
    (org-capture nil "cf")))

(use-package org-mem
  :defer
  :config
  (org-mem-updater-mode)
  :custom
  (org-mem-do-sync-with-org-id t))

(use-package org-node
  :defer t
  :init
  (with-eval-after-load 'transient
    (transient-define-prefix org-node-transient ()
      "Org Node Transient\n\nFrequently used commands from org-node."
      [["Node Basic"
        ("f" "Find or Create" org-node-find)
        ("i" "Insert link" org-node-insert-link)
        ("r" "Random node" org-node-visit-random)
        ("c" "Context dwim" org-node-context-dwim)
        ("g" "Grep nodes" org-node-grep)
        ("v" "Card view" org-node-card-view)]
       ["Modify / Insert"
        ("t" "Set tags" org-node-set-tags)
        ("a" "Add alias" org-node-add-alias)
        ("R" "Add ref" org-node-add-ref)
        ("m" "Refile" org-node-refile)
        ("n" "Nodeify entry" org-node-nodeify-entry)
        ("I" "Insert related" org-node-insert-into-related)
        ("T" "Transclusion" org-node-insert-transclusion)]
       ["Maintenance"
        ("s" "Seq dispatch" org-node-seq-dispatch)
        ("b" "Backlink mode" org-node-backlink-mode)
        ("U" "Rewrite links" org-node-rewrite-links-ask)
        ("F" "Rename file" org-node-rename-file-by-title)
        ("D" "List dead links" org-mem-list-dead-id-links)]]))
  :config
  (org-node-cache-mode)
  :custom
  (org-node-file-directory-ask t))

(use-package atomic-chrome
  :defer 2
  :vc (:url "https://github.com/KarimAziev/atomic-chrome")
  :commands (atomic-chrome-start-server)
  :config (atomic-chrome-start-server)
  :custom
  (atomic-chrome-url-major-mode-alist '(("git" . markdown-ts-mode)
                                        ("\\(mattermost\\|slack\\)" . markdown-ts-mode))))


(defun fate/format-gitlab-json (format-type)
  (interactive
   (list (intern (completing-read "Format type: "
                                  '("email" "planning")
                                  nil t))))
  (fate/format-gitlab-json-to-markdown
   (cond
    ((eq format-type 'email) #'fate/gitlab-email-formatter)
    ((eq format-type 'planning) #'fate/gitlab-planning-formatter)
    (t (error "Unknown format type: %s" (symbol-name format-type))))))

(defun fate/format-gitlab-json-to-markdown (formatter-fn)
  "Format GitLab issues JSON in current buffer to markdown list in temp buffer."
  (let ((json-data (json-parse-string (buffer-string)))
        (markdown-lines '()))

    ;; Extract issues vector from the nested JSON structure
    (let ((issues (gethash "nodes"
                         (gethash "issues"
                           (gethash "project"
                             (gethash "data" json-data))))))

      (dotimes (i (length issues))
        (let* ((issue (aref issues i))
               (assignees-nodes (gethash "nodes" (gethash "assignees" issue)))
               (assignees '()))

          (when assignees-nodes
            (dotimes (j (length assignees-nodes))
              (push (aref assignees-nodes j) assignees)))
          (push (funcall formatter-fn issue (reverse assignees)) markdown-lines)))

      ;; Create temp buffer and insert formatted markdown
      (let ((temp-buffer (get-buffer-create "*GitLab Issues Markdown*")))
        (with-current-buffer temp-buffer
          (erase-buffer)
          (insert (string-join (reverse markdown-lines) "\n"))
          (insert "\n")
          (markdown-ts-mode))
        (pop-to-buffer temp-buffer)))))


(defun fate/gitlab-planning-formatter (issue assignees)
  "Format issue for planning."
  (format "- [ ] %s %s %s"
          (gethash "title" issue)
          (gethash "reference" issue)
          (if assignees
              (string-join (mapcar (lambda (a) (concat "@" (gethash "username" a))) assignees) " ")
            "Unassigned")))

(defun fate/gitlab-email-formatter (issue assignees)
  "Format issue for email/slack."
  (format "- [%s](%s) by %s"
          (gethash "title" issue)
          (gethash "webUrl" issue)
          (if assignees
              (string-join (mapcar (lambda (a) (gethash "name" a)) assignees) ", ")
            "Unassigned")))

(defun fate/fill-iteration-dates ()
  "Fill in iteration dates in markdown templates.
Prompts for start and end dates, calculates endgame dates,
and replaces template strings in the current buffer."
  (interactive)
  (let* ((start-date (org-read-date nil nil nil "Start date: " nil "-1mon"))
         (start-time (org-time-string-to-time start-date))
         ;; Pre-fill the prompt with "++4fri" (4th friday from start-time)
         (end-date (org-read-date nil nil nil "End date: " start-time "++4sun"))
         (end-date-time (org-time-string-to-time end-date))
         (endgame-end-date (org-read-date nil nil "--fri" nil end-date-time))
         (endgame-start-date (org-read-date nil nil "--mon" nil end-date-time)))

    ;; Replace template strings in buffer
    (pcase-dolist (`(,placeholder . ,date)
                   `(("<start_date>" . ,start-date)
                     ("<end_date>" . ,end-date)
                     ("<endgame_start_date>" . ,endgame-start-date)
                     ("<endgame_end_date>" . ,endgame-end-date)))
      (replace-string-in-region placeholder date (point-min)))

    (message "Iteration dates filled: %s to %s (endgame: %s to %s)"
             start-date end-date endgame-start-date endgame-end-date)))


(provide 'fate-writing)
;;; fate-writing.el ends here
