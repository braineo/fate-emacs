;;; fate-proofread-system.el --- macOS grammar checking, shown by flycheck  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Binbin Ye

;; Author: Binbin Ye
;; Keywords: wp

;; Based on nsspell.el by LdBeth, https://github.com/LdBeth/nsspell,
;; taken with his permission.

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

;; A flycheck checker for grammar in Markdown and Org, by the macOS
;; text checker (NSSpellChecker) through `nsspell grammar --server'.
;; What it checks is what fate-proofread-model would send its model: the prose
;; of the buffer, with code and markup left out (fate-proofread-text.el).
;;
;; The nsspell binary is built by our fork's releases; it is not
;; there until `fate-proofread-system-download', and the checker is
;; off till then.
;;
;; The first correction is the issue's fix, `flycheck-fix-error-at-point'
;; (C-c ! f); `fate/proofread-correct' offers all of them, or to ignore
;; the issue for good.

;;; Code:

(require 'cl-lib)
(require 'flycheck)
(require 'fate-proofread-text)

(defgroup fate-proofread-system nil
  "Grammar checking with the macOS text checker."
  :group 'flycheck)

(defconst fate-proofread-system-version "0.2.0"
  "Release of the nsspell binary this Lisp talks to.")

(defcustom fate-proofread-system-url "https://github.com/braineo/nsspell/releases/download"
  "Where the releases of the nsspell binary are."
  :type 'string)

(defcustom fate-proofread-system-directory (locate-user-emacs-file "var/nsspell/")
  "Directory the nsspell binary is downloaded into."
  :type 'directory)

(defcustom fate-proofread-system-language nil
  "Language to check in, as \"nsspell -d\" takes it; nil lets macOS pick."
  :type '(choice (const :tag "Automatic" nil) string))

(defun fate-proofread-system--program ()
  "Return the nsspell binary of `fate-proofread-system-version'."
  ;; versioned, so a new release is downloaded rather than talked to wrongly
  (expand-file-name (concat "nsspell-" fate-proofread-system-version) fate-proofread-system-directory))

;;;###autoload
(defun fate-proofread-system-download ()
  "Download the nsspell binary of `fate-proofread-system-version'.
It is checked against the checksum published with it.  Return its file."
  (interactive)
  (require 'url)
  (let* ((url (format "%s/v%s/nsspell-macos" fate-proofread-system-url fate-proofread-system-version))
         (file (fate-proofread-system--program))
         (temp (make-temp-file "nsspell")))
    (unwind-protect
        (progn
          (message "Downloading %s..." url)
          (url-copy-file (concat url ".sha256") temp t)
          (let ((sum (car (split-string (with-temp-buffer
                                          (insert-file-contents temp)
                                          (buffer-string))))))
            (url-copy-file url temp t)
            (unless (equal sum (with-temp-buffer
                                 (set-buffer-multibyte nil)
                                 (insert-file-contents-literally temp)
                                 (secure-hash 'sha256 (current-buffer))))
              (error "The nsspell downloaded does not match its checksum"))
            (make-directory fate-proofread-system-directory t)
            (set-file-modes temp #o755)
            (rename-file temp file t)
            (message "Installed %s" file)))
      (when (file-exists-p temp) (delete-file temp)))
    file))

;;;; Server

(defvar fate-proofread-system--process nil
  "The shared \"nsspell grammar --server\" process.")

(defvar fate-proofread-system--next-id 0
  "Id of the last request sent.")

(defvar fate-proofread-system--pending (make-hash-table)
  "The callback waiting for each request, by id.")

(defvar-local fate-proofread-system--issues nil
  "Issues of the last check, as (BEG END CORRECTIONS UUID).")

(defun fate-proofread-system--process ()
  "Return the live server process, starting it if need be."
  (unless (process-live-p fate-proofread-system--process)
    (setq fate-proofread-system--process
          (make-process :name "nsspell"
                        :command (list (fate-proofread-system--program) "grammar" "--server")
                        :connection-type 'pipe
                        :coding 'utf-8-unix
                        :noquery t
                        :stderr (get-buffer-create " *nsspell-stderr*")
                        :filter #'fate-proofread-system--filter
                        :sentinel #'fate-proofread-system--sentinel))
    (process-put fate-proofread-system--process 'partial ""))
  fate-proofread-system--process)

(defun fate-proofread-system--send (request)
  "Send REQUEST, a plist, to the server."
  (process-send-string (fate-proofread-system--process)
                       (concat (json-serialize request) "\n")))

(defun fate-proofread-system--request (request callback)
  "Send REQUEST, a plist, and call CALLBACK with the reply.  Return its id."
  (let ((id (cl-incf fate-proofread-system--next-id)))
    (puthash id callback fate-proofread-system--pending)
    (condition-case err
        (fate-proofread-system--send (append (list :id id) request))
      (error (remhash id fate-proofread-system--pending)
             (funcall callback (list :error (error-message-string err)))))
    id))

(defun fate-proofread-system--filter (process string)
  "Answer the requests whose replies are complete lines of PROCESS's STRING."
  (let ((data (concat (process-get process 'partial) string))
        (start 0))
    (while (string-match "\n" data start)
      (let ((line (substring data start (match-beginning 0))))
        (setq start (match-end 0))
        (with-demoted-errors "fate-proofread-system: %S"
          (let* ((reply (json-parse-string line :object-type 'plist
                                           :array-type 'list :null-object nil))
                 (callback (gethash (plist-get reply :id) fate-proofread-system--pending)))
            (when callback
              (remhash (plist-get reply :id) fate-proofread-system--pending)
              (funcall callback reply))))))
    (process-put process 'partial (substring data start))))

(defun fate-proofread-system--sentinel (process _event)
  "Fail the checks waiting on PROCESS once it is dead."
  (unless (process-live-p process)
    (maphash (lambda (_id callback)
               (funcall callback '(:error "nsspell exited")))
             fate-proofread-system--pending)
    (clrhash fate-proofread-system--pending)))

;;;###autoload
(defun fate-proofread-system-kill-server ()
  "Stop the nsspell server; the next check starts it again."
  (interactive)
  (when (process-live-p fate-proofread-system--process)
    (delete-process fate-proofread-system--process))
  (setq fate-proofread-system--process nil))

;;;; Checker

(defun fate-proofread-system--segments ()
  "Return the prose of the buffer as segments for the server.
Syntax in it is blanked out, which keeps the offsets."
  (save-restriction
    (widen)
    (vconcat
     (cl-loop for (beg end _kind syntax) in (fate-proofread--pieces)
              for text = (buffer-substring-no-properties beg end)
              do (pcase-dolist (`(,sbeg . ,send) syntax)
                   (cl-loop for i from (max sbeg beg) below (min send end)
                            do (aset text (- i beg) ?\s)))
              collect (list :start beg :text text)))))

(defun fate-proofread-system--start (checker callback)
  "Check the buffer for CHECKER, reporting through CALLBACK."
  (let ((buffer (current-buffer)))
    (fate-proofread-system--request
     (fate-proofread-system--with-language (list :op "check" :segments (fate-proofread-system--segments)))
     (lambda (reply)
       (if-let* ((message (plist-get reply :error)))
           (funcall callback 'errored message)
         (funcall callback 'finished
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (fate-proofread-system--errors
                       checker (plist-get reply :issues))))))))))

(defun fate-proofread-system--with-language (request)
  "Return REQUEST with `fate-proofread-system-language' in it, if set."
  (if fate-proofread-system-language
      (append request (list :lang fate-proofread-system-language))
    request))

(defun fate-proofread-system--errors (checker issues)
  "Return flycheck errors for CHECKER from the server's ISSUES."
  (setq fate-proofread-system--issues nil)
  (save-restriction
    (widen)
    (cl-loop
     for issue in issues
     ;; positions, as the segments' starts were
     for beg = (min (point-max) (plist-get issue :start))
     for end = (min (point-max) (max (1+ beg) (plist-get issue :end)))
     for corrections = (plist-get issue :corrections)
     do (push (list beg end corrections (plist-get issue :uuid))
              fate-proofread-system--issues)
     collect (flycheck-error-new-at-pos
              beg 'info (plist-get issue :message)
              :end-pos end :checker checker
              :fix (when corrections
                     (flycheck--make-fix
                      (current-buffer) (car corrections)
                      (list (flycheck-fix-edit-new-at-pos
                             beg end (car corrections)))))))))

(defun fate-proofread-system--interrupt (_checker id)
  "Forget request ID, whose answer is no longer wanted."
  (remhash id fate-proofread-system--pending))

;;;###autoload
(defun fate/proofread-correct ()
  "Correct the grammar issue at point, or ignore it from now on."
  (interactive)
  (pcase-let* ((`(,beg ,end ,corrections ,uuid)
                (or (cl-find-if (lambda (issue)
                                  (<= (car issue) (point) (cadr issue)))
                                fate-proofread-system--issues)
                    (user-error "No grammar issue here")))
               (ignore "[Ignore]")
               (choice (completing-read
                        (format "%s → " (buffer-substring-no-properties beg end))
                        (append corrections (list ignore)) nil t)))
    (cond ((equal choice ignore)
           (when uuid (fate-proofread-system--send (list :op "ignore" :uuid uuid))))
          ((not (string-empty-p choice))
           (save-excursion
             (goto-char beg)
             (delete-region beg end)
             (insert choice))))
    (flycheck-buffer)))

;;;; Flycheck

(flycheck-define-generic-checker 'fate-proofread
  "Grammar, by the macOS text checker through nsspell."
  :start #'fate-proofread-system--start
  :interrupt #'fate-proofread-system--interrupt
  :modes '(markdown-ts-mode markdown-mode gfm-mode org-mode fate-portfolio-mode)
  :enabled (lambda () (file-executable-p (fate-proofread-system--program)))
  :verify (lambda (_checker)
            (list (flycheck-verification-result-new
                   :label "nsspell"
                   :message (if (file-executable-p (fate-proofread-system--program))
                                (fate-proofread-system--program)
                              "missing, M-x fate-proofread-system-download")
                   :face (if (file-executable-p (fate-proofread-system--program))
                             'success '(bold error)))))
  ;; a gptel chat buffer is Markdown too, but not prose to review
  :predicate (lambda () (not (bound-and-true-p gptel-mode))))

(add-to-list 'flycheck-checkers 'fate-proofread t)
;; Org has a checker of its own, which flycheck picks first
(flycheck-add-next-checker 'org-lint '(t . fate-proofread) t)
;; lsp-bridge's checker takes a buffer over, so ours has to follow it
(with-eval-after-load 'fate-flycheck-bridge
  (flycheck-add-next-checker 'lsp-bridge '(t . fate-proofread) t))

(provide 'fate-proofread-system)
;;; fate-proofread-system.el ends here
