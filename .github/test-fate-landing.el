;;; test-fate-landing.el --- Tests for fate-landing -*- lexical-binding: t; -*-

;; Run with `make test'.

;;; Code:

(require 'ert)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(require 'fate-landing)

(defvar fate/emacs-hints)
(defvar flt-test--updated nil)
(defvar flt-test--project nil)

(defmacro flt-test--with-page (&rest body)
  "Run BODY in the page, with files a.txt and b.txt and one project in `dir'."
  `(let* ((dir (file-name-as-directory (make-temp-file "flt" t)))
          (a (concat dir "a.txt"))
          (b (concat dir "b.txt"))
          (recentf-list (list (concat dir "gone.txt") a b))
          (flt-test--project nil)
          (flt-test--updated nil))
     (dolist (file (list a b)) (write-region "" nil file nil 'silent))
     (unwind-protect
         (cl-letf (((symbol-function 'fate-landing--projects)
                    (lambda () (list dir "/no/such/project/")))
                   ((symbol-function 'projectile-switch-project-by-name)
                    (lambda (project) (setq flt-test--project project)))
                   ((symbol-function 'fate/update-configuration)
                    (lambda () (interactive) (setq flt-test--updated t))))
           (fate-landing)
           ,@body)
       (dolist (file (list a b))
         (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer)))
       (when (get-buffer "*fate*") (kill-buffer "*fate*"))
       (delete-directory dir t))))

(defun flt-test--press (key)
  "Run the command KEY has in the page."
  (let ((last-command-event (aref (kbd key) 0)))
    (call-interactively (keymap-lookup fate-landing-mode-map key))))

(ert-deftest flt-test-keys ()
  "Keys open what they are next to; what is gone is not shown."
  (flt-test--with-page
   (should-not (string-match-p "gone\\|such" (buffer-string)))
   (should (eql (fate-landing--key) 1))
   (flt-test--press "1")
   (should (equal flt-test--project dir))
   (should-error (flt-test--press "2") :type 'user-error)
   (flt-test--press "6")
   (should (equal buffer-file-name a))
   (fate-landing)
   (flt-test--press "7")
   (should (equal buffer-file-name b))))

(ert-deftest flt-test-move ()
  "Moving goes from item to item and around; drawing anew stays on the item."
  (flt-test--with-page
   (flt-test--press "n")
   (should (eql (fate-landing--key) 6))
   (revert-buffer)
   (should (eql (fate-landing--key) 6))
   (flt-test--press "p")
   (flt-test--press "p")
   (should (eq (fate-landing--key) 'update))
   (flt-test--press "RET")
   (should flt-test--updated)))

(ert-deftest flt-test-forget ()
  "Forgetting a file takes it off the list and leaves it on disk."
  (flt-test--with-page
   (flt-test--press "n")
   (flt-test--press "DEL")
   (should-not (member a recentf-list))
   (should (file-exists-p a))
   (should-not (string-match-p "a\\.txt" (buffer-string)))))

(ert-deftest flt-test-another-hint ()
  "Drawing anew always shows another hint, if there is one."
  (let ((fate/emacs-hints '("one" "two")))
    (flt-test--with-page
     (dotimes (_ 5)
       (let ((hint fate-landing--hint))
         (flt-test--press "g")
         (should-not (equal fate-landing--hint hint))
         (should (search-forward fate-landing--hint nil t))))
     (setq fate/emacs-hints (list fate-landing--hint))
     (flt-test--press "g")
     (should fate-landing--hint))))

(ert-deftest flt-test-agents ()
  "The agents are shown while there are any, and what is above stays in place."
  (let* ((opened nil)
         (agent (lambda (state) (list '(1 . 1) "Fix it" "emacs" state
                                      (lambda () (setq opened state)))))
         (agents nil))
    (defvar fate-agents-mode)
    (cl-letf (((symbol-function 'fate-agents-items) (lambda () agents)))
      (let ((fate-agents-mode t))
        (flt-test--with-page
         (should-not (string-match-p "Agents" (buffer-string)))
         (let ((line (line-number-at-pos)))
           (setq agents (list (funcall agent "working")))
           (run-hooks 'fate-agents-update-hook)
           (should (= (line-number-at-pos) line))
           (should (string-match-p "Fix it.*emacs  working" (buffer-string))))
         (flt-test--press "p")
         (flt-test--press "p")
         (should (equal (fate-landing--key) '(1 . 1)))
         ;; Point stays on it as its state changes
         (setq agents (list (funcall agent "asks you")))
         (run-hooks 'fate-agents-update-hook)
         (should (equal (fate-landing--key) '(1 . 1)))
         (flt-test--press "RET")
         (should (equal opened "asks you"))
         (setq agents nil)
         (run-hooks 'fate-agents-update-hook)
         (should-not (string-match-p "Agents" (buffer-string))))))))

(ert-deftest flt-test-shorten ()
  "Long text is cut in the middle to the width."
  (should (equal (fate-landing--shorten "short" 10) "short"))
  (should (equal (fate-landing--shorten "abcdefghijkl" 7) "abc…jkl")))

(ert-deftest flt-test-hint ()
  "Keys in the hint look as in a manual."
  (flt-test--with-page
   (setq fate-landing--hint "Do it: \\`C-c C-p'")
   (fate-landing--draw)
   (goto-char (point-min))
   (search-forward "Do it: C-c C-p")
   (should (eq (get-text-property (1- (point)) 'face) 'Info-quoted))
   (should (equal (fate-landing--caps "M-x some-command") "M-x some-command"))))

;;; test-fate-landing.el ends here
