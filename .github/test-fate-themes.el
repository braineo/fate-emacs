;;; test-fate-themes.el --- Tests for the Fate themes -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when modus-themes is not installed (CI).

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)

(defconst fth-test--usable (require 'modus-themes nil t))

(defconst fth-test--themes '(fate-ink fate-slate))

(when fth-test--usable
  (add-to-list 'custom-theme-load-path
               (expand-file-name "../themes" (file-name-directory
                                              (or load-file-name buffer-file-name))))
  (dolist (theme fth-test--themes)
    (load-theme theme t t)))

(defconst fth-test--no-text
  (rx (or "cursor" "border" "fringe" "scroll" "separator" "divider" "whitespace" "indent"
          "fill-column" "boundary" "connector" "spacious-padding" "page-break"
          "-bar" "diff-hl-" "git-gutter"
          ;; Of packages that are not in use here
          "coq-cheat" "mu4e-thread-fold"))
  "Faces for lines and edges, with no text in them.")

(defun fth-test--specs (theme)
  "Return a hash table of what THEME says about each face, as a plist."
  (let ((specs (make-hash-table)))
    (dolist (setting (get theme 'theme-settings))
      (when (eq (car setting) 'theme-face)
        (let ((attributes (cdr (car (nth 3 setting)))))
          (puthash (nth 1 setting)
                   (if (consp (car attributes)) (car attributes) attributes)
                   specs))))
    specs))

(defun fth-test--attribute (specs face attribute)
  "Return ATTRIBUTE of FACE by SPECS, its parents included, or nil."
  (let* ((spec (gethash face specs))
         (value (plist-get spec attribute))
         (parents (plist-get spec :inherit)))
    (if (stringp value)
        value
      (seq-some (lambda (parent) (fth-test--attribute specs parent attribute))
                (ensure-list parents)))))

(ert-deftest fth-test-faces ()
  "Text in any face of the themes has a contrast of 7:1 (WCAG AAA)."
  (skip-unless fth-test--usable)
  (dolist (theme fth-test--themes)
    (let* ((specs (fth-test--specs theme))
           (foreground (fth-test--attribute specs 'default :foreground))
           (background (fth-test--attribute specs 'default :background))
           low)
      (should (> (hash-table-count specs) 1000))
      (maphash
       (lambda (face _)
         (unless (string-match-p fth-test--no-text (symbol-name face))
           (let* ((fg (or (fth-test--attribute specs face :foreground) foreground))
                  (bg (or (fth-test--attribute specs face :background) background))
                  (ratio (modus-themes-contrast fg bg)))
             ;; Alike they are a swatch, as of the terminal, or meant to hide.
             (when (and (< ratio 7) (not (equal fg bg)))
               (push (cons face ratio) low)))))
       specs)
      (should (equal (list theme low) (list theme nil))))))

(ert-deftest fth-test-palette ()
  "Code, and the marks in it, stay legible on all that lies behind code."
  (skip-unless fth-test--usable)
  (dolist (theme fth-test--themes)
    (let* ((palette (symbol-value (intern (format "%s-palette" theme))))
           (color (lambda (name)
                    (while (symbolp name)
                      (setq name (cadr (or (assq name palette) (error "No %s" name)))))
                    name)))
      (dolist (text '(fg-main fg-dim builtin comment constant docstring fnname keyword
                              preprocessor property string type variable
                              err warning info fg-link cursor fg-line-number-inactive
                              fg-term-black-bright red green yellow blue magenta cyan))
        (dolist (behind (append '(bg-main bg-dim bg-hl-line)
                                (unless (memq text '(fg-line-number-inactive
                                                     fg-term-black-bright))
                                  '(bg-region bg-completion bg-added bg-removed bg-changed
                                              bg-added-refine bg-removed-refine))))
          (let ((ratio (modus-themes-contrast (funcall color text) (funcall color behind))))
            (should (equal (list theme text behind (>= ratio 7))
                           (list theme text behind t)))))))))

(ert-deftest fth-test-faces-win ()
  "What `fate-themes-faces' says is not lost to what Modus says."
  (skip-unless fth-test--usable)
  (dolist (theme fth-test--themes)
    (let ((specs (fth-test--specs theme)))
      (should-not (fth-test--attribute specs 'font-lock-type-face :inherit))
      (should (equal (fth-test--attribute specs 'mode-line :background)
                     (fth-test--attribute specs 'default :background))))))

;;; test-fate-themes.el ends here
