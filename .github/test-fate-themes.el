;;; test-fate-themes.el --- Tests for the Fate themes -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when modus-themes is not installed (CI).

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'package)
(package-initialize)

(defconst fth-test--usable (require 'modus-themes nil t))

(defconst fth-test--themes '(fate-ink fate-slate fate-paper fate-mist))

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

(defun fth-test--color (theme name)
  "Return the color NAME of the palette of THEME, as a hex string."
  (let ((palette (symbol-value (intern (format "%s-palette" theme)))))
    (while (symbolp name)
      (setq name (cadr (or (assq name palette) (error "No %s" name)))))
    name))

(defun fth-test--oklab (hex)
  "Return the color HEX in OKLab, where distance is how different colors look."
  (pcase-let* ((`(,r ,g ,b)
                (mapcar (lambda (start)
                          (let ((x (/ (string-to-number
                                       (substring hex start (+ start 2)) 16)
                                      255.0)))
                            (if (<= x 0.04045) (/ x 12.92)
                              (expt (/ (+ x 0.055) 1.055) 2.4))))
                        '(1 3 5)))
               (l (expt (+ (* 0.4122 r) (* 0.5363 g) (* 0.0514 b)) (/ 1 3.0)))
               (m (expt (+ (* 0.2119 r) (* 0.6807 g) (* 0.1074 b)) (/ 1 3.0)))
               (s (expt (+ (* 0.0883 r) (* 0.2817 g) (* 0.6300 b)) (/ 1 3.0))))
    (list (+ (* 0.2105 l) (* 0.7936 m) (* -0.0041 s))
          (+ (* 1.9780 l) (* -2.4286 m) (* 0.4506 s))
          (+ (* 0.0259 l) (* 0.7828 m) (* -0.8087 s)))))

(defun fth-test--distance (theme a b)
  "Return how different the colors A and B of THEME look, black and white being 100."
  (* 100 (sqrt (apply #'+ (cl-mapcar (lambda (x y) (expt (- x y) 2))
                                     (fth-test--oklab (fth-test--color theme a))
                                     (fth-test--oklab (fth-test--color theme b)))))))

(ert-deftest fth-test-distance ()
  "Colors that are to be told apart look different enough."
  (skip-unless fth-test--usable)
  (dolist (theme fth-test--themes)
    (cl-loop for (a . rest) on '(fg-main comment keyword fnname string type variable
                                         builtin regexp)
             do (dolist (b rest)
                  (should (equal (list theme a b (>= (fth-test--distance theme a b) 7.5))
                                 (list theme a b t)))))
    (dolist (behind '(bg-main bg-hl-line))
      (should (equal (list theme behind
                           (>= (fth-test--distance theme 'bg-region behind) 8))
                     (list theme behind t))))))

(ert-deftest fth-test-faces ()
  "Text in any face of the themes has a contrast of 7:1 (WCAG AAA).
What is quiet has 4.5:1 (WCAG AA), and the selection 6:1."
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
                  (ratio (modus-themes-contrast fg bg))
                  (least (cond ((equal fg (fth-test--color theme 'fg-quiet)) 4.5)
                               ((equal bg (fth-test--color theme 'bg-region)) 6)
                               (t 7))))
             ;; Alike they are a swatch, as of the terminal, or meant to hide.
             (when (and (< ratio least) (not (equal fg bg)))
               (push (cons face ratio) low)))))
       specs)
      (should (equal (list theme low) (list theme nil))))))

(ert-deftest fth-test-palette ()
  "Code, and the marks in it, stay legible on all that lies behind code."
  (skip-unless fth-test--usable)
  (dolist (theme fth-test--themes)
    (let ((color (lambda (name) (fth-test--color theme name))))
      (dolist (text '(fg-main fg-dim builtin comment constant docstring fnname keyword
                              preprocessor property regexp string type variable
                              err warning info fg-link cursor fg-line-number-inactive
                              fg-term-black-bright red green yellow blue magenta cyan))
        (dolist (behind (append '(bg-main bg-dim bg-hl-line bg-bar)
                                (unless (eq text 'fg-line-number-inactive)
                                  '(bg-region bg-completion bg-added bg-removed bg-changed
                                              bg-added-refine bg-removed-refine))))
          (let ((ratio (modus-themes-contrast (funcall color text) (funcall color behind)))
                (least (cond ((eq text 'fg-line-number-inactive) 4.5)
                             ((eq behind 'bg-region) 6)
                             (t 7))))
            (should (equal (list theme text behind (>= ratio least))
                           (list theme text behind t)))))))))

(ert-deftest fth-test-faces-win ()
  "What `fate-themes-faces' says is not lost to what Modus says."
  (skip-unless fth-test--usable)
  (dolist (theme fth-test--themes)
    (let ((specs (fth-test--specs theme)))
      (should-not (fth-test--attribute specs 'font-lock-type-face :inherit))
      (should-not (plist-get (gethash 'mode-line specs) :box)))))

;;; test-fate-themes.el ends here
