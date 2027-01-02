;;; fate-themes.el --- What the Fate themes share        -*- lexical-binding: t; -*-

;; Author: Binbin Ye

;;; Commentary:

;; `fate-ink' (near black) and `fate-slate' (dark slate), and their light
;; counterparts `fate-paper' (near white) and `fate-mist' (pale slate), stand on
;; top of the Modus themes: this is a palette of theirs with other values, so every
;; package they style is styled here as well, plus the faces of what they do
;; not know: lsp-bridge, acm, codediff and the packages in user-lisp/.
;;
;; The colours follow five rules:
;;
;; - Blue is for "here" and "on": cursor, prompt, matches, headings, keys.
;;   Red and green only say how something stands.
;; - Yellow is an accent, for what the language gives: numbers, constants,
;;   builtins and the preprocessor, some of which any code has; and for the
;;   hash of a commit.  Not for types, which are everywhere in typed code.  It
;;   is softer than the yellow of warnings, which are waves or icons besides.
;;   On a light background it is a brown, to be legible.
;;   Behind text it is the match one is at, among those in blue.
;; - Code, comments and messages have a contrast of 7:1 or more (WCAG AAA) on
;;   every background that text gets, the diffs included.  Two things have
;;   less: the selection, 6:1, so that it stands out from the current line; and
;;   `fg-quiet', 4.5:1 (WCAG AA), for line numbers and the mode lines of other
;;   windows, which are not to compete with the code.
;; - Colours of code, and the selection and the current line, are a distance
;;   apart.  On a light background, where 7:1 leaves dark colours only, they
;;   differ in lightness as well as in hue.
;;   .github/test-fate-themes.el holds the themes to this and the above.
;; - What marks text is told apart by hue and by shape: errors and warnings
;;   are waves in red and yellow, spelling is magenta dots, prose is blue
;;   dashes.

;;; Code:

(require 'cl-lib)
(require 'modus-themes)

(defconst fate-themes--dark
  '(;; Text
    (red "#fea69d")
    (red-warmer "#ffa695")
    (red-cooler "#ffa4a8")
    (red-faint "#fea694")
    (red-intense "#fea6a0")
    (green "#64d290")
    (green-warmer "#86d133")
    (green-cooler "#38d684")
    (green-faint "#88ca9f")
    (green-intense "#44df44")
    (yellow "#d3bf46")
    (yellow-warmer "#fec43f")
    (yellow-cooler "#e4b47f")
    (yellow-faint "#d6b984")
    (yellow-intense "#efef00")
    (blue "#74c4ff")
    (blue-warmer "#9abeff")
    (blue-cooler "#59c8ff")
    (blue-faint "#92c1fe")
    (blue-intense "#91c0ff")
    (magenta "#feacd0")
    (magenta-warmer "#ff9aef")
    (magenta-cooler "#c3b2fe")
    (magenta-faint "#d4b0ea")
    (magenta-intense "#ff99fd")
    (cyan "#00d3d0")
    (cyan-warmer "#4ae2f0")
    (cyan-cooler "#6ae4b9")
    (cyan-faint "#bde5f9")
    (cyan-intense "#00eff0")
    (rust "#ffa68c")
    (gold "#e4b47f")
    (yellow-soft "#eccb7a")
    (sky "#9ad4f5")
    (olive "#a7c97a")
    (slate "#8cc6d6")
    (indigo "#b0bafc")
    (maroon "#f8a4cd")
    (pink "#e1add1")
    (fg-dim "#babec3")

    ;; Behind text
    (bg-red-intense "#823239")
    (bg-green-intense "#025931")
    (bg-yellow-intense "#5a4b03")
    (bg-blue-intense "#1d4d87")
    (bg-magenta-intense "#6e3871")
    (bg-cyan-intense "#025463")
    (bg-red-subtle "#4e151b")
    (bg-green-subtle "#11341f")
    (bg-yellow-subtle "#342b05")
    (bg-blue-subtle "#182d47")
    (bg-magenta-subtle "#3a223b")
    (bg-cyan-subtle "#01323c")
    (bg-red-nuanced "#2a1515")
    (bg-green-nuanced "#0d2114")
    (bg-yellow-nuanced "#211b07")
    (bg-blue-nuanced "#101c2c")
    (bg-magenta-nuanced "#241625")
    (bg-cyan-nuanced "#042026")
    (bg-completion       "#202c46")
    (bg-hover            "#2c3d5d")
    (bg-hover-secondary  "#3a223b")
    (bg-added            "#0f2a1a")
    (bg-added-faint      "#0a1d12")
    (bg-added-refine     "#0f3620")
    (bg-changed          "#182d47")
    (bg-changed-faint    "#101c2c")
    (bg-changed-refine   "#2c3d5d")
    (bg-removed          "#33141a")
    (bg-removed-faint    "#2a0d0f")
    (bg-removed-refine   "#51151c")
    (bg-paren-match      "#2c3d5d")
    (bg-paren-expression "#241625")

    ;; Marks under text.  lsp-bridge writes its tooltips in these colors, so
    ;; they have to be legible.
    (underline-err "#ff525b")
    (underline-warning "#e8cf23")
    (underline-note "#30aff8")
    (underline-spell "#e472dc"))
  "The colors of the dark Fate themes.")

(defconst fate-themes--light
  '(;; Text
    (red "#91000c")
    (red-warmer "#8c1201")
    (red-cooler "#900022")
    (red-faint "#8b1501")
    (red-intense "#8c0c1b")
    (green "#00502b")
    (green-warmer "#2c4e00")
    (green-cooler "#01502b")
    (green-faint "#015104")
    (green-intense "#015204")
    (yellow "#594101")
    (yellow-warmer "#6a3900")
    (yellow-cooler "#643d02")
    (yellow-faint "#5b4103")
    (yellow-intense "#484803")
    (blue "#113aa7")
    (blue-warmer "#2f3b98")
    (blue-cooler "#0036b5")
    (blue-faint "#144097")
    (blue-intense "#123f98")
    (magenta "#890255")
    (magenta-warmer "#810276")
    (magenta-cooler "#5b1da9")
    (magenta-faint "#622e7c")
    (magenta-intense "#7e0280")
    (cyan "#014e4b")
    (cyan-warmer "#034d53")
    (cyan-cooler "#024f3a")
    (cyan-faint "#054b64")
    (cyan-intense "#034e4f")
    (rust "#832300")
    (gold "#643d02")
    (yellow-soft "#693a03")
    (sky "#01487a")
    (olive "#344d00")
    (slate "#034c5b")
    (indigo "#393a92")
    (maroon "#860a59")
    (pink "#6f2c5f")
    (fg-dim "#424649")

    ;; Code, where the colors above are too much alike
    (variable "#043b2d")
    (property "#043b2d")
    (regexp "#56011e")

    ;; Behind text
    (bg-red-intense "#feb9b8")
    (bg-green-intense "#a4dfaf")
    (bg-yellow-intense "#e8cd62")
    (bg-blue-intense "#aed1fe")
    (bg-magenta-intense "#ecbaef")
    (bg-cyan-intense "#85ddf3")
    (bg-red-subtle "#ffd8d7")
    (bg-green-subtle "#cfecd3")
    (bg-yellow-subtle "#ece3c2")
    (bg-blue-subtle "#d1e5ff")
    (bg-magenta-subtle "#f3d9f4")
    (bg-cyan-subtle "#c2ebf6")
    (bg-red-nuanced "#feebeb")
    (bg-green-nuanced "#e7f4e9")
    (bg-yellow-nuanced "#f4f0e1")
    (bg-blue-nuanced "#e7f1fe")
    (bg-magenta-nuanced "#f7ecf8")
    (bg-cyan-nuanced "#e2f4f9")
    (bg-completion "#d1e3fb")
    (bg-hover "#bed8fa")
    (bg-hover-secondary "#f1daf2")
    (bg-added "#d5f5de")
    (bg-added-faint "#e1f8e8")
    (bg-added-refine "#baefc4")
    (bg-changed "#d9eafc")
    (bg-changed-faint "#e5f1fc")
    (bg-changed-refine "#c1dcfa")
    (bg-removed "#fee2e1")
    (bg-removed-faint "#feeaea")
    (bg-removed-refine "#fed4d4")
    (bg-paren-match "#b7d4f9")
    (bg-paren-expression "#f5e8f8")

    ;; Marks under text
    (underline-err red-cooler)
    (underline-warning yellow)
    (underline-note blue-cooler)
    (underline-spell magenta))
  "The colors of the light Fate themes.")

(defconst fate-themes--shared
  '(;; Diffs
    (bg-added-fringe     "#349d62")
    (fg-added            green)
    (fg-added-intense    green)
    (bg-changed-fringe   "#478ebc")
    (fg-changed          fg-main)
    (fg-changed-intense  blue-cooler)
    (bg-removed-fringe   "#ce5057")
    (fg-removed          red-cooler)
    (fg-removed-intense  red-cooler)
    (fg-alt              cyan-faint)

    ;; What programs print as bright black is text to read all the same
    (fg-term-black-bright fg-dim)
    (bg-term-black-bright fg-dim)

    ;; Chrome: surfaces told apart by shade, without lines
    (fringe bg-main)
    (bg-line-number-inactive unspecified)
    (bg-line-number-active bg-hl-line)
    (fg-line-number-inactive fg-quiet)
    (fg-line-number-active blue-cooler)
    (bg-mode-line-active bg-bar)
    (bg-mode-line-inactive bg-bar)
    (fg-mode-line-inactive fg-quiet)
    (border-mode-line-active border)
    (border-mode-line-inactive border)
    (modeline-err err)
    (modeline-warning warning)
    (modeline-info info)
    (bg-tab-bar bg-dim)
    (bg-tab-current bg-main)
    (bg-tab-other bg-dim)
    (bg-popup bg-dim)
    (bg-diff-context bg-main)
    (cursor blue-cooler)
    (keybind blue-cooler)
    (name magenta)
    (identifier yellow-soft)
    (fg-prompt blue-cooler)
    (fg-link blue-cooler)
    (underline-link border)
    (fg-link-visited magenta-cooler)
    (underline-link-visited border)
    (accent-0 blue-cooler)
    (accent-1 magenta)
    (accent-2 cyan)
    (accent-3 magenta-cooler)
    (fg-completion-match-0 blue-cooler)
    (fg-completion-match-1 magenta)
    (fg-completion-match-2 cyan)
    (fg-completion-match-3 magenta-cooler)
    (bg-active-argument bg-completion)
    (fg-active-argument blue-cooler)
    (bg-active-value bg-completion)
    (fg-active-value blue-cooler)

    ;; State
    (err red-cooler)
    (warning yellow)
    (info green)

    ;; Code
    (builtin yellow-soft)
    (comment fg-dim)
    (constant yellow-soft)
    (number yellow-soft)
    (docstring fg-dim)
    (docmarkup magenta-cooler)
    (fnname magenta)
    (fnname-call magenta)
    (keyword magenta-cooler)
    (preprocessor yellow-soft)
    (property cyan)
    (rx-construct cyan)
    (string green-faint)
    (escape magenta)
    (regexp rust)
    (property-use property)
    (type sky)
    (variable cyan)
    (variable-use fg-main)

    ;; Search
    (bg-search-current bg-yellow-intense)
    (bg-search-lazy bg-hover)
    (bg-search-static bg-hover)
    (bg-search-replace bg-red-intense)

    ;; Prose and dates
    (fg-heading-1 blue-cooler)
    (fg-heading-0 fg-main)
    (fg-heading-2 magenta-cooler)
    (fg-heading-3 yellow-soft)
    (fg-heading-4 green-faint)
    (fg-heading-5 fg-dim)
    (fg-prose-code cyan)
    (fg-prose-verbatim green-faint)
    (prose-table fg-main)
    ;; Pink is for what is open, as is a file not saved; no heading is pink.
    (prose-todo magenta)
    (prose-done green-faint)
    (prose-tag fg-dim)
    (date-common slate)
    (date-deadline red-cooler)
    (date-scheduled blue-cooler)
    (date-scheduled-subtle fg-dim)
    (rainbow-0 fg-main))
  "What the colors of the Fate themes stand for.")

(defconst fate-themes-faces
  (cl-loop
   for (attributes . faces) in
   '(;; Weight is for keywords, not for types as well.
    ((:foreground ,type) font-lock-type-face)
    ((:foreground ,builtin) font-lock-builtin-face)
    ((:foreground ,fg-dim) font-lock-misc-punctuation-face)
    ((:background ,bg-red-subtle) trailing-whitespace)
    ;; Not as constants: they are half of any XML
    ((:foreground ,string) nxml-attribute-value)

    ;; Chrome
    ((:background ,bg-bar :foreground ,fg-main) mode-line)
    ((:inherit mode-line) mode-line-active)
    ((:background ,bg-bar :foreground ,fg-quiet) mode-line-inactive)
    ((:background ,bg-hover :foreground ,fg-main) mode-line-highlight)
    ;; A fine cut parts it from the mode line of a window above
    ((:background ,bg-bar :foreground ,fg-main :overline ,bg-main) header-line)
    ((:inherit header-line) header-line-inactive)
    ((:background ,bg-bar :foreground ,fg-main) tab-line)
    ((:inherit tab-line) tab-line-active tab-line-inactive)
    ((:inherit (bold line-number) :background ,bg-hl-line :foreground ,fg-line-number-active)
     line-number-current-line)
    ((:background ,bg-dim :foreground ,fg-main) tooltip)
    ((:background ,bg-dim) fate-panel)
    ((:inherit bold :background ,blue-cooler :foreground ,bg-main) fate-chip)
    ((:inherit bold :background ,magenta :foreground ,bg-main) fate-chip-modified)
    ((:inherit bold :background ,yellow-warmer :foreground ,bg-main) fate-agents-waiting)
    ((:inherit bold :background ,green :foreground ,bg-main) fate-agents-done)
    ((:background ,bg-active :foreground ,fg-dim) fate-chip-inactive)
    ((:background ,bg-bar) doom-modeline-bar doom-modeline-bar-inactive)
    ((:foreground ,fg-dim) doom-modeline-buffer-path doom-modeline-project-dir
     doom-modeline-project-parent-dir doom-modeline-project-root-dir)
    ((:inherit bold :foreground ,blue-cooler) doom-modeline-buffer-modified)
    ((:foreground ,cyan) lsp-bridge-alive-mode-line)
    ((:foreground ,err) lsp-bridge-kill-mode-line)

    ;; Start page
    ((:inherit bold :foreground ,blue-cooler) fate-landing-heading fate-landing-key)

    ;; Dimmed, yet to be read
    ((:foreground ,fg-dim) aw-background-face org-roam-dim focus-unfocused
     markup-meta-hide-face)

    ;; Icons of files are many, and would drown the yellow that means something
    ((:foreground ,fg-dim) nerd-icons-yellow nerd-icons-lyellow nerd-icons-dyellow
     nerd-icons-silver nerd-icons-lsilver all-the-icons-silver all-the-icons-lsilver)

    ;; Dates: a chip is where one is, in time as well
    ((:inherit bold :background ,bg-bar :foreground ,fg-main) calendar-month-header)
    ((:inherit bold :background ,bg-completion :foreground ,blue-cooler) calendar-today)
    ((:inherit fate-chip) org-date-selected org-agenda-date-today
     org-agenda-date-weekend-today)
    ((:inherit bold :foreground ,blue-cooler) org-agenda-current-time)
    ((:background ,bg-completion :foreground ,fg-main) secondary-selection)
    ((:background ,bg-green-subtle :foreground ,fg-main) org-habit-ready-future-face)
    ((:background ,bg-red-intense :foreground ,fg-main) org-habit-overdue-face)
    ((:background ,bg-yellow-subtle :foreground ,fg-main) org-habit-alert-future-face)

    ;; Org: what is open stands out, what is done steps back
    ((:inherit bold :background ,bg-magenta-subtle :foreground ,prose-todo :box (:line-width (4 . -1) :color ,bg-magenta-subtle))
     org-todo)
    ((:weight normal :foreground ,fg-dim) org-headline-done org-checkbox-statistics-todo
     org-checkbox-statistics-done)
    ((:foreground ,fg-dim) org-agenda-done)
    ((:weight normal :foreground ,prose-tag) org-tag)
    ((:inherit (bold modus-themes-fixed-pitch) :foreground ,blue-cooler) org-checkbox)

    ;; Marks under text
    ((:underline (:style dots :color ,underline-spell)) jinx-misspelled)
    ((:underline (:style dashes :color ,underline-note)) flycheck-info)
    ((:foreground ,underline-err) flycheck-fringe-error)
    ((:foreground ,underline-warning) flycheck-fringe-warning)
    ((:foreground ,underline-note) flycheck-fringe-info)
    ((:foreground ,err) flycheck-annotate-error)
    ((:foreground ,warning) flycheck-annotate-warning)
    ((:foreground ,blue-cooler) flycheck-annotate-info)

    ;; Keys
    ((:inherit bold :foreground ,keybind) transient-key-exit transient-key-return
     transient-key-recurse transient-key-stack which-key-special-key-face)
    ((:inherit bold :foreground ,cyan) transient-key-stay)

    ;; Consult
    ((:foreground ,fg-main) consult-file)
    ((:foreground ,fg-dim) consult-async-split marginalia-mode marginalia-modified
     marginalia-size marginalia-date)

    ;; Completion popup
    ((:foreground ,fg-dim :strike-through t) acm-deprecated-face)

    ;; lsp-bridge
    ((:underline (:style wave :color ,err)) lsp-bridge-diagnostics-error-face)
    ((:underline (:style wave :color ,warning)) lsp-bridge-diagnostics-warning-face)
    ((:underline (:style dashes :color ,blue-cooler)) lsp-bridge-diagnostics-info-face)
    ((:underline (:style dashes :color ,fg-dim)) lsp-bridge-diagnostics-hint-face)
    ((:inherit italic :foreground ,fg-dim) lsp-bridge-inlay-hint-face
     lsp-bridge-dart-closing-label-face)
    ((:background ,bg-hover) lsp-bridge-font-lock-flash)
    ((:background ,bg-completion) lsp-bridge-document-highlight-face)
    ((:background ,bg-hover :foreground ,fg-main) lsp-bridge-peek--highlight-symbol-face)
    ((:height 15 :background ,border :extend t) lsp-bridge-peek-border-face)
    ((:inherit fate-chip) lsp-bridge-peek-ace-str-face
     lsp-bridge-ref-font-lock-header-line-edit-mode)
    ((:foreground ,fg-dim) lsp-bridge-ref-font-lock-header-line-text
     lsp-bridge-ref-font-lock-command lsp-bridge-ref-font-lock-line-number
     lsp-bridge-ref-font-lock-column-number lsp-bridge-ref-font-lock-position-splitter)
    ((:inherit bold :foreground ,fg-main) lsp-bridge-ref-font-lock-file)
    ((:background ,bg-search-static :foreground ,fg-main) lsp-bridge-ref-font-lock-match)
    ((:foreground ,err) lsp-bridge-ref-font-lock-diagnostic)
    ((:background ,bg-added-refine :foreground ,fg-main)
     lsp-bridge-ref-font-lock-mark-changed)
    ((:foreground ,err :strike-through t) lsp-bridge-ref-font-lock-mark-deleted)
    ((:foreground ,name) lsp-bridge-ref-font-lock-function-location)

    ;; Diffs, and the packages in user-lisp/
    ((:background ,bg-added-faint :extend t) codediff-added fate-review-added)
    ((:background ,bg-removed-faint :extend t) codediff-removed fate-review-removed)
    ((:background ,bg-added-refine) codediff-added-text fate-review-added-refine)
    ((:background ,bg-removed-refine) codediff-removed-text fate-review-removed-refine)
    ((:background ,bg-dim :foreground ,fg-dim :extend t) codediff-gap)
    ((:underline ,underline-note) codediff-moved)
    ((:background ,bg-hl-line :foreground ,fg-main :extend t) codediff-comment)
    ((:background ,bg-completion :extend t) codediff-comment-range)
    ((:inherit bold :foreground ,fg-main) codediff-comment-author fate-rg-file
     fate-worldtime-title fate-currency-title fate-currency-amount)
    ((:background ,bg-hl-line) magit-section-highlight)
    ((:background ,bg-hl-line :foreground ,fg-dim) magit-diff-hunk-heading
     fate-worldtime-fringe)
    ((:background ,bg-completion :foreground ,fg-main) magit-diff-hunk-heading-highlight
     fate-worldtime-business)
    ((:background ,bg-hl-line :foreground ,fg-main) magit-diff-context-highlight)
    ((:background ,bg-changed-faint :extend t) fate-review-moved)
    ((:background ,bg-hl-line :foreground ,fg-dim :extend t) fate-review-hunk)
    ((:foreground ,blue-cooler) fate-review-news)
    ((:inherit fate-chip) fate-portfolio-tab fate-rg-toggle-on fate-worldtime-selected
     fate-currency-base)
    ((:background ,bg-search-static :foreground ,fg-main) fate-rg-match)
    ((:background ,bg-removed-refine :foreground ,fg-main :strike-through t)
     fate-rg-removed)
    ((:background ,bg-added-refine :foreground ,fg-main) fate-rg-added)
    ((:inherit bold :foreground ,blue-cooler) fate-worldtime-home
     fate-worldtime-day-boundary)
    ((:foreground ,fg-main) fate-worldtime-label fate-worldtime-time)
    ((:foreground ,constant) fate-worldtime-ahead fate-worldtime-behind)
    ((:foreground ,fg-dim) fate-worldtime-neutral))
   ;; `(FACE ((,c ATTRIBUTES...))), for the theme to fill in the colors
   nconc (mapcar (lambda (face) (list '\` (list face (list (cons '(\, c) attributes)))))
                 faces))
  "Faces of the Fate themes, in the form of `modus-themes-faces'.
Written down here as (ATTRIBUTES FACE...).")

(defmacro fate-themes-define (name variant description &rest own)
  "Define the theme NAME with DESCRIPTION.  VARIANT is `dark' or `light'.
Its palette has the entries OWN, then those of its variant and what all Fate
themes share, and the rest from Modus Vivendi or Modus Operandi."
  (declare (indent 2))
  (let ((palette (intern (format "%s-palette" name)))
        (dark (eq variant 'dark)))
    `(progn
       (defconst ,palette
         (seq-uniq (append ',own
                           ,(if dark 'fate-themes--dark 'fate-themes--light)
                           fate-themes--shared
                           ,(if dark 'modus-themes-vivendi-palette
                              'modus-themes-operandi-palette))
                   (lambda (a b) (eq (car a) (car b))))
         ,(format "The palette of `%s'." name))
       (modus-themes-theme ',name 'fate-themes ,description ',variant
                           ',palette nil nil 'fate-themes-faces))))

(provide 'fate-themes)
;;; fate-themes.el ends here
