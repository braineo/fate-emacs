;;; fate-prose-text.el --- What fate-prose sends and what it corrects  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Binbin Ye

;; Author: Binbin Ye
;; Keywords: wp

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

;; The part of fate-prose that works on text alone, without flycheck or
;; the model: it finds the prose of a Markdown or Org buffer and the
;; syntax in it, and turns the model's copy of a piece into
;; corrections.  See fate-prose-lm.el.

;;; Code:

(require 'cl-lib)
(require 'treesit)

(declare-function org-element-map "org-element")
(declare-function org-element-parse-buffer "org-element")
(declare-function org-element-property "org-element-ast")
(declare-function org-element-type "org-element-ast")
(declare-function org-element-contents "org-element-ast")
(defvar org-element-all-objects)
(defvar org-complex-heading-regexp)

(defun fate-prose--cjk-p (char)
  "Return non-nil if CHAR is written without spaces between words."
  (memq (aref char-script-table char) '(han kana)))

(defun fate-prose--tokens (string &optional offset)
  "Return STRING's tokens as a vector of (TEXT START END).
A token is a word, a single Chinese or Japanese character, or a mark;
whitespace separates them and is left out.  START and END are
positions in STRING plus OFFSET."
  (let ((offset (or offset 0))
        (pos 0)
        tokens)
    (while (string-match "[[:alnum:]'’]+\\|[^[:space:]]" string pos)
      (let ((i (match-beginning 0))
            (end (match-end 0)))
        (while (< i end)
          (let ((j (1+ i)))
            (unless (fate-prose--cjk-p (aref string i))
              (while (and (< j end) (not (fate-prose--cjk-p (aref string j))))
                (cl-incf j)))
            (push (list (substring string i j) (+ offset i) (+ offset j)) tokens)
            (setq i j)))
        (setq pos end)))
    (vconcat (nreverse tokens))))

;; What is not prose is found by the parsers, as code is in an editor:
;; a piece of syntax is left alone, but for the prose it holds, such as
;; the text of a link or of emphasis.

(defconst fate-prose--markdown-prose
  '(("emphasis") ("strong_emphasis") ("strikethrough")
    ("link_text") ("image_description")
    ("inline_link" . "link_text") ("full_reference_link" . "link_text")
    ("collapsed_reference_link" . "link_text") ("shortcut_link" . "link_text")
    ("image" . "image_description"))
  "Markdown's inline nodes that hold prose, each with the child that does.
A node with no such child holds prose between the syntax it is made of,
as emphasis does between its delimiters.  Any other node is syntax.")

(defconst fate-prose--markdown-text
  (rx (or (seq (or "http" "https" "ftp") "://"
               (+ (not (any space "<>()[]\"")))
               ;; a full stop or comma after it ends the sentence
               (not (any space "<>()[]\".,:;!?")))
          (seq "\\(" (*? anything) "\\)")
          (seq "\\[" (*? anything) "\\]")))
  "Syntax that Markdown's parser leaves as text: a bare URL, which a
renderer links, and math between \\( \\) or \\[ \\], which MathJax reads.")

(defun fate-prose--markdown-syntax (beg end)
  "Return (START . STOP) of the syntax that is not prose between BEG and END."
  (let ((offset (1- beg))
        spans)
    (cl-labels
        ((syntax (from to)
           (when (< from to)
             (push (cons (+ offset from) (+ offset to)) spans)))
         (walk (node)
           (let* ((prose (assoc (treesit-node-type node) fate-prose--markdown-prose))
                  (text (and (cdr prose)
                             (seq-find (lambda (child)
                                         (equal (treesit-node-type child) (cdr prose)))
                                       (treesit-node-children node t)))))
             (cond
              ;; [^1] is a footnote's marker, not a link
              ((or (not prose)
                   (string-prefix-p "[^" (treesit-node-text node t)))
               (syntax (treesit-node-start node) (treesit-node-end node)))
              ;; a link around its text
              (text
               (syntax (treesit-node-start node) (treesit-node-start text))
               (syntax (treesit-node-end text) (treesit-node-end node))
               (walk text))
              (t (mapc #'walk (treesit-node-children node t)))))))
      ;; Not `treesit-parse-string': the garbage collector kills the buffer
      ;; that one hides, `kill-buffer-hook' with it, and Emacs may crash.
      (let ((text (buffer-substring-no-properties beg end)))
        (with-temp-buffer
          (insert text)
          (mapc #'walk (treesit-node-children
                        (treesit-parser-root-node
                         (treesit-parser-create 'markdown-inline))
                        t)))))
    (save-excursion
      (goto-char beg)
      (let ((case-fold-search nil))
        (while (re-search-forward fate-prose--markdown-text end t)
          (push (cons (match-beginning 0) (match-end 0)) spans))))
    spans))

(defun fate-prose--org-syntax (data)
  "Return (START . STOP) of the syntax that is not prose in Org's DATA.
DATA is an element, or a headline's title."
  (apply
   #'append
   (org-element-map data org-element-all-objects
    (lambda (object)
      (let ((beg (org-element-property :begin object))
            (end (- (org-element-property :end object)
                    (or (org-element-property :post-blank object) 0)))
            (contents-beg (org-element-property :contents-begin object))
            (contents-end (org-element-property :contents-end object)))
        (if contents-beg
            ;; its markup, around the prose it holds
            (list (cons beg contents-beg) (cons contents-end end))
          (list (cons beg end))))))))

(defun fate-prose--markdown-ranges ()
  "Return (BEG END KIND SYNTAX) of each piece of prose in Markdown.
KIND is a key of `fate-prose-lm--kinds'; the title is the one in the
front matter.  SYNTAX is where in it there is syntax that is not prose."
  ;; A parser of our own works in `markdown-mode' too, and its
  ;; paragraphs leave out code blocks and tables.
  (cl-loop
   for (kind . node) in (treesit-query-capture
                         (treesit-parser-create 'markdown)
                         '((paragraph) @p (pipe_table_cell) @p
                           (atx_heading) @h
                           (minus_metadata) @m (plus_metadata) @m))
   for beg = (treesit-node-start node)
   for end = (treesit-node-end node)
   for range = (pcase kind
                 ('h (list beg end 'heading))
                 ('m (save-excursion
                       (goto-char beg)
                       (when (let ((case-fold-search t))
                               (re-search-forward "^title[ \t]*[:=].*$" end t))
                         (list (match-beginning 0) (match-end 0) 'title))))
                 (_ (list beg end
                          (cond ((equal (treesit-node-type node) "pipe_table_cell")
                                 'cell)
                                ((equal (treesit-node-type (treesit-node-parent node))
                                        "list_item")
                                 'item)
                                ;; underlined with === or ---: the text
                                ;; goes alone, as the underline must
                                ;; match its length
                                ((equal (treesit-node-type (treesit-node-parent node))
                                        "setext_heading")
                                 'heading)
                                (t 'paragraph)))))
   when range
   collect (append range (list (fate-prose--markdown-syntax
                                (nth 0 range) (nth 1 range))))))

(defun fate-prose--org-ranges ()
  "Return (BEG END KIND SYNTAX) of each piece of prose in Org.
KIND is a key of `fate-prose-lm--kinds'; the title is #+TITLE.  SYNTAX is
where in it there is syntax that is not prose."
  ;; ponytail: parses the whole buffer on every check, which is quick
  ;; for notes and posts; use `org-element-cache' if a big file lags.
  (org-element-map (org-element-parse-buffer)
      '(paragraph table-cell headline keyword)
    (lambda (element)
      (save-excursion
        (goto-char (org-element-property :begin element))
        (pcase (org-element-type element)
          ('headline
           ;; the title alone: the model takes the stars for Markdown's
           ;; bold and closes them, and the keyword and tags are not prose
           (let ((case-fold-search nil))
             (when (and (looking-at org-complex-heading-regexp) (match-end 4))
               (list (match-beginning 4) (match-end 4) 'heading
                     (fate-prose--org-syntax
                      (org-element-property :title element))))))
          ('keyword
           (when (equal (org-element-property :key element) "TITLE")
             (list (point) (line-end-position) 'title nil)))
          ('table-cell
           (when-let* ((beg (org-element-property :contents-begin element)))
             (list beg (org-element-property :contents-end element) 'cell
                   (fate-prose--org-syntax (org-element-contents element)))))
          (_
           (list (org-element-property :contents-begin element)
                 (org-element-property :contents-end element)
                 (if (eq (org-element-type (org-element-property :parent element))
                         'item)
                     'item
                   'paragraph)
                 (fate-prose--org-syntax element))))))))

(defun fate-prose--blanked (beg end syntax)
  "Return the text between BEG and END with a space for each character of SYNTAX.
SYNTAX is a list of (START . STOP).  The offsets of the rest are kept."
  ;; In a vector: a string takes no other character for a non-ASCII one.
  (let ((chars (string-to-vector (buffer-substring-no-properties beg end))))
    (pcase-dolist (`(,sbeg . ,send) syntax)
      (cl-loop for i from (max sbeg beg) below (min send end)
               do (aset chars (- i beg) ?\s)))
    (concat chars)))

(defun fate-prose--pieces ()
  "Return (BEG END KIND SYNTAX) for each piece of prose in the buffer.
A paragraph, table cell, list item, heading or title is one; KIND says
which, a key of `fate-prose-lm--kinds'.  SYNTAX is where in it there is
syntax that is not prose."
  (cl-loop
   for (beg end kind syntax) in (if (derived-mode-p 'org-mode)
                                    (fate-prose--org-ranges)
                                  (fate-prose--markdown-ranges))
   for prose = (fate-prose--blanked beg end syntax)
   for tokens = (fate-prose--tokens prose)
   ;; a word or two is a label, not a sentence, and code or math
   ;; alone is not prose; a title of two words can still be wrong
   when (if (memq kind '(heading title))
            (>= (cl-count-if (lambda (token) (string-match-p "[[:alnum:]]" (car token)))
                             tokens)
                2)
          (length> tokens 3))
   collect (list beg end kind syntax)))

;;;; Diff

;; The corrections are what a diff of the text and the model's copy of
;; it finds.  A plain diff finds where they differ, then each region is
;; aligned and split into corrections in the manner of ERRANT, which
;; grammar-correction research uses to compare a sentence with its
;; correction (Bryant, Felice and Briscoe, 2017).

(defun fate-prose--lcs-table (a b)
  "Return the table of what the sequences A and B have in common.
Row I, column J holds the length of the longest subsequence that A
from I on and B from J on have in common."
  (let* ((n (length a))
         (m (length b))
         (table (make-vector (1+ n) nil)))
    (dotimes (i (1+ n))
      (aset table i (make-vector (1+ m) 0)))
    (cl-loop for i from (1- n) downto 0 do
             (cl-loop for j from (1- m) downto 0 do
                      (aset (aref table i) j
                            (if (equal (elt a i) (elt b j))
                                (1+ (aref (aref table (1+ i)) (1+ j)))
                              (max (aref (aref table (1+ i)) j)
                                   (aref (aref table i) (1+ j)))))))
    table))

(defun fate-prose--regions (old new)
  "Return where the vectors of words OLD and NEW differ.
Each region is (I0 I1 J0 J1): OLD's words I0 to I1 became NEW's J0 to
J1."
  (let ((table (fate-prose--lcs-table old new))
        (n (length old))
        (m (length new))
        (i 0)
        (j 0)
        regions)
    (cl-flet ((done () (and (= i n) (= j m)))
              (same () (and (< i n) (< j m) (equal (aref old i) (aref new j))))
              (in-common (i j) (aref (aref table i) j)))
      (while (not (done))
        (if (same)
            (setq i (1+ i) j (1+ j))
          (let ((i0 i) (j0 j))
            (while (not (or (done) (same)))
              ;; drop OLD's word or take NEW's, whichever leaves more
              ;; in common
              (if (and (< i n)
                       (or (= j m) (>= (in-common (1+ i) j) (in-common i (1+ j)))))
                  (setq i (1+ i))
                (setq j (1+ j))))
            (push (list i0 i j0 j) regions)))))
    (nreverse regions)))

(defun fate-prose--join (regions)
  "Join the REGIONS that have a single word between them.
Two words that swap places differ in two regions, one on each side of
the word they share, which joined are one swap."
  (let (joined)
    (pcase-dolist (`(,i0 ,i1 ,j0 ,j1) regions)
      (pcase (car joined)
        ((and `(,pi0 ,pi1 ,pj0 ,pj1)
              (guard (and (= (- i0 pi1) 1) (= (- j0 pj1) 1))))
         (setcar joined (list pi0 i1 pj0 j1)))
        (_ (push (list i0 i1 j0 j1) joined))))
    (nreverse joined)))

(defun fate-prose--similarity (a b)
  "Return how alike the words A and B are, from 0 to 1, case aside.
It is the share of their letters in common, as Python's difflib rates
two strings and ERRANT two words."
  (let ((a (downcase a))
        (b (downcase b)))
    (if (equal a b)
        1.0
      (/ (* 2.0 (aref (aref (fate-prose--lcs-table a b) 0) 0))
         (+ (length a) (length b))))))

(defun fate-prose--align (old new)
  "Align the vectors of words OLD and NEW, and return the steps.
Each step is (OP I J): OP is `match', `sub', `ins', `del' or `swap',
and I and J are where it starts in OLD and NEW.  As in ERRANT, this is
the Damerau-Levenshtein distance with a substitution that costs less
the more alike the two words are, so that a misspelt word is paired
with its correction and not with the word next to it."
  (let* ((n (length old))
         (m (length new))
         ;; row I, column J: (COST . OP), the cheapest way to turn OLD's
         ;; first I words into NEW's first J, and its last step
         (table (make-vector (1+ n) nil)))
    (dotimes (i (1+ n))
      (aset table i (make-vector (1+ m) nil)))
    (cl-flet ((cost (i j) (car (aref (aref table i) j)))
              (cheapest (&rest choices)
                ;; on a tie the first, so a match beats a substitution
                (seq-reduce (lambda (best choice)
                              (if (and choice (or (null best) (< (car choice) (car best))))
                                  choice
                                best))
                            choices nil)))
      (dotimes (i (1+ n))
        (dotimes (j (1+ m))
          (aset (aref table i) j
                (if (= 0 i j)
                    (cons 0 nil)
                  (cheapest
                   (and (> i 0) (> j 0)
                        (equal (aref old (1- i)) (aref new (1- j)))
                        (cons (cost (1- i) (1- j)) 'match))
                   (and (> i 1) (> j 1)
                        (equal (aref old (- i 1)) (aref new (- j 2)))
                        (equal (aref old (- i 2)) (aref new (- j 1)))
                        (cons (1+ (cost (- i 2) (- j 2))) 'swap))
                   ;; just under a deletion and an insertion, for the
                   ;; least alike
                   (and (> i 0) (> j 0)
                        (cons (+ (cost (1- i) (1- j))
                                 (* 1.99 (- 1 (fate-prose--similarity
                                               (aref old (1- i)) (aref new (1- j))))))
                              'sub))
                   (and (> i 0) (cons (1+ (cost (1- i) j)) 'del))
                   (and (> j 0) (cons (1+ (cost i (1- j))) 'ins))))))))
    (let ((i n) (j m) steps)
      (while (> (+ i j) 0)
        (let ((op (cdr (aref (aref table i) j))))
          (pcase-exhaustive op
            ('swap (setq i (- i 2) j (- j 2)))
            ((or 'match 'sub) (setq i (1- i) j (1- j)))
            ('del (setq i (1- i)))
            ('ins (setq j (1- j))))
          (push (list op i j) steps)))
      steps)))

(defun fate-prose--split (steps old new)
  "Group the alignment STEPS of OLD and NEW into corrections.
Each is (I0 I1 J0 J1), as `fate-prose--regions' gives them.  As
ERRANT merges, a misspelling, an inflection or a change of case, a
substitution of a word much like the one it replaces, is a
correction of its own, and so is a swap; words added, removed or
replaced by unlike ones next to each other are one correction.  So are
neighbours that spell the same without spaces, as \"more over\" and
\"moreover\" do."
  (let (corrections open)
    (pcase-dolist (`(,op ,i ,j) steps)
      (pcase op
        ('match (setq open nil))
        ((or 'swap
             (and 'sub (guard (>= (fate-prose--similarity (aref old i) (aref new j))
                                  0.5))))
         (let ((width (if (eq op 'swap) 2 1)))
           (push (setq open (list i (+ i width) j (+ j width))) corrections)))
        (_
         (unless open
           (push (setq open (list i i j j)) corrections))
         (unless (eq op 'ins) (setf (nth 1 open) (1+ i)))
         (unless (eq op 'del) (setf (nth 3 open) (1+ j))))))
    (let (merged)
      (pcase-dolist (`(,i0 ,i1 ,j0 ,j1) (nreverse corrections))
        (pcase (car merged)
          ((and `(,pi0 ,pi1 ,pj0 ,pj1)
                (guard (and (= pi1 i0) (= pj1 j0)
                            (string-equal-ignore-case
                             (apply #'concat (append (seq-subseq old pi0 i1) nil))
                             (apply #'concat (append (seq-subseq new pj0 j1) nil))))))
           (setcar merged (list pi0 i1 pj0 j1)))
          (_ (push (list i0 i1 j0 j1) merged))))
      (nreverse merged))))

(defun fate-prose--edit (old new correction i0 i1 j0 j1)
  "Return (START STOP SUGGESTION) for a correction in the buffer.
OLD's tokens I0 to I1 become NEW's J0 to J1: OLD and NEW are vectors of
tokens, and NEW's are in CORRECTION."
  ;; A word only added or only taken out is shown with the word before
  ;; it, which also brings the space between them along.
  (when (or (= i0 i1) (= j0 j1))
    (if (and (> i0 0) (> j0 0))
        (setq i0 (1- i0) j0 (1- j0))
      (setq i1 (1+ i1) j1 (1+ j1))))
  (when (and (< i0 i1) (<= i1 (length old)) (<= j1 (length new)))
    (list (nth 1 (aref old i0))
          (nth 2 (aref old (1- i1)))
          (if (= j0 j1)
              ""
            (replace-regexp-in-string
             "[ \t\n]+" " "
             (substring correction (nth 1 (aref new j0)) (nth 2 (aref new (1- j1)))))))))

(defun fate-prose--wanted-p (edit kind syntax)
  "Return non-nil if EDIT, (START STOP SUGGESTION), is a correction to make.
KIND is the kind of text it is in, and SYNTAX is where in it there is
syntax that is not prose."
  (pcase-let ((`(,start ,stop ,suggestion) edit))
    (let ((text (buffer-substring-no-properties start stop)))
      (not (or
            ;; gemma spells a symbol out, an arrow as $\rightarrow$,
            ;; whatever it is told
            (and (not (string-match-p "[[:alnum:]]" text))
                 (string-match-p "[[:alnum:]]" suggestion))
            ;; and corrects code, URLs and markup
            (cl-some (pcase-lambda (`(,sbeg . ,send))
                       (and (< start send) (< sbeg stop)))
                     syntax)
            ;; and puts a heading in title case, however it is told: the
            ;; case of a heading is its writer's choice
            (and (memq kind '(heading title))
                 (string-equal-ignore-case text suggestion)))))))

(defun fate-prose--edits (beg end correction kind syntax)
  "Return (START STOP SUGGESTION) for each change CORRECTION makes.
CORRECTION is the model's copy of the text of KIND between BEG and END,
and SYNTAX is where in it there is syntax that is not prose."
  (let* ((old (fate-prose--tokens (buffer-substring-no-properties beg end) beg))
         (new (fate-prose--tokens correction))
         (old-words (vconcat (mapcar #'car old)))
         (new-words (vconcat (mapcar #'car new)))
         (regions (fate-prose--regions old-words new-words)))
    ;; Rewriting most of it is an answer to the text or a paraphrase
    ;; of it, not a correction.
    (unless (> (* 2 (cl-loop for (i0 i1) in regions sum (- i1 i0)))
               (length old))
      (cl-loop
       for (i0 i1 j0 j1) in (fate-prose--join regions)
       for old-part = (seq-subseq old-words i0 i1)
       for new-part = (seq-subseq new-words j0 j1)
       nconc (cl-loop
              for (a0 a1 b0 b1) in (fate-prose--split
                                    (fate-prose--align old-part new-part)
                                    old-part new-part)
              for edit = (fate-prose--edit old new correction
                                           (+ i0 a0) (+ i0 a1) (+ j0 b0) (+ j0 b1))
              when (and edit (fate-prose--wanted-p edit kind syntax))
              collect edit)))))

(defun fate-prose--answer (response paragraph)
  "Return the correction in RESPONSE for PARAGRAPH, or nil if it has none."
  (let ((correction (string-trim
                     (replace-regexp-in-string "</?text>" "" response))))
    (unless (or (string-empty-p correction)
                ;; the same text but for spacing
                (equal (mapcar #'car (fate-prose--tokens correction))
                       (mapcar #'car (fate-prose--tokens paragraph))))
      correction)))

(provide 'fate-prose-text)
;;; fate-prose-text.el ends here
