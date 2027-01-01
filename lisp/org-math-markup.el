;;; org-math-markup.el --- Maths that reads our links, tooltips, and Org's markup  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, blocks, convenience
;; URL: https://alhassy.com/org-special-block-extras

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A math block's maths, and inline maths, read our links and Org's markup as LaTeX; by way of example,
;;
;;     red:x + [[tooltip:y][the unknown]] + *z* + w[fn::a tip]   ↦   {\color{red}x} + \class{tooltip …}{y} + \boldsymbol{z} + …
;;
;; An ATOM ---a {group}, a \command{with}{arguments}, a word, else one character--- is what red:ATOM colors and what
;; ATOM[fn::TIP] hovers TIP over.  See `org--math-markup', and `org--math-inline' for $…$ in prose.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'cl-lib)
(require 'dash)
(require 'org-defblock)
(require 'org-markup-links)
(require 'org-braced-links)
(require 'org-code-markup)
(require 'org-interpret)

(declare-function org--tooltip-template "org-links")
(declare-function org--latex-margin-note "org-margin-blocks")
(defvar org--docs)
(defvar org--docs-from-libraries)

(defconst org--math-delimited-re "\\`\\(\\$\\$?\\|\\\\[[(]\\)\\(\\(?:.\\|\n\\)*\\)\\(\\$\\$?\\|\\\\[])]\\)\\'"
  "Maths with its delimiters: $…$, $$…$$, \\(…\\), or \\[…\\]; group 1 opens it, group 2 is its inside, and group 3
closes it.  A bare LaTeX command, such as \\ref{x}, Org also calls a fragment, yet matches not.")

(defun org--span-at (pos spans &optional end)
  "Returns the first of SPANS, each a list (BEGIN END …), that POS lies within, BEGIN ≤ POS < END; else nil.
END, if given, reads a span's end in place of its second item; e.g., for a hint's (REL BRACE END),
(-partial #\='nth 2)."
  (--first (and (<= (car it) pos) (< pos (funcall (or end #'cadr) it))) spans))

;;;; Atoms ---what red:ATOM colors, and what an ATOM[fn::…] tip hovers over

(defconst org--math-syntax
  (let ((s (make-syntax-table)))
    (modify-syntax-entry ?{ "(}" s)
    (modify-syntax-entry ?} "){" s)
    ;; A $ delimits maths, as in a hint's $red:x$; in the standard table it is a symbol's, whence “$red” would be one.
    (modify-syntax-entry ?$ "." s)
    ;; So do Org's markers, whence *red:x* is a bold red x.
    (dolist (marker '(?* ?/ ?+ ?= ?~)) (modify-syntax-entry marker "." s))
    s)
  "Braces are parentheses, so a {group} is a sexp; as in the standard table, \\ escapes, so \\{ is no brace; a $ delimits.")

(defconst org--math-sizers
  '("big" "Big" "bigg" "Bigg" "bigl" "bigr" "Bigl" "Bigr" "biggl" "biggr" "Biggl" "Biggr" "middle")
  "The commands that size the delimiter after them, which is so part of their atom; e.g., \\big(.")

(defun org--math-skip-delimiter ()
  "Move past the delimiter at point: a \\command such as \\langle, an escaped \\{, or a character such as (."
  (when (looking-at "\\\\[[:alpha:]]+\\|\\\\.\\|[^[:space:]]") (goto-char (match-end 0))))

(defun org--math-atom-end ()
  "↦ the end of the TeX atom at point, else nil: a {group}; \\left(…\\right); a \\command{with}{arguments}, or a
sizer with its delimiter; a word; else one character.  E.g., at “\\frac{a}{b} + c”, the end of \\frac{a}{b}."
  (save-excursion
    (with-syntax-table org--math-syntax
      (let ((start (point)))
        (cond ((eq (char-after) ?{) (forward-sexp))
              ;; \left( … \right) is one atom: an atom of \left( alone is an error.
              ((looking-at "\\\\left\\b")
               (let ((depth 0))
                 (while (and (re-search-forward "\\\\\\(left\\|right\\)\\b" nil t)
                             (< 0 (cl-incf depth (if (equal (match-string 1) "left") 1 -1)))))
                 (org--math-skip-delimiter)))
              ((looking-at "\\\\\\([[:alpha:]]+\\)")
               (goto-char (match-end 0))
               (if (member (match-string 1) org--math-sizers)
                   (org--math-skip-delimiter)
                 (while (eq (char-after) ?{) (forward-sexp))))
              ((looking-at "[[:alnum:]]+") (goto-char (match-end 0)))
              ((looking-at "[^][:space:]{}\\\\]") (forward-char)))
        (and (< start (point)) (point))))))

(defun org--math-atom-start ()
  "↦ the start of the TeX atom that ends at point, else nil: a \\command{with}{arguments}, a {group}, a \\command,
a word, else one character.  E.g., before the [fn::…] of “a + \\frac{x}{y}[fn::…]”, the start of \\frac{x}{y}."
  (save-excursion
    (with-syntax-table org--math-syntax
      (let ((end (point)))
        (while (eq (char-before) ?}) (backward-sexp))
        (cond ((< (point) end)
               (when (looking-back "\\\\[[:alpha:]]+" (line-beginning-position)) (goto-char (match-beginning 0))))
              ((< (skip-chars-backward "[:alnum:]") 0)
               (when (looking-back "\\\\[[:alpha:]]*" (line-beginning-position)) (goto-char (match-beginning 0))))
              ((not (memq (char-before) '(nil ?\s ?\t ?\n))) (backward-char)))
        (and (< (point) end) (point))))))

;;;; Links and tooltips ---colors, doc:, tooltip:, and the like, as LaTeX

(defvar org--math-backend nil "The backend a math block is exporting to, for the links that differ by it.")

(defun org--math-color (color)
  "COLOR ↦ the argument of \\color for it, in maths: “#ff0066” ↦ “[RGB]{255,0,102}”, “teal” ↦ “{teal}”.
RGB, as LaTeX's xcolor and MathJax both know it; MathJax knows no HTML model."
  (if (string-prefix-p "#" color)
      (apply #'format "[RGB]{%d,%d,%d}" (--map (string-to-number (substring color it (+ it 2)) 16) '(1 3 5)))
    (format "{%s}" color)))

(defvar org--math-tips nil
  "What follows the maths being exported, for its tooltips, newest first: in HTML, their <template>s; in LaTeX, their
margin notes; see `org--math-tip'.  A block binds it, and emits it after its maths.")

(defun org--math-tip (math tip &optional plain?)
  "(MATH, TIP, PLAIN?) ↦ MATH with TIP as a tooltip, as a prose tooltip: link is, noting in `org--math-tips' what must
follow the maths.  TIP is Org, or PLAIN? text, as for `org--html-tooltip'.
+ HTML: “x”, “the /current/ element”  ↦  \\class{tooltip osbe-tip-g1}{x}, for tooltips.js, beside
  <template id=\"osbe-tip-g1\"><p>the <i>current</i> element</p></template>, as MathJax keeps no <template>.
+ LaTeX: MATH wears the number of TIP's margin note, which follows the maths since maths holds no \\marginpar;
  in beamer, which has no margins, a footnote.
+ Markdown: MATH alone, as GitHub's maths has no hovers."
  (pcase (if (org-export-markdown-p) 'md org--math-backend)
    ('html (let ((id (format "osbe-tip-%s" (gensym))))
             (push (org--tooltip-template id tip plain?) org--math-tips)
             (format "\\class{tooltip %s}{%s}" id math)))
    ('latex (let ((note (string-trim (org--export-nested tip 'latex))))
              (push (if (org-export-beamer-p) (format "\\stepcounter{footnote}\\footnotetext{%s}" note)
                      (org--latex-margin-note "{\\thefootnote}" "\\marginparwidth" "gray!80" note
                                              "\\refstepcounter{footnote}" t))
                    org--math-tips)
              ;; The number its note steps to, read sans stepping, as amsmath may typeset the maths twice.
              (format "{%s}^{\\textnormal{\\the\\numexpr\\value{footnote}+%d\\relax}}" math (length org--math-tips))))
    (_ math)))

(defun org--math-meaning (meaning shown)
  "Returns SHOWN, LaTeX maths, rendered as MEANING says, a plist of `org-markup-links'; e.g., (:color \"red\") and
“x” give {\\color{red}x}.  A glossary's tip shows only in HTML, as LaTeX lists the glossary at the end."
  (-let [(&plist :color :background :url :tip :plain :glossary) meaning]
    (--> shown
         (if color (format "{\\color%s%s}" (org--math-color color) it) it)
         (if background (format "\\colorbox{%s}{$%s$}" background it) it)
         (if url (format "\\href{%s}{%s}" url it) it)
         (if (and tip (not (and glossary (eq org--math-backend 'latex)))) (org--math-tip it tip plain) it))))

(defun org--math-link (type path desc)
  "Returns the LaTeX of a TYPE link of `org-markup-links' to PATH, described by DESC, in maths, as that list says."
  (let* (;; A {group}'s braces delimit a name, as in doc:{natural number}; about a color's words, they are harmless.
         (path (if (and (string-match "\\`{\\(\\(?:.\\|\n\\)*\\)}\\'" path) (not (org--braced-link-colors-p type)))
                   (match-string 1 path)
                 path))
         (meaning (org-markup-link-meaning type path desc)))
    (org--math-meaning meaning (or (org--math-meaning-text meaning)
                                   (and desc (if (plist-get meaning :words) (format "\\text{%s}" desc) desc))
                                   path))))

(defun org--math-meaning-text (meaning)
  "Returns the :text that MEANING, a plist of `org-markup-links', shows, as maths: code, words, or maths itself; if any."
  (-when-let (text (plist-get meaning :text))
    (let ((escaped (s-replace-all org--math-code-escapes text)))
      (cond ((plist-get meaning :code) (format "\\texttt{%s}" escaped))
            ((plist-get meaning :words) (format "\\text{%s}" escaped))
            (t text)))))

;;;; Emphasis ---Org's markers, as maths' commands

(defconst org--math-emphasis
  '(("*" . "\\boldsymbol{%s}") ("/" . "\\mathit{%s}") ("_" . "\\underline{%s}")
    ("+" . "\\cancel{%s}"))
  "Org's emphasis markers, each ↦ its LaTeX in maths.  As for =words= and ~code~, they are text; see `org--math-texts'.")

(defun org--math-text-p (pos)
  "Whether POS, in the buffer's maths, is within the prose of a \\text{…}, or of a \\textbf{…}, \\textit{…}, or
\\texttt{…}, rather than in maths, or in $…$ or \\(…\\) within the prose.
E.g., in “\\text{by *x* and $*y*$}”, at *x* yes, and at *y* no."
  (save-match-data
    (with-syntax-table org--math-syntax
      (-when-let (brace (--last (save-excursion (goto-char it) (looking-back "\\\\\\(?:text\\(?:bf\\|it\\|tt\\)?\\|colorbox{[^{}]*}\\)"
                                                                          (line-beginning-position)))
                                (nth 9 (parse-partial-sexp (point-min) pos))))
        (let ((prose (buffer-substring (1+ brace) pos)))
          (and (cl-evenp (cl-count ?$ prose))
               ;; Nor past a \\( that no \\) has closed yet.
               (not (string-match-p "\\\\(\\(?:[^\\]\\|\\\\[^)]\\)*\\'" prose))))))))

;;;; Padded operators ---k < r ∧ r ≤ m, its ∧ set apart by a \quad either side

(defcustom org-math-operator-padding "\\quad"
  "The space that each of `org-math-padded-operators' is padded by, either side; e.g., \\quad, or \\; for less."
  :type 'string
  :group 'org-special-block-extras)

(defcustom org-math-padded-operators '("∧" "∨" "⇒" "≡" "\\land" "\\lor" "\\Rightarrow" "\\equiv")
  "The operators that maths sets apart by `org-math-operator-padding' either side, when we write a space either side.

By way of example, “k < r ∧ r ≤ m” renders as “k < r \\quad∧\\quad r ≤ m”, so the reader sees at a glance that the
conjunction binds loosest; TeX alone sets ∧ as snugly as +.  So the source's spacing says how loosely each operator
binds, as Dijkstra spaced his formulae.  Our own spacing overrides it: written tight, “a∧b”, say for a lattice's meet,
stays tight; written with spacing of our own, “a \\,∧\\, b”, keeps ours.  So too one beside a line's edge, an &, a
\\\\, or a \\quad ---as a calculation's step sets its relation--- and one within a hint's prose, or a sub- or
superscript, where TeX sets operators tight.  Each is a string, a character or a command such as \\land.  With nil,
none is padded, and maths is not even scanned for them."
  :type '(repeat string)
  :group 'org-special-block-extras)

(defconst org--math-spacing-re "\\\\\\(?:[;:,! \\\\]\\|q?quad\\_>\\)\\|&"
  "A token that sets apart what is beside it already: an explicit space such as \\; or \\quad, a \\\\, or an &.")

(defun org--math-tight-p (pos)
  "Returns whether POS, in the buffer's maths, is where operators keep TeX's own spacing: within a \\text{…}'s prose,
by `org--math-text-p'; or within a sub- or superscript's {group}, or a \\texttt{…}, \\textbf{…}, or \\mbox{…}."
  (or (org--math-text-p pos)
      (save-excursion
        (with-syntax-table org--math-syntax
          (--any? (progn (goto-char it)
                         (looking-back "[_^]\\|\\\\\\(?:text[[:alpha:]]+\\|mbox\\)" (line-beginning-position)))
                  (nth 9 (parse-partial-sexp (point-min) pos)))))))

(defun org--math-pad-operators ()
  "Pads each of `org-math-padded-operators' in the buffer's maths by `org-math-operator-padding', when it has a space
either side and maths beside it: not a line's edge, nor a token of `org--math-spacing-re'; nor where
`org--math-tight-p'."
  (when org-math-padded-operators
    (let ((re (concat "[ \t]+\\(" (regexp-opt org-math-padded-operators) "\\)[ \t]+")))
      (goto-char (point-min))
      (while (re-search-forward re nil t)
        ;; The bounds, ere our checks' own matching overwrites them.
        (let ((before (match-beginning 0)) (after (match-end 0))
              (op-start (match-beginning 1)) (op-end (copy-marker (match-end 1) t)))
          (unless (or (save-excursion (goto-char before)
                                      (or (bolp) (looking-back org--math-spacing-re (line-beginning-position))))
                      (save-excursion (goto-char after) (or (eolp) (looking-at org--math-spacing-re)))
                      (org--math-tight-p op-start))
            (goto-char op-start)
            (insert org-math-operator-padding)
            (goto-char op-end)
            (insert org-math-operator-padding))
          ;; Past the operator alone, so the space after it may begin the next match, as in “a ∧ b ∨ c”.
          (goto-char op-end))))))

;;;; Markup ---Org's footnotes, links, and emphasis, as LaTeX

(defconst org--math-footnote-re
  "\\[fn:\\(?4:[^]:[:space:]]*\\)\\(?:\\(?5::\\)\\|\\]\\)\\|\\[\\[tooltip:\\(?6:[^]]*\\)\\]\\]"
  "A [fn::TIP], up to its TIP, or [fn:NAME], group 4 its NAME and 5 its second colon; or a [[tooltip:TIP]], group 6.")

(defun org--math-footnote (origin)
  "Makes the ATOM[fn::TIP], ATOM[fn:NAME], or ATOM[[tooltip:TIP]], whose [ is at point, a hover of TIP over ATOM, as a
graph's node footnote is its tooltip; e.g., x[fn::the current element].  A [fn:NAME]'s TIP is its definition in the
ORIGIN buffer; so one long tip may serve many atoms.  A [[tooltip:TIP]] sans description has no marker of its own, so
it marks the ATOM before it."
  (looking-at org--math-footnote-re)
  (let* ((start (point)) (name (match-string 4)) (inline? (match-string 5)) (link-tip (match-string 6))
         (from  (match-end 0))
         (end   (if inline? (with-syntax-table org--math-syntax (save-excursion (forward-sexp) (point))) from))
         (tip   (string-trim (cond (link-tip) (inline? (buffer-substring from (1- end)))
                                   (t (org--math-footnote-tip name origin)))))
         (atom-start (org--math-atom-start)))
    (if (not atom-start) (goto-char from)
      (let ((atom (buffer-substring atom-start start)))
        (delete-region atom-start end)
        (goto-char atom-start)
        (insert (org--math-tip atom tip))))))

(defvar org--math-plain-link-cache nil
  "(TYPES . REGEXP): the regexp `org--math-plain-link-re' last made, and the `org-markup-link-types' it was made of.")

(defun org--math-plain-link-re ()
  "Returns the regexp of a TYPE: of `org-markup-links', group 1 its TYPE, made anew only when that list changes.
A web link's path is no maths, so it is only ever bracketed, [[https://…][…]]; whence https:/ is no TYPE:ATOM."
  (let ((types (org-markup-link-types)))
   (unless (eq (car org--math-plain-link-cache) types)
    (setq org--math-plain-link-cache
          (cons types
                (format "\\_<\\(%s\\):"
                        (regexp-opt (--remove (member it '("http" "https")) types))))))
  (cdr org--math-plain-link-cache)))

(defun org--math-name-end (start type)
  "Returns the end of the TYPE:NAME at START whose NAME is no maths, as in kbd:C-x_C-s or badge:stars|42, where Org has it
end; or, as in doc:natural-number, past its hyphens, unless it's “natural” that the glossary defines, as in doc:n-1; else
nil, as for red:x^2, which colors x alone, and TYPE:{NAME}."
  (save-excursion
    (goto-char start)
    (cond ((equal type "doc")
           (and (looking-at "doc:\\(\\([[:alnum:]]+\\)\\(?:-+[[:alnum:]]+\\)+\\)")
                (let ((known? (lambda (name) (or (assoc name org--docs) (assoc name org--docs-from-libraries)))))
                  (or (funcall known? (match-string-no-properties 1)) (not (funcall known? (match-string-no-properties 2)))))
                (match-end 0)))
          ((and (or (equal type "kbd") (not (assoc type org-markup-links)))
                (not (looking-at-p "[^:]+:{"))
                (looking-at org-link-plain-re))
           (match-end 0)))))

(defun org--math-match-plain-link (limit)
  "Font-lock matcher: up to LIMIT, the next TYPE:ATOM of `org-markup-links', group 1 its TYPE; else nil."
  (let ((re (org--math-plain-link-re)) found)
    (while (and (not found) (with-syntax-table org--math-syntax (re-search-forward re limit t)))
      (-when-let* ((link (list (match-beginning 0) (match-beginning 1) (match-end 1)))
                   (end (or (org--math-name-end (match-beginning 1) (match-string 1)) (org--math-atom-end))))
        (set-match-data (list (nth 0 link) end (nth 1 link) (nth 2 link)))
        (goto-char end)
        (setq found t)))
    found))

(defun org--math-plain-links (&optional end)
  "Render each TYPE:ATOM from point to END as LaTeX; e.g., red:{a + blue:b}, red:\\frac{a}{b}, red:\\left(x\\right)."
  (let ((end (copy-marker (or end (point-max)) t)))
    (while (org--math-match-plain-link end)
      (let ((type (match-string 1)) (start (match-beginning 0)) (atom-start (match-end 1)) (atom-end (point)))
        ;; The ATOM's own links first; then we resume past the rendering, which may mention TYPE: itself.
        (save-excursion (goto-char (1+ atom-start)) (org--math-plain-links atom-end))
        (let ((atom (buffer-substring (1+ atom-start) (point))))
          (delete-region start (point))
          (goto-char start)
          (insert (org--math-link type atom nil)))))))

(defun org--math-section-link (link desc)
  "(LINK, DESC) ↦ DESC, linking to the section LINK names, as a graph's node does; e.g., “*Folds”, “f” ↦ \\href{*Folds}{f}
in HTML, \\hyperref[*Folds]{f} in LaTeX, which `org--resolve-section-links' points at the section once it lands.  Sans
DESC, the heading shows, as text; Markdown's maths has no links, so there DESC alone."
  (let ((desc (or desc (format "\\text{%s}" (org--section-link-title link))))
        ;; A <<target>>'s link, unlike a section's, needs a prefix for `org--resolve-section-links' to know it.
        (link (if (string-match-p org--section-link-re link) link (concat "osbe-link:" link))))
    (cond ((org-export-markdown-p) desc)
          ((eq org--math-backend 'latex) (format "\\hyperref[%s]{%s}" link desc))
          (t (format "\\href{%s}{%s}" link desc)))))

(defun org--math-org-link (link desc)
  "Returns DESC, LaTeX maths, leading to where LINK, of Org's own, leads in prose along the same backend; e.g., for
file:notes.org, notes.html in HTML, yet notes.org in LaTeX.  Sans DESC, the LINK's file shows, as text.
Markdown's maths has no links, so there DESC alone."
  (let* ((desc (or desc (format "\\text{%s}" (s-replace-all org--math-code-escapes (string-remove-prefix "file:" link)))))
         (prose (unless (org-export-markdown-p)
                  (ignore-errors (org--export-nested (format "[[%s][osbe]]" link) org--math-backend))))
         (url (and prose (string-match "href\\(?:=\"\\([^\"]+\\)\"\\|{\\(.+\\)}{osbe}\\)" prose)
                   (string-replace "&amp;" "&" (or (match-string 1 prose) (match-string 2 prose))))))
    (if url (format "\\href{%s}{%s}" url desc) desc)))

;;;; Text within maths ---a \text{…}, a hint's prose, ~code~, and =words= are Org, whereas maths is TeX

(defun org--math-section-link-p (link)
  "Returns whether LINK, of a [[LINK][…]], is to a section or Org's target <<LINK>>, which a hint may cite in prose;
e.g., “≡{ [[Z-def][def of Z]] }”."
  (or (string-match-p org--section-link-re link) (not (string-match-p "\\`[(./~]\\|:" link))))

(defconst org--math-code-escapes
  '(("\\" . "$\\backslash$") ("_" . "$\\_$") ("^" . "$\\hat{\\ }$") ("&" . "$\\&$") ("%" . "$\\%$") ("#" . "$\\#$")
    ("{" . "\\{") ("}" . "\\}") ("$" . "\\$"))
  "Characters that ~code~ shows as typed, each paired with what shows it in a \\texttt{…}, by TeX and by MathJax alike.
By way of example, TeX has _ in maths alone, so \\texttt{a_1} is an error; and MathJax knows \\_ in maths alone.")

(defun org--math-in-text (template &optional words)
  "Returns the meaning, of `org--math-text-interpreter', that shows TEMPLATE, maths, with WORDS, a meaning, in its %s.
It is within $…$, as MathJax reads no macro in \\text{…} sans its textmacros, yet reads $…$."
  (list :latex (format "$%s$" (string-replace "%s" (or (plist-get words :latex) "") template))))

(org-definterpreter math-text (&key code origin &returns :latex string)
  "Reads text within maths, such as a hint's “by *induction*”, as the LaTeX that a \\text{…} may hold.  Its $…$ is maths,
read by `org--math-markup' as ever; and what is no markup is as typed, bar amid ~code~, when CODE is set.  Its [fn::TIP],
or bare [[tooltip:TIP]], is a mark of its TIP, for `org--math-text' to hover over the atom before it, once all is read;
a [fn:NAME] is defined in the buffer ORIGIN."
  (plain-text     (s) (list :latex (if code (s-replace-all org--math-code-escapes s) s)))
  (bold           (_) (org--math-in-text "\\textbf{%s}" (kids)))
  (italic         (_) (org--math-in-text "\\textit{%s}" (kids)))
  (underline      (_) (org--math-in-text "\\underline{\\text{%s}}" (kids)))
  (strike-through (_) (org--math-in-text "\\cancel{\\text{%s}}" (kids)))
  (code           (o) (org--math-in-text "\\texttt{%s}" (interpret (org--math-text-objects (org-element-property :value o))
                                                                   :code t)))
  (verbatim       (o) (interpret (org--math-text-objects (org-element-property :value o))))
  (latex-fragment (o)
    (let ((value (org-element-property :value o)))
      (list :latex (if (not (string-match org--math-delimited-re value)) value
                     (let ((open (match-string 1 value)) (math (match-string 2 value)) (close (match-string 3 value)))
                       (concat open (org--math-markup math org--math-backend origin) close))))))
  ;; A citation that `org--math-cite' made, ere we read it, is maths already.
  (export-snippet (o)
    (pcase (org-element-property :back-end o)
      ("math" (org--math-in-text (org-element-property :value o)))
      (_ (list :latex (org-element-interpret-data o)))))
  (footnote-reference (o)
    (list :latex (org--math-tip-mark (if (org-element-contents o) (org-element-interpret-data (org-element-contents o))
                                       (org--math-footnote-tip (org-element-property :label o) origin)))))
  (link (o)
    (let* ((type (org-element-property :type o)) (path (org-element-property :path o))
           (link (org-element-property :raw-link o))
           (desc (and (org-element-contents o) (org-element-interpret-data (org-element-contents o))))
           (text (lambda (words) (format "\\text{%s}" words))))
      (cond ((and (equal type "tooltip") (not desc) (string-prefix-p "[[" (org-element-interpret-data o))
                  (not (org-element-property :braced o)))
             (list :latex (org--math-tip-mark path t)))
            ((member type (org-markup-link-types))
             (let ((meaning (org-markup-link-meaning type path desc)))
               (org--math-in-text
                (org--math-meaning meaning (cond ((or (plist-get meaning :code) (plist-get meaning :words))
                                                  (or (org--math-meaning-text meaning) (funcall text (plist-get (kids) :latex))))
                                                 (t (funcall text (or (plist-get meaning :text)
                                                                      (and desc (plist-get (kids) :latex))
                                                                      path))))))))
            ((org--math-section-link-p link)
             (org--math-in-text (org--math-section-link link (and desc (funcall text (plist-get (kids) :latex))))))
            (t (org--math-in-text (org--math-org-link link (and desc (funcall text (plist-get (kids) :latex))))))))))

(defun org--math-text-objects (text)
  "Returns TEXT parsed as the Org objects that text within maths may hold; all else, such as a_1, is as typed."
  (org--parse-only text '(bold italic underline strike-through code verbatim link latex-fragment footnote-reference
                               export-snippet)))

(defun org--math-tip-mark (tip &optional itself?)
  "Returns the mark of TIP, a character of private use, that `org--math-text' replaces; sans an atom before it, TIP
hovers over ITSELF?, else over nothing."
  (propertize "\uE000" 'osbe-tip tip 'osbe-itself itself?))

(defun org--math-footnote-tip (name origin)
  "Returns the definition of [fn:NAME], “[fn:NAME] TIP”, in the ORIGIN buffer, as in prose."
  (or (with-current-buffer origin (nth 3 (org-footnote-get-definition name)))
      (user-error "math: [fn:%s] has no definition" name)))

(defun org--math-text (text origin &optional code?)
  "Returns TEXT, the Org within a \\text{…}, or CODE?, a \\texttt{…}, as LaTeX, by `org--math-text-interpreter'; ORIGIN
is the buffer of its footnotes' definitions.  E.g., “by *red:x*” gives “by $\\textbf{${\\color{red}\\text{x}}$}$”."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward "\\\\eqref{\\|\\\\\\(?:href\\|hyperref\\|hyperlink\\)[{[]" nil t)
      (let ((start (match-beginning 0)))
        (goto-char (1- (match-end 0)))
        (with-syntax-table org--math-syntax
          (forward-sexp)
          (unless (save-excursion (goto-char start) (looking-at-p "\\\\eqref"))
            (let ((words (buffer-substring (1+ (point)) (progn (forward-sexp) (1- (point))))))
              (unless (string-prefix-p "\\text{" words)
                (delete-region (- (point) (length words) 1) (1- (point)))
                (backward-char)
                (insert "\\text{" (org--math-text words origin) "}")
                (forward-char)))))
        (insert "@@")
        (save-excursion (goto-char start) (insert "@@math:"))))
    (setq text (buffer-string))
    (erase-buffer)
    (insert (or (plist-get (org-interpret 'math-text (org--math-text-objects text) :code code? :origin origin) :latex) ""))
    (goto-char (point-min))
    (while (search-forward "\uE000" nil t)
      (let ((tip (get-text-property (1- (point)) 'osbe-tip)) (itself? (get-text-property (1- (point)) 'osbe-itself)))
        (delete-char -1)
        (-when-let (atom (or (org--math-text-atom) (and itself? (cons (point) (format "\\text{%s}" tip)))))
          (delete-region (car atom) (point))
          (insert "$" (org--math-tip (cdr atom) (string-trim tip)) "$"))))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun org--math-text-atom ()
  "Returns (START . MATH) for the atom of text that ends at point, MATH being it as maths; else nil.
E.g., after “by $x$”, that is x; and after “the law”, \\text{law}."
  (let ((end (point)))
    (if (not (eq (char-before) ?$))
        (-when-let (start (org--math-atom-start)) (cons start (format "\\text{%s}" (buffer-substring start end))))
      (save-excursion
        (with-syntax-table org--math-syntax
          (backward-char)
          (while (not (memq (char-before) '(?$ nil))) (if (eq (char-before) ?}) (backward-sexp) (backward-char))))
        (cons (max (point-min) (1- (point))) (buffer-substring (point) (1- end)))))))

(defconst org--math-text-re
  (concat "\\\\text\\(?:bf\\|it\\|tt\\)?{"
          ;; ~code~ and =words=, whose markers hug them, and are apart from what's about them; see `org--math-markup'.
          "\\|\\(?:^\\|[-[:space:]('\"{$]\\)"
          ;; Nor do they begin or end by = or ~ themselves, lest “p == q == r” be the words “= q =”.
          "\\(?1:\\(?2:[=~]\\)\\(?3:[^[:space:]=~]\\|[^[:space:]=~].*?[^[:space:]=~]\\)\\2\\)"
          "\\(?:[-[:space:].,:!?;'\")}^_\\[$]\\|$\\)")
  "Text within maths: a \\text{…}, up to its {; else group 1 is ~code~ or =words=, 2 its marker, and 3 what it holds.")

(defun org--math-keep-spaces (from to)
  "Writes the space we typed between the ~code~ or =words= at FROM to TO and a term beside it as LaTeX's “\\ ”.
E.g., $f =of= x$ reads “f of x”, not “fofx”; whereas an operator, command, or & beside it has spacing of its own."
  (let ((term "[[:alnum:])}'′]") (to (copy-marker to)))
    (goto-char to)
    (when (looking-at "\\([ \t]+\\)[[:alnum:](]")
      (replace-match "\\ " t t nil 1))
    (goto-char from)
    (skip-chars-backward " \t")
    (when (and (< (point) from)
               (looking-back term (max (point-min) (1- (point))))
               ;; “\quad =if=” and “\begin{cases} =if=” end in commands, not terms.
               (not (looking-back "\\\\\\(?:[[:alpha:]]+\\|\\(?:begin\\|end\\|color\\){[^{}]*}\\)" (line-beginning-position))))
      (delete-region (point) from)
      (insert "\\ "))))

(defun org--math-texts (origin)
  "Sets aside the buffer's text, a \\text{…}, ~code~, and =words=, ere we read the maths about it; and hovers the tips of
its footnotes, by `org--math-footnote', all in the order they are written, as LaTeX numbers its margin notes.
Returns the texts, as LaTeX, whose Nth awaits `org--math-texts-back' at \\osbetext{N}, an atom."
  (let ((re (concat org--math-footnote-re "\\|" org--math-text-re)) texts)
    (goto-char (point-min))
    (while (re-search-forward re nil t)
      (let ((marker (match-string 2)) (inside (match-string 3)) (start (match-beginning 0)))
        (cond
         ((and marker (string-match-p "\\`\\(?:\\\\[!,:;]\\)+\\'" inside)) (goto-char (match-end 1)))
         ;; A \\text{ that is never closed is TeX's to report.
         ((and (not marker) (eq (char-after start) ?\\)
               (not (org--closing-brace (1- (point))))))
         ((or marker (eq (char-after start) ?\\))
          (let* ((from (if marker (match-beginning 1) start))
                 (to   (if marker (match-end 1)
                         ;; Its braces alone: text may hold a lone bracket, as (0, 1] does.
                         (1+ (org--closing-brace (1- (point))))))
                 (raw  (delete-and-extract-region from to)))
            (push (cond ((equal marker "~") (format "\\texttt{%s}" (org--math-text inside origin t)))
                        (marker (format "\\text{%s}" (org--math-text inside origin)))
                        (t (let ((open (1+ (string-search "{" raw))))
                             (concat (substring raw 0 open) (org--math-text (substring raw open -1) origin) "}"))))
                  texts)
            (goto-char from)
            (insert (format "\\osbetext{%d}" (1- (length texts))))
            (when marker (save-excursion (org--math-keep-spaces from (point))))))
         (t (goto-char start) (org--math-footnote origin)))))
    (vconcat (nreverse texts))))

(defun org--math-texts-back (texts)
  "Puts each of TEXTS, set aside by `org--math-texts', back in the buffer."
  (goto-char (point-min))
  (while (re-search-forward "\\\\osbetext{\\([0-9]+\\)}" nil t)
    (replace-match (aref texts (string-to-number (match-string 1))) t t)))

(defun org--math-markup (math backend &optional origin)
  "(MATH, BACKEND) ↦ MATH in LaTeX, sans Org's footnotes, links, and emphasis; e.g., “red:x + *y*” ↦ “{\\color{red}x}
+ \\boldsymbol{y}”.  Its `org-math-padded-operators' are padded, last; see `org--math-pad-operators'.  Its text, such as a hint's, is read by `org--math-text-interpreter'.
ORIGIN, by default the current buffer, defines its footnotes."
  (let ((org--math-backend backend) (origin (or origin (current-buffer))) texts)
    (with-temp-buffer
      (insert math)
      (setq texts (org--math-texts origin))
      ;; [[TYPE:PATH][DESC]] and [[TYPE:PATH]]; a DESC may itself hold links, so we go innermost first.
      (goto-char (point-max))
      (while (re-search-backward org-link-bracket-re nil t)
        (let* ((start (match-beginning 0)) (end (match-end 0))
               (link (match-string 1)) (desc (match-string 2))
               (type (car (split-string link ":"))) (path (string-remove-prefix (concat type ":") link)))
          (delete-region start end)
          (goto-char start)
          (save-excursion (insert (cond ((org--math-section-link-p link) (org--math-section-link link desc))
                                        ((member type (org-markup-link-types)) (org--math-link type path desc))
                                        (t (org--math-org-link link desc)))))))
      (goto-char (point-min))
      (org--math-plain-links)
      ;; Org's own emphasis: a marker hugs its text, and follows a space, (, {, ', or a hint's $, as in Org's prose; so
      ;; a = b and a*b*c are left be.
      (goto-char (point-min))
      (while (re-search-forward (concat "\\(?:^\\|[-[:space:]('\"{$]\\)"
                                        "\\(\\([*/_+]\\)\\([^[:space:]]\\|[^[:space:]].*?[^[:space:]]\\)\\2\\)"
                                        "\\(?:[-[:space:].,:!?;'\")}^_\\[$]\\|$\\)")
                                nil t)
        ;; Markers with mere spacing between them are one operator, drawn tightly; e.g., +\!+ is catenation, “++”.
        (if (save-match-data (string-match-p "\\`\\(?:\\\\[!,:;]\\)+\\'" (match-string 3)))
            (goto-char (match-end 1))
          (replace-match (format (cdr (assoc (match-string 2) org--math-emphasis)) (match-string 3)) t t nil 1)
          (goto-char (match-beginning 1))))
      (org--math-pad-operators)
      (org--math-texts-back texts)
      (buffer-string))))

;;;; In Emacs ---a TYPE:ATOM link shows in its color, as the maths reads it

(defun org--math-link-type-face (type path)
  "(TYPE, PATH) ↦ the face Org shows a TYPE:PATH link in, by TYPE's :face; e.g., red ↦ (:foreground \"red\")."
  (let ((face (org-link-get-parameter type :face)))
    (cond ((functionp face) (funcall face path)) (face) (t 'org-link))))

(defun org--math-link-face ()
  "↦ The face of the TYPE:ATOM just matched: TYPE's own, as [[red:…]] shows red in prose."
  (org--math-link-type-face (match-string 1) (buffer-substring (1+ (match-end 1)) (match-end 0))))

(defun org--math-unlink (limit)
  "Font-lock matcher that matches nothing: up to LIMIT, it clears Org's look of each plain TYPE: link of
`org-markup-links', since Org reads red:a}^{cyan:b as one link; `org--math-match-plain-link' then shows the maths' own.
Org prepended the link's face to those beneath, LaTeX's, which we keep."
  (while (re-search-forward org-link-plain-re limit t)
    (-when-let* ((type (car (member (match-string 1) (org-markup-link-types))))
                 (beg (match-beginning 0)) (end (match-end 0))
                 (link-face (org--math-link-type-face type (match-string 2))))
      (remove-text-properties beg end '(mouse-face nil keymap nil help-echo nil htmlize-link nil))
      (while (< beg end)
        (let ((faces (get-text-property beg 'face)) (next (next-single-property-change beg 'face nil end)))
          (put-text-property beg next 'face (cond ((equal faces link-face) nil)
                                                  ((consp faces) (remove link-face faces))
                                                  (t faces)))
          (setq beg next)))))
  nil)

;;;; The tips that follow maths

(defun org--math-tips-after (backend)
  "Returns what follows maths for its tooltips, `org--math-tips', along BACKEND: in HTML, their <template>s, since
MathJax keeps none within; in LaTeX, their margin notes, since maths holds no \\marginpar."
  (cond ((null org--math-tips) "")
        ((eq backend 'latex) (string-join (reverse org--math-tips)))
        (t (org-html-head-require 'org--tooltip-html-head)
           (mapconcat (lambda (tip) (concat "\n" tip)) (reverse org--math-tips) ""))))

;;;; Inline maths ---$…$ reads our markup too

(defcustom org-math-inline-padding "0.2778em"
  "The space that inline maths is padded by, either side, so it stands apart from its prose; a length, or nil.

By default, a thick space, \\; ---5/18 em--- so we write $l \\;𝒞\\; r$ rather than $\\;l \\;𝒞\\; r\\;$ to keep it
legible.  In HTML, a page with inline maths gets CSS for it; in LaTeX, a preamble line setting TeX's own
\\mathsurround, which TeX drops at a line's edge.  Punctuation after the maths is set apart too: $x$, so.  The
length is read by both, so a unit they share serves, such as em.  Display maths keeps its own spacing.  With nil,
inline maths is not padded, and nothing is added for it."
  :type '(choice (const :tag "No padding" nil) string)
  :group 'org-special-block-extras)

(defvar-local org--math-longest 0
  "The length of the longest maths this HTML export has rendered, for MathJax's buffer; see `org--math-max-buffer'.
Local to the buffer an export works in, as `org--html-head-used' is.")

(defcustom org-math-mathjax-max-buffer nil
  "How many characters MathJax may hold while it expands a formula's macros; nil to size it by the page's maths.

MathJax gives up on a formula when expanding a macro, such as one a math block's \\def declares, would make the
formula's text outgrow this buffer: 5 × 1024 characters, by MathJax's default.  It then says “MathJax internal
buffer size exceeded; is there a recursive macro call?” ---though there need be no recursion at all: a long
calculation suffices, as each hint adds its own markup.  So, with nil, a page whose longest maths needs more gets
twice that, and a page of short maths keeps MathJax's default.  A number fixes the buffer, in characters.

The buffer is a guard against a macro that calls itself forever; a buffer far bigger than the page needs only makes
such a mistake slower to report, as MathJax stops after 10000 expansions regardless."
  :type '(choice (const :tag "Twice the page's longest maths, when MathJax's default is too small" nil) integer)
  :group 'org-special-block-extras)

(defun org--math-note-length (math)
  "Notes MATH's length in `org--math-longest', so the page's MathJax buffer holds it; returns MATH."
  (setq org--math-longest (max org--math-longest (length math)))
  math)

(defun org--math-max-buffer (output backend _info)
  "Returns HTML OUTPUT whose MathJax config sets the buffer `org-math-mathjax-max-buffer' says, when it is not
MathJax's default; else OUTPUT itself.  By way of example, a page whose longest maths is 6000 characters gets
“tex: { maxBuffer: 12288, …”."
  (let ((size (or org-math-mathjax-max-buffer
                  (and (> (* 2 org--math-longest) (* 5 1024)) (* 1024 (ceiling (* 2 org--math-longest) 1024))))))
    (if (not (and size (org-export-derived-backend-p backend 'html)
                  (string-match "window\\.MathJax *= *{" output)))
        output
      (let* ((config (match-end 0))
             (script-end (or (string-match "</script>" output config) (length output)))
             (tex (string-match "\\_<tex: *{" output config)))
        (if (and tex (< tex script-end))
            (let ((at (match-end 0))) (concat (substring output 0 at) (format " maxBuffer: %d," size) (substring output at)))
          (concat (substring output 0 config) (format " tex: { maxBuffer: %d }," size) (substring output config)))))))

(defun org--math-hoist-definitions (output backend _info)
  "Returns HTML OUTPUT whose math blocks' hidden definitions, each “<p style=\"display:none\">\\[…\\]</p>”, open its
body, in their order; else OUTPUT itself.  MathJax reads a page top to bottom, so a \\def declared by a math block
is then known to every formula, even one above it, such as an inline $x \\𝓩 y$ in a paragraph or tile before it.
A body-only export, such as a showcase's, has no <body>, so is left be; its page's export hoists them."
  (if (not (org-export-derived-backend-p backend 'html)) output
    (let ((hidden "<p style=\"display:none\">\\\\\\[\\(?:.\\|\n\\)*?\\\\\\]</p>\n?")
          (body (string-match "<body[^>]*>\n?" output)))
      (if (not body) output
        (let* ((at (match-end 0))
               (definitions (let (found (start at))
                              (while (string-match hidden output start)
                                (push (match-string 0 output) found)
                                (setq start (match-end 0)))
                              (nreverse found))))
          (if (not definitions) output
            (concat (substring output 0 at)
                    (mapconcat (lambda (d) (string-trim-right d "\n")) definitions "\n") "\n"
                    (replace-regexp-in-string hidden "" (substring output at) t t))))))))

(defun org--math-inline-html-head ()
  "Returns the <style> that pads inline maths by `org-math-inline-padding' either side, as MathJax renders it."
  (format "<style>\n  /* Inline maths stands apart from its prose; see org-math-inline-padding. */
  mjx-container:not([display=\"true\"]) { padding: 0 %s; }\n</style>" org-math-inline-padding))

(defun org--math-inline (transcode fragment contents info)
  "Advice around a latex-fragment's TRANSCODE, of FRAGMENT, CONTENTS, and INFO: inline maths, such as $red:x$ or
\\(red:x\\), reads our links and Org's markup, as a math block does, its tooltips' tips following it.  Only maths:
a bare LaTeX command in prose, such as \\ref{sec:red:x}, Org also calls a fragment, yet is no maths, so is left be.
Org's LaTeX transcoder strips the delimiters, then adds its own about the result; HTML's keeps them.  A display that
needs a math block's rows, tags, or hints is one by now; see `org--math-displays-as-blocks'."
  (let ((value (org-element-property :value fragment)))
    (if (not (string-match org--math-delimited-re value))
        (funcall transcode fragment contents info)
      (let* ((open (match-string 1 value)) (math (match-string 2 value)) (close (match-string 3 value))
             (backend (if (org-export-derived-backend-p (plist-get info :back-end) 'latex) 'latex 'html))
             (_ (when (and org-math-inline-padding (not (org-export-markdown-p)))
                  (if (eq backend 'html) (org-html-head-require #'org--math-inline-html-head)
                    (cl-pushnew (format "\\setlength{\\mathsurround}{%s}" org-math-inline-padding)
                                org--latex-head-used :test #'equal))))
             (org--math-tips nil)
             (marked (concat open (org--math-markup math backend) close))
             (_ (when (eq backend 'html) (org--math-note-length marked)))
             (out (funcall transcode (org-element-put-property (org-element-copy fragment) :value marked) contents info)))
        ;; Maths holds no \\marginpar, and Org closes these maths itself; so we close them for LaTeX's notes, then
        ;; reopen.
        (let ((reopen? (and org--math-tips (eq backend 'latex))))
          (concat out (if reopen? "\\)" "") (org--math-tips-after backend) (if reopen? "\\(" "")))))))

(provide 'org-math-markup)
;;; org-math-markup.el ends here
