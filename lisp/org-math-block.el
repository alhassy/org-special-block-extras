;;; org-math-block.el --- Display maths that knows our links and Org's markup  -*- lexical-binding: t; -*-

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

;; A math block is display maths, wherein our links and Org's markup are LaTeX's; by way of example,
;;
;;     #+begin_math
;;     # The bounds, declared once; this line is a comment.
;;     \def\xstart{red:a}
;;     teal:\bigoplus_{violet:x[fn::the current element] = \xstart}^{cyan:b} brown:f(violet:x)   teal:<<Fold>>
;;     #+end_math
;;
;; colors ⊕ teal, x violet, a red, and b cyan, as red:𝒳 colors prose; hovering over x shows its footnote; the
;; equation is tagged “(Fold)”, in teal, which [[Fold]] cites.  The \def line is a definition, declared but not
;; shown: in LaTeX, in the preamble; in HTML, for MathJax, hidden.  An Org table is a matrix; lines that end in \\ are
;; gathered; lines with an & are aligned at it, as in a textbook derivation.  In Emacs, C-c C-c shows the maths as an
;; image atop the block, and C-c ' edits it in `latex-mode'.  See `org--math-block'.
;;
;; The block is assembled here from its parts: org-math-markup.el reads our links and Org's markup; org-math-structure.el
;; its comments, matrices, cases, tags, and definitions; org-math-hints.el a calculation's hints; and org-math-refs.el
;; citations of a tagged line.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)
(require 'org-math-markup)
(require 'org-math-structure)
(require 'org-math-hints)
(require 'org-math-refs)

(declare-function org--showcase-sites "org-showcase-switch")
(declare-function org--block-action-call "org-ctrl-c-ctrl-c-for-special-block")

;;;; The block

(defconst org--math-fontify-keywords
  '((org--math-unlink 0 nil)
    ;; A tag, “COLOR:<<NAME>>”, shows as Org's target, in COLOR.
    (org--math-match-tag 0 org--math-tag-face)
    (org--math-match-plain-link 0 org--math-link-face)
    ;; Each & is where lines may align; an escaped \& is a mere ampersand.
    ("\\(?:^\\|[^\\]\\)\\(&\\)" 1 font-lock-keyword-face)
    ;; A hint shows as a comment, so we see at a glance which {…} the export reads as one.
    (org--math-match-hint 0 org-math-hint))
  "How a math block's tags, TYPE:ATOM links, &s, and hints look in Org buffers; see `org--fontify-blocks'.")

(defvar-local org--math-hint-macros-defined nil
  "Whether this HTML export has defined the macros its hints call already; see `org--math-hint-macros'.
Local to the buffer an export works in, as `org--html-head-used' is.")

(defun org--math-unwrap-exports (raw)
  "Returns RAW with each export block that a block nested in it, exported ere it, leaves reduced to the maths it
shows, its \\=\\[…\\]; e.g., a #+begin_tree :folded within a hint leaves its \\=\\[…\\] amid a <details>, which the
hint then reads as a nested calculation, sans the <details>."
  (let ((case-fold-search t))
    (replace-regexp-in-string
     (concat org--export-block-re "[ \t]*\\(?:\n\\|\\'\\)")
     (lambda (block)
       ;; The match data is BLOCK's own, as `replace-regexp-in-string' calls us; it replaces by it, after.
       (let ((text (match-string 2 block))
             (indent (save-match-data (string-match "\\`[ \t]*" block) (match-string 0 block))))
         (mapconcat (lambda (m) (concat indent (car m) "\n"))
                    (s-match-strings-all "\\\\\\[\\(?:.\\|\n\\)*?\\\\\\]" text) "")))
     raw t t)))

(defun org--math-display-needs-block-p (math)
  "Returns whether display MATH needs a math block: rows, at & or \\\\; tags, “COLOR:<<NAME>>”; hints, “={ why }”;
definitions, \\def; or blocks within.  A plain display, such as “x = y”, is maths alone, as $…$ is."
  (or (string-match-p "&\\|\\\\\\\\\\|^[ \t]*#\\+begin_" math)
      (string-match-p org--math-tag-re math)
      (string-match-p org--math-definition-re math)
      (org--math-hint-spans math)))

(defun org--math-displays-as-blocks (_backend)
  "Rewrites each display in prose, \\=\\[…\\], on lines of its own, as a math block when it needs one: its rows,
tags, hints, and definitions, as `org--math-display-needs-block-p' says.  E.g., “\\=\\[ x & ≡ & y   teal:<<def>> \\]”
becomes an align* whose row [[def]] cites.  A display within a math block, a hint's nested one, or within a showcase,
whose source shows as written, is left be."
  (when (save-excursion (goto-char (point-min)) (re-search-forward "^[ \t]*\\\\\\[" nil t))
    (let ((showcases 'unread) displays)
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*\\(\\\\\\[\\)" nil t)
          ;; Org's display ends at the first \], as here; so the text alone tells most displays apart, cheaply,
          ;; ere we parse to confirm it is a display at all, not, say, text within a src block.
          (let* ((open (match-beginning 1)) (close (save-excursion (and (search-forward "\\]" nil t) (point)))))
            (when (and close
                       (org--math-display-needs-block-p (buffer-substring-no-properties (+ open 2) (- close 2)))
                       (save-excursion (goto-char close) (looking-at-p "[ \t]*$"))
                       (let ((fragment (save-excursion (goto-char open) (org-element-context))))
                         (and (eq (org-element-type fragment) 'latex-fragment)
                              (= open (org-element-property :begin fragment))
                              (= close (+ open (length (org-element-property :value fragment))))))
                       (not (save-excursion (goto-char open) (org--math-block-contents-start)))
                       ;; Last, as reading the showcases parses the buffer.
                       (not (org--span-at open (if (eq showcases 'unread) (setq showcases (org--showcase-sites t)) showcases))))
              (push (list open close (current-indentation)) displays)
              (goto-char close)))))
      ;; Last first, so the earlier positions stay put.
      (pcase-dolist (`(,open ,close ,indent) displays)
        (let ((pad (concat "\n" (make-string indent ?\s))))
          (goto-char (- close 2))
          (delete-region (point) close)
          (insert (if (save-excursion (skip-chars-backward " \t") (bolp)) "" pad) "#+end_math")
          (goto-char open)
          (delete-region open (+ open 2))
          (insert "#+begin_math" (if (looking-at-p "[ \t]*$") "" pad)))))))

(defun org--math-render (raw backend numbered matrix &optional name hints environment)
  "(RAW, BACKEND, NUMBERED, MATRIX, NAME, HINTS) ↦ (DEFINITIONS . DISPLAY) of a math block's RAW contents; DISPLAY is nil
sans maths.  DISPLAY is aligned at & when its lines have one, else gathered when they end in \\\\, as
`org--math-top-level-marks' sees them; numbered when NUMBERED, and as one equation when it is `once'; and labelled
NAME, tagged so when unnumbered.  Its hints are set `between' its expressions when HINTS is so, else beside; see
`org--math-hints'.  Each table is a MATRIX environment.  An ENVIRONMENT, such as multline* or alignat*{2}, overrules
all that its lines imply; sans star, it is numbered."
  ;; Bound throughout, so hints know the backend as links do.
  (let ((org--math-backend backend))
    (pcase-let* ((`(,definitions . ,math)
                  (--> raw
                       (org--math-unwrap-exports it)
                       (org--math-uncomment it)
                       (org--math-tables it matrix)
                       (org--math-cases it)
                       (org--math-hints it (eq hints 'between))
                       (org--math-tags it)
                       (org--math-markup it backend)
                       (org--math-split-definitions it)))
                 ;; A \\ after the last line would begin an empty, and so numbered, line of its own.
                 (math (replace-regexp-in-string "[ \t]*\\\\\\\\[ \t\n]*\\'" "" math t t))
                 (marks (org--math-top-level-marks math))
                 (lines (cond ((assoc "&" marks) "align") ((assoc "\\\\" marks) "gather"))))
      (cons definitions
            (cond ((equal math "") nil)
                  ;; An environment of our own: its name, before any {arguments}, closes it; sans star, it is numbered.
                  (environment
                   (let* ((environment (format "%s" environment))
                          (env-name (car (split-string environment "{")))
                          (numbered (not (string-suffix-p "*" env-name)))
                          (math (cond ((not name) math)
                                      (numbered (format "%s \\label{%s}" math (org--math-label name)))
                                      (t (format "%s \\tag{%s} \\label{%s}" math (org--math-tag-text name)
                                                 (org--math-label name))))))
                     (format "\\begin{%s}%s\n%s\n\\end{%1$s}" env-name (substring environment (length env-name)) math)))
                  ;; One equation, one number: the lines split, or gathered, within it; its one tag, else NAME, labels it.
                  ((eq numbered 'once)
                   (let ((tags (mapcar #'cadr (s-match-strings-all org--math-tagged-re math))))
                     (when (cdr tags) (user-error "A math block :numbered once has one number, so one tag; not %d" (length tags)))
                     (format "\\begin{equation}\n%s%s\n\\end{equation}"
                             (if lines (format "\\begin{%s}\n%s\n\\end{%1$s}" (if (equal lines "align") "split" "gathered")
                                               (replace-regexp-in-string (concat "[ \t]*" org--math-tagged-re) "" math t t))
                               (replace-regexp-in-string (concat "[ \t]*" org--math-tagged-re) "" math t t))
                             (cond (tags (concat " " (car tags))) (name (format " \\label{%s}" (org--math-label name)))
                                   (t "")))))
                  (t (let ((math (cond ((not name) math)
                                       (numbered (format "%s \\label{%s}" math (org--math-label name)))
                                       (t (format "%s \\tag{%s} \\label{%s}" math (org--math-tag-text name)
                                                  (org--math-label name)))))
                           (environment (concat (or lines "equation") (unless numbered "*"))))
                       (if (equal environment "equation*") (format "\\[\n%s\n\\]" math)
                         (format "\\begin{%s}\n%s\n\\end{%1$s}" environment math)))))))))

(org-defblock math (&key numbered (matrix "pmatrix") (hints 'between) environment
                         :link nil :latex-head ("amsmath" "xcolor" "cancel") :html-head (mathjax)
                         :edit-indirect-mode latex-mode :manual "#math"
                         :fontify [:language "latex" :keywords org--math-fontify-keywords]
                         &context backend raw-contents anchor)
  "Display maths, wherein our links ---e.g., red:x, [[doc:fold][f]]--- and Org's *markup* are LaTeX's.

  #+begin_math
  # The bounds, declared once; this line is a comment.
  \\def\\xstart{red:a}
  teal:\\bigoplus_{violet:x[fn::the current element] = \\xstart}^{cyan:b} brown:f(violet:x)   teal:<<Fold>>
  #+end_math

Then [[Fold]] cites the equation, as (Fold) in teal; [[Fold][these words]] link to it.

A calculational proof, each step's hint in teal, beside it, folded until clicked:

  #+begin_math :hints (beside \"{\\\\color{teal} %s}\" folded)
  \\def\\odd#1{(2 #1 - 1)}
    \\sum_{i=1}^{n+1} \\odd{i}
  ={ Peel off the last term }
    \\sum_{i=1}^{n} \\odd{i} + \\odd{(n + 1)}
  ={ By induction, the first $n$ odd numbers sum to $n^2$ }
    n^2 + 2n + 1
  ={ Factor }
    (n + 1)^2   teal:<<Odd Sum>>
  #+end_math

Two numbered lines, aligned at their &s: an Org table, as a bracketed matrix; and a description list, as cases.

  #+begin_math :matrix bmatrix :numbered t
  R_\\theta &=
  | \\cos \\theta | -\\sin \\theta |
  | \\sin \\theta | \\cos \\theta  |
  \\\\
  \\lvert x \\rvert &=
  - x  :: x \\geq 0
  - -x :: otherwise
  #+end_math

HEADER ARGUMENTS

  :hints        How each hint shows ---one of
                  between  between the expressions it relates, maroon, within braces; the default;
                  beside   at its step's end, plain, its column setting it apart;
                  none     not at all.
                Or a list: that LAYOUT, then a FORMAT, LaTeX whose %s is the hint, or folded, or both; e.g.,
                (between folded).  In place of a FORMAT, two strings are what's left and right of each hint, as tall
                as it is, as in (between \"[\" \"\").  Folded hints start as {⋯} in HTML, each shown by a click, a puzzle;
                LaTeX, sans clicks, shows them all.  For a whole file: #+property: header-args:math :hints beside
  :numbered     t numbers each line; once numbers the lines as one equation, split at their &s.
  :matrix       The environment of each Org table; pmatrix by default.
  :environment  The environment, overruling the one the lines imply; e.g., multline* for one long equation, or
                alignat*{2} for columns of a set width.  Sans star, it is numbered, and its #+name: labels it.

COLORS, TOOLTIPS, AND MARKUP

  red:ATOM colors an ATOM: a {group}; \\left(…\\right); a \\command{with}{arguments}; a sizer with its delimiter,
  \\big(; a word; else one character.  [[red:][a + b]] colors a + b.  So too any color, [[color:#ff0066][…]],
  highlight:, web links, and tooltip: and doc:, which hover in HTML; see `org-markup-links'.

  ATOM[fn::TIP], or ATOM[[tooltip:TIP]], is a tooltip, as in prose: in HTML, TIP hovers over ATOM; in LaTeX, TIP is
  a margin note, its number on ATOM.  ATOM[fn:NAME] takes its TIP from a “[fn:NAME] TIP” elsewhere in the buffer,
  so one long tip may serve many atoms.

  [[*Heading][f]], [[#custom-id][f]], and [[id:ID][f]] link f to that section, as a graph's node does.

  *bold* /italic/ _underline_ +cancel+ ~code~ work when the markers hug their text, as in prose; and =some words=
  are prose amidst the maths, as \\text{some words} is.

LAYOUT

  Lines with an & align at it, as in LaTeX's align; else, lines ending in \\\\ are gathered, each centered on a line
  of its own.  Only the block's own & and \\\\ count, not those within a {group} or a cases environment.

  A line break may carry a space of any TeX length, which loosens, or tightens, the gap beneath its line:
    a &= b \\\\\\=[1ex]     ;; a little looser
      &= c \\\\\\=[-4pt]    ;; tighter than usual: a negative length pulls the next line up
      &= d
  There is no least length: 0pt, 0.5pt, and negative ones all serve; ex and em scale with the font, whereas pt
  and px do not.  LaTeX honours a negative length; MathJax's support varies by version, so try it on the page.

  An Org table is a :matrix.  As in Org, a line beginning | is a table; so write \\lvert x \\rvert.

  A description list of “- VALUE :: CONDITION” lines is a cases environment; a CONDITION of mere words, such as
  otherwise, is prose.

HINTS: WHY EACH STEP HOLDS

  “X ={ HINT } Y” states why the step holds, as in a calculational proof; so too any relation, ≤{ … }, \\equiv{ … }.
  The { hugs the relation, and a space or newline follows it; so x ={a} is no hint.  A step runs from its hint to
  the next, wherever the newlines fall, sans our writing \\\\.  A hint may span lines, shown on those lines, a blank
  one a gap; within it, \\=\\[ … \\] is a nested calculation, and an Org list is a list: - or + is a •, 1. stays, each
  level nests a \\quad further in, [X] is ☑, and “TERM :: WORDS” bolds TERM.  We write the line breaks between a hint's lines, so a
  line ending in a line break's space, \\\\\\=[2ex], or a line of only that, sets the space beneath it:

    ={ $l$ and $r$ are neighbours, so … \\\\\\=[2ex]
      \\=\\[ l ≤ k < r ={ we know $r = l + 1$ } l ≤ k < l + 1 \\] \\\\\\=[5ex]
      this little calculation simplifies the range constraint
    }

  In Emacs, a hint looks as a comment does, so we see which {…} is one; TAB on it folds it, as a click does in HTML;
  and M-q within it fills it alone, as prose, whereas M-q elsewhere in the block leaves the maths be.

TAGS AND CITATIONS

  A line ending “COLOR:<<NAME>>”, Org's own target, is tagged NAME, in COLOR; sans COLOR, plain.  [[NAME]] cites it,
  as Org cites a target, and C-c C-o on it visits.  NAME may hold maths, as \\meet or ⊑, or a subscript, as
  <<Base Case_1>>.  A hint's \\=\\[ … \\] may be tagged too: “\\=\\[ 0 + n = n teal:<<Base Case>> \\]”.

  A block's “#+name: NAME” labels its last line, so [[NAME]] cites it too; that line is tagged NAME when unnumbered.

COMMENTS AND DEFINITIONS

  A line “# …” is a comment.  A line beginning \\def, \\let, \\newcommand, \\renewcommand, or \\DeclareMathOperator
  begins a definition, through the line closing its braces: declared, but not shown.  In LaTeX, it goes to the
  preamble; in HTML, MathJax reads it hidden, and then knows it page-wide.

ALONG EACH BACKEND

  HTML       MathJax typesets it, Unicode such as ∀ x ∈ ℕ included.
  LaTeX      Unicode needs #+latex_compiler: lualatex and #+latex_header: \\usepackage{unicode-math};
             else, its symbols are dropped, silently.
  Markdown   A fenced math block, its definitions within, since GitHub forgets them between blocks.

  Inline maths, $red:x$ or \\(red:x\\), reads our links and Org's markup too.  In HTML and LaTeX, it is padded by a
  \\; either side, `org-math-inline-padding', so it stands apart from its prose sans our writing $\\;x\\;$.

  Spacing shows precedence: in “k < r ∧ r ≤ m”, the reader should see at a glance that ∧ binds loosest, joining
  two comparisons, yet TeX sets ∧ as snugly as +.  So an operator of `org-math-padded-operators' ---∧ ∨ ⇒ ≡ by
  default, and their commands \\land \\lor \\Rightarrow \\equiv--- written with a space either side, is set apart by
  `org-math-operator-padding', a \\quad, either side, here and in inline maths: “k < r ∧ r ≤ m” reads as
  “k < r \\quad∧\\quad r ≤ m”.

  Our own spacing overrides it: written tight, “a∧b”, say for a lattice's meet, stays tight; written with spacing of
  our own, “a \\,∧\\, b” or “a \\quad ∧ \\quad b”, keeps ours.  So does a calculation's relation, set apart by its
  \\quads already; and a hint's prose, or a sub- or superscript, is left be.

TROUBLESHOOTING

  “MathJax internal buffer size exceeded; is there a recursive macro call?”  Despite its words, there need be no
  recursion at all: MathJax holds a formula's text in a buffer, of 5 × 1024 characters by default, and gives up
  when expanding a macro ---say, one our \\def declares--- would outgrow it; a long calculation, its hints' markup
  included, suffices.  So a page whose longest maths needs more gets twice that, by itself;
  `org-math-mathjax-max-buffer' fixes the size instead.  A macro that truly calls itself, such as \\def\\x{\\x}, fails
  alike, whatever the size.

IN EMACS

  C-c C-c shows the maths as an image atop the block, until C-c C-c again, or an edit.  C-c C-x C-l, which shows
  Org's own maths as images, shows math blocks too.  C-c ' edits the block in `latex-mode', its hints, tags, and
  colors shown as in the Org buffer."
  (pcase-let ((`(,layout ,format ,folded) (org--math-hints-switch hints)))
    (let ((org--math-tips nil) (org--math-hint-format format) (org--math-hint-folded folded))
      (pcase-let ((`(,definitions . ,shown)
                   (org--math-render raw-contents backend numbered matrix anchor layout environment)))
        (cond ((org-export-markdown-p)
               ;; A fenced math block is displayed already, so \[…\] would be one display too many.
               (let ((shown (and shown (string-remove-suffix "\n\\]" (string-remove-prefix "\\[\n" shown)))))
                 (format "```math\n%s\n```" (string-join (append definitions (and shown (list shown))) "\n"))))
              ((equal backend 'latex)
               (concat (when definitions
                         (org-parse (mapconcat (lambda (d) (replace-regexp-in-string "^" "#+latex_header: " d))
                                               definitions "\n")))
                       shown
                       (org--math-tips-after backend)))
              ;; MathJax reads the page's text, wherein a < would begin an HTML tag.
              (t ;; Hints fold on a click, by their tip and script; see `org--math-hint-styled'.
                 (when (and shown (string-match-p "\\\\osbeHint" shown))
                   (org-html-head-require 'org--tooltip-html-head)
                   (org-html-head-require 'org--math-hint-html-head)
                   ;; The page's first hints define their macros, which MathJax then knows page-wide.
                   (unless org--math-hint-macros-defined
                     (setq org--math-hint-macros-defined t
                           definitions (append (org--math-hint-macros) definitions))))
                 (when shown (org--math-note-length shown))
                 (concat (when definitions
                           (format "<p style=\"display:none\">\\[%s\\]</p>\n"
                                   (org-html-encode-plain-text (string-join definitions "\n"))))
                         (and shown (org-html-encode-plain-text shown))
                         (org--math-tips-after backend))))))))

(org-defblock-attribute math :example "
# C-c C-c shows the block as an image atop it, until C-c C-c again; C-c ' edits it in latex-mode.
#+begin_math
# A line “# …” is a comment; a \\def is declared, page-wide, yet not shown.
\\def\\Sn{\\mathcal{S}_n}
# red:ATOM colors an atom, a {group} or a \\command; ATOM[fn::TIP] hovers TIP over it.
  red:{(1 - r)} · \\Sn[fn::the first $n$ powers of $r$, summed]
# “={ HINT }” says why a step holds; TAB folds it here, as a click does in HTML.
={ Distribute $red:{(1 - r)}$; all but the first and last terms cancel }
  1 - r^n   teal:<<Geometric>>
#+end_math

# Lines align at their &, each but the last ending in \\\\, as in LaTeX's align; an Org table is a pmatrix.
#+begin_math
(x + 1)^2 &= (x + 1)(x + 1) \\\\
          &= x^2 + 2x + 1
#+end_math

# teal:<<Geometric>> tags its line, in teal; [[Geometric]] cites it, as Org cites any target.
By [[Geometric]], $\\Sn = {1 - r^n \\over 1 - r}$ whenever $red:r ≠ 1$.")

;; What C-c C-v C-j offers of each keyword; see `org-special-block-insert-arg'.
(org-defblock-attribute math :arguments
  ((:hints "How each hint shows: between, or beside, its step, or not at all; folded, or in a format of your own"
           ("between" "between the expressions it relates, maroon; the default")
           ("beside" "at its step's end, plain")
           ("none" "not at all")
           ("(between folded)" "between, as {⋯} until clicked, in HTML")
           ("(beside folded)" "beside, as {⋯} until clicked, in HTML")
           ("(between \"[\" \"\")" "between, with [ on its left, and nothing on its right")
           ("(beside \"{\\\\color{teal} %s}\")" "beside, in teal; LaTeX whose %s is the hint")
           ("(beside \"{\\\\color{teal} %s}\" folded)" "beside, in teal, folded"))
   (:numbered "Numbers the lines"
              ("t" "each line")
              ("once" "the lines as one equation, split at their &s"))
   (:matrix "The environment of each Org table"
            ("pmatrix" "( … ); the default")
            ("bmatrix" "[ … ]")
            ("Bmatrix" "{ … }")
            ("vmatrix" "| … |, a determinant")
            ("Vmatrix" "‖ … ‖, a norm")
            ("matrix" "sans delimiters"))
   (:environment "The environment, overruling the one the lines imply; sans star, numbered"
                 ("multline*" "one long equation, broken over lines")
                 ("alignat*{2}" "columns of a set width")
                 ("gather*" "each line centered, none aligned")
                 ("equation" "one numbered equation"))))

;;;; In Emacs ---cdlatex reads a math block as maths

(defvar texmathp-why)

(defun org--math-maths-at-point-p ()
  "Returns whether point is in a math block's maths: its contents, save a hint's prose, yet within that prose's $…$,
or a nested \\=\\[ calculation \\] within the hint; e.g., in “x ={ by $y$ } z”, at x, y, and z, yes, and at “by”
no.  In an Org buffer, or the block's C-c ' buffer; see `org--math-hint-prose-spans'."
  (-when-let (start (and (or org--math-edit-buffer (derived-mode-p 'org-mode)) (org--math-block-contents-start)))
    (let ((end (if org--math-edit-buffer (point-max) (org-element-property :contents-end (org-special-block-at-point))))
          (here (point)))
      (and (<= start here) (< here end)
           (pcase (--first (and (<= (+ start (car it)) here) (< here (+ start (nth 1 it))))
                           (org--math-hint-prose-spans (buffer-substring-no-properties start end)))
             (`(,_ ,_ ,text) (or (<= here (+ start text -1))
                                 (cl-oddp (cl-count ?$ (buffer-substring (+ start text) here)))))
             (_ t))))))

(defun org--math-inside-fragment (inside &optional element)
  "Advice around `org-inside-LaTeX-fragment-p', INSIDE, of ELEMENT: sans ELEMENT, a math block's maths is maths too,
`org--math-maths-at-point-p'; so org-cdlatex-mode's _, ^, ', and TAB act there, as within $…$."
  (or (and (not element) (org--math-maths-at-point-p)) (funcall inside element)))

(defun org--math-texmathp (texmathp &rest args)
  "Advice around AUCTeX's `texmathp', TEXMATHP, of ARGS: a math block's maths is maths, `org--math-maths-at-point-p';
so cdlatex wraps no $…$ about what it inserts there."
  (if (org--math-maths-at-point-p) (progn (setq texmathp-why '("a math block" . 0)) t) (apply texmathp args)))

;;;; C-c C-c ---the maths, as an image atop its block

(defun org--math-preview (raw numbered matrix &optional hints environment)
  "Show the RAW maths of the block at point, NUMBERED and with MATRIX tables, as an image atop the block; if one is
already shown, remove it instead.  An edit to the block, or C-c C-x C-l, removes it too."
  (let* ((block (org-special-block-at-point))
         (beg (org-element-property :post-affiliated block))
         (end (save-excursion (goto-char (org-element-property :end block)) (skip-chars-backward " \t\n") (point)))
         (shown (--first (overlay-get it 'org-math-preview) (overlays-in beg end))))
    (if shown (delete-overlay shown)
      (pcase-let* ((`(,definitions . ,math) (let (org--math-tips) (org--math-render raw 'latex numbered matrix nil hints environment)))
                   (png (make-temp-file "org-math-" nil ".png"))
                   (org-latex-packages-alist (append '(("" "xcolor") ("" "cancel")) org-latex-packages-alist))
                   (overlay (make-overlay beg end)))
        (unless math (user-error "This math block shows no maths, only definitions"))
        (org-create-formula-image (string-join (append definitions (list math)) "\n") png org-format-latex-options
                                  (current-buffer))
        (overlay-put overlay 'org-math-preview t)
        (overlay-put overlay 'org-overlay-type 'org-latex-overlay)
        (overlay-put overlay 'evaporate t)
        (overlay-put overlay 'modification-hooks (list (lambda (o after &rest _) (when after (delete-overlay o)))))
        (overlay-put overlay 'display (create-image png 'png nil :ascent 'center))))
    t))

(org-def-action math (&key numbered (matrix "pmatrix") (hints 'between) environment)
  "Show the maths as an image atop the block; again, to remove it.  See `org--math-preview'."
  (pcase-let ((`(,layout ,format) (org--math-hints-switch hints)))
    (let ((org--math-hint-format format))
      (org--math-preview raw-contents numbered matrix layout environment))))

(defun org--math-preview-region (beg end)
  "Show each math block from BEG to END as an image atop it, as Org's C-c C-x C-l shows its own maths there; a block
shown already is left be.  Org's own images of the maths within a block, such as its \\begin{cases}, are cleared."
  (save-excursion
    (goto-char beg)
    (while (re-search-forward "^[ \t]*#\\+begin_math\\b" end t)
      (unless (--first (overlay-get it 'org-math-preview) (overlays-at (point)))
        (let ((block-end (org-element-property :end (org-special-block-at-point))))
          (org-clear-latex-preview (line-beginning-position) block-end)
          ;; A block of only definitions shows nothing, which is no reason to stop showing the rest.
          (ignore-error user-error (org--block-action-call #'org--math-action 'main-arg))
          (goto-char block-end))))))

(provide 'org-math-block)
;;; org-math-block.el ends here
