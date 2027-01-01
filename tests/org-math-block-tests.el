;;; org-math-block-tests.el --- Tests for the math block, its alignment at &, and citations of its tags  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

;;; Links

(deftest "in maths, COLOR:ATOM colors a {group}, a \\command with its {arguments}, or a word; a group's own links too"
  (should (equal (org--math-markup "red:x + blue:{y + green:z}" 'latex)
                 "{\\color{red}x} + {\\color{blue}{y + {\\color{green}z}}}"))
  (should (equal (org--math-markup "teal:\\bigoplus_{violet:x = red:ab}" 'latex)
                 "{\\color{teal}\\bigoplus}_{{\\color{violet}x} = {\\color{red}ab}}"))
  (should (equal (org--math-markup "red:\\frac{a}{b} + blue:\\mathbb{N}" 'latex)
                 "{\\color{red}\\frac{a}{b}} + {\\color{blue}\\mathbb{N}}")))

(deftest "in maths, COLOR:ATOM right after a $ is a link too, as in a hint's inline maths"
  (should (equal (org--math-markup "\\text{Distribute $red:{(1 - r)}$ over}" 'latex)
                 "\\text{Distribute ${\\color{red}{(1 - r)}}$ over}")))

(deftest "in maths, a COLOR: sans atom is no link, and a word merely ending in a color's name is no link either"
  (should (equal (org--math-markup "f : A \\to B, Fred:x" 'latex) "f : A \\to B, Fred:x")))

(deftest "in maths, [[TYPE:PATH][DESC]] is TYPE's LaTeX, be TYPE of ours or of Org"
  (should (equal (org--math-markup "[[red:][a + b]] [[color:#ff0066][c]] [[color:navy][d]]" 'latex)
                 "{\\color{red}a + b} {\\color[RGB]{255,0,102}c} {\\color{navy}d}"))
  (should (equal (org--math-markup "[[https://orgmode.org][\\mathrm{Org}]] [[file:x.png][x]]" 'latex)
                 "\\href{https://orgmode.org}{\\mathrm{Org}} \\href{x.png}{x}")))

(defun org-math-tests--tips (math backend)
  "(MATH, BACKEND) ↦ (MATH in LaTeX . its tooltips' <template>s, oldest first), each gensym numbered from g1."
  (let ((seed 0) org--math-tips)
    (cl-letf (((symbol-function 'gensym) (lambda (&rest _) (make-symbol (format "g%s" (cl-incf seed))))))
      (cons (org--math-markup math backend) (reverse org--math-tips)))))

(deftest "in maths, a tooltip: is one of tooltips.js', as in prose, its tip a <template> beside the maths; in LaTeX, none"
  (should (equal (org-math-tests--tips "[[tooltip:violet:x][the /current/ element]]" 'html)
                 '("\\class{tooltip osbe-tip-g1}{{\\color{violet}x}}"
                   "<template id=\"osbe-tip-g1\"><p>\nthe <i>current</i> element</p></template>")))
  (should (equal (car (org-math-tests--tips "[[tooltip:violet:x][the current element]]" 'latex))
                 "{{\\color{violet}x}}^{\\textnormal{\\the\\numexpr\\value{footnote}+1\\relax}}")))

;;; Emphasis

(deftest "in maths, Org's emphasis is LaTeX's, when its markers hug their text"
  (should (equal (org--math-markup "*f(a)* + /g/ + _h_ + (+i+) + =j= + ~k~" 'latex)
                 "\\boldsymbol{f(a)} + \\mathit{g} + \\underline{h} + (\\cancel{i}) + \\text{j} + \\texttt{k}")))

(deftest "in maths, markers with mere spacing between them are one operator, not emphasis; e.g., +\\\\!+ is catenation"
  (dolist (operator '("+\\!+" "+\\!\\!+" "=\\!=" "/\\,/"))
    (should (equal (org--math-markup (format "(A, %s, *e*)" operator) 'latex) (format "(A, %s, \\boldsymbol{e})" operator)))))

(deftest "in maths, a space typed between =words= or ~code~ and a term is kept; operators and commands have their own" [math markup]
  (pcase-dolist (`(,typed . ,latex) '(("x =eval e= y"             . "x\\ \\text{eval e}\\ y")
                                      ("~AST~ τ"                  . "\\texttt{AST}\\ τ")
                                      ("f(x) ~is~ =an= (y)"       . "f(x)\\ \\texttt{is}\\ \\text{an}\\ (y)")
                                      ("x_{1} =is= x"             . "x_{1}\\ \\text{is}\\ x")
                                      ("~e~ : τ"                  . "\\texttt{e} : τ")
                                      ("a + ~e~ = b"              . "a + \\texttt{e} = b")
                                      ("(~e~)"                    . "(\\texttt{e})")
                                      ("1 & =if= x \\\\ =so= y"   . "1 & \\text{if}\\ x \\\\ \\text{so}\\ y")
                                      ("\\quad =if= x"            . "\\quad \\text{if}\\ x")
                                      ("\\begin{cases} =if= x"    . "\\begin{cases} \\text{if}\\ x")))
    (should (equal latex (org--math-markup typed 'latex)))))

(deftest "in maths, =words= are prose, as \\\\text{…} is, and ~code~ keeps its spaces; in a hint's prose, =words= are as is"
  (should (equal (org--math-markup "=heard l= ≠ ~heard m~" 'latex) "\\text{heard l} ≠ \\texttt{heard m}"))
  (should (equal (org--math-markup "\\text{by =the= ~heard x~}" 'latex) "\\text{by the $\\texttt{heard x}$}")))

(deftest "in a hint's prose, Org's emphasis is maths about text, $\\textbf{…}$, which MathJax reads; in $…$, maths'"
  (should (equal (org--math-markup "\\text{by *induction*, /twice/, on ~n~ and $*x*$}" 'latex)
                 "\\text{by $\\textbf{induction}$, $\\textit{twice}$, on $\\texttt{n}$ and $\\boldsymbol{x}$}")))

(define-org-call-test "a math block's matrix table may compute its entries by #+TBLFM:, which is Org's, not maths"
  :call (org--math-block 'latex "
M =
| 1 | 2 | 3 |
| 4 | 5 | 9 |
#+TBLFM: $3=$1+$2" nil)
  :returns "#+begin_export latex
\\[
M =
\\begin{pmatrix} 1 & 2 & 3 \\\\ 4 & 5 & 9 \\end{pmatrix}
\\]
#+end_export")

(org-deftest "C-c C-c on a math block's matrix table computes its #+TBLFM: formulas, as for any Org table"
  :text "
#+begin_math
M =
| 1 | 2 |   |
| 4 | 5 |   |
#+TBLFM: $3=$1+$2
#+end_math"
  :at "#+TBLFM"
  (org-ctrl-c-ctrl-c)
  (should (string-match-p (regexp-quote "| 1 | 2 | 3 |") (buffer-string)))
  (should (string-match-p (regexp-quote "| 4 | 5 | 9 |") (buffer-string))))

(define-org-call-test "a math block's hint may hold an Org table, a matrix, as a line of maths amid its prose"
  :call (org--math-block 'latex "
M ={ as
     | 1 | 0 |
     | 0 | 1 |
   is the identity } I" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
M &\\quad = \\quad I && \\begin{array}[t]{@{}l@{}} \\text{as} \\\\ \\begin{pmatrix} 1 & 0 \\\\ 0 & 1 \\end{pmatrix} \\\\ \\text{is the identity} \\end{array}
\\end{align*}
#+end_export")

(deftest "in maths, markers that are arithmetic, sub- and superscripts are left be"
  (dolist (math '("a = b = c" "a*b*c" "x_i_j" "a^* b^*" "{a/b/c}" "1 + 2 + 3"))
    (should (equal (org--math-markup math 'latex) math))))

;;; The block

(define-org-call-test "a math block is display maths; in HTML, a < is escaped, lest it begin a tag"
  :call (org--math-block 'html "
red:0 < 1" nil)
  :returns "#+begin_export html
\\[
{\\color{red}0} &lt; 1
\\]
#+end_export")

(define-org-call-test "a math block's definitions are hidden in HTML, wherein MathJax reads them page-wide"
  :call (org--math-block 'html "
\\def\\N{blue:\\mathbb{N}}
0 \\in \\N" nil)
  :returns "#+begin_export html
<p style=\"display:none\">\\[\\def\\N{{\\color{blue}\\mathbb{N}}}\\]</p>
\\[
0 \\in \\N
\\]
#+end_export")

(define-org-call-test "a math block's definitions go to the LaTeX preamble; a block of only definitions shows nothing"
  :call (org--math-block 'latex "
\\newcommand{\\N}{\\mathbb{N}}" nil)
  :returns "#+latex_header: \\newcommand{\\N}{\\mathbb{N}}
#+begin_export latex

#+end_export")

;;; Alignment ---lines aligned at a top-level &

(deftest "a math block's top-level marks are its &, \\\\, and { outside every {group} and \\begin…\\end, each with its position"
  (should (equal (org--math-top-level-marks "a &= b \\\\ c &= d") '(("&" . 2) ("\\\\" . 7) ("&" . 12))))
  ;; An escaped \\& or \\{ is none; a {group}'s own opening brace is, but nothing within it.
  (should (equal (org--math-top-level-marks "\\text{Q\\&A} = \\{ x \\} \\cases{1 & n \\cr 0 & m}")
                 '(("{" . 5) ("{" . 28))))
  (should (equal (org--math-top-level-marks "f &= \\begin{cases} 1 & n = 0 \\\\ 0 & n > 0 \\end{cases}")
                 '(("&" . 2) ("{" . 46)))))

(deftest "a tag's name may hold maths, \\meet or ⊑, shown in $…$; its label is a key LaTeX's and MathJax's links take alike"
  (should (equal (org--math-tag-text "Distributivity of \\meet") "Distributivity of $\\meet$"))
  (should (equal (org--math-tag-text "⊑-Definition") "$⊑$-Definition"))
  (should (equal (org--math-tag-text "Golden Rule") "Golden Rule"))
  (should (equal (org--math-label "Distributivity of \\meet") "Distributivity of meet"))
  (should (equal (org--math-label "⊑-Definition") "u2291-Definition"))
  ;; A plain name is its own label, so a document's labels stay as they were.
  (should (equal (org--math-label "Golden Rule") "Golden Rule")))

(define-org-export-test "a math block's tag of a name with maths shows it, and [[NAME]] cites it by that very name"
  :to latex
  :input "
          #+begin_math
          (p \\join q) \\meet r = (p \\meet r) \\join (q \\meet r)   teal:<<Distributivity of \\meet>>
          #+end_math
          By [[Distributivity of \\meet]]."
  :equals "\\[
(p \\join q) \\meet r = (p \\meet r) \\join (q \\meet r)   \\tag{$\\color{teal}{\\text{Distributivity of $\\meet$}}$} \\label{Distributivity of meet}
\\]
By \\eqref{Distributivity of meet}.
")

(define-org-call-test "a math block whose lines have an & is an align; its COLOR:<<NAME>> a \\tag; its last \\ dropped"
  :call (org--math-block 'latex "x &= x + 0 \\\\
x + 0 &= 0 + x   blue:<<Symmetry>>" nil)
  :returns "#+begin_export latex
\\begin{align*}
x &= x + 0 \\\\
x + 0 &= 0 + x   \\tag{$\\color{blue}{\\text{Symmetry}}$} \\label{Symmetry}
\\end{align*}
#+end_export")

(define-org-call-test "an aligned math block that is :numbered t is LaTeX's align, sans a trailing \\ that would number an empty line"
  :call (org--math-block 'latex "a &= b \\\\
c &= d \\\\
" nil :numbered t)
  :returns "#+begin_export latex
\\begin{align}
a &= b \\\\
c &= d
\\end{align}
#+end_export")

(define-org-call-test "an aligned math block escapes & and < in HTML, which MathJax then reads as LaTeX"
  :call (org--math-block 'html "0 &< 1" nil)
  :returns "#+begin_export html
\\begin{align*}
0 &amp;&lt; 1
\\end{align*}
#+end_export")

(define-org-call-test "an aligned math block keeps its definitions and tables, as any math block does"
  :call (org--math-block 'latex "
\\def\\N{\\mathbb{N}}
M &=
| 1 & 0 |
| 0 & 1 |
" nil)
  :returns "#+latex_header: \\def\\N{\\mathbb{N}}
#+begin_export latex
\\begin{align*}
M &=
\\begin{pmatrix} 1 & 0 \\\\ 0 & 1 \\end{pmatrix}
\\end{align*}
#+end_export")

(define-org-export-test "an aligned math block reads our links, Org's emphasis, and :let shorthands"
  :to latex
  :input "
          #+begin_math :let (-> \"\\\\Rightarrow\" == \"\\\\equiv\")
          *p* -> q &== red:\\neg p \\lor q   blue:<<Implication>>
          #+end_math
          By [[Implication]], p -> p."
  :equals "\\begin{align*}
\\boldsymbol{p} \\quad\\Rightarrow\\quad q &\\equiv {\\color{red}\\neg} p \\quad\\lor\\quad q   \\tag{$\\color{blue}{\\text{Implication}}$} \\label{Implication}
\\end{align*}
By \\eqref{Implication}, p -> p.
")

;;; Cases ---whose & and \\ are their own, not the block's

(define-org-call-test "a math block's \\begin{cases} keeps its & and \\\\, so the block is one equation, neither aligned nor gathered"
  :call (org--math-block 'latex "
n! = \\begin{cases}
1 & n = 0 \\\\
n \\cdot (n - 1)! & n > 0
\\end{cases}" nil)
  :returns "#+begin_export latex
\\[
n! = \\begin{cases}
1 & n = 0 \\\\
n \\cdot (n - 1)! & n > 0
\\end{cases}
\\]
#+end_export")

(define-org-call-test "a math block's plain-TeX \\cases{…} keeps its &, so the block is one equation"
  :call (org--math-block 'latex "
\\lvert x \\rvert = \\cases{x & x \\geq 0 \\cr -x & x < 0}" nil :numbered t)
  :returns "#+begin_export latex
\\begin{equation}
\\lvert x \\rvert = \\cases{x & x \\geq 0 \\cr -x & x < 0}
\\end{equation}
#+end_export")

(define-org-call-test "a math block's lines may align at & around cases, whose own & and \\\\ are left be"
  :call (org--math-block 'latex "
f(n) &= \\begin{cases} 1 & n = 0 \\\\ 0 & n > 0 \\end{cases}   teal:<<Indicator>>
g(n) &= 1 - f(n)" nil)
  :returns "#+begin_export latex
\\begin{align*}
f(n) &= \\begin{cases} 1 & n = 0 \\\\ 0 & n > 0 \\end{cases}   \\tag{$\\color{teal}{\\text{Indicator}}$} \\label{Indicator} \\\\
g(n) &= 1 - f(n)
\\end{align*}
#+end_export")

(define-org-call-test "a math block's lines that end in \\\\ around cases are gathered, by their own \\\\ alone"
  :call (org--math-block 'latex "
a = \\begin{cases} 1 & p \\\\ 0 & q \\end{cases} \\\\
b = 2" nil)
  :returns "#+begin_export latex
\\begin{gather*}
a = \\begin{cases} 1 & p \\\\ 0 & q \\end{cases} \\\\
b = 2
\\end{gather*}
#+end_export")

;;; Atoms

(deftest "in maths, red:\\left(…\\right) colors the whole bracketing, as a group of \\left( alone is an error"
  (should (equal (org--math-markup "red:\\left( x \\right) + y" 'latex) "{\\color{red}\\left( x \\right)} + y"))
  (should (equal (org--math-markup "red:\\left( \\left[ x \\right] \\right) + y" 'latex)
                 "{\\color{red}\\left( \\left[ x \\right] \\right)} + y")))

(deftest "in maths, a sizer's atom holds its delimiter; and a COLOR: sans word or group colors one character"
  (should (equal (org--math-markup "red:\\big( x blue:\\Big\\langle" 'latex)
                 "{\\color{red}\\big(} x {\\color{blue}\\Big\\langle}"))
  (should (equal (org--math-markup "a red:+ b red:→ c" 'latex) "a {\\color{red}+} b {\\color{red}→} c")))

;;; Footnotes

(deftest "in maths, ATOM[fn::TIP] hovers TIP over ATOM in HTML, a \\command{with}{arguments} being one atom"
  (should (equal (car (org-math-tests--tips "x[fn::the current element] + \\frac{a}{b}[fn::a ratio]" 'html))
                 "\\class{tooltip osbe-tip-g1}{x} + \\class{tooltip osbe-tip-g2}{\\frac{a}{b}}"))
  (should (equal (car (org-math-tests--tips "violet:x[fn::the current element]" 'html))
                 "{\\color{violet}\\class{tooltip osbe-tip-g1}{x}}"))
  ;; In LaTeX, as a prose tooltip is: a margin note, numbered at its ATOM; maths holds no \\marginpar, so it follows.
  (-let [(math . notes) (org-math-tests--tips "x[fn::the current element] + \\frac{a}{b}[fn::a ratio]" 'latex)]
    (should (equal math (concat "{x}^{\\textnormal{\\the\\numexpr\\value{footnote}+1\\relax}}"
                                " + {\\frac{a}{b}}^{\\textnormal{\\the\\numexpr\\value{footnote}+2\\relax}}")))
    (should (equal (length notes) 2))
    (should (string-prefix-p "\\refstepcounter{footnote}\\newsavebox" (car notes)))
    (should (string-match-p "\\marginpar.*" (car notes)))
    (should (string-match-p "the current element" (car notes)))))

(deftest "a page that merely mentions MathJax in prose still gets MathJax, which typesets its maths"
  (should (string-match-p "window.MathJax" (org-export-string-as "
MathJax typesets this.
#+begin_math
x = red:y
#+end_math" 'html))))

(deftest "a page whose only tooltips are in maths still gets tooltips.js, which shows them"
  ;; The maths' tooltips are noted in a temporary buffer, whereas the page's head is the export buffer's to note.
  (let ((org-special-block-add-html-extra t))
    (should (string-match-p "tooltip-box" (org-export-string-as "
#+begin_math
x[fn::the current element]
#+end_math" 'html)))))

(deftest "a page with inline maths pads it by `org-math-inline-padding' either side, in its head, once; with nil, not"
  (let* ((org-special-block-add-html-extra t)
         (rule "mjx-container:not([display=\"true\"]) { padding: 0 0.2778em; }")
         (page (org-export-string-as "We want $l \\;𝒞\\; r$, and $x$ too." 'html)))
    (should (string-match-p (regexp-quote rule) page))
    (should (= 1 (cl-count-if (lambda (_) t) (s-match-strings-all (regexp-quote rule) page))))
    (let ((org-math-inline-padding "1em"))
      (should (string-match-p (regexp-quote "{ padding: 0 1em; }") (org-export-string-as "$x$" 'html))))
    (let ((org-math-inline-padding nil))
      (should-not (string-match-p "mjx-container" (org-export-string-as "$x$" 'html))))
    (should-not (string-match-p "mjx-container" (org-export-string-as "No maths here." 'html)))))

(deftest "a LaTeX document with inline maths pads it by `org-math-inline-padding', TeX's \\mathsurround, once; with nil, not"
  (let ((line "\\setlength{\\mathsurround}{0.2778em}")
        (doc (org-export-string-as "We want $l \\;𝒞\\; r$, and \\(x\\) too." 'latex)))
    (should (string-match-p (regexp-quote (concat line "\n\\begin{document}")) doc))
    (should (= 1 (length (s-match-strings-all (regexp-quote line) doc)))))
  (let ((org-math-inline-padding nil))
    (should-not (string-match-p "mathsurround" (org-export-string-as "$x$" 'latex))))
  (should-not (string-match-p "mathsurround" (org-export-string-as "No maths here." 'latex))))

(deftest "a page whose maths outgrows MathJax's 5 KB buffer gets twice its longest maths; a short page keeps the default"
  (let* ((steps (mapconcat (lambda (i) (format "={ step %d, by a reason that runs on for a while } x_{%d}" i i))
                           (number-sequence 1 40) "\n"))
         (page (org-export-string-as (format "#+begin_math\n\\def\\C{\\mathcal{C}}\n\\C ∧ x_0\n%s\n#+end_math" steps) 'html))
         (size (and (string-match "tex: { maxBuffer: \\([0-9]+\\)," page) (string-to-number (match-string 1 page)))))
    (should size)
    (should (> size (* 5 1024)))
    (should (zerop (% size 1024))))
  (should-not (string-match-p "maxBuffer" (org-export-string-as "#+begin_math\nx = y\n#+end_math" 'html))))

(deftest "`org-math-mathjax-max-buffer' fixes MathJax's buffer, even for a page of short maths"
  (let ((org-math-mathjax-max-buffer 100000))
    (should (string-match-p "tex: { maxBuffer: 100000," (org-export-string-as "We know $x$." 'html)))))

(define-org-call-test "a math block's tooltips' <template>s follow its display, outside the maths MathJax reads"
  :call (cl-letf (((symbol-function 'gensym) (lambda (&rest _) (make-symbol "g1"))))
          (org--math-block 'html "
x[fn::the current element] < 1" nil))
  :returns "#+begin_export html
\\[
\\class{tooltip osbe-tip-g1}{x} &lt; 1
\\]
<template id=\"osbe-tip-g1\"><p>
the current element</p></template>
#+end_export")

(deftest "in maths, ATOM[[tooltip:TIP]], sans description, is ATOM[fn::TIP]; a lone one hovers over itself, as in prose"
  (should (equal (org-math-tests--tips "violet:x[[tooltip:The current element]] = a" 'html)
                 (org-math-tests--tips "violet:x[fn::The current element] = a" 'html)))
  (should (equal (org-math-tests--tips "{} + [[tooltip:Alone]]" 'html)
                 (org-math-tests--tips "{} + [[tooltip:Alone][Alone]]" 'html)))
  (should (equal (org-math-tests--tips "x = tooltip:XXX" 'html) (org-math-tests--tips "x = [[tooltip:XXX][XXX]]" 'html))))

(deftest "in maths, ATOM[fn:NAME] hovers NAME's definition over ATOM, as ATOM[fn::TIP] hovers TIP; one tip serves many"
  (with-temp-buffer
    (org-mode)
    (insert "\n[fn:elt] The /current/ element.\n")
    (should (equal (org-math-tests--tips "x[fn:elt] + y[fn:elt]" 'html)
                   (org-math-tests--tips "x[fn::The /current/ element.] + y[fn::The /current/ element.]" 'html)))
    (should-error (org--math-markup "x[fn:nowhere]" 'html) :type 'user-error)))

(deftest "in maths, a section link, [[*Heading]], [[#custom-id]], or [[id:ID]], links its description to that section"
  (should (equal (org--math-markup "[[*Folds][\\oplus]] + [[#fold][f]]" 'html) "\\href{*Folds}{\\oplus} + \\href{#fold}{f}"))
  (should (equal (org--math-markup "[[id:42][\\oplus]]" 'latex) "\\hyperref[id:42]{\\oplus}"))
  ;; Sans description, the heading shows, as text; Markdown's maths has no links.
  (should (equal (org--math-markup "[[*Folds]]" 'html) "\\href{*Folds}{\\text{Folds}}"))
  (should (equal (let ((org-export-current-backend 'md)) (org--math-markup "[[*Folds][f]]" 'html)) "f")))

(deftest "a math block's section links reach the section's anchor once exported, in HTML and LaTeX; an unknown one stays"
  (let ((org "
#+begin_math
[[*Folds][f]] + [[#fold][g]] + [[*Nowhere][h]]
#+end_math
* Folds
:PROPERTIES:
:CUSTOM_ID: fold
:END:"))
    (should (s-contains-p "\\href{#fold}{f} + \\href{#fold}{g} + \\href{*Nowhere}{h}" (org-export-string org 'html)))
    (let ((latex (org-export-string org 'latex)))
      (should (string-match "\\\\label{\\([^}]+\\)}" latex))
      (should (s-contains-p (format "\\hyperref[%s]{f} + \\hyperref[%1$s]{g} + \\hyperref[*Nowhere]{h}" (match-string 1 latex))
                            latex)))))

;;; Structure

(deftest "a math block's description items are cases: each term a value, each description its condition, prose as text"
  (should (equal (org--math-cases "
n! =
- 1 :: n = 0
- n · (n-1)! :: otherwise
+ 1")
                 "
n! =
\\begin{cases} 1 & n = 0 \\\\ n · (n-1)! & \\text{otherwise} \\end{cases}
+ 1")))

(define-org-call-test "a math block's cases are LaTeX's own, whose & aligns no lines of the block"
  :call (org--math-block 'latex "
\\lvert x \\rvert =
- x :: x ≥ 0
- -x :: otherwise" nil)
  :returns "#+begin_export latex
\\[
\\lvert x \\rvert =
\\begin{cases} x & x ≥ 0 \\\\ -x & \\text{otherwise} \\end{cases}
\\]
#+end_export")

(define-org-call-test "a math block's “# …” lines are Org comments, which TeX would read as a macro's parameter"
  :call (org--math-block 'latex "
# The identity, for one.
x = x" nil)
  :returns "#+begin_export latex
\\[
x = x
\\]
#+end_export")

(define-org-call-test "a math block's definition runs through the line that closes its braces; in HTML, it is escaped"
  :call (org--math-block 'html "
\\newcommand{\\lt}[2]{
  #1 < #2}
\\lt{a}{b}" nil)
  :returns "#+begin_export html
<p style=\"display:none\">\\[\\newcommand{\\lt}[2]{
  #1 &lt; #2}\\]</p>
\\[
\\lt{a}{b}
\\]
#+end_export")

(define-org-call-test "a math block's multiline definition is one #+latex_header: line per line"
  :call (org--math-block 'latex "
\\newcommand{\\pair}[2]{
  \\langle #1, #2 \\rangle}" nil)
  :returns "#+latex_header: \\newcommand{\\pair}[2]{
#+latex_header:   \\langle #1, #2 \\rangle}
#+begin_export latex

#+end_export")

(define-org-call-test "a math block's Org table is a matrix, sans its rules; :matrix names its environment"
  :call (org--math-block 'latex "
I =
| red:1 | 0 |
|-------+---|
| 0     | 1 |" nil :matrix "bmatrix")
  :returns "#+begin_export latex
\\[
I =
\\begin{bmatrix} {\\color{red}1} & 0 \\\\ 0 & 1 \\end{bmatrix}
\\]
#+end_export")

(define-org-call-test "a math block's lines that end in \\\\ are gathered; :numbered t numbers them"
  :call (org--math-block 'latex "
a = b \\\\
c = d" nil :numbered t)
  :returns "#+begin_export latex
\\begin{gather}
a = b \\\\
c = d
\\end{gather}
#+end_export")

(define-org-call-test "a math block's COLOR:<<NAME>> is a colored \\tag, labelled NAME; tagged lines are gathered"
  :call (org--math-block 'latex "
a = b   blue:<<One>>
c = d   red:<<Two>>" nil)
  :returns "#+begin_export latex
\\begin{gather*}
a = b   \\tag{$\\color{blue}{\\text{One}}$} \\label{One} \\\\
c = d   \\tag{$\\color{red}{\\text{Two}}$} \\label{Two}
\\end{gather*}
#+end_export")

(deftest "a tag is Org's target, so it may hold spaces; a _ is a subscript: <<Base Case_1>> is “Base Case₁”"
  (let ((html (org-export-string-as "
#+begin_math
a = b   <<Base Case_1>>
#+end_math
By [[Base Case_1]]." 'html t)))
    (should (string-match-p (regexp-quote "\\tag{Base Case$_1$} \\label{Base Caseu005f1}") html))
    (should (string-match-p (regexp-quote "By \\eqref{Base Caseu005f1}.") html))))

(deftest "a math block's <<NAME>> sans color is a plain \\tag; its brackets delimit it, so a hint's \\[ … \\] may hold one"
  (should (string-match-p (regexp-quote "a = b   \\tag{One} \\label{One}") (org--math-block 'latex "a = b   <<One>>" nil)))
  ;; Within a hint's nested calculation, an aligned, a tag is no \\tag but NAME in brackets, anchored as MathJax's are.
  (let ((html (org-export-string-as "
#+begin_math
  x
={ as \\[ 0 + n = n   teal:<<Base Case>> \\] says }
  y
={ by the [[Base Case]] }
  z
#+end_math" 'html t)))
    (should (string-match-p (regexp-quote "0 + n = n   \\qquad \\cssId{mjx-eqn:Base_Case}{{\\color{teal}\\text{(Base Case)}}}") html))
    (should-not (string-match-p (regexp-quote "\\tag{") html))
    ;; Its citation links to that anchor, as no \\eqref reaches it.
    (should (string-match-p (regexp-quote "\\text{by the $\\href{#mjx-eqn%3ABase_Case}{\\text{(Base Case)}}$}") html)))
  (should (string-match-p (regexp-quote "\\hypertarget{Base Case}")
                          (org-export-string-as "#+begin_math\nx ={ as \\[ 0 + n = n <<Base Case>> \\] } y\n#+end_math" 'latex t))))

(define-org-call-test "a math block that is :numbered t, of one line, is LaTeX's equation"
  :call (org--math-block 'latex "
e^{i\\pi} + 1 = 0" nil :numbered t)
  :returns "#+begin_export latex
\\begin{equation}
e^{i\\pi} + 1 = 0
\\end{equation}
#+end_export")

(org-deftest "C-c C-o on [[NAME]] visits the line tagged COLOR:<<NAME>>, as Org's own target; else a \\tag{…NAME…}; else Org's own search"
  :text "
By [[Golden Rule]], [[⊑-Definition]], and [[Leibniz]].
#+begin_math
p \\land q &\\equiv p \\equiv q \\equiv p \\lor q   orange:<<Golden Rule>>
p ⊑ q &\\equiv p \\land q \\equiv p   blue:<<⊑-Definition>>
#+end_math
\\begin{equation} x = y \\Rightarrow f(x) = f(y) \\tag{Leibniz} \\end{equation}"
  (dolist (case '(("[[Golden Rule]]" . "<<Golden Rule>>") ("[[⊑-Definition]]" . "<<⊑-Definition>>") ("[[Leibniz]]" . "\\\\begin{equation}")))
    (goto-char (point-min))
    (search-forward (car case))
    (backward-char 3)
    (org-open-at-point)
    (should (looking-at-p (cdr case)))))

;;; Names ---Org's own #+name: labels the block

(define-org-export-test "a named math block that is :numbered t is labelled by its #+name:, which [[NAME]] cites"
  :to latex
  :input "
          #+name: Euler
          #+begin_math :numbered t
          e^{i\\pi} + 1 = 0
          #+end_math
          By [[Euler]]."
  :equals "\\begin{equation}
e^{i\\pi} + 1 = 0 \\label{Euler}
\\end{equation}
By \\eqref{Euler}.
")

(define-org-export-test "a named math block sans numbers is tagged by its #+name:, so [[NAME]] has a name to cite"
  :to latex
  :input "
          #+name: Euler
          #+begin_math
          e^{i\\pi} + 1 = 0
          #+end_math"
  :equals "\\[
e^{i\\pi} + 1 = 0 \\tag{Euler} \\label{Euler}
\\]
")

(org-deftest "C-c C-o on [[NAME]] visits the math block named NAME"
  :text "
By [[Euler]].
#+name: Euler
#+begin_math
e^{i\\pi} + 1 = 0
#+end_math"
  (search-forward "Euler")
  (org-open-at-point)
  (should (looking-at-p "#\\+name: Euler")))

(define-org-export-test "[[NAME][words]] links its words to the equation tagged NAME, in LaTeX as in HTML for MathJax"
  :to latex
  :input "
          #+begin_math
          a = b   teal:<<Golden Rule>>
          #+end_math
          By [[Golden Rule][the /rule/ of thumb]]."
  :equals "\\[
a = b   \\tag{$\\color{teal}{\\text{Golden Rule}}$} \\label{Golden Rule}
\\]
By \\hyperref[Golden Rule]{the \\emph{rule} of thumb}.
")

(deftest "[[NAME]] in HTML is MathJax's \\eqref, and [[NAME][words]] a link to its anchor; in Markdown, (NAME)"
  (let ((org "#+begin_math\na = b   teal:<<Golden Rule>>\n#+end_math\nBy [[Golden Rule]], or [[Golden Rule][the rule]]."))
    (should (string-match-p (regexp-quote "By \\eqref{Golden Rule}, or <a href=\"#mjx-eqn%3AGolden_Rule\">the rule</a>.")
                            (org-export-string-as org 'html t)))
    (should (string-match-p (regexp-quote "By (Golden Rule), or the rule.") (org-export-string-as org 'md t)))))

(deftest "[[NAME]] within maths is \\eqref too; a source listing's, and a link to no tag, are Org's as ever"
  (let ((latex (org-export-string-as "
#+begin_math
a = b   teal:<<Golden Rule>>
#+end_math
#+begin_math
c = d \\quad \\text{by } [[Golden Rule]]
#+end_math
#+begin_src org
By [[Golden Rule]].
#+end_src
* A heading
See [[A heading]]." 'latex t)))
    (should (string-match-p (regexp-quote "c = d \\quad \\text{by } \\eqref{Golden Rule}") latex))
    (should (string-match-p (regexp-quote "By [[Golden Rule]].") latex))
    (should (string-match-p (regexp-quote "See \\ref{sec:") latex))))

(deftest "[[NAME]] within a hint's prose is maths therein, $…$, as MathJax reads no macro in \\text{…}; its words, text"
  (let ((html (org-export-string-as "
#+begin_math
a = b   teal:<<Golden Rule>>
#+end_math
#+begin_math
c ={ by [[Golden Rule]], or [[Golden Rule][the rule]] } d
#+end_math" 'html t)))
    (should (string-match-p (regexp-quote "\\text{by $\\eqref{Golden Rule}$, or $\\href{#mjx-eqn%3AGolden_Rule}{\\text{the rule}}$}")
                            html))))

;;; Hints ---REL{ HINT } aligns its line at REL, the hint in a column of its own

(define-org-call-test "a math block's “REL{ HINT }” aligns its line at REL, the HINT at the line's end, before its \\\\"
  :call (org--math-block 'latex "
(a + b)^2 ={ by expanding } a^2 + 2ab + b^2 \\\\
≥{ as squares are nonnegative } 2ab" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
(a + b)^2 &\\quad = \\quad a^2 + 2ab + b^2 && \\text{by expanding} \\\\
&\\quad ≥ \\quad 2ab && \\text{as squares are nonnegative}
\\end{align*}
#+end_export")

(define-org-call-test "a math block's line before a hint's ends there, since a hint begins a step; so it needs no \\\\"
  :call (org--math-block 'latex "
p \\land q ={ Golden Rule } p = q = p \\lor q
          ={ by symmetry } q \\land p \\\\
          ={ by me and my ideas } p \\land q" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
p \\quad\\land\\quad q &\\quad = \\quad p = q = p \\quad\\lor\\quad q && \\text{Golden Rule} \\\\
&\\quad = \\quad q \\quad\\land\\quad p && \\text{by symmetry} \\\\
&\\quad = \\quad p \\quad\\land\\quad q && \\text{by me and my ideas}
\\end{align*}
#+end_export")

(deftest "a math block's step runs from one hint to the next, wherever its newlines fall; as LaTeX reads them, they are spaces"
  (let ((squeeze (lambda (s) (replace-regexp-in-string "[ \t\n]+" " " s))))
    (should (equal (funcall squeeze (org--math-block 'latex "
p \\land q ={ Golden Rule } p = q = & p \\lor q
          ={ by symmetry } q \\land & p
          ={ by me and my ideas } & p \\land q" nil))
                   (funcall squeeze (org--math-block 'latex "
  p \\land q
={ Golden Rule }
  p = q = & p \\lor q
={ by symmetry }
  q \\land & p
={ by me and my ideas }
& p \\land q" nil))))))

(define-org-call-test "a math block's hint goes at its step's end, before the tag there; a step may begin a line's middle"
  :call (org--math-block 'latex "
\\def\\N{\\mathbb{N}}
p \\land q
={ Golden Rule }
p = q   blue:<<Step>>
={ by symmetry } q = p ={ by reflexivity } q = p" nil :hints 'beside)
  :returns "#+latex_header: \\def\\N{\\mathbb{N}}
#+begin_export latex
\\begin{align*}
p \\quad\\land\\quad q
&\\quad = \\quad
p = q && \\text{Golden Rule}   \\tag{$\\color{blue}{\\text{Step}}$} \\label{Step} \\\\
&\\quad = \\quad q = p && \\text{by symmetry} \\\\ &\\quad = \\quad q = p && \\text{by reflexivity}
\\end{align*}
#+end_export")

(define-org-call-test "a math block's definition right before a hint's line is left be, as no line of maths"
  :call (org--math-block 'latex "
\\def\\N{\\mathbb{N}}
x ={ by definition } \\N" nil :hints 'beside)
  :returns "#+latex_header: \\def\\N{\\mathbb{N}}
#+begin_export latex
\\begin{align*}
x &\\quad = \\quad \\N && \\text{by definition}
\\end{align*}
#+end_export")

(define-org-call-test "a math block's hint comes before its line's tag; a hint may hold {groups} of its own"
  :call (org--math-block 'latex "
x ={ by {IH} } y   blue:<<Step>>" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
x &\\quad = \\quad y && \\text{by {IH}}   \\tag{$\\color{blue}{\\text{Step}}$} \\label{Step}
\\end{align*}
#+end_export")

(define-org-export-test "a math block's hint follows a :let shorthand's relation, as in a calculational proof"
  :to latex
  :input "
          #+begin_math :let (== \"\\\\equiv\") :hints beside
          p =={ by definition } q
          #+end_math"
  :equals "\\begin{align*}
p &\\quad \\equiv \\quad q && \\text{by definition}
\\end{align*}
")

(define-org-call-test "a math block's hint may span lines, its { followed by a newline; it shows on those lines"
  :call (org--math-block 'latex "
\\zero + \\suc \\zero
  ={
Addition moves the $\\suc$-s from the left argument to the
  right.
}
  \\suc (\\zero + \\zero)" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
\\zero + \\suc \\zero
&\\quad = \\quad
\\suc (\\zero + \\zero) && \\begin{array}[t]{@{}l@{}} \\text{Addition moves the $\\suc$-s from the left
argument to the} \\\\ \\text{right.} \\end{array}
\\end{align*}
#+end_export")

(define-org-call-test "a math block's hint keeps its blank lines, as gaps between its paragraphs"
  :call (org--math-block 'latex "
x ={ First, this.

     Then, that. } y" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
x &\\quad = \\quad y && \\begin{array}[t]{@{}l@{}} \\text{First, this.} \\\\  \\\\ \\text{Then, that.}
\\end{array}
\\end{align*}
#+end_export")

(define-org-call-test "a math block's hint may hold a nested calculation, \\[ … \\], its own hints read alike"
  :call (org--math-block 'latex "
x ={ Why? Let me explain:
     \\[    x
        ={ hint 1 } x′
        ={ hint 2 } y \\]
     So there.
   } y" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
x &\\quad = \\quad y && \\begin{array}[t]{@{}l@{}} \\text{Why? Let me explain:} \\\\ \\begin{aligned}[t] x
&\\quad = \\quad x′ && \\text{hint 1} \\\\ &\\quad = \\quad y && \\text{hint 2} \\end{aligned} \\\\ \\text{So
there.} \\end{array}
\\end{align*}
#+end_export")

(define-org-call-test "a math block's nested calculation may nest a calculation in turn"
  :call (org--math-block 'latex "
a ={ \\[ a ={ \\[ a ={ inmost } b \\] } b \\] } b" nil :hints 'beside)
  :returns "#+begin_export latex
\\begin{align*}
a &\\quad = \\quad b && \\begin{aligned}[t] a &\\quad = \\quad b && \\begin{aligned}[t] a &\\quad = \\quad
b && \\text{inmost} \\end{aligned} \\end{aligned}
\\end{align*}
#+end_export")

(define-org-call-test "a math block :hints between sets each hint on a row of its own, between the expressions it relates"
  :call (org--math-block 'latex "
\\def\\N{\\mathbb{N}}
  x
={ why x is y } y   blue:<<Step>>
≤{ why y is below z,
   over lines } z" nil :hints 'between)
  :returns "#+latex_header: \\def\\N{\\mathbb{N}}
#+begin_export latex
\\begin{align*}
& x
\\\\ = & \\quad {\\color[RGB]{128,0,0} \\left\\lbrace \\text{why x is y} \\right\\rbrace} \\notag \\\\ & y
\\tag{$\\color{blue}{\\text{Step}}$} \\label{Step} \\\\
≤ & \\quad {\\color[RGB]{128,0,0} \\left\\lbrace \\begin{array}{@{}l@{}} \\text{why y is below z,} \\\\
\\text{over lines} \\end{array} \\right\\rbrace} \\notag \\\\ & z
\\end{align*}
#+end_export")

(deftest "a math block's hint in HTML is clickable, to fold it to …, its tooltip saying so; LaTeX's is no such thing"
  (let ((html (org--math-block 'html "x ={ h } y" nil :hints 'beside)))
    (should (string-match-p (regexp-quote "\\osbeHint{\\text{h}}{\\osbeBesideFold}") html))
    (should (string-match-p (regexp-quote "\\def\\osbeHint#1#2{\\class{tooltip osbe-tip-hint osbe-hint}{\\class{osbe-hint-body}{#1}\\class{osbe-hint-fold}{#2}}}")
                            html))
    (should (string-match-p (regexp-quote "\\def\\osbeBesideFold{\\lbrace\\,\\cdots\\,\\rbrace}") html)))
  ;; Between expressions, the fold is in the hint's maroon, its braces of a line's height, not a tall hint's.
  (let ((html (let ((org--math-hint-macros-defined nil)) (org--math-block 'html "x ={ h } y" nil))))
    (should (string-match-p (regexp-quote "\\osbeHint{\\osbeBetween{\\text{h}}}{\\osbeBetweenFold}") html))
    (should (string-match-p (regexp-quote "\\def\\osbeBetween#1{{\\color[RGB]{128,0,0} \\left\\lbrace #1 \\right\\rbrace}}") html))
    (should (string-match-p (regexp-quote "\\def\\osbeBetweenFold{{\\color[RGB]{128,0,0} \\lbrace\\,\\cdots\\,\\rbrace}}") html)))
  (should-not (string-match-p "class" (org--math-block 'latex "x ={ h } y" nil))))

(deftest "a page defines its hints' macros once, in its first block with hints, before their first use"
  (let* ((page (org-export-string-as "#+begin_math\nx = y\n#+end_math\n\n#+begin_math\nx ={ h } y\n#+end_math\n\n#+begin_math\na ={ g } b\n#+end_math" 'html t))
         (defs (s-match-strings-all (regexp-quote "\\def\\osbeHint#1#2") page)))
    (should (= 1 (length defs)))
    (should (< (string-match (regexp-quote "\\def\\osbeHint#1#2") page) (string-match (regexp-quote "\\osbeHint{") page))))
  (should-not (string-match-p "osbeHint" (org-export-string-as "#+begin_math\nx = y\n#+end_math" 'html t))))

(deftest "a hint's markup is a macro call, so a long calculation's TeX stays short: 40 hints, under 4 KB"
  (let* ((steps (mapconcat (lambda (i) (format "={ step %d } x_{%d}" i i)) (number-sequence 1 40) "\n"))
         (html (org--math-block 'html (concat "x_0\n" steps) nil))
         (shown (substring html (+ 4 (string-match "</p>" html)))))
    (should (< (length shown) 4096))))

(deftest "a page whose maths has hints carries their tip and the script by which a click folds them, in its head"
  (let* ((page (org-export-string-as "#+begin_math\nx ={ h } y\n#+end_math" 'html))
         (head (substring page 0 (string-match "</head>" page))))
    (should (string-match-p (regexp-quote "<template id=\"osbe-tip-hint\">") head))
    (should (string-match-p (regexp-quote "classList.toggle('osbe-folded')") head))
    ;; A click on a link within a hint, such as a [[NAME]] citing a tag, follows it, rather than folding the hint.
    (should (string-match-p (regexp-quote "if (!hint || event.target.closest('a')) return;") head))
    (should (string-match-p "tooltip-box" head))
    ;; A hint is plainly a hint, so it wears no tooltip's dotted underline; as two classes, the rule outranks .tooltip.
    (should (string-match-p (regexp-quote ".tooltip.osbe-hint { border-bottom: none; }") head))
    ;; A shift-click toggles every hint of its proof, as C-TAB does in Emacs; the tip says so.
    (should (string-match-p "shiftKey" head))
    (should (string-match-p "shift-click" head))))

(deftest "a math block's hint color is LaTeX's and MathJax's alike: #RRGGBB as RGB, since MathJax has no HTML model"
  (should (equal (org--math-color "#800000") "[RGB]{128,0,0}"))
  (should (equal (org--math-color "teal") "{teal}")))

(deftest "a math block's :hints sets them between its expressions, in maroon braces; or beside, plain; or none"
  (should (string-match-p (regexp-quote "= & \\quad {\\color[RGB]{128,0,0} \\left\\lbrace \\text{h} \\right\\rbrace}")
                          (org--math-block 'latex "x ={ h } y" nil)))
  (should (string-match-p (regexp-quote "&& \\text{h}\n") (org--math-block 'latex "x ={ h } y" nil :hints 'beside)))
  ;; A list gives the layout a format of our own, its %s the hint; a color is LaTeX's, within it.
  (should (string-match-p (regexp-quote "&& {\\color{teal} \\langle \\text{h} \\rangle}")
                          (org--math-block 'latex "x ={ h } y" nil :hints '(beside "{\\color{teal} \\langle %s \\rangle}"))))
  ;; Two strings are what's left and right of the hint, in the layout's maroon; an empty one is nothing.
  (should (string-match-p (regexp-quote "= & \\quad {\\color[RGB]{128,0,0} \\left[ \\text{h} \\right.}")
                          (org--math-block 'latex "x ={ h } y" nil :hints '(between "[" ""))))
  (should (equal (org--math-hints-switch '(between "{" "}" folded))
                 '(between "{\\color[RGB]{128,0,0} \\left\\lbrace %s \\right\\rbrace}" t)))
  ;; none hides hints from the export; their steps remain, as a compact chain.
  (let ((hidden (org--math-block 'latex "x ={ h } y" nil :hints 'none)))
    (should-not (string-match-p "\\\\text{h}" hidden))
    (should (string-match-p (regexp-quote "x &\\quad = \\quad y\n") hidden))))

(deftest "a math block's :hints may be folded, so a page's reader clicks to see each; LaTeX, sans clicks, shows them"
  (let ((html (org--math-block 'html "x ={ h } y" nil :hints '(between folded))))
    (should (string-match-p (regexp-quote "\\osbeHintFolded{\\osbeBetween{\\text{h}}}{\\osbeBetweenFold}") html))
    (should (string-match-p (regexp-quote "\\def\\osbeHintFolded#1#2{\\class{tooltip osbe-tip-hint osbe-hint osbe-folded}") html)))
  ;; Folding hides the whole hint, its format's tall bracket too; the fold is the format about a lone ⋯.
  (should (string-match-p (regexp-quote (concat "\\osbeHintFolded{{\\color{teal} \\langle \\text{h} \\rangle}}"
                                                "{{\\color{teal} \\langle \\cdots \\rangle}}"))
                          (org--math-block 'html "x ={ h } y" nil :hints '(between "{\\color{teal} \\langle %s \\rangle}" folded))))
  (should (string-match-p (regexp-quote "\\text{h}") (org--math-block 'latex "x ={ h } y" nil :hints '(between folded)))))

(define-org-call-test "a math block's REL{GROUP}, ^{ 2 }, \\frac{ a }{ b }, and a REL{ … } within cases are no hints"
  :call (org--math-block 'latex "
x ={a} + \\frac{ a }{ b }^{ 2 } = \\begin{cases} y ={ no } z & p \\end{cases}" nil)
  :returns "#+begin_export latex
\\[
x ={a} + \\frac{ a }{ b }^{ 2 } = \\begin{cases} y ={ no } z & p \\end{cases}
\\]
#+end_export")

;;; Numbered once ---many lines, one number

(define-org-export-test "a math block :numbered once whose lines align is one equation, split; its #+name: labels it"
  :to latex
  :input "
          #+name: Square
          #+begin_math :numbered once
          (a + b)^2 &= (a + b)(a + b) \\\\
          &= a^2 + 2ab + b^2
          #+end_math"
  :equals "\\begin{equation}
\\begin{split}
(a + b)^2 &= (a + b)(a + b) \\\\
&= a^2 + 2ab + b^2
\\end{split} \\label{Square}
\\end{equation}
")

(define-org-call-test "a math block's :environment names its environment, its arguments too, overruling what its lines imply"
  :call (org--math-block 'latex "
a &= b & c &= d \\\\
e &= f & g &= h" nil :environment "alignat*{2}")
  :returns "#+begin_export latex
\\begin{alignat*}{2}
a &= b & c &= d \\\\
e &= f & g &= h
\\end{alignat*}
#+end_export")

(define-org-export-test "a math block's :environment, sans star, is numbered; its #+name: labels it, which [[NAME]] cites"
  :to latex
  :input "
          #+name: Long
          #+begin_math :environment multline
          a + b + c \\\\
          + d + e
          #+end_math
          By [[Long]]."
  :equals "\\begin{multline}
a + b + c \\\\
+ d + e \\label{Long}
\\end{multline}
By \\eqref{Long}.
")

(define-org-call-test "a math block :numbered once whose lines are gathered is one equation, gathered"
  :call (org--math-block 'latex "
a = 1 \\\\
b = 2" nil :numbered 'once)
  :returns "#+begin_export latex
\\begin{equation}
\\begin{gathered}
a = 1 \\\\
b = 2
\\end{gathered}
\\end{equation}
#+end_export")

(define-org-call-test "a math block :numbered once takes its one tag out of the split, onto the whole equation"
  :call (org--math-block 'latex "
x &= y   blue:<<Sym>>
&= z" nil :numbered 'once)
  :returns "#+begin_export latex
\\begin{equation}
\\begin{split}
x &= y \\\\
&= z
\\end{split} \\tag{$\\color{blue}{\\text{Sym}}$} \\label{Sym}
\\end{equation}
#+end_export")

(deftest "a math block :numbered once refuses two tags, as one equation has one number"
  (should-error (org--math-block 'latex "x &= y   blue:<<A>>\n&= z   red:<<B>>" nil :numbered 'once) :type 'user-error))

;;; Inline maths ---$…$ reads our markup too

(define-org-export-test "inline maths, $…$ and \\(…\\), reads our links and Org's emphasis, as a math block does"
  :to latex
  :input "We have $red:x + *y*$ and \\(blue:z\\)."
  :equals "We have \\({\\color{red}x} + \\boldsymbol{y}\\) and \\({\\color{blue}z}\\).
")

(deftest "inline maths' tooltip is a margin note in LaTeX, after the maths, which holds no \\marginpar"
  (let ((latex (exporting "Let $x[fn::the current element] = 1$." :to latex)))
    (should (string-prefix-p "Let \\({x}^{\\textnormal{\\the\\numexpr\\value{footnote}+1\\relax}} = 1\\)\\refstepcounter" latex))
    (should (string-match-p "\\\\marginpar{.*}.*\\\\(\\\\)\\.\n*\\'" latex))))

(deftest "inline maths is read, but a bare LaTeX command in prose, such as \\ref{…}, is no maths, and is left be"
  (dolist (backend '(latex html))
    (let ((out (org-export-string-as "See \\ref{sec:red:x}, by $red:y$." backend t)))
      (should (string-match-p (regexp-quote "\\ref{sec:red:x}") out))
      (should (string-match-p (regexp-quote "{\\color{red}y}") out)))))

(define-org-export-test "inline maths reads our links in HTML too, for MathJax"
  :to html
  :input "We have $red:x$."
  :equals "<p>
We have \\({\\color{red}x}\\).</p>
")

;;; In Emacs

(org-deftest "a math block shows each COLOR:ATOM in its color, as the maths reads it, and each tag in its color" [fontify]
  :text "
#+begin_math
teal:\\bigoplus_{violet:x = red:a}^{cyan:b}   blue:<<Fold>>
#+end_math"
  (font-lock-ensure)
  (search-forward "red:")
  (should (member '(:foreground "red") (ensure-list (get-text-property (point) 'face))))
  ;; Org's own plain link would run on to “cyan:b”; ours stops at the atom.
  (search-forward "}^{")
  (should-not (member '(:foreground "red") (ensure-list (get-text-property (point) 'face))))
  (search-forward "cyan:")
  (should (member '(:foreground "cyan") (ensure-list (get-text-property (point) 'face))))
  (search-forward "<<Fold")
  (should (member '(:inherit org-target :foreground "blue") (ensure-list (get-text-property (point) 'face)))))

(org-deftest "a math block looks as a #+begin_src latex block does, with our links and Org's emphasis atop" [fontify]
  :text "
#+begin_math
\\def\\xstart{red:a}
\\sum_{i = red:a} *f*
#+end_math"
  (font-lock-ensure)
  (search-forward "\\def")
  (should (memq 'font-lock-keyword-face (ensure-list (get-text-property (1- (point)) 'face))))
  (should (memq 'org-block (ensure-list (get-text-property (1- (point)) 'face))))
  (search-forward "red:")
  (should (member '(:foreground "red") (ensure-list (get-text-property (point) 'face))))
  ;; Org's link face is gone from the brace after the atom, which keeps LaTeX's look.
  (forward-char 1)
  (should-not (member '(:foreground "red") (ensure-list (get-text-property (point) 'face))))
  (should (memq 'org-block (ensure-list (get-text-property (point) 'face))))
  (search-forward "*f")
  (should (memq 'bold (ensure-list (get-text-property (point) 'face)))))

(deftest "C-c ' edits a math block in latex-mode"
  (should (eq (alist-get "math" org--block-edit-special-handlers nil nil #'equal) 'org-math--do-edit-special)))

(org-deftest "C-c ' edits a math block in latex-mode, which shows its hints and tags as the Org buffer does"
  :text "
#+begin_math
x ={ by IH } y   blue:<<Step>>
={ by symmetry } z
#+end_math"
  :at "by IH"
  (org-edit-special)
  (unwind-protect
      (progn
        (should (derived-mode-p 'latex-mode))
        (font-lock-ensure)
        (dolist (hint '("by IH" "by symmetry"))
          (goto-char (point-min))
          (search-forward hint)
          (should (memq 'org-math-hint (ensure-list (get-text-property (1- (point)) 'face)))))
        (goto-char (point-min))
        (search-forward "<<Step")
        (should (member '(:inherit org-target :foreground "blue") (ensure-list (get-text-property (1- (point)) 'face)))))
    (org-edit-src-abort)))

(org-deftest "C-c C-c within a math block shows its maths as an image atop it; C-c C-c again removes the image"
  :text "
#+begin_math
red:x^2 + y^2 = z^2
#+end_math"
  :at "y^2"
  (skip-unless (and (executable-find "latex") (executable-find "dvipng")))
  ;; Sans a display, as in batch, Org's colors are unspecified; we name them.
  (setq-local org-format-latex-options (org-combine-plists org-format-latex-options '(:foreground "Black" :background "White")))
  (org-ctrl-c-ctrl-c)
  (let ((image (--first (overlay-get it 'org-math-preview) (overlays-in (point-min) (point-max)))))
    (should image)
    (should (eq (overlay-get image 'org-overlay-type) 'org-latex-overlay)))
  (org-ctrl-c-ctrl-c)
  (should-not (--first (overlay-get it 'org-math-preview) (overlays-in (point-min) (point-max)))))

(org-deftest "C-c C-x C-l, which previews Org's own maths in a region, previews each math block therein too"
  :text "
#+begin_math
x^2 + y^2 = z^2
#+end_math
#+begin_math
a &= b
#+end_math"
  (skip-unless (and (executable-find "latex") (executable-find "dvipng")))
  (setq-local org-format-latex-options (org-combine-plists org-format-latex-options '(:foreground "Black" :background "White")))
  ;; Org's own previewing wants a window system, which batch lacks; so we call what it is advised with.
  (should (advice-member-p #'org--math-preview-region 'org--latex-preview-region))
  (org--math-preview-region (point-min) (point-max))
  (should (= 2 (length (--filter (overlay-get it 'org-math-preview) (overlays-in (point-min) (point-max))))))
  ;; Again, the blocks shown are left be, not toggled off.
  (org--math-preview-region (point-min) (point-max))
  (should (= 2 (length (--filter (overlay-get it 'org-math-preview) (overlays-in (point-min) (point-max))))))
  ;; And Org's own clearing clears ours, as they are LaTeX overlays to it.
  (org-clear-latex-preview (point-min) (point-max))
  (should-not (--first (overlay-get it 'org-math-preview) (overlays-in (point-min) (point-max)))))

(org-deftest "a math block's COLOR:<<NAME>> shows as Org's target, in COLOR; plain sans one Emacs knows" [fontify]
  :text "
#+begin_math
x &= y   blue:<<Symmetry>>
y &= z   notacolor:<<Mystery>>
z &= w   <<Plain>>
#+end_math
blue:<<Symmetry>> outside a math block is left be."
  (font-lock-ensure)
  (search-forward "<<Symmetry")
  (should (member '(:inherit org-target :foreground "blue") (ensure-list (get-text-property (point) 'face))))
  (search-forward "<<Mystery")
  (should (memq 'org-target (ensure-list (get-text-property (point) 'face))))
  (search-forward "<<Plain")
  (should (memq 'org-target (ensure-list (get-text-property (point) 'face))))
  (search-forward "<<Symmetry")
  (should-not (member '(:inherit org-target :foreground "blue") (ensure-list (get-text-property (point) 'face)))))

(org-deftest "a math block's hint, “REL{ HINT }”, shows as a comment, as the export reads it; LaTeX's own groups do not" [fontify]
  :text "
#+begin_math
x ={ by {IH} } y ={ this too, the next step } z \\\\
\\frac{ a }{ b } ={a} \\begin{cases} p ={ nor this } q \\end{cases}
\\leq{ by monotonicity } w
#+end_math"
  (font-lock-ensure)
  (search-forward "by {IH")
  (should (memq 'org-math-hint (ensure-list (get-text-property (point) 'face))))
  (search-forward "this too")
  (should (memq 'org-math-hint (ensure-list (get-text-property (point) 'face))))
  (dolist (plain '("{ a }" "{a}" "nor this"))
    (search-forward plain)
    (should-not (memq 'org-math-hint (ensure-list (get-text-property (1- (point)) 'face)))))
  (search-forward "by monotonicity")
  (should (memq 'org-math-hint (ensure-list (get-text-property (1- (point)) 'face)))))

(org-deftest "a math block's hint may span lines, and shows as a comment throughout" [fontify]
  :text "
#+begin_math
\\zero + \\suc \\zero
  ={
Addition moves the suc-s
  right.
}
  \\suc \\zero
#+end_math"
  (font-lock-ensure)
  (dolist (hint '("Addition" "right."))
    (search-forward hint)
    (should (memq 'org-math-hint (ensure-list (get-text-property (1- (point)) 'face))))))

(org-deftest "M-q within a math block's hint fills the hint alone, as prose; the maths around it is left be"
  :text "
#+begin_math
\\zero + \\suc \\zero   blue:<<Start>>
  ={
Addition moves the suc-s from the left argument to the
  right, one at a time.
}
  \\suc \\zero
#+end_math"
  :at "suc-s"
  (let ((fill-column 30))
    (fill-paragraph))
  (should (equal (buffer-string) "
#+begin_math
\\zero + \\suc \\zero   blue:<<Start>>
  ={
Addition moves the suc-s from
the left argument to the
right, one at a time.
}
  \\suc \\zero
#+end_math")))

(org-deftest "M-q within a math block's hint fills the paragraph at point alone; a nested calculation is left be"
  :text "
#+begin_math
x ={ First paragraph, left as it
     is.

     Second paragraph, which is rather long indeed.
     \\[ x
        ={ a nested hint, left be } y \\]
   } y
#+end_math"
  :at "rather long"
  (let ((fill-column 30) (before (buffer-string)))
    (fill-paragraph)
    (should (equal (buffer-string)
                   (replace-regexp-in-string "Second paragraph, which is rather long indeed."
                                             "Second paragraph, which\n     is rather long indeed." before t t)))
    ;; Within the nested calculation, M-q leaves all be.
    (search-forward "nested hint")
    (setq before (buffer-string))
    (fill-paragraph)
    (should (equal (buffer-string) before))))

(org-deftest "TAB on a math block's hint folds it to ={…}, and TAB again unfolds it; the text itself is untouched"
  :text "
#+begin_math
x ={ a long reason,
     over lines } y
#+end_math"
  :at "long reason"
  (let ((before (buffer-string))
        (folds (lambda () (--filter (overlay-get it 'org-math-hint-fold) (overlays-in (point-min) (point-max))))))
    (org-cycle)
    (should (equal (mapcar (lambda (o) (list (buffer-substring (overlay-start o) (overlay-end o)) (overlay-get o 'display)))
                           (funcall folds))
                   '((" a long reason,\n     over lines " "…"))))
    (should (equal (buffer-string) before))
    ;; On its relation too.
    (goto-char (point-min))
    (search-forward "x =")
    (backward-char)
    (org-cycle)
    (should-not (funcall folds))))

(org-deftest "C-TAB in a math block folds all its hints, unless all are folded, whence it unfolds them; so too under C-c '"
  :text "
#+begin_math
x ={ one } y ={ two } z
#+end_math
Outside."
  :at "x ="
  (let ((folds (lambda () (length (--filter (overlay-get it 'org-math-hint-fold) (overlays-in (point-min) (point-max)))))))
    (should (eq (key-binding (kbd "C-<tab>")) 'org--math-cycle-hints))
    ;; One folded already: C-TAB folds the rest.
    (search-forward "one")
    (org--math-fold-hint)
    (should (= 1 (funcall folds)))
    (call-interactively #'org--math-cycle-hints)
    (should (= 2 (funcall folds)))
    (call-interactively #'org--math-cycle-hints)
    (should (= 0 (funcall folds)))
    ;; Outside a math block, C-TAB is as ever.
    (search-forward "Outside")
    (should-not (eq (key-binding (kbd "C-<tab>")) 'org--math-cycle-hints))
    (goto-char (point-min))
    (search-forward "one")
    (org-edit-special)
    (unwind-protect
        (progn (should (eq (key-binding (kbd "C-<tab>")) 'org--math-cycle-hints))
               (call-interactively #'org--math-cycle-hints)
               (should (= 2 (funcall folds))))
      (org-edit-src-abort))))

(org-deftest "TAB folds a hint in a math block's C-c ' buffer too; elsewhere there, TAB does as latex-mode's"
  :text "
#+begin_math
x ={ a reason } y
#+end_math"
  :at "a reason"
  (org-edit-special)
  (unwind-protect
      (let ((folds (lambda () (--filter (overlay-get it 'org-math-hint-fold) (overlays-in (point-min) (point-max))))))
        (should org--math-edit-mode)
        (goto-char (point-min))
        (search-forward "a reason")
        (call-interactively (key-binding (kbd "TAB")))
        (should (equal (mapcar (lambda (o) (overlay-get o 'display)) (funcall folds)) '("…")))
        (call-interactively (key-binding (kbd "TAB")))
        (should-not (funcall folds))
        ;; Off a hint, TAB is latex-mode's own.
        (goto-char (point-min))
        (should-not (org--math-fold-hint)))
    (org-edit-src-abort)))

(org-deftest "on a math block's hint, eldoc says what it is, how to write it, and that TAB folds it; off it, nothing"
  :text "
#+begin_math
x ={ a reason } y
#+end_math"
  :at "a reason"
  (let (said)
    (org--math-hint-eldoc (lambda (doc &rest plist) (setq said (cons doc plist))))
    (should (string-match-p "TAB" (car said)))
    (should (string-match-p (regexp-quote "REL{ REASON }") (car said)))
    (setq said nil)
    (goto-char (point-min))
    (search-forward "x =")
    (backward-char 3)
    (org--math-hint-eldoc (lambda (doc &rest _) (setq said doc)))
    (should-not said)
    ;; So too in its C-c ' buffer.
    (search-forward "a reason")
    (org-edit-special)
    (unwind-protect
        (progn (goto-char (point-min))
               (search-forward "a reason")
               (org--math-hint-eldoc (lambda (doc &rest _) (setq said doc)))
               (should (string-match-p "TAB" said)))
      (org-edit-src-abort))))

(org-deftest "cdlatex reads a math block's contents as maths, as within $…$; a hint's prose is no maths, but its $…$ is"
  :text "
Prose.
#+begin_math
x ={ by $y + 1$, of course } z
#+end_math"
  (let ((at (lambda (needle &optional back)
              (goto-char (point-min)) (search-forward needle) (backward-char (or back 1))
              (list (org--math-maths-at-point-p) (and (org-inside-LaTeX-fragment-p) t)))))
    (should (equal (funcall at "x =") '(t t)))
    (should (equal (funcall at "} z") '(t t)))
    (should (equal (funcall at "+ 1") '(t t)))
    (should (equal (funcall at "of course") '(nil nil)))
    (should (equal (funcall at "Prose") '(nil nil)))
    (should (equal (funcall at "#+begin_math") '(nil nil)))
    ;; cdlatex's own test, texmathp, of AUCTeX, agrees; were it absent, we stand one in.
    (let ((stubbed (not (fboundp 'texmathp))))
      (when stubbed (defun texmathp () nil))
      (unwind-protect
          (progn (funcall at "x =")
                 (should (texmathp))
                 (funcall at "of course")
                 (should-not (texmathp)))
        (when stubbed (fmakunbound 'texmathp))))))

(org-deftest "M-q within a math block, but not a hint, leaves the maths be, as it is no prose"
  :text "
#+begin_math
a + b
  = c   blue:<<Start>>
#+end_math"
  :at "a + b"
  (let ((before (buffer-string)) (fill-column 10))
    (fill-paragraph)
    (should (equal (buffer-string) before))))

(org-deftest "a math block's & shows as a keyword, since lines align there; an escaped \\& is LaTeX's alone" [fontify]
  :text "
#+begin_math
\\text{Q\\&A} &= 42
#+end_math"
  (font-lock-ensure)
  (search-forward "\\&")
  ;; LaTeX shows \\& as one command; were & marked as where lines align, it would wear a face more than \\.
  (should (equal (get-text-property (- (point) 2) 'face) (get-text-property (1- (point)) 'face)))
  (search-forward "&")
  (should (memq 'font-lock-keyword-face (ensure-list (get-text-property (1- (point)) 'face)))))

(deftest "~code~ in maths shows as typed, each character that TeX reserves escaped; its markup, honoured" [math]
  (should (equal (org--math-markup "x ~a_{b}~" 'latex) "x\\ \\texttt{a$\\_$\\{b\\}}"))
  (should (equal (org--math-markup "\\text{by ~a_1 & 5%~}" 'html) "\\text{by $\\texttt{a$\\_$1 $\\&$ 5$\\%$}$}"))
  (should (equal (org--math-markup "~f red:{two *b*}~" 'html)
                 "\\texttt{f ${\\color{red}\\text{two $\\textbf{b}$}}$}")))

(deftest "the tips of a block's text and maths alike are numbered in the order they are written" [math]
  (let ((org--math-tips nil))
    (should (string-match-p "{x}.*footnote}\\+1.*{\\\\text{law}}.*footnote}\\+2.*{y}.*footnote}\\+3"
                            (org--math-markup "x[fn::a] \\text{the law[fn::b]} y[fn::c]" 'latex)))
    (should (equal 3 (length org--math-tips)))))

(deftest "a \\text{ never closed is left be, for TeX to report" [math]
  (should (equal (org--math-markup "x \\text{a" 'latex) "x \\text{a")))

(deftest "text may hold lone brackets, as an interval does" [math]
  (dolist (text '("on (0, 1]" "on [0, 1)" "a ] b"))
    (should (equal (org--math-markup (format "x \\text{%s} *y*" text) 'latex) (format "x \\text{%s} \\boldsymbol{y}" text)))))

(deftest "a run of = is a relation, never =words=, whether a hint is beside it or not" [math]
  (dolist (backend '(html latex))
    (should (string-search "p == q == p" (org--math-markup "p == q == p" backend)))
    (let ((out (org--math-block backend "p ∧ q =={ Golden Rule } p == q == r\n=={ by symmetry } s" nil)))
      (should (string-search "p == q == r" out))
      (should-not (string-search "\\text{=" out)))))

(deftest "a bare tooltip in text hovers over the atom before it, else over itself; a plain one, over itself" [math]
  (dolist (org '("\\text{z tooltip:tip}" "\\text{z tooltip:{tip}}" "\\text{z [[tooltip:tip]]}"))
    (let ((org--math-tips nil))
      (should (string-match-p "z \\$\\\\class{[^}]+}{\\\\text{tip}}" (org--math-markup org 'html))))))

(deftest "keys, and the parts of a badge, are read whole in maths" [math]
  (should (equal (org--math-markup "x + badge:stars|42|green + y" 'html) "x + \\text{stars 42} + y"))
  (should (string-search "\\texttt{C-c z}" (org--math-markup "x + kbd:C-c_z + y" 'html))))

(deftest "a doc: link's name may hold hyphens, in maths and in its text, as in prose; doc:n-1 is one less than an n" [math]
  (let ((org--docs '(("natural-number" "Natural" "0, 1, …") ("n" "En" "a number"))) (org--math-tips nil))
    (should (string-match-p "{Natural} \\+ x\\'" (org--math-markup "doc:natural-number + x" 'html)))
    (should (string-match-p "{\\\\text{Natural}}\\$, so}\\'" (org--math-markup "\\text{a doc:natural-number, so}" 'html)))
    (should (string-match-p "{En}-1\\'" (org--math-markup "doc:n-1" 'html)))
    ;; Emacs' own documentation serves too.
    (should (string-match-p "{thread-first} \\+ x\\'" (org--math-markup "doc:thread-first + x" 'html)))))

(deftest "a block's link shows no Org, though the block's rendering holds some, as a solution's does" [links]
  (dolist (backend '(html latex))
    (let ((out (org-export-string-as "a solution:why b" backend t)))
      (should (string-search "why" out))
      (should-not (string-search "#+" out)))))

(deftest "a link of Org's own, as to a file, leads in maths, and in its text, where it leads in prose" [math links]
  (pcase-dolist (`(,link ,html ,latex)
                 '(("file:x.pdf" "x.pdf" "x.pdf") ("./x_1.pdf" "./x_1.pdf" "./x\\_1.pdf") ("../x.pdf" "../x.pdf" "../x.pdf")
                   ("/tmp/a/" "file:///tmp/a/" "file:///tmp/a/") ("file:notes.org" "notes.html" "notes.org")
                   ("mailto:a@b.c" "mailto:a@b.c" "mailto:a@b.c")))
    (pcase-dolist (`(,backend ,url) `((html ,html) (latex ,latex)))
      (ert-info ((format "%s in %s" link backend))
        (should (equal (org--math-markup (format "[[%s][w]] + 1" link) backend) (format "\\href{%s}{w} + 1" url)))
        (should (string-search (format "\\href{%s}{\\text{w}}" url)
                               (org--math-markup (format "\\text{see [[%s][w]]}" link) backend))))))
  (should (equal (org--math-markup "[[file:x_1.pdf]]" 'html) "\\href{x_1.pdf}{\\text{x$\\_$1.pdf}}")))

(deftest "a link to a relative file, amid an exported tooltip, leads to that file, not to a section" [links]
  (should (string-search "<a href=\"./x.pdf\">w</a>" (org-export-string-as "a tooltip:{see [[./x.pdf][w]]} b" 'html t)))
  (should-not (string-search "osbe-link" (org-export-string-as "a tooltip:{see [[./x.pdf][w]]} b" 'html t))))

(provide 'org-math-block-tests)
;;; Citations with words, and definitions page-wide

(deftest "a citation's words keep their own markup, within the link; issue: [[N][_w_]] showed w as a subscript" [math]
  (let ((html (org-export-string "By [[splits][_splits_]].\n\n#+begin_math\na = b   teal:<<splits>>\n#+end_math")))
    (should (string-search "<a href=\"#mjx-eqn%3Asplits\"><span class=\"underline\">splits</span></a>" html))))

(deftest "a math block's \\def opens the page, so formulas above it know it; issue: $x \\Z y$ above it erred" [math]
  (let* ((page (with-temp-buffer
                 (insert "Above: $x \\Zed y$.\n\n#+begin_math\n\\def\\Zed{\\quad Z \\quad}\nx \\Zed y\n#+end_math\n")
                 (org-mode)
                 (org-export-as 'html)))
         (body (string-search "<body" page)))
    (should (< body (string-search "\\def\\Zed" page) (string-search "Above:" page)))
    ;; Moved, not copied.
    (should (= 1 (s-count-matches (regexp-quote "\\def\\Zed") page)))))

;;; org-math-block-tests.el ends here

;;; Several tags on one line: aliases of its first

(deftest "a line's later tags are aliases of its first: one \\tag, and a citation of any name cites it" [math tags]
  (let ((latex (org-export-string "
#+begin_math
p ⊑ q ≡ p ⊓ q = p   blue:<<⊑-Definition>> <<Order>> <<Meet law>>
#+end_math
By [[⊑-Definition]], [[Order]], and [[Meet law][the meet law]]." 'latex)))
    (should (equal 1 (s-count-matches "\\\\tag{" latex)))
    (should-not (string-search "<<Order>>" latex))
    (should (equal 2 (s-count-matches (regexp-quote (format "\\eqref{%s}" (org--math-label "⊑-Definition"))) latex)))
    (should (string-search (format "\\hyperref[%s]{the meet law}" (org--math-label "⊑-Definition")) latex)))
  (let ((html (org-export-string "
#+begin_math
x = y   <<First>> <<Second>>
#+end_math
See [[Second]].")))
    (should (equal 1 (s-count-matches "\\\\tag{" html)))
    (should (string-search "\\eqref{First}" html))))

(deftest "a hint's line ending in a line break's space, \\\\[2ex], sets the space beneath its row; a blank line beside a nested calculation is a gap" [math hints]
  ;; We write the line breaks between a hint's rows, so its spaces are ours to place.
  (should (equal (org--math-hint "so … \\\\[2ex]\n\\[ a ={ b } c \\] \\\\[5ex]\nthen" t)
                 (concat "\\begin{array}{@{}l@{}} \\text{so …} \\\\[2ex] "
                         "\\begin{aligned}[t] & a \\\\ = & \\quad {\\color[RGB]{128,0,0} \\left\\lbrace \\text{b} \\right\\rbrace} \\\\ & c \\end{aligned} \\\\[5ex] "
                         "\\text{then} \\end{array}")))
  ;; A line of only the space widens the line break above it; at either end, it separates nothing.
  (should (equal (org--math-hint "one\n\\\\[1ex]\ntwo\n\\\\[3ex]" t)
                 "\\begin{array}{@{}l@{}} \\text{one} \\\\[1ex] \\text{two} \\end{array}"))
  ;; A blank line is a gap, beside a nested calculation too.
  (should (equal (org--math-hint "why\n\n\\[ a = c \\]\n\nso")
                 "\\begin{array}[t]{@{}l@{}} \\text{why} \\\\  \\\\ \\begin{aligned}[t] a = c \\end{aligned} \\\\  \\\\ \\text{so} \\end{array}")))

(deftest "a nested calculation within a hint shows as maths, not as the hint's prose; its own hints are prose again" [math hints]
  (with-temp-buffer
    (insert "#+begin_math\n  x\n={ so\n  \\[\n  l \\leq k\n  ={ we know }\n  l = k\n  \\]\n  after\n}\n  y\n#+end_math\n")
    (let ((org-inhibit-startup t)) (org-mode))
    (org-special-block-extras-mode 1)
    (font-lock-ensure)
    (cl-flet ((hint-at (needle) (goto-char (point-min)) (search-forward needle) (goto-char (match-beginning 0))
                (list (and (memq 'org-math-hint (ensure-list (get-text-property (point) 'face))) t)
                      (and (org--math-maths-at-point-p) t))))
      ;; Each (HINT-FACE? MATHS?).
      (should (equal (hint-at "so") '(t nil)))
      (should (equal (hint-at "l \\leq") '(nil t)))
      (should (equal (hint-at "we know") '(t nil)))
      (should (equal (hint-at "l = k") '(nil t)))
      (should (equal (hint-at "after") '(t nil))))))

;;; Lists in hints ---a hint's prose reads Org's lists, as all its markup

(defun org-math-test--hint-lines (prose)
  "Returns the lines of a hint's PROSE, each (PREFIX . WORDS), as the interpreter math-hint reads them."
  (plist-get (org-interpret-org 'math-hint prose) :rows))

(deftest "a hint's lines read Org's lists: bullets, numbers, nesting, checkboxes, descriptions, and hanging lines"
  (should (equal (org-math-test--hint-lines "because:\n   - first\n     more of it\n     + nested\n   - second")
                 '(("" . "because:") ("\\bullet\\ " . "first") ("\\phantom{\\bullet\\ }" . "more of it")
                   ("\\quad\\bullet\\ " . "nested") ("\\bullet\\ " . "second"))))
  (should (equal (org-math-test--hint-lines "1. one\n2) two")
                 '(("\\text{1.}\\ " . "one") ("\\text{2)}\\ " . "two"))))
  (should (equal (org-math-test--hint-lines "- [ ] todo\n- [X] done\n- [-] half")
                 '(("\\bullet\\ " . "☐ todo") ("\\bullet\\ " . "☑ done") ("\\bullet\\ " . "◩ half"))))
  (should (equal (org-math-test--hint-lines "- Leibniz :: equals for equals")
                 '(("\\bullet\\ " . "*Leibniz*: equals for equals"))))
  ;; A * at a line's start, unindented, is no bullet, as in Org, where it begins a heading; indented, it is one.
  (should (equal (org-math-test--hint-lines "* not an item\n  * an item")
                 '(("" . "* not an item") ("\\bullet\\ " . "an item"))))
  ;; A line no further in than the list's bullets ends the list.
  (should (equal (org-math-test--hint-lines "  - item\n  then prose")
                 '(("\\bullet\\ " . "item") ("" . "then prose"))))
  ;; As in Org: an indented paragraph is its item's still; and an item may be empty, or begin beneath its bullet.
  (should (equal (org-math-test--hint-lines "- a\n\n  more\n- b ::\n-\n  c")
                 '(("\\bullet\\ " . "a") ("" . "") ("\\phantom{\\bullet\\ }" . "more") ("\\bullet\\ " . "*b*: ")
                   ("\\bullet\\ " . "c")))))

(deftest "a math block's hint shows an Org list as a list, along LaTeX and HTML alike; issue: lists showed their - as is"
  (let ((src "x\n={ because:\n   - the *first* reason\n     + nested\n   - Leibniz :: equals for equals\n }\ny"))
    (dolist (backend '(latex html))
      (let ((out (org--math-block backend src nil)))
        (should (string-match-p (regexp-quote "\\text{because:}") out))
        (should (string-match-p (regexp-quote "\\bullet\\ \\text{the $\\textbf{first}$ reason}") out))
        (should (string-match-p (regexp-quote "\\quad\\bullet\\ \\text{nested}") out))
        (should (string-match-p (regexp-quote "\\bullet\\ \\text{$\\textbf{Leibniz}$: equals for equals}") out))
        (should-not (string-match-p (regexp-quote "\\text{- ") out))
        (should-not (string-match-p "cases" out)))))
  ;; Within a hint's nested calculation, which is maths, a description list is cases still.
  (should (string-match-p (regexp-quote "\\begin{cases} 1 & n = 0 \\\\ n & \\text{otherwise} \\end{cases}")
                          (org--math-block 'latex "x\n={ as\n   \\[ f(n) =\n- 1 :: n = 0\n- n :: otherwise\n   \\] }\ny" nil))))

;;; Padded operators

(deftest "in maths, ∧ ∨ ⇒ ≡ written with a space either side are padded by `org-math-operator-padding'; written tight, not"
  (should (equal (org--math-markup "k < r ∧ r ≤ m ∨ p ⇒ q ≡ s" 'latex)
                 "k < r \\quad∧\\quad r ≤ m \\quad∨\\quad p \\quad⇒\\quad q \\quad≡\\quad s"))
  (let ((org-math-operator-padding "\\;"))
    (should (equal (org--math-markup "k < r ∧ r ≤ m" 'latex) "k < r \\;∧\\; r ≤ m")))
  (should (equal (org--math-markup "a∧b ∨c" 'latex) "a∧b ∨c")))

(deftest "in maths, \\land \\lor \\Rightarrow \\equiv are padded by default, as their characters are"
  (should (equal (org--math-markup "a \\land b \\lor c \\Rightarrow d \\equiv e" 'latex)
                 "a \\quad\\land\\quad b \\quad\\lor\\quad c \\quad\\Rightarrow\\quad d \\quad\\equiv\\quad e")))

(deftest "in maths, our own spacing about an operator overrides the padding: \\, \\: \\! keep theirs"
  (should (equal (org--math-markup "a \\,∧\\, b" 'latex) "a \\,∧\\, b"))
  (should (equal (org--math-markup "a \\, ∧ \\, b \\: ∨ \\: c \\! ⇒ \\! d" 'latex)
                 "a \\, ∧ \\, b \\: ∨ \\: c \\! ⇒ \\! d")))

(deftest "in maths, an operator set apart already is left be: by \\;, \\quad, \\\\, an &, or a line's edge"
  (should (equal (org--math-markup "a \\;∧\\; b" 'latex) "a \\;∧\\; b"))
  (should (equal (org--math-markup "a \\; ∧ \\; b" 'latex) "a \\; ∧ \\; b"))
  (should (equal (org--math-markup "a \\quad ⇒ \\quad b" 'latex) "a \\quad ⇒ \\quad b"))
  (should (equal (org--math-markup "a \\\\ ⇒ & b" 'latex) "a \\\\ ⇒ & b"))
  (should (equal (org--math-markup "a\n∧ b ∧\nc" 'latex) "a\n∧ b ∧\nc")))

(deftest "in maths, an operator in a hint's prose, or in a sub- or superscript, is not padded; in a hint's $…$, it is"
  (should (equal (org--math-markup "\\text{as a ∧ b, and $c ∧ d$}" 'latex) "\\text{as a ∧ b, and $c \\quad∧\\quad d$}"))
  (should (equal (org--math-markup "x_{a ∧ b} + y^{c ∨ d}" 'latex) "x_{a ∧ b} + y^{c ∨ d}")))

(deftest "in maths, `org-math-padded-operators' says which operators are padded; with nil, none"
  (let ((org-math-padded-operators '("⊓" "\\land")))
    (should (equal (org--math-markup "a ⊓ b ∧ c \\land d" 'latex) "a \\quad⊓\\quad b ∧ c \\quad\\land\\quad d")))
  (let ((org-math-padded-operators nil))
    (should (equal (org--math-markup "a ∧ b" 'latex) "a ∧ b"))))

(deftest "in a calculation, a step's relation keeps its \\quads, whereas the operators in its expressions are padded"
  (dolist (hints '(between beside))
    (let ((math (cdr (org--math-render "p ∧ q ⇒{ weaken } p" 'latex nil "pmatrix" nil hints))))
      (should (string-match-p (regexp-quote "p \\quad∧\\quad q") math))
      (should-not (string-match-p (regexp-quote "\\quad⇒\\quad") math)))))

(deftest "operators are padded alike in $…$, \\(…\\), \\[…\\], and #+begin_math, along HTML and LaTeX"
  (dolist (backend '(html latex))
    (dolist (src '("$k < r ∧ r ≤ m$" "\\(k < r ∧ r ≤ m\\)" "\\[k < r ∧ r ≤ m\\]" "#+begin_math\nk < r ∧ r ≤ m\n#+end_math"))
      (should (string-match-p (regexp-quote "r \\quad∧\\quad r") (org-export-string-as src backend t))))))

(deftest "a hint's [[NAME][words]] reaches Org's <<NAME>> in prose; issue: it showed the words sans a link" [math]
  (let ((html (org-export-string-as "Write <<Z-def>> $x$ for it.\n\n#+begin_math\na\n≡{ [[Z-def][definition]] of Z }\nb\n#+end_math" 'html t)))
    (should (string-search "id=\"Z-def\"" html))
    (should (string-search "\\href{#Z-def}{\\text{definition}}" html))))

(deftest "a display, \\[…\\], is a math block's: its rows, tags, and hints; issue: its & erred and its tag showed raw" [math]
  (let ((html (org-export-string-as "\\[\nx & ≡ & y   teal:<<def>>\na ={ why } b\n\\]\n\nBy [[def][it]]." 'html t)))
    (should (string-search "\\begin{align*}" html))
    (should (string-search "\\label{def}" html))
    (should (string-search "\\text{why}" html))
    (should (string-search "<a href=\"#mjx-eqn%3Adef\">it</a>" html))))

(deftest "a block within a hint, such as a tree, shows as its maths; issue: its #+begin_export lines showed as text" [math]
  (let ((html (org-export-string-as "#+begin_math\na\n⇒{ by:\n   #+begin_tree\n   + Trans :: x = z\n     - x = y\n     - y = z\n   #+end_tree\n   }\nb\n#+end_math" 'html t)))
    (should (string-search "\\frac{\\displaystyle x = y \\qquad y = z}{x = z}" html))
    (should-not (string-search "begin_export" html))))

(deftest "a display needing a block is one: its \\def, and its hints as a block's; a plain one stays a fragment" [math]
  (let ((html (org-export-string-as "\\[\n\\def\\Z{\\mathbb{Z}}\na ={ why } \\Z\n\\]\n\nand \\[ x = y \\]" 'html t)))
    (should (string-search "\\osbeHint" html))
    (should (string-search "\\def\\Z" html))
    (should (string-search "\\[ x = y \\]" html))))

(deftest "a folded tree within a hint shows its maths alone; issue: its <details> showed as rows" [math]
  (let ((html (org-export-string-as "#+begin_math\na\n⇒{ by:\n   #+begin_tree :folded proof\n   + Trans :: x = z\n     - x = y\n     - y = z\n   #+end_tree\n   }\nb\n#+end_math" 'html t)))
    (should (string-search "\\frac{\\displaystyle x = y \\qquad y = z}{x = z}" html))
    (should-not (string-search "details" html))))
