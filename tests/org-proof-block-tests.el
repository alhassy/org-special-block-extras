;;; org-proof-block-tests.el --- Tests for the tree proof block  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(define-org-call-test "tree block produces \\frac for a simple rule."
  :call (org--tree-block 'latex "+ Trans :: P = Q\n  - P = P\n    + ✓\n" nil)
  :returns "#+begin_export latex
\\[\\frac{\\displaystyle \\frac{\\displaystyle ✓}{P = P}}{P = Q}[\\text{Trans}]\\]
#+end_export")

(define-org-call-test "tree block wraps each tree in \\[…\\]."
  :call (org--tree-block 'latex "+ A\n  - B\n" nil)
  :returns "#+begin_export latex
\\[\\frac{\\displaystyle B}{A}\\]
#+end_export")

(deftest "tree block signals a user-error when the content is not a valid list."
  (should-error
   (org--tree-block 'latex "no bullets here" nil)
   :type 'user-error))

(defun org-proof-test--trees (text)
  "Returns the LaTeX of each proof tree that the Org list TEXT is."
  (plist-get (org-interpret-org 'tree text) :trees))

(deftest "a tree's item is itself; with premises, a \\\\frac; and all after a first :: its conclusion" [tree]
  (pcase-dolist (`(,text . ,trees) '(("+ A = B" "A = B")
                                     ("+ R :: C = D\n  - P = Q" "\\frac{\\displaystyle P = Q}{C = D}[\\text{R}]")
                                     ("+ f :: x :: Int" "\\frac{}{x :: Int}[\\text{f}]")
                                     ("# A note.\n+ a_1\n+ *b*" "a_1" "*b*")))
    (should (equal (org-proof-test--trees text) trees))))

(deftest "text amid a tree's premises is a premise, so none after is lost; text before them, the conclusion's" [tree]
  (should (equal (org-proof-test--trees "+ R :: C\n  - p₀\n  ⋮\n  - pₙ")
                 '("\\frac{\\displaystyle p₀ \\qquad ⋮ \\qquad pₙ}{C}[\\text{R}]")))
  (should (equal (org-proof-test--trees "+ R ::\n  \\begin{matrix}\n  C\n  \\end{matrix}\n  - p")
                 '("\\frac{\\displaystyle p}{R ::\n  \\begin{matrix}\n  C\n  \\end{matrix}}"))))

(deftest "a tree's reason is text that honours Org's markup, links, and maths, premises or none; so too the rest" [tree]
  (pcase-dolist (`(,reason . ,shown) '(("Modus Ponens" . "Modus Ponens")
                                       ("*R* by /i/" . "$\\textbf{R}$ by $\\textit{i}$")
                                       ("=code= ~tt~" . "code $\\texttt{tt}$")
                                       ("*red:R*" . "$\\textbf{${\\color{red}\\text{R}}$}$")
                                       ("red:R rule" . "${\\color{red}\\text{R}}$ rule")
                                       ("[[red:hot][so hot]]" . "${\\color{red}\\text{so hot}}$")
                                       ("[[https://o.org][Org]]" . "$\\href{https://o.org}{\\text{Org}}$")
                                       ("\\alpha rule" . "$\\alpha$ rule")
                                       ("∧-intro_{1} of $x_1$" . "$∧$-intro$_{1}$ of $x_1$")))
    (should (string-search (format "\\[\\frac{}{\\boldsymbol{C}}[\\text{%s}]\\]" shown)
                           (org--tree-block 'html (format "+ %s :: *C*" reason) nil)))
    (should (string-search (format "\\frac{\\displaystyle {\\color{blue}p}}{C}[\\text{%s}]" shown)
                           (org--tree-block 'html (format "+ %s :: C\n  + blue:p" reason) nil)))))

(deftest "a tooltip in a tree's reason is maths within its text, whose words stay text, in HTML and in LaTeX" [tree]
  (should (string-match-p "\\[\\\\text{\\$\\\\class{tooltip [^}]*}{\\\\text{R}}\\$}\\]" (org--tree-block 'html "+ R[fn::why] :: C" nil)))
  (should (string-search "[\\text{${\\text{R}}^{\\textnormal{" (org--tree-block 'latex "+ R[fn::why] :: C" nil)))
  (should (string-search "[\\text{${{\\color{red}\\text{a b}}}^{\\textnormal{" (org--tree-block 'latex "+ red:{a b}[fn::why] :: C" nil))))

(deftest "text outside a tree's list is an error quoting it" [tree]
  (dolist (text '("Stray.\n+ A" "+ A\n\nStray."))
    (should (string-search "Stray." (cadr (should-error (org-proof-test--trees text) :type 'user-error))))))

(deftest "a reason's \\(…\\) is maths, as its $…$ is, so a color therein opens no maths of its own" [proof]
  (dolist (maths '("$w_{red:2}$" "\\(w_{red:2}\\)"))
    (should (string-search (format "\\text{by %s}" (string-replace "red:2" "{\\color{red}2}" maths))
                           (org--tree-block 'html (format "+ by %s :: C" maths) nil)))))

(provide 'org-proof-block-tests)
;;; org-proof-block-tests.el ends here
