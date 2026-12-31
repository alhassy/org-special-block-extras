;;; org-proof-block.el --- Proof trees, as Org lists  -*- lexical-binding: t; -*-

;; Copyright (c) 2021 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((s "1.13.1") (dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, blocks, math, convenience
;; URL: https://alhassy.com/org-special-block-extras

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The `tree' block draws a natural-deduction inference tree from an Org list.  Calculational proofs
;; are a math block's hints, “X ={ HINT } Y”; see `org--math-block'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)
(require 'org-math-markup)
(require 'org-math-structure)

;;;;;; Mathematical Proofs
;;;;;;; inference proof tree
(org-definterpreter tree ()
  "Reads an Org list as proof trees, the :trees of its meaning, each LaTeX: an item is “REASON :: CONCLUSION”, its
nested items its premises.  A conclusion is maths, and a reason is text, both as typed; text amid the premises, such as
⋮, is a premise too."
  (:inherits org-outline)
  (plain-list (_) (kids))
  (item (item)
    (let* ((list     (--first (eq (org-element-type it) 'plain-list) (org-element-contents item)))
           (start    (org-element-property :begin list))
           (text     (org-interpret-item-text item (or start (org-element-property :end item))))
           (parts    (s-split-up-to " :: " (s-trim text) 1))
           (reason   (and (cdr parts) (car parts)))
           (premises (and list (plist-get (kids :premises-start start) :trees)))
           (above    (if premises (concat "\\displaystyle " (s-join " \\qquad " premises)) "")))
      (list :trees (list (if (or premises reason)
                             (format "\\frac{%s}{%s}%s" above (car (last parts))
                                     (if reason (format "[\\text{%s}]" reason) ""))
                           (car parts))))))
  (t (element)
    (cond ((not (given :premises-start))
           (user-error "tree: ‘%s’ is outside the list of steps" (s-truncate 40 (org-interpret-raw element))))
          ;; Before its first premise, it's of the item's own text, which the item has read.
          ((<= (given :premises-start) (org-element-property :begin element))
           (list :trees (list (org-interpret-raw element)))))))

(org-defblock tree (&allow-other-keys :html-head (mathjax) :manual "#Aligned-equations" &context backend meaning)
              "Write a proof tree as an Org list: each item a step, “REASON :: CONCLUSION”, its sub-items its premises.

  #+begin_tree
  + Modus Ponens :: q
    - Assumption :: p
    - Assumption :: p ⇒ q
  #+end_tree

That typesets as

         p       p ⇒ q
       ──────────────────[ Modus Ponens ]
               q

A fuller example: assuming P = Q(X), X = Y, and Q(Y) = R, a proof that P = R, each premise a tree in turn; its
conclusion colored by our links, and the whole folded away by the :folded switch.

  #+begin_tree :folded \"The proof\"
  + Trans :: red:P = R
    - P = Q(X)
      + ✓
    - Trans :: Q(X) = R
      + Trans :: Q(X) = Q(Y)
        - Refl :: Q(X) = Q(X)
          + ✓
        - Leibniz :: Q(X) = Q(Y)
          + X = Y
            - ✓
      + Sym :: Q(Y) = R
        - R = Q(Y)
          - ✓
  #+end_tree

THE LIST

  An item “REASON :: CONCLUSION” is a step, REASON beside its rule; an item sans “::” is a conclusion sans
  reason, such as a premise taken as given.  Each item's sub-items are its premises, trees in their own right.
  Several top-level items are several trees, one after the other.

MATHS

  The text is maths, as a math block's is: our links, such as red:x and [[tooltip:x][a tip]], and Org's *markup*
  are LaTeX's; see `org--math-markup'.  A REASON is text, wherein *markup*, links, footnotes, a_{1}, \\alpha, and
  $maths$ read alike.

ALONG EACH BACKEND

  HTML and LaTeX each typeset a tree as a display, \\=\\[…\\]; Markdown, as $$…$$, since GitHub's maths knows no \\=\\[…\\]."
              (let ((md? (org-export-markdown-p)) (org--math-tips nil))
                (concat (mapconcat (lambda (tree) (format (if md? "$$%s$$" "\\[%s\\]") 
                                                        (org--math-text-maths (org--math-markup tree backend))))
                                   (or (plist-get meaning :trees)
                                       (user-error "#+begin_tree: its contents should be a list, of `-' or `+' items"))
                                   (if md? "\n\n" ""))
                        (org--math-tips-after backend))))

(org-defblock-attribute tree :example "
# Each item is a step, “REASON :: CONCLUSION”; its sub-items are its premises, each a tree too.
#+begin_tree
+ Modus Ponens :: q
  - Assumption :: p
  - Assumption :: p ⇒ q
#+end_tree

# The text is maths, as a math block's is: red:p colors p.")

(provide 'org-proof-block)
;;; org-proof-block.el ends here
