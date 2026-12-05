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

(defun org--parse-plain-list (string block)
  "(STRING, BLOCK) ↦ `org-list-to-lisp' of the Org plain list STRING; else a `user-error' naming the BLOCK."
  (condition-case err
      (with-temp-buffer
        (delay-mode-hooks (org-mode))
        (insert string)
        (goto-char (point-min))
        (org-list-to-lisp))
    (error (user-error "#+begin_%s block does not contain a valid Org plain list; each item must be a `-' or `+' bullet.\nParsing error: %s"
                       block (error-message-string err)))))

;;;;;; Mathematical Proofs
;;;;;;; inference proof tree
(defun org--list-to-math (item)
  "Render ITEM, from `org-list-to-lisp', as a proof tree: its line is “REASON :: CONCLUSION”, its nested items the premises."
  (-let* (((line children) item)               ;; CHILDREN is (unordered ITEM…), or nil.
          (parts (s-split-up-to " :: " line 1))
          ((name conclusion) (if (cdr parts) parts (list nil line)))
          (premises (-map #'org--list-to-math (cdr children))))
    (cond (premises (format "\\frac{\\displaystyle %s}{%s}%s"
                            (s-join " \\qquad " premises)
                            conclusion
                            (if name (format "[\\text{%s}]" name) "")))
          (name (format "\\frac{}{%s}[%s]" conclusion name))
          (t conclusion))))

(org-defblock tree (&allow-other-keys :html-head (mathjax) :manual "#Aligned-equations" &context backend raw-contents)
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
  are LaTeX's; see `org--math-markup'.

ALONG EACH BACKEND

  HTML and LaTeX each typeset a tree as a display, \\=\\[…\\]; Markdown, as $$…$$, since GitHub's maths knows no \\=\\[…\\]."
              (let ((md? (org-export-markdown-p)) (org--math-tips nil))
                (concat (mapconcat (lambda (it) (format (if md? "$$%s$$" "\\[%s\\]")
                                                        (org--math-markup (org--list-to-math it) backend)))
                                   (cdr (org--parse-plain-list raw-contents "tree"))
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
