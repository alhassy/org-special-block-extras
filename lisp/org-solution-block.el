;;; org-solution-block.el --- Answers folded away, behind a reprimand  -*- lexical-binding: t; -*-

;; Copyright (c) 2021 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((s "1.13.1") (dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, blocks, convenience
;; URL: https://alhassy.com/org-special-block-extras

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A solution block is a details block, holding a box of reprimand, holding the answer in details.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)
(require 'org-box-block)
(require 'org-details-block)
(require 'org-thread-blockcall)

;;;;;; solution
(org-defblock solution
              (&optional (title "Solution")
               &key (reprimand "Did you actually try? Maybe see the ‘hints’ above!") (really "Solution, for real")
               &allow-other-keys :manual "#Boxed-Text" &context raw-contents)
              "Show the answer to a problem, folded beneath a reprimand, in case no attempt was made.

  #+begin_solution
  $2 + 2 = 4$, by counting on our fingers.
  #+end_solution

A fuller example: the folds reworded, kinder; shown only when solutions are not excluded, by the :tags switch,
so “#+exclude_tags: solution” makes a students' edition sans answers.

  #+begin_solution Answer :reprimand \"Have you tried a small case first?\" :really \"Yes; show me\" :tags solution
  By induction on n.
  #+end_solution

ARGUMENTS

  TITLE        The outer fold's title; “Solution” by default.
  :reprimand   The box within it, asking whether we really tried.
  :really      The inner fold's title, atop the answer; “Solution, for real” by default.

  In HTML, the answer is thus a fold, within a box, within a fold; elsewhere, those nest unfolded."
              (org-thread-blockcall raw-contents
                                    (details really :title-color "red")
                                    (box reprimand :background-color "blue")
                                    (details title)))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute solution :arguments
  ((:title "The outer fold's title" ("Solution" "the default") ("Answer"))
   (:reprimand "The box within it, asking whether we really tried"
               ("\"Have you tried a small case first?\"" "a nudge of your own"))
   (:really "The inner fold's title, atop the answer" ("\"Solution, for real\"" "the default") ("\"Yes; show me\""))))

(org-defblock-attribute solution :example "
# The answer hides, folded, beneath a reprimand asking whether the reader really tried.
#+begin_solution
$2 + 2 = 4$, by counting on our fingers.
#+end_solution

# :reprimand and :really reword the inner folds.")

(provide 'org-solution-block)
;;; org-solution-block.el ends here
