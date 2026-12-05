;;; org-substitution-blocks.el --- Textual substitution: stutter  -*- lexical-binding: t; -*-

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

;; A stutter block repeats its contents.  For substitution on any block at all, see the :let switch,
;; `org--block-let'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

;;;;;; stutter
(org-defblock stutter (&optional (reps 2) &allow-other-keys
                      :manual "https://alhassy.com/org-special-block-extras#what-does-it-do" &context contents)
              "Repeat the contents REPS times: a toy, showing how little a block takes to define.

  #+begin_stutter
  Are we there yet?
  #+end_stutter

A fuller example: thrice, each line's N made 3 by the :let switch, before the repetition.

  #+begin_stutter 3 :let (N 3)
  N more sleeps!
  #+end_stutter

ARGUMENTS

  REPS       How many times; 2 by default.

  Its whole definition is (s-repeat reps contents); see `org-defblock', to make blocks of our own."
              (-let [num (if (numberp reps) reps (string-to-number reps))]
                (s-repeat num contents)))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute stutter :arguments
  ((:reps "How many times" ("2" "the default") ("3"))))

(org-defblock-attribute stutter :example "
# The contents, REPS times over; a toy that shows how little a block takes to define.
#+begin_stutter 3
Are we there yet?
#+end_stutter")

(provide 'org-substitution-blocks)
;;; org-substitution-blocks.el ends here
