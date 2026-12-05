;;; org-spoiler-block.el --- Spoilers: text hidden until hovered, or blanks to fill in  -*- lexical-binding: t; -*-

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

;; A spoiler block hides its ((parenthesised)) text: in HTML until hovered; in LaTeX as blanks to fill in.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

;;;;;; spoiler
(org-defblock spoiler (&optional (color "grey") &key (left "((") (right "))") &allow-other-keys :manual "#Boxed-Text"
                      &context backend raw-contents contents)
              "Hide each ((phrase)) as a spoiler: in HTML, until hovered; in LaTeX, a blank, its answer in a footnote.

  #+begin_spoiler
  The capital of Canada is ((Ottawa)); of Australia, ((Canberra)).
  #+end_spoiler

A fuller example: phrases hidden in pink, delimited by {{ and }} instead, boxed by the :boxed switch.

  #+begin_spoiler pink :left \"{{\" :right \"}}\" :boxed \"Quiz\"
  The largest planet is {{Jupiter}}.
  #+end_spoiler

ARGUMENTS

  COLOR      The hiding color, in HTML; grey by default.
  :left      What opens a spoiler; (( by default.
  :right     What closes it; )) by default.

ALONG EACH BACKEND

  HTML       Each phrase in COLOR on COLOR, shown on hovering.
  LaTeX      “Fill in the blanks”: each phrase a blank of its width, its answer in a footnote.
  Markdown   Numbered blanks, the answers folded away beneath them, since renderers strip <style>."
              (cond
               ((org-export-markdown-p)
                (let* ((answers nil)
                       (blanked (replace-regexp-in-string
                                 (concat (regexp-quote left) "\\(.*?\\)" (regexp-quote right))
                                 (lambda (it)
                                   (push (match-string 1 it) answers)
                                   (format "@@html:<ins>&emsp;%s&emsp;</ins>@@" (length answers)))
                                 raw-contents t t)))
                  (org-parse (format "%s\n\n#+html: <details><summary>Answers</summary>\n\n%s\n\n#+html: </details>"
                                     blanked
                                     (s-join "\n" (--map-indexed (format "%s. %s" (1+ it-index) it) (reverse answers)))))))
               ((equal backend 'latex)
                (s-replace-regexp
                 (concat (regexp-quote left) "\\(.*?\\)" (regexp-quote right))
                 "@@latex:\\\\fbox{\\\\phantom{\\1}}\\\\footnote{\\1}@@"
                 contents))
               (t
                ;; The styling depends only on COLOR, so a class per color serves every spoiler of that color.
                (-let [class (format "spoiler-%s" color)]
                  (concat
                   ;; In HTML, a ‘style’ can be, technically, almost anywhere...
                   (format "<style> .%s {color: %s; background-color:%s;} .%s:hover {color: black; background-color:white;} </style>\n"
                           class color color class)
                   (s-replace-regexp
                    (concat (regexp-quote left) "\\(.*?\\)" (regexp-quote right))
                    (format "@@html:<span class=\"%s\"> \\1 </span>@@" class)
                    contents))))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute spoiler :arguments
  ((:color "The hiding color, in HTML" ("grey" "the default") ("pink") ("black"))
   (:left "What opens a spoiler" ("\"((\"" "the default") ("\"{{\""))
   (:right "What closes it" ("\"))\"" "the default") ("\"}}\""))))

(org-defblock-attribute spoiler :example "
# In HTML, ((text)) is hidden until hovered; in LaTeX, a blank, its answer in a footnote.
#+begin_spoiler
The capital of Canada is ((Ottawa)); of Australia, ((Canberra)).
#+end_spoiler

# :left and :right change the delimiters, :left \"{{\" :right \"}}\"; COLOR is the hiding color.")

(provide 'org-spoiler-block)
;;; org-spoiler-block.el ends here
