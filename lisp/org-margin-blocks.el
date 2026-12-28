;;; org-margin-blocks.el --- Notes beside the text: margin notes, tooltips, and footnotes as either  -*- lexical-binding: t; -*-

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

;; The margin block typesets its contents in the margin in LaTeX, and as a tooltip in HTML; the
;; tooltip block, the other way about; and Org's own footnotes become the one or the other.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)
(require 'org-links)  ;; for org--html-tooltip

;;;;;; Margin (LaTeX)

(defun org--latex-margin-note (marker width color contents &optional step sans-mark)
  "(MARKER, WIDTH, COLOR, CONTENTS, STEP, SANS-MARK) ↦ LaTeX for MARKER in the text, and CONTENTS in the margin under
MARKER, WIDTH wide and COLOR colored; STEP, such as \\stepcounter{footnote}, runs first, so a MARKER of \\thefootnote
is the new number.  SANS-MARK omits MARKER from the text, which has marked the spot itself; e.g., within maths.
CONTENTS is saved in a minipage, then unfolded in the margin, since verbatim environments, such as src blocks', fail
as an argument of \\marginpar."
  ;; Outside the minipage, a newline is a space in the running text; so the commands there abut.  Within it, the
  ;; contents are \\raggedright, not fully justified, and minted, when loaded, is shrunk to fit ---Hack!
  (apply #'format
         (concat "%s" (unless sans-mark "${}^{\\textnormal{%s}}$")
                 "\\newsavebox{\\OrgSpecialBlockExtrasMarginBox}"
                 "\\begin{lrbox}{\\OrgSpecialBlockExtrasMarginBox}\\begin{minipage}{%s}\n"
                 "\\raggedright\\footnotesize\\ifdefined\\setminted\\setminted{fontsize=\\footnotesize, breaklines}\\fi\\color{%s}\n"
                 "{\\color{black}${}^{\\textnormal{%s}}$}\n\\normalfont\n%s\n"
                 "\\end{minipage}\\end{lrbox}\\marginpar{\\usebox{\\OrgSpecialBlockExtrasMarginBox}}"
                 ;; The {} keeps the space after us, which TeX would otherwise skip as it follows a command.
                 "\\global\\let\\OrgSpecialBlockExtrasMarginBox\\relax{}")
         (append (list (or step "")) (unless sans-mark (list marker)) (list width color marker contents))))

(org-defblock margin
              (&optional marker
               &key (color "gray!80")
                    (counter "footnote")
                    ;; The margin's own width; arithmetic such as “\\paperwidth - \\textwidth” needs the calc package.
                    (width "\\marginparwidth")
               &allow-other-keys
               :latex-head ("xcolor") :manual "#tooltip"
               :link [:display 'full
                      :face '(:foreground "grey" :weight bold :underline "orange" :overline "orange")]
               &context backend raw-contents contents link?)
              "A remark on MARKER: in HTML, a tooltip on it; in LaTeX, a margin note beside it; in beamer, a footnote.

  Euclid proved there are infinitely many
  #+begin_margin primes
  Suppose there are finitely many; their product, plus one, has a prime factor none of them is.
  #+end_margin
  by contradiction.

A fuller example: a note numbered by a counter of its own, in blue, twice the usual width; and a short note, as a
link.  `tooltip' is an alias, for when we think in HTML rather than LaTeX.

  #+begin_tooltip simple :counter enumi :color blue :width 2\\marginparwidth
  Squint, and Maybe ℕ is ℕ.
  #+end_tooltip

  /Allah[[margin:][The God of Abraham]] does not burden a soul beyond what it can bear./

ARGUMENTS

  MARKER     The word remarked on.  Sans one, the note's number alone in LaTeX, and “°” in HTML.
  :counter   LaTeX's counter numbering the note; footnote by default, so notes and footnotes share numbers.
  :color     LaTeX's color for the note; gray!80 by default, its number in black.
  :width     LaTeX's width for the note; the margin's, \\marginparwidth, by default.  Arithmetic, quoted with its
             backslashes doubled, such as \"\\\\paperwidth - \\\\textwidth\", needs the calc package.

IN LATEX

  A note may hold src blocks, since its contents are saved in a box, then unfolded in the margin; verbatim fails as
  an argument to \\marginpar (•̀ᴗ•́)و.  A ‘#+resize:’ line resizes the rest of the note, to 1.3 the margin's width;
  that needs \\usepackage{adjustbox}.

SEE ALSO

  Org's own [fn::…] are such remarks too, hovering in HTML.  For a note cited many times, declare it once by a
  documentation block, and cite it by doc:LABEL."
              (let (;; A link's description reaches us exported; exporting it anew would escape its HTML.
                    (exported? (and link? (not (equal raw-contents marker)) (not (org-export-markdown-p))))
                    (marker (org-inline (org-string-nw-p marker))))
                (pcase backend
                  ((guard (org-export-beamer-p)) (format "%s\\footnote{%s}" (or marker "") (s-trim contents)))
                  (`latex
                   (concat
                    ;; Sans MARKER, a block follows the newline, a space, after the word it remarks on; we swallow it.
                    (if (or marker link?) marker "\\!\\!")
                    (org--latex-margin-note (format "{\\the%s}" counter) width color
                                           (if (s-contains? "#+resize:" contents)
                                               (s-concat
                                                (s-replace "#+resize:"
                                                           "#+latex: \\maxsizebox{1.3\\textwidth}{\\textheight}{\\begin{tabular}{l}\n"
                                                           (s-trim contents))
                                                "\n\\end{tabular}}")
                                             (s-trim contents))
                                           (format "\\refstepcounter{%s}" counter))))
                  ;; HTML has no margin per se, so the note is a tooltip on its marker.
                  ;; A link sits amid prose, whose own spacing it keeps.
                  (_ (concat (if exported? (org--tooltip-abbr (or marker "°") (format "<p>\n%s</p>" raw-contents))
                               (org--html-tooltip raw-contents (or marker "°")))
                             (if link? "" "&emsp13;"))))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute margin :arguments
  ((:marker "The word remarked on; sans one, a number in LaTeX, “°” in HTML" ("primes" "a word of your own"))
   (:counter "LaTeX's counter numbering the note" ("footnote" "the default: notes and footnotes share numbers")
             ("enumi" "a counter of its own"))
   (:color "LaTeX's color for the note" ("gray!80" "the default") ("blue") ("red!60!black"))
   (:width "LaTeX's width for the note" ("\\marginparwidth" "the margin's; the default")
           ("2\\marginparwidth" "twice that") ("\"\\\\paperwidth - \\\\textwidth\"" "arithmetic needs the calc package"))))

(org-defblock-attribute margin :example "
# In HTML, MARKER shows CONTENTS as a tooltip; in LaTeX, MARKER is followed by a margin note.
Euclid proved there are infinitely many
#+begin_margin primes
Suppose there are finitely many; their product, plus one, has a prime factor none of them is.
#+end_margin
by contradiction.

# As a link, a short note needs no block: Euclid[[margin:][c. 300 BCE]] wrote the Elements.")

(org-defblock-alias tooltip margin)

;;;;;; Footnotes, as tooltips

(defun org--footnote-as-tooltip (footnote-reference &rest args)
  "Call FOOTNOTE-REFERENCE, `org-html-footnote-reference', with ARGS; then make its number a tooltip of the definition.
  A remark[fn::An aside.]  ↦  A remark<sup><abbr class=\"tooltip\" … id=\"fnr.1\">1<template>An aside.</template></abbr></sup>
The definition is exported by the export at hand, so its links and markup resolve as in the footnotes section, which
stays, for print and for readers sans script; the id stays too, so that section's links back still land.  Markdown,
which runs no script, keeps Org's own footnotes."
  (let ((html (apply footnote-reference args)))
    (-let [(reference _ info) args]
      (if (or (org-export-markdown-p)
              (not (string-match "<a id=\"\\([^\"]*\\)\" class=\"footref\"[^>]*>\\([^<]*\\)</a>" html)))
          html
        ;; Exporting the definition runs searches of its own, so we take this match's parts first.
        (let ((before (substring html 0 (match-beginning 0))) (after (substring html (match-end 0)))
              (id (match-string 1 html)) (number (match-string 2 html)))
          (concat before
                  (org--tooltip-abbr number
                                     (org-trim (org-export-data
                                                (org-element-contents (org-export-get-footnote-definition reference info))
                                                info))
                                     (format "id=\"%s\"" id))
                  after))))))

(defun org--footnotes-in-margin (info backend)
  "(INFO, BACKEND) ↦ INFO whose LaTeX footnotes are margin notes, as the margin block's are; e.g., A remark[fn::An aside.]
is typeset with “An aside.” in the margin, numbered as footnotes are.  A footnote command of the user's own, such as a
#+LATEX_FOOTNOTE_COMMAND: line, wins; as do Org's \\footnotemark, for footnotes in tables, and its references back."
  (when (and (org-export-derived-backend-p backend 'latex)
             (not (org-export-derived-backend-p backend 'beamer)) ; Slides have no margins.
             (equal (plist-get info :latex-default-footnote-command) "\\footnote{%s%s}"))
    ;; Org fills the two %s with the definition and its \label; stepping with \refstepcounter lets that \label name it.
    (plist-put info :latex-default-footnote-command
               (org--latex-margin-note "{\\thefootnote}" "\\marginparwidth" "gray!80" "%s%s" "\\refstepcounter{footnote}"))
    ;; A margin note is colored; so, when there are footnotes, xcolor is loaded, as a block's :latex-head are.
    (when (save-excursion (goto-char (point-min)) (re-search-forward "\\[fn:" nil t))
      (cl-pushnew "xcolor" org--latex-head-used :test #'equal)))
  info)

(provide 'org-margin-blocks)
;;; org-margin-blocks.el ends here
