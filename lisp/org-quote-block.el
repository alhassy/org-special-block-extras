;;; org-quote-block.el --- Quotations, cited by a bibliography key  -*- lexical-binding: t; -*-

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

;; A quote block given a key is a cited quotation; sans one, it is Org's own quote.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

;;;;;; Quotations, cited

;; Org's own quote, given a citation; a plain #+begin_quote is handed back to Org, by `org-builtin-block'.
(org-defblock quote (&optional (key "") &key (pages "") :link nil :latex-head ("csquotes") :manual "#quote-citations"
                    &context backend raw-contents contents)
  "Quote CONTENTS, cited as the bibliography's KEY; sans KEY, Org's own quote.

  #+begin_quote zermelo1908
  Set theory is that branch of mathematics whose task is …
  #+end_quote

A fuller example: a quote cited at its pages, centered by the :centered switch.  KEY names a work in the file
that #+bibliography: names, and #+print_bibliography: lists it among the works cited.

  #+bibliography: refs.bib
  #+begin_quote knuth1984 :pages 97 :centered t
  Let us change our traditional attitude to the construction of programs …
  #+end_quote

ARGUMENTS

  KEY        The work quoted, as the bibliography names it; sans one, Org's own quote, as ever.
  :pages     Where in the work the words are, such as 20-22.

ALONG EACH BACKEND

  LaTeX      csquotes' \\blockcquote[PAGES]{KEY}{CONTENTS}, which biblatex ---as #+cite_export: biblatex---
             counts among the works cited; csquotes is loaded for us.
  HTML       A quotation, attributed to Org's own citation, [cite:@KEY, PAGES].
  Markdown   A quote, closing with that citation.

  Sans a #+bibliography: holding KEY, Org renders the citation as “(??, ????, 20-22)”, as it would any citation
  of an unknown work.  An inline quotation needs no block: Org's own “to be” [cite:@KEY] serves.  A section
  tagged :quote: is a quote block of its text."
  ;; The header reads 20-22 as a symbol, and a key may be one too; we want their names.
  (let* ((key (format "%s" key))
         (pages (format "%s" pages))
         (citation (format "[cite:@%s%s]" key (if (org-string-nw-p pages) (format ", %s" pages) ""))))
    (cond
     ;; Org's own quote sans a key, which the rewriter leaves be; else a cited block quotation.
     ((not (org-string-nw-p key)) (org-parse (org-builtin-block "quote" raw-contents)))
     ((org-export-markdown-p) (org-parse (org-builtin-block "quote" (format "%s\n\n--- %s" raw-contents citation))))
     ((equal backend 'latex)
      (format "\\blockcquote%s{%s}{%s}" (if (org-string-nw-p pages) (format "[%s]" pages) "") key contents))
     (t (format "<blockquote>%s<footer>%s</footer></blockquote>" contents (org-parse (concat "@@html:&mdash; @@" citation)))))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute quote :arguments
  ((:key "The work quoted, as the bibliography names it" ("knuth1984" "a key of your #+bibliography:"))
   (:pages "Where in the work the words are" ("97") ("20-22"))))

(org-defblock-attribute quote :example "
# KEY names a work in the #+bibliography: file; :pages, where in it the words are.
#+begin_quote knuth1984 :pages 97
Let us change our traditional attitude to the construction of programs: …
#+end_quote

# Sans KEY, it is Org's own quote block.")

(provide 'org-quote-block)
;;; org-quote-block.el ends here
