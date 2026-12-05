;;; org-details-block.el --- The `details' foldable block  -*- lexical-binding: t; -*-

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

;; The `details' special block: a foldable HTML <details> element,
;; and a tcolorbox for LaTeX.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

;;;;;; details

(org-defblock details (&optional (title "Details") &key (background-color "#e5f5e5") (title-color "green")
                      &allow-other-keys :latex-head ("xcolor" "tcolorbox") :manual "#Folded-Details"
                      &context backend contents)
              "Enclose contents in a folded up box, for HTML: a click on its title unfolds it.

  #+begin_details Hint
  Try induction on the length of the list.
  #+end_details

A fuller example: a purple title on a pale yellow fold, exported only to HTML, by the :backend switch, since
print has no clicks.

  #+begin_details Why does this terminate? :title-color purple :background-color \"#ffffcc\" :backend html
  Each step shrinks the list, and no list is shorter than the empty one.
  #+end_details

ARGUMENTS

  TITLE               What shows while folded; “Details” by default.
  :title-color        The title's color; green by default.
  :background-color   The fold's color; #e5f5e5, a pale green, by default.

ALONG EACH BACKEND

  HTML       A <details> element, folded until clicked.
  LaTeX      An indented box, titled, its contents in full, since paper has no clicks.
  Markdown   The <details> element, which GitHub folds too.

SEE ALSO

  The :folded switch folds any block in a details, titled as we please; and [[toggle-details:][Unfold all]] is a
  button unfolding every details block of the page."
              (pcase backend
                ('latex (concat (org--latex-define-color "osbe-bg" background-color)
                                (org--latex-define-color "osbe-fg" title-color)
                                (format (concat "\\begin{quote}\n"
                                                "\\begin{tcolorbox}[colback=osbe-bg,colframe=osbe-fg,title={%s},sharp corners,boxrule=0.4pt]\n"
                                                "%s\n"
                                                "\\end{tcolorbox}\n"
                                                "\\end{quote}")
                                        (org-inline title) contents)))
                (_ (format (concat "<details class=\"code-details\" style=\"padding: 1em; background-color: %s; "
                                   "border-radius: 15px; color: hsl(157 75%% 20%%); font-size: 0.9em; "
                                   "box-shadow: 0.05em 0.1em 5px 0.01em #00000057;\">\n"
                                   "<summary><strong><font face=\"Courier\" size=\"3\" color=\"%s\">%s</font></strong></summary>\n"
                                   "%s\n"
                                   "</details>")
                           background-color title-color (org-inline title) contents))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute details :arguments
  ((:title "What shows while folded" ("Hint" "a title of your own") ("Details" "the default"))
   (:title-color "The title's color" ("green" "the default") ("purple") ("red") ("\"#0969da\"" "any hex code, quoted"))
   (:background-color "The fold's color" ("\"#e5f5e5\"" "a pale green; the default") ("\"#ffffcc\"" "a pale yellow")
                      ("white"))))

(org-defblock-attribute details :example "
# In HTML, the contents stay folded beneath TITLE until a click; in LaTeX, a centred box.
#+begin_details Why does this terminate? :title-color purple
Each step shrinks the list, and no list is shorter than the empty one.
#+end_details")

;;;;;; Toggle all details blocks

(org-deflink toggle-details (_label &optional (description "Unfold all details") backend)
  "A button, labelled DESCRIPTION, that unfolds every <details> on the page; pressed again, it folds them all.
Only for HTML; elsewhere, nothing.

  [[toggle-details:][Show me everything]]"
  :face '(:box t)
  :manual "https://alhassy.com/org-special-block-extras#what-does-it-do"
  :export (if (not (equal backend 'html)) ""
            (format (concat "<button onclick=\"let all = [...document.querySelectorAll('details')], open = all.some(d => !d.open);"
                            " all.forEach(d => d.open = open);\">%s</button>")
                    description)))

(provide 'org-details-block)
;;; org-details-block.el ends here
