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
;; and a tcolorbox for LaTeX.  As a tag, it folds a whole section beneath its heading.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'cl-lib)
(require 'ox)
(require 'org-defblock)

;;;;;; details

(org-defblock details (&optional (title "Details") &key (background-color "#fffdf8") (title-color "#1a1a1a")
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
  :title-color        The title's color; #1a1a1a, a dark ink, by default.
  :background-color   The fold's color; #fffdf8, a cream paper, by default.

DEFAULTS OF YOUR OWN

  The colors are only defaults, cream paper and dark ink; for a whole file, set yours by a header argument:
  #+property: header-args:details :background-color \"#ffffcc\"

ALONG EACH BACKEND

  HTML       A <details> element, folded until clicked.
  LaTeX      An indented box, titled, its contents in full, since paper has no clicks.
  Markdown   The <details> element, which GitHub folds too.

AS A SECTION

  A section tagged :details: folds whole, subsections and all, beneath its own heading, which stays in the table of
  contents; its drawer's :TITLE-COLOR: and :BACKGROUND-COLOR: are the block's arguments.  In LaTeX, it is a section
  like any other.  A title of its own, as in :details_Hint: or a :TITLE: property, instead folds only the section's
  text, under that title, beneath the heading.

    * Proof of the lemma :details:
    Try induction.
    ** The base case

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
                                   "border: 1px solid #ddd; border-top: 3px double #444; color: #1a1a1a; font-size: 0.9em;\">\n"
                                   "<summary><strong><font face=\"Courier\" size=\"3\" color=\"%s\">%s</font></strong></summary>\n"
                                   "%s\n"
                                   "</details>")
                           background-color title-color
                           ;; Markdown reads nothing within a line of HTML, so there the title is HTML too.
                           (if (org-export-markdown-p) (org--export-inline title 'html) (org-inline title))
                           contents))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute details :arguments
  ((:title "What shows while folded" ("Hint" "a title of your own") ("Details" "the default"))
   (:title-color "The title's color" ("\"#1a1a1a\"" "a dark ink; the default") ("purple") ("red") ("\"#0969da\"" "any hex code, quoted"))
   (:background-color "The fold's color" ("\"#fffdf8\"" "a cream paper; the default") ("\"#ffffcc\"" "a pale yellow")
                      ("white"))))

(org-defblock-attribute details :example "
# In HTML, the contents stay folded beneath TITLE until a click; in LaTeX, a centred box.
#+begin_details Why does this terminate? :title-color purple
Each step shrinks the list, and no list is shorter than the empty one.
#+end_details")

;;;;;; A section tagged :details: folds beneath its own heading

(defconst org--details-mark "<!--osbe-fold-->"
  "Marks, atop a section's text, the empty details block whose colors its fold takes; see `org--details-fold-headline'.")

(org-deftag details (&context backend heading tag-args properties drawer)
  "Export each section tagged :details: folded beneath its heading; or, when tagged :details_TITLE:, as a block of that title."
  (let ((spec (get 'org--details-block 'org-defblock-args)))
    (if (or tag-args (plist-get properties :title)
            (string-match-p ":ignore:" heading)) ;; ox-extra axes such a heading, so the fold needs a title of its own.
        (org--defblock-section-to-block 'details heading drawer tag-args properties 'title
                                        (org--block-declared-keywords spec) backend 'ignore (plist-get spec :other-keys))
      (insert heading "\n" (or drawer ""))
      (unless (bolp) (insert "\n"))
      ;; Paper has no clicks, so elsewhere the section is as any other.
      (when (equal backend 'html)
        (let ((start (point)))
          (insert (format "#+begin_details%s\n@@html:%s@@\n#+end_details\n"
                          (org--section-block-header properties nil (org--block-declared-keywords spec))
                          org--details-mark))
          (goto-char start)
          (org-eval-replace-block (org-special-block-after-point 'details) backend))))))

(defun org--details-fold-headline (headline _backend _info)
  "Returns the exported HEADLINE folded beneath its own title, when `org--details-mark' is within; else nil, to leave it be.

  <div><h2>Hint</h2> <details …>MARK</details> Text</div>  ↦  <div><details …><summary><h2>Hint</h2></summary> Text</details></div>

A heading too deep to be one is an item of a list, <li>Hint<br /> … </li>, and is folded likewise."
  (when (string-search org--details-mark headline)
    (with-temp-buffer
      (insert headline)
      (goto-char (point-min))
      (search-forward org--details-mark)
      (-let* ((close (save-excursion (search-forward "</details>") (point)))
              (open  (search-backward "<details"))
              (block (delete-and-extract-region open close))
              (fold  (substring block 0 (1+ (string-search ">" block))))
              (color (and (string-match "<font[^>]* color=\"\\([^\"]*\\)\"" block) (match-string 1 block)))
              (md?   (org-export-markdown-p))
              ;; What precedes our mark is the title: in Markdown, a line; in HTML, an <hN>, or else the start of an <li>.
              ((start end closer)
               (cond (md? (list (point-min) (point) "\\'"))
                     ((re-search-backward "</h\\([1-9]\\)>" nil t)
                      (let ((end (match-end 0))) (list (search-backward (format "<h%s" (match-string 1))) end "</")))
                     ((search-backward "<br />" nil t)
                      (replace-match "")
                      (let ((end (point))) (re-search-backward "<li[^>]*>") (list (match-end 0) end "</li>"))))))
        (if (not start) headline ;; An unknown shape: better unfolded than broken.
          (let ((title (delete-and-extract-region start end)))
            (goto-char (point-max))
            (re-search-backward closer)
            (insert (if md? "\n</details>\n\n" "</details>\n"))
            (goto-char start)
            (insert
             (if md? ;; Only amid blank lines is a heading within HTML still Markdown.
                 (format "%s\n<summary>\n\n%s\n\n</summary>\n\n" fold (string-trim title))
               (format "%s\n<summary%s>%s</summary>\n" fold
                       ;; A click on a heading's link to itself follows it in lieu of unfolding, so we do both.
                       (if (not (string-search "<a href=\"#" title)) ""
                         " onclick=\"if (event.target.closest('a[href^=\\'#\\']')) this.parentNode.open = !this.parentNode.open\"")
                       (replace-regexp-in-string "\\`<h[1-9][^>]*" (format "\\& style=\"display: inline; color: %s\"" color)
                                                 title t))))
            (buffer-string)))))))

(add-hook 'org-export-filter-headline-functions #'org--details-fold-headline)

;;;;;; Toggle all details blocks

(org-deflink toggle-details (_label &optional (description "Unfold all details") &context backend)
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
