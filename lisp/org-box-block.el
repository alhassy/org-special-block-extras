;;; org-box-block.el --- The `box' block and org-subtle-colors  -*- lexical-binding: t; -*-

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

;; The `box' special block (styled div in HTML, tcolorbox in LaTeX)
;; and the `org-subtle-colors' color-name→hex helper.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

;;;;;; box

(defun org--box-shadow (shadow)
  "SHADOW, as given to the `box' block, ↦ its CSS; nil when SHADOW is.

A single color sits behind the box; otherwise up to four colors, as a list or a
plist with keys :left, :right, :deep-right and :deep-left, spread with blur around
it ---or within it, when prefixed with ‘inset’.  In CSS, “box-shadow: SPEC, …”
has each SPEC of the shape “[inset] x_offset y_offset [blur [spread]] color”."
  (let ((centred "width: 50%; margin: auto"))
    (cond
     ((null shadow) nil)
     ((and (atom shadow) (not (memq shadow '(t inset))))
      (format "box-shadow: 10px 10px 20px 0px %s; %s" shadow centred))
     (t
      (-let [(left right deep-right deep-left)
             (cond ((memq shadow '(t inset))
                    (--map (concat (if (eq shadow 'inset) "inset " "") it)
                           '("hsl(60, 100%, 50%)" "hsl(1, 100%, 50%)" "hsl(180, 100%, 50%)")))
                   ((keywordp (car shadow)) (--map (plist-get shadow it) '(:left :right :deep-right :deep-left)))
                   (t shadow))]
        (format "%s; box-shadow: %s" centred
                (s-join "," (-non-nil (list (and right      (format "8px 6px 13px 8px %s" right))
                                            (and left       (format "-16px 12px 20px 16px %s" left))
                                            (and deep-right (format "48px 36px 71px 28px %s" deep-right))
                                            (and deep-left  (format "-48px -20px 71px 28px %s" deep-left)))))))))))

(org-defblock box (&optional (title "") &key background-color shadow frame-color title-background-color
                  &allow-other-keys :latex-head ("xcolor" "tcolorbox") :manual "#Boxed-Text"
                  &context backend raw-contents contents)
              "Enclose text in a box, possibly with a TITLE.

  #+begin_box Lemma
  Every group of prime order is cyclic.
  #+end_box

A fuller example: a pink box with shadows, centered on the page, folded away until clicked, by the :folded switch.

  #+begin_box Mind the invariant :background-color pink :shadow (cyan \"inset pink\") :folded \"Peek\"
  It holds before and after every iteration.
  #+end_box

ARGUMENTS

  TITLE                   Atop the box, in bold; none by default.
  :background-color       The box's color; #fffdf8, a cream paper, by default.  In HTML, a named color is softened
                          to a pastel, by `org-subtle-colors'; a hex code is left be.
  :shadow                 Another look: a box half the page wide, centered, with colored shadows; see below.
  :frame-color            LaTeX's only: the frame, #444444, a dark gray, by default.
  :title-background-color LaTeX's only: the title's band, #eee8da, a darker cream, by default.

DEFAULTS OF YOUR OWN

  The colors are only defaults, cream paper and dark ink; for a whole file, set yours by a header argument:
  #+property: header-args:box :background-color pink

SHADOWS

  :shadow t                     Yellow, red, and cyan shadows spread about the box.
  :shadow inset                 Those, within the box.
  :shadow pink                  One shadow, behind it; a hex code is quoted, \"#ff0066\".
  :shadow (cyan pink orange)    Up to four: left, right, deep right, deep left; or a plist of those keys,
                                (:left cyan :right pink :deep-right orange :deep-left yellow).
  :shadow (cyan \"inset pink\")   A color prefixed with “inset” falls within the box, its side swapped.

ALONG EACH BACKEND

  HTML       A padded div, a double rule atop it, as a newspaper has.
  LaTeX      A tcolorbox, whose package is loaded for us.
  Markdown   A quote, opening with TITLE in bold, sans colors."
              (pcase (if (org-export-markdown-p) 'md backend)
                ('md (org-parse (format "#+begin_quote\n%s%s\n#+end_quote"
                                        (if (org-string-nw-p (format "%s" title)) (format "*%s*\n\n" title) "")
                                        raw-contents)))
                ;; Colors are named first, since tcolorbox options cannot take hex codes such as #CCFFCC.
                ('latex
                 (concat (org--latex-define-color "osbe-box-back" (or background-color "#fffdf8"))
                         (org--latex-define-color "osbe-box-frame" (or frame-color "#444444"))
                         (org--latex-define-color "osbe-box-title" (or title-background-color "#eee8da"))
                         (format (concat "\\begin{tcolorbox}[title={%s},colback=osbe-box-back,colframe=osbe-box-frame,"
                                         "colbacktitle=osbe-box-title,coltitle=black, fonttitle=\\bfseries,"
                                         "subtitle style={boxrule=0.4pt, colback=osbe-box-title}]"
                                         "%s\\end{tcolorbox}")
                                 (org-inline title) contents)))
                (_ (format "<div style=\"%s\"> <h3>%s</h3> %s </div>"
                           (s-join ";" (list "padding: 1em"
                                             (format "background-color: %s" (org-subtle-colors (format "%s" (or background-color "#fffdf8"))))
                                             "border: 1px solid #ddd"
                                             "border-top: 3px double #444"
                                             "font-size: 0.9em"
                                             (org--box-shadow shadow)))
                           (org-inline title) contents))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute box :arguments
  ((:title "Atop the box, in bold" ("Lemma" "a title of your own"))
   (:background-color "The box's color; in HTML, a named one is softened to a pastel"
                      ("\"#fffdf8\"" "cream, the default; any hex code, quoted") ("pink") ("yellow") ("blue") ("gray"))
   (:shadow "Another look: a centered box with colored shadows"
            ("t" "yellow, red, and cyan, spread about it")
            ("inset" "those, within the box")
            ("pink" "one shadow, behind it")
            ("(cyan pink orange yellow)" "left, right, deep right, deep left")
            ("(cyan \"inset pink\")" "an inset color falls within the box"))
   (:frame-color "LaTeX's frame" ("\"#444444\"" "the default") ("blue!50!black"))
   (:title-background-color "LaTeX's title band" ("\"#eee8da\"" "the default") ("cyan!20"))))

(org-defblock-attribute box :example "
# TITLE is optional; :background-color tints the box.
#+begin_box Lemma :background-color pink
Any Org goes in a box: *markup*, lists, src blocks.
#+end_box

# :shadow is another look: a centred box, its shadows colored; an “inset” one falls within.
#+begin_box Mind the invariant :shadow (cyan \"inset pink\")
It holds before and after every iteration.
#+end_box")

;;;;;;; org-subtle-colors
(defun org-subtle-colors (c)
  "HTML codes for common colors.

Names are very rough approximates.

   Translations from: https://www.december.com/html/spec/softhues.html"
  (pcase c
    ("teal"    "#99FFCC") ;; close to aqua
    ("brown"   "#CCCC99") ;; close to moss
    ("gray"    "#CCCCCC")
    ("purple"  "#CCCCFF")
    ("lime"    "#CCFF99") ;; brighter than ‘green’
    ("green"   "#CCFFCC")
    ("blue"    "#CCFFFF")
    ("orange"  "#FFCC99")
    ("peach"   "#FFCCCC")
    ("pink"    "#FFCCFF")
    ("yellow"  "#FFFF99")
    ("custard" "#FFFFCC") ;; paler than ‘yellow’
    (_ c)))

(provide 'org-box-block)
;;; org-box-block.el ends here
