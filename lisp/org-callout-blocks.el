;;; org-callout-blocks.el --- Callouts: note, tip, important, warning, caution  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((s "1.13.1") (dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, blocks, convenience
;; URL: https://alhassy.com/org-special-block-extras

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Five callout blocks, after GitHub's alerts: a colored rule down the left, under a titled heading.
;;
;;   #+begin_warning Mind the gap
;;   Trains do not wait.
;;   #+end_warning
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

(defvar org-callouts
  '((note      "#0969da" "ℹ️" "Useful information that readers should know, even when skimming.")
    (tip       "#1a7f37" "💡" "Helpful advice for doing things better or more easily.")
    (important "#8250df" "❗" "Key information readers need to achieve their goal.")
    (warning   "#9a6700" "⚠️" "Urgent information that needs immediate attention, to avoid problems.")
    (caution   "#cf222e" "🛑" "Advises about risks or negative outcomes of certain actions."))
  "The callout blocks, as (NAME COLOR ICON PURPOSE) entries; the colors and purposes are GitHub's.")

(defun org--callout (backend color icon title contents)
  "(BACKEND, COLOR, ICON, TITLE, CONTENTS) ↦ CONTENTS under TITLE, with a COLOR rule down its left.
HTML prefixes TITLE with ICON; LaTeX, whose fonts rarely have emoji, does not, and uses tcolorbox."
  (pcase backend
    ('latex (concat (org--latex-define-color "osbe-callout" color)
                    (format (concat "\\begin{tcolorbox}[colframe=osbe-callout,colback=osbe-callout!5!white,"
                                    "colbacktitle=osbe-callout!5!white,coltitle=osbe-callout,fonttitle=\\bfseries,"
                                    "title={%s},sharp corners,leftrule=3pt,toprule=0pt,rightrule=0pt,bottomrule=0pt]\n"
                                    "%s\n\\end{tcolorbox}")
                            title contents)))
    (_ (format (concat "<div class=\"callout\" style=\"border-left: 0.25em solid %s; padding: 0.5em 1em; margin: 1em 0;\">\n"
                       "<p style=\"color: %s; font-weight: bold; margin: 0;\">%s %s</p>\n%s\n</div>")
               color color icon title contents))))

;; No links or tags: a callout is a whole paragraph, and a section tagged :note: is too common to claim.
;; In Markdown, a callout is GitHub's own alert; being untitled, it shows only a TITLE other than its default.
(pcase-dolist (`(,name ,color ,icon ,purpose) org-callouts)
  (let ((default-title (capitalize (symbol-name name))))
    (eval `(org-defblock ,name (&optional (title ,default-title) :link nil :tag nil :latex-head ("xcolor" "tcolorbox")
                                         :manual "#Callouts" &context backend raw-contents contents)
             ,(format "%1$s

  #+begin_%2$s
  %1$s
  #+end_%2$s

A fuller example: a callout titled as we please, folded away until clicked, by the :folded switch.

  #+begin_%2$s Before we begin :folded \"Read me first\"
  It holds any Org: *markup*, lists, even src blocks.
  #+end_%2$s

ARGUMENTS

  TITLE      Atop the callout, in %3$s; “%4$s” by default.

ALONG EACH BACKEND

  HTML       A %3$s rule down its left, beneath its title, prefixed by %5$s.
  LaTeX      A tcolorbox ruled alike; sans %5$s, since LaTeX's fonts rarely have emoji.
  Markdown   GitHub's own alert, “> [!%6$s]”; titled only when TITLE is not “%4$s”.

  There are five callouts, after GitHub's alerts: note, tip, important, warning, and caution; see `org-callouts'." purpose name color default-title icon (upcase (symbol-name name)))
             (if (org-export-markdown-p)
                 (org-parse (org--markdown-alert ,(symbol-name name) (unless (equal title ,default-title) title) raw-contents))
               (org--callout backend ,color ,icon (org-inline title) contents)))
          t)
    (eval `(org-defblock-attribute ,name :arguments
             ((:title "Atop the callout" (,default-title "the default") ("\"Before we begin\"" "a title of your own"))))
          t)
    (eval `(org-defblock-attribute ,name :example ,(format "
# The title is optional; sans one, it is “%2$s”.
#+begin_%1$s Before we begin
%3$s
It holds any Org: *markup*, lists, even src blocks.
#+end_%1$s

# In Markdown, it is GitHub's own “> [!%4$s]” alert." name default-title purpose (upcase (symbol-name name))))
          t)))

(provide 'org-callout-blocks)
;;; org-callout-blocks.el ends here
