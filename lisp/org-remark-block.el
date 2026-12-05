;;; org-remark-block.el --- Editor remarks, which may all be hidden at once  -*- lexical-binding: t; -*-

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

;; A remark block is an editor's comment, shown in color; `org-hide-editor-comments' hides them all.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

;;;;;; Remark

(defvar org-hide-editor-comments nil
  "Should editor comments be shown in the output or not.")

(org-defblock remark
              (&optional (editor "Editor Remark") &key (color "black") (signoff "") strong &allow-other-keys
               :latex-head ("xcolor") :manual "#tooltip" :link [:face '(:foreground "red" :weight bold)]
               &context backend raw-contents contents link?)
              "An editor's remark to the author, set apart from the text: a comment, or a proposed replacement.

  #+begin_remark Reviewer
  Cite the source of this claim.
  #+end_remark

A fuller example: a proposed replacement, in bold blue, signed off; text after a #+replacewith: line is proposed
in place of the text before it.

  #+begin_remark Reviewer :color blue :strong t :signoff \"--- Jasim\"
  The proof is by induction on n.
  #+replacewith:
  The proof is by structural induction on the list.
  #+end_remark

ARGUMENTS

  EDITOR     Who remarks, atop the remark; “Editor Remark” by default.
  :color     The remark's color, when exported; black by default.  In Emacs, as a link, it is bold red.
  :strong    Sets the whole remark in bold.
  :signoff   A closing word, after the remark.

HIDING EVERY REMARK

  `org-hide-editor-comments', set to t, hides every remark from the export: a final draft, sans its review.  For
  just one file, write “#+bind: org-hide-editor-comments t” in it; that needs `org-export-allow-bind-keywords' set
  to t, which we leave to you, since #+bind lets a document set any variable.

ALONG EACH BACKEND

  HTML       A paragraph in COLOR, between boxed “[EDITOR:” and “]”.
  LaTeX      Likewise, by xcolor and \\fbox.
  Markdown   GitHub's “> [!NOTE]” alert, titled EDITOR; as a link, HTML still.

  For a terser remark, always bold and red, see `org--rremark-block'."
              (cond
               (org-hide-editor-comments "")
               ((and (org-export-markdown-p) (not link?))
                (-let [(this that) (s-split "\\#\\+replacewith:" raw-contents)]
                  (org-parse (org--markdown-alert "note" editor
                                                  (concat (if that (format "*Replace:* %s\n\n*With:* %s" (s-trim this) (s-trim that)) raw-contents)
                                                          (if (org-string-nw-p signoff) (format "\n\n%s" signoff) ""))))))
               (t
                (-let* (;; Are we in the html backend?
                        (tex? (equal backend 'latex))

                        ;; fancy display style
                        (boxed (lambda (x)
                                 (if tex?
                                     (concat "\\fbox{\\bf " x "}")
                                   (concat "<span style=\"border-width:1px"
                                           ";border-style:solid;padding:5px\">"
                                           "<strong>" x "</strong></span>"))))

                        ;; Is this a replacement clause?
                        ((this that) (s-split "\\#\\+replacewith:" contents))
                        (replacement-clause? that) ;; There is a ‘that’
                        (replace-keyword (if tex?
                                             "\\underline{Replace:}" "&nbsp;<u>Replace:</u>"))
                        (with-keyword    (if tex? "\\underline{With:}" "<u>With:</u>"
                                             ))
                        (editor (format "[%s:%s" (org-inline editor)
                                        (if replacement-clause?
                                            replace-keyword
                                          "")))
                        (contents′ (if replacement-clause?
                                       (format "%s %s %s" this
                                               (org-export (funcall boxed with-keyword))
                                               that)
                                     contents))

                        ;; “[Editor Comment:”
                        (edcomm-begin (funcall boxed editor))
                        ;; “]”
                        (edcomm-end (funcall boxed "]")))

                       (format (pcase backend
                                 ('latex (format "{\\color{%%s}%s %%s %%s %%s %%s}" (if strong "\\bfseries" "")))
                                 (_ (format "<%s style=\"color: %%s;\">%%s %%s %%s %%s</%s>" (if strong "strong" "p") (if strong "strong" "p"))))
                               color edcomm-begin contents′ signoff edcomm-end)))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute remark :arguments
  ((:editor "Who remarks, atop the remark" ("Reviewer" "a name of your own") ("\"Editor Remark\"" "the default"))
   (:color "The remark's color, when exported" ("black" "the default") ("blue") ("red"))
   (:strong "Sets the whole remark in bold" ("t"))
   (:signoff "A closing word, after the remark" ("\"--- Jasim\"" "a signature of your own"))))

(org-defblock-attribute remark :example "
# An editor's note to the author; text after #+replacewith: is proposed in place of the text before it.
#+begin_remark Reviewer
The proof is by induction on n.
#+replacewith:
The proof is by structural induction on the list.
#+end_remark

# Setting org-hide-editor-comments to t hides every remark from the export.")

(provide 'org-remark-block)
;;; org-remark-block.el ends here
