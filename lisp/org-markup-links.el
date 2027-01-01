;;; org-markup-links.el --- What our markup links mean, for maths and graphs to render alike  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, blocks, convenience
;; URL: https://alhassy.com/org-special-block-extras

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; In prose, Org exports red:x, [[tooltip:x][a tip]], doc:fold, and their kin through each link's own :export.  Maths
;; and graph labels are no prose: maths wants LaTeX, and a graph's node wants Graphviz's HTML-like label, tooltip, and
;; URL.  So each such link says what it *means*, once, here; e.g.,
;;
;;     red:x                    ⟶  (:color "red")                 the text x, in red
;;     [[tooltip:x][a tip]]     ⟶  (:text "x" :tip "a tip")       the text x, “a tip” hovering over it
;;     [[https://o.org][Org]]   ⟶  (:url "https://o.org")         the text Org, leading to o.org
;;
;; and each sink renders a meaning in its own tongue: `org--math-markup' as LaTeX, `org--graph-label-interpreter' as a label.
;; Any other link of `org-deflink' or `org-defblock', yours too, shows its words ---badge:stars|42|green is “stars 42”---
;; leading where its HTML does; to say more of one, have it join `org-markup-links'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'dash)
(require 'org-color-links)
(require 'org-braced-links)

(declare-function org--docs-cite "org-links")
(declare-function org--docs-plain-p "org-links")
(declare-function org--kbd-parts "org-links")

(defun org--markup-tooltip (path desc)
  "Returns the meaning of [[tooltip:PATH][DESC]]: PATH shown, DESC hovering over it; sans DESC, PATH hovers over
itself, as in prose."
  (list :text path :tip (or desc path)))

(defun org--markup-doc (path desc)
  "Returns the meaning of [[doc:PATH][DESC]]: DESC, else PATH's glossary name, shown, its documentation hovering over
it in HTML; PATH joins the glossary that #+print_glossary: lists, as a doc: link in prose does."
  (-let [(name docs) (org--docs-cite path)]
    (list :text (unless desc name) :tip docs :plain (org--docs-plain-p path) :glossary t)))

(defun org--markup-kbd (path desc)
  "Returns the meaning of [[kbd:PATH][DESC]]: its keys, as code, what they do hovering over them in HTML, as in prose."
  (pcase-let ((`(,label ,function . ,docs) (org--kbd-parts path desc)))
    (append (list :text label :code t)
            (unless (equal docs "") (list :tip (format "%s ∷ %s\n%s" label (or function "") docs) :plain t :glossary t)))))

(defconst org--markup-diagram-links '("graph" "smartdiagram" "tree" "image" "showcase")
  "Link types of ours that draw a picture, rather than mark words up; so maths and labels leave them be.")

(defun org--markup-other-link (type path desc)
  "Returns the meaning of a TYPE link of ours, to PATH and described by DESC, that `org-markup-links' does not list: its
words, DESC else PATH, prose both, leading where its HTML export does, if anywhere, as melpa:dash does.
A PATH of parts, as badge:stars|42|green has, shows its first two; one of named arguments, its words before them."
  (let ((args (org--link-arguments path (org--link-keys type)))
        (html (unless (get (intern (format "org--%s-block" type)) 'org-defblock-args)
                (ignore-errors (funcall (intern (format "org--%s-link" type)) path desc 'html)))))
    (list :text (unless desc
                  (s-trim (s-join " " (-take 2 (append (split-string (s-replace "_" " " (car args)) "|")
                                                       (-some->> (plist-get (cdr args) :value) (format "%s") (list)))))))
          :words t
          :url (and (stringp html) (string-match "href=\"\\([^\"]+\\)\"" html) (match-string 1 html)))))

(defvar org-markup-links
  (append
   (--map (let ((color (symbol-name it))) (cons color (lambda (_path _desc) (list :color color))))
          org--named-colors)
   `(("color"     . ,(lambda (path _desc) (list :color path)))
     ;; A plain highlight:x has no color of its own, x being what shows.
     ("highlight" . ,(lambda (path desc) (list :background (or (and desc (org-string-nw-p path)) "yellow"))))
     ("tooltip"   . org--markup-tooltip)
     ("margin"    . org--markup-tooltip)
     ("doc"       . org--markup-doc)
     ("kbd"       . org--markup-kbd)
     ;; A web link leads to its URL, which shows sans description.
     ,@(--map (let ((scheme it))
                (cons scheme (lambda (path desc)
                               (let ((url (concat scheme ":" path))) (list :url url :text (unless desc url))))))
              '("https" "http"))))
  "Link types that maths and graph labels know, each TYPE paired with a function of PATH and DESC, the latter nil for
TYPE:PATH and [[TYPE:PATH]], that returns the link's meaning, a plist:
+ :text        what shows, raw; sans it, the sink's rendering of DESC, else PATH.
+ :code        non-nil when the :text is code, as keys are; :words, when it is prose.
+ :color       the color of what shows, a name or #RRGGBB.
+ :background  the color behind what shows.
+ :url         where what shows leads.
+ :tip         Org text hovering over what shows; :plain, when it is plain text instead, such as a docstring.
+ :glossary    non-nil when the :tip is a glossary's, which LaTeX lists at the end rather than in a margin note.
Another TYPE of ours shows its words, by `org--markup-other-link'.")

(defvar org--markup-link-types-cache nil
  "((LINKS . PARAMETERS) . TYPES), what `org-markup-link-types' last returned, for those `org-markup-links' and
`org-link-parameters'.")

(defun org-markup-link-types ()
  "Returns the link types that `org-markup-link-meaning' knows: those of `org-markup-links', and all others of ours."
  (unless (and (eq (caar org--markup-link-types-cache) org-markup-links)
               (eq (cdar org--markup-link-types-cache) org-link-parameters))
    (setq org--markup-link-types-cache
          (cons (cons org-markup-links org-link-parameters)
                (-union (mapcar #'car org-markup-links)
                        (-difference (org--link-types-of-ours) org--markup-diagram-links)))))
  (cdr org--markup-link-types-cache))

(defun org-markup-link-meaning (type path desc)
  "Returns the meaning, as `org-markup-links' says, of a TYPE link to PATH described by DESC; nil for an unknown TYPE."
  (if-let* ((meaning (cdr (assoc type org-markup-links)))) (funcall meaning path desc)
    (when (member type (org-markup-link-types)) (org--markup-other-link type path desc))))

(provide 'org-markup-links)
;;; org-markup-links.el ends here
