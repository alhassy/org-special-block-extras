;;; org-emphasis-by-quotes.el --- Emphasis may hug “curly quotes”, and a dash  -*- lexical-binding: t; -*-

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

;; Org reads "~x~" as code within quotes, yet reads “~x~” as mere text: its parser, and its fontification, each list the
;; characters that may be beside a marker, and Unicode's quotes are in neither list.  Here we add them to both.
;; In similar spirit, Org makes the --- of `a ---b' a dash, yet not that of `a ---/b/', nor of `a ---~b~'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org)
(require 'ox)
(require 'pcase)

(defconst org--quotes-opening "“‘«" "The quotes that may precede an emphasis marker, as Org lets \" and ' do.")
(defconst org--quotes-closing "”’»" "The quotes that may follow an emphasis marker, as Org lets \" and ' do.")

(defun org--emphasis-parse-by-quotes (parse &rest args)
  "Returns the emphasis that PARSE, `org-element--parse-generic-emphasis', finds given ARGS, were our quotes in its lists."
  ;; The lists are literals within PARSE, which hands them to `rx-to-string', so that's where we reach them.
  (let ((to-string (symbol-function 'rx-to-string)))
    (cl-letf (((symbol-function 'rx-to-string)
               (lambda (form &rest more)
                 (apply to-string
                        (pcase form
                          (`(seq (or line-start (any . ,before)) . ,rest)
                           `(seq (or line-start (any ,org--quotes-opening ,@before)) ,@rest))
                          (`(seq ,inside ,marker (or (any . ,after) line-end))
                           `(seq ,inside ,marker (or (any ,org--quotes-closing ,@after) line-end)))
                          (_ form))
                        more))))
      (apply parse args))))

(defun org--emphasis-fontify-by-quotes (fontify limit)
  "Calls FONTIFY, `org-do-emphasis-faces', up to LIMIT, with our quotes beside markers; so a buffer looks as it exports."
  (pcase-let* ((`(,before ,after . ,rest) org-emphasis-regexp-components)
               (before+ (concat before org--quotes-opening))
               (after+ (concat after org--quotes-closing))
               (widen (lambda (regexp)
                        (string-replace (format "\\([%s]\\|$\\)" after) (format "\\([%s]\\|$\\)" after+)
                                        (string-replace (format "\\([%s]\\|^\\)" before) (format "\\([%s]\\|^\\)" before+)
                                                        regexp))))
               (org-emphasis-regexp-components `(,before+ ,after+ ,@rest))
               (org-emph-re (funcall widen org-emph-re))
               (org-verbatim-re (funcall widen org-verbatim-re)))
    (funcall fontify limit)))

(defun org--dash-before-markup (text backend info)
  "Returns TEXT, exported to an HTML BACKEND, with a final --- as a dash; INFO's `:with-special-strings' permitting.
Org does so only for one that more plain text follows; so not, by way of example, for that of ---/italics/."
  (if (and (plist-get info :with-special-strings) (org-export-derived-backend-p backend 'html))
      (replace-regexp-in-string "\\(\\`\\|[^-]\\)---\\'" "\\1&mdash;" text)
    text))

(provide 'org-emphasis-by-quotes)
;;; org-emphasis-by-quotes.el ends here
