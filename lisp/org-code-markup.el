;;; org-code-markup.el --- Code, ~x~, may honour Org markup; opt-in  -*- lexical-binding: t; -*-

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

;;; Commentary:

;; By way of example, `~f *x*~' is code whose x is bold, and `=f *x*=' is code with two stars; that is, once we opt in with
;; (setq org-code-honours-markup t).  Org itself has both show the stars.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'ox-html)
(require 'ox-latex)

;;;###autoload
(defcustom org-code-honours-markup nil
  "Whether Org markup within ~code~ is honoured, rather than shown as typed; =verbatim= always shows as typed.

Honoured are emphasis, links ---including those of `org-deflink'---, and @@backend: snippets@@.
Code with a link that leads nowhere, such as ~[[name]]~, shows as typed.
All else, such as snake_case, $HOME, \\alpha, <<x>>, and ---, stays as typed, since code is full of them.

It holds of HTML and LaTeX exports; Org's buffers show emphasis and links within code regardless, and Markdown's
`code` has no markup within it.
One file may opt in, for all its readers, by starting with # -*- org-code-honours-markup: t -*-."
  :type 'boolean
  :safe #'booleanp
  :group 'org-special-block-extras)

(defconst org--code-markup '(bold italic underline strike-through link export-snippet)
  "The Org objects that ~code~ may contain, when `org-code-honours-markup'.")

(defun org--parse-only (text objects &optional parent)
  "Returns TEXT parsed for the types OBJECTS alone, at any depth, with PARENT as the parent of the outcome."
  (let ((org-target-link-regexp nil) ; Else a mention of some <<<x>>> is a link.
        (org-element-object-restrictions
         (mapcar (lambda (restriction) (cons (car restriction) (cl-intersection (cdr restriction) objects)))
                 org-element-object-restrictions)))
    (org-element-parse-secondary-string text objects parent)))

(defun org--code-encode-text (object encode)
  "Returns OBJECT, a string or a parsed one, with each string within it to be exported as ENCODE makes it."
  (if (stringp object) (org-export-raw-string (funcall encode (substring-no-properties object)))
    (apply #'org-element-set-contents object
           (mapcar (lambda (part) (org--code-encode-text part encode)) (org-element-contents object)))))

(defun org--code-contents (code encode info)
  "Returns the markup within the object CODE, exported per INFO, with all else as ENCODE makes it; nil if it has none.
A link that leads nowhere, or fails to export, such as ~[[name]]~, is likelier Org's syntax being quoted, so then it's nil too."
  (when org-code-honours-markup
    (let ((parsed (org--parse-only (org-element-property :value code) org--code-markup code)))
      (when (cl-some (lambda (part) (not (stringp part))) parsed)
        (condition-case nil ; Of any kind, since a link's type may have an exporter of the user's own.
            (org-export-data (mapcar (lambda (part) (org--code-encode-text part encode)) parsed)
                             (plist-put (copy-sequence info) :with-broken-links nil)) ; So a broken link is an error.
          (error nil))))))

(defun org--code-honour-in-html (export code contents info)
  "Returns CODE as HTML, its markup honoured; or, if it has none, as EXPORT makes it of CODE, CONTENTS, and INFO."
  (if-let* ((within (org--code-contents code #'org-html-encode-plain-text info)))
      (format (or (cdr (assq 'code (plist-get info :html-text-markup-alist))) "%s") within)
    (funcall export code contents info)))

(defun org--code-honour-in-latex (export code contents info)
  "Returns CODE as LaTeX, its markup honoured; or, if it has none, as EXPORT makes it of CODE, CONTENTS, and INFO."
  (if-let* ((within (org--code-contents
                     code (lambda (text) (string-remove-suffix "}" (string-remove-prefix "\\texttt{" (org-latex--protect-texttt text))))
                     info)))
      (format "\\texttt{%s}" within)
    (funcall export code contents info)))

(provide 'org-code-markup)
;;; org-code-markup.el ends here
