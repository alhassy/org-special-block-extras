;;; org-title-markup.el --- A document's title may have line breaks, and its tab shows no markup  -*- lexical-binding: t; -*-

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

;; By way of example, `#+title: Go /Ju/ \\ *Cheat* Sheet' exports, sans our help, to a title with a literal \\, since
;; Org has only a \\ that ends a line be a line break, and no title has a second line.  Moreover, the browser's tab
;; shows “Go /Ju/ \\ *Cheat* Sheet”, as typed.  Here, the title is broken in two, and the tab shows “Go Ju Cheat Sheet”.
;;
;; Elsewhere, such as an index of articles or an RSS feed, `org-title-html' and `org-title-plain-text' render a title.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-element)
(require 'ox-html)
(require 'cl-lib)
(require 'org-code-markup)
(require 'subr-x)

(defun org-title-break-lines (title)
  "Returns the parsed Org TITLE, such as an export's `:title', with each \\\\ a line break; else TITLE itself."
  (let ((typed (org-element-interpret-data title)))
    (if (not (string-search "\\\\" typed)) title
      (org-element-parse-secondary-string (replace-regexp-in-string "\\\\\\\\[ \t]*\n?" "\\\\\n" typed t t)
                                          (org-element-restriction 'keyword)))))

(defun org-title--transcode (title transcoders &optional parent info)
  "Returns TITLE, Org text or its parse, along a backend of TRANSCODERS, atop those of PARENT, whose options are INFO.
Sub- and superscripts stay as typed, as a title is likelier to have a snake_case than a subscript."
  (substring-no-properties
   (org-export-data-with-backend
    (org-title-break-lines
     (org--parse-only
      (org-element-interpret-data title)
      '(bold code entity export-snippet italic line-break link strike-through underline verbatim)))
    (org-export-create-backend :parent parent :transcoders transcoders)
    info)))

(defun org-title-plain-text (title)
  "Returns TITLE, Org text or its parse, sans markup; e.g., “Go GNU” for “/Go/ \\\\ [[https://gnu.org][*GNU*]]”.
It suits where tags show as text, such as a browser's tab, or an RSS feed; so an “@@html: …@@” is but a space."
  (cl-flet ((contents (_ contents _) contents)
            (value    (object _ _) (org-element-property :value object))
            (space    (_ _ _) " "))
    (string-clean-whitespace
     (org-title--transcode
      title
      `((bold . ,#'contents) (italic . ,#'contents) (strike-through . ,#'contents) (underline . ,#'contents)
        (code . ,(lambda (code _ info) (or (org--code-contents code #'identity info) (value code nil nil)))) (verbatim . ,#'value) (export-snippet . ,#'space) (line-break . ,#'space)
        (entity . ,(lambda (entity _ _) (org-element-property :utf-8 entity)))
        (link . ,#'org-title--link-text))))))

(defun org-title-html (title)
  "Returns TITLE, Org text or its parse, as HTML; e.g., “<i>Go</i> <br> GNU” for “/Go/ \\\\ [[https://gnu.org][GNU]]”.
Its links are mere text, so that it may itself be placed within a link."
  (org-title--transcode title `((link . ,#'org-title--link-text) (line-break . ,(lambda (_ _ _) "<br> ")))
                        'html (list :html-text-markup-alist org-html-text-markup-alist)))

(defun org-title--link-text (link description _)
  "Returns what LINK shows: its DESCRIPTION, else its target, or for our own links, such as red:tea, their label."
  (or description
      (if (member (org-element-property :type link) '("http" "https" "file" "fuzzy" "custom-id" "id" "mailto"))
          (org-element-property :raw-link link)
        (org-element-property :path link))))

(defun org--title-break-lines (info _backend)
  "Returns the export options INFO with each \\\\ in its title a line break."
  (plist-put info :title (org-title-break-lines (plist-get info :title))))

(defun org--title-plain-in-tab (meta-info info)
  "Returns the tags that META-INFO, `org-html--build-meta-info', makes of INFO, were its title sans markup."
  (funcall meta-info (plist-put (copy-sequence info) :title (list (org-title-plain-text (plist-get info :title))))))

(provide 'org-title-markup)
;;; org-title-markup.el ends here
