;;; org-braced-links.el --- red:{two words} is a link, as a_{two words} is a subscript; so is red:c  -*- lexical-binding: t; -*-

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

;; By way of example,
;;
;;     red:{two *bold* words}   ≡   [[red:][two *bold* words]]
;;     doc:{natural number}     ≡   [[doc:natural number]]
;;
;; Org ends a plain link, red:two, at a space; braces, as in Org's own a_{…}, say where it ends.
;;
;; Org also wants two characters of a plain link, lest a stray http:x be one.  Our types are no accident, so red:c is a
;; link, as are green:Δ and kbd:q; Org's own types keep Org's rule.
;;
;; The words of any link may be colored, as in [[https://orgmode.org][red:Org Mode]].  Beyond colors, the words of Org's
;; [[…][…]] may hold no other link; yet braced links nest:
;;
;;     red:{a blue:{b} c}   ⟶   a, b, and c, with b in blue and the others in red
;;
;; So too red:{see [[https://orgmode.org][Org]]}, a web link within a color.
;;
;; We teach this to Org's parser alone, so whatever reads its parse has it: prose, every block's contents, ~code~ with
;; `org-code-honours-markup', and each `org-definterpreter'.  Maths, which is TeX rather than Org, reads TYPE:ATOM for
;; itself, a {group} being but one ATOM; see `org--math-plain-links'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'org-color-links)

(defun org--link-types-of-ours ()
  "Returns the link types that `org-deflink' and `org-defblock' made, such as \"red\"."
  (cl-loop for (type . parameters) in org-link-parameters
           for export = (plist-get parameters :export)
           when (and export (eq export (intern-soft (format "org--%s-link" type)))) collect type))

(defun org--link-one-character-too (&rest _)
  "Has Org's regexps of plain links match a TYPE:c of one character too, for TYPE a link of ours.
Org's own `org-link-plain-re' has the TYPE as group 1, and the path as group 2; so does ours."
  (when-let* ((types (org--link-types-of-ours)))
    (let ((one (concat "\\<" "\\(?1:" (regexp-opt types) "\\):\\(?2:[[:word:]]\\)\\>")))
      ;; Org's comes first, being the longer.
      (setq org-link-plain-re (format "\\(?:%s\\|%s\\)" org-link-plain-re one)
            ;; Sans groups, as this regexp's own are those of a bracket link.
            org-link-any-re   (concat org-link-any-re "\\|" (replace-regexp-in-string "\\\\(\\?[12]:" "\\(?:" one t t))))))

(defun org--braced-link-colors-p (type)
  "Returns whether TYPE: links color their words, as red: and highlight: do, rather than naming something, as doc: does."
  (or (equal type "highlight") (and (memq (intern-soft type) org--named-colors) t)))

(defun org--braced-link-at-point ()
  "Returns (TYPE OPEN CLOSE) for the TYPE:{…} at point, where its { and its matching } are, for TYPE a link of ours,
by `org-deflink' or `org-defblock'; else nil.  An unclosed { is none."
  (let ((case-fold-search nil))
    (when (and (looking-at "\\([[:alpha:]][[:alnum:]_-]*\\):{")
               (not (memq (char-syntax (or (char-before) ?\s)) '(?w ?_)))
               (fboundp (intern (format "org--%s-link" (match-string 1)))))
      (let ((type (match-string-no-properties 1)) (open (1- (match-end 0))))
        (when-let* ((close (org--closing-brace open))) (list type open close))))))

(defun org--closing-brace (open)
  "Returns where the } matching the { at OPEN is, within the same paragraph; else nil.  An escaped \\{ is no brace."
  (save-excursion
    (goto-char (1+ open))
    (let ((depth 1)
          (limit (save-excursion (if (re-search-forward "\n[ \t]*\n" nil t) (match-beginning 0) (point-max)))))
      (while (and (< 0 depth) (re-search-forward "\\\\.\\|[{}]" limit t))
        (pcase (char-after (match-beginning 0)) (?{ (cl-incf depth)) (?} (cl-decf depth))))
      (and (zerop depth) (1- (point))))))

(defun org--parse-braced-link (parse)
  "Returns the link at point, as `org--parse-any-braced-link' does, where it may be; see `org--link-parse-color'."
  (org--link-parse-color (org--parse-any-braced-link parse)))

(defun org--parse-any-braced-link (parse)
  "Returns the TYPE:{…} at point as the bracket link it abbreviates, a parsed object; else whatever PARSE does.
A red:{{{macro}}} is no link yet, lest Org not see the macro: once expanded, it is red:words."
  (pcase (if (looking-at-p "[[:alpha:]][[:alnum:]_-]*:{{{[[:alpha:]]") 'macro (org--braced-link-at-point))
    ('macro nil)
    (`(,type ,open ,close)
     (let* ((begin  (point))
            (colors? (org--braced-link-colors-p type))
            (path   (if colors? "" (replace-regexp-in-string "[ \t]*\n[ \t]*" " " (buffer-substring-no-properties
                                                                                   (1+ open) close))))
            (end    (save-excursion (goto-char (1+ close)) (skip-chars-forward " \t") (point))))
       (org-element-create
        'link (list :type type :type-explicit-p t :path path :format 'bracket :raw-link (concat type ":" path)
                    :begin begin :end end :post-blank (- end (1+ close))
                    :contents-begin (and colors? (1+ open)) :contents-end (and colors? close)
                    :braced t))))
    (_ (funcall parse))))

(defvar org--link-parse-colors-only nil
  "Non-nil while we parse the words of a link that may hold no links but colors: any, save a braced link.")

(defun org--links-nest (parse-objects begin end object restriction &rest more)
  "Calls PARSE-OBJECTS, of `org-element--parse-objects', letting a link's words hold links, which Org's may not.
A braced link, red:{…}, may hold any; the rest, just colors ---a web link within a web link would be no web page.
A link that a restriction of the user's own rules out, stays out."
  (if (and (eq (org-element-type object) 'link) (memq 'link (org-element-restriction 'bold)))
      (let ((org--link-parse-colors-only (or org--link-parse-colors-only (not (org-element-property :braced object)))))
        (apply parse-objects begin end object (cons 'link restriction) more))
    (apply parse-objects begin end object restriction more)))

(defun org--link-parse-color (link)
  "Returns LINK, unless we're within the words of a link that may hold only colors, and LINK isn't one."
  (and (or (not org--link-parse-colors-only) (org--braced-link-colors-p (org-element-property :type link))) link))

(defun org--fontify-braced-links (limit)
  "Font-lock matcher: up to LIMIT, gives each TYPE:{…} whole the look that Org gives it to its first space.
This always returns nil, so it adds no face itself."
  (while (re-search-forward "\\_<[[:alpha:]][[:alnum:]_-]*:{" limit t)
    (let ((begin (match-beginning 0)))
      ;; Org makes no link within a src block, say, so neither do we.
      (when (get-text-property begin 'htmlize-link)
        (pcase (save-excursion (goto-char begin) (org--braced-link-at-point))
          (`(,type ,open ,close)
           (let* ((look (org-link-get-parameter type :face))
                  (face (cond ((functionp look) (funcall look (buffer-substring-no-properties (1+ open) close))) (look)
                              (t 'org-link))))
             (with-silent-modifications
               (add-face-text-property begin (min (1+ close) (point-max)) face)
               (put-text-property begin (1+ close) 'font-lock-multiline t))))))))
  nil)

(provide 'org-braced-links)
;;; org-braced-links.el ends here
