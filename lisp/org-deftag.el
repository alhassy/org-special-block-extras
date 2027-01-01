;;; org-deftag.el --- org-deftag: tags as functions on Org sections  -*- lexical-binding: t; -*-

;; Copyright (c) 2023 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, tags, convenience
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

;; Just as a special block is a function on a region of text, a tag is a
;; function on an Org section: `org-deftag' declares one.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'cl-lib)
(require 'dash)
(require 'org)
(require 'org-context)
(require 'org-deflink)

(defun org--deftag-parse-args (args)
  "The `cl-defun'-style ARGS ↦ ((NAME DEFAULT POSITIONAL?) …).

  (&optional (color \"pink\") size &key note)  ↦  ((color \"pink\" t) (size nil t) (note nil nil))

`&optional' names are positional: bound by the tag's underscore-separated items, in order.
`&key' names are bound only by the section's properties."
  (let (section result)
    (unless (memq (car args) '(nil &optional &key))
      (error "Nothing may precede &optional or &key in an arglist, but saw %S" args))
    (dolist (it args (nreverse result))
      (if (memq it '(&optional &key))
          (setq section it)
        (push (list (if (consp it) (car it) it) (when (consp it) (cadr it)) (eq section '&optional))
              result)))))

(eval-and-compile ;; `org-deftag' calls this as it expands.
(defun org--deftag-regexp (name)
  "NAME ↦ a regexp for the tag :NAME: or :NAME_item…: among a heading line's trailing tags.

Group 1 is the tag sans its closing colon ---so axing it leaves its neighbours' colons intact--- and
group 2 its items; e.g., for :fold_pink_big:, group 2 is \"_pink_big\".  Org tags cannot hold hyphens,
whereas block names often do ---e.g., org--showcase-- so we match the line ourselves."
  (format "\\(:%s\\(_[^: \t]*\\)?\\):\\(?:[^ \t\n]*:\\)?[ \t]*$" (regexp-quote (format "%s" name)))))

(defconst org--tag-context-keys '(:backend :heading :tag-args :properties :drawer)
  "What a tag's body may ask for, after &context in its arglist; see `org-deftag'.")

(defmacro org-deftag (name args docstring &rest body)
  "Re-render each Org section tagged :NAME: by running BODY at export time.

A tag is to a section what a special block is to a region: a function on it.
For example, the following renders a section as a <details> element.

   (org-deftag fold (&optional (color \"pink\") &context heading)
     \"HTML export a section as a <details> block, tinted COLOR.\"
     (insert \"\\n#+html:\"
             (format \"<details style=\\\"background-color: %s\\\">\" color)
             \"<summary>\" (string-trim-left heading \"\\\\*+ \")
             \"</summary>\")
     (org-next-visible-heading 1)
     (insert \"#+html: </details>\"))

Then a heading tagged :fold_teal: is folded away, on a teal background;
with a bare :fold: tag, the section's :COLOR: property is used, else pink.

To export a section as a special block, there is no need for a tag of
its own: declare the block with `org-defblock' and its `:tag t' option.

ARGS is a `cl-defun'-style arglist, such as

   (&optional (color \"pink\") size &key note)

The `&optional' arguments are positional: they are bound to the
underscore-separated items after NAME in the tag, in order; an item missing
from the tag falls back to the section's property of the same name ---e.g.,
:COLOR: teal--- and then to its default.  The `&key' arguments are bound only
by properties, then defaults.  See `org--deftag-parse-args'.

BODY runs with point at the start of the heading's line, which has been
erased along with any property drawer beneath it.  It sees ARGS' arguments, and
whatever else it asks for after &context in ARGS, as an `org-defblock' does:

   (org-deftag wip (&context heading drawer)
     \"Say, beneath the heading, that its section is unfinished.\"
     (insert heading \"\\n\" (or drawer \"\") \"/To be continued!/\\n\"))

On offer, as `org--tag-context-keys' lists them:
- backend:    the export backend, such as `html' or `latex', or the one it derives from;
- heading:    the heading's text, stars included, sans the :NAME…: tag;
- tag-args:   the tag's underscore-separated items after NAME, e.g. (\"pink\");
- properties: the section's properties as a plist, e.g. (:color \"pink\"); and
- drawer:     the erased property drawer, as text, or nil; reinsert it with
              the heading to keep the section's properties, such as CUSTOM_ID.

The result is the function `org--NAME-tag', added to
`org-export-before-parsing-functions' at depth -50, so that tags run before
special blocks are rewritten; a tag may thereby produce special blocks."
  (declare (indent defun) (doc-string 3))
  (let* ((func-name (intern (format "org--%s-tag" name)))
         (tag-re (org--deftag-regexp name))
         (arguments (org--deftag-parse-args (--take-while (not (eq it '&context)) args)))
         (legacy (org--context-legacy org--tag-context-keys (cons args body))))
    `(progn
       ,@(org--context-legacy-warning 'org-deftag name legacy)
       (defun ,func-name (org--backend)
         ,docstring
         ;; A backend deriving from html or latex, such as a blog's, is html or latex to the body, as to a link's.
         (let ((org--backend (org--base-backend org--backend)) (case-fold-search t))
           ;; We visit only the heading lines that carry this tag, rather than walk every heading as
           ;; `org-map-entries' would; each section's rewrite leaves point at the next heading, whence we search on.
           (save-excursion
             (goto-char (point-min))
             (when (re-search-forward ,(concat "^\\*+ .*" tag-re) nil t)
               (outline-show-all))
             (goto-char (point-min))
             (while (re-search-forward ,(concat "^\\*+ .*" tag-re) nil t)
               (goto-char (line-beginning-position))
               ;; Names of our own, which BODY cannot capture; it sees just its arguments, and what its &context asks for.
               (let ((org--here (point)))
                 (save-match-data
                   (let ((org--line (buffer-substring (line-beginning-position) (line-end-position))))
                     (when (string-match ,tag-re org--line)
                       ;; Read the match before anything else matches ---`split-string' included.
                       (let* ((org--items (match-string 2 org--line))
                              ;; The heading's line, sans this tag; a lone ":" left behind means it was the only tag.
                              (org--heading (replace-regexp-in-string "[ \t]+:[ \t]*$" "" (replace-match "" t t org--line 1)))
                              (org--tag-args (cdr (split-string (or org--items "") "_")))
                              (org--properties (cl-loop for (key . value) in (org-entry-properties nil 'standard)
                                                        append (list (intern (concat ":" (downcase key))) value)))
                              ;; The property drawer goes with the heading: its contents live on in the properties.
                              (org--drawer (-when-let (body-start (car (org-get-property-block)))
                                             (save-excursion
                                               (goto-char body-start)
                                               (forward-line -1)
                                               (when (looking-at org-property-drawer-re)
                                                 (prog1 (concat (match-string 0) "\n")
                                                   (delete-region (match-beginning 0) (min (1+ (match-end 0)) (point-max))))))))
                              ;; Wherever BODY leaves point, the next heading must still begin a line.
                              (org--next-heading (save-excursion (outline-next-heading) (copy-marker (point) t))))
                         (ignore org--backend org--heading org--tag-args org--properties org--drawer)
                         (delete-region (line-beginning-position) (line-end-position))
                         (let* (,@(org--context-lets (format "org-deftag %s" name)
                                                     (append (org--arglist-section args '&context) legacy)
                                                     '((:backend . org--backend) (:heading . org--heading) (:tag-args . org--tag-args)
                                                       (:properties . org--properties) (:drawer . org--drawer))
                                                     (mapcar #'car arguments))
                                ,@(cl-loop with position = -1
                                           for (arg default positional?) in arguments
                                           collect `(,arg (or ,@(when positional? `((nth ,(cl-incf position) org--tag-args)))
                                                              (plist-get org--properties ,(intern (format ":%s" (downcase (symbol-name arg)))))
                                                              ,default))))
                           ,@body)
                         (goto-char org--next-heading)
                         (unless (bolp) (insert "\n"))
                         (set-marker org--next-heading nil)))))
                 ;; A rewrite leaves point at the next heading; else, we step past this line ourselves.
                 (when (= (point) org--here) (forward-line 1)))))))
       (add-hook 'org-export-before-parsing-functions #',func-name -50)
       #',func-name)))

(provide 'org-deftag)
;;; org-deftag.el ends here
