;;; org-file-blocks.el --- #+NAME: amid a file's opening keywords is a NAME block around the whole file  -*- lexical-binding: t; -*-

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

;; A block acts on some text, a tag on a section, and a #+NAME: keyword on the element beneath it.  A file is an Org
;; tree too, whose heading is its #+title:; so a block may act on it, by a keyword amid those that open the file:
;;
;;     #+title: Lisp or Haskell?
;;     #+parallel: 2 :bar t
;;
;;     * Lisp
;;     Code is data.
;;     * Haskell
;;     Types are propositions.
;;
;; sets the whole file in two columns, a bar between them.  Several nest, the first outermost.  A blank line beneath
;; the keywords is what tells a file's keyword from an element's; see `org--file-blocks-read'.  What follows the name
;; is as on a #+begin_NAME line; `#+parallel: t' is `#+parallel:', and `#+parallel: nil' is no keyword at all.
;;
;; No #+begin_NAME may hold a heading, so we write none about the file.  Rather, we render the block about a mark, then
;; put the file's own export in the mark's place; so its headings, links, and table of contents are as ever.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'dash)
(require 'cl-lib)
(require 'org)
(require 'ox)
(require 'org-deflink)
(require 'org-block-export)
(require 'org-defblock-tag)
(require 'org-showcase-switch)
(require 'org-parallel-block)

(defvar-local org--file-blocks nil
  "The lines, such as \"red\" or \"details Hint\", of the blocks around the whole file this buffer exports, the
outermost first; see `org--file-blocks-read'.  Local to the buffer an export works in, as `org--latex-head-used' is.")

(defconst org--file-data-blocks '("graph" "smartdiagram")
  "The blocks that draw a file, each heading a node, rather than go around what it exports to.")

(defconst org--file-refusing-blocks '("documentation" "image" "margin" "math" "showcase" "stutter" "tooltip" "tree")
  "The blocks that a whole file cannot go within: they read their text as other than prose, or are but a note's.")

(defconst org--file-blocks-mark "OSBE-THE-FILE-GOES-HERE"
  "Stands for the file's export as the blocks around it are rendered; see `org--file-blocks-wrapper'.")

(defun org--file-block-names ()
  "Returns the names of the blocks that a file's keyword may name: those with a keyword form, and those that draw a
file; sans those named as a keyword of Org's own, such as #+title:, since a file's are Org's."
  (-difference (-union (org--keyword-blocks) (-intersection org--file-data-blocks (--map (format "%s" it) org--supported-blocks)))
               (--keep (and (nth 1 it) (downcase (nth 1 it))) org-export-options-alist)))

(defun org--file-keywords ()
  "Returns (END . LINES): where the keywords opening the buffer end, and the (BEGIN NAME ARGS) of each block's there.
Only lines of keywords, comments, drawers, and blanks open a file.  A block's keyword is the file's when a blank line,
a heading, or nothing comes beneath it and the keywords following it; else it is the element's beneath them."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t) (names (regexp-opt (org--file-block-names))) lines pending)
      (while (cond ((eobp) nil)
                   ((looking-at-p "[ \t]*$") (setq lines (append pending lines) pending nil) t)
                   ((looking-at org-property-drawer-re) (goto-char (match-end 0)) t)
                   ((looking-at (format "[ \t]*#\\+\\(%s\\):[ \t]*\\(.*?\\)[ \t]*$" names))
                    (push (list (point) (match-string-no-properties 1) (match-string-no-properties 2)) pending))
                   ;; These are text, although they look as keywords do.
                   ((looking-at-p "[ \t]*#\\+\\(?:include\\|toc\\|html\\|latex\\|beamer\\|md\\|ascii\\):") nil)
                   (t (looking-at-p "[ \t]*#\\(?:\\+[^ \t\n]+:\\| \\|$\\)")))
        (forward-line 1))
      (when (or (eobp) (org-at-heading-p)) (setq lines (append pending lines)))
      (cons (point) (nreverse lines)))))

(defun org--file-blocks-read (backend)
  "Axes the opening keywords that name a block around the whole file, and records them, for `org--file-blocks-wrap'.

  #+title: Notes
  #+red: t            ⇒  (\"red\" \"details Hint\"), so the file is red, and folded beneath “Hint”.
  #+details: Hint
  #+box: nil

  Try induction.

Those that draw the file, `org--file-data-blocks', do so now: all beneath the keywords becomes their BACKEND drawing."
  (pcase-let ((`(,end . ,lines) (org--file-keywords)))
    (when lines
      (let ((end (copy-marker end)) blocks)
        (pcase-dolist (`(,begin ,name ,args) (reverse lines))
          (goto-char begin)
          (delete-region begin (min (point-max) (1+ (line-end-position))))
          (-when-let (args (org--block-keyword-args args))
            (when (member (downcase name) org--file-refusing-blocks)
              (user-error "“#+%s:” atop a blank line is of the whole file, which cannot go within that block" name))
            (push (cons name args) blocks)))
        (pcase-dolist (`(,name . ,args) blocks)
          (if (not (member (downcase name) org--file-data-blocks)) (push (string-trim (concat name " " args)) org--file-blocks)
            (goto-char end)
            (org--section-as-block name (concat " " args) backend (point-max))))
        (setq org--file-blocks (nreverse org--file-blocks))
        (set-marker end nil)))))

(defun org--file-column-breaks (backend)
  "Makes each #+columnbreak: a LaTeX one, if BACKEND is LaTeX's and a `parallel' block goes around the whole file.
Run once the blocks within the file are rewritten, so the breaks left are the file's; that block sees but a mark."
  (when (and (eq (org--base-backend backend) 'latex)
             (--any? (string-match-p "\\`parallel\\(?: \\|\\'\\)" (downcase it)) org--file-blocks))
    (goto-char (point-min))
    (let ((case-fold-search t))
      (while (re-search-forward org--parallel-column-break-re nil t)
        (when (save-match-data (eq (org-element-type (org-element-at-point (match-beginning 0))) 'keyword))
          (replace-match "#+latex: \\par\\columnbreak" t t))))))

(defun org--file-blocks-breakable (latex)
  "Returns the LATEX of a block about `org--file-blocks-mark', such that it may break across pages, as a file's must:
a tcolorbox is told so; a highlight's \\parbox, which cannot, becomes one; and a minipage, a mere group."
  (setq latex (replace-regexp-in-string
               (format "\\\\colorbox{\\([^}]*\\)}{\\\\parbox{[^}]*}{\\(%%?[ \t\n]*%s[^{}]*\\)}}" org--file-blocks-mark)
               "\\\\begin{tcolorbox}[colback=\\1,colframe=\\1,sharp corners]\\2\\\\end{tcolorbox}" latex t))
  (when (string-search "\\begin{tcolorbox}" latex)
    (cl-pushnew "tcolorbox" org--latex-head-used :test #'equal)
    (cl-pushnew "\\tcbuselibrary{breakable}" org--latex-head-used :test #'equal))
  (--> latex
       (replace-regexp-in-string "\\\\begin{tcolorbox}\\(?:\\[\\(\\]?\\)\\)?"
                                 (lambda (it) (concat "\\begin{tcolorbox}[breakable" (if (string-suffix-p "[" it) "," "]"))) it t t)
       (replace-regexp-in-string "\\\\begin{minipage}\\(?:\\[[^]]*\\]\\)*{[^}]*}" "\\begingroup" it t t)
       (string-replace "\\end{minipage}" "\\endgroup" it)))

(defun org--file-block-around (block body backend)
  "Returns BODY, exported along BACKEND, within what BLOCK, such as \"details Hint\", puts about its contents there.
BLOCK inherits the file's #+property: lines.  It is an error if it does not show its contents once, whole."
  (let* ((name (car (split-string block)))
         ;; In HTML, a raw mark, as prose would be a <p>, which holds no heading.
         (mark (if (eq backend 'md) org--file-blocks-mark
                 (format "#+begin_export %s\n%s\n#+end_export" backend org--file-blocks-mark)))
         (properties (mapconcat (lambda (it) (format "#+property: %s\n" it)) (cdar (org-collect-keywords '("PROPERTY"))) ""))
         (rendered (org--showcase-export (format "%s\n#+begin_%s\n%s\n#+end_%s\n" properties block mark name) backend)))
    (unless (and (length= (split-string rendered org--file-blocks-mark) 2) (not (string-match-p "begin.export" rendered)))
      (user-error "“#+%s:” atop a blank line is of the whole file, which that block does not show whole" name))
    (pcase-let ((`(,latex ,html) org--showcase-heads))
      (dolist (it (reverse latex)) (cl-pushnew it org--latex-head-used :test #'equal))
      (dolist (it (reverse html)) (org-html-head-require it)))
    (when (eq backend 'latex) (setq rendered (org--file-blocks-breakable rendered)))
    (pcase-let ((`(,before ,after) (split-string rendered org--file-blocks-mark)))
      (if (string-match "^>[> ]*\\'" before)
          ;; Markdown's box and callouts are quotes, on whose every line is “> ”.
          (concat before (string-replace "\n" (concat "\n" (match-string 0 before)) body) after)
        ;; Blank lines, so that Markdown within HTML is still Markdown.
        (format "%s\n\n%s\n\n%s" (string-trim-right before) body (string-trim-left after))))))

(defun org--file-blocks-wrap (body backend _info)
  "Returns BODY, all that the file exports to beneath its title along BACKEND, within its `org--file-blocks', if any."
  (let ((backend (if (org-export-markdown-p) 'md (org--base-backend backend))))
    (when (and org--file-blocks (memq backend '(html latex md)))
      (concat (--reduce-r-from (org--file-block-around it acc backend) (string-trim body "\n+" "\n+") org--file-blocks)
              "\n"))))

(provide 'org-file-blocks)
;;; org-file-blocks.el ends here
