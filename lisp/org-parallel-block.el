;;; org-parallel-block.el --- The `parallel' multi-column block  -*- lexical-binding: t; -*-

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

;; The `parallel' special block for multi-column layouts.
;; HTML uses CSS columns or flexbox; LaTeX uses the multicols environment.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'org-defblock)

;;;;;; parallel

(defun org--parallel-columns (raw)
  "Returns (PREAMBLE COUNT . COLUMNS): RAW's text before its first heading; how many headings are its shallowest; and
the Org that sets each as a column, #+columnbreak: between them.  Each heading becomes its title in bold, atop its
text, its property drawer axed; a deeper one's, a paragraph of its own.  \"Intro\\n** Pros\\nFast.\\n** Cons\\nBig.\" gives (\"Intro\\n\" 2 . \"*Pros*\\nFast.\\n#+columnbreak:\\n*Cons*\\nBig.\")."
  (with-temp-buffer
    (insert raw)
    (org-mode)
    (goto-char (point-min))
    (let* ((first (if (re-search-forward org-outline-regexp-bol nil t) (match-beginning 0) (point-max)))
           (preamble (buffer-substring-no-properties (point-min) first))
           (top (progn (goto-char first) (cl-loop while (re-search-forward org-outline-regexp-bol nil t)
                                                  minimize (- (match-end 0) (match-beginning 0) 1))))
           (count 0))
      (delete-region (point-min) first)
      (goto-char (point-min))
      (while (re-search-forward org-complex-heading-regexp nil t)
        (let ((level (- (match-end 1) (match-beginning 1))) (title (or (match-string-no-properties 4) "")))
          ;; A column's first heading begins it, after a break; a deeper one, a paragraph of its own.
          (replace-match (format "%s*%s*" (cond ((> level top) "\n") ((> (cl-incf count) 1) "#+columnbreak:\n") (t ""))
                                 title)
                         t t)
          (forward-line 1)
          (when (looking-at org-property-drawer-re)
            (delete-region (match-beginning 0) (min (point-max) (1+ (match-end 0)))))))
      (cons preamble (cons count (buffer-string))))))

(defconst org--parallel-column-break-re "^[ \t]*#\\+columnbreak:[ \t]*$"
  "A #+columnbreak: on a line of its own, so that mentions such as ~#+columnbreak:~ are left alone.")

(defun org--parallel-by-elements (raw n)
  "Returns RAW with a #+columnbreak: between each of its top-level elements, when it has N of them and no break of
its own; else nil.  An export block, and what it hugs sans a blank line, are one: a nested block's output, as a src
block within its copy button's.  E.g., a src block and a table, beneath widths 62% 38%, are a column each."
  (unless (or (< n 2) (string-match-p org--parallel-column-break-re raw))
    (let ((elements (with-temp-buffer
                      (delay-mode-hooks (org-mode))
                      (insert raw)
                      ;; The section's children are the top-level elements; a heading would make it no section.
                      (let (groups hugs? was-export?)
                        (dolist (e (org-element-contents (org-element-map (org-element-parse-buffer) 'section #'identity nil t)))
                          (let ((text (buffer-substring (org-element-property :begin e) (org-element-property :end e)))
                                (export? (eq (org-element-type e) 'export-block)))
                            (if (and hugs? (or export? was-export?)) (setcar groups (concat (car groups) text))
                              (push text groups))
                            (setq hugs? (zerop (or (org-element-property :post-blank e) 0)) was-export? export?)))
                        (mapcar #'string-trim (nreverse groups))))))
      (when (= n (length elements))
        (string-join elements "\n\n#+columnbreak:\n")))))

(org-defblock parallel (&optional cols &key bar &allow-other-keys :latex-head ("multicol") :manual "#Parallel"
                       :tag [:subsections contents] &context backend raw-contents contents)
              "Place ideas side by side, in columns, possibly with a bar between them.

  #+begin_parallel
  *Lisp:* code is data.

  #+columnbreak:
  *Haskell:* types are propositions.
  #+end_parallel

A fuller example: three columns of set widths, a green bar between them, boxed by the :boxed switch.

  #+begin_parallel 20% 60% 20% :bar green :boxed \"Greetings\"
  Hello, to the left!

  #+columnbreak:
  A super duper wide middle column!

  #+columnbreak:
  Goodbye ---“God be with ye”--- to the right!
  #+end_parallel

ARGUMENTS

  COLS       How many columns, 2 by default; or their widths, such as 20% 60% 20%, in any HTML unit.
  :bar       A rule between the columns: t for black, or a color, such as green; none by default.

SOFT AND HARD COLUMNS

  A count of columns makes soft ones: the text flows between them as the page narrows and widens, and LaTeX
  breaks a column at each #+columnbreak:, which HTML ignores.  Widths make hard ones: each #+columnbreak: ends a
  column, so n widths need n - 1 of them; sans any, n widths over n top-level elements, such as a src block and a
  table, set each in its own column.  Percentages serve best.

AS A SECTION

  A section tagged :parallel: sets each subheading as a column, its title in bold atop its text; COLS defaults to
  how many there are, and its drawer's :COLS: and :BAR: are the block's arguments.  Its own text sits above them.

    * Lisp or Haskell? :parallel:          ≡   #+begin_parallel 2
    ** Lisp                                     *Lisp*
    Code is data.                              Code is data.
    ** Haskell                                  #+columnbreak:
    Types are propositions.                    *Haskell*
                                               Types are propositions.
                                               #+end_parallel"
              (-let* (((preamble count . columns) (and (string-match-p org-outline-regexp-bol raw-contents)
                                                        (org--parallel-columns raw-contents)))
                      (cols (format "%s" (or cols (and columns count) 2)))
                      (widths (split-string cols))
                     ;; Hard columns have their widths given; e.g., 20% 60% 20%, or 5em 20px.
                     (hard? (--any? (not (string-match-p "\\`[0-9]+\\'" it)) widths))
                     ;; As many widths as elements, sans any #+columnbreak:, sets each element in its column.
                     (columns (or columns (and hard? (org--parallel-by-elements raw-contents (length widths)))))
                     (contents (if columns (org-parse columns) contents))
                     (color (if (equal (format "%s" bar) "t") "black" bar)))
                (concat
                 (and preamble (org-parse preamble))
                 (pcase backend
                  ('latex (format (concat "\\par \\begin{minipage}[t]{\\linewidth}\n"
                                          ;; Within the minipage, lest a two-column page be ruled too.
                                          "\\setlength{\\columnseprule}{%s pt}\n"
                                          "\\begin{multicols}{%s}\n%s\n"
                                          "\\end{multicols}\\end{minipage}")
                                  (if bar 2 0)
                                  (if hard? (length widths) cols)
                                  ;; Within a paragraph, TeX would break only once its current line is full.
                                  (replace-regexp-in-string org--parallel-column-break-re "\\\\par\\\\columnbreak" contents)))
                  ((guard (not hard?))
                   (format "<div style=\"column-count: %s;%s\">%s</div>"
                           cols (if bar (format " column-rule: 1px solid %s;" color) "") contents))
                  ;; Each width begins a column, separated by a bar unless it is the last; CONTENTS is Org
                  ;; between export fences, so the columns after the first begin within @@html:…@@.
                  (_ (let ((columns (cl-loop for (width . more) on widths
                                             collect (format "<div style=\"width: %s; margin: 10px; border-right: %s;\">"
                                                             width (if (and bar more) (format "4px solid %s" color) "none"))))
                           (chunks (split-string contents org--parallel-column-break-re)))
                       (format "<div style=\"display: flex; justify-content: space-between; align-items: flex-start;\">%s</div>"
                               (concat (car columns)
                                       (car chunks)
                                       (cl-loop for column in (cdr columns)
                                                for chunk in (cdr chunks)
                                                concat (format "@@html:</div>%s@@%s" column chunk))
                                       "</div>"))))))))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute parallel :arguments
  ((:cols "How many columns, or their widths" ("2" "the default; soft columns") ("3")
          ("\"30% 70%\"" "hard columns, of these widths; #+columnbreak: ends each"))
   (:bar "A rule between the columns" ("t" "black") ("green") ("gray"))))

(org-defblock-attribute parallel :example "
# Two columns, by default; :bar rules them apart, in a color; #+columnbreak: ends a column.
#+begin_parallel 2 :bar green
*Lisp:* code is data.

#+columnbreak:
*Haskell:* types are propositions.
#+end_parallel

# Widths, rather than a count, fix each column's width: #+begin_parallel 30% 70%.")

(provide 'org-parallel-block)
;;; org-parallel-block.el ends here
