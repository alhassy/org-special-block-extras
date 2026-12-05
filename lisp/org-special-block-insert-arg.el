;;; org-special-block-insert-arg.el --- C-c C-v C-j inserts a special block's argument, as it does a src block's  -*- lexical-binding: t; -*-

;; Copyright (c) 2021 Musa Al-hassy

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

;; In a src block, C-c C-v C-j (`org-babel-insert-header-arg') completes a header argument, then its
;; value, and appends both to the #+begin_src line.  We teach it special blocks too:
;;
;;   #+begin_math          C-c C-v C-j  hints ⏎ (beside folded) ⏎      #+begin_math :hints (beside folded)
;;
;; It offers the block's own keywords, as `org-defblock' declares them, and the switches every block
;; understands, such as :folded, each beside what it does; then the shapes its value takes, each beside
;; what it means.  In a src block, those switches, and their shapes, join Babel's own header arguments.

;;; Code:

(require 'org)
(require 'ob-core)
(require 'dash)
(require 'org-special-block-at-point)
(require 'org-block-switches)

(defun org--block-own-arg-specs (name)
  "Returns (KEY DEFAULT GIST VALUES) for each argument of a NAME block's own: its main argument, by name, then its
keywords, as `org-defblock' declares them.  GIST says what KEY does, and VALUES are the shapes of value on offer,
each a STRING or (STRING GIST); both come from the block's `:arguments'.
By way of example, for math, (:hints between \"How each hint shows: …\" ((\"between\" \"between the …\") …))."
  (let* ((handler (intern-soft (format "org--%s-block" name)))
         (declared (get handler 'org-arguments))
         (args (get handler 'org-defblock-args))
         (main (plist-get args :main)))
    (append (--map (let* ((key (intern (format ":%s" (car it))))
                          (spec (assq key declared)))
                     ;; A default is a form, as `cl-defun' has it; a quoted symbol, such as 'between, is the symbol.
                     (list key (pcase (cadr it) (`(quote ,x) x) (x x)) (cadr spec) (cddr spec)))
                   (append (and (car main) (list main)) (plist-get args :keys)))
            ;; A block of &allow-other-keys may declare more, such as a graph's :direction.
            (--map (list (car it) nil (cadr it) (cddr it))
                   (--remove (memq (car it) (cons (and (car main) (intern (format ":%s" (car main))))
                                                  (--map (intern (format ":%s" (car it))) (plist-get args :keys))))
                             declared)))))

(defun org--block-arg-specs (name)
  "Returns (KEY DEFAULT GIST VALUES) for each argument a NAME block takes: its own, `org--block-own-arg-specs', then
the switches it does not shadow, each's GIST the first line of its docstring and its VALUES its `:values'."
  (let ((own (org--block-own-arg-specs name)))
    (append own (cl-loop for (key _ . switch) in org-block-switches
                         unless (assq key own)
                         collect (list key nil (car (split-string (or (documentation switch t) "") "\n"))
                                       (alist-get key org--block-switch-values))))))

(defun org--completing-read-annotated (prompt candidates &optional default)
  "Returns the string read, at PROMPT, completing among CANDIDATES, each a STRING or (STRING GIST), its GIST beside it;
DEFAULT, when the input is empty.  Any other input is taken as is, so a shape may be edited before it is entered."
  (let* ((candidates (--map (if (consp it) it (list it)) candidates))
         (width (1+ (apply #'max 0 (--map (length (car it)) candidates))))
         (completion-extra-properties
          (list :annotation-function
                (lambda (it) (-when-let (gist (cadr (assoc it candidates)))
                               (concat (make-string (max 1 (- width (length it))) ?\s)
                                       (propertize gist 'face 'completions-annotations)))))))
    (completing-read prompt (mapcar #'car candidates) nil nil nil nil default)))

(defun org-special-block-insert-arg (&optional key value)
  "Append KEY VALUE to the #+begin_ line of the special block at point: KEY completed among the block's arguments and
switches, each beside what it does; then VALUE among the shapes it takes, each beside what it means.
  #+begin_math   C-c C-v C-j hints ⏎ (beside folded) ⏎   #+begin_math :hints (beside folded)
A shape may be edited before it is entered, or another value typed; an empty one is the declared default, if any,
else nothing, as for a switch such as :folded, which is then t.  See `org--block-arg-specs'."
  (interactive)
  (let* ((block (or (org-special-block-at-point) (user-error "Not in a special block")))
         (name (downcase (org-element-property :type block)))
         (specs (org--block-arg-specs name))
         (key (or key (intern (org--completing-read-annotated
                               (format "Argument of %s: " name)
                               (-map (-lambda ((key default gist))
                                       (list (symbol-name key)
                                             (string-join (-non-nil (list gist (and default (format "Default: %s" default))))
                                                          "  ")))
                                     specs)))))
         (key (if (string-prefix-p ":" (symbol-name key)) key (intern (format ":%s" key))))
         (spec (cdr (assq key specs)))
         (default (and (car spec) (format "%s" (car spec))))
         (value (or value
                    (org--completing-read-annotated
                     (format "%s value%s: " key (if default (format " (default %s)" default) ""))
                     (append (and default (not (assoc default (--map (ensure-list it) (nth 2 spec))))
                                  (list (list default "the default")))
                             (nth 2 spec))
                     default))))
    (save-excursion
      (goto-char (org-element-property :post-affiliated block))
      (end-of-line)
      (skip-chars-backward " \t")
      (delete-region (point) (line-end-position))
      (insert (format " %s%s" key (if (org-string-nw-p (format "%s" value)) (format " %s" value) ""))))
    t))

(defun org--special-block-insert-arg (&optional key value)
  "Insert KEY VALUE into the special block at point, as `org-special-block-insert-arg'; nil in, or out of, a src block."
  (when (and (not (org-in-src-block-p)) (org-special-block-at-point))
    (org-special-block-insert-arg key value)))

(defun org--babel-insert-switch-too (insert &rest args)
  "Calls INSERT, `org-babel-insert-header-arg', on ARGS, with our switches among the header arguments it completes."
  (let ((org-babel-common-header-args-w-values
         (append org-babel-common-header-args-w-values
                 ;; Babel completes a value among symbols; ours are strings, whose shapes it then offers.
                 (--map (cons (intern (substring (symbol-name (car it)) 1))
                              (-if-let (values (alist-get (car it) org--block-switch-values))
                                  (list (--map (intern (car (ensure-list it))) values))
                                :any))
                        org-block-switches))))
    (apply insert args)))

(advice-add 'org-babel-insert-header-arg :before-until #'org--special-block-insert-arg)
(advice-add 'org-babel-insert-header-arg :around #'org--babel-insert-switch-too)

(provide 'org-special-block-insert-arg)
;;; org-special-block-insert-arg.el ends here
