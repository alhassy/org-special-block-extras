;;; org-context.el --- &context: what a body asks of its surroundings, by name  -*- lexical-binding: t; -*-

;; Copyright (c) 2027 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, lisp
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

;; Dependency injection, by keyword: `org-defblock', `org-deflink', and `org-deftag' each offer their body a record, and
;; the body takes only what its arglist names after &context; e.g., (&optional title &context backend contents).
;; Likewise the switches of `org-defswitch', whose arglists are `cl-defun' ones.
;;
;; Until January 2029, a body may instead mention an item anaphorically, as o-backend: see `org--context-legacy'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'dash)
(require 'cl-lib)

(defun org--context-items (who spec offered)
  "Returns the (KEY VAR DEFAULT) of each item of SPEC, a `cl-defun' &key list; an error, naming WHO, for a key not OFFERED.
  (backend ((:contents text)) (args 3)), (:backend :contents :args)
    ⇒  ((:backend backend nil) (:contents text nil) (:args args 3))
Hence a misspelt key, such as contnets, is refused as the definition expands, rather than silently bound to nil."
  (--map (pcase-let ((`(,key ,var ,default)
                      (pcase it
                        ((pred symbolp) (list (intern (format ":%s" it)) it nil))
                        (`((,key ,var) . ,default) (list key var (car default)))
                        (`(,var . ,default) (list (intern (format ":%s" var)) var (car default))))))
           (unless (memq key offered)
             (error "‘%s’ asks for %s, which is not on offer; only %s are" who key offered))
           (list key var default))
         spec))

(defun org--injected-vars (who spec offered)
  "Returns the variables that SPEC binds; an error, naming WHO, for a key not OFFERED; see `org--context-items'.
  (backend ((:contents text))), (:backend :contents)  ⇒  (backend text)"
  (mapcar #'cadr (org--context-items who spec offered)))

(defun org--arglist-section (arglist marker)
  "Returns what ARGLIST has after MARKER, up to its next &-word; e.g., for (a &key b c &context d) and &key, (b c)."
  (--take-while (not (memq it '(&optional &key &rest &allow-other-keys &context))) (cdr (memq marker arglist))))

(defun org--context-lets (who spec values &optional taken)
  "Returns the `let' bindings by which SPEC, what follows &context, names its items' VALUES, an alist of (KEY . FORM).
  (backend ((:contents text))), ((:backend . b) (:contents . (f c)))  ⇒  ((backend b) (text (f c)))
WHO is at fault when SPEC asks for what VALUES lacks, or for a variable TAKEN by another argument.  A form not asked for
is never evaluated."
  (--map (pcase-let ((`(,key ,var ,default) it))
           (when (memq var taken)
             (error "‘%s’: %s is both an argument and in &context; rename the latter, as ((%s VAR))" who var key))
           (let ((value (cdr (assq key values))))
             (list var (if default `(or ,value ,default) value))))
         (org--context-items who spec (mapcar #'car values))))

(defun org--mentions-p (form names)
  "Returns non-nil iff FORM mentions any of the symbols NAMES, anywhere within it."
  (cond ((symbolp form) (and form (memq form names)))
        ((consp form) (or (org--mentions-p (car form) names) (org--mentions-p (cdr form) names)))
        ((vectorp form) (cl-some (lambda (it) (org--mentions-p it names)) form))))

;;;; The deprecated anaphors, o-NAME.  TODO: Axe this section, its callers, and its test, in January 2029.

(defun org--context-legacy (offered forms)
  "Returns the &context items by which FORMS' deprecated anaphors are had: o-KEY, for each KEY of OFFERED they mention.
  (:backend :heading), ((insert o-heading))  ⇒  (((:heading o-heading)))"
  (cl-loop for key in offered
           for anaphor = (intern (concat "o-" (substring (symbol-name key) 1)))
           when (org--mentions-p forms (list anaphor))
           collect `((,key ,anaphor))))

(defun org--context-legacy-warning (macro name legacy)
  "Returns the forms that tell of the deprecated anaphors, LEGACY, in the body of (MACRO NAME …), as it is defined.
For none, these are no forms at all; see `org--context-legacy'."
  (when legacy
    (let ((new (mapconcat (lambda (it) (substring (symbol-name (caar it)) 1)) legacy " ")))
      `((message "%s" ,(format "‘%s %s’: deprecated, and gone in January 2029: %s.  Ask by &context instead: (%s %s (⋯ &context %s) ⋯)"
                               macro name (mapconcat (lambda (it) (symbol-name (cadar it))) legacy ", ") macro name new))))))

(provide 'org-context)
;;; org-context.el ends here
