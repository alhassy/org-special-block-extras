;;; org-block-header-args.el --- Default arguments for special blocks, as header-args are for src blocks  -*- lexical-binding: t; -*-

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

;; By way of example, every details block of this section is titled in red, and the second also
;; folds a box around itself:
;;
;;     * Exercises
;;       :PROPERTIES:
;;       :header-args:details: :title-color red
;;       :END:
;;
;;       #+begin_details Hint
;;       …
;;       #+end_details
;;
;;       #+header: :boxed t
;;       #+begin_details Answer
;;       …
;;       #+end_details
;;
;; That is, a NAME block takes its arguments' defaults just as a src block of language NAME takes
;; its header-args ---there is nothing new to learn.  From weakest to strongest:
;;
;;   1. `org-babel-default-header-args:NAME', an alist; e.g., ((:title-color . "red")).
;;   2. #+PROPERTY: header-args:NAME :key value, for the whole file.
;;   3. :header-args:NAME: in a heading's drawer, for its subtree; :header-args:NAME+: adds to it.
;;   4. #+header: :key value lines just above the block.
;;   5. The block's own #+begin_NAME line.
;;
;; A block's main argument is given by its name, as with #+begin_details :title Hint; and switches,
;; such as :let and :folded, are inherited alike ---even by Org's own blocks: a src block of
;; language LANG inherits switches from header-args:LANG, as it does Babel's own header arguments.
;; Babel's language-agnostic header-args are left to src blocks, being about evaluation.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'cl-lib)
(require 'dash)
(require 'org)
(require 'org-element)

(defun org--header-pairs-end (header pos)
  "Returns where the VAR=VALUE pairs opening at POS of HEADER end, at the next :KEY, as Babel's :var a=1 b=2; else nil.
By way of example, \"N=3 WHO=Jasim :folded t\" from 0 gives 13; a (list) or \"string\" opens no pairs."
  (and (eq pos (string-match "[^ \t\n=(\"][^ \t\n=]*=" header pos))
       (if (string-match "[ \t]+:[^ \t\n]" header pos) (match-beginning 0) (length header))))

(defun org--read-header (header)
  "HEADER ↦ its words as Lisp values, a word Lisp cannot read whole, or reads only by unescaping, staying a string.
  \"Title :n 2 :color #6c7086 :font Helvetica,Arial\"  ↦  (Title :n 2 :color \"#6c7086\" :font \"Helvetica,Arial\")
So hex colors need no quotes, as with Org's own #+attr_html: lines; \"quoted strings\" and (lists) read as Lisp.
An Org link is a word, spaces and all, rather than Lisp's vector: \"[[*Folds][the folds]] :n 2\" ↦ (\"[[*Folds][the folds]]\" :n 2).
So too are a :KEY's VAR=VALUE pairs, up to the next :KEY; see `org--header-pairs-end'."
  (let ((header (or header "")) (pos 0) values)
    (while (string-match "[^ \t\n]+" header pos)
      (let* ((beg (match-beginning 0)) (end (match-end 0))
             ;; Only a word opening in [[ may be a link, so the rest of the header is searched only then.
             (link-end (and (eq ?\[ (aref header beg)) (< (1+ beg) (length header)) (eq ?\[ (aref header (1+ beg)))
                            (eq beg (string-match (concat "\\(?:" org-link-bracket-re "\\)[^ \t\n]*") header beg))
                            (match-end 0)))
             ;; After a :KEY, Babel's VAR=VALUE pairs run to the next :KEY, as one string.
             (pairs-end (and (keywordp (car values)) (org--header-pairs-end header beg)))
             (word-end (or link-end pairs-end end))
             ;; A ? opens no character, as in Lisp: “?!” is just punctuation.
             (read (unless (or link-end pairs-end (eq ?? (aref header beg))) (condition-case nil (read-from-string header beg) (error nil)))))
        ;; A symbol the reader unescaped, such as `\\' read as `\', stays as written.
        (when (and read (symbolp (car read))
                   (not (equal (symbol-name (car read)) (substring header beg (cdr read)))))
          (setq read nil))
        (if (and read (>= (cdr read) word-end))
            (setq values (cons (car read) values) pos (cdr read))
          (setq values (cons (substring header beg word-end) values) pos word-end))))
    (nreverse values)))

(defun org--header-arg-of (name key)
  "(NAME, KEY) ↦ the default `org-babel-default-header-args:NAME' gives KEY, as Babel's does for a src block.
  (setq org-babel-default-header-args:details \\='((:title-color . \"red\")))  ⇒  (org--header-arg-of \\='details :title-color) = \"red\""
  (let ((defaults (intern (format "org-babel-default-header-args:%s" name))))
    (and (boundp defaults) (alist-get key (symbol-value defaults)))))

(defun org--block-refuse-unknown-keys (name handler-args known)
  "(NAME, HANDLER-ARGS, KNOWN) ↦ nil when each key of the plist HANDLER-ARGS is KNOWN; else an error naming the rest."
  (-when-let (unknown (cl-loop for key in handler-args by #'cddr
                               unless (memq key (cons :contents-occur-as-link-description known))
                               collect key))
    (error "‘%s’: unknown header argument%s %s; it takes %s" name
           (if (cdr unknown) "s" "") (mapconcat #'symbol-name unknown " ")
           (if known (mapconcat #'symbol-name known " ") "no header arguments"))))

(defun org--link-arguments (label keys)
  "Returns (MAIN . PLIST): a link's LABEL split where the first of KEYS opens, the rest read as a block's header line.
  (org--link-arguments \"Why not? :color red :n 2\" \\='(:color :n))  ⇒  (\"Why not?\" :color red :n 2)
Until one of KEYS, a :word is LABEL's own text, as links' labels are often prose."
  (let ((start (and keys (string-match (format "\\(?:\\`\\|[ \t\n]+\\)\\(%s\\)\\(?:[ \t\n]\\|\\'\\)" (regexp-opt (-map #'symbol-name keys)))
                                       (or label "")))))
    (if (not start) (list label)
      (cons (substring label 0 start) (org--header-plist (substring label start))))))

(defun org--header-plist (header)
  "Returns HEADER, text opening with a :KEY, as a plist; a :KEY followed by another, or by nothing, is t.
  (org--header-plist \":copy :color red\")  ⇒  (:copy t :color red)"
  (let ((values (org--read-header header)) plist)
    (while values
      (let ((key (pop values)))
        (setq plist (append plist (list key (if (or (null values) (keywordp (car values))) t (pop values)))))
        ;; The further words of a value sans quotes, as in :title Mind the gap, are its own.
        (while (and values (not (keywordp (car values))))
          (setq plist (append (butlast plist) (list (format "%s %s" (car (last plist)) (pop values))))))))
    plist))

(defun org--plist-merge (&rest plists)
  "PLISTS ↦ one plist of all their keys, a later plist's value winning; (:a 1 :b 2), (:b 3) ↦ (:a 1 :b 3)."
  (let (merged)
    (dolist (plist plists merged)
      (cl-loop for (key value) on plist by #'cddr
               do (setq merged (plist-put merged key value))))))

(defun org--plist-partition (plist pred)
  "(PLIST, PRED) ↦ (MATCHING . REST): PLIST's KEY VALUE pairs whose KEY satisfies PRED, and the others.
  (:folded t :color red), (lambda (key) (eq key :folded))  ↦  ((:folded t) :color red)"
  (let (matching rest)
    (cl-loop for (key value) on plist by #'cddr
             do (if (funcall pred key) (setq matching (cl-list* value key matching)) (setq rest (cl-list* value key rest))))
    (cons (nreverse matching) (nreverse rest))))

(defvar org--block-header-args-memo nil
  "When non-nil, a table memoising `org--block-header-args' inherited lookups, by enclosing heading and property.
Bind it only while the buffer does not change.")

(defun org--inherited-header-args (pos property)
  "Returns PROPERTY's value at POS, inherited as Org would; read once per enclosing heading under `org--block-header-args-memo'."
  (if (not org--block-header-args-memo)
      (org-entry-get pos property 'inherit)
    (let ((key (cons (save-excursion (goto-char pos) (if (org-before-first-heading-p) 0 (org-back-to-heading t) (point)))
                     property)))
      (pcase (gethash key org--block-header-args-memo 'missing)
        ('missing (puthash key (org-entry-get pos property 'inherit) org--block-header-args-memo))
        (value value)))))

(defun org--block-header-args (elem name)
  "(ELEM, NAME) ↦ the keyword arguments block ELEM inherits as a src block of language NAME would; see the Commentary.
  :header-args:details: :title-color red, on an enclosing heading  ↦  (:title-color red)
For a nil NAME, those every src block inherits: Babel's language-agnostic `org-babel-default-header-args' and
header-args.  The line's own arguments are not among them; they win over these."
  (let ((defaults (if name (intern (format "org-babel-default-header-args:%s" name)) 'org-babel-default-header-args))
        (keywords (lambda (header) (-drop-while (-not #'keywordp) (org--read-header header)))))
    (apply #'org--plist-merge
           (and (boundp defaults) (--mapcat (list (car it) (cdr it)) (symbol-value defaults)))
           ;; Org's inheritance gives #+PROPERTY: lines, then each enclosing heading's, a `+' adding rather than replacing.
           (funcall keywords (org--inherited-header-args (org-element-property :begin elem) (if name (format "header-args:%s" name) "header-args")))
           (mapcar keywords (org-element-property :header elem)))))

(provide 'org-block-header-args)
;;; org-block-header-args.el ends here
