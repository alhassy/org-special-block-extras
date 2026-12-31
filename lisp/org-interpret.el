;;; org-interpret.el --- What each Org construct means to a block, as a table  -*- lexical-binding: t; -*-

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

;; A block that reads Org for itself, as a graph's labels and a proof tree do, reinterprets Org's markup.  Here, such an
;; interpreter is written as what it is: a table, saying what each construct means; e.g.,
;;
;;     (org-definterpreter shout ()
;;       "Reads Org as a telegram, its footnotes gathered."
;;       (plain-text         (s) (list :text (upcase s)))
;;       (bold               (_) (org-interpret-join '(:text "STOP ") (kids)))
;;       (footnote-reference (_) (list :notes (list (plist-get (kids) :text)))))
;;
;;     (org-interpret 'shout parsed)     ;; “Hi *you*[fn::a pal]”  ⟶  (:text "HI STOP YOU" :notes ("A PAL"))
;;
;; Constructs seldom stay put, yet they move in but three ways.  A meaning is a plist, so that each has its place:
;;
;; + What stays is text, such as :text above; that of siblings is joined in order.
;; + What moves up, to whoever asked for the meaning, is a list, such as :notes; those of siblings are appended.
;; + What moves down, to the constructs within, is a keyword argument: (kids :depth 1) binds the interpreter's own
;;   parameter `depth', which (org-definterpreter NAME (&key (depth 0)) …) declares as `cl-defun' would.
;;
;; A meaning is no new type, but a plist whose keys are the interpreter's to name; &returns :text string names them, so that
;; a slip, such as :txt, is an error.  Its input is `org-element's parse.
;;
;; A directive, #+NAME: ARGS, has a clause by its NAME, a string; and `payload' takes the element right after it, if
;; it's one that the clause wants; e.g., a #+node: line, and the table beneath it; `payloads' takes all such in a row.
;;
;; A list item holds its own text, and then what is nested in it: `item-text' and `item-body' tell the two apart.
;;
;; Org should mean much the same in every block; so a table says only where its block differs, and inherits the rest, as
;; from the interpreter org-outline.
;;
;; What must await the whole, such as an arc to a target declared later on, is for whoever asked to finish.
;;
;; A block NAME whose `org-defblock' asks for `meaning', after &context, gets its contents as interpreter NAME reads
;; them.
;;
;; The parsing is all Org's, by `org-element'; we only say what its parse means.
;;
;;; The blocks so far, and what each makes of Org:
;;
;; A table sits beneath the one it inherits, and says only how it differs.  Add yours as you write it.
;;
;;   org-element               parses
;;   └─ org-interpret          folds a table over the parse
;;      ├─ math-text           text within maths, such as a hint's words: *bold* is $\textbf{bold}$; its $…$, maths
;;      ├─ graph-label         an item's text is a node's label; its links, arcs and URLs; its footnotes, tooltips
;;      └─ org-outline         drawers fold; comments, footnote definitions, clocks, logbooks, and results are nothing
;;         ├─ math-hint        a line is a row; a list item's hangs from its bullet, which is a •; else, lines as typed
;;         ├─ tree             an item is a proof step, “REASON :: CONCLUSION”; its nested items, the premises
;;         └─ graph-scope      an item or heading is a node; a table, its attributes; a paragraph or #+begin_note, its
;;            │                note; #+graph:, #+node:, #+edge:, and #+name: take the tables beneath them
;;            └─ smartdiagram  likewise, sans #+node: and #+edge:; what surrounds the list, results too, is prose
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)

(defun org-interpret-join (&rest meanings)
  "Returns MEANINGS as one: under each key, their texts concatenated, their lists appended; a flag, if any sets it.
  (:text \"a\" :tips (1))  (:text \"b\" :tips (2) :rich t)  ⇒  (:text \"ab\" :tips (1 2) :rich t)"
  (let (joined)
    (dolist (meaning meanings joined)
      (cl-loop for (key new) on meaning by #'cddr
               for old = (plist-get joined key)
               when new do (setq joined (plist-put joined key (cond ((null old) new)
                                                                    ((stringp old) (concat old new))
                                                                    ((listp old) (append old new))
                                                                    (t new))))))))

(defun org-interpret-with (meaning &rest changes)
  "Returns MEANING with the KEY VALUE CHANGES in place of its own; MEANING itself is unchanged.
  (:text \"a\" :tips (1)), :text \"\"  ⇒  (:text \"\" :tips (1))"
  (setq meaning (copy-sequence meaning))
  (cl-loop for (key value) on changes by #'cddr do (setq meaning (plist-put meaning key value)))
  meaning)

(defun org--interpreter (name)
  "Returns the function that interpreter NAME is, else an error; e.g., org--tree-interpreter, for tree."
  (let ((interpreter (intern (format "org--%s-interpreter" name))))
    (if (fboundp interpreter) interpreter (error "No `org-definterpreter' defines ‘%s’" name))))

(defun org--interpreter-line (name)
  "Returns interpreter NAME, then the one it inherits, and so on, eldest last; e.g., (smartdiagram graph-scope org-outline)."
  (cl-loop for it = name then (get (org--interpreter it) 'org-inherits) while it collect it))

(defun org-interpreter-clauses (name)
  "Returns who says what each Org construct means to interpreter NAME: a list of (INTERPRETER TYPE…), NAME's own first,
then those it inherits, bar what an heir says for itself.  Look here for a parent's habit that NAME ought not have.
  (org-interpreter-clauses \='tree)  ⇒  ((tree plain-list item t) (org-outline org-data section drawer comment …))"
  (let (seen)
    (cl-loop for it in (org--interpreter-line name)
             for types = (cl-set-difference (get (org--interpreter it) 'org-types) seen :test #'equal)
             do (setq seen (append types seen))
             collect (cons it (cl-remove-if-not (lambda (type) (member type types))
                                                (get (org--interpreter it) 'org-types))))))

(defvar org--interpret-rest nil
  "While `org-interpret' reads a list of siblings, those after the one being read, for `org--interpret-payload'.")

(defun org--interpret-payload (wanted)
  "Returns the next sibling of the element being read, which is then not read on its own; or nil, taking none, unless it
is WANTED: an `org-element' type, or a predicate."
  (let ((next (car org--interpret-rest)))
    (when (and next (if (functionp wanted) (funcall wanted next) (eq (org-element-type next) wanted)))
      (pop org--interpret-rest))))

(defun org-interpret (name data &rest args)
  "Returns the meaning, by interpreter NAME, of DATA: a parsed Org element or object, a string, or a list of those.
ARGS are the keyword arguments NAME takes, as its `org-definterpreter' declares."
  (org--interpret name data (org--interpret-check-args name args)))

(defun org--interpret-check-args (name args)
  "Returns ARGS, a plist, if interpreter NAME, or one it inherits, takes each of its keywords; else it's an error."
  (when args
    (let ((known (cl-loop for it in (org--interpreter-line name) append (get (org--interpreter it) 'org-keywords))))
      (cl-loop for (key) on args by #'cddr
               unless (memq key known) do (error "%s: keyword argument %s not one of %s" name key known))))
  args)

(defun org--interpret-typep (value type)
  "Returns whether VALUE is of TYPE: any that `cl-typep' knows, else (list TYPE), whose elements are all of TYPE, or
(plist KEY TYPE …), which has no other keys, or an `and', `or', or `not' of those.  A nil value is of every type.
  (org--interpret-typep \='((:x \"a\" :y 1)) \='(list (plist :x string :y integer)))  ⇒  t"
  (or (null value)
      (pcase type
        (`(list ,of)     (and (proper-list-p value) (cl-every (lambda (it) (org--interpret-typep it of)) value)))
        (`(plist . ,of)  (and (plistp value) (cl-loop for (key it) on value by #'cddr
                                                      always (and (memq key of) (org--interpret-typep it (plist-get of key))))))
        (`(and . ,types) (cl-every (lambda (it) (org--interpret-typep value it)) types))
        (`(or . ,types)  (cl-some (lambda (it) (org--interpret-typep value it)) types))
        (`(not ,it)      (not (org--interpret-typep value it)))
        (_               (cl-typep value type)))))

(defun org--interpret-check-meaning (name object meaning)
  "Returns MEANING, what interpreter NAME has OBJECT mean, if it's a plist whose keys and values are as NAME, or one it
inherits, says by &returns KEY TYPE …, if any do; else it's an error, naming OBJECT.  A nil value is of every type."
  (let* ((returns (cl-loop for it in (org--interpreter-line name) append (get (org--interpreter it) 'org-returns)))
         (wrong   (lambda (format &rest args)
                    (error "%s: the meaning of %s%s %s%s" name (org--interpret-noun object)
                           (let ((excerpt (org--interpret-excerpt object))) (if (equal excerpt "") "" (concat excerpt ",")))
                           (apply #'format format args)
                           (if returns (format "; %s returns %S" name returns) "")))))
    (unless (and (listp meaning) (cl-evenp (or (proper-list-p meaning) 1)) (cl-loop for (key) on meaning by #'cddr always (keywordp key)))
      (funcall wrong "is %S, yet ought to be a plist, such as (:text \"…\")" meaning))
    (when returns
      (cl-loop for (key value) on meaning by #'cddr
               for type = (cadr (memq key returns))
               do (cond ((not (memq key returns)) (funcall wrong "has an unknown key, %s" key))
                        ((not (org--interpret-typep value type))
                         (funcall wrong "has as its %s %S, which is no %s" key value type)))))
    meaning))

(defun org--interpret-spaced (meaning blank keys)
  "Returns MEANING followed by BLANK spaces, a number or nil, under each of KEYS."
  (if (memq blank '(nil 0)) meaning
    (org-interpret-join meaning (cl-loop for key in keys append (list key (make-string blank ?\s))))))

(defun org--interpret (name data env)
  "Returns the meaning, by interpreter NAME, of DATA, as `org-interpret' does, its keyword arguments the plist ENV.
Org keeps the spaces after an object apart from it.  They are text, so they follow it wherever it, or a sibling, has any."
  (let ((interpreter (org--interpreter name)))
    (cond ((null data) nil)
          ;; Org's parser keeps the whole parse tree in the properties of its every string; no meaning wants that.
          ((stringp data) (org--interpret-check-meaning name data (funcall interpreter (substring-no-properties data) env)))
          ((org-element-type data)
           (let ((meaning (org--interpret-check-meaning name data (funcall interpreter data env))))
             (org--interpret-spaced meaning (org--interpret-blank data) (org--interpret-texts meaning))))
          (t (let ((org--interpret-rest data) meanings keys)
               (while org--interpret-rest
                 (let* ((datum   (pop org--interpret-rest))
                        (meaning (if (stringp datum) (org--interpret name datum env)
                                   (org--interpret-check-meaning name datum (funcall interpreter datum env)))))
                   (push (cons meaning (org--interpret-blank datum)) meanings)
                   (setq keys (cl-union keys (org--interpret-texts meaning)))))
               (apply #'org-interpret-join
                      (cl-loop for (meaning . blank) in (nreverse meanings)
                               collect (org--interpret-spaced meaning blank keys))))))))

(defun org--interpret-blank (datum)
  "Returns how many spaces follow DATUM, if it is an Org object, such as bold; else nil."
  (and (memq (org-element-type datum) org-element-all-objects) (org-element-property :post-blank datum)))

(defun org--interpret-texts (meaning)
  "Returns the keys of MEANING that hold text."
  (cl-loop for (key value) on meaning by #'cddr when (stringp value) collect key))

(defun org-interpret-org (name text &rest args)
  "Returns the meaning, by interpreter NAME, given its keyword ARGS, of TEXT, an Org document: its headings, lists,
paragraphs, and so on.
A paragraph's own text is not parsed further; `org-interpret-raw' gives it, as within maths, say, a_1 is no subscript."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert text)
    (apply #'org-interpret name (org-element-parse-buffer 'element) args)))

(defun org-interpret-raw (element)
  "Returns ELEMENT as typed, in the buffer it was parsed in, such as that of `org-interpret-org'."
  (string-trim (buffer-substring-no-properties (org-element-property :begin element)
                                               (org-element-property :end element))))

(defun org-interpret-item-text (item &optional end)
  "Returns a list ITEM's text as typed, in the buffer it was parsed in: from its bullet to END, by default the end of
its first paragraph; so with its checkbox and its “TERM ::”, if any.  “+ a :: b” gives “ a :: b”."
  (let ((begin (org-element-property :contents-begin item)) (first (car (org-element-contents item))))
    (buffer-substring-no-properties
     (save-excursion (goto-char (org-element-property :begin item))
                     (skip-chars-forward " \t")
                     (+ (point) (length (string-trim-right (org-element-property :bullet item)))))
     (cond (end)
           ((and (eq (org-element-type first) 'paragraph) (eql (org-element-property :begin first) begin))
            (org-element-property :contents-end first))
           (begin)
           (t (org-element-property :end item))))))

(defun org--interpret-payloads (wanted)
  "Returns the next siblings of the element being read, for as long as `org--interpret-payload' takes them as WANTED."
  (cl-loop for element = (org--interpret-payload wanted) while element collect element))

(defun org--interpret-item-split (item until)
  "Returns (TEXT . BODY) for a list ITEM: its own text as typed, and the elements that follow it.
Its text runs up to its first element of type UNTIL, if given; else to the end of the paragraph it opens with, if any."
  (let* ((contents (org-element-contents item))
         (body (cond (until (cl-member until contents :key #'org-element-type))
                     ((and (eq (org-element-type (car contents)) 'paragraph)
                           (eql (org-element-property :begin (car contents)) (org-element-property :contents-begin item)))
                      (cdr contents))
                     (t contents))))
    (cons (org-interpret-item-text item (and until (org-element-property (if body :begin :end) (or (car body) item))))
          body)))

(defconst org--interpret-leaves
  '((code . :value) (verbatim . :value) (example-block . :value) (src-block . :value) (fixed-width . :value)
    (latex-fragment . :value) (latex-environment . :value) (statistics-cookie . :value) (timestamp . :raw-value)
    (entity . :utf-8) (link . :raw-link))
  "The Org types that show a string, rather than hold pieces, each with the property that has it.
Absent are those whose string is not shown, such as a comment, a <<target>>, or an @@html:…@@ meant for one backend.")

(defun org--interpret-kids (object)
  "Returns the pieces OBJECT holds; else, the string it shows, if any, as a list; e.g., (\"ls\") for ~ls~."
  (or (org-element-contents object)
      (when-let* ((key (alist-get (org-element-type object) org--interpret-leaves)) (shown (org-element-property key object)))
        (list shown))))

;; `org-definterpreter' calls these as it expands, so compiling this file, whose own org-outline uses it, needs them.
(eval-and-compile
  (defun org--interpreter-signature (name arglist)
    "Returns (KEYS INHERITS RETURNS) for interpreter NAME's ARGLIST: its &key part, a `cl-defun' arglist; whom it &inherits;
and the plist of types that it &returns.
  (&key (depth 0) &inherits tree &returns :text string)  ⇒  ((&key (depth 0)) tree (:text string))"
    (let (parts)
      (dolist (it arglist)
        (cond ((memq it '(&key &inherits &returns)) (push (list it) parts))
              ((and parts (not (and (symbolp it) (string-prefix-p "&" (symbol-name it))))) (push it (car parts)))
              (t (error "org-definterpreter: %s takes only &key, &inherits, and &returns, as in (&key (depth 0)); not %S" name arglist))))
      (setq parts (mapcar #'reverse parts))
      (let ((inherits (cdr (assq '&inherits parts))) (returns (cdr (assq '&returns parts))))
        (when (cdr inherits) (error "org-definterpreter: %s may inherit but one interpreter, not %S" name inherits))
        (unless (and (cl-evenp (length returns)) (cl-loop for (key) on returns by #'cddr always (keywordp key)))
          (error "org-definterpreter: %s has &returns %S, which are not pairs KEY TYPE, as in &returns :text string" name returns))
        (list (assq '&key parts) (car inherits) returns))))

  (defun org--interpreter-check-types (name clauses)
    "Signals an error if one of interpreter NAME's CLAUSES is about what Org has none of, such as (blod (_) …)."
    (dolist (type (cl-loop for (types) in clauses append (ensure-list types)))
      (unless (or (stringp type) (memq type '(t plain-text results org-data))
                  (memq type org-element-all-elements) (memq type org-element-all-objects))
        (error "org-definterpreter: %s has a clause for ‘%s’, yet Org has no such construct%s" name type
               (cond ((memq type '(:inherits :returns))
                      (format "; write &%s among its arguments" (substring (symbol-name type) 1)))
                     ((memq (intern (format "%s-block" type)) org-element-all-elements) (format "; do you mean %s-block?" type))
                     (t "; see `org-element-all-objects' and `org-element-all-elements'"))))))

  (defun org--interpreter-branches (clause)
    "Returns the `cond' branches that CLAUSE, of an `org-definterpreter', expands to: one for its directives, if any, and
one for its types, if any."
    (pcase-let* ((`(,types (,param . ,more) . ,body) clause)
                 (names (cl-remove-if-not #'stringp (ensure-list types)))
                 (types (if (eq types t) t (cl-remove-if #'stringp (ensure-list types))))
                 (bind  (lambda (value)
                          (let ((bindings (cl-loop for (var value) in `((,param ,value) (,(car more) org--directive))
                                                   when (and var (not (string-prefix-p "_" (symbol-name var))))
                                                   collect (list var value))))
                            (if bindings `((let ,bindings ,@body)) body)))))
      (append (and names `(((member org--directive ',(mapcar #'downcase names))
                            ,@(funcall bind '(org-element-property :value org--object)))))
              (and types `((,(or (eq types t) `(memq org--type ',types)) ,@(funcall bind 'org--object)))))))

  (defun org--interpret-noun (object)
    "Returns what to call OBJECT, a string or a parsed Org element or object; e.g., “an underline”, or “#+due:”."
    (let ((type (symbol-name (org-element-type object))))
      (if (equal type "keyword") (format "#+%s:" (downcase (org-element-property :key object)))
        (format "%s %s" (if (string-match-p "\\`[aeiou]" type) "an" "a") (string-replace "-" " " type)))))

  (defun org--interpret-excerpt (object)
    "Returns how OBJECT, a string or a parsed Org element or object, begins, for an error to show; e.g., “, as in “_so_””."
    (let* ((text (string-trim (or (ignore-errors (substring-no-properties (org-element-interpret-data object))) "")))
           (line (car (split-string text "\n"))))
      (cond ((string-empty-p text) "")
            ((equal line text) (format ", as in “%s”" (truncate-string-to-width line 60 nil nil "…")))
            (t (format ", as in “%s…”" (truncate-string-to-width line 59)))))))

(defun org--interpret-stray (name object)
  "Signals that interpreter NAME has no clause for OBJECT, a parsed Org element or object: with its text, whom NAME
inherits, who have none either, and the clause to write; e.g.,
  github: an underline has no meaning here, as in “_so_”, nor in slack, which it inherits; add a clause (underline (_) …)"
  (let* ((type      (symbol-name (org-element-type object)))
         (directive (and (equal type "keyword") (downcase (org-element-property :key object))))
         (parents   (cdr (org--interpreter-line name))))
    (user-error "%s: %s has no meaning here%s%s; add a clause %s" name
                (org--interpret-noun object) (org--interpret-excerpt object)
                (if parents (format ", nor in %s, which it inherits" (mapconcat #'symbol-name parents " or ")) "")
                (if directive (format "(\"%s\" (args) …)" directive) (format "(%s (_) …)" type)))))

(defmacro org-definterpreter (name arglist docstring &rest clauses)
  "Defines interpreter NAME, whose CLAUSES say what each Org construct means, for `org-interpret' to consult.

ARGLIST is as for `cl-defun', such as () or (&key (depth 0) parent &inherits PARENT &returns :text string), each part
optional.  DOCSTRING says what NAME is for.

+ &key: all CLAUSES see these.  A construct gets what the one about it got, bar what that changes, as by (kids :depth 1);
  else its default.  A keyword that neither NAME nor any interpreter it inherits takes is an error.
+ &inherits PARENT, an interpreter, has it read whatever NAME has no clause for; what neither mentions is for NAME's t,
  else PARENT's, else an error, rather than lost in silence.  `org-interpreter-clauses' lists who, of all those, says what.
+ &returns KEY TYPE … says what a meaning may have, each TYPE as for `cl-typep', or (list TYPE), or (plist KEY TYPE …);
  e.g., &returns :text string :notes (list string).  All else is an error, naming the construct that so means.  Its heirs
  return those too, and any that they declare.  Sans it, a meaning may be any plist.

Each clause is (TYPE (OBJECT) BODY…), or ((TYPE…) (OBJECT) BODY…): BODY gives, as a plist, the meaning of an OBJECT of
that `org-element' TYPE, such as bold; plain-text is a string; results, whatever is beneath a #+RESULTS: line; and t,
any type sans a clause of its own.  A TYPE that is a string is a directive's name, regardless of case: (\"node\" (ARGS)
BODY…) reads #+node: ARGS, and a second parameter is the name, for a clause of several.  Within BODY,

+ (kids) is the joined meaning of what OBJECT holds, read only if asked; or, if it holds no pieces yet shows a string, as
  ~code~, an entity, or a bare link does, of that string, as plain-text.  (kids :KEY VALUE …) reads it with those
  keyword arguments, and any that OBJECT itself got;
+ (interpret DATA :KEY VALUE …) is likewise the meaning of DATA, when that's not all that OBJECT holds;
+ (inherited) is what PARENT means by OBJECT, whose `kids' are still read by NAME;
+ (payload WANTED) takes, and returns, the element right after OBJECT, if of that type, or satisfying that predicate;
  else nil.  What is taken is read no more;
+ (payloads WANTED) is likewise a list of all those right after OBJECT; and,
+ for a list item, (item-text) is its own text, as typed, and (item-body) the elements that follow it, for `interpret'.
  Its text is the paragraph it opens with; or, by (item-text TYPE) and (item-body TYPE), all before its first TYPE.

  (org-definterpreter outline (&key (depth 1) &inherits org-outline)
    \"Reads nested lists as numbered depths, and #+rows: as how many rows its table has.\"
    (plain-list (_) (kids))
    (\"rows\" (title) (list :text (format \"%s: %d \" title (length (org-element-contents (payload 'table))))))
    (paragraph (p) (list :text (org-interpret-raw p)))
    (item (_) (org-interpret-join (list :text (format \"%s \" depth)) (kids :depth (1+ depth)))))

  (org-interpret-org 'outline \"#+rows: Teas\\n| green |\\n+ a\\n  + b\")  ⇒  (:text \"Teas: 1 1 a2 b\")"
  (declare (indent defun) (doc-string 3))
  (org--interpreter-check-types name clauses)
  (pcase-let* ((interpreter (intern (format "org--%s-interpreter" name)))
               (`(,arglist ,parent ,returns) (org--interpreter-signature name arglist))
               (otherwise   (assq t clauses))
               ;; Each is VAR, (VAR DEFAULT SUPPLIED?), or ((:KEY VAR) DEFAULT SUPPLIED?), as for `cl-defun'.
               (keywords    (cl-loop for it in (cdr arglist) for var = (if (consp it) (car it) it)
                                     collect (if (consp var) (car var) (intern (format ":%s" var)))))
               (variables   (cl-loop for it in (cdr arglist) for var = (if (consp it) (car it) it)
                                     collect (if (consp var) (cadr var) var))))
    `(progn
       ;; SELF is the interpreter that inherits this one, if any, and OTHERWISE its t clause.
       (defun ,interpreter (org--object org--env &optional org--self org--otherwise)
         ,docstring
         (let* ((org--self      (or org--self ',name))
                (org--type      (if (org-element-property :results org--object) 'results
                                  (org-element-type org--object)))
                (org--directive (and (eq org--type 'keyword) (downcase (org-element-property :key org--object)))))
           (ignore org--directive)
           (cl-labels ((interpret (data &rest down)
                         (org--interpret org--self data (append (org--interpret-check-args org--self down) org--env)))
                       (kids (&rest down) (apply #'interpret (org--interpret-kids org--object) down))
                       (payload (wanted) (org--interpret-payload wanted))
                       (payloads (wanted) (org--interpret-payloads wanted))
                       (item-text (&optional until) (car (org--interpret-item-split org--object until)))
                       (item-body (&optional until) (cdr (org--interpret-item-split org--object until)))
                       (inherited () ,(if parent `(funcall (org--interpreter ',parent) org--object org--env
                                                           org--self org--otherwise)
                                        '(if org--otherwise (funcall org--otherwise)
                                           (org--interpret-stray org--self org--object)))))
             (ignore #'interpret #'kids #'payload #'payloads #'item-text #'item-body #'inherited)
             (cl-destructuring-bind (,@arglist ,@(and arglist '(&allow-other-keys))) ,(and arglist 'org--env)
               (ignore ,@variables)
               ,@(when otherwise
                   `((unless org--otherwise
                       ;; Within it, `inherited' is the parent's own t.
                       (setq org--otherwise (lambda () (setq org--otherwise nil)
                                              ,@(cdar (org--interpreter-branches otherwise)))))))
               (cond ,@(mapcan #'org--interpreter-branches (remq otherwise clauses))
                     (t (inherited)))))))
       (put ',interpreter 'org-keywords ',keywords)
       (put ',interpreter 'org-inherits ',parent)
       (put ',interpreter 'org-returns ',returns)
       (put ',interpreter 'org-types ',(cl-loop for (types) in clauses append (ensure-list types)))
       ',name)))

;; What every block that reads Org's elements may take for granted.
(org-definterpreter org-outline ()
  "Reads a drawer as what it holds, for it's there to fold; and, as nothing, a comment, the definition of a footnote,
wherever it sits, what C-c C-c put beneath a #+RESULTS: line, and Org's records of time: a CLOCK: line, a CLOSED:,
DEADLINE:, or SCHEDULED: one, and a :LOGBOOK:, which Org's own export likewise leaves out."
  ((org-data section) (_) (kids))
  (drawer (drawer) (unless (string-equal-ignore-case "LOGBOOK" (org-element-property :drawer-name drawer)) (kids)))
  ((comment comment-block footnote-definition results clock planning) (_) nil))

(provide 'org-interpret)
;;; org-interpret.el ends here
