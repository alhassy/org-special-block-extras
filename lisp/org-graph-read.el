;;; org-graph-read.el --- #+begin_graph: its body ⟶ plain data, via org-element  -*- lexical-binding: t; -*-

;; Copyright (c) 2024 Musa Al-hassy

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Part of org-graph-block.el: shared parsing helpers, then reading a graph's body, and its header line,
;; into plain data, so nothing downstream needs a buffer.

;;; Code:

(require 's)
(require 'dash)
(require 'cl-lib)
(require 'org)
(require 'org-defblock)
(require 'org-interpret)
(require 'org-graph-attributes)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Parsing helpers

(defconst org--graph-tag-group-re "\\(:\\(?:[[:alnum:]_@#%-]+:\\)+\\)"
  "`:t₁:t₂:' tags, as Org spells them on a headline ---and, as template names, kebab-case too: `:killed-by:'--- as group 1.")

(defconst org--graph-tags-re (concat "[ \t]+" org--graph-tag-group-re "[ \t]*$")
  "Trailing `:t₁:t₂:' tags, after some text; group 1 is the tags.")

(defun org--graph-parse-row (line)
  "LINE ↦ its trimmed non-empty cells, e.g. \"| shape | box |\" ↦ (\"shape\" \"box\"); nil for separator rows.
A `\\\\' in a value breaks its line, as in an item: \"| label | a \\\\ b |\" ↦ (\"label\" \"a\\nb\")."
  (let ((cols (-remove #'s-blank-str-p (-map #'s-trim (s-split "|" line)))))
    (unless (or (null cols) (s-matches-p "^[-+]+$" (car cols)))
      (cons (car cols) (-map #'org--graph-cell-value (cdr cols))))))

(defun org--graph-cell-value (value)
  "Returns VALUE, a table cell or a property's value, with each `\\\\' breaking its line, as dot's `\\n'; an HTML-like
<label> stays as written.  \"a \\\\ b\"  ↦  \"a\\nb\""
  (if (s-starts-with-p "<" value) value (replace-regexp-in-string "[ \t]*\\\\\\\\[ \t]*" "\\n" value t t)))

(defun org--graph-dot-id (name)
  "Return NAME as a valid dot identifier or value, quoting if necessary.
Already-quoted strings, HTML-like labels <…>, pure identifiers (letters, digits,
underscore) other than dot's keywords, such as graph, and bare numbers are returned as-is.  Everything else is wrapped in
double quotes with any interior double-quotes escaped."
  (cond
   ((and (s-starts-with-p "\"" name) (s-ends-with-p "\"" name) (> (length name) 1)) name)
   ((and (s-starts-with-p "<" name) (s-ends-with-p ">" name)) name)
   ((and (s-matches-p "^[a-zA-Z_][a-zA-Z_0-9]*$" name)
         (not (member (downcase name) '("node" "edge" "graph" "digraph" "subgraph" "strict"))))
    name)
   ((s-matches-p "^-?[0-9]+\\.?[0-9]*$" name) name)
   (t (format "\"%s\"" (s-replace "\"" "\\\"" name)))))

(defun org--graph-dot-port (port)
  "PORT ↦ a record port name, spaces as underscores, e.g. \"mid dle\" ↦ \"mid_dle\".
The same string is then safe both inside a record label's <port> and in an edge's node:port."
  (s-replace " " "_" port))

(defun org--graph-unquote (s)
  "S sans one pair of surrounding double quotes, e.g. \"\\\"Org mode\\\"\" ↦ \"Org mode\"; so both spellings name one node."
  (if (string-match "\\`\"\\(.*\\)\"\\'" s) (match-string 1 s) s))

(defvar org--graph-tips nil
  "While a graph exports as an inline <svg>, a hash table of its tooltips, key ↦ Org text, for tooltips.js to show;
else nil.  Then tooltips are Org, not plain text, and dot sees only their keys; see `org--graph-tip-key'.")

(defun org--graph-tip-key (key value)
  "(KEY, VALUE), an attribute, ↦ its value in dot: a tooltip's VALUE is noted in `org--graph-tips', under a fresh key.
  \"tooltip\", \"Born /1958/\"  ↦  \"osbe-tip-g1\", noting osbe-tip-g1 ↦ \"Born /1958/\"; else VALUE, unchanged."
  (let ((tip (org--graph-unquote value)))
    (if (not (and org--graph-tips (s-ends-with-p "tooltip" key) (not (s-blank-str-p tip))))
        value
      (let ((id (format "osbe-tip-%s" (gensym))))
        (puthash id (substring-no-properties tip) org--graph-tips)
        id))))

(defun org--graph-attr-pairs (rows)
  "ROWS ↦ \"k₁=v₁ k₂=v₂ …\", each value quoted as needed by `org--graph-dot-id'.
A reserved :KEY is never Graphviz's, so one reaching here is an error, rather than dot's own syntax error; e.g., an
arc template's :edge.style, where the template already styles the arc, and so wants plain style."
  (-when-let (reserved (--first (string-prefix-p ":" (format "%s" (car it))) rows))
    (user-error "graph: ‘%s’ is no Graphviz attribute here; a template that a tag applies to an arc styles the arc \
itself, so it wants ‘%s’" (car reserved) (replace-regexp-in-string "\\`:edge\\(?:\\[[^]]*\\]\\)?\\." "" (format "%s" (car reserved)))))
  (s-join " " (--map (format "%s=%s" (car it) (org--graph-dot-id (org--graph-tip-key (car it) (cadr it)))) rows)))

(defun org--graph-attrs->dot (rows)
  "ROWS ↦ \" [ k₁=v₁ … ]\", ready to follow a dot id or keyword; \"\" when ROWS is empty."
  (if rows (format " [ %s ]" (org--graph-attr-pairs rows)) ""))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Reading: a graph's body ⟶ plain data, via `org-element'
;;
;; Org parses the body once; we read its elements into plain data, so nothing after this section needs a buffer:
;;   SCOPE ≈ (:graph-rows :node-rows :edge-rows :attr-rows :table :notes :items :kind)
;;   ITEM  ≈ (:text TEXT :pre SCOPE :children ITEMS :kind KIND :line LINE :todo TEMPLATES)
;; An item's TEXT is its raw first paragraph, bullet aside; its SCOPE, its directives and tables; its ITEMS, its
;; sub-items; its KIND, its sub-list's type: `ordered', `unordered', or `descriptive';
;; its LINE, where it starts in the body, so a click on its node in the rendered image leads back to it; and, for a
;; heading, its TODO keyword's TEMPLATES, as `org--graph-heading' says.  A heading is an item, its subheadings
;; its children; so a section's text and subsections read as a block's body does.

(defun org--graph-stray (el what)
  "Signals that WHAT, at EL's line, is not graph syntax."
  (user-error "graph: line %d: %s is not graph syntax" (line-number-at-pos (org-element-property :begin el)) what))

(defun org--graph-keyword-tags (value)
  "A #+graph:, #+node:, #+edge:, or #+name: keyword's VALUE ↦ its tags, as an :inherit row; else nil.
  \":wife:base:\"  ↦  (\":inherit\" \"wife base\")"
  (when (string-match (concat "\\`[ \t]*" org--graph-tag-group-re "[ \t]*\\'") value)
    (list ":inherit" (s-join " " (s-split ":" (match-string 1 value) t)))))

(defun org--graph-keyword-rows (key value)
  "A #+graph:, #+node:, or #+edge: keyword KEY's VALUE ↦ its rows: its tags, as an :inherit row, and each KEY=VALUE pair,
as Graphviz's own edge [fontsize=10 color=gray] writes them; a value with spaces is \"quoted\".
  \"fontsize=10 color=gray\"            ↦  ((\"fontsize\" \"10\") (\"color\" \"gray\"))
  \":faint: label=\\\"a b\\\" style=dashed\"  ↦  ((\":inherit\" \"faint\") (\"label\" \"a b\") (\"style\" \"dashed\"))
So a line may say what a two-column table below it would; anything else on it is an error."
  (let ((pos 0) rows)
    (while (string-match "[ \t]*\\([^ \t]\\)" value pos)
      (setq pos (match-beginning 1))
      (cond ((eq pos (string-match (concat org--graph-tag-group-re "\\(?:[ \t]\\|\\'\\)") value pos))
             (push (list ":inherit" (s-join " " (s-split ":" (match-string 1 value) t))) rows)
             (setq pos (match-end 1)))
            ((eq pos (string-match "\\([^ \t=:\"]+\\)=\\(?:\"\\(\\(?:[^\"\\\\]\\|\\\\.\\)*\\)\"\\|\\([^ \t]+\\)\\)" value pos))
             (push (list (match-string 1 value)
                         (or (-some->> (match-string 2 value) (replace-regexp-in-string "\\\\\\(.\\)" "\\1"))
                             (match-string 3 value)))
                   rows)
             (setq pos (match-end 0)))
            (t (user-error "graph: ‘#+%s: %s’ holds ‘%s’, which is neither a :tag: nor a KEY=VALUE pair"
                           key (s-trim value) (car (split-string (substring value pos)))))))
    (nreverse rows)))

(defun org--graph-add-template (templates name rows &optional check)
  "(TEMPLATES, NAME, ROWS) ↦ (template . ID), having appended ROWS to template ID in TEMPLATES; from a `#+name: NAME'.
  \"wife :base:\"           ↦  (template . \"wife\"), template wife now inheriting template base
  \"red color=red :base:\"  ↦  (template . \"red\"), its rows color=red, then base's; as a table below would say
With CHECK, for a graph's own template, see `org--graph-check-template'."
  (-let* (((_ id rest) (s-match "\\`[ \t]*\\([^ \t]*\\)\\(.*\\)\\'" name))
          (pairs (org--graph-keyword-rows 'name rest)))
    (when check (org--graph-check-template id (append (--remove (equal (car it) ":inherit") pairs) rows)))
    (puthash id (append (gethash id templates) pairs rows) templates)
    (cons 'template id)))

(defconst org--graph-name-pairs-re "^\\([ \t]*\\)#\\+name:\\([ \t]+[^ \t\n]+[^\n]*?[^ \t\n=:\"]=[^\n]*\\)$"
  "A #+name: line holding KEY=VALUE pairs, a template on one line: group 1, its indentation; 2, all after the colon.")

(defun org--graph-unaffiliate-names (raw)
  "RAW with each #+name: line of KEY=VALUE pairs as a #+template: line, which Org affiliates with nothing; so several
such lines in a row are several templates, rather than Org's names of one element.  Lines stay put, so an item's
line, which a node's click leads back to, is unchanged.
  \"#+name: red color=red\\n#+name: blue color=blue\"  ↦  \"#+template: red color=red\\n#+template: blue color=blue\""
  (let ((case-fold-search t))
    (replace-regexp-in-string org--graph-name-pairs-re "\\1#+template:\\2" raw t)))

(defun org--graph-table-lines (table)
  "A TABLE element, in the current buffer, ↦ its rows' lines, trimmed; hlines included, e.g. (\"| a | b |\" \"|---|\")."
  (--filter (s-starts-with-p "|" it)
            (-map #'s-trim (s-lines (buffer-substring-no-properties (org-element-property :post-affiliated table)
                                                                    (org-element-property :end table))))))

(defun org--graph-attribute-key-p (key)
  "Returns whether KEY names a Graphviz attribute, as `org-graph-attributes' lists them: ATTR itself, or :edge.ATTR or
:edge[TARGET].ATTR, for an arc.  \"shape\" and \":edge[b].style\" do; \":edge.colour\" and \":id\" do not."
  (let ((attr (if (string-match "\\`:edge\\(?:\\[.+?\\]\\)?\\.\\(.+\\)\\'" key) (match-string 1 key) key)))
    (--any? (equal (plist-get it :name) attr) org-graph-attributes)))

(defun org--graph-check-template (id rows)
  "Signals a user error when a graph's own template ID is spelt `@X', which aligns nodes instead, or its ROWS set a key
that names no Graphviz attribute, as `org--graph-attribute-key-p' says; e.g. | :inherit | base |, since a template
inherits by tags, `#+name: wife :base:'.  The buffer's #+name: tables, Babel's data among them, go unchecked."
  (when (s-starts-with-p "@" id)
    (user-error "graph: `#+name: %s' cannot name a template, since `:%s:' aligns nodes" id id))
  (-when-let (row (--first (not (org--graph-attribute-key-p (car it))) rows))
    (user-error "graph: template `%s' sets `%s', which is no Graphviz attribute; to inherit template T, write \
`#+name: %s :T:'" id (car row) id)))

(defun org--graph-attribute-table-p (lines)
  "Returns whether a table's LINES are | key | value | rows: two cells apiece, each key an attribute, as
`org--graph-attribute-key-p' says.  Any other table is a record: one column, or three; an hline; or an unknown key,
such as | left | right |, or a misspelt | :edge.colour | red |.  So a record whose first cell names an attribute writes
it =label=."
  (--all? (let ((cells (cdr (s-split "|" it))))
            (when (s-blank-str-p (car (last cells))) (setq cells (butlast cells)))
            (and (= (length cells) 2) (org--graph-attribute-key-p (s-trim (car cells)))))
          lines))

(defun org--graph-table-rows (table)
  "A TABLE element, in the current buffer, ↦ its rows as `org--graph-parse-row' reads them, sans hlines."
  (-keep #'org--graph-parse-row (org--graph-table-lines table)))

(defun org--graph-bare-table-p (element)
  "Returns whether ELEMENT is a table sans a #+name: or #+RESULTS: of its own, so that a directive above may claim it."
  (and (eq (org-element-type element) 'table)
       (not (or (org-element-property :name element) (org-element-property :results element)))))

(org-definterpreter graph-scope ()
  "Reads the elements beneath an item, or a graph's own, as the parts of a SCOPE, given :templates that #+name: adds to;
and given :any-key, when keys need not be Graphviz's.  What is :within an item or heading is given that.

A bare table belongs to the directive right above it, as do those right after it: #+graph:, #+node:, #+edge:, or
#+name: ---Org's own affiliated keyword---; else, it holds the item's own | key | value | rows, or, when it holds
anything else, it is a record, drawn as written: its lines are the :table; see `org--graph-attribute-table-p'.
A #+graph:, #+node:, or #+edge: line may hold rows itself, KEY=VALUE pairs; see `org--graph-keyword-rows'."
  (:inherits org-outline)
  (("graph" "node" "edge") (args name)
   (let ((rows (org--graph-keyword-rows name args)) table)
     (while (setq table (payload #'org--graph-bare-table-p))
       (setq table (org--graph-table-rows table))
       (-when-let (row (and (not (given :any-key)) (--first (not (org--graph-attribute-key-p (car it))) table)))
         (user-error "graph: a #+%s: table sets `%s', which is no Graphviz attribute; a template applies by \
its tag, `#+%s: :T:'" name (car row) name))
       (setq rows (append rows table)))
     (list (intern (format ":%s-rows" name)) rows)))
  (("name" "template") (args)
   (org--graph-read-template args (cl-loop for it = (payload #'org--graph-bare-table-p) while it collect it)
                             (given :templates)))
  (table (table)
    (let ((lines (org--graph-table-lines table)))
      (cond ((org-element-property :name table)
             (org--graph-read-template (org-element-property :name table)
                                       (cons table (cl-loop for it = (payload #'org--graph-bare-table-p)
                                                            while it collect it))
                                       (given :templates)))
            ((org--graph-attribute-table-p lines) (list :attr-rows (org--graph-table-rows table)))
            (t (list :table lines)))))
  (headline (heading)
    (unless (org--graph-skipped-heading-p heading)
      (-let [(section . subheadings) (org--graph-heading-parts heading)]
        (let ((scope (org--graph-scope (interpret (append section subheadings) :within heading))))
          (list :items (list (org--graph-heading heading scope (given :any-key))))))))
  (plain-list (list) (org-interpret-join (list :kinds (list (org-element-property :type list))) (kids)))
  ;; Its text runs from its bullet to its first paragraph's end, any description term included.
  (item (item)
    (let* ((contents (org-element-contents item))
           (first    (car contents))
           (text?    (and (eq (org-element-type first) 'paragraph)
                          (eql (org-element-property :begin first) (org-element-property :contents-begin item))))
           (scope    (org--graph-scope (interpret (if text? (cdr contents) contents) :within item))))
      (list :items (list (list :text (org-interpret-item-text item)
                               :pre scope :children (plist-get scope :items) :kind (plist-get scope :kind)
                               :line (line-number-at-pos (org-element-property :begin item)))))))
  ;; Prose past an item's first paragraph ---its text--- is a note, as a #+begin_note block's body is.
  (paragraph (paragraph)
    (let ((text (buffer-substring-no-properties (org-element-property :contents-begin paragraph)
                                                (org-element-property :contents-end paragraph))))
      (list :notes (list (list :edge nil :text text)))))
  (special-block (block)
    (if (equal "note" (downcase (org-element-property :type block))) (list :notes (list (org--graph-read-note block)))
      (org--graph-stray block (format "#+begin_%s" (downcase (org-element-property :type block))))))
  (t (element)
    (org--graph-stray element (if (eq (org-element-type element) 'keyword)
                                  (format "#+%s:" (downcase (org-element-property :key element)))
                                (format "a %s" (s-replace "-" " " (symbol-name (org-element-type element))))))))

(defun org--graph-read-template (name tables templates)
  "Adds to TEMPLATES the one a `#+name: NAME' line declares, with the rows of the TABLES beneath it; returns nil."
  (-let [(_ . id) (org--graph-add-template templates name nil t)]
    (dolist (table tables)
      (let ((rows (org--graph-table-rows table)))
        (org--graph-check-template id rows)
        (puthash id (append (gethash id templates) rows) templates)))))

;; Reading a section: its subheadings are items.

(defun org--graph-scope (parts)
  "Returns the SCOPE whose PARTS `org--graph-scope-interpreter' read; its :kind is that of its first list."
  (org-interpret-with parts :kind (car (plist-get parts :kinds))))

(defun org--graph-skipped-heading-p (headline)
  "Returns whether HEADLINE is no node, as Org exports it not: commented, archived, or tagged by one of
`org-export-exclude-tags', such as :noexport:."
  (or (org-element-property :commentedp headline)
      (org-element-property :archivedp headline)
      (--any? (member it (if (boundp 'org-export-exclude-tags) org-export-exclude-tags '("noexport")))
              (org-element-property :tags headline))))

(defun org--graph-attribute-name (key)
  "Returns the Graphviz attribute KEY names, regardless of case, as `org-graph-attributes' spells it; else nil.
  \"SHAPE\"  ↦  \"shape\";  \"url\"  ↦  \"URL\";  \"CATEGORY\"  ↦  nil"
  (-some--> (--first (eq t (compare-strings (plist-get it :name) nil nil key nil nil t)) org-graph-attributes)
    (plist-get it :name)))

(defun org--graph-ordered-p (drawer)
  "Returns whether a property DRAWER sets ORDERED, Org's own property for children taken in order."
  (--any? (and (eq t (compare-strings (org-element-property :key it) nil nil "ORDERED" nil nil t))
               (not (member (org-element-property :value it) '("" "nil"))))
          (and drawer (org-element-contents drawer))))

(defun org--graph-drawer-scope (drawer scope &optional any-key)
  "Returns SCOPE, an item's, with its heading's property DRAWER's rows before the scope's own; each key read regardless
of case, as Org reads properties:
  :SHAPE: box            ↦  | shape | box |, in :attr-rows
  :EDGE.COLOR: red       ↦  | :edge.color | red |, the arc into the node; :EDGE[T].COLOR:, its arc to T
  :NODE.SHAPE: oval      ↦  #+node: | shape | oval |, for its whole subtree; :GRAPH.KEY: likewise, #+graph:
Org's own properties, such as CATEGORY and ORDERED, are skipped, bar any naming a Graphviz attribute, such as STYLE;
any other key is a user error, or, given ANY-KEY, skipped.  The target T keeps its case, as `org-element' does."
  (let ((case-fold-search t) attr node graph)
    (dolist (property (and drawer (org-element-contents drawer)))
      (let* ((key   (org-element-property :key property))
             (value (org--graph-cell-value (org-element-property :value property)))
             (check (lambda (name)
                      (or (org--graph-attribute-name name)
                          (unless any-key
                            (user-error "graph: line %d: property `:%s:' names no Graphviz attribute"
                                        (line-number-at-pos (org-element-property :begin property)) key))))))
        (cond ((string-match "\\`\\(node\\|graph\\)\\.\\(.+\\)\\'" key)
               (-when-let (name (funcall check (match-string 2 key)))
                 (if (equal "node" (downcase (match-string 1 key))) (push (list name value) node)
                   (push (list name value) graph))))
              ((string-match "\\`edge\\(\\[.+?\\]\\)?\\.\\(.+\\)\\'" key)
               (let ((target (or (match-string 1 key) "")))
                 (-when-let (name (funcall check (match-string 2 key)))
                   (push (list (format ":edge%s.%s" target name) value) attr))))
              ((org--graph-attribute-name key) (push (list (org--graph-attribute-name key) value) attr))
              ((member (upcase key) (append org-special-properties org-default-properties)))
              (t (funcall check key)))))
    (dolist (it `((:attr-rows . ,attr) (:node-rows . ,node) (:graph-rows . ,graph)) scope)
      (setq scope (plist-put scope (car it) (append (nreverse (cdr it)) (plist-get scope (car it))))))))

(defun org--graph-heading-drawer (headline)
  "Returns HEADLINE's property drawer element; else nil."
  (let ((section (car (org-element-contents headline))))
    (and (eq (org-element-type section) 'section)
         (--first (eq (org-element-type it) 'property-drawer) (org-element-contents section)))))

(defun org--graph-heading-parts (headline)
  "Returns (BODY . SUBHEADINGS), each a list of the elements beneath HEADLINE, bar its property drawer."
  (-let [(sections subheadings) (--separate (eq (org-element-type it) 'section) (org-element-contents headline))]
    (cons (--remove (eq (org-element-type it) 'property-drawer) (-mapcat #'org-element-contents sections))
          subheadings)))

(defun org--graph-heading (headline scope &optional any-key)
  "Returns the ITEM a HEADLINE element reads as, as a list item does: its title and tags are the item's text; its
property drawer, its rows, by `org--graph-drawer-scope', ANY-KEY allowed or not; its body, its SCOPE; its subheadings, and any
list in its body, its children, in the order written, which ORDERED makes one rank, as an ordered list does.
A TODO keyword K applies the template k, else `checked' when K is a done keyword, else `unchecked', as a checkbox does.
Only the heading's own tags count, not those it inherits.
  \"** TODO calls :: B :red:\"  ↦  (:text \"calls :: B :red:\" :todo (\"todo\" \"unchecked\") …)"
  (let ((drawer  (org--graph-heading-drawer headline))
        (tags    (org-element-property :tags headline))
        (keyword (org-element-property :todo-keyword headline)))
    (when (and (not any-key) (--any? (string-match-p "\\`graph\\(_\\|\\'\\)" it) tags))
      (user-error "graph: line %d: a :graph: section cannot hold another; a :container: tag draws a box"
                  (line-number-at-pos (org-element-property :begin headline))))
    (setq scope (org--graph-drawer-scope drawer scope any-key))
    (list :text (concat (org-element-property :raw-value headline) (if tags (format " :%s:" (s-join ":" tags)) ""))
          :todo (when keyword (list (downcase (substring-no-properties keyword))
                                    (if (eq 'done (org-element-property :todo-type headline)) "checked" "unchecked")))
          :pre scope :children (plist-get scope :items)
          :kind (if (org--graph-ordered-p drawer) 'ordered (plist-get scope :kind))
          :line (line-number-at-pos (org-element-property :begin headline)))))

(defun org--graph-read-note (block)
  "A #+begin_note BLOCK ↦ (:edge EDGE? :text TEXT): its raw body, a tooltip for whatever its scope describes; or, with
`#+begin_note :edge', for the arc into it.
  \"#+begin_note :edge\\nBy /name/.\\n#+end_note\"  ↦  (:edge t :text \"By /name/.\")"
  (let ((header (org--read-header (org-element-property :parameters block))))
    (unless (member header '(nil (:edge)))
      (user-error "graph: `#+begin_note %s' takes no arguments but :edge" (org-element-property :parameters block)))
    (list :edge (and header t)
          :text (-some--> (org-element-property :contents-begin block)
                  (buffer-substring-no-properties it (org-element-property :contents-end block))))))

(defun org--graph-read (raw &optional interpreter &rest env)
  "A graph's RAW body ↦ its top-level SCOPE, plus :name-tables, its #+name: templates wherever they sit, and :radio,
its <<<radio targets>>> as `org--graph-radio' holds them.
  \"#+node:\\n| shape | box |\\n+ A\"  ↦  (:name-tables #s(…) :node-rows ((\"shape\" \"box\")) :items ((:text \"A\" …)) …)
INTERPRETER, by default graph-scope, reads it, given ENV; one that inherits it may read more, as smartdiagram does.
Org parses RAW in a buffer of its own, so the elements' positions are those of RAW."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert (org--graph-unaffiliate-names raw))
    (let ((tree (org-element-parse-buffer))
          (templates (make-hash-table :test #'equal)))
      (org-update-radio-target-regexp)
      (append (list :name-tables templates
                    :radio (when org-target-link-regexp
                             (cons org-target-link-regexp
                                   (org-element-map tree 'radio-target (lambda (o) (org-element-property :value o))))))
              (org--graph-scope (org-interpret (or interpreter 'graph-scope) tree
                                               (cl-list* :templates templates env)))))))

(defconst org--graph-header-keys '(:file :wrap :notes :unflatten :unknown-tags :theme :C-c_C-c
                                         :contents-occur-as-link-description :exports :results)
  "Header keywords the `graph' block consumes itself, or Babel habits such as :exports, rather than handing to Graphviz.")

(defconst org--graph-directions '(("down" . "TB") ("up" . "BT") ("right" . "LR") ("left" . "RL"))
  "The values of `:direction', and the rankdir each means: which way the arcs flow.")

(defun org--graph-header-rows (kwdargs)
  "Returns the (:graph-rows :node-rows :edge-rows) KWDARGS, from the #+begin_graph line, set; keys in
`org--graph-header-keys' are skipped.  `:direction right' sets rankdir=LR, and so on, as `org--graph-directions' says;
the header has no `:rankdir', since `:direction' reads better, and #+graph: rankdir=LR remains for Graphviz's spelling.

  (:direction right :node.shape box :edge.color \"#f00\")
  ⇒ (:graph-rows ((\"rankdir\" \"LR\")) :node-rows ((\"shape\" \"box\")) :edge-rows ((\"color\" \"#f00\")))"
  (let (graph node edge)
    (pcase-dolist (`(,key ,val) (-partition 2 kwdargs))
      (unless (memq key org--graph-header-keys)
        (let ((key (substring (symbol-name key) 1)) (val (format "%s" val)))
          (cond ((equal key "direction")
                 (push (list "rankdir" (or (cdr (assoc val org--graph-directions))
                                           (user-error "graph: `:direction %s' should be one of %s" val
                                                       (s-join ", " (mapcar #'car org--graph-directions)))))
                       graph))
                ((equal key "rankdir")
                 (user-error "graph: the header sets the direction by `:direction %s'; else, #+graph: rankdir=%s"
                             (s-join "|" (mapcar #'car org--graph-directions)) val))
                ((s-starts-with-p "node." key) (push (list (substring key 5) val) node))
                ((s-starts-with-p "edge." key) (push (list (substring key 5) val) edge))
                (t (push (list key val) graph))))))
    (list :graph-rows (nreverse graph) :node-rows (nreverse node) :edge-rows (nreverse edge))))

(defun org--graph-expand-macros (raw)
  "RAW with each {{{NAME(ARGS)}}} ↦ its expansion by this buffer's #+macro: lines; e.g. {{{gold}}} ↦ \"#f9e2af\".
Textually, so that they expand in table cells and #+name: lines too."
  (if (not (s-contains-p "{{{" raw))
      raw
    (require 'org-macro)
    (org-macro-initialize-templates)
    (let ((templates org-macro-templates))
      (replace-regexp-in-string
       "{{{\\([[:alpha:]][-[:alnum:]_]*\\)\\(?:(\\([^\0]*?\\))\\)?}}}"
       (lambda (macro)
         (let ((key (downcase (match-string 1 macro))) (args (match-string 2 macro)))
           ;; Expanding matches regexps of its own; the replacement needs ours.
           (save-match-data
             (or (org-macro-expand (list 'macro (list :key key :args (and args (org-macro-extract-arguments args))))
                                   templates)
                 (user-error "graph: {{{%s}}} names no #+macro:" key)))))
       raw t t))))

(provide 'org-graph-read)
;;; org-graph-read.el ends here
