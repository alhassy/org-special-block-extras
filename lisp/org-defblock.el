;;; org-defblock.el --- Declare special blocks, links, and tags in the style of defun  -*- lexical-binding: t; -*-

;; Copyright (c) 2021 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((s "1.13.1") (dash "2.18.1") (emacs "28.2") (org "9.8") (lf "26.10.1") (seq "2.0"))
;; Keywords: org, blocks, convenience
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

;; The `org-defblock' macro, and its kin `org-defblock-only' and `org-undefblock'.  The machinery
;; they stand on lives in modules of its own:
;;
;;   `org-special-block-parse'  the `org-special-block' struct, read from the buffer
;;   `org-block-switches'       :folded, :when, :let, …, which every block understands
;;   `org-block-export'         each block replaced by its handler's result; LaTeX & HTML heads
;;   `org-defblock-tag'         a section tagged :NAME: exports as a NAME block
;;   `org-block-fontify'        how blocks look in Org buffers
;;   `org-deflink', `org-deftag' the link and tag each block also makes
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

;;;; Imports

(require 's)
(require 'dash)
(require 'subr-x)
(require 'cl-lib)
(require 'cus-edit)
(require 'org)
(require 'seq)
(require 'lf)
(require 'org-special-block-indirect-edit)
(require 'org-special-block-split)
(require 'org-special-block-insert-arg)
(require 'org-deftag)
(require 'org-deflink)
(require 'org-block-header-args)
(require 'org-special-block-parse)
(require 'org-block-switches)
(require 'org-block-export)
(require 'org-interpret)
(require 'org-defblock-tag)
(require 'org-block-fontify)
(require 'org-block-nav)
(require 'org-ctrl-c-ctrl-c-for-special-block)

;;;; org-defblock-links-and-tags

(eval-and-compile ;; `org-defblock' reads this as it expands.
(defcustom org-defblock-links-and-tags t
  "Whether each `org-defblock' also makes a link, a tag, and a keyword of the same name.

With the default t, (org-defblock note …) gives four ways to use it:

  #+begin_note \"Heads up\"           ;; the block
  Mind the gap.
  #+end_note

  [[note:Heads up][Mind the gap.]]   ;; the link

  * Mind the gap.  :note_Heads_up:   ;; the tag, on a section

  #+note: \"Heads up\"                ;; the keyword, on the one element beneath
  Mind the gap.

A block's own `:link', `:tag', and `:keyword' options override this; e.g., (org-defblock note
(&optional title :tag nil) …).  Since blocks read this when they are defined, set
it before loading `org-special-block-extras', whose own blocks are defined then.

The costs are slight: per block, one function and one link type or export hook;
and each export scans once for each tag, walking the headings only when the tag
appears.  The real concern is namespacing: every block claims the link type
NAME:, the tag :NAME:, and the keyword #+NAME:.  By way of example, the built-in color blocks claim
:red:, :blue:, … ; so, with this on, a section you have tagged :red: for your
own reasons exports in red.  Set this to nil to make blocks only, then make
links with `org-deflink' and tags with `org-deftag' just where wanted."
  :type 'boolean
  :group 'org-special-block-extras))

(eval-and-compile ;; `org-defblock' checks a block's &context against these as it expands.
(defconst org--block-context-keys '(:backend :contents :raw-contents :meaning :args :link? :anchor)
  "What a block's body may ask for, after &context in its arglist; see `org-defblock'."))

(eval-and-compile ;; `org-defblock' calls these as it expands.
(defun org--defblock-parse-args (args)
  "The `cl-defun'-style ARGS ↦ their parts: (:main (NAME DEFAULT) :keys ((KEY DEFAULT) …) :other-keys BOOL …).

  (&optional (title \"Details\") &key color &allow-other-keys :tag nil &context backend)
    ↦  (:main (title \"Details\") :keys ((color nil)) :other-keys t :context (backend) :options (:tag nil))
  ()  ↦  (:main nil :keys nil :other-keys nil :context nil :options nil)

A block takes at most one positional argument ---its main argument--- so `&optional' binds at most one
variable, and nothing may precede `&optional' or `&key'.  Options such as `:tag t' may appear anywhere
---argument names are never keywords.  As with `cl-defun', unknown keywords are refused unless
`&allow-other-keys' is written.  What follows &context, the body asks for; see `org--block-context-keys'."
  (let (options names)
    (while args
      (if (keywordp (car args)) (setq options (append options (list (pop args) (pop args))))
        (push (pop args) names)))
    (setq names (nreverse names))
    (let* ((context  (memq '&context names))
           ;; ((NAME DEFAULT POSITIONAL?) …), as for tags; a block's one positional argument is its main argument.
           (parsed   (org--deftag-parse-args (remq '&allow-other-keys (butlast names (length context)))))
           (main     (--filter (nth 2 it) parsed)))
      (when (cdr main)
        (error "‘org-defblock’: a block takes at most one &optional (main) argument, but saw %S" (mapcar #'car main)))
      (list :main       (-take 2 (car main))
            :keys       (--map (-take 2 it) (--remove (nth 2 it) parsed))
            :other-keys (and (memq '&allow-other-keys names) t)
            :context    (cdr context)
            :options    options))))

(defun org--defblock-option (options option)
  "(OPTIONS, OPTION) ↦ OPTIONS' value for OPTION: as given; else t for :block, else `org-defblock-links-and-tags'.
  (:tag nil), :tag  ↦  nil      (), :block  ↦  t"
  (cond ((plist-member options option) (plist-get options option))
        ((eq option :block) t)
        (t org-defblock-links-and-tags)))

(defun org--defblock-link-form (name docstring link)
  "(NAME, DOCSTRING, LINK option) ↦ the `org-deflink' form whose NAME: links render as NAME blocks.
  [[NAME:LABEL][DESCRIPTION]]  ≈  #+begin_NAME LABEL ⋯ DESCRIPTION ⋯ #+end_NAME
LINK is t, or a display vector such as [:face …]; see `org-defblock'."
  `(org-deflink ,name (label &optional description backend)
                ,(format "%s\n\nAs a link, [[%s:LABEL][DESCRIPTION]] ≈ #+begin_%s LABEL ⋯ DESCRIPTION ⋯ #+end_%s."
                         (or docstring "") name name name)
                ,(vconcat `[:help-echo (format "%s:%s\n\n%s" ',name label ,(or docstring ""))]
                          (and (vectorp link) link))
                (org--defblock-link-text
                 (,(intern (format "org--%s-block" name)) backend (or description label) label
                  :contents-occur-as-link-description (if description t 'bare))
                 backend)))

(defun org--defblock-link-text (rendering backend)
  "Returns a block's RENDERING along BACKEND as its link shows it: sans the @@ of export snippets; or, if it holds Org
between the pieces it exports, as a solution's does by `org-parse', exported, since no one reads a link's output again."
  (if (string-match-p "^[ \t]*#\\+end_export" rendering)
      (string-trim (org--export-nested (format "#+begin_export %s\n%s\n#+end_export" backend rendering) backend))
    (string-replace "@@" "" rendering)))

(defun org--defblock-tag-form (name spec subsections)
  "(NAME, SPEC, SUBSECTIONS) ↦ the `org-deftag' form whose sections tagged :NAME: export as NAME blocks around their text.
SPEC is the parsed arglist, see `org--defblock-parse-args'; and `org--defblock-section-to-block', SUBSECTIONS.
A tag whose SUBSECTIONS are `contents' runs before every other tag, lest those rewrite its subheadings first; e.g., a
graph node tagged :details:."
  `(prog1 (org-deftag ,name ()
                      ,(format "Export each section tagged :%s: as a %s block around its text; see `org-defblock'." name name)
                      (org--defblock-section-to-block ',name o-heading o-drawer o-tag-args o-properties
                                                      ',(or (car (plist-get spec :main)) 'main-arg)
                                                      ',(org--block-declared-keywords spec)
                                                      o-backend ',subsections ,(plist-get spec :other-keys)))
     ,@(when (eq subsections 'contents)
         `((remove-hook 'org-export-before-parsing-functions #',(intern (format "org--%s-tag" name)))
           (add-hook 'org-export-before-parsing-functions #',(intern (format "org--%s-tag" name)) -60))))))

;;;; What a handler's body calls: org-export, org-parse

(defun org--export-wrap (backend x)
  "(BACKEND, X) ↦ X within an export block for BACKEND; a result opening in Org opens sans an empty export block.
So, say, a named block's #+name: and #+caption: label what it begins with."
  ;; A result that opens in Org, as by `org-parse', does so sans an empty export block, which would be a stray
  ;; blank line; likewise one closing in Org with a block's #+end_ line; e.g., Org's own quote, handed back by
  ;; `org-builtin-block', is just as Org would have it.
  (let* ((wrapped (format "#+begin_export %s\n%s\n#+end_export" backend x))
         (empty-open (format "#+begin_export %s\n\n#+end_export\n" backend))
         (empty-close (format "\n#+begin_export %s\n\n#+end_export" backend)))
    (when (string-prefix-p empty-open wrapped) (setq wrapped (substring wrapped (length empty-open))))
    ;; Closing, only after a block's #+end_ line: after a paragraph, the empty export block
    ;; is what keeps the text following our block from joining that paragraph.
    (when (and (string-suffix-p empty-close wrapped)
               (string-match-p "^[ \t]*#\\+end_[^ \t\n]+[ \t]*\\'"
                               (substring wrapped 0 (- (length wrapped) (length empty-close)))))
      (setq wrapped (substring wrapped 0 (- (length wrapped) (length empty-close)))))
    (if (eq backend 'latex) (org--latex-hug-braces wrapped) wrapped)))

(defun org--latex-hug-braces (wrapped)
  "WRAPPED LaTeX ↦ itself, its Org text within braces hugging them, as LaTeX reads each newline as a space.
  \\blockcquote{key}{%⏎ This…⏎\\ifhmode\\unskip\\fi} is \\blockcquote{key}{This…}; issue #27."
  (--> wrapped
       ;; We add % after { to suppress the newline that opens the contents …
       (replace-regexp-in-string "\\(^\\|[^\\]\\){\n#\\+end_export\n"
                                 "\\1{%\n#+end_export\n" it t)
       ;; … and \unskip before } to drop the space of the newline that closes them;
       ;; only amid text, as in vertical mode \unskip would eat the space after a list.
       (replace-regexp-in-string "\n#\\+begin_export latex\n}"
                                 "\n#+begin_export latex\n\\ifhmode\\unskip\\fi}"
                                 it t t)))

(defun org--export-escape (backend x)
  "(BACKEND, X) ↦ Org text X, escaping the export block for BACKEND that `org--export-wrap' puts it in."
  (format "\n#+end_export\n%s\n#+begin_export %s\n" x backend))

(defconst org--export-block-re "^[ \t]*#\\+begin_export[ \t]+\\(\\S-+\\)[ \t]*\n\\(\\(?:.*\n\\)*?\\)[ \t]*#\\+end_export"
  "An export block, as `org--export-wrap' writes one: its backend, then its text.")

(defconst org--section-link-re "\\`\\(?:[*#]\\|id:\\)"
  "A link to a section: [[*Heading]], [[#custom-id]], or [[id:ID]].")

(defconst org--link-scheme-re "\\`\\(?:[[:alpha:]][[:alnum:]+.-]*:\\|[/~]\\|\\.\\.?/\\)"
  "A link's URI scheme, such as https: or id:, or the start of a file's path, such as ./; a link sans either, such as
[[target]], is internal.")

(defun org--section-link-title (link)
  "Returns the section LINK names, sans its prefix; e.g., “Folds” for *Folds, #folds, or id:folds."
  (save-match-data (replace-regexp-in-string org--section-link-re "" link)))

(defvar org--inline-targets t
  "Within a block's handler, the <<targets>> of the arguments it has exported inline, by `org-inline', newest first;
the block emits them into the document, before itself, so a [[target]] elsewhere reaches them.  Elsewhere, t: no block
is there to emit them, so they stay put.  See `org--internal-links'.")

(defun org--replace-outside-literals (regexp replace text)
  "Returns TEXT with each match of REGEXP replaced by what REPLACE, called with its match data, returns; yet Org shows
=verbatim=, ~code~, “: ” lines, and src, example, and export blocks as typed, so matches therein stay."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search t)
          ;; Whichever starts first wins, as in Org: [[x][=y=]] is a link, and =[[x]]= is verbatim.
          (literal (concat org-verbatim-re "\\|^[ \t]*#\\+begin_\\(?6:src\\|example\\|export\\)\\_>\\|^[ \t]*:\\(?: .*\\)?$")))
      (while (let* ((start (point))
                    (it    (and (re-search-forward regexp nil t) (match-data)))
                    (verb  (and (goto-char start) (re-search-forward literal nil t) (match-data))))
               (cond ((and it (or (not verb) (<= (car it) (car verb))))
                      (set-match-data it)
                      (let ((new (save-match-data (funcall replace))))
                        (goto-char (match-beginning 0))
                        (delete-region (match-beginning 0) (match-end 0))
                        (insert new)
                        t))
                     (verb
                      (set-match-data verb)
                      (if-let ((block (match-string 6)))
                          (re-search-forward (concat "^[ \t]*#\\+end_" block) nil 'move)
                        ;; Not past the character after the closing marker, which may open the next =verbatim=.
                        (goto-char (or (match-end 2) (match-end 0))))))))
      (buffer-string))))

(defun org--internal-links (text backend)
  "Returns TEXT whose internal links ---[[*Heading][words]], [[#custom-id]], [[id:ID]], [[target]]--- are BACKEND's
export snippets, which `org--resolve-section-links' points at their destination once the outer export lands; for
HTML, e.g., @@html:<a href=\"osbe-link:*Heading\">@@words@@html:</a>@@.  Within a block's handler, its <<targets>>
go to `org--inline-targets'.  A nested export knows none of the document, so would drop such links, and orphan such
targets."
  (let ((html? (org-export-derived-backend-p backend 'html)) (latex? (org-export-derived-backend-p backend 'latex)))
    (if (not (and (or html? latex?) (or (string-search "[[" text) (string-search "<<" text)))) text
      (let ((linked (org--replace-outside-literals
                     org-link-bracket-re
                     (lambda ()
                       (let ((match (match-string 0)) (link (match-string 1)) (desc (match-string 2)))
                         ;; A link sans scheme, such as [[target]], is internal; else, only id:.
                         (if (and (string-match-p org--link-scheme-re link)
                                  (not (string-prefix-p "id:" link)))
                             match
                           (format (if html? "@@html:<a href=\"osbe-link:%s\">@@%s@@html:</a>@@"
                                     "@@latex:\\hyperref[osbe-link:%s]{@@%s@@latex:}@@")
                                   link (or desc (org--section-link-title link))))))
                     text)))
        (if (eq org--inline-targets t) linked
          (org--replace-outside-literals (concat org-target-regexp "[ \t]*")
                                         (lambda () (push (match-string 1) org--inline-targets) "")
                                         linked))))))

(defun org--footnotes-inlined (text)
  "Returns Org TEXT whose each [fn:NAME] holds its definition in the current buffer, [fn:NAME:DEFINITION], as TEXT, being
exported on its own, lacks it; one that TEXT itself defines, or that nothing does, is left be."
  (if (not (string-match-p "\\[fn:[^]:[:space:]]+\\]" text)) text
    (replace-regexp-in-string
     "\\[fn:\\([^]:[:space:]]+\\)\\]"
     (lambda (reference)
       (let ((name (substring reference 4 -1)))
         (if-let* (((not (string-match-p (format "^%s\\|%s" (regexp-quote reference) (regexp-quote (format "[fn:%s:" name))) text)))
                   (definition (save-match-data (nth 3 (org-footnote-get-definition name)))))
             (format "[fn:%s:%s]" name (replace-regexp-in-string "\n[ \t\n]*\n" "\n" (string-trim definition)))
           reference)))
     text t t)))

(defun org--export-nested (text backend)
  "Returns the body-only export of Org TEXT along BACKEND, within an export already under way.
The nested export keeps the outer one's glossary, which `org--docs-prepare' would otherwise reset; and its internal
links, by `org--internal-links'.  A derived BACKEND, such as a blog's, may need what only the outer export has, such as
its :input-file, which a string's export lacks; should it fail so, its base backend, html or latex, renders TEXT."
  (let ((org-export-before-parsing-functions (remq 'org--docs-prepare org-export-before-parsing-functions))
        (base (org--base-backend backend))
        (text (org--footnotes-inlined text))
        (bare '(:with-toc nil))) ; Else Markdown opens TEXT, even a phrase, with a “# Table of Contents”.
    (if (eq base backend)
        (org-export-string-as (org--internal-links text backend) backend t bare)
      (condition-case nil
          (org-export-string-as (org--internal-links text backend) backend t bare)
        (error (org-export-string-as (org--internal-links text base) base t bare))))))

(defun org--export-inline (text backend)
  "Returns Org TEXT exported along BACKEND as a phrase, sans the paragraph Org wraps it in; e.g., for HTML,
“red:x & *y*” becomes “<span style=\"color:red;\">x</span> &amp; <b>y</b>”, and for LaTeX, “50% off” becomes
“50\\% off”.  A block's title, or any argument that it shows as prose, is so exported; text of mere words is left be,
as is a non-string, such as a number of columns.  Words may be punctuated, as “Step 1: Setup; then “go”…” is, sans an
export: a colon starts a link only when a word follows it at once."
  (if (or (not (stringp text))
          (string-match-p "\\`\\(?:[[:alnum:][:space:],.!?'\"“”‘’()…;—–-]\\|:\\(?:[[:space:]]\\|\\'\\)\\)*\\'" text))
      text
    (let ((exported (string-trim (org--export-nested text backend))))
      (if (string-match "\\`<p>[ \t\n]*\\(\\(?:.\\|\n\\)*?\\)[ \t\n]*</p>\\'" exported)
          (match-string 1 exported)
        exported))))

(defun org--block-refuse-unknown-keys (name handler-args known)
  "(NAME, HANDLER-ARGS, KNOWN) ↦ nil when each key of the plist HANDLER-ARGS is KNOWN; else an error naming the rest."
  (-when-let (unknown (cl-loop for key in handler-args by #'cddr
                               unless (memq key (cons :contents-occur-as-link-description known))
                               collect key))
    (error "‘%s’ block: unknown header argument%s %s; it takes %s" name
           (if (cdr unknown) "s" "") (mapconcat #'symbol-name unknown " ")
           (if known (mapconcat #'symbol-name known " ") "no header arguments"))))

;;;; The docstring C-h f shows

(defun org--docstring-example (example backend)
  "(EXAMPLE, BACKEND) ↦ the Org text EXAMPLE, indented, beside what it exports to along BACKEND, else HTML."
  (cl-flet ((indent (text) (s-join "\n" (--map (if (s-blank-p it) it (concat "    " it)) (s-lines text)))))
    (format "For example,\n\n%s\n\n%s-exports to\n\n%s"
            (indent example)
            (pcase (or backend 'html) ('html "HTML") ('latex "LaTeX") (other other))
            (indent (org-export-string example (or backend 'html))))))

(defun org--defblock-lisp-docs (name)
  "Returns the section that closes the docstring of every NAME block: how to give it an argument, or a switch, once
for many blocks, as a src block's header arguments are given; e.g., #+property: header-args:NAME :folded t."
  (let ((rows `(("every file" ,(format "(setq org-babel-default-header-args:%s \\='((:folded . t)))" name))
                ("this file" ,(format "#+property: header-args:%s :folded t" name))
                ("a heading's section" ,(format ":header-args:%s: :folded t   ;; in its drawer" name))
                ("one block" "#+header: :folded t   ;; the line above it"))))
    (concat "\nSETTING ARGUMENTS ONCE\n\n"
            "  C-c C-v C-j within the block inserts an argument, or a switch, showing what each does and the shapes\n"
            "  its value takes.  To give one to many blocks at once, set it as a src block's header arguments are\n"
            (format "  set; the nearer wins.  By way of example, to fold every %s block:\n\n" name)
            (mapconcat (-lambda ((where how)) (format "    %-22s %s" where how)) rows "\n")
            "\n\n  See `org-block-switches' for the switches every block understands, such as :folded.")))

(defun org--defblock-documentation (name)
  "NAME ↦ the docstring C-h f shows for `org--NAME-block': the user's, its examples exported, then `org--defblock-lisp-docs'.
A closing “(fn ARGS)” line is the signature C-h f shows, but only while it closes the docstring; so it stays last.
The docstring is read raw, since C-h f substitutes its escapes itself; done twice, they would be mangled."
  (let ((user-docs (org--replace-examples-in-string
                    (or (documentation-property (intern (format "org--%s-block" name)) 'variable-documentation t) "")
                    #'org--docstring-example))
        usage)
    (when (string-match "\n*\\((fn .*)\\)[ \t\n]*\\'" user-docs)
      (setq usage (match-string 1 user-docs)
            user-docs (substring user-docs 0 (match-beginning 0))))
    (format "%s%s%s%s" user-docs (if (s-ends-with? "\n" user-docs) "" "\n") (org--defblock-lisp-docs name)
            (if usage (concat "\n\n" usage) ""))))

;;;; org-defblock

(cl-defmacro org-defblock
    (name kwds &optional docstring &rest body)
  "Declare a new special block, and link, in the style of `defun'.

To remove support for a block NAME, simply use `org-undefblock'.

A full featured example is at the end of this documentation string.

This is an anaphoric macro that provides export support for
special blocks *and* links named NAME. Just as an Org-mode
src-block consumes as main argument the language for the src
block, our special blocks too consume a MAIN-ARG; it may be a
symbol or a cons-list consisting of a symbolic name (with which
to refer to the main argument in the definition of the block)
followed by a default value, then, optionally, any information
for a one-time setup of the associated link type.

The main arg may be a sequence of symbols separated by spaces,
and a few punctuation with the exception of comma ‘,’ since it is
a special Lisp operator. In doubt, enclose the main arg in
quotes.

Then, just as Org-mode src blocks consume key-value pairs, our
special blocks consume a number of keyword arguments.

Together, the main and keyword arguments form KWDS, written as a
`cl-defun' arglist; by way of example,

   (&optional (title \"Details\") &key (color \"green\") style)

declares main argument TITLE, defaulting to \"Details\", and
keyword arguments COLOR and STYLE.  As with `cl-defun', a header
line's unknown keywords are an export-time error unless KWDS writes
`&allow-other-keys'; so, () takes no arguments at all.

KWDS may also carry options, which are not arguments:
+ `:block nil' declines block support: #+begin_NAME is left to Org, yet the
  link and tag still work, through `org--NAME-block'.
+ `:link nil' declines the link type NAME:; `:link t' makes it; and `:link
  [:face … :display …]' makes it with that `org-deflink' display, which sees
  the link's arglist (label &optional description backend); e.g.,
  [:face \='(:foreground \"red\")] shows such links in red.
+ `:tag nil' declines the tag: otherwise a section tagged :NAME: exports as a
  NAME block around its text; the tag's underscore-separated items form the
  main argument, and the section's properties supply keyword arguments by
  name ---every property bar Org's own, when the block allows other keys.
  E.g., \"* Stuck? :details_Hint:\" folds its text away under the
  title Hint.  See `org--defblock-section-to-block'.
  A block cannot hold a heading, so `:tag [:subsections MODE]' says what becomes
  of a tagged section's subsections: `ignore' leaves them outside the block, as
  `:tag t' does; `error' refuses a section that has any; `recurse' wraps
  each subsection's text in a block of its own; and `contents' hands the
  whole subtree to the block as its contents, as a graph's nodes.
  The link and tag default to `org-defblock-links-and-tags'; for just one of
  them, see `org-deflink' and `org-deftag'.
+ `:keyword nil' declines the keyword form: otherwise #+NAME: ARGS, atop one
  element ---a paragraph, a list, a table, a src block, another block---
  exports as a NAME block around it, as #+begin_NAME ARGS would.  A blank
  line, or a heading, beneath it leaves it a plain keyword; save amid the keywords
  that open a file, where it is a NAME block around the whole file: see
  `org--file-blocks-read'.  #+NAME: t is #+NAME:, and #+NAME: nil is as though
  unwritten.  The keyword form defaults to
  `org-defblock-links-and-tags' too; `graph' declines it, since its own
  contents use #+graph: lines.  See `org--rewrite-block-keywords'.
+ `:edit-indirect-mode MODE' makes C-c \=' edit the block in MODE.
+ `:latex-head (ITEM …)' is what a LaTeX document using the block, or its link, needs in its preamble, added once:
  a package name, or any preamble line; e.g., unquoted,
      :latex-head (\"tcolorbox\" \"\\\\newtcolorbox{aside}{colback=gray!5}\")
  Name a package, \"tcolorbox\", rather than write \"\\\\usepackage{tcolorbox}\": a name is left be when the document
  loads it already, options and all; a line, only when the document has that very line.  See `org--load-latex-head'.
+ `:html-head (ITEM …)' is what an HTML page using the block needs in its <head>, added once: a string of HTML, a
  symbol whose value is one, or `mathjax' for Org's own MathJax setup; e.g., unquoted,
      :html-head (mathjax my-html-head \"<style>.aside {color: gray}</style>\")
  A symbol shares one head among many blocks, as `org--tooltip-html-head' serves every tooltip.  See
  `org--load-html-head'.
+ `:fontify [:begin STRING :end STRING :face FACE]' says how the block looks in Org buffers;
  e.g., [:begin \"Proof.\" :end \"⏹\" :face \='italic] shows “#+begin_proof” as “Proof.”,
  “#+end_proof” as “⏹”, and the contents in italics too.  Moreover, :keywords \='((REGEXP GROUP FACE) …) shows
  each REGEXP match in the contents in FACE; e.g., the `math' block's “blue:<<Fold>>” shows as a tag, in blue.
  And :language \"latex\" shows the contents as a #+begin_src latex block's.  Each part is optional; see
  `org--fontify-blocks'.
+ `:hover STRING' is prose that eldoc shows, on hovering the block's #+begin_ line, beneath its docstring's
  first line; e.g., a tip too long for that line.  See `org--special-block-eldoc'.
+ `:manual URL' is where the block is documented, which eldoc offers as “See the manual”; a URL of #ANCHOR is
  that section of `org-special-block-extras-manual'; e.g., :manual \"#math\".
+ `:example STRING' is Org text that eldoc shows, fontified as Org shows it, beneath the `:hover' prose: a
  representative use of the block, its #-comments explaining each feature.  A long one reads best set apart, by
  `org-defblock-attribute', after the block's definition.  See `org--hover-example'.
+ `:arguments ((KEY GIST VALUE …) …)' says, of each keyword KEY, what it does, GIST, and the shapes of its value
  that C-c C-v C-j offers, each a string as written on the #+begin_ line, or (STRING GIST); e.g., unquoted,
      :arguments ((:numbered \"Numbers the lines\" (\"t\" \"each line\") (\"once\" \"as one equation\")))
  See `org-special-block-insert-arg'.

Any option may be set afresh, after the fact, by `org-defblock-attribute'; e.g., to point a block of ours at our
own notes, (org-defblock-attribute graph :manual \"https://example.com/my-graph-notes\").

After that is an optional DOCSTRING, a familar feature of DEFUN.
The docstring is displayed as part of the tooltip for the
produced link type.

Finally, the BODY is a (sequence of) Lisp forms ---no progn
needed--- that sees KWDS' arguments, and whatever else it asks for
after &context in KWDS:

   (org-defblock shout (&optional (title \"Hey\") &context backend contents)
     (format (if (eq backend \='html) \"<b>%s</b>: %s\" \"%s: %s\") title (upcase contents)))

On offer, as `org--block-context-keys' lists them:
+ backend      ⇒ the current export backend; e.g., html, or latex.
+ contents     ⇒ the block's contents, Org-parsed; i.e., Org-markup is
                 acknowledged ---or the description clause of a link.
+ raw-contents ⇒ the contents unparsed, for the rare body that wants them.
+ meaning      ⇒ the contents as this block's own `org-definterpreter', of the
                 same name, reads them; for a block that reinterprets Org.
+ args         ⇒ the plist of every keyword argument the block was given.
+ link?        ⇒ whether we are rendering a link's description, not a block; `bare', when the link has none.
+ anchor       ⇒ the block's #+name:, else nil.

This is dependency injection, by keyword: every block is offered the
whole record, and takes only what it names.  Hence BODY sees no name
it did not ask for, so nothing of ours captures a variable of its own;
e.g., a main argument named `contents' is just that.  An item we offer
in due time is invisible to the blocks that do not ask for it; and an
item not on offer, such as a misspelt contnets, is an error at once.
An item may be bound under another name, ((:ITEM VAR)), as when KWDS
already uses ITEM's name; an item named both ways is an error:

   (org-defblock quip (&optional contents &context ((:contents text)))
     (format \"%s, said of %s\" contents text))  ;; #+begin_quip Ha! ⇒ “Ha!, said of …”

See “Keyword Parameters” in Practical Common Lisp, a gentle tour of
such renaming: https://gigamonkeys.com/book/functions.html

Finally, this macro exposes three functions:
+ ORG-EXPORT: Wrap the argument in an export block for the current backend.
+ ORG-PARSE: This should ONLY be called within an ORG-EXPORT call,
             to escape text to Org, and out of the export block.
+ ORG-INLINE: Export an argument shown as prose, such as a title, inline;
              so a title's red:x, $\\alpha$, and *markup* render as the
              contents' do.  See `org--export-inline'.

⇄ We use “@@html:⋯:@@” when altering CONTENTS, but otherwise use raw HTML *around* CONTENTS.
⇄ For example: (format \"<div>%s</div>\" (s-replace \"#+columnbreak:\" \"@@html:<hr>@@\" contents))

----------------------------------------------------------------------

The relationship between links and special blocks:

  [ [type:label][description]]
≈
   #+begin_type label
    description
   #+end_type

----------------------------------------------------------------------

Example declaration, with all possible features shown:

   ;; We can use variable values when defining new blocks
   (setq angry-red '(:foreground \"red\" :weight bold))

   (org-defblock remark
     (&optional (editor \"Editor Remark\") &key (color \"red\") (signoff \"\")
      :link [:face angry-red] &context backend contents)
     \"Top level (HTML & LaTeX) editorial remarks; in Emacs they're angry red.\"
     (format (if (equal backend 'html)
               \"<strong style=\\\"color: %s;\\\">⟦%s:  %s%s⟧</strong>\"
               \"{\\color{%s}\\bfseries %s:  %s%s}\")
             color editor contents signoff))

   ;; Personalised defaults, without changing the definition, as Babel's for a src block of language remark;
   ;; or, per section, :header-args:remark: :editor \"Jasim Jameson\" in a heading's drawer.
   (setq org-babel-default-header-args:remark \='((:editor . \"Jasim Jameson\") (:signoff . \"( Aim for success! )\")))

Three example uses:

    ;; ⟨0⟩ As a special blocks with arguments given.
    #+begin_remark Bobbert Barakallah :signoff \"Thank-you for pointing this out!\" :color green
    I was trying to explain that ${\large (n × (n + 1) \over 2}$ is always an integer.
    #+end_remark

    ;; ⟨1⟩ As a terse link, using default values for the args.
    ;;     Notice that Org-mode formatting is recoqgnised even in links.
    [ [remark:Jasim Jameson][Why are you taking about \"$\\mathsf{even}$\" here?]]

    ;; ⟨2⟩ So terse that no editor name is provided.
    [ [remark:][Please improve your transition sentences.]]

    ;; ⟨★⟩ Unlike 0, examples 1 and 2 will have the default SIGNOFF
    ;; catenated as well as the default red color."
  (declare (indent defun))

  (when (vectorp docstring)
    (error "‘org-defblock %s’: the link display vector now goes among the options, as `:link %S'" name docstring))
  (unless (stringp docstring) (setq body (cons docstring body) docstring nil))
  (let* ((spec    (org--defblock-parse-args kwds))
         ;; The options configure the macro; they are not block arguments.
         (options (plist-get spec :options))
         (handler (intern (format "org--%s-block" name)))
         ;; The block is on unless declined via `:block nil'; the link and tag follow
         ;; `org-defblock-links-and-tags' unless the block says otherwise; e.g., `:tag nil'.
         (block?  (org--defblock-option options :block))
         (link    (org--defblock-option options :link)) ;; nil, t, or a display vector
         (tag?    (org--defblock-option options :tag))  ;; nil, t, or [:subsections MODE]
         (keyword? (and block? (org--defblock-option options :keyword) t))
         (fontify (plist-get options :fontify)))
    `(progn
       ;; NOTE: We register the support at run-time and not earlier at macro-expansion time,
       ;; so that the global variable `org--supported-blocks' can be captured by any `let' clauses
       ;; that are around this `org-defblock' call.
       ,@(when block? `((add-to-list 'org--supported-blocks ',name)))
       ;; Overriding one of Org's own blocks is fair game, yet worth a word.
       ,@(when (and block? (memq (intern (format "%s-block" name)) org--builtin-block-types))
           `((message "org-defblock: %s overrides Org's own #+begin_%s; a handler may hand some back by `org-builtin-block'"
                      ',name ',name)))
       ;; It reads KWDS afresh, heeding only the arguments.
       (org-defblock-only ,name ,kwds ,docstring ,@body)
       ;; ⇨ Its definition, whereby `org-defblock-alias' makes another name do as this one does.
       (put ',handler 'org-defblock-definition '(,kwds ,docstring ,@body))
       ;; ⇨ The LaTeX packages it needs, loaded for it when unloaded; a redefinition sans :latex-head needs none.
       (put ',handler 'org-latex-head ',(plist-get options :latex-head))
       ;; ⇨ Likewise, the HTML its pages need in their <head>.
       (put ',handler 'org-html-head ',(plist-get options :html-head))
       ;; ⇨ What eldoc says of it beyond its docstring: more prose, and where its manual is.
       (put ',handler 'org-hover ,(plist-get options :hover))
       (put ',handler 'org-manual ,(plist-get options :manual))
       (put ',handler 'org-example ,(plist-get options :example))
       ;; ⇨ What C-c C-v C-j says of each keyword, and the shapes of value it offers.
       (put ',handler 'org-arguments ',(plist-get options :arguments))
       ;; ⇨ Whether #+NAME: args, atop one element, is a NAME block around it; see `org--rewrite-block-keywords'.
       (put ',handler 'org-defblock-keyword ,keyword?)
       ;; ⇨ The link type support, unless declined via `:link nil'
       ,@(when link (list (org--defblock-link-form name docstring link)))
       ;; ⇨ Auto-generate C-c ' handler when :edit-indirect-mode is specified.
       (org-defblock-setup-indirect-edit ,name ,(plist-get options :edit-indirect-mode))
       ;; ⇨ How the block looks in Org buffers; a redefinition sans :fontify forgets any earlier look.
       (setf (alist-get ,(downcase (format "%s" name)) org--block-fontifications nil 'remove #'equal)
             ,(when fontify `(list ,@(append fontify nil))))
       ;; ⇨ The tag, unless declined via `:tag nil': a section tagged :NAME: exports as a NAME block around its text.
       ,@(when tag? (list (org--defblock-tag-form name spec (org--defblock-tag-subsections name tag?)))))))

(defmacro org-defblock-alias (alias name)
  "Make ALIAS a block, link, and tag that do just as those of NAME, an `org-defblock', do; e.g., as LaTeX and HTML
have their own words for one thing:
  (org-defblock-alias tooltip margin)  ⇒  #+begin_tooltip ≡ #+begin_margin, and [[tooltip:x][…]] ≡ [[margin:x][…]]"
  (declare (indent defun))
  `(pcase-let ((`(,kwds ,docstring . ,body)
                (or (get ',(intern (format "org--%s-block" name)) 'org-defblock-definition)
                    (error "‘org-defblock-alias %s’: %s is no org-defblock" ',alias ',name))))
     (eval `(org-defblock ,',alias ,kwds ,(format "%s\n\nAn alias of `org--%s-block'." (or docstring "") ',name) ,@body) t)))

(defun org--defblock-set-option (kwds key value)
  "Returns the `org-defblock' arglist KWDS with its option KEY set to VALUE, a form; e.g., for KWDS
(&optional title :manual \"#a\"), KEY :manual and VALUE \"#b\", it is (:manual \"#b\" &optional title)."
  (let (rest)
    (while kwds
      (if (eq (car kwds) key) (setq kwds (cddr kwds))
        (push (pop kwds) rest)
        ;; An option's value may be a keyword, or KEY itself, which is no option.
        (when (keywordp (car rest)) (push (pop kwds) rest))))
    (append (list key value) (nreverse rest))))

(defmacro org-defblock-attribute (name key value)
  "Sets the option KEY of the `org-defblock' NAME to VALUE, a form, as though its definition had said so; e.g.,
  (org-defblock-attribute details :hover \"Click the title to unfold it.\")
Any option serves: :manual, :latex-head, :link, :tag, and so on.  It redefines NAME, so a later call sees the earlier;
whence long values, such as an `:example', are set apart from the definition they would otherwise swamp."
  (declare (indent defun))
  `(pcase-let ((`(,kwds ,docstring . ,body)
                (or (get ',(intern (format "org--%s-block" name)) 'org-defblock-definition)
                    (error "‘org-defblock-attribute %s’: %s is no org-defblock" ',name ',name))))
     (eval `(org-defblock ,',name ,(org--defblock-set-option kwds ,key ',value) ,docstring ,@body) t)))

(cl-defmacro org-defblock-only (name args &optional docstring &rest body)
  "Generate a Lisp `org--NAME-block' export function from a `org-defblock' definition.

★ Like `org-defblock' but only supports blocks, not links. ★

- NAME         [Symbol]: The name of the block type.
- DOCSTRING    [Nullable String]: Documentation of the block.
- ARGS: A `cl-defun'-style arglist, such as (&optional (title \"Details\") &key (color \"green\") style);
        see `org--defblock-parse-args'.
- BODY: Code to be executed just before export.
  ⇒ Sees just what ARGS asks for after &context; e.g., &context backend raw-contents.  See `org-defblock'.

Features:
+ Defaults for main and keyword args, as a src block's header-args; see `org--block-header-args'.
  Default values can be set long after the associated handler is created.
+ Optional `contents-occur-as-link-description' flag for minimal output (used in links).
+ Automatic wrapping in export blocks (`org-export', `org-parse')."
  (declare (indent defun))
  ;; Account for possibly omitted docstring
  (cond
   ;; Mimicking (cl-defun f () "hi") then (f) ⇒ "hi"
   ((null body) (setq body (list docstring)) (setq docstring ""))
   ;; Mimicking (cl-defun f () 'x 'y) then (f) ⇒ 'y
   ((not (stringp docstring)) (setq body (cons docstring body)) (setq docstring "")))
  (let* ((spec (org--defblock-parse-args args))
         (context (plist-get spec :context))
         (defun-name (intern (format "org--%s-block" name)))
         (main-arg-name (or (car (plist-get spec :main)) 'main-arg))
         (main-arg-default-value (cadr (plist-get spec :main)))
         (keyword-names (org--block-declared-keywords spec)))
    (-when-let (clash (-intersection (org--injected-vars name context org--block-context-keys)
                                     (cons main-arg-name keyword-names)))
      (error "‘org-defblock %s’: %s is both an argument and in &context; rename the latter, as ((:%s VAR))"
             name (car clash) (car clash)))
    `(prog1
         (cl-defun ,defun-name
             ;; Names of our own, which BODY cannot capture; it sees just what its &context asks for.
             (org--backend      ;; Symbol
              org--raw-contents ;; String
              &optional ,main-arg-name
              &rest  org--handler-args
              ;; No defaults here: an omitted keyword must arrive as nil, so the body below can
              ;; prefer any `org-babel-default-header-args:NAME' value over the declared default.
              &key ,@keyword-names ((:contents-occur-as-link-description org--link?) nil)
              ;; Always allowed here: we refuse unknown keywords ourselves, below, naming only the user's own.
              &allow-other-keys)
           ;; Assertions are expanded here, once: the handler runs interpreted, which would re-expand them on every call.
           ,(macroexpand-all `(lf-assert ',name             t
                                         org--backend      (and it (symbolp it))
                                         org--raw-contents (stringp it)))

           ,@(unless (plist-get spec :other-keys)
               `((org--block-refuse-unknown-keys ',name org--handler-args
                                                 ',(--map (intern (format ":%s" it)) (cons main-arg-name keyword-names)))))

           ;; A blank main argument may be given by its own name, as #+begin_satz :name N is #+begin_satz N
           ;; (issue #47); else it is the block's header-args default, else its declared default.
           (when (or (null ,main-arg-name) (equal ,main-arg-name ""))
             (setq ,main-arg-name
                   (or
                    (plist-get org--handler-args ,(intern (format ":%s" main-arg-name)))
                    (org--header-arg-of ',name ,(intern (format ":%s" main-arg-name)))
                    ,main-arg-default-value)))

           ;; Use any headers for this block type, if no local value is passed
           ,@(cl-loop for (key default-value) in (plist-get spec :keys)
                      collect `(when (or (null ,key) (equal ,key ""))
                                 (setq ,key (or (org--header-arg-of ',name ,(intern (format ":%s" key)))
                                                ,default-value))))

           ;; Lexical, since BODY is spliced right here; `cl-letf' would clobber any global `org-export'.
           (cl-flet ((org-export (x) "Wrap X in an export block for the current backend; see `org--export-wrap'."
                       (if org--link? x (org--export-wrap org--backend x)))
                     (org-parse (x) "This should ONLY be called within an ORG-EXPORT call."
                       (if org--link? x (org--export-escape org--backend x)))
                     (org-inline (x) "Returns Org X exported inline along the current backend; see `org--export-inline'."
                       (org--export-inline x (or org-export-current-backend org--backend))))
             ;; The body must yield a string: otherwise, e.g. the nil of a stray `when',
             ;; would silently export as the text “nil”.
             (let* ((org--inline-targets nil)
                    (result (cl-destructuring-bind (&key ,@context &allow-other-keys)
                               (list :backend org--backend :raw-contents org--raw-contents
                                     ;; Only when asked for, as reading them may be an error.
                                     ,@(when (--any (memq (car (-flatten it)) '(meaning :meaning)) context)
                                         `(:meaning (org-interpret-org ',name org--raw-contents)))
                                     :contents (org-parse org--raw-contents) :args org--handler-args
                                     :link? org--link? :anchor org--handler-anchor)
                             ,@body)))
               ,(macroexpand-all `(lf-assert ',name  t
                                             result (stringp it)))
               ;; The targets of its arguments, such as a title's <<target>>, join the document just before it.
               (when (and org--inline-targets (not org--link?))
                 (setq result (concat (org-parse (mapconcat (lambda (target) (format "<<%s>>" target))
                                                            (reverse org--inline-targets) ""))
                                      result)))
               (org--block-note-heads ',defun-name org--backend result)
               (org-export result))))
       ;; The user's docstring, verbatim, for anything that wants it; e.g., custom special blocks
       ;; such as the one used to make the docs for this package.
       (put ',defun-name 'variable-documentation ,docstring)
       ;; The main and keyword arguments, since the handler's own arglist hides them; see `org-block-signature'.
       (put ',defun-name 'org-defblock-args '(:main ,(plist-get spec :main) :keys ,(plist-get spec :keys)))
       ;; Now that the defun is created, its docstring is made richer.
       (put ',defun-name 'function-documentation (org--defblock-documentation ',name)))))

(cl-defun org-export-string (string &optional (backend 'html))
  "Export Org STRING along BACKEND, with `org-special-block-extras' enabled."
  (with-temp-buffer
    (insert "\n") ;; Without the newline, we lose any initial string.
    (insert string)
    (let ((org-inhibit-startup t))
      (org-mode)
      (org-special-block-extras-mode)
      (org-export-as backend nil nil :body-only nil))))


(defun org--replace-examples-in-string (string fun)
  "Replace each #+begin_example…#+end_example block in STRING
with a call to (FUN ⟨matched text⟩)."
  (let ((case-fold-search t)) ; org keywords are case-insensitive
    (replace-regexp-in-string
     "^#\\+begin_example\\([^\n]*\\)\n\\(\\(?:.\\|\n\\)*?\\)\n#\\+end_example\\b"
     (lambda (example)
       (let* ((hdr        (match-string 1 example))
              (body       (match-string 2 example))
              (backend         (save-match-data
                                 (and (string-match "\\(?:^\\|[ \t]\\):exporting-to\\s-+\\(\\S-+\\)" hdr)
                                      (intern (downcase (match-string 1 hdr)))))))
         (save-match-data (s-replace "\\" "\\\\" (funcall fun body backend)))))
     string)))

;;;; org-undefblock

(cl-defmacro org-undefblock (name &rest _)
  "Remove `org-special-block-extras' support for NAME special blocks.

For example, if you have

    (org-defblock shout (&context contents) (upcase contents))

Then, LaTeX export of

    #+begin_shout
    hello, world
    #+end_shout

results in

    HELLO, WORLD

To remove this support, simply add an “un” after the “-”
in the “org-defblock” declaration:

    (org-undefblock shout () (upcase contents))

Now, the original Org source exports to LaTeX as

    \\begin{shout}
    hello, world
    \\end{shout}

As such, “shout” now exports with the default Org behaviour
for special blocks.

Note: Link support is also removed, so that \"[[shout: hello, world]]\"
no longer LaTeX-exports to “HELLO, WORLD” but instead exports to
\"\\\\url{shout: hello, world}\".
"
  (declare (indent defun))
  `(progn (fmakunbound ',(intern (format "org--%s-block" name)))
          (setq org--supported-blocks (cl-remove ',name org--supported-blocks))
          (setf (alist-get ,(downcase (format "%s" name)) org--block-fontifications nil 'remove #'equal) nil)
          (fmakunbound  ',(intern (format "org--%s-link" name)))
          (remove-hook 'org-export-before-parsing-functions #',(intern (format "org--%s-tag" name)))
          (fmakunbound ',(intern (format "org--%s-tag" name)))
          (-when-let (link-params (org-link-set-parameters ,(format "%s" name)))
            (--each '(:export :face :follow :display :keymap :help-echo)
              (setf (plist-get link-params it) nil)))
          (message ,(format "“%s” is no longer recognised by ‘org-special-block-extras’." name))))

;; This is our 𝒳, “remark”.
;; As a link, it should be shown angry-red;
;; it takes two arguments: “color” and “signoff”
;; with default values being "red" and "".
(org-defblock rremark
              (&optional (editor "Editor Remark") &key (color "red") (signoff "") &allow-other-keys
               :latex-head ("xcolor") :manual "#tooltip" :link [:face '(:foreground "red" :weight bold)]
               &context backend contents)
                                        ; :please-preserve-new-lines
              "An editor's remark, in bold red ---angry red in Emacs too--- for HTML and LaTeX alike.

  #+begin_rremark
  Cite the source of this claim.
  #+end_rremark

A fuller example: a remark signed by its editor, in maroon, shown only in HTML, by the :backend switch.

  #+begin_rremark Jasim :color maroon :signoff \" ---Aim for success!\" :backend html
  Cite the source of this claim.
  #+end_rremark

ARGUMENTS

  EDITOR     Who remarks; “Editor Remark” by default.
  :color     The remark's color; red by default.
  :signoff   A closing word, after the remark.

  Our own defaults, `org-babel-default-header-args:rremark', name the editor and the signoff; as do yours, by
  setting it.  For a remark that proposes a replacement, see `org--remark-block'."
              (format (if (equal backend 'html)
                          "<strong style=\"color: %s;\">⟦%s: %s%s⟧</strong>"
                        "{\\color{%s}\\bfseries %s:  %s%s}")
                      color editor contents signoff))

;; What C-c C-v C-j offers of each argument; see `org-special-block-insert-arg'.
(org-defblock-attribute rremark :arguments
  ((:editor "Who remarks" ("Jasim" "a name of your own"))
   (:color "The remark's color" ("red" "the default") ("maroon") ("blue"))
   (:signoff "A closing word, after the remark" ("\" ---Aim for success!\"" "a signature of your own"))))

(org-defblock-attribute rremark :example "
# Bold red, in HTML and LaTeX alike; org-babel-default-header-args:rremark sets its defaults.
#+begin_rremark
Cite the source of this claim.
#+end_rremark")

;; I don't want to change the definition, but I'd like to have the following as personalised defaults for the
;; “rremark” block, as Babel's are for a src block; links, which have no header line, take them too.
(defvar org-babel-default-header-args:rremark '((:editor . "Jasim Jameson") (:signoff . "( Aim for success! )"))
  "The rremark block's defaults, as `org-babel-default-header-args:LANG' are a src block's.")

;;;; blockcall

(cl-defmacro org--blockcall (blk &optional main-arg &rest keyword-args-then-contents)
  "An anaologue to `funcall` but for blocks.

Usage: (org--blockcall blk-name main-arg even-many:key-values raw-contents)

One should rarely use this directly; instead use
`org-thread-blockcall'.
"
  `(concat "#+end_export\n" (,(intern (format "org--%s-block" blk))
                             org--backend ;; The enclosing handler's own, which no binding in its body can shadow
                             ,@(last keyword-args-then-contents) ;; contents
                             ,main-arg
                             ,@(-drop-last 1 keyword-args-then-contents)) "\n#+begin_export"))

(provide 'org-defblock)
;;; org-defblock.el ends here
