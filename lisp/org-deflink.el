;;; org-deflink.el --- org-deflink macro, keymap, and nav helpers  -*- lexical-binding: t; -*-

;; Copyright (c) 2021 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((s "1.13.1") (dash "2.18.1") (emacs "28.2") (org "9.8") (lf "26.10.1") (seq "2.0"))
;; Keywords: org, links, convenience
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

;; The `org-deflink' macro for defining new Org link types, along with the
;; parent keymap `org-deflink-map', nav helpers
;; (`org-link-at-point', `org-this-link-next', `org-this-link-previous',
;; `org-this-link-show-docs'), and the default C-n/C-p/C-h bindings.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 's)
(require 'dash)
(require 'cl-lib)
(require 'org)
(require 'ox)
(require 'lf)
(require 'org-block-header-args)
(require 'org-context)

(defun org--base-backend (backend)
  "BACKEND ↦ `html' or `latex' when it is, or derives from, one of them; else BACKEND.

Block and link bodies compare (equal backend 'html); normalising once, here,
lets a derived backend (say, a blog's `org-export-define-derived-backend' of
`html') get the HTML rendering without every body learning about derivation."
  (cond ((org-export-derived-backend-p backend 'html) 'html)
        ((org-export-derived-backend-p backend 'latex) 'latex)
        (t backend)))

(defun org-export-markdown-p ()
  "↦ non-nil while exporting to Markdown; i.e., the export's backend is, or derives from, `md' ---so `gfm' too.
Since `md' derives from `html', block and link bodies see `backend' as `html' then; see `org--base-backend'."
  (and org-export-current-backend (org-export-derived-backend-p org-export-current-backend 'md)))

(defun org-export-beamer-p ()
  "↦ non-nil while exporting to slides; i.e., the export's backend is, or derives from, `beamer'.
Slides have no margins, so our margin notes are beamer's own \\footnote there; see `org--latex-margin-note'."
  (and org-export-current-backend (org-export-derived-backend-p org-export-current-backend 'beamer)))

(defun org--markdown-alert (type title body)
  "(TYPE, TITLE, BODY) ↦ Org quote that ox-md renders as GitHub's alert “> [!TYPE]”, opening with TITLE in bold, if any.
The marker is a paragraph of its own, lest ox-gfm, which unfills paragraphs, join it to the next line."
  (format "#+begin_quote\n[!%s]\n\n%s%s\n#+end_quote" (upcase type) (if title (format "*%s*\n\n" title) "") body))

;;;;; org-deflink

;; We define a parent keymap that org-deflink keymaps inherit from.
;; We also define a few useful functions that we then bind to this parent map.

(defvar org-deflink-map (make-keymap)
  "A keymap of actions, on link types, that is inherited by all `org-deflink' link keymaps.

To learn about keymap inheritance, run:  C-h i m elisp RETURN m Inheritance and Keymaps RETURN.

This keymap has the following bindings setup:

    (define-key org-deflink-map (kbd \"C-n\") #'org-this-link-next)
    (define-key org-deflink-map (kbd \"C-p\") #'org-this-link-previous)
    (define-key org-deflink-map (kbd \"C-h\") #'org-this-link-show-docs)

The use of `C-n' and `C-p' may be a nuisance to some users, since they override `forward-line'
and `previous-line' when the cursor is on an org-link type. As such, place something like the following
in your initialisation file.

    ;; Use  C-c C-f  to move to the next link of the same link-type as the one under the cursor
    (define-key org-deflink-map (kbd \"C-c C-f\") #'org-this-link-next)

Alternatively, if you don't find much value in these basic bindings, you can remove them all:

    ;; Disable basic org-special-block-extras link keybindings
    (setcdr org-deflink-map nil)

    ;; Or, remove a single binding
    (define-key org-deflink-map (kbd \"C-n\") nil)")

(defvar org-deflink-map--link-keymap-docs nil
  "An alist referencing key bindings for Org links; used in `org-this-link-show-docs'.")

(defun org--link-at-point ()
  "The Org link element at point; else nil."
  (org-element-lineage (org-element-context) '(link) t))

(defun org-link-at-point ()
  "The type of the Org link at point, with suffix colon; e.g., \"kbd:\"; else nil."
  (interactive)
  (-some--> (org--link-at-point) (concat (org-element-property :type it) ":")))

(defun org--this-link-move (search edge)
  "Move, by SEARCH, to another Org link of the same type as the one at point, starting from its EDGE.
SEARCH is `re-search-forward' or `re-search-backward'; EDGE is :end or :begin.  The type is matched as
a whole symbol; e.g., \"kbd:\" but not \"xkbd:\"."
  (let ((link (or (org--link-at-point) (user-error "Not on an Org link"))))
    (goto-char (org-element-property edge link))
    (funcall search (concat "\\_<" (regexp-quote (org-element-property :type link)) ":") nil t)))

(defun org-this-link-next ()
  "Go to the next Org link that is similar to the link at point."
  (interactive)
  (org--this-link-move #'re-search-forward :end))

(defun org-this-link-previous ()
  "Go to the previous Org link that is similar to the link at point."
  (interactive)
  (org--this-link-move #'re-search-backward :begin))

(defun org-this-link-show-docs ()
  "Show documentation for the Org link at point in a help buffer; press ‘q’ to quit it."
  (interactive)
  (let ((link (s-chop-suffix ":" (or (org-link-at-point) (user-error "Not on an Org link")))))
    (with-help-window (format "*Help: Org Link “%s”*" link)
      (princ (concat
              (documentation (intern (format "org--%s-link" link)))
              "\nKEY BINDINGS:\n"
              "\nUnless indicated below otherwise..."
              "\n\tC-h: Shows this helpful message buffer"
              "\n\tC-n/C-p on the link to jump to next/previous links of this type;"
              "\n\tC-c C-x C-n/p for moving between arbitrary link types.\n\n"
              (pp-to-string (cdr (assoc link org-deflink-map--link-keymap-docs))))))))

(define-key org-deflink-map (kbd "C-n") #'org-this-link-next)
(define-key org-deflink-map (kbd "C-p") #'org-this-link-previous)
(define-key org-deflink-map (kbd "C-h") #'org-this-link-show-docs)

(defconst org--link-context-keys '(:label :description :backend :format :prefix)
  "What a link may ask for, after &context in its arglist; see `org-deflink'.")

(defun org--deflink-parse-arglist (arglist)
  "Returns the (KEY VAR DEFAULT) of ARGLIST's positional arguments: the label, the description, and, for older links, the backend.
  (label &optional (description \"…\") &context format)  ⇒  ((:label label nil) (:description description \"…\"))"
  (cl-loop for arg in (--take-while (not (memq it '(&key &rest &context))) (remq '&optional arglist))
           for key in '(:label :description :backend)
           for (var default) = (ensure-list arg)
           collect (list key var default)))

(defun org--link-keys (name)
  "Returns the keys that NAME: links take, as their `org-deflink' declares, else as their block does; e.g., for badge,
(:value :color :url :logo).  A block's main argument may be given by its name, too."
  (or (get (intern (format "org--%s-link" name)) 'org-link-keys)
      (-let [(&plist :main main :keys keys) (get (intern (format "org--%s-block" name)) 'org-defblock-args)]
        (--map (intern (format ":%s" (car it))) (if main (cons main keys) keys)))))

(defun org--deflink-argument-lets (name arglist)
  "Returns the bindings of ARGLIST's &rest and &key arguments, which a use of the NAME: link gives in its label.
They read the link's `org--link-args', the label sans its :KEY VALUE pairs, then those pairs."
  (append (--map `(,it (cdr org--link-args)) (org--arglist-section arglist '&rest))
          ;; As a block's keyword is: given, else a header-args default, else the declared one.
          (cl-loop for key in (org--arglist-section arglist '&key)
                   for (arg default) = (ensure-list key)
                   for keyword = (intern (format ":%s" arg))
                   collect `(,arg (or (plist-get (cdr org--link-args) ,keyword) (org--header-arg-of ',name ,keyword) ,default)))))

(cl-defmacro org-deflink
    (name arglist &optional docstring display &rest body)
  "Make a new Org-link NAME that exports using form BODY.

ARGLIST names the link's label, then its description, for use in BODY and
DISPLAY:

   (org-deflink shout (label &optional description)
     \"Shout the description, else the label.\"
     :face \='(:weight bold)
     :export (upcase (or description label)))

An argument written (NAME DEFAULT) falls back to DEFAULT when absent; e.g.,
(label &optional (description \"…\")).  A link that needs neither
has the ARGLIST ().

After &key come named arguments, each NAME or (NAME DEFAULT), which a
use gives in its label, as on a block's #+begin_ line; e.g.,

   (org-deflink shout (label &optional description &key (end \"!\"))
     \"Shout the description, else the label.\"
     :export (concat (upcase (or description label)) end))

   [[shout: :end ?!][Is that so]]   ;; ⇒ IS THAT SO?!

There, label is what precedes them.  An unknown key is an error, yet one
before any we declare is just text.  An `org-defblock' takes its keys
in this way too: [[box:Title :background-color pink][contents]].

After &context come the names of whatever else the link asks for, as in an
`org-defblock'; e.g.,

   (org-deflink loud (label &optional description &context backend)
     \"Embolden the description, else the label.\"
     :export (format (if (eq backend \='html) \"<b>%s</b>\" \"\\\\textbf{%s}\") (or description label)))

On offer, as `org--link-context-keys' lists them:
+ backend      ⇒ within :export, the export backend: html or latex, if it derives from either.
+ format       ⇒ within :help-echo, one of `plain', `angle', `bracket': how the link is written.
+ prefix       ⇒ within :follow, the prefix argument with which the link was followed.
+ label, description ⇒ as the positional arguments are, should only one be wanted.
Elsewhere, each is nil; e.g., a :face is asked for before there is any backend.  An item
may be bound under another name, ((:ITEM VAR)), and one not on offer is an error at once.

Since Org links are essentially string-valued functions,
a function ‘org--NAME-link’ is created.

DOCSTRING is optional; it is visible with
   (documentation 'org--NAME-link)

BODY is a string-valued expression, that may make use of ARGLIST's names.
The label and description are obtained from uses:

   [[name:label][description]]

In particular, the use case “name:label” means that the description is nil.

---------------------------------------------------------------------------

Example use:

   ;; In a Lisp buffer, press “C-x C-e” to load this definition
   (org-deflink shout (label &optional description) (upcase (or description label)))

   ;; In an Org-buffer, press “C-c C-e h o” to see how this exports
   <shout: hello world!>

   ;; Or using the bracket format
   [[shout:][hello world!]]
   [[shout: hello world!]]

   ;; or using the plain format
   shout:hello_world

Here is a more complex, involved, example that makes use of
‘:let’ for local declarations. For instance, “define:hello”
renders as the word “hello” with a tooltip defining the word; the
definition is obtained from the command line tool ‘wn’.

  (org-deflink define (word)
    \"Define the given word using WordNet, along with synonyms and coordinate terms.\"
    :let (definition (shell-command-to-string (format \"wn %s -over -synsn -coorn\" word)))
    :help-echo definition
    :export (org--html-tooltip definition word :plain))

See `org--html-tooltip' for HTML tooltips: their text is Org, or, as here, plain.

More generally, org-special-block-extra's “doc” link type
supports, in order of precedence: User definitions, Emacs Lisp
documentation of functions & variables, and definitions of
English words. For example, “doc:existential_angst” for an entry
‘existential_angst’ whose associated documentation-glossary is
user-defined in a ‘#+documentation’ Org-block, or
“doc:thread-first” for the Emacs Lisp documentation of the
function `thread-first', or “doc:user-mail-address” for the Emacs
Lisp documentation of the variable `user-mail-address', or
“doc:hello” for the definition of the English word ‘hello’.

Besides :export, the following keys affect how the link is displayed in Emacs
Org buffers.  They are given alongside :export, as above; in the deprecated
style, they form a vector DISPLAY between the docstring and BODY, such as
[:help-echo (format \"%s\" label)].

+ :help-echo is a string-valued expression of the tooltip that should accompany
  the new link in Org buffers. It has access to ARGLIST's label and description,
  and may ask, by &context, for the `format' of the link.

  By default, the tooltip is the link name followed by the documentation
  of the link, and, finally, the HTML export of the link.
  That way, upon hover, users can visually see the link contents,
  know what/how the link exports, and actually see the HTML export.

  That is to say, for the ‘shout’ example above, the default display is essentially:
  :help-echo (org--shout-link label description 'html)

  You may want to add the following to your Emacs init file:

    ;; Nearly instantaneous display of tooltips.
    (setq tooltip-delay 0)
    ;; Give user 30 seconds before tooltip automatically disappears.
    (setq tooltip-hide-delay 300)

+ :face specifies how should these links be displayed within Emacs.
   It is a list-valued expression.
   As usual, it may make use of ARGLIST's label (but the description is nil).
   Example:
               :face '(:underline \"green\")

   See https://www.gnu.org/software/emacs/manual/html_node/elisp/Face-Attributes.html

+ :display 'full if you do not want bracket links to be
  folded away in Org buffers; i.e., “[[X][Y]]” does not render as just “Y”.

+ :follow is a form that is executed when you click on such links; e.g., to open
   another buffer, browser, or other action. It makes use of ARGLIST's label.
   Be aware that the label is a string that may contain spaces; e.g., when the action is to open
   a URL in a browser.

   If you are in need of providing similar, related, actions on a single link
   then your :follow can condition on the current prefix argument, by &context prefix
   (which is essentially `current-prefix-arg').
   For instance, a user presses “C-u RET” on your link to do one thing
   but “C-u 72 RET” to do another action.

+ :keymap is an alternating list of keys and actions to be
  performed when those keys are pressed while point is on the link.
  For example:
      :keymap (C-h (message-box \"hola\"))

  By default, C-n and C-p are for moving to next and previous occruances of the same link type.

+ :hover and :manual are as for `org-defblock': prose eldoc shows beneath the docstring's first line, and the URL,
  or #ANCHOR of `org-special-block-extras-manual', of where the link is documented.

+ :let is a list of alternating variable symbol name and value, which are then used to form
  a concrete `let*' clause. This is useful for introducing local variables for use in the DISPLAY
  as well as in the CONTENTS. Such local declarations may make use of ARGLIST's names, as usual.

The preferred syntax supplies all keys — including :export for the export body — as a
flat top-level plist with no enclosing vector:

  (org-deflink shout (label)
    \"Shout the label.\"
    :face \\='(:weight bold)
    :export (upcase label))"
  (declare (indent defun))
  (cl-destructuring-bind (docstring display body)
      (lf-extract-optionals-from-rest docstring #'stringp display #'vectorp body)
    ;; Flat plist style: no vector supplied; body is (KEY VAL … :export FORM).
    ;; Split :export out as the body; remaining keys become the display plist.
    (when (and (null display) (keywordp (car body)))
      (setq display (org-plist-delete (copy-sequence body) :export)
            body    (-some-> (plist-get body :export) list)))
    ;; DEPRECATED: vector style ([:display … :face … :let … :follow …] BODY…).
    ;; Supported for now; will be removed in a future release. Use the flat
    ;; plist style with :export instead.
    (setq display (append display nil))
    (let* ((org--NAME-link (intern (format "org--%s-link" name)))
           (navigation "Press “C-h” to see possible actions on this link type.")
           (keyed? (or (memq '&key arglist) (memq '&rest arglist)))
           (positional (org--deflink-parse-arglist arglist))
           (arguments (org--deflink-argument-lets name arglist))
           (legacy (org--context-legacy org--link-context-keys (list arglist display body)))
           (keymap (plist-get display :keymap))
           (help-echo-default
            `(format "%s:%s\n\n%s\nHTML Export:\n\n%s"
                     ,(symbol-name name)
                     (or org--description org--label)
                     ,(concat (or docstring "") "\n\n" navigation "\n")
                     (,org--NAME-link org--label org--description 'html))))
      (cl-labels ((lets (known)
                    ;; The names of ARGLIST, where just the &context keys KNOWN have a value; then the user's :let.
                    (let ((values (--map (cons it (and (memq it known)
                                                       (if (and keyed? (eq it :label)) '(car org--link-args)
                                                         (intern (format "org--%s" (substring (symbol-name it) 1))))))
                                         org--link-context-keys)))
                      (append (when keyed? `((org--link-args (org--link-arguments org--label (org--link-keys ',name)))))
                              (org--context-lets (format "org-deflink %s" name)
                                                 (append (org--arglist-section arglist '&context) legacy)
                                                 values (append (mapcar #'cadr positional) (mapcar #'car arguments)))
                              (cl-loop for (key var default) in positional
                                       for value = (cdr (assq key values))
                                       collect `(,var ,(if default `(or ,value ,default) value)))
                              arguments
                              (cl-loop for (variable value) on (plist-get display :let) by #'cddr
                                       collect (list variable value)))))
                  (scoped (form &rest known)
                    ;; FORM, seeing those names when it mentions them; so a constant :face, say, costs no :let
                    ;; on each redisplay.  They come as a whole, since each may refer to the ones before.
                    (let ((lets (lets known)))
                      (if (org--mentions-p form (mapcar #'car lets)) `(let* ,lets ,form) form))))
        `(progn
           ,@(org--context-legacy-warning 'org-deflink name legacy)
           ;; The underlying function, of label, description, and backend.
           (defun ,org--NAME-link (org--label org--description org--backend)
             ,docstring
             (ignore org--label org--description)
             (let* ((org--backend (org--base-backend org--backend)) ,@(lets '(:label :description :backend)))
               ,@(when (memq '&key arglist)
                   `((org--block-refuse-unknown-keys ',name (cdr org--link-args) (org--link-keys ',name))))
               ,@body))
           ;; Which bindings this link type adds, for `org-this-link-show-docs'.
           ,@(when keymap
               `((setf (alist-get ,(symbol-name name) org-deflink-map--link-keymap-docs nil nil #'equal)
                       ',keymap)))
           (put ',org--NAME-link 'org-link-keys
                ',(--map (intern (format ":%s" (car (ensure-list it)))) (org--arglist-section arglist '&key)))
           ;; Whether following these links does anything, and what more to say of them, for eldoc; see
           ;; `org--special-block-eldoc'.
           (put ',org--NAME-link 'org-deflink-follows ,(and (plist-get display :follow) t))
           (put ',org--NAME-link 'org-hover ,(plist-get display :hover))
           (put ',org--NAME-link 'org-manual ,(plist-get display :manual))
           (org-link-set-parameters
            ,(symbol-name name)
            :export #',org--NAME-link
            ;; How these links look, and what clicking them does, within Emacs; there is no description here.
            ;; Sans a :face of their own, they look as Org's links do, lest readers miss that they are clickable.
            :face (lambda (org--label) (ignore org--label) (or ,(scoped (plist-get display :face) :label) 'org-link))
            :follow (lambda (org--label org--prefix)
                      (ignore org--label org--prefix)
                      ,(scoped (plist-get display :follow) :label :prefix))
            ;; E.g., 'full: such links are never folded in descriptive display; i.e.,
            ;; “[[example:label][description]]” appears verbatim.
            :display ,(plist-get display :display)
            ;; On NAME: links, C-n/C-p go to the next/previous such links; see `org-deflink-map'.
            :keymap (let ((org--keymap (copy-keymap org-mouse-map)))
                      (set-keymap-parent org--keymap org-deflink-map)
                      ,@(cl-loop for (key action) on keymap by #'cddr
                                 collect `(define-key org--keymap (kbd ,(format "%s" key)) (lambda () (interactive) ,action)))
                      org--keymap)
            ;; The tooltip alongside a link.
            :help-echo (lambda (_window _object position)
                         (save-excursion
                           (goto-char position)
                           (let* ((org--link (org--link-at-point))
                                  (org--format (org-element-property :format org--link))
                                  (org--label (org-element-property :path org--link))
                                  (org--description (and (eq org--format 'bracket)
                                                         (org-element-property :contents-begin org--link)
                                                         (buffer-substring-no-properties
                                                          (org-element-property :contents-begin org--link)
                                                          (org-element-property :contents-end org--link)))))
                             ,(if (plist-get display :help-echo)
                                  `(or ,(scoped (plist-get display :help-echo) :label :description :format) ,help-echo-default)
                                help-echo-default)))))
           ;; Return value is the name of the underlying function, as with `defun'.
           ',org--NAME-link)))))

(provide 'org-deflink)
;;; org-deflink.el ends here
