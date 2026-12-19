;;; org-block-keyword-tests.el --- `org--rewrite-block-keywords': #+NAME: atop one element is a NAME block around it  -*- lexical-binding: t; -*-

(unless (fboundp 'using)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(defmacro org-test--keywords-rewrite-to (text expected)
  "Checks that `org--rewrite-block-keywords' turns TEXT into EXPECTED, given the blocks `memo' and `quiet', the
latter declining the keyword form."
  `(using ((org-defblock memo (&optional (title "Memo") &key (color "teal") &context contents)
             "Show TITLE and COLOR around CONTENTS."
             (format "[%s/%s: %s]" title color contents))
           (org-defblock quiet (&optional title :keyword nil &context contents)
             "Show CONTENTS, quietly."
             contents))
     (with-temp-buffer
       (org-mode)
       (insert ,text)
       (org--rewrite-block-keywords 'html)
       (should (equal (buffer-string) ,expected)))))

;;; What the element beneath is

(deftest "Checks that a keyword wraps the paragraph beneath it, its arguments verbatim, and nothing after"
  (org-test--keywords-rewrite-to
   "#+memo: \"Heads up\" :color red
Mind
the gap.

After."
   "#+begin_memo \"Heads up\" :color red
Mind
the gap.
#+end_memo

After."))

(deftest "Checks that a keyword sans arguments opens a block sans arguments"
  (org-test--keywords-rewrite-to
   "#+memo:\nHi.\n"
   "#+begin_memo\nHi.\n#+end_memo\n"))

(deftest "Checks that a keyword wraps a whole list, every item of it"
  (org-test--keywords-rewrite-to
   "#+memo:
- one
- two
  continued
- three

After."
   "#+begin_memo
- one
- two
  continued
- three
#+end_memo

After."))

(deftest "Checks that a keyword wraps a src block with its own #+name:"
  (org-test--keywords-rewrite-to
   "#+memo: Code
#+name: answer
#+begin_src emacs-lisp
(+ 1 2)
#+end_src
"
   "#+begin_memo Code
#+name: answer
#+begin_src emacs-lisp
(+ 1 2)
#+end_src
#+end_memo
"))

(deftest "Checks that a keyword wraps a table"
  (org-test--keywords-rewrite-to
   "#+memo:\n| a | b |\n| 1 | 2 |\n"
   "#+begin_memo\n| a | b |\n| 1 | 2 |\n#+end_memo\n"))

(deftest "Checks that keywords nest: each wraps the block the one beneath it became"
  (org-test--keywords-rewrite-to
   "#+memo: Outer
#+memo: Inner
Text.
"
   "#+begin_memo Outer
#+begin_memo Inner
Text.
#+end_memo
#+end_memo
"))

(deftest "Checks that a keyword wraps a block written in full, and works within one"
  (org-test--keywords-rewrite-to
   "#+memo: Outer
#+begin_quiet
#+memo: Inner
Text.
#+end_quiet
"
   "#+begin_memo Outer
#+begin_quiet
#+begin_memo Inner
Text.
#+end_memo
#+end_quiet
#+end_memo
"))

(deftest "Checks that a keyword within a list item keeps the item's indentation"
  (org-test--keywords-rewrite-to
   "- Who are you?
  #+memo: Daemon
  Your coding assistant.
- Next
"
   "- Who are you?
  #+begin_memo Daemon
  Your coding assistant.
  #+end_memo
- Next
"))

(deftest "Checks that the keyword's name is read case-insensitively, and kept as written"
  (org-test--keywords-rewrite-to
   "#+MEMO: Hi\nText.\n"
   "#+begin_MEMO Hi\nText.\n#+end_MEMO\n"))

;;; When a keyword stays a keyword

(deftest "Checks that a keyword of no block, or of a block declining the form, stays a plain keyword"
  (let ((text "#+unknown: x\nText.\n\n#+quiet: y\nText.\n\n#+title: Hello\nText.\n"))
    (org-test--keywords-rewrite-to text text)))

(deftest "Checks that a keyword atop a blank line, a heading, or nothing stays a plain keyword"
  (let ((text "#+memo: A\n\nText.\n\n#+memo: B\n* Heading\n#+memo: C"))
    (org-test--keywords-rewrite-to text text)))

(deftest "Checks that a keyword's text within a src or example block is left be"
  (let ((text "#+begin_src org\n#+memo: A\nText.\n#+end_src\n\n#+begin_example\n#+memo: B\nText.\n#+end_example\n"))
    (org-test--keywords-rewrite-to text text)))

(deftest "Checks that a graph's #+graph: settings stay settings, since graph declines the keyword form"
  (require 'org-graph-block)
  (with-temp-buffer
    (org-mode)
    (let ((text "#+begin_graph\n#+graph:\n| rankdir | LR |\n\n+ a\n  + b\n#+end_graph\n"))
      (insert text)
      (org--rewrite-block-keywords 'html)
      (should (equal (buffer-string) text)))))

;;; Overriding Org's own keywords

(deftest "Checks that a block may claim one of Org's own keywords, even an affiliated one such as #+caption:"
  (using (org-defblock caption (&optional title &context contents)
           "Show TITLE atop CONTENTS."
           (format "[%s: %s]" title contents))
    (with-temp-buffer
      (org-mode)
      (insert "#+caption: Hi\nText.\n")
      (org--rewrite-block-keywords 'html)
      (should (equal (buffer-string) "#+begin_caption Hi\nText.\n#+end_caption\n")))))

;;; End to end: the keyword exports as the block written in full

(define-org-export-test "a keyword exports as the block it abbreviates, around the element beneath alone"
  :input "#+memo: Hint :color red
Try induction.

After."
  :to latex
  :using (org-defblock memo (&optional (title "Memo") &key (color "teal") &context contents)
           "Show TITLE and COLOR around CONTENTS."
           (format "[%s/%s: %s]" title color contents))
  :equals "[Hint/red:
Try induction.
]

After.
")

(deftest "Checks that the keyword form and the block written in full export alike, to HTML and LaTeX"
  (using (org-defblock memo (&optional (title "Memo") &key (color "teal") &context contents)
           "Show TITLE and COLOR around CONTENTS."
           (format "[%s/%s: %s]" title color contents))
    (dolist (backend '(html latex))
      (should (equal (org-export-string-as "#+memo: Hint :color red\n- one\n- two\n\nAfter." backend t)
                     (org-export-string-as "#+begin_memo Hint :color red\n- one\n- two\n#+end_memo\n\nAfter." backend t))))))

;;; org-block-keyword-tests.el ends here
