;;; org-interpret-tests.el --- Tests for `org-definterpreter'  -*- lexical-binding: t; -*-

(unless (fboundp 'using)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))
;; The graph block is opt-in, so we ask for it.
(load-file (expand-file-name "~/org-special-block-extras/lisp/org-graph-block.el"))

(org-definterpreter osbe-test-shout ()
  "Reads Org as a telegram, its footnotes gathered."
  (plain-text (s) (list :text (upcase s)))
  ((bold italic) (_) (org-interpret-join '(:text "STOP " :loud t) (kids)))
  (code (o) (list :text (org-element-property :value o)))
  (footnote-reference (_) (list :notes (list (plist-get (kids) :text)))))

(org-definterpreter osbe-test-outline (&key (depth 1))
  "Reads nested lists as numbered depths, and all else as nothing."
  ((org-data section plain-list) (_) (kids))
  (paragraph (p) (list :text (org-interpret-raw p)))
  (item (_) (org-interpret-join (list :text (format "[%s]" depth)) (kids :depth (1+ depth))))
  (("rows" "cells") (title name)
   (list :text (format "%s %s %d;" name title (length (org-element-contents (payload 'table))))))
  (t (_) nil))

(defun org-interpret-test--shout (text)
  "Returns the meaning of TEXT, by the interpreter osbe-test-shout."
  (org-interpret 'osbe-test-shout
                 (org-element-parse-secondary-string text '(bold italic code verbatim footnote-reference))))

(deftest "join concatenates texts, appends lists, keeps flags; nothing is its identity; it associates" [interpret]
  (let ((a '(:text "a" :tips (1))) (b '(:text "b" :rich t)) (c '(:tips (2 3) :text "c")))
    (should (equal (org-interpret-join a b c) '(:text "abc" :tips (1 2 3) :rich t)))
    (should (equal (org-interpret-join (org-interpret-join a b) c) (org-interpret-join a (org-interpret-join b c))))
    (should (equal (org-interpret-join nil a) (org-interpret-join a nil)))
    (should (equal a '(:text "a" :tips (1))))))

(deftest "text is in order, spaces after an object included; what moves up is gathered, at any depth" [interpret]
  (should (equal (org-interpret-test--shout "hi *you /two/*  ~no~[fn::a pal *b[fn::c]*]")
                 '(:text "HI STOP YOU STOP TWO  no" :loud t :notes ("A PAL STOP B")))))

(deftest "a construct sans a clause is an error naming it and the interpreter, unless there's a t clause" [interpret]
  (let ((err (cadr (should-error (org-interpret-test--shout "=x=") :type 'user-error))))
    (should (string-search "osbe-test-shout" err))
    (should (string-search "verbatim" err)))
  (should (equal (org-interpret-org 'osbe-test-outline "| a |\n+ b") '(:text "[1]b"))))

(deftest "a keyword argument of `kids' reaches every construct within, and none beside" [interpret]
  (should (equal (org-interpret-org 'osbe-test-outline "+ a\n  + b\n    + c\n+ d") '(:text "[1]a[2]b[3]c[1]d"))))

(deftest "a clause named by a string reads directives of that name, and may take the element right after" [interpret]
  (pcase-dolist (`(,text . ,shown) '(("#+rows: T\n| a |\n| b |\n+ c" . "rows T 2;[1]c")
                                     ("#+CELLS:\n\n| a |" . "cells  1;")
                                     ;; What it does not want is read on its own; as is what comes after.
                                     ("#+rows: T\n+ a\n| b |" . "rows T 0;[1]a")
                                     ("+ a\n  #+rows: T\n+ b\n| c |" . "[1]arows T 0;[1]b")
                                     ("#+other: T\n+ a" . "[1]a")))
    (should (equal (org-interpret-org 'osbe-test-outline text) (list :text shown)))))

(org-definterpreter osbe-test-child ()
  "Reads Org as osbe-test-shout does, bar italics, and naming anything else."
  (:inherits osbe-test-shout)
  (t (o) (list :text (format "<%s>" (org-element-type o))))
  (italic (_) (org-interpret-join '(:text "~") (kids))))

(deftest "an interpreter inherits its parent's clauses, bar those it has, even within what the parent reads" [interpret]
  (let ((read (lambda (text) (org-interpret 'osbe-test-child (org-element-parse-secondary-string
                                                              text '(bold italic code verbatim))))))
    (should (equal (funcall read "*a /b/* =c=") '(:text "STOP A ~B <verbatim>" :loud t)))))

(org-definterpreter osbe-test-grandchild (&key low)
  "Reads Org as osbe-test-child does, yet marks bold, and reads its strings by its own clause."
  (:inherits osbe-test-child)
  (bold (o) (org-interpret-join '(:text "{") (inherited) (interpret (org-element-contents o) :low t) '(:text "}")))
  (plain-text (s) (if low (list :text s) (inherited))))

(deftest "(inherited) is the parent's meaning, read by the child; the nearest t clause is for all else" [interpret]
  (should (equal (org-interpret 'osbe-test-grandchild
                                (org-element-parse-secondary-string "*a =b=*" '(bold verbatim)))
                 '(:text "{STOP A <verbatim>a <verbatim>}" :loud t))))

(deftest "a parent's new definition reaches its children at once, sans evaluating them again" [interpret]
  (let ((read (lambda () (plist-get (org-interpret 'osbe-test-young "x") :text))))
    (eval '(org-definterpreter osbe-test-old () "Old." (plain-text (s) (list :text s))) t)
    (eval '(org-definterpreter osbe-test-young () "Young." (:inherits osbe-test-old)) t)
    (should (equal (funcall read) "x"))
    (eval '(org-definterpreter osbe-test-old () "Old." (plain-text (s) (list :text (concat s "!")))) t)
    (should (equal (funcall read) "x!"))))

(deftest "drawers fold, and comments and #+RESULTS: are nothing, in every block that inherits org-outline" [interpret]
  (let ((text "# note\n:MORE:\n+ a\n:END:\n#+RESULTS:\n: 3\n\n[fn:x] Note.\n"))
    (should (equal (org-interpret-org 'tree text) '(:trees ("a"))))
    (should (equal (org--graph-raw->dot text nil) (org--graph-raw->dot "+ a" nil)))))

(deftest "Org's records of time, a clock, a CLOSED: line, and a :LOGBOOK:, are nothing, as when Org exports" [interpret]
  (let ((logbook ":LOGBOOK:\n- Note taken\nCLOCK: [2026-12-31 Thu 08:00]--[2026-12-31 Thu 09:00] =>  1:00\n:END:\n")
        (clock "CLOCK: [2026-12-31 Thu 08:00]\n"))
    (dolist (log (list logbook clock))
      (should (equal (org-interpret-org 'tree (concat log "+ a")) '(:trees ("a"))))
      (should (equal (org--graph-raw->dot (concat "* a\nCLOSED: [2026-12-31 Thu]\n" log "** b") nil)
                     (org--graph-raw->dot "* a\n** b" nil))))
    (should (equal (org--graph-raw->dot (concat "+ a\n" (replace-regexp-in-string "^" "  " logbook) "\n  + b") nil)
                   (org--graph-raw->dot "+ a\n  + b" nil)))))

(deftest "an undefined interpreter is an error naming it" [interpret]
  (should (string-search "osbe-test-nope" (cadr (should-error (org-interpret 'osbe-test-nope "x"))))))

(deftest "a block that asks for its `meaning' gets its contents as its interpreter reads them" [interpret]
  (using (org-defblock osbe-test-outline (&context meaning) "Show its contents' outline." (plist-get meaning :text))
    (let ((block "#+begin_osbe-test-outline\n+ a\n  + b\n#+end_osbe-test-outline"))
      (should (string-search "[1]a[2]b" (org-export-string block 'html))))))

(org-definterpreter org-interpret-test-items (&key until)
  "Reads each item as (TEXT . how many elements follow it), up to a nested list of type UNTIL, if set; and #+all: ARGS as how
many tables follow it."
  (:inherits org-outline)
  (plain-list (_) (kids))
  (item (_) (list :items (list (cons (string-trim (item-text until)) (length (item-body until))))))
  ("all" (_) (list :tables (list (length (payloads 'table)))))
  (t (_) (list :rest '(t))))

(deftest "item-text is an item's opening paragraph, or all before a TYPE; item-body, whatever follows" [interpret]
  (with-temp-buffer
    (org-mode)
    (insert "+ a :: b\n\n  c\n  - d\n+ e\n+\n  | t |")
    (let ((read (lambda (until) (plist-get (org-interpret 'org-interpret-test-items (org-element-parse-buffer 'element)
                                                                           :until until) :items))))
      (should (equal '(("a :: b" . 2) ("e" . 0) ("" . 1)) (funcall read nil)))
      (should (equal '(("a :: b\n\n  c" . 1) ("e" . 0) ("| t |" . 0)) (funcall read 'plain-list))))))

(deftest "payloads takes all that is wanted in a row, and no more" [interpret]
  (should (equal '(:tables (2) :rest (t t))
                 (org-interpret-org 'org-interpret-test-items "#+all: x\n| a |\n\n| b |\n\nprose\n\n| c |")))
  (should (equal '(:tables (0)) (org-interpret-org 'org-interpret-test-items "#+all: x"))))

(org-definterpreter osbe-test-lambda (&key (low 1) (high (* 10 low)) ((:as name) "x" named?))
  "Reads an item as its keyword arguments, each as `cl-defun' would have it."
  (:inherits osbe-test-outline)
  (paragraph (_) nil)
  (item (_) (list :args (list (list low high name named?)))))

(org-definterpreter osbe-test-lambda-child (&key extra)
  "Reads items as osbe-test-lambda does, handing it its own arguments."
  (:inherits osbe-test-lambda)
  (plain-list (_) (org-interpret-join (kids :low 5) (list :extra (list extra)))))

(deftest "an arglist is `cl-defun's: defaults, which see earlier parameters; (:KEY VAR); and whether it's supplied" [interpret]
  (let ((read (lambda (&rest args) (car (plist-get (apply #'org-interpret-org 'osbe-test-lambda "+ a" args) :args)))))
    (should (equal (funcall read) '(1 10 "x" nil)))
    (should (equal (funcall read :low 2) '(2 20 "x" nil)))
    ;; As ever, nil is a value too, not its default.
    (should (equal (funcall read :low 2 :high nil :as "y") '(2 nil "y" t)))))

(deftest "an interpreter also takes the keywords of those it inherits; any other keyword is an error, naming it" [interpret]
  (should (equal (org-interpret-org 'osbe-test-lambda-child "+ a" :as "z" :extra 3) '(:args ((5 50 "z" t)) :extra (3))))
  (let ((err (cadr (should-error (org-interpret-org 'osbe-test-lambda-child "+ a" :lwo 3)))))
    (should (string-search ":lwo" err))
    (should (string-search ":extra" err))
    (should (string-search ":low" err)))
  (should-error (macroexpand '(org-definterpreter osbe-test-nope (:text) "Not keywords."))))

(deftest "the spaces after an object are kept beside its siblings' text, though it has none itself" [interpret]
  (should (equal (org-interpret-test--shout "tea[fn::hot]  and ~x~") '(:text "TEA  AND x" :notes ("HOT")))))

(deftest "a stray construct's error shows its text, whom its interpreter inherits, and the clause to write" [interpret]
  (eval '(org-definterpreter osbe-test-heir2 () "Outline." (:inherits org-outline)) t)
  (eval '(org-definterpreter osbe-test-heir () "Heir." (:inherits osbe-test-shout) (link (_) nil)) t)
  (let ((err (lambda (name text types)
               (cadr (should-error (org-interpret name (org-element-parse-secondary-string text types)) :type 'user-error)))))
    (should (equal (funcall err 'osbe-test-shout "a _so_ b" '(underline))
                   "osbe-test-shout: an underline has no meaning here, as in “_so_”; add a clause (underline (_) …)"))
    (should (equal (funcall err 'osbe-test-heir "=x=" '(verbatim))
                   (concat "osbe-test-heir: a verbatim has no meaning here, as in “=x=”, nor in osbe-test-shout, which it "
                           "inherits; add a clause (verbatim (_) …)")))
    ;; Long text is cut short, and a % in it is no format directive.
    (should (string-match-p "“_100%s x+…”;" (funcall err 'osbe-test-shout (format "_100%%s %s_" (make-string 90 ?x)) '(underline)))))
  (should (string-search "#+due: has no meaning here, as in “#+due: Monday”"
                         (cadr (should-error (org-interpret-org 'osbe-test-heir2 "#+due: Monday"))))))

(deftest "org-interpreter-clauses lists who says what, an heir's own word hiding its parent's" [interpret]
  (should (equal (org-interpreter-clauses 'osbe-test-grandchild)
                 '((osbe-test-grandchild bold plain-text) (osbe-test-child t italic)
                   (osbe-test-shout code footnote-reference)))))

(defun org-interpret-test--error (returns &rest clauses)
  "Returns the error of reading “a *b*” by an interpreter of CLAUSES that RETURNS a plist of types; else its meaning."
  (eval `(org-definterpreter osbe-test-typed () "Typed." ,@(and returns `((:returns ,@returns))) ,@clauses) t)
  (condition-case err
      (org-interpret 'osbe-test-typed (org-element-parse-secondary-string "a *b*" '(bold)))
    (error (cadr err))))

(deftest "a clause that returns no plist, as when it forgets (list :text …), is an error naming the construct" [interpret]
  (should (equal (org-interpret-test--error nil '(plain-text (s) s) '(bold (_) (kids)))
                 (concat "osbe-test-typed: the meaning of a plain text, as in “a”, is \"a \", yet ought to be a plist, "
                         "such as (:text \"…\")")))
  (dolist (wrong '("B" 3 (:text) ("B" "C") (:text . "B") t))
    (should (string-match-p "a bold, as in “\\*b\\*”, is .*plist"
                            (org-interpret-test--error nil '(plain-text (s) (list :text s)) `(bold (_) ',wrong))))))

(deftest ":returns has a misspelt key, or a value of another type, be an error; nil is of every type" [interpret]
  (let ((read (lambda (bold) (org-interpret-test--error '(:text string :notes list) '(plain-text (s) (list :text s))
                                                        `(bold (_) ',bold)))))
    (should (equal (funcall read '(:text "B" :notes (1))) '(:text "a B" :notes (1))))
    (should (equal (funcall read '(:text nil :notes nil)) '(:text "a ")))
    (should (equal (funcall read nil) '(:text "a ")))
    (should (equal (funcall read '(:txt "B"))
                   (concat "osbe-test-typed: the meaning of a bold, as in “*b*”, has an unknown key, :txt; "
                           "osbe-test-typed returns (:text string :notes list)")))
    (should (string-search "has as its :notes \"B\", which is no list" (funcall read '(:notes "B"))))
    (should (string-search "has as its :text 3, which is no string" (funcall read '(:text 3))))))

(deftest "an heir returns what its parent does, and what it adds; its own type for a key wins" [interpret]
  (org-interpret-test--error '(:text string :size string) '(plain-text (s) (list :text s)) '(bold (_) nil))
  (let ((read (lambda (returns bold)
                (eval `(org-definterpreter osbe-test-typed-heir () "Heir." (:inherits osbe-test-typed)
                         ,@(and returns `((:returns ,@returns))) (bold (_) ',bold)) t)
                (condition-case err
                    (org-interpret 'osbe-test-typed-heir (org-element-parse-secondary-string "a *b*" '(bold)))
                  (error (cadr err))))))
    (should (equal (funcall read '(:loud (member t)) '(:text "B" :loud t)) '(:text "a B" :loud t)))
    (should (string-search "unknown key, :loud" (funcall read nil '(:loud t))))
    (should (equal (funcall read '(:size integer) '(:size 3)) '(:text "a " :size 3)))))

(provide 'org-interpret-tests)
;;; org-interpret-tests.el ends here
