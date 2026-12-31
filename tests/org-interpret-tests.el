;;; org-interpret-tests.el --- Tests for `org-definterpreter'  -*- lexical-binding: t; -*-

(unless (fboundp 'using)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))
;; The graph block is opt-in, so we ask for it.
(load-file (expand-file-name "~/org-special-block-extras/lisp/org-graph-block.el"))

(org-definterpreter osbe-test-shout (:text)
  "Reads Org as a telegram, its footnotes gathered."
  (plain-text (s) (list :text (upcase s)))
  ((bold italic) (_) (org-interpret-join '(:text "STOP " :loud t) (kids)))
  (code (o) (list :text (org-element-property :value o)))
  (footnote-reference (_) (list :notes (list (plist-get (kids) :text)))))

(org-definterpreter osbe-test-outline (:text)
  "Reads nested lists as numbered depths, and all else as nothing."
  ((org-data section plain-list) (_) (kids))
  (paragraph (p) (list :text (org-interpret-raw p)))
  (item (_) (let ((depth (1+ (or (given :depth) 0))))
              (org-interpret-join (list :text (format "[%s]" depth)) (kids :depth depth))))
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

(deftest "what `kids' is given reaches every construct within, and none beside" [interpret]
  (should (equal (org-interpret-org 'osbe-test-outline "+ a\n  + b\n    + c\n+ d") '(:text "[1]a[2]b[3]c[1]d"))))

(deftest "a clause named by a string reads directives of that name, and may take the element right after" [interpret]
  (pcase-dolist (`(,text . ,shown) '(("#+rows: T\n| a |\n| b |\n+ c" . "rows T 2;[1]c")
                                     ("#+CELLS:\n\n| a |" . "cells  1;")
                                     ;; What it does not want is read on its own; as is what comes after.
                                     ("#+rows: T\n+ a\n| b |" . "rows T 0;[1]a")
                                     ("+ a\n  #+rows: T\n+ b\n| c |" . "[1]arows T 0;[1]b")
                                     ("#+other: T\n+ a" . "[1]a")))
    (should (equal (org-interpret-org 'osbe-test-outline text) (list :text shown)))))

(org-definterpreter osbe-test-child (:text)
  "Reads Org as osbe-test-shout does, bar italics, and naming anything else."
  (:inherits osbe-test-shout)
  (t (o) (list :text (format "<%s>" (org-element-type o))))
  (italic (_) (org-interpret-join '(:text "~") (kids))))

(deftest "an interpreter inherits its parent's clauses, bar those it has, even within what the parent reads" [interpret]
  (let ((read (lambda (text) (org-interpret 'osbe-test-child (org-element-parse-secondary-string
                                                              text '(bold italic code verbatim))))))
    (should (equal (funcall read "*a /b/* =c=") '(:text "STOP A ~B <verbatim>" :loud t)))))

(org-definterpreter osbe-test-grandchild (:text)
  "Reads Org as osbe-test-child does, yet marks bold, and reads its strings by its own clause."
  (:inherits osbe-test-child)
  (bold (o) (org-interpret-join '(:text "{") (inherited) (interpret (org-element-contents o) :low t) '(:text "}")))
  (plain-text (s) (if (given :low) (list :text s) (inherited))))

(deftest "(inherited) is the parent's meaning, read by the child; the nearest t clause is for all else" [interpret]
  (should (equal (org-interpret 'osbe-test-grandchild
                                (org-element-parse-secondary-string "*a =b=*" '(bold verbatim)))
                 '(:text "{STOP A <verbatim>a <verbatim>}" :loud t))))

(deftest "a parent's new definition reaches its children at once, sans evaluating them again" [interpret]
  (let ((read (lambda () (plist-get (org-interpret 'osbe-test-young "x") :text))))
    (eval '(org-definterpreter osbe-test-old (:text) "Old." (plain-text (s) (list :text s))) t)
    (eval '(org-definterpreter osbe-test-young (:text) "Young." (:inherits osbe-test-old)) t)
    (should (equal (funcall read) "x"))
    (eval '(org-definterpreter osbe-test-old (:text) "Old." (plain-text (s) (list :text (concat s "!")))) t)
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

(org-definterpreter org-interpret-test-items ()
  "Reads each item as (TEXT . how many elements follow it), up to a nested list when given :until; and #+all: ARGS as how
many tables follow it."
  (:inherits org-outline)
  (plain-list (_) (kids))
  (item (_) (list :items (list (cons (string-trim (item-text (given :until))) (length (item-body (given :until)))))))
  ("all" (_) (list :tables (list (length (payloads 'table)))))
  (t (_) (list :rest '(t))))

(deftest "item-text is an item's opening paragraph, or all before a TYPE; item-body, whatever follows" [interpret]
  (with-temp-buffer
    (org-mode)
    (insert "+ a :: b\n\n  c\n  - d\n+ e\n+\n  | t |")
    (let ((read (lambda (until) (plist-get (org-interpret 'org-interpret-test-items (org-element-parse-buffer 'element)
                                                          (list :until until)) :items))))
      (should (equal '(("a :: b" . 2) ("e" . 0) ("" . 1)) (funcall read nil)))
      (should (equal '(("a :: b\n\n  c" . 1) ("e" . 0) ("| t |" . 0)) (funcall read 'plain-list))))))

(deftest "payloads takes all that is wanted in a row, and no more" [interpret]
  (should (equal '(:tables (2) :rest (t t))
                 (org-interpret-org 'org-interpret-test-items "#+all: x\n| a |\n\n| b |\n\nprose\n\n| c |")))
  (should (equal '(:tables (0)) (org-interpret-org 'org-interpret-test-items "#+all: x"))))

(provide 'org-interpret-tests)
;;; org-interpret-tests.el ends here
