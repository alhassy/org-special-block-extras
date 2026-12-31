;;; org-file-blocks-tests.el --- #+NAME: amid a file's opening keywords is a NAME block around the whole file  -*- lexical-binding: t; -*-

(unless (fboundp 'using)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(defmacro org-file-test--with-blocks (&rest body)
  "Runs BODY given the blocks `memo', which shows its arguments and contents, and `hush', which drops its contents."
  `(using ((org-defblock memo (&optional (title "Memo") &key (color "teal") &context contents)
             "Show TITLE and COLOR around CONTENTS."
             (format "<div>%s/%s %s</div>" title color contents))
           (org-defblock hush (&context contents) "Drop CONTENTS." (ignore contents) "Hush"))
     ,@body))

(defun org-file-test--read (text)
  "Returns (BLOCKS . REST): the whole-file blocks that TEXT's opening keywords name, and TEXT sans them."
  (with-temp-buffer
    (insert text)
    (org-mode)
    (org--file-blocks-read 'html)
    (cons org--file-blocks (buffer-string))))

(defun org-file-test--export (text backend)
  "Returns TEXT's body, exported along BACKEND, sans table of contents and section numbers."
  (org-special-block-extras-mode 1)
  (org-export-string-as (concat "#+options: toc:nil num:nil\n" text) backend t))

(defun org-file-test--in-order-p (string &rest parts)
  "Returns whether STRING has each of PARTS, one after the other."
  (string-match-p (mapconcat #'regexp-quote parts "\\(?:.\\|\n\\)*?") string))

;;; Which keywords are the file's

(deftest "a keyword amid those opening a file, a blank line or heading beneath them, is the file's; the first is outermost" [file-blocks]
  (org-file-test--with-blocks
   (pcase-dolist (`(,text . ,expected)
                  '(("#+title: T\n#+memo: Hi :color red\n#+red:\n#+author: A\n\nText."
                     . (("memo Hi :color red" "red") . "#+title: T\n#+author: A\n\nText."))
                    ("#+title: T\n\n# A comment.\n#+memo:\n# Another.\n\nText."   . (("memo") . "#+title: T\n\n# A comment.\n# Another.\n\nText."))
                    ("#+memo:\n* Heading\n"                                       . (("memo") . "* Heading\n"))
                    (":PROPERTIES:\n:ID: x\n:END:\n#+memo:\n\nText."              . (("memo") . ":PROPERTIES:\n:ID: x\n:END:\n\nText."))
                    ("#+MEMO:\n\n#+red:\n\nText."                                 . (("MEMO" "red") . "\n\nText."))))
     (should (equal (org-file-test--read text) expected)))))

(deftest "a keyword right atop an element, or beneath any text, is not the file's" [file-blocks]
  (org-file-test--with-blocks
   (dolist (text '("#+title: T\n#+memo:\nText.\n\nMore." "#+memo:\n#+red:\nText." "#+memo:\n#+name: x\n| a |\n" "#+memo:\n#+begin_src c\nx\n#+end_src"
                   "#+memo:\n#+include: x.org\n" "Text.\n\n#+memo:\n\nMore." "* H\n#+memo:\n\nMore." "#+title: T\n\nText."))
     (should (equal (org-file-test--read text) (cons nil text))))))

(deftest "Org's own keywords, such as #+title:, stay Org's, even if a block is so named" [file-blocks]
  (using (org-defblock title (&context contents) "Show CONTENTS." contents)
    (should (equal (org-file-test--read "#+title: T\n\nText.") '(nil . "#+title: T\n\nText.")))))

(deftest "#+NAME: t is #+NAME:, and #+NAME: nil is as though unwritten; be it the file's, or an element's" [file-blocks]
  (org-file-test--with-blocks
   (should (equal (org-file-test--read "#+memo: t\n#+red: nil\n\nText.") '(("memo") . "\nText.")))
   (should (equal (org-file-test--read "#+margin: nil\n\nText.") '(nil . "\nText.")))
   (pcase-dolist (`(,text . ,rewritten) '(("#+memo: t\nText." . "#+begin_memo\nText.\n#+end_memo") ("A.\n\n#+memo: nil\nText." . "A.\n\nText.")
                                          ("#+memo: \"nil\"\nText." . "#+begin_memo \"nil\"\nText.\n#+end_memo")))
     (should (equal rewritten (with-temp-buffer (insert text) (org-mode) (org--rewrite-block-keywords) (buffer-string)))))))

;;; The export

(deftest "a file within #+parallel: breaks its columns at its own #+columnbreak: lines, in LaTeX; not at quoted ones" [file-blocks]
  (let ((text "\n\n* A\na\n#+columnbreak:\n* B\n#+begin_example\n#+columnbreak:\n#+end_example\n#+begin_parallel 3\nx\n#+columnbreak:\ny\n#+end_parallel"))
    (dolist (block '("#+parallel:" "#+PARALLEL: 2 :bar t" "#+red:\n#+parallel: 30% 70%"))
      (let ((latex (org-file-test--export (concat block text) 'latex)))
        (should (org-file-test--in-order-p latex "\\begin{multicols}" "\\section*{A}" "\\columnbreak" "\\section*{B}" "\\begin{verbatim}\n#+columnbreak:"
                                           "\\begin{multicols}{3}" "x" "\\columnbreak" "y" "\\end{multicols}" "\\end{multicols}"))
        (should (= 2 (s-count-matches "\\\\columnbreak" latex)))))
    ;; Sans a file-wide parallel, only the inner block's break is left; and soft columns in HTML ignore breaks.
    (should (= 1 (s-count-matches "\\\\columnbreak" (org-file-test--export (concat "#+red:" text) 'latex))))
    (should-not (string-search "\\columnbreak" (org-file-test--export (concat "#+parallel: 2" text) 'html)))))

(deftest "a file's blocks go around all beneath its title, headings and links intact; not around the title" [file-blocks]
  (org-file-test--with-blocks
   (let* ((text "#+memo: Hi :color red\n#+details: Hint\n\nSee [[#b][B]].\n\n* A\na\n* B\n:PROPERTIES:\n:CUSTOM_ID: b\n:END:\nb")
          (html (org-file-test--export text 'html)))
     (should (org-file-test--in-order-p html "<div>Hi/red" "<details" "Hint" "See <a href=\"#b\">B</a>" ">A</h2>" "<h2 id=\"b\">B</h2>" "</details>" "</div>"))
     (should-not (string-search org--file-blocks-mark html))
     (should-not (string-match-p "<p>[^<]*<\\(?:div\\|details\\)" html))
     (should (org-file-test--in-order-p (org-export-string-as (concat "#+title: T\n" text) 'html) "<h1 class=\"title\">T</h1>" "Hi/red" "</body>")))))

(deftest "a file sans such keywords, or with nil ones, exports as ever" [file-blocks]
  (should (equal (org-file-test--export "Hi." 'html) "<p>\nHi.</p>\n"))
  (dolist (backend '(html latex md))
    (should (equal (org-file-test--export "Hi." backend) (org-file-test--export "#+red: nil\n\nHi." backend)))))

(deftest "a file's block has what an element's has: switches, inherited header arguments, and heads" [file-blocks]
  (org-file-test--with-blocks
   (should (org-file-test--in-order-p (org-file-test--export "#+red: :boxed Framed\n\nHi.\n* A" 'html) "Framed" "color:red" "A</h2>"))
   (should (string-search "Memo/gold" (org-file-test--export "#+property: header-args:memo :color gold\n#+memo: t\n\nHi." 'html))))
  (let ((latex (org-export-string-as "#+parallel: 2 :bar t\n#+box: Hi\n\nHi.\n* A" 'latex)))
    (should (org-file-test--in-order-p latex "{tcolorbox}\n" "\\tcbuselibrary{breakable}" "\\begin{document}" "\\begin{multicols}{2}" "\\section{A}" "\\end{multicols}"))
    (should (string-search "\\usepackage{multicol}" latex))))

(deftest "in LaTeX, a file's blocks may break across pages; an element's stay as they were" [file-blocks]
  (dolist (block '("box: Hi" "details: Hi" "note: Hi" "highlight: pink" "red: :boxed Hi" "parallel: 2"))
    (let ((latex (org-file-test--export (format "#+%s\n\nHi.\n* A" block) 'latex)))
      (should-not (string-match-p "minipage\\|\\\\parbox" latex))
      (when (string-search "tcolorbox" latex) (should (string-search "\\begin{tcolorbox}[breakable," latex)))))
  (should-not (string-search "breakable" (org-file-test--export "Hi.\n\n#+box: Hi\nText." 'latex))))

(deftest "in Markdown, a file within a quote has “> ” on each line, and one within HTML has blank lines about it" [file-blocks]
  (require 'ox-md)
  (let ((note (org-file-test--export "#+note: Hi\n\nHi.\n\n* A\na" 'md)))
    (should (--every (string-prefix-p ">" it) (split-string note "\n" t)))
    (should (string-search "\n> # A\n" note)))
  (should (string-search "\n\nHi.\n" (org-file-test--export "#+red: t\n\nHi." 'md))))

(deftest "a block that a file cannot go within is an error naming it" [file-blocks]
  (dolist (block '("margin" "math" "image"))
    (should (string-search (format "“#+%s:”" block)
                           (cadr (should-error (org-file-test--export (format "#+%s:\n\nHi." block) 'html) :type 'user-error)))))
  (org-file-test--with-blocks
   (should (string-search "“#+hush:”" (cadr (should-error (org-file-test--export "#+hush:\n\nHi." 'html) :type 'user-error))))))

(deftest "#+graph: draws the file, each heading a node" [file-blocks]
  (require 'org-graph-block)
  (skip-unless (executable-find "dot"))
  (let ((html (org-file-test--export "#+graph: :direction right\n\n* Tea\n** Green\n* Cake" 'html)))
    (should (org-file-test--in-order-p html "<svg" "Tea"))
    (should-not (string-match-p "<h2" html))
    (dolist (it '("Green" "Cake")) (should (string-search it html)))))

(deftest "a long file within a box, or a highlight, keeps all its text in the PDF, over several pages" [file-blocks]
  (skip-unless (and (executable-find "pdflatex") (executable-find "pdftotext") (eq 0 (call-process "kpsewhich" nil nil nil "tcolorbox.sty"))))
  (let ((default-directory (file-name-as-directory (make-temp-file "osbe-file-test-" t)))
        (org-latex-pdf-process '("pdflatex -interaction nonstopmode -output-directory %o %f")))
    (unwind-protect
        (dolist (block '("box: Hi" "highlight: pink"))
          (write-region (org-export-string-as (concat "#+" block "\n\n" (mapconcat (lambda (n) (format "* S%s\nLine %sx.\n#+begin_example\nx\n#+end_example\n" n n))
                                                                                   (number-sequence 1 60) ""))
                                              'latex)
                        nil "a.tex")
          (org-latex-compile "a.tex")
          (let ((text (with-temp-buffer (call-process "pdftotext" nil t nil "a.pdf" "-") (buffer-string))))
            (should (< 2 (s-count-matches "\f" text)))
            (dolist (n (number-sequence 1 60)) (should (string-search (format "Line %sx." n) text)))))
      (delete-directory default-directory t))))
