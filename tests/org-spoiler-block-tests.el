;;; org-spoiler-block-tests.el --- Tests for the spoiler block  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(deftest "spoiler block wraps hidden text in a styled <span> for HTML."
  (let ((result (org--spoiler-block 'html "The answer is ((42))." nil)))
    (should (string-match-p "span" result))
    (should (string-match-p "42" result))))

(define-org-call-test "spoiler block produces \\fbox{\\phantom{…}} for LaTeX."
  :call (org--spoiler-block 'latex "Answer: ((x = 5))." nil)
  :returns "Answer: @@latex:\\fbox{\\phantom{x = 5}}\\footnote{x = 5}@@.
#+begin_export latex

#+end_export")

(deftest "a spoiler may wrap over many lines, but never crosses a paragraph or list item"
  (let ((spoil (lambda (text) (org--spoiler-replace (lambda (it) (format "<%s>" it)) text "((" "))"))))
    (should (equal (funcall spoil "A ((long\n  answer)) and ((b)).") "A <long\n  answer> and <b>."))
    (should (equal (funcall spoil "((open\n\nThen ((shut)).") "((open\n\nThen <shut>."))
    (should (equal (funcall spoil "+ ((open\n+ ((shut))") "+ ((open\n+ <shut>"))
    (should (equal (funcall spoil "((open\n#+begin_example\nx))\n#+end_example")
                   "((open\n#+begin_example\nx))\n#+end_example"))))

(deftest "a spoiler's phrase may have Org markup, and span two lines, in HTML"
  (let ((html (org-export-string-as "#+begin_spoiler\nIt is ((/x/ < y,\nand *z*)).\n#+end_spoiler" 'html t)))
    (should (string-match-p "<span class=\"spoiler-grey\"> <i>x</i> &lt; y,\nand <b>z</b> </span>\\." html))))

(deftest "a spoiler's link hides its phrase too, leaving no trace of the export snippets around it"
  (should (string-suffix-p "The <span class=\"spoiler-pink\"> Jupiter </span></p>\n"
                           (org-export-string-as "[[spoiler:pink][The ((Jupiter))]]" 'html t)))
  (should (equal "The \\fbox{\\phantom{Jupiter}}\\footnote{Jupiter}\n"
                 (org-export-string-as "[[spoiler:pink][The ((Jupiter))]]" 'latex t))))

(define-org-export-test "a spoiler wrapping over two lines is one numbered blank in Markdown, its answer on one line" [markdown]
  :input "
          #+options: toc:nil
          #+begin_spoiler
          He saw ((the sun
          and the moon)).
          #+end_spoiler"
  :to md
  :equals "He saw <ins>&emsp;1&emsp;</ins>.

<details><summary>Answers</summary>

1.  the sun and the moon

</details>

")

(provide 'org-spoiler-block-tests)
;;; org-spoiler-block-tests.el ends here
