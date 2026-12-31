;;; org-parallel-block-tests.el --- Tests for the parallel block  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(define-org-call-test "parallel block produces a multi-column CSS div for HTML."
  :call (org--parallel-block 'html "col1\n#+columnbreak:\ncol2" "2")
  :returns "#+begin_export html
<div style=\"column-count: 2;\">
#+end_export
col1
#+columnbreak:
col2
#+begin_export html
</div>
#+end_export")

(define-org-call-test "parallel block includes a column rule when :bar is set."
  :call (org--parallel-block 'html "text" "2" :bar "solid")
  :returns "#+begin_export html
<div style=\"column-count: 2; column-rule: 1px solid solid;\">
#+end_export
text
#+begin_export html
</div>
#+end_export")

(define-org-call-test "parallel block omits the column rule when :bar is nil."
  :call (org--parallel-block 'html "text" "2" :bar nil)
  :returns "#+begin_export html
<div style=\"column-count: 2;\">
#+end_export
text
#+begin_export html
</div>
#+end_export")

(define-org-call-test "parallel block uses the multicols environment for LaTeX."
  :call (org--parallel-block 'latex "text" "2")
  :returns "#+begin_export latex
\\par \\begin{minipage}[t]{\\linewidth}
\\setlength{\\columnseprule}{0 pt}
\\begin{multicols}{2}

#+end_export
text
#+begin_export latex

\\end{multicols}\\end{minipage}
#+end_export")

(define-org-call-test "parallel block converts #+columnbreak: to \\columnbreak in LaTeX."
  :call (org--parallel-block 'latex "a\n#+columnbreak:\nb" "2")
  :returns "#+begin_export latex
\\par \\begin{minipage}[t]{\\linewidth}
\\setlength{\\columnseprule}{0 pt}
\\begin{multicols}{2}

#+end_export
a
\\par\\columnbreak
b
#+begin_export latex

\\end{multicols}\\end{minipage}
#+end_export")

;;; Hard columns

(deftest "parallel block's hard columns break only at whole #+columnbreak: lines, not at mentions of them"
  (let ((html (org--parallel-block 'html "Use ~#+columnbreak:~ here.\n#+columnbreak:\nRight." "50% 50%")))
    (should (s-contains-p "~#+columnbreak:~" html))
    (should (= 1 (s-count-matches "@@html:</div>" html)))
    (should-not (s-contains-p "width: nil" html))))

(deftest "parallel block treats any non-numeric widths as hard columns, such as 5em 20px"
  (should (s-contains-p "width: 5em" (org--parallel-block 'html "a\n#+columnbreak:\nb" "5em 20px"))))

(deftest "parallel block closes the column of a single hard width"
  (let ((html (org--parallel-block 'html "a" "100%")))
    (should (= (s-count-matches "<div" html) (s-count-matches "</div>" html)))))

(deftest "parallel block gives LaTeX the number of hard columns, never their widths"
  (should (s-contains-p "\\begin{multicols}{3}" (org--parallel-block 'latex "a" "25% 50% 25%"))))

(deftest "parallel block exports to beamer as it does to LaTeX, since beamer derives from it"
  (require 'ox-beamer)
  (should (s-contains-p "\\begin{multicols}{2}"
                        (org-export-string "
#+begin_parallel 2 :bar t
Left
#+columnbreak:
Right
#+end_parallel" 'beamer))))

(deftest "a backend derived from HTML, as org-reveal's is, gets the HTML of blocks and links; issue #44" [parallel]
  (org-export-define-derived-backend 'osbe-test-reveal 'html)
  (let ((html (org-export-string "
#+begin_parallel
[[color:orange][Are you excited to learn some Lisp?]] [[blue:Yes!]]

Pop-quiz: How does doc:apply work?
#+end_parallel" 'osbe-test-reveal)))
    (should (s-contains-p "<div style=\"column-count: 2;\">" html))
    (should (s-contains-p "<span style=\"color:orange;\">Are you excited to learn some Lisp?</span>" html))
    (should (s-contains-p "<abbr class=\"tooltip\" tabindex=\"0\">apply<template>" html))))

(deftest "a #+columnbreak: hugged by words breaks the column right there, in a PDF; issue: the next column's words ran on" [parallel]
  (skip-unless (and (executable-find "pdflatex") (executable-find "pdftotext")))
  (let* ((dir (make-temp-file "osbe-parallel" t)) (default-directory (file-name-as-directory dir))
         (org-export-use-babel nil))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (org-special-block-extras-mode 1)
          (insert "#+begin_parallel 3\nleft words\n#+columnbreak:\nmiddle words\n#+columnbreak:\nright words\n#+end_parallel")
          (write-region (org-export-as 'latex) nil "x.tex" nil 'quiet)
          (call-process "pdflatex" nil nil nil "-interaction" "nonstopmode" "x.tex")
          (should (string-match-p "left words   +middle words   +right words"
                                  (shell-command-to-string "pdftotext -layout x.pdf -"))))
      (delete-directory dir t))))

(provide 'org-parallel-block-tests)
;;; org-parallel-block-tests.el ends here
