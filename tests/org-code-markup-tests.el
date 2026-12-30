;;; org-code-markup-tests.el --- Tests for Org markup within ~code~  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(defun org-code-tests--export (org backend &optional honour)
  "Returns ORG, a line of prose, exported along BACKEND, sans its paragraph; its ~code~ honours markup if HONOUR."
  (org-special-block-extras-mode 1)
  (let ((org-code-honours-markup honour))
    (string-trim (string-trim (org-export-string-as org backend t '(:with-toc nil))) "<p>\n*" "\n*</p>")))

(deftest "~code~ honours emphasis, links, and snippets, once we opt in; and =verbatim= never does" [code]
  (pcase-dolist (`(,typed ,html ,latex)
                 '(("f *x*"                      "f <b>x</b>"                              "f \\textbf{x}")
                   ("f /a *b*/ c"                "f <i>a <b>b</b></i> c"                   "f \\emph{a \\textbf{b}} c")
                   ("*a_b & c*"                  "<b>a_b &amp; c</b>"                      "\\textbf{a\\_b \\& c}")
                   ("[[teal:][f]](x_1 < $y)"     "<span style=\"color:teal;\">f</span>(x_1 &lt; $y)" nil)
                   ("[[https://gnu.org][g]] --- h" "<a href=\"https://gnu.org\">g</a> --- h" "\\href{https://gnu.org}{g} -{}-{}- h")
                   ("a@@html:<br>@@b"            "a<br>b"                                  "ab")))
    (should (equal (format "<code>%s</code>" html) (org-code-tests--export (format "~%s~" typed) 'html t)))
    (when latex (should (equal (format "\\texttt{%s}" latex) (org-code-tests--export (format "~%s~" typed) 'latex t))))
    (dolist (backend '(html latex))
      (should (equal (org-code-tests--export (format "=%s=" typed) backend)
                     (org-code-tests--export (format "=%s=" typed) backend t)))
      ;; Without opting in, ~x~ looks as =x= does.
      (should (equal (org-code-tests--export (format "=%s=" typed) backend)
                     (org-code-tests--export (format "~%s~" typed) backend))))))

(deftest "~code~ without emphasis, links, or snippets is as it ever was, though we opt in" [code]
  (dolist (typed '("snake_case" "x^2 + y_1" "$HOME and $PATH" "\\alpha" "<<x>>" "a --- b" "a * b * c" "x|y" "[1] ++ [2]" "f(x)[^1]"))
    (dolist (backend '(html latex))
      (should (equal (org-code-tests--export (format "~%s~" typed) backend)
                     (org-code-tests--export (format "~%s~" typed) backend t))))))

(deftest "a link that leads nowhere is Org's syntax, quoted; so it's no error, and shows as typed" [code]
  (org-link-set-parameters "fussy" :export (lambda (&rest _) (string-trim nil)))
  (dolist (typed '("[[name]]" "*b* [[(name)]]" "[[#nope][x]]" "[[*Heading]]" "fussy:book:chapter"))
    (dolist (options '("" "#+options: broken-links:mark\n"))
      (should (equal (format "<code>%s</code>" typed) (org-code-tests--export (format "%s~%s~" options typed) 'html t))))))

(deftest "a <<<radio>>> target's word is no link within ~code~" [code]
  (should (string-search "<code>cat</code>" (org-code-tests--export "A <<<cat>>> is ~cat~" 'html t))))

(deftest "a file may opt in, for all its readers" [code]
  (should (safe-local-variable-p 'org-code-honours-markup t))
  (with-temp-buffer
    (insert "# -*- org-code-honours-markup: t -*-\n~f *x*~")
    (org-mode)
    (let ((enable-local-variables :safe)) (hack-local-variables))
    (should (string-search "<code>f <b>x</b></code>" (org-export-as 'html nil nil t)))))

(deftest "a title's ~code~ honours markup too, and its tab shows none" [code]
  (org-special-block-extras-mode 1)
  (let ((org-code-honours-markup t))
    (should (equal "The <code>f <b>x</b></code>" (org-title-html "The ~f *x*~")))
    (should (equal "The f x & a_b" (org-title-plain-text "The ~f *x* & a_b~"))))
  (should (equal "The f *x*" (org-title-plain-text "The ~f *x*~"))))

(provide 'org-code-markup-tests)
