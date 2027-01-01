;;; org-braced-links-tests.el --- Tests for red:{two words}  -*- lexical-binding: t; -*-

(unless (fboundp 'using)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))
(load-file (expand-file-name "~/org-special-block-extras/lisp/org-graph-block.el"))

(defun org-braced-test--html (org)
  "Returns ORG, a paragraph, as HTML, sans its <p>."
  (string-trim (org-export-string-as org 'html t '(:with-toc nil)) "<p>\n" "</p>\n?"))

(deftest "TYPE:{…} is the bracket link it abbreviates: a color's words, markup and all, or another's name" [braced-links]
  (pcase-dolist (`(,braced . ,bracketed)
                 '(("a red:{two *bold* words} b" . "a [[red:][two *bold* words]] b")
                   ("red:{x}, highlight:{y z}."  . "[[red:][x]], [[highlight:][y z]].")
                   ("red:{over\ntwo lines}"      . "[[red:][over\ntwo lines]]")
                   ("red:{a_{1} and {b}}"        . "[[red:][a_{1} and {b}]]")
                   ("kbd:{C-x s}"                . "[[kbd:C-x s]]")
                   ("*red:{b c}* d"              . "*[[red:][b c]]* d")))
    (should (equal (org-braced-test--html braced) (org-braced-test--html bracketed)))))

(deftest "a braced color may hold links, colors too, though Org's own links may not" [braced-links]
  (let ((html (org-braced-test--html "red:{roses, blue:{violets are}, [[https://o.org][Org]]}")))
    (should (string-search "<span style=\"color:blue;\">violets are</span>" html))
    (should (string-search "<a href=\"https://o.org\">Org</a></span>" html)))
  (should (string-search ">at [[file:y.org][y</a>" (org-braced-test--html "[[file:x.org][at [[file:y.org][y]] z]]"))))

(deftest "any link's words honour Org's markup, maths, and colors; yet not links that lead elsewhere" [braced-links]
  (pcase-dolist (`(,words . ,html)
                 '(("at red:abc y"         . "at <span style=\"color:red;\">abc</span> y")
                   ("blue:{a *b*} c"       . "<span style=\"color:blue;\">a <b>b</b></span> c")
                   ("red:{a blue:b}"       . "<span style=\"color:red;\">a <span style=\"color:blue;\">b</span></span>")
                   ("*a* /b/ =c= d^2"      . "<b>a</b> <i>b</i> <code>c</code> d<sup>2</sup>")
                   ("$red:x$"              . "\\({\\color{red}x}\\)")
                   ("kbd:C-x doc:map o.org" . "kbd:C-x doc:map o.org")))
    (should (equal (org-braced-test--html (format "[[https://o.org][%s]]" words))
                   (format "<a href=\"https://o.org\">%s</a>" html))))
  (should (equal (org-braced-test--html "[[red:][a blue:b c]]") (org-braced-test--html "red:{a blue:b c}"))))

(deftest "what is no braced link stays as Org has it: unclosed, escaped, another's type, code, and maths" [braced-links]
  (dolist (org '("red:{two words" "nored:{two words}" "file:{a}" "=red:{two words}=" "red: {two words}"))
    (should (equal (org-braced-test--html org)
                   (progn (org-special-block-extras-mode -1)
                          (unwind-protect (org-braced-test--html org) (org-special-block-extras-mode 1))))))
  (should (string-search "{\\color{red}{two + b}}" (org-braced-test--html "$red:{two + b}$"))))

(deftest "macros expand within a braced link, and as one" [braced-links]
  (let ((macro "#+macro: hi hello there\n"))
    (should (string-search ">oh hello there</span>" (org-braced-test--html (concat macro "red:{oh {{{hi}}}}"))))
    (should (string-search ">hello</span> there" (org-braced-test--html (concat macro "red:{{{hi}}}"))))
    (should (string-search ">hello there</span>" (org-braced-test--html (concat macro "red:{{{{hi}}}}"))))))

(deftest "a graph's labels, a tree's reasons, and ~code~ read braced links too, as they read Org's parse" [braced-links]
  (should (string-search "label=<<FONT COLOR=\"red\">two words</FONT>>" (org--graph-raw->dot "+ red:{two words}" nil)))
  (should (string-search "[\\text{${\\color{red}\\text{two words}}$}]" (org--tree-block 'html "+ red:{two words} :: C" nil)))
  (let ((org-code-honours-markup t))
    (should (string-search "<code>f <span style=\"color:red;\">two words</span></code>"
                           (org-braced-test--html "~f red:{two words}~")))))

(deftest "TYPE:c, of one character, is a link for our types alone, amid punctuation and markup too" [braced-links]
  (pcase-dolist (`(,plain . ,bracketed) '(("a red:c, b" . "a [[red:c]], b") ("*green:Δ*." . "*[[green:Δ]]*.")
                                          ("(kbd:q)" . "([[kbd:q]])") ("red:cd e" . "[[red:cd]] e")
                                          ("| red:c |" . "| [[red:c]] |") ("red:c/d" . "[[red:c/d]]")))
    (should (equal (org-braced-test--html plain) (org-braced-test--html bracketed))))
  (dolist (org '("http:x y" "file:x y" "nored:c" "red:" "red:, c"))
    (should-not (string-match-p "<a \\|<span" (org-braced-test--html org))))
  (should (string-search "{\\color{red}c}" (org-braced-test--html "$red:c$")))
  (should (string-search "label=<<FONT COLOR=\"red\">c</FONT>>" (org--graph-raw->dot "+ red:c" nil)))
  ;; With the mode off, Org's rule is as ever.
  (org-special-block-extras-mode -1)
  (unwind-protect (should (equal "a red:c" (org-braced-test--html "a red:c"))) (org-special-block-extras-mode 1)))

(deftest "in Emacs, red:c is red, as red:cd is" [braced-links]
  (with-temp-buffer
    (org-mode)
    (insert "a red:c b")
    (font-lock-ensure)
    (should (string-search "red" (format "%s" (get-text-property 7 'face))))
    (should-not (get-text-property 9 'face))
    (goto-char 7)
    (should (equal "red" (org-element-property :type (org-element-context))))))

(deftest "in Emacs, all of a braced link wears its color, not just its first word" [braced-links]
  (with-temp-buffer
    (org-mode)
    (insert "a red:{two words} b")
    (font-lock-ensure)
    (let ((red? (lambda (needle) (goto-char (point-min)) (search-forward needle)
                  (string-search "red" (format "%s" (get-text-property (1- (point)) 'face))))))
      (should (funcall red? "two"))
      (should (funcall red? "words"))
      (should-not (funcall red? "} b")))))

(provide 'org-braced-links-tests)
;;; org-braced-links-tests.el ends here
