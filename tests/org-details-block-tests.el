;;; org-details-block-tests.el --- Tests for the details block  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(define-org-call-test "details block uses \"Details\" as the default title in HTML."
  :call (org--details-block 'html "body text" nil)
  :returns "#+begin_export html
<details class=\"code-details\" style=\"padding: 1em; background-color: #e5f5e5; border-radius: 15px;
color: hsl(157 75% 20%); font-size: 0.9em; box-shadow: 0.05em 0.1em 5px 0.01em #00000057;\">
<summary><strong><font face=\"Courier\" size=\"3\" color=\"green\">Details</font></strong></summary>

#+end_export
body text
#+begin_export html

</details>
#+end_export")

(define-org-call-test "details block renders a custom title in HTML."
  :call (org--details-block 'html "content" "Spoiler")
  :returns "#+begin_export html
<details class=\"code-details\" style=\"padding: 1em; background-color: #e5f5e5; border-radius: 15px;
color: hsl(157 75% 20%); font-size: 0.9em; box-shadow: 0.05em 0.1em 5px 0.01em #00000057;\">
<summary><strong><font face=\"Courier\" size=\"3\" color=\"green\">Spoiler</font></strong></summary>

#+end_export
content
#+begin_export html

</details>
#+end_export")

(define-org-call-test "details block passes background-color through to HTML."
  :call (org--details-block 'html "content" nil :background-color "#ff0000")
  :returns "#+begin_export html
<details class=\"code-details\" style=\"padding: 1em; background-color: #ff0000; border-radius: 15px;
color: hsl(157 75% 20%); font-size: 0.9em; box-shadow: 0.05em 0.1em 5px 0.01em #00000057;\">
<summary><strong><font face=\"Courier\" size=\"3\" color=\"green\">Details</font></strong></summary>

#+end_export
content
#+begin_export html

</details>
#+end_export")

(define-org-call-test "details block produces a tcolorbox for LaTeX."
  :call (org--details-block 'latex "content" nil)
  :returns "#+begin_export latex
\\definecolor{osbe-bg}{HTML}{e5f5e5}\\colorlet{osbe-fg}{green}\\begin{quote}
\\begin{tcolorbox}[colback=osbe-bg,colframe=osbe-fg,title={Details},sharp corners,boxrule=0.4pt]

#+end_export
content
#+begin_export latex

\\end{tcolorbox}
\\end{quote}
#+end_export")

(define-org-call-test "details block renders a custom title in LaTeX."
  :call (org--details-block 'latex "content" "My Title")
  :returns "#+begin_export latex
\\definecolor{osbe-bg}{HTML}{e5f5e5}\\colorlet{osbe-fg}{green}\\begin{quote}
\\begin{tcolorbox}[colback=osbe-bg,colframe=osbe-fg,title={My Title},sharp corners,boxrule=0.4pt]

#+end_export
content
#+begin_export latex

\\end{tcolorbox}
\\end{quote}
#+end_export")


;;; src blocks with :folded

(deftest "a src block with :folded t exports inside a details block titled by its language"
  (let ((html (org-export-string "#+begin_src emacs-lisp :folded t\n(+ 1 2)\n#+end_src")))
    (should (string-match-p "<details.*\n<summary>.*>emacs-lisp</font>" html))
    ;; The code itself is still exported by Org, exactly as an unfolded src block.
    (should (string-match-p "<summary>\\(.\\|\n\\)*<pre class=\"src src-emacs-lisp\">\\(<code>\\)?(\\+ 1 2)\\(.\\|\n\\)*</details>" html))))

(deftest "a src block with :folded \"TITLE\" is titled TITLE; with :folded nil, or no :folded, it is left alone"
  (should (string-match-p ">See the code</font>"
                          (org-export-string "#+begin_src emacs-lisp :folded \"See the code\" :exports code\n(+ 1 2)\n#+end_src")))
  (should-not (string-match-p "<details" (org-export-string "#+begin_src emacs-lisp :folded nil\n(+ 1 2)\n#+end_src")))
  (should-not (string-match-p "<details" (org-export-string "#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src"))))

(deftest "a folded src block within a list item stays in that item, its switch gone from what Org sees"
  (let ((html (org-export-string "
- item
  #+begin_src emacs-lisp :folded t
  (+ 1 2)
  #+end_src
- next")))
    (should (string-match-p "<li>\\(.\\|\n\\)*item\\(.\\|\n\\)*<details\\(.\\|\n\\)*(\\+ 1 2)\\(.\\|\n\\)*</details>\\(.\\|\n\\)*</li>\n<li>next</li>" html))))

;;; toggle-details links

(define-org-export-test "a toggle-details link is a button that unfolds every details block, or folds them all" [toggle-details]
  :input "
          [[toggle-details:][Show me everything]]"
  :equals "<p>
<button onclick=\"let all = [...document.querySelectorAll('details')], open = all.some(d =>
!d.open); all.forEach(d => d.open = open);\">Show me everything</button></p>
")

(deftest "a toggle-details link is labelled “Unfold all details” by default, and exports to nothing in LaTeX" [toggle-details]
  (should (string-match-p ">Unfold all details</button>" (org-export-string "\n[[toggle-details:]]")))
  (should (equal "" (org-export-string "\n[[toggle-details:]]" 'latex))))

;;; A section tagged :details:

(require 'dom)

(defun org-details-tests--export (org &optional backend)
  "Returns the body that ORG exports to along BACKEND, HTML by default, each heading's id being its :CUSTOM_ID:."
  (org-export-string-as org (or backend 'html) t '(:with-toc 2 :section-numbers nil :html-self-link-headlines nil)))

(ert-deftest org-details-section-folds-whole-beneath-its-heading ()
  "Checks that a :details: section shows its title once, in its fold; has its subsections within; and is in the TOC."
  (let ((html (org-details-tests--export
               "* A\n:PROPERTIES:\n:CUSTOM_ID: a\n:END:\nBefore.
* Proof :details:\n:PROPERTIES:\n:CUSTOM_ID: proof\n:TITLE-COLOR: red\n:BACKGROUND-COLOR: pink\n:END:\nText.\n** Base\nInner.
* Z\nAfter.")))
    (should (s-contains? "<li><a href=\"#proof\">Proof</a>" html))
    (should (= 2 (s-count-matches "Proof" html))) ;; The TOC, and the heading.
    (should (= 1 (s-count-matches "<details" html) (s-count-matches "</details>" html)))
    (should-not (s-contains? "osbe-fold" html))
    (should (s-contains? "background-color: pink" html))
    (should (string-match-p "<summary><h2 id=\"proof\" style=\"display: inline; color: red\">Proof</h2></summary>" html))
    (pcase-let ((`(,before ,rest) (s-split "<details" html)))
      (should (s-contains? "Before." before))
      (pcase-let ((`(,fold ,after) (s-split "</details>" rest)))
        (should (s-contains? "Text." fold))
        (should (s-contains? "Inner." fold))
        (should (s-contains? "After." after))))))

(ert-deftest org-details-sections-nest ()
  "Checks that :details: sections, within one another or sans any text, are each a fold, with every tag closed in order."
  (let ((html (org-details-tests--export "* One :details:\n** Two :details:\nDeep.\n** Three\nMore.\n* Four :details:\n")))
    (should (= 3 (s-count-matches "<summary><h[23]" html)))
    (with-temp-buffer
      (insert "<x>" (replace-regexp-in-string "&[a-z]+;" "" html) "</x>")
      (let* ((dom (libxml-parse-xml-region (point-min) (point-max)))
             (folds (dom-by-tag dom 'details)))
        (should (= 3 (length folds)))
        (should (s-contains? "Deep." (dom-texts (car folds))))
        (should (s-contains? "More." (dom-texts (car folds))))))))

(ert-deftest org-details-section-too-deep-for-a-heading ()
  "Checks that a :details: section that Org exports as an item of a list is a fold within that item."
  (let ((html (org-export-string-as "* A\n** B :details:\nText.\n** C\nOther." 'html t '(:with-toc nil :headline-levels 1))))
    (should (string-match-p "<li><details[^>]*>\n<summary><a id=[^\n]*B</summary>\n[^§]*Text\\.[^§]*</details>\n</li>" html))
    (should (= 1 (s-count-matches "</details>" html)))))

(ert-deftest org-details-section-whose-heading-links-to-itself ()
  "Checks that a click on such a heading also unfolds its section, since browsers only follow the link."
  (let ((html (org-export-string-as "* A :details:\nText." 'html t '(:html-self-link-headlines t :with-toc nil))))
    (should (string-match-p "<summary onclick=\"[^\"]*this\\.parentNode\\.open[^\"]*\"><h2" html))))

(ert-deftest org-details-section-with-its-own-title-folds-its-text ()
  "Checks that a tag's title, or a :TITLE:, folds only the section's text, beneath its heading and under that title."
  (dolist (org '("* Stuck? :details_Hint:\nText.\n** Sub\nInner."
                 "* Stuck? :details:\n:PROPERTIES:\n:TITLE: Hint\n:END:\nText.\n** Sub\nInner."))
    (let ((html (org-details-tests--export org)))
      (should (string-match-p "Stuck\\?</h2>[^§]*<summary>.*Hint.*</summary>[^§]*Text\\.[^§]*</details>[^§]*Inner\\." html)))))

(ert-deftest org-details-section-whose-heading-is-ignored ()
  "Checks that the fold of an :ignore:details: section has the title, as `ox-extra' axes the heading itself."
  (let ((html (org-details-tests--export "* Aside :ignore:details:\nText.")))
    (should (string-match-p "<summary><strong>.*Aside.*</summary>[^§]*Text\\.[^§]*</details>" html))
    (should-not (s-contains? "osbe-fold" html))))

(ert-deftest org-details-section-in-latex-is-a-section ()
  "Checks that LaTeX, whose paper has no clicks, shows a :details: section as any other, its title once."
  (cl-flet ((latex (tag) ;; Sans blank lines, and the ids, which Org makes at random.
              (replace-regexp-in-string "\\(?:\\\\label{[^}]*}\\|\n\\)+" "\n"
                                        (org-details-tests--export (format "* Proof %s\nText.\n** Base\nInner." tag) 'latex))))
    (should (equal (latex ":details:") (latex "")))))

(ert-deftest org-details-section-in-markdown ()
  "Checks that Markdown has the heading, once, as the title of a <details>, whose blank lines keep both Markdown."
  (require 'ox-md)
  (let ((md (org-export-string-as "* Proof :details:\n*Text.*\n** Base\nInner.\n* Z" 'md t '(:with-toc nil))))
    (should (string-match-p "<details[^>]*>\n<summary>\n\n[^§]*# Proof\n\n</summary>\n\n[^§]*\\*\\*Text\\.\\*\\*[^§]*Inner\\.\n[^§]*\n</details>\n\n[^§]*# Z" md))
    (should (= 1 (s-count-matches "Proof" md)))))

(provide 'org-details-block-tests)
;;; org-details-block-tests.el ends here
