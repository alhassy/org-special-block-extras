;;; org-title-markup-tests.el --- Tests for line breaks and markup in a document's title  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(defun org-title-tests--export (title backend)
  "Returns a document titled TITLE, exported along BACKEND."
  (org-special-block-extras-mode 1)
  (org-export-string-as (format "#+title: %s\nHello" title) backend))

(deftest "a \\\\ in a title is a line break, on the page and on paper" [title]
  (should (string-match-p "<h1 class=\"title\">Go <i>Ju</i> <br */?>\n<b>Cheat</b> Sheet</h1>"
                          (org-title-tests--export "Go /Ju/ \\\\ *Cheat* Sheet" 'html)))
  (should (string-search "\\title{Go \\emph{Ju} \\\\\n\\textbf{Cheat} Sheet}"
                         (org-title-tests--export "Go /Ju/ \\\\ *Cheat* Sheet" 'latex))))

(deftest "a browser's tab shows a title sans markup, whatever the markup" [title]
  (pcase-dolist (`(,title . ,tab) '(("Go /Ju/ \\\\ *Cheat* Sheet" . "Go Ju Cheat Sheet")
                                    ("The =x= of ~y~ & snake_case" . "The x of y &amp; snake_case")
                                    ("E = mc^2" . "E = mc^2")
                                    ("See [[https://gnu.org][the /GNU/]]" . "See the GNU")
                                    ("A \\alpha{} red:tea" . "A α tea")
                                    ("Plain" . "Plain")))
    (should (string-search (format "<title>%s</title>" tab) (org-title-tests--export title 'html)))))

(deftest "a title alone may be had as HTML, or as text sans markup" [title]
  (pcase-dolist (`(,title ,html ,text)
                 '(("Repls: /for all languages/ 🔁"   "Repls: <i>for all languages</i> 🔁"          "Repls: for all languages 🔁")
                   ("Repls: /for *all* languages/"    "Repls: <i>for <b>all</b> languages</i>"      "Repls: for all languages")
                   ("The ~this~ =keyword="            "The <code>this</code> <code>keyword</code>"  "The this keyword")
                   ("One @@html:<br>@@ Two"           "One <br> Two"                                "One Two")
                   ("One \\\\ Two"                    "One <br> Two"                                "One Two")
                   ("See [[https://gnu.org][*GNU*]]"  "See <b>GNU</b>"                              "See GNU")
                   ("See https://gnu.org or red:tea"  "See https://gnu.org or tea"                  "See https://gnu.org or tea")
                   ("Emacs & snake_case, and/or 1/2"  "Emacs &amp; snake_case, and/or 1/2"          "Emacs & snake_case, and/or 1/2")))
    (org-special-block-extras-mode 1)
    (should (equal html (org-title-html title)))
    (should (equal text (org-title-plain-text title)))))

(deftest "a title sans a \\\\ is left as Org parsed it" [title]
  (let ((title (org-element-parse-secondary-string "Go /Ju/" (org-element-restriction 'keyword))))
    (should (eq title (org-title-break-lines title)))))

(provide 'org-title-markup-tests)
