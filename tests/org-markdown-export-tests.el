;;; org-markdown-export-tests.el --- Tests for the blocks' Markdown exports, and the bugs found en route  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-export-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))
(require 'ox-md)

(define-org-export-test "a highlight is <mark>ed in Markdown: a link's text, and a block paragraph by paragraph" [markdown]
  :input "
          #+options: toc:nil
          See [[highlight:pink][this]].

          #+begin_highlight
          One.

          Two.
          #+end_highlight"
  :to md
  :equals "See <mark>this</mark>.

<mark>One.</mark>

<mark>Two.</mark>

")

(define-org-export-test "an aligned math block is a fenced math block in Markdown, and [[NAME]] its tag, parenthesised" [markdown]
  :to md
  :input "
          #+options: toc:nil
          #+begin_math
          x &= y   blue:<<Symmetry>>
          #+end_math
          By [[Symmetry]]."
  :equals "```math
\\begin{align*}
x &= y   \\tag{$\\color{blue}{\\text{Symmetry}}$} \\label{Symmetry}
\\end{align*}
```

By (Symmetry).

")

(define-org-export-test "a box is a quote in Markdown, opening with its title in bold" [markdown]
  :input "
          #+options: toc:nil
          #+begin_box Exercise
          What is 2 + 2?
          #+end_box"
  :to md
  :equals "> **Exercise**
>
> What is 2 + 2?

")

(define-org-export-test "a remark block is a note alert in Markdown, titled by its editor, its replacement spelled out" [markdown]
  :input "
          #+options: toc:nil
          #+begin_remark Musa
          Teh cat.
          #+replacewith:
          The cat.
          #+end_remark"
  :to md
  :equals "> [!NOTE]
>
> **Musa**
>
> **Replace:** Teh cat.
>
> **With:** The cat.

")

(define-org-export-test "a proof tree is a $$ display in Markdown, since GitHub's maths knows no \\[" [markdown]
  :input "
          #+options: toc:nil
          #+begin_tree
          + MP :: q
            - p
            - p ⇒ q
          #+end_tree"
  :to md
  :equals "$$\\frac{\\displaystyle p \\qquad p \\quad⇒\\quad q}{q}[\\text{MP}]$$

           ")

(define-org-export-test "a showcase is its source as code, then its rendering, each under a bold label, in Markdown" [markdown showcase]
  :input "
          #+options: toc:nil
          #+begin_org :ignore t :showcase t
          *bold*
          #+end_org"
  :to md
  :equals "**We write Org …**

    *bold*

**… and get this**

**bold**

")

(define-org-export-test "a glossary tooltip's title is escaped plain text in Markdown, where no JavaScript runs" [markdown]
  :input "
          #+options: toc:nil
          #+begin_documentation Monoid :label mon
          A set with an associative <op> & a \"unit\".
          Really.
          #+end_documentation

          doc:mon"
  :to md
  :equals "

<abbr title=\"A set with an associative &lt;op&gt; &amp; a
&quot;unit&quot;.&#10;Really.\">Monoid</abbr>

")

(define-org-export-test "a spoiler is numbered blanks in Markdown, with the answers folded away beneath" [markdown]
  :input "
          #+options: toc:nil
          #+begin_spoiler
          ((Yusuf)) met ((Yacoub)).
          #+end_spoiler"
  :to md
  :equals "<ins>&emsp;1&emsp;</ins> met <ins>&emsp;2&emsp;</ins>.

<details><summary>Answers</summary>

1.  Yusuf
2.  Yacoub

</details>

")

(define-org-export-test "a math block is a fenced math block in Markdown, its definitions within, as GitHub forgets them between blocks" [markdown]
  :input "
          #+options: toc:nil
          #+begin_math
          \\def\\N{blue:\\mathbb{N}}
          0 \\in \\N
          #+end_math"
  :to md
  :equals "```math
\\def\\N{{\\color{blue}\\mathbb{N}}}
0 \\in \\N
```

")

;;; Bugs found en route

(define-org-call-test "a badge sans color is green, and sans logo asks for none"
  :call (org--badge-link "key|value" nil 'html)
  :returns "<img src=\"https://img.shields.io/badge/key-value-green\">")

(deftest "a tooltip's Org is exported by Org, and a docstring is shown as written: (* 25) and /etc/ stay as is" [tooltip]
  (should (equal (org--tooltip-html "A /typed/ monoid; e.g., (* 25).") "<p>\nA <i>typed</i> monoid; e.g., (* 25).</p>"))
  (should (equal (org--tooltip-html "(* 25)\nthe '/etc/passwd' <file>" :plain) "<pre>(* 25)\nthe '/etc/passwd' &lt;file&gt;</pre>")))

(deftest "a :details: section, or a details block whose title has markup, folds in Markdown; issue: the title was a “Table of Contents”" [markdown details]
  (org-special-block-extras-mode 1)
  (let ((md (org-export-string-as "See [[#old]].\n\n* Old /way/ :details:\n:PROPERTIES:\n:CUSTOM_ID: old\n:END:\n- x\n\n* New\n#+begin_details More /words/\nHidden\n#+end_details"
                                  'md t '(:with-toc nil))))
    (should-not (string-search "Table of Contents" md))
    (should (string-match-p "<summary>.*More <i>words</i></font></strong></summary>" md))
    ;; Only amid blank lines is a heading within HTML still Markdown.
    (should (string-match-p "<details[^>]*>\n<summary>\n\n<a id=\"old\"></a>\n\n# Old \\*way\\*\n\n</summary>\n\n\\(?:.\\|\n\\)*x\\(?:.\\|\n\\)*</details>" md))))

(provide 'org-markdown-export-tests)
;;; org-markdown-export-tests.el ends here
