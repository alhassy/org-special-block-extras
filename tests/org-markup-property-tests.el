;;; org-markup-property-tests.el --- Every block honours every kind of Org markup, or none  -*- lexical-binding: t; -*-


(unless (fboundp 'using)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))
(load-file (expand-file-name "~/org-special-block-extras/lisp/org-graph-block.el"))
(load-file (expand-file-name "~/org-special-block-extras/lisp/org-smartdiagram-block.el"))

(defconst org-markup-property--kinds
  '((bold        ("*%s*")
                 "<b>%s</b>" "<B>%s</B>" "\\\\boldsymbol{%s}" "\\\\textbf{%s}")
    (italic      ("/%s/")
                 "<i>%s</i>" "<I>%s</I>" "\\\\mathit{%s}" "\\\\textit{%s}" "\\\\emph{%s}")
    (color       ("red:%s" "red:{%s}" "[[red:][%s]]" "[[red:%s]]")
                 "color:red;\">%s</span>" "<FONT COLOR=\"red\">%s</FONT>" "\\\\color{red}\\(?:\\\\text\\)?{*%s\\_>")
    (link        ("[[https://o.org][%s]]")
                 "href=\"https://o.org\"[^>]*>%s</a>" "\\\\href{https://o.org}{\\(?:\\\\text{\\)?%s}" "URL=\"https://o.org\"")
    (subscript   ("a_{%s}" "$a_{%s}$")
                 "a<sub>%s</sub>" "a<SUB>%s</SUB>" "a\\\\textsubscript{%s}" "a\\$_{%s}\\$" "\\$a_{%s}\\$" "\\\\(a_{%s}\\\\)"
                 ;; A math block's own maths, which opens with a \[ on a line of its own.
                 "\\\\\\[\n\\(?:.\\|\n\\)*a_{%s}")
    (superscript ("a^{%s}" "$a^{%s}$")
                 "a<sup>%s</sup>" "a<SUP>%s</SUP>" "a\\\\textsuperscript{%s}" "a\\$^{%s}\\$" "\\$a^{%s}\\$" "\\\\(a^{%s}\\\\)"
                 "\\\\\\[\n\\(?:.\\|\n\\)*a^{%s}")
    (code        ("~*%s*~" "~red:{%s}~" "~/%s/~" "~red:%s~")
                 "<code><\\(?:b\\|i\\|span style=\"color:red;\"\\)>%s<"
                 "<FONT FACE=\"monospace\"><\\(?:B\\|I\\|FONT COLOR=\"red\"\\)>%s<"
                 "\\\\texttt{\\$?\\\\\\(?:textbf\\|textit\\|emph\\){%s}"
                 "\\\\texttt{\\(?:\\\\begingroup\\\\color{red}%s\\|\\${\\\\color{red}\\\\text{%s}\\)")
    (maths       ("$*%s*$" "$red:{%s}$" "$/%s/$" "$red:%s$" "\\(red:{%s}\\)" "\\(*%s*\\)")
                 "\\(?:\\$\\|\\\\(\\)\\\\\\(?:boldsymbol\\|mathit\\){%s}" "\\(?:\\$\\|\\\\(\\){\\\\color{red}{?%s}"
                 ;; A label's maths is the Org it holds, as Graphviz has no maths.
                 "<B>%s</B>" "<I>%s</I>" "<FONT COLOR=\"red\">%s</FONT>")
    (keys        ("kbd:%s" "[[kbd:%s]]" "kbd:{%s}")
                 "<kbd[^>]*>%s</kbd>" "\\\\texttt{%s}" "<FONT FACE=\"monospace\">%s</FONT>")
    ;; A tip hovers in a page's <template>, or a node's tooltip; else it's a margin note.  As typed, a : or [ is before it.
    (footnote    ("%s[fn::osbetip]" "%s[fn:osbe-note]")
                 "\\(?:[>\n=\"]\\|tooltip=\"[^\"]*\\)osbetip")
    (tooltip     ("[[tooltip:%s][osbehover]]" "[[margin:%s][osbehover]]")
                 "\\(?:[>\n=\"]\\|tooltip=\"[^\"]*\\)osbehover")
    (glossary    ("doc:osbe-entry" "[[doc:osbe-entry][%s]]" "doc:{osbe-entry}")
                 "\\(?:[>\n=\"]\\|tooltip=\"[^\"]*\\)osbedocs" "Osbe Entry" "\\\\hyperref\\[[^]]*\\]{%s}"))
  "Each kind of Org markup: its NAME; its SPELLINGS, %s being a word; and the regexps, one of which finds that word
shown so in an export.")

(defconst org-markup-property--bodies
  '((tree          "+ %s :: C" html)
    (graph         "+ %s" html)
    (smartdiagram  "+ %s\n+ B" latex " :type flow")
    (documentation "%s" html " Foo :label osbe-property-foo")
    (color         "%s" html " teal"))
  "For each block whose body is no mere prose, (NAME BODY BACKEND HEADER), %s being the prose.")

(defun org-markup-property--sentence (nth)
  "Returns (SENTENCE . WORDS): a word of each kind of markup, in its NTH spelling, cyclically, the kinds in some order;
WORDS pairs each kind with its word."
  (let* ((words (--map (cons (car it) (concat "w" (apply #'string (--map (+ ?a (random 26)) (number-sequence 1 6)))))
                       org-markup-property--kinds))
         (parts (--map (format (nth (mod nth (length (cadr it))) (cadr it)) (alist-get (car it) words))
                       org-markup-property--kinds)))
    (cons (string-join (mapcar #'cdr (sort (--map (cons (random 1000) it) parts) #'car-less-than-car)) " and ") words)))

(defun org-markup-property--export (block sentence)
  "Returns the export of BLOCK, a symbol, holding SENTENCE; for a graph, its dot source, as dot itself draws the rest."
  (pcase-let* ((`(,body ,backend ,header) (or (alist-get block org-markup-property--bodies) '("%s" html "")))
               (text (string-replace "%s" sentence body))
               (page "\n#+begin_documentation Osbe Entry :label osbe-entry\nosbedocs\n#+end_documentation\n\n[fn:osbe-note] osbetip\n"))
    (if (eq block 'graph)
        (with-temp-buffer
          (org-mode)
          (insert page)
          (let ((org--docs '(("osbe-entry" "Osbe Entry" "osbedocs")))) (org--graph-raw->dot text nil)))
      (org-export-string-as (format "#+begin_%s%s\n%s\n#+end_%s\n%s%s" block (or header "") text block
                                    (if (eq block 'documentation) "\nSee doc:osbe-property-foo.\n" "") page)
                            backend t '(:with-toc nil)))))

(defun org-markup-property--honoured (block nth)
  "Returns the names of the kinds of markup that BLOCK honours, in a sentence of all of them in their NTH spelling."
  (pcase-let* ((`(,sentence . ,words) (org-markup-property--sentence nth))
               (out (org-markup-property--export block sentence))
               ;; Sans its tools, as pdftocairo is on CI, an image is its source, as typed; that honours nothing.
               (out (if (and (eq block 'image) (string-match-p "<pre class=\"example\"" out)) "" out))
               (case-fold-search nil))
    (cl-loop for (name _ . shown) in org-markup-property--kinds
             when (--some (string-match-p (string-replace "%s" (alist-get name words) it) out) shown) collect name)))

(deftest "every block honours every kind of Org markup, in ~code~ and $maths$ too, or else honours none of them" [markup]
  (random "osbe")                       ; The same sentences on each run, so a failure is one we can see again.
  (let ((org-code-honours-markup t) (all (mapcar #'car org-markup-property--kinds)) none)
    (dolist (block (cl-adjoin 'graph (cl-adjoin 'smartdiagram org--supported-blocks)))
      (dotimes (nth (-max (--map (length (cadr it)) org-markup-property--kinds)))
        (let ((honoured (org-markup-property--honoured block nth)))
          (ert-info ((format "#+begin_%s honours all but %s" block (-difference all honoured)))
            (should (member honoured (list all nil))))
          (unless honoured (cl-pushnew block none)))))
    ;; Lest a block that forgets all its markup pass: one is an image's code, and the other, a file's name.
    (should (equal (sort none #'string<) '(image showcase)))))

(defconst org-markup-property--wordless '("doc" "documentation" "palette" "toggle-details" "stutter" "parallel" "color" "spoiler")
  "Link types whose path is no word to show: a glossary's entry, cited or declared, a button, a number, a width, or a color.")

(defun org-markup-property--link-types ()
  "Returns the link types that `org-markup-link-types' lists, sans those that other tests define, as those run first on CI."
  (--filter (let ((file (symbol-file (intern (format "org--%s-link" it)) 'defun)))
              (or (assoc it org-markup-links) (and file (string-match-p "/lisp/[^/]*\\'" file))))
            (org-markup-link-types)))

(deftest "every block of prose, maths, or labels reads every link type of ours, however spelled: never as typed" [markup]
  (random "osbe")
  (dolist (block (-difference (cl-adjoin 'graph (cl-adjoin 'smartdiagram org--supported-blocks)) '(image showcase)))
    (dolist (spelling '("%s:%s" "%s:{%s}" "[[%s:%s]]" "[[%s:%s][%2$s]]"))
      (let* ((words (--map (cons it (concat "w" (apply #'string (--map (+ ?a (random 26)) (number-sequence 1 6)))))
                           (-difference (org-markup-property--link-types) '("doc" "https" "http"))))
             (out (org-markup-property--export
                   block (mapconcat (lambda (it) (format spelling (car it) (cdr it))) words
                                    ;; A node has but one URL.
                                    (if (eq block 'graph) "\n+ " " and ")))))
        (pcase-dolist (`(,type . ,word) words)
          (ert-info ((format "#+begin_%s reads not %s" block (format spelling type word)))
            (should-not (string-match-p (format "\\(?:^\\|[ >]\\)%s:{*%s\\|\\[\\[%1$s:" type word) out))
            ;; LaTeX draws no badges, as `org-make-badge' says.
            (unless (or (member type org-markup-property--wordless)
                        (and (eq block 'smartdiagram)
                             (equal "" (funcall (intern (format "org--%s-link" type)) word word 'latex))))
              (should (string-search word out)))))))))

(deftest "~code~ honours no scripts, being full of snake_case; nor does =verbatim= honour any markup" [markup]
  (let ((org-code-honours-markup t))
    (pcase-dolist (`(,org . ,typed) '(("~a_{w}~" . "a_{w}") ("~a^{w}~" . "a^{w}") ("=*w* red:{w}=" . "*w* red:{w}")))
      (should (string-search (format "<code>%s</code>" typed) (org-markup-property--export 'box org)))
      (should (string-search (format "monospace\">%s<" typed) (org-markup-property--export 'graph org))))
    ;; Code quoting a link to another node draws no arc to it.
    (should-not (string-search "->" (org-markup-property--export 'graph "~*f* [[x][y]]~")))))

(provide 'org-markup-property-tests)
;;; org-markup-property-tests.el ends here
