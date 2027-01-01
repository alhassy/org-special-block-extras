;;; org-links-tests.el --- Tests for built-in link types  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))
(unless (featurep 'org-pdf-export-tests)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-pdf-export-tests.el")))

(define-org-call-test "melpa link produces an <a> pointing to melpa.org."
  :call (org--melpa-link "some-pkg" nil 'html)
  :returns "<a href=\"https://melpa.org/#/some-pkg\"><img alt=\"MELPA\"
src=\"https://img.shields.io/badge/some--pkg-Melpa-green?logo=Gnu-Emacs\"></img></a>")

(define-org-call-test "kbd link wraps the label in <kbd> for HTML."
  :call (org--kbd-link "C-x C-s" nil 'html)
  :returns "<abbr class=\"tooltip\" tabindex=\"0\" style=\"border: none; text-decoration: none;\"><kbd
style=\"border-color: red\">C-x C-s</kbd><template><pre>C-x C-s ∷ save-buffer
Save current buffer in visited file if modified.
Variations are described below.

By default, makes the previous version into a backup file
 if previously requested or if this is the first save.
Prefixed with one C-u, marks this version
 to become a backup when the next save is done.
Prefixed with two C-u’s,
 makes the previous version into a backup file.
Prefixed with three C-u’s, marks this version
 to become a backup when the next save is done,
 and makes the previous version into a backup file.

With a numeric prefix argument of 0, never make the previous version
into a backup file.

Note that the various variables that control backups, such
as ‘version-control’, ‘backup-enable-predicate’, ‘vc-make-backup-files’,
and ‘backup-inhibited’, to name just the more popular ones, still
control whether a backup will actually be produced, even when you
invoke this command prefixed with two or three C-u’s.

If a file’s name is FOO, the names of its numbered backup versions are
 FOO.~i~ for various integers i.  A non-numbered backup file is called FOO~.
Numeric backups (rather than FOO~) will be made if value of
 ‘version-control’ is not the atom ‘never’ and either there are already
 numeric versions of the file being backed up, or ‘version-control’ is
 non-nil.
We don’t want excessive versions piling up, so there are variables
 ‘kept-old-versions’, which tells Emacs how many oldest versions to keep,
 and ‘kept-new-versions’, which tells how many newest versions to keep.
 Defaults are 2 old versions and 2 new.
‘dired-kept-versions’ controls Dired’s clean-directory (.) command.
If ‘delete-old-versions’ is nil, system will query user
 before trimming versions.  Otherwise it does it silently.

If ‘vc-make-backup-files’ is nil, which is the default,
 no backup files are made for files managed by version control.
 (This is because the version control system itself records previous versions.)

See the subroutine ‘basic-save-buffer’ for more information.

(fn &amp;optional ARG)</pre></template></abbr>")

(define-org-call-test "kbd link uses \\texttt for LaTeX."
  :call (org--kbd-link "C-x_C-s" nil 'latex)
  :returns "\\texttt{C-x C-s}")

(define-org-call-test "badge link produces a shields.io img tag for HTML."
  :call (org--badge-link "key|value|blue" nil 'html)
  :returns "<img src=\"https://img.shields.io/badge/key-value-blue\">")

(deftest "a badge's parts may be given by name, its description being its value"
  (should (equal (org--badge-link "key :color blue" "value" 'html) (org--badge-link "key|value|blue" nil 'html)))
  (should (equal (org--badge-link "key :value value :color blue :url https://x.org :logo gnu" nil 'html)
                 (org--badge-link "key|value|blue|https://x.org|gnu" nil 'html)))
  (should (equal (org--badge-link "key" "<b>R</b> &amp; D" 'html) (org--badge-link "key|R & D" nil 'html)))
  ;; A label of positional parts says it all, so its description is ignored, as ever.
  (should (equal (org--badge-link "key|value" "other" 'html) (org--badge-link "key|value" nil 'html))))

(define-org-call-test "badge link trims, then URL-encodes, its color."
  :call (org--badge-link "key|value| my color" nil 'html)
  :returns "<img src=\"https://img.shields.io/badge/key-value-my%20color\">")

(define-org-call-test "melpa-downloads link shows MELPA's live count, and links to the package's page."
  :call (org--melpa-downloads-link "some-pkg" nil 'html)
  :returns "<a href=\"https://melpa.org/#/some-pkg\"><img alt=\"MELPA downloads\" src=\"https://img.shields.io/badge/dynamic/json?url=https%3A%2F%2Fmelpa.org%2Fdownload_counts.json&amp;query=%24%5B%22some-pkg%22%5D&amp;label=MELPA%20downloads&amp;style=social&amp;logo=gnuemacs\"></a>")

(defun org-test--badge-latex-boxes (latex)
  "Returns the (BACKGROUND INK TEXT) of each box of a badge's LATEX."
  (mapcar #'cdr (s-match-strings-all "\\\\colorbox\\[HTML\\]{\\(.\\{6\\}\\)}{\\\\textcolor\\[HTML\\]{\\(.\\{6\\}\\)}{\\\\strut \\(.*?\\)}}" latex)))

(deftest "in LaTeX, a badge is drawn: its key on grey, beside its value on its color, all a link; as in HTML, however given" [badge]
  (pcase-dolist (`(,label ,description . ,boxes)
                 '(("key|value|blue" nil ("555555" "FFFFFF" "key") ("007EC6" "FFFFFF" "value"))
                   ("key :color blue" "value" ("555555" "FFFFFF" "key") ("007EC6" "FFFFFF" "value"))
                   ("key|value" "other" ("555555" "FFFFFF" "key") ("97CA00" "FFFFFF" "value"))
                   ;; A key, or value, may be missing; a bright color has dark ink; and LaTeX's own characters are escaped.
                   ("|value|#ff0" nil ("FFFF00" "333333" "value"))
                   ("key" nil ("555555" "FFFFFF" "key") ("97CA00" "FFFFFF" ""))
                   ("a_b__c|100%|navy" nil ("555555" "FFFFFF" "a b\\_c") ("000080" "FFFFFF" "100\\%"))
                   ("key|value|no such color" nil ("555555" "FFFFFF" "key") ("9F9F9F" "FFFFFF" "value"))))
    (should (equal (org-test--badge-latex-boxes (org--badge-link label description 'latex)) boxes)))
  ;; A description is exported already, so its markup stays.
  (should (s-contains? "\\strut \\textbf{R} \\& D}" (org--badge-link "key" "\\textbf{R} \\& D" 'latex)))
  (should (s-prefix? "\\href{https://x.org/?a=1\\&b=\\%20\\#c}{" (org--badge-link "key|value|red|https://x.org/?a=1&b=%20#c" nil 'latex)))
  ;; A count is live, so paper names what is counted.
  (let ((stars (org--github-stars-link "me/it" nil 'latex)))
    (should (s-prefix? "\\href{https://github.com/me/it}{" stars))
    (should (equal (mapcar #'caddr (org-test--badge-latex-boxes stars)) '("github stars" "me/it"))))
  (should (equal (mapcar #'caddr (org-test--badge-latex-boxes (org--melpa-link "some-pkg" nil 'latex))) '("some-pkg" "Melpa"))))

(deftest "a PDF of badges, amid prose, a heading, and a table, compiles without loading xcolor ourselves" [badge pdf]
  (skip-unless (and (executable-find "latexmk") (executable-find "lualatex")))
  (should-not (org-pdf-test--compile-org "badges" #'org-latex-export-to-latex "
#+latex_compiler: lualatex
* A heading badge:key|value|blue
Amid prose, [[badge:key :color #ff0 :url https://x.org/?a=1&b=%20#c][*R* & D]], and tweet:https://alhassy.com.
| melpa:some-pkg | github-stars:me/it |
")))

(deftest "doc link wraps the label in an <abbr> tooltip for HTML."
  (let ((org--docs nil)
        (org--docs-from-libraries nil)
        (org--docs-actually-used nil))
    (org-docs-set "testword" "Test Word" "A made-up glossary entry.")
    (let ((result (org--doc-link "testword" nil 'html)))
      (should (string-match-p "<abbr" result))
      (should (string-match-p "Test Word" result)))))

;;; Within Emacs, and the LaTeX glossary

(org-deftest "the badge link's tooltip names each part of its label"
  :text "See badge:key|value|blue here."
  (let ((tooltip (funcall (org-link-get-parameter "badge" :help-echo) nil nil 7)))
    (should (s-contains-p "Key    : key" tooltip))
    (should (s-contains-p "Color : blue" tooltip))))

(deftest "in HTML, <<X>> is a visible permalink #X to itself, which [[X]] reaches; sans the mode, it is Org's own" [target]
  (org-special-block-extras-mode 1)
  (let ((html (org-export-string "\n<<Euler's lemma>> Shake hands.\n\nSee [[Euler's lemma]]." 'html)))
    (should (s-contains-p "<a class=\"anchor\" id=\"Euler's-lemma\" href=\"#Euler's-lemma\"" html))
    (should (s-contains-p "<svg" html))
    (should (s-contains-p "See <a href=\"#Euler's-lemma\">" html)))
  (unwind-protect
      (progn (org-special-block-extras-mode -1)
             ;; Org's own exporter, as ours turns the mode on.
             (should-not (s-contains-p "anchor" (org-export-string-as "\n<<lemma>> Shake hands." 'html t))))
    (org-special-block-extras-mode 1)))

(define-org-export-test "a <<<X>>> radio target keeps Org's look, yet its id, and each mention's href, is X" [target]
  :input "
          A <<<monoid>>> is neat; every monoid is."
  :equals "<p>
A <a id=\"monoid\">monoid</a> is neat; every <a href=\"#monoid\">monoid</a> is.</p>
")

(deftest "#+html_export_style: THEME sets up THEME's look, at export; an unknown THEME is an error naming the known ones"
  (should (s-contains-p "notes.css" (org-export-string-as "#+html_export_style: rose\nHello." 'html)))
  (should-not (s-contains-p "notes.css" (org-export-string-as "Hello." 'html)))
  (should (string-match-p "∉ (random .*rose" (cadr (should-error (org-export-string-as "#+html_export_style: nope\nHi." 'html))))))

(deftest "a LaTeX glossary entry refers back to where its doc link declared it"
  (let ((org--docs '(("cat" "Category Theory" "Typed composition.")))
        (org--docs-from-libraries nil)
        (org--docs-actually-used nil))
    (let ((citation (org--doc-link "cat" nil 'latex))
          (glossary (org--docs-glossary #'ignore '(keyword (:key "PRINT_GLOSSARY")) nil
                                        (list :back-end (org-export-get-backend 'latex)))))
      (should (s-contains-p "\\label{o-glossary-declaration-site-cat}" citation))
      (should (s-contains-p "\\pageref{o-glossary-declaration-site-cat}" glossary))
      (should (s-contains-p "\\hyperref[o-glossary-cat]" citation))
      (should (s-contains-p "\\label{o-glossary-cat}" glossary)))))

;;; kbd: links, as displayed in Emacs

(defun org-links-tests--displayed ()
  "The current buffer's text as Emacs displays it: each string-valued `display' property in place of the text it covers."
  (let ((shown "") (pos (point-min)))
    (while (< pos (point-max))
      (let ((display (get-text-property pos 'display))
            (next (next-single-property-change pos 'display nil (point-max))))
        (setq shown (concat shown (if (stringp display) display (buffer-substring-no-properties pos next)))
              pos next)))
    shown))

(org-deftest "kbd: links, in every format, display in Emacs as 〔KEYS〕, sans markup and underscores" [kbd]
  :text "Save with kbd:C-x_C-s, visit with [[kbd:C-x C-f]], run with <kbd: C-c C-c>, learn with [[kbd:C-h t][the tutorial]]."
  (font-lock-ensure)
  (should (equal (org-links-tests--displayed)
                 "Save with 〔C-x C-s〕, visit with 〔C-x C-f〕, run with 〔C-c C-c〕, learn with 〔C-h t〕.")))

(org-deftest "a kbd: link edited into plain text loses its 〔KEYS〕 display" [kbd]
  :text "
Save with kbd:C-x_C-s, often."
  (org-special-block-extras-mode 1)
  (font-lock-ensure)
  (search-forward "kbd:C-x_C-s")
  (replace-match "the menu")
  (font-lock-ensure)
  (should (equal (org-links-tests--displayed) "
Save with the menu, often.")))

(deftest "clicking a kbd: link runs its keys, once confirmed" [kbd]
  (let (ran asked)
    (cl-letf (((symbol-function 'execute-kbd-macro) (lambda (keys) (setq ran keys))))
      (let ((org-link-elisp-confirm-function (lambda (prompt) (setq asked prompt) t)))
        (funcall (org-link-get-parameter "kbd" :follow) "C-x_3" nil))
      (should (equal asked "Run the keys “C-x 3”? "))
      (should (equal ran (read-kbd-macro "C-x 3")))
      ;; Declined, nothing runs.
      (setq ran nil)
      (let ((org-link-elisp-confirm-function (lambda (_) nil)))
        (funcall (org-link-get-parameter "kbd" :follow) "C-x_3" nil))
      (should-not ran))))

(deftest "undoing our display strings leaves foreign display properties be, such as an aligned table's" [kbd]
  (with-temp-buffer
    (insert "| a | b |")
    (put-text-property 1 2 'display '(space :relative-width 1))
    (org--undisplay (point-min) (point-max))
    (should (equal (get-text-property 1 'display) '(space :relative-width 1)))))

(deftest "the tooltips' CSS and JS are inlined in the HTML head, so a page fetches nothing for them; issue #53" [tooltip]
  (should (s-contains-p ".tooltip-box" (org--tooltip-html-head)))
  (should (s-contains-p "addEventListener('click'" (org--tooltip-html-head)))
  (should-not (string-match-p "<script[^>]* src=\\|<link " (org--tooltip-html-head))))

(deftest "a long tip scrolls within a box of bounded height, rather than running off the screen" [tooltip]
  (should (string-match-p "\\.tooltip-box {[^}]*max-height:[^}]*overflow-y: auto" (org--tooltip-html-head))))

(deftest "a package lacking the tooltips' files reads them from where we fetched them once, else warns; issue #62" [tooltip]
  (let* ((empty (make-temp-file "osbe-package" t))
         (org-special-block-tooltip-cache-directory (file-name-as-directory (make-temp-file "osbe-cache" t)))
         (org--tooltip-files-directory empty))
    (with-temp-file (expand-file-name "tooltips.css" org-special-block-tooltip-cache-directory) (insert ".tooltip-box {}"))
    (should (equal (org--tooltip-file "tooltips.css") ".tooltip-box {}"))
    ;; A batch Emacs asks nothing; it warns, and the page goes sans script.
    (should (equal (org--tooltip-file "tooltips.js") ""))))

(deftest "a page's head holds the tooltips' CSS and JS once, however many tooltips, and exports leave org-html-head-extra be; issue #45" [tooltip]
  (let ((head-extra org-html-head-extra)
        (page (lambda () (org-export-string-as "
#+title: Tooltips
Press kbd:C-x_C-s, then [[tooltip:A hint][this]], then [[tooltip:Another][that]]." 'html))))
    (funcall page)
    (let ((html (funcall page)))
      (should (= 1 (s-count-matches "<script" html)))
      (should (= 1 (s-count-matches (regexp-quote ".tooltip-box {") html))))
    (should (equal head-extra org-html-head-extra))))

(provide 'org-links-tests)
;;; org-links-tests.el ends here
