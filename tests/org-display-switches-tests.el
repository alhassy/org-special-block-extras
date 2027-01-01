;;; org-display-switches-tests.el --- How a block is shown: :filename, :copy, :tab, :parallel, :tile, :showcase, :highlight  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-export-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

;;; :filename

(deftest "a block's :filename puts its file name atop it, along each backend" [switches filename]
  (should (string-match-p "<div class=\"osbe-filename\"[^>]*><code>main.c</code></div>\n<div class=\"org-src-container\">"
                          (org-export-string "#+begin_src C :filename main.c :copy nil\nint x;\n#+end_src")))
  (should (string-match-p "\\\\texttt{main.c}}\\\\par\\\\nopagebreak\n\\\\begin{verbatim}"
                          (org-export-string "#+begin_src C :filename main.c\nint x;\n#+end_src" 'latex)))
  (should (string-match-p "^`main.c`"
                          (org-export-string "#+begin_src C :filename main.c\nint x;\n#+end_src" 'md))))

(deftest "a src block's :filename t names the file it tangles to; none is an error" [switches filename]
  (should (string-match-p "<code>init.el</code>"
                          (org-export-string "#+begin_src emacs-lisp :tangle ~/.emacs.d/init.el :filename t\n(x)\n#+end_src")))
  (should (string-match-p "<code>init.el</code>"
                          (org-export-string "#+PROPERTY: header-args:emacs-lisp :tangle init.el\n#+begin_src emacs-lisp :filename t\n(x)\n#+end_src")))
  (should-error (org-export-string "#+begin_src emacs-lisp :filename t\n(x)\n#+end_src") :type 'user-error))

(deftest "a src block whose code is not exported has no :filename, nor :copy" [switches filename copy]
  (let ((org-confirm-babel-evaluate nil))
    (should-not (string-match-p "osbe-filename\\|osbe-copy"
                                (org-export-string "#+begin_src emacs-lisp :filename x.el :exports results\n(+ 1 2)\n#+end_src")))))

;;; :copy

(deftest "every src and example block has a copy button in HTML, by `org-babel-default-header-args:src'" [switches copy]
  (should (string-match-p "<div class=\"osbe-copy\"[^>]*>\n<button class=\"osbe-copy-button\""
                          (org-export-string "#+begin_src haskell\nf = 1\n#+end_src")))
  (should (string-match-p "osbe-copy-button" (org-export-string "#+begin_example\nf = 1\n#+end_example")))
  (should-not (string-match-p "osbe-copy" (org-export-string "#+begin_src haskell\nf = 1\n#+end_src" 'latex)))
  (should-not (string-match-p "osbe-copy" (org-export-string "#+begin_src haskell\nf = 1\n#+end_src" 'md))))

(deftest "a copy button is turned off by :copy nil, for a block, a language, or every src block of a file" [switches copy]
  (should-not (string-match-p "osbe-copy" (org-export-string "#+begin_src haskell :copy nil\nf = 1\n#+end_src")))
  (should-not (string-match-p "osbe-copy" (org-export-string "#+PROPERTY: header-args:haskell :copy nil\n#+begin_src haskell\nf = 1\n#+end_src")))
  (should-not (string-match-p "osbe-copy" (org-export-string "#+PROPERTY: header-args:src :copy nil\n#+begin_src haskell\nf = 1\n#+end_src")))
  (should (string-match-p "osbe-copy" (org-export-string "#+begin_red :copy t\nHi\n#+end_red"))))

;;; :tab

(deftest "adjacent :tab blocks are each a titled tab, gathered into one tabset as we export; the script clicks it" [switches tab]
  (let ((html (org-export-string "#+begin_src haskell :tab t :copy nil\nf = 1\n#+end_src\n#+begin_src python :tab Python3 :copy nil\nf = 1\n#+end_src")))
    (should (equal 2 (s-count-matches "<div class=\"osbe-tab\">" html)))
    (should (equal 1 (s-count-matches "<div class=\"osbe-tabset\">" html)))
    (should (equal 1 (s-count-matches "window.osbeTabs = true" html)))
    (should-not (string-match-p "osbe:" html))
    (should (string-match-p "<div class=\"osbe-tab-title\"><strong>haskell</strong></div>" html))
    (should (string-match-p "<div class=\"osbe-tab-title\"><strong>Python3</strong></div>" html))
    (should (string-match-p "window.osbeTabs" html))))

(deftest "a link to what a hidden tab holds shows that tab first, upon a click, or as the page opens there" [switches tab]
  (let ((html (org-export-string "#+begin_src haskell :tab t\nf = 1\n#+end_src")))
    (should (string-match-p (regexp-quote "closest('a[href^=\"#\"]')") html))
    (should (string-match-p (regexp-quote "addEventListener('hashchange', function () { reveal(location.hash); })") html))
    (should (string-match-p (regexp-quote "addEventListener('load', function () { reveal(location.hash); })") html))))

(deftest "a :tab block, along LaTeX, is beneath its title in bold" [switches tab]
  (should (string-match-p "\\\\textbf{Haskell}"
                          (org-export-string "#+begin_src haskell :tab Haskell\nf = 1\n#+end_src" 'latex))))

;;; :parallel

(deftest "adjacent :parallel blocks are each a weighted column, gathered into one row as we export" [switches parallel]
  (let ((html (org-export-string "
#+begin_src haskell :parallel t :copy nil
f = 1
#+end_src
#+begin_red :parallel 2
Hi
#+end_red")))
    (should (string-match-p "<div class=\"osbe-columns\" style=\"--osbe-row-columns: 2;\">\n<div class=\"osbe-column\" style=\"--osbe-column-weight: 1;\">" html))
    (should (string-match-p "<div class=\"osbe-column\" style=\"--osbe-column-weight: 2;\">" html))
    (should-not (string-match-p "<script" html))))

(deftest "a :parallel share is N%, as a :tile's is, or a plain weight, t being 100%" [switches parallel]
  (should (equal (mapcar #'org--share '("40%" "250%" "200%" 2 t)) '(0.4 2.5 2 2 1)))
  (let ((html (org-export-string "
#+begin_red :parallel 40%
Hi
#+end_red
#+begin_blue :parallel 60%
Bye
#+end_blue")))
    (should (string-match-p "--osbe-column-weight: 0.4;" html))
    (should (string-match-p "--osbe-column-weight: 0.6;" html))))

(deftest "a paragraph between :parallel blocks parts their runs; blank lines do not" [switches parallel]
  (let ((html (org-export-string "
#+begin_red :parallel t
A
#+end_red

#+begin_red :parallel t
B
#+end_red

Between.

#+begin_red :parallel t
C
#+end_red")))
    (should (equal 2 (s-count-matches "<div class=\"osbe-columns\"" html)))
    (should (string-match-p "--osbe-row-columns: 2;" html))
    (should (string-match-p "--osbe-row-columns: 1;" html))))

(deftest "`org--runs' nests: a column's own columns make a run of their own" [switches parallel]
  (should (equal (mapcar (lambda (run) (cons (car run) (length (cdr run))))
                         (org--runs "<!--osbe:column 1 same-->
<!--osbe:column 1 same-->
<!--osbe:/column-->
<!--osbe:column 1 same-->
<!--osbe:/column-->
<!--osbe:/column-->
<!--osbe:column 1 same-->
<!--osbe:/column-->
<!--osbe:tab-->
<!--osbe:/tab-->"))
                 ;; Newest first: the tab's run, the outer pair's, and the inner pair's, closed with its parent.
                 '(("tab" . 1) ("column" . 2) ("column" . 2)))))

(deftest "adjacent :parallel blocks, along LaTeX, are minipages side by side, each its share of the row" [switches parallel]
  (let ((latex (org-export-string "
#+begin_src haskell :parallel t
f = 1
#+end_src

#+begin_src python :parallel 2
f = 1
#+end_src" 'latex)))
    (should (string-match-p (regexp-quote "\\par\\noindent\\begin{minipage}[t]{0.327\\linewidth}") latex))
    (should (string-match-p (regexp-quote "\\end{minipage}\\hfill%\n\\begin{minipage}[t]{0.653\\linewidth}") latex))
    (should (string-match-p (regexp-quote "\\end{minipage}\\par\\medskip") latex))
    (should-not (string-match-p "osbe:" latex))))

;;; :tile

(deftest "adjacent :tile blocks are each a titled tile, weighted, gathered into one row as we export" [switches tile]
  (let ((html (org-export-string "
#+begin_src haskell :tile t :copy nil
f = 1
#+end_src
#+begin_red :tile \"200% Twice as wide\"
Hi
#+end_red")))
    (should (equal 2 (s-count-matches "<div class=\"osbe-column osbe-tile\"" html)))
    (should (string-match-p "<div class=\"osbe-column osbe-tile\" style=\"--osbe-column-weight: 1;\">\n<div class=\"osbe-tile-title\"><strong>haskell</strong></div>" html))
    (should (string-match-p "<div class=\"osbe-column osbe-tile\" style=\"--osbe-column-weight: 2;\">\n<div class=\"osbe-tile-title\"><strong>Twice as wide</strong></div>" html))
    (should (string-match-p "<div class=\"osbe-columns\" style=\"--osbe-row-columns: 2;\">" html))))

(deftest "a :tile title opening with a newline opens a new row, its title trimmed" [switches tile]
  (let ((html (org-export-string "
#+begin_red :tile A
Hi
#+end_red
#+begin_red :tile \"\\n  200% C\"
Hi
#+end_red")))
    (should (string-match-p "<div class=\"osbe-column osbe-tile\" style=\"--osbe-column-weight: 1;\">" html))
    (should (string-match-p "<div class=\"osbe-column osbe-tile osbe-row-start\" style=\"--osbe-column-weight: 2;\">\n<div class=\"osbe-tile-title\"><strong>C</strong></div>" html))
    (should (equal 2 (s-count-matches "<div class=\"osbe-columns\" style=\"--osbe-row-columns: 1;\">" html)))))

(deftest "a row of many tiles widens past a narrow text column, up to the window; issue: Org's 60em squeezed three" [switches tile]
  ;; The export counts each row's columns; the style widens a row to 30em a column, past its column's 100%, ≤ 96vw.
  (let ((html (org-export-string "
#+begin_red :tile A
Hi
#+end_red
#+begin_red :tile B
Hi
#+end_red")))
    (should (string-match-p (regexp-quote "--osbe-row-columns: 2;") html))
    (should (string-match-p (regexp-quote "max(100%, min(96vw, calc(var(--osbe-row-columns, 1) * 30em)))") html))
    (should (string-match-p (regexp-quote "calc((100% - var(--osbe-row-width)) / 2)") html))))

(deftest "a :tile's spec is \"[\\n] [N%] [TITLE]\": N% its share, N/100, whose ratios alone matter" [switches tile]
  (should (equal (org--tile-spec "\n 40% Graph") '(t 0.4 "Graph")))
  (should (equal (org--tile-spec "40%Org") '(nil 0.4 "Org")))
  (should (equal (org--tile-spec "12.5%") '(nil 0.125 "")))
  (should (equal (org--tile-spec 'Org) '(nil 1 "Org")))
  (should (equal (org--tile-spec t) '(nil 1 "")))
  ;; A title opening with N% of its own escapes it by a backslash.
  (should (equal (org--tile-spec "\\40% of users") '(nil 1 "40% of users")))
  ;; Shares need not sum to 100%: 50% thrice is three equal tiles, each weight 0.5.
  (let ((html (org-export-string "
#+begin_red :tile \"50% A\"
Hi
#+end_red
#+begin_red :tile \"50% B\"
Hi
#+end_red
#+begin_red :tile \"50% C\"
Hi
#+end_red")))
    (should (equal 3 (s-count-matches "--osbe-column-weight: 0.5;" html)))))

(deftest "a :tile t block that is not a src block is untitled" [switches tile]
  (should-not (string-match-p "<div class=\"osbe-tile-title\">" (org-export-string "
#+begin_red :tile t
Hi
#+end_red"))))

(deftest "a :tile block, along LaTeX, is a box titled as the tile is, in a minipage" [switches tile]
  (should (string-match-p "\\\\begin{minipage}\\[t\\]{1.000\\\\linewidth}\n\\\\definecolor[^\n]*\\\\begin{tcolorbox}\\[title={Haskell}"
                          (org-export-string "
#+begin_src haskell :tile Haskell
f = 1
#+end_src" 'latex))))

;;; :highlight

(deftest "`org--highlighted-lines' reads numbers, ranges, and coderef labels" [switches highlight]
  (should (equal (org--highlighted-lines "2,4-6") '(2 4 5 6)))
  (should (equal (org--highlighted-lines 3) '(3)))
  (should (equal (org--highlighted-lines '(1 loop)) '(1 "loop"))))

(deftest "a block's :highlight lights each line it names, by number or by coderef label" [switches highlight]
  (let* ((org-html-htmlize-output-type nil)
         (html (org-export-string "#+begin_src C -n :highlight (1 loop) :copy nil
int tot = 1;
for (int i = 0; i != 10; i++)   (ref:loop)
   tot *= i;
#+end_src"))
         (lines (split-string html "\n")))
    (should (string-match-p "<pre style=\"position: relative;\" class=\"src src-C\">" html))
    (should (equal 2 (s-count-matches "osbe-highlight" html)))
    (should-not (string-match-p "osbe-highlight" (--first (string-match-p "tot \\*= i" it) lines)))
    (should (string-match-p "osbe-highlight" (--first (string-match-p (regexp-quote "i++") it) lines)))))

(deftest "a page with a [[(name)]] link has Org's own script that lights its coderef's line on hover" [switches highlight]
  (let ((org-html-head-include-scripts nil))
    (with-temp-buffer
      (insert "#+begin_src C\nint x;   (ref:x)\n#+end_src\nSee [[(x)]].")
      (org-mode)
      (let ((html (org-export-as 'html)))
        (should (string-match-p "function CodeHighlightOn" html))))))

;;; :showcase, of an html block

(deftest "an html block's :showcase t shows its code, then a sandboxed <iframe> running that very code" [switches showcase]
  (let ((html (org-export-string "#+begin_src html :showcase t\n<b id=\"x\">1 &lt; 2</b>\n,* Hi\n#+end_src")))
    (should (string-match "<pre class=\"src src-html\"\\(?:.\\|\n\\)*<iframe class=\"osbe-page\"[^>]* sandbox=\"\\([^\"]*\\)\"[^>]* srcdoc=\"\\([^\"]*\\)\"" html))
    (let ((sandbox (match-string 1 html)) (page (match-string 2 html)))
      (should (string-search "allow-scripts" sandbox))
      (should-not (string-search "allow-same-origin" sandbox))
      (should (string-prefix-p "<b id=\"x\">1 &lt; 2</b>\n* Hi"
                               (s-replace-all '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("&apos;" . "'") ("&amp;" . "&")) page))))))

(deftest "a :showcase html block is only its code outside HTML, and without :showcase there is no page" [switches showcase]
  (dolist (backend '(latex md))
    (let ((out (org-export-string "#+begin_src html :showcase t\n<b>Hi</b>\n#+end_src" backend)))
      (should (string-search "Hi" out))
      (should-not (string-search "iframe" out))))
  (should-not (string-search "iframe" (org-export-string "#+begin_src html\n<b>Hi</b>\n#+end_src"))))

(deftest "an html block's :showcase is its page alone for :exports results, or :showcase results, and nothing for :exports none" [switches showcase]
  (let ((org-confirm-babel-evaluate nil))
    (dolist (header '(":showcase t :exports results" ":showcase results"))
      (let ((html (org-export-string (format "#+begin_src html %s\n<b>Hi</b>\n#+end_src" header))))
        (should (string-search "osbe-page" html))
        (should-not (string-search "src-html" html))))
    (should-not (string-search "osbe-page" (org-export-string "#+begin_src html :showcase t :exports none\n<b>Hi</b>\n#+end_src")))))

(deftest "an html block's :showcase t is captioned as any showcase is, and keeps its file name" [switches showcase]
  (let ((html (org-export-string "#+begin_src html :showcase t :tangle a.html :filename t\n<b>Hi</b>\n#+end_src")))
    (should (string-match-p "We write HTML …\\(?:.\\|\n\\)*a\\.html\\(?:.\\|\n\\)*src-html\\(?:.\\|\n\\)*… and get this\\(?:.\\|\n\\)*osbe-page" html))))

;;; :log

(deftest "a block's :log t appends what it transpiles to, along the export's backend, to *Org Block Log*" [switches log]
  (when (get-buffer "*Org Block Log*") (kill-buffer "*Org Block Log*"))
  (let ((html (org-export-string "#+begin_box Lemma :log t\nHi *there*\n#+end_box")))
    (should (string-match-p "<h3>Lemma</h3>" html))
    (with-current-buffer "*Org Block Log*"
      (should (string-match-p "\\`#\\+begin_box ⟶ html, [0-9:]+\n<div style=[^\n]*<h3>Lemma</h3>\\(?:.\\|\n\\)*<b>there</b>"
                              (buffer-string))))))

(deftest "a block's :log FILE writes what it transpiles to into FILE" [switches log]
  (let ((file (make-temp-file "osbe-log")))
    (unwind-protect
        (progn (org-export-string (format "#+begin_red :log %s\nHi\n#+end_red" file) 'latex)
               (should (string-match-p "\\\\color{red}" (with-temp-buffer (insert-file-contents file) (buffer-string)))))
      (delete-file file))))

(org-deftest "C-c C-c within a :log block shows what it transpiles to, along each of `org-showcase-backends'" [switches log]
  :text "
#+begin_box Lemma :log t
Hi
#+end_box"
  :at "Hi"
  (let (shown)
    (cl-letf (((symbol-function 'display-message-or-buffer) (lambda (text &rest _) (setq shown text))))
      (should (org--block-log-cc))
      (should (string-match-p "#\\+begin_box ⟶ html\n<div[^\n]*<h3>Lemma</h3>" shown))
      (should (string-match-p "#\\+begin_box ⟶ latex\n.*tcolorbox" shown)))))

(deftest "parallel's widths over as many elements, sans #+columnbreak:, set each in its column; a src block's copy
button wraps it, yet it stays one" [parallel]
  (let ((html (org-export-string-as "#+begin_parallel 62% 38%\n#+begin_src haskell\nx\n#+end_src\n\n| a | b |\n#+end_parallel" 'html t)))
    (should (string-search "width: 62%" html))
    (should (string-search "width: 38%" html))
    (should (< (string-search "width: 38%" html) (string-search "<table" html))))
  (should (equal (org--parallel-by-elements "Words\n| a |" 2) "Words\n\n#+columnbreak:\n| a |"))
  (should-not (org--parallel-by-elements "a\n\nb\n\nc" 2))
  (should-not (org--parallel-by-elements "a\n\n#+columnbreak:\nb" 2)))
