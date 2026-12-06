;;; org-display-switches.el --- Switches for how a block is shown: :filename, :copy, :tab, :parallel, :tile, :highlight, :log  -*- lexical-binding: t; -*-

;; Copyright (c) 2021 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 26.11.14
;; Package-Requires: ((s "1.13.1") (dash "2.18.1") (emacs "28.2") (org "9.8"))
;; Keywords: org, blocks, convenience
;; URL: https://alhassy.com/org-special-block-extras

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Switches, as `org-defswitch' makes them, for how a block looks ---or, by :log, what it transpiles to:
;;
;;     #+begin_src emacs-lisp :tangle init.el :filename t :highlight "2"   ;; Titled init.el, its 2nd line lit
;;     #+begin_src haskell :tab t   …   #+begin_src python :tab t           ;; One tabset of two languages
;;     #+begin_src haskell :parallel t   …   #+begin_src python :parallel t ;; Two columns, side by side
;;     #+begin_src org :tile Org   …   #+begin_math :tile Math             ;; Two titled tiles, side by side
;;
;; Every src and example block has :copy t by default, a button copying its text in HTML; see
;; `org-babel-default-header-args:src'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'dash)
(require 's)
(require 'json)
(require 'org)
(require 'ox)
(require 'org-block-switches)
(require 'org-block-export)
(require 'org-defblock)
(require 'org-demo)

(declare-function org--box-block "org-box-block")

;;;; :filename

(org-defswitch :filename (file &key render contents backend)
  "The result, beneath FILE, its file name; for a src block's :filename t, the file it tangles to.
In HTML, a tab atop the block; in LaTeX, a small typewriter line; in Markdown, a line of code."
  :values (("t" "a src block's: the file it tangles to")
           ("main.c" "a name of your own"))
  :depth -40
  (let ((name (org--export-inline (format "~%s~" file) backend))
        (block (funcall render contents)))
    (cond ((org-export-markdown-p) (format "~%s~\n%s" file block))
          ((eq backend 'html)
           (format "#+begin_export html\n<div class=\"osbe-filename\" style=\"%s\">%s</div>\n#+end_export\n%s"
                   (concat "display: inline-block; font-size: 0.85em; padding: 0.1em 0.8em; margin-bottom: -0.6em;"
                           " border-radius: 6px 6px 0 0; background-color: #f0f0f0; border: 1px solid #ddd;")
                   name block))
          ((eq backend 'latex) (format "#+begin_export latex\n\\noindent{\\small %s}\\par\\nopagebreak\n#+end_export\n%s"
                                       name block))
          (t block))))

;;;; :copy

(defvar org-babel-default-header-args:src '((:copy . t))
  "The header arguments every src block inherits, whatever its language; e.g., a copy button.
So #+PROPERTY: header-args:src :copy nil turns the button off, for a whole file.
They are weaker than the language's own, `org-babel-default-header-args:LANG'; see `org--block-header-args'.")

(defvar org-babel-default-header-args:example '((:copy . t))
  "The header arguments every example block inherits; e.g., a copy button, as src blocks have.")

(defconst org--copy-button-script
  (concat "var p = this.parentElement.querySelector('pre') || this.parentElement, c = p.cloneNode(true);"
          " c.querySelectorAll('.linenr').forEach(function (n) { n.remove(); });"
          " var b = this; navigator.clipboard.writeText(c.textContent.replace(/\\n$/, '')).then(function () {"
          " b.textContent = 'Copied!'; setTimeout(function () { b.textContent = 'Copy'; }, 1500); });")
  "The JavaScript a :copy button runs when clicked: it copies its block's text, sans line numbers, and says so.")

(org-defswitch :copy (_ &key render contents backend)
  "The result, with a button, in HTML, that copies its text ---a src block's code, sans line numbers.
Other backends, Markdown included, have no buttons, so they get the block as ever."
  :values (("t" "a copy button, in HTML")
           ("nil" "none, though src blocks have one by default"))
  :depth -30
  (if (or (not (eq backend 'html)) (org-export-markdown-p)) (funcall render contents)
    (format (concat "#+begin_export html\n<div class=\"osbe-copy\" style=\"position: relative;\">\n"
                    "<button class=\"osbe-copy-button\" type=\"button\" aria-label=\"Copy to clipboard\" style=\"%s\""
                    " onclick=\"%s\">Copy</button>\n#+end_export\n%s\n#+begin_export html\n</div>\n#+end_export")
            (concat "position: absolute; top: 0.4em; right: 0.4em; z-index: 1; font-size: 0.75em; cursor: pointer;"
                    " padding: 0.1em 0.6em; border-radius: 4px; border: 1px solid #ccc; background: #fafafa; opacity: 0.8;")
            org--copy-button-script
            (funcall render contents))))

;;;; :tab

(defconst org--tab-style "
.osbe-tabs {
  display: flex; flex-wrap: wrap; gap: 0.25em; margin-top: 1em;
  border-bottom: 1px solid rgba(127,127,127,0.45);
}
.osbe-tabs [role=tab] {
  font: inherit; padding: 0.35em 1em; margin-bottom: -1px; cursor: pointer;
  border: 1px solid transparent; border-bottom: none; border-radius: 6px 6px 0 0;
  background: rgba(127,127,127,0.12); color: inherit; opacity: 0.75;
}
.osbe-tabs [role=tab]:hover { opacity: 1; background: rgba(127,127,127,0.2); }
.osbe-tabs [role=tab]:focus-visible { outline: 2px solid Highlight; outline-offset: -2px; }
.osbe-tabs [role=tab][aria-selected=true] {
  opacity: 1; font-weight: bold; background: Canvas;
  border-color: rgba(127,127,127,0.45); border-bottom: 1px solid Canvas;
}
.osbe-tab[role=tabpanel] {
  border: 1px solid rgba(127,127,127,0.45); border-top: none;
  border-radius: 0 0 6px 6px; padding: 0.25em 0.75em; margin-bottom: 1em;
}
.osbe-tab[role=tabpanel] pre { margin: 0.5em 0; }
"
  "The CSS of a tabset: tabs atop a rule, the selected one raised and joined to its bordered panel, as tabs look
everywhere; in the page's own colors, `Canvas' and translucent greys, so a dark page suits it too.")

(defconst org--adjacent-runs-script "
  function runs (cls, gather) {
    document.querySelectorAll('.' + cls).forEach(function (t) {
      if (t['osbe ' + cls]) return;
      var group = [t], n = t.nextElementSibling;
      while (n && n.classList.contains(cls)) { group.push(n); n = n.nextElementSibling; }
      group.forEach(function (p) { p['osbe ' + cls] = true; });
      gather(group);
    });
  }"
  "The JavaScript function runs(cls, gather), which calls gather on each run of adjacent elements of class cls, once;
`org--tab-script' makes each run a tabset, and `org--columns-script' a row of columns.")

(defconst org--tab-script
  (format "<script>
(function () {
  if (window.osbeTabs) return;
  window.osbeTabs = true;
  var style = document.createElement('style');
  style.textContent = %s;
  document.head.appendChild(style);%s
  function tabs () {
    runs('osbe-tab', function (group) {
      var t = group[0];
      var bar = document.createElement('div');
      bar.className = 'osbe-tabs';
      bar.setAttribute('role', 'tablist');
      t.parentNode.insertBefore(bar, t);
      function select (i) {
        group.forEach(function (p, j) {
          p.hidden = i !== j;
          bar.children[j].setAttribute('aria-selected', i === j);
          bar.children[j].tabIndex = i === j ? 0 : -1;
        });
      }
      group.forEach(function (panel, i) {
        panel.setAttribute('role', 'tabpanel');
        var title = panel.querySelector('.osbe-tab-title');
        title.style.display = 'none';
        var b = document.createElement('button');
        b.type = 'button';
        b.setAttribute('role', 'tab');
        b.innerHTML = (title.querySelector('strong') || title).innerHTML;
        b.onclick = function () { select(i); };
        // The arrow keys move between tabs, Home and End to the first and last, as the WAI-ARIA tabs pattern says.
        b.onkeydown = function (e) {
          var k = {ArrowRight: i + 1, ArrowLeft: i - 1, Home: 0, End: group.length - 1}[e.key];
          if (k === undefined) return;
          e.preventDefault();
          k = (k + group.length) %% group.length;
          select(k);
          bar.children[k].focus();
        };
        bar.appendChild(b);
      });
      select(0);
    });
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', tabs); else tabs();
})();
</script>" (json-encode org--tab-style) org--adjacent-runs-script)
  "The JavaScript that gathers each run of adjacent :tab blocks into one tabset, styled by `org--tab-style'; sans it,
each is shown titled.")

(org-defswitch :tab (title &key render contents backend)
  "The result as one tab, TITLE, of the tabset that adjacent :tab blocks make; for a src block's :tab t, its language.
  #+begin_src haskell :tab t  …  #+begin_src python :tab t  ⇒  one tabset, Haskell and Python
In HTML, a tabset, by `org--tab-script'; elsewhere, Markdown included, each block beneath its TITLE in bold."
  :values (("t" "a src block's: titled by its language")
           ("Haskell" "a title of your own"))
  :depth -65
  (let ((block (funcall render contents))
        (title (format "%s" title)))
    (if (and (eq backend 'html) (not (org-export-markdown-p)))
        (format (concat "#+begin_export html\n<div class=\"osbe-tab\">\n<div class=\"osbe-tab-title\"><strong>%s</strong></div>\n"
                        "%s\n#+end_export\n%s\n#+begin_export html\n</div>\n#+end_export")
                (org--export-inline title backend) org--tab-script block)
      (format "*%s*\n%s" title block))))

;;;; :parallel and :tile ---adjacent blocks, side by side

(defconst org--columns-style "
.osbe-columns {
  display: flex; flex-wrap: wrap; gap: 1em; align-items: stretch;
  --osbe-row-width: max(100%, min(96vw, calc(var(--osbe-row-columns, 1) * 30em)));
  width: var(--osbe-row-width); margin: 1em 0 1em calc((100% - var(--osbe-row-width)) / 2);
}
.osbe-columns > .osbe-column { flex: var(--osbe-column-weight, 1) 1 0; min-width: min(18em, 100%); margin: 0; }
.osbe-tile {
  box-sizing: border-box; padding: 0.5em 1em; margin: 1em 0; overflow-x: auto;
  border: 1px solid rgba(127,127,127,0.45); border-radius: 10px;
}
.osbe-tile-title { font-size: 1.15em; margin-bottom: 0.25em; }
.osbe-tile pre { margin: 0.5em 0; }
"
  "The CSS of a row of columns: each its --osbe-column-weight's share of the width, wrapping beneath one another on
a narrow page; a tile's a bordered card, in translucent greys, so a dark page suits it too.  A row of many columns,
--osbe-row-columns as `org--columns-script' counts them, would squeeze each below 30em in a narrow text column, as
Org's own 60em one is; so it widens past that column, up to 96vw, centred upon it, while a row that fits is as wide
as its column, no wider.")

(defconst org--columns-script
  (format "<script>
(function () {
  if (window.osbeColumns) return;
  window.osbeColumns = true;
  var style = document.createElement('style');
  style.textContent = %s;
  document.head.appendChild(style);%s
  function columns () {
    runs('osbe-column', function (group) {
      var row, at = group[0];
      group.forEach(function (column, i) {
        if (i === 0 || column.classList.contains('osbe-row-start')) {
          row = document.createElement('div');
          row.className = 'osbe-columns';
          at.parentNode.insertBefore(row, at);
        }
        at = column.nextElementSibling;
        row.appendChild(column);
        row.style.setProperty('--osbe-row-columns', row.children.length);
      });
    });
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', columns); else columns();
})();
</script>" (json-encode org--columns-style) org--adjacent-runs-script)
  "The JavaScript that gathers each run of adjacent :parallel and :tile blocks into one row, styled by
`org--columns-style', or into rows, one beneath another, each opening at a column of class osbe-row-start; sans it,
each is shown in turn, one beneath another.")

(defun org--column (weight class heading block)
  "Returns BLOCK, an Org rendering, as an HTML column of the given WEIGHT, its div of CLASS opening with HEADING's HTML."
  (format (concat "#+begin_export html\n<div class=\"%s\" style=\"--osbe-column-weight: %s;\">\n%s%s\n"
                  "#+end_export\n%s\n#+begin_export html\n</div>\n#+end_export")
          class weight heading org--columns-script block))

(org-defswitch :parallel (weight &key render contents backend)
  "The result as one column of the row that adjacent :parallel blocks make, its share of the row's width WEIGHT;
:parallel t is a weight of 1.  As the parallel block sets one block's parts side by side, this sets whole blocks.
  #+begin_src haskell :parallel t  …  #+begin_src python :parallel 2  ⇒  one row, the second twice as wide
In HTML, by `org--columns-script', wrapping beneath one another on a narrow page; elsewhere, each in turn."
  :values (("t" "a column, as wide as each weight-1 neighbour")
           ("2" "twice as wide as a weight-1 neighbour"))
  :depth -68
  (let ((block (funcall render contents)))
    (if (and (eq backend 'html) (not (org-export-markdown-p)))
        (org--column (if (eq weight t) 1 weight) "osbe-column" "" block)
      block)))

(defun org--tile-spec (spec)
  "Returns (ROW-START? WEIGHT TITLE) for a :tile SPEC, \"[\\n] [N%] [TITLE]\", WEIGHT being N/100; t, or no N%, is 1,
as a :parallel column's is, so tiles and columns share a row alike.
  \"\\n 40% Graph\"  ⇒  (t 0.4 \"Graph\");  Org  ⇒  (nil 1 \"Org\");  \"\\\\40% of users\"  ⇒  (nil 1 \"40% of users\")"
  (let* ((spec (if (eq spec t) "" (format "%s" spec)))
         (row-start? (string-prefix-p "\n" spec))
         (spec (string-trim spec)))
    (cond ((string-prefix-p "\\" spec) (list row-start? 1 (substring spec 1)))
          ((string-match "\\`\\([0-9]+\\(?:\\.[0-9]+\\)?\\)%[ \t]*" spec)
           (let ((weight (/ (string-to-number (match-string 1 spec)) 100.0)))
             ;; A whole weight stays whole, 2 not 2.0, as :parallel's own are.
             (list row-start? (if (= weight (ffloor weight)) (truncate weight) weight) (substring spec (match-end 0)))))
          (t (list row-start? 1 spec)))))

(org-defswitch :tile (spec &key render contents backend)
  "The result as one tile of the row that adjacent :tile blocks make, SPEC being \"[\\n] [N%] [TITLE]\": a leading
newline opens a new row beneath the last; N% is the tile's share of its row's width, 100% by default; and TITLE heads
the tile.  For a src block's :tile t, its language; else t is untitled.
  #+begin_src org :tile \"40% Org\"  …  #+begin_math :tile \"30% Math\"  …  :tile \"30% Graph\"  ⇒  one row, 4 : 3 : 3
The shares never need sum to 100%: only their ratios matter, as each tile is N over its row's total, so \"50%\" thrice
is three equal tiles, as is \"100%\" thrice, or no N% at all.  A leading newline makes rows, so four tiles a 2×2 grid:
  :tile A  …  :tile B  …  :tile \"\\n C\"  …  :tile D  ⇒  A and B atop C and D
A TITLE that itself opens with N%, such as “40% of users”, is written with a backslash before it: \"\\\\40% of users\".
A hybrid of :boxed, :tab, and :parallel: each block boxed beneath its title, as :boxed does; adjacent ones gathered,
as :tab's tabset is; and set side by side, as :parallel's columns are ---alongside them, too, when adjacent.
In HTML, by `org--columns-script'; elsewhere, Markdown included, each block is a `box' of its own, one beneath another."
  :values (("t" "a src block's: titled by its language")
           ("Org" "a title of your own")
           ("\"40% Org\"" "a title, and a 40% share; shares are ratios, never needing sum to 100%")
           ("\"\\n Org\"" "a title, opening a new row beneath the last"))
  :depth -67
  (-let* (((row-start? weight title) (org--tile-spec spec))
          (block (funcall render contents)))
    (if (and (eq backend 'html) (not (org-export-markdown-p)))
        (org--column weight (if row-start? "osbe-column osbe-tile osbe-row-start" "osbe-column osbe-tile")
                     (if (string-empty-p title) ""
                       (format "<div class=\"osbe-tile-title\"><strong>%s</strong></div>\n"
                               (org--export-inline title backend)))
                     block)
      (org--box-block backend block title))))

;;;; :highlight

(defun org--highlighted-lines (spec)
  "Returns the lines, numbers and coderef labels, SPEC highlights: \"2,4-6\", 3, or a list of them and labels.
  \"2,4-6\"  ⇒  (2 4 5 6);  (1 loop)  ⇒  (1 \"loop\"), the line marked (ref:loop)"
  (--mapcat (cond ((numberp it) (list it))
                  ((and (stringp it) (string-match-p "\\`[0-9, \t-]+\\'" it))
                   (--mapcat (pcase (mapcar #'string-to-number (split-string it "-" t "[ \t]+"))
                               (`(,from ,to) (number-sequence from to))
                               (`(,line) (list line)))
                             (split-string it "," t "[ \t]+")))
                  (t (list (format "%s" it))))
            (ensure-list spec)))

(org-defswitch :highlight (lines &key render contents)
  "The result with LINES highlighted, in HTML: \"2,4-6\", numbers as shown, or as counted from 1 sans -n; or (loop),
coderef labels, the lines marked (ref:loop).  Org's own -n numbers and (ref:) labels work as ever.
Only src and example blocks have lines; see `org--highlight-src-block'."
  :values (("\"2,4-6\"" "lines 2, and 4 through 6")
           ("(loop)" "the line marked (ref:loop)"))
  :depth 40
  (format "#+attr_osbe: :highlight %s\n%s" (prin1-to-string lines) (funcall render contents)))

(defvar org--highlighted nil
  "While a src or example block exports to HTML, the lines it highlights; see `org--highlighted-lines'.")

(defun org--highlight-src-block (transcode block contents info)
  "Returns TRANSCODE's HTML for BLOCK, under CONTENTS and INFO, with each line of its #+attr_osbe: :highlight lit.
A lit line opens with a bar spanning the block, translucent, so it neither hides nor reflows the code."
  (let* ((spec (plist-get (org-export-read-attribute :attr_osbe block) :highlight))
         (org--highlighted (and spec (org--highlighted-lines (read spec))))
         (html (funcall transcode block contents info)))
    (if org--highlighted (s-replace "<pre class=\"" "<pre style=\"position: relative;\" class=\"" html) html)))

(defun org--highlight-code-line (format-code code fun &optional num-lines ref-alist)
  "Calls FORMAT-CODE on CODE, FUN, NUM-LINES, and REF-ALIST, with each line `org--highlighted' marked, at its start,
by a bar spanning the block; see `org-export-format-code'."
  (if (not org--highlighted) (funcall format-code code fun num-lines ref-alist)
    (let ((line 0))
      (funcall format-code code
               (lambda (loc line-num ref)
                 (cl-incf line)
                 (let ((html (funcall fun loc line-num ref)))
                   (if (or (memq (or line-num line) org--highlighted) (and ref (member ref org--highlighted)))
                       (concat "<span class=\"osbe-highlight\" style=\"position: absolute; left: 0; right: 0; height: 1lh;"
                               " background-color: rgba(255, 213, 0, 0.25); pointer-events: none;\"></span>"
                               html)
                     html)))
               num-lines ref-alist))))

;;;; :log ---what a block transpiles to, shown apart

(defvar org--log-inhibited nil
  "Non-nil while C-c C-c renders a :log block alone, so it shows its rendering rather than logging it again.")

(defun org--log-rendering (rendering name backend log)
  "Logs RENDERING, block NAME's BACKEND output, as LOG says: t, appending it to the buffer *Org Block Log*; else
LOG is a file, which holds it afresh."
  (if (not (eq log t)) (write-region rendering nil (expand-file-name (format "%s" log)) nil 'silent)
    (with-current-buffer (get-buffer-create "*Org Block Log*")
      (goto-char (point-max))
      (insert (format "%s#+begin_%s ⟶ %s, %s\n%s\n" (if (bobp) "" "\n") name backend (format-time-string "%T") rendering)))))

(org-defswitch :log (log &key render contents backend name)
  "The result, logged as what it transpiles to along BACKEND: for LOG t, in the buffer *Org Block Log*; else in the
file LOG.  The export is as ever; C-c C-c within the block, save a src block, shows the rendering at once.
  #+begin_box Lemma :log t           ;; Its HTML, upon an HTML export, appended to *Org Block Log*
  #+begin_graph :log graph.tex       ;; Its LaTeX, upon a LaTeX export, in graph.tex
Outermost of all switches, it logs what the others make of the block too; see `org--block-log-cc'."
  :values (("t" "in the buffer *Org Block Log*")
           ("block.html" "in that file"))
  :depth -95
  (let ((result (funcall render contents)))
    (unless org--log-inhibited
      (org--log-rendering (string-trim (org-export-string-as (format "\n%s\n" result)
                                                             (or org-export-current-backend backend) t))
                          name (or org-export-current-backend backend) log))
    result))

(defun org--block-log-cc ()
  "Shows what the :log block around point transpiles to, along each of `org-demo-backends'; nil when there is none.
A src block's C-c C-c stays Babel's, running its code."
  (-when-let* ((block (org-element-lineage (org-element-at-point) (remq 'src-block org--switch-block-types) t))
               (site (org--block-switch-site block)))
    (when (plist-get (nth 5 site) :log)
      (let ((source (buffer-substring (org-element-property :begin block)
                                      (save-excursion (goto-char (org-element-property :end block))
                                                      (skip-chars-backward " \t\n") (point))))
            (org--log-inhibited t))
        (display-message-or-buffer
         (mapconcat (lambda (backend) (format "#+begin_%s ⟶ %s\n%s" (nth 3 site) backend (org-demo--export source backend)))
                    org-demo-backends "\n\n")
         "*Org Block Log*"))
      t)))

;; After the dispatcher, so a block's own action, or :C-c_C-c, wins.
(add-hook 'org-ctrl-c-ctrl-c-hook #'org--block-log-cc 10)

;;;; Coderefs hovered: Org's own [[(name)]] links

(defun org--coderef-script (output backend _info)
  "Returns HTML OUTPUT with Org's own `org-html-scripts' in its <head>, when a [[(name)]] link needs them yet it lacks
them; so hovering such a link lights its line, as Org's manual promises, whatever `org-html-head-include-scripts'."
  (if (and (org-export-derived-backend-p backend 'html)
           (string-search "CodeHighlightOn(" output)
           (not (string-search "function CodeHighlightOn" output))
           (string-match "</head>" output))
      (concat (substring output 0 (match-beginning 0)) org-html-scripts "\n" (substring output (match-beginning 0)))
    output))

(provide 'org-display-switches)
;;; org-display-switches.el ends here
