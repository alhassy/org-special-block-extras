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
;;     #+begin_src org :tile "40% Org"   …   #+begin_math :tile "60% Math" ;; Two titled tiles, side by side
;;     #+begin_src html :showcase t                                      ;; Its code, beside the page it makes, running
;;
;; Every src and example block has :copy t by default, a button copying its text in HTML; see
;; `org-babel-default-header-args:src'.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'dash)
(require 's)
(require 'json)
(require 'xml)
(require 'org)
(require 'ox)
(require 'org-block-switches)
(require 'org-block-export)
(require 'org-defblock)
(require 'org-showcase-switch)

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

(defconst org--tab-script
  (format "<script>
(function () {
  if (window.osbeTabs) return;
  window.osbeTabs = true;
  var style = document.createElement('style');
  style.textContent = %s;
  document.head.appendChild(style);
  function tabs () {
    document.querySelectorAll('.osbe-tabset').forEach(function (set) {
      if (set.osbeTabbed) return;
      set.osbeTabbed = true;
      var group = Array.prototype.filter.call(set.children, function (c) { return c.classList.contains('osbe-tab'); });
      var bar = document.createElement('div');
      bar.className = 'osbe-tabs';
      bar.setAttribute('role', 'tablist');
      set.insertBefore(bar, set.firstChild);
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
        panel.osbeShow = function () { select(i); };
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
  // A link to something within a hidden tab first shows that tab, as the browser cannot scroll to what is hidden.
  function reveal (hash) {
    var target = hash && hash.length > 1 && document.getElementById(decodeURIComponent(hash.slice(1)));
    var hidden = false;
    for (var e = target; e; e = e.parentElement) if (e.osbeShow && e.hidden) { e.osbeShow(); hidden = true; }
    if (hidden) target.scrollIntoView();
  }
  document.addEventListener('click', function (e) {
    var a = e.target.closest && e.target.closest('a[href^=\"#\"]');
    if (a) reveal(a.getAttribute('href'));
  });
  window.addEventListener('hashchange', function () { reveal(location.hash); });
  window.addEventListener('load', function () { reveal(location.hash); });
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', tabs); else tabs();
})();
</script>" (json-encode org--tab-style))
  "The JavaScript that makes each .osbe-tabset, a run of adjacent :tab blocks as `org--gather-runs' wraps it, one
tabset, styled by `org--tab-style'; sans it, each tab is shown titled, one beneath another.")

(defun org--run-member (kind block backend &optional data class heading)
  "Returns BLOCK, an Org rendering, marked as a member of a run of KIND, column or tab, for `org--gather-runs': in
HTML, a div of CLASS opening with HEADING's HTML; in LaTeX, the block alone.  DATA, for a column, is its weight and
whether it opens a new row; e.g., \"0.4 row\" or \"1 same\"."
  (let ((open (format "osbe:%s%s" kind (if data (concat " " data) "")))
        (close (format "osbe:/%s" kind)))
    (pcase backend
      ('html (format (concat "#+begin_export html\n<!--%s-->\n<div class=\"%s\"%s>\n%s#+end_export\n%s\n"
                             "#+begin_export html\n</div>\n<!--%s-->\n#+end_export")
                     open class (if (equal kind "column") (format " style=\"--osbe-column-weight: %s;\"" (car (split-string data)))
                                  "")
                     heading block close))
      ('latex (format "#+begin_export latex\n%%%s\n#+end_export\n%s\n#+begin_export latex\n%%%s\n#+end_export"
                      open block close))
      (_ block))))

(org-defswitch :tab (title &key render contents backend)
  "The result as one tab, TITLE, of the tabset that adjacent :tab blocks make; for a src block's :tab t, its language.
  #+begin_src haskell :tab t  …  #+begin_src python :tab t  ⇒  one tabset, Haskell and Python
In HTML, a tabset: `org--gather-runs' gathers the run as we export, and `org--tab-script' makes it clickable;
elsewhere, Markdown included, each block beneath its TITLE in bold."
  :values (("t" "a src block's: titled by its language")
           ("Haskell" "a title of your own"))
  :depth -65
  (let ((block (funcall render contents))
        (title (format "%s" title)))
    (if (and (eq backend 'html) (not (org-export-markdown-p)))
        (org--run-member "tab" block backend nil "osbe-tab"
                         (format "<div class=\"osbe-tab-title\"><strong>%s</strong></div>\n"
                                 (org--export-inline title backend)))
      (format "*%s*\n%s" title block))))

;;;; :parallel and :tile ---adjacent blocks, side by side

(defconst org--columns-style "
.osbe-columns {
  display: flex; flex-wrap: wrap; gap: 1em; align-items: stretch;
  --osbe-row-width: max(100%, min(96vw, calc(var(--osbe-row-columns, 1) * 30em)));
  width: var(--osbe-row-width); margin: 1em 0 1em calc((100% - var(--osbe-row-width)) / 2);
}
.osbe-showcase .osbe-columns { --osbe-row-width: 100%; }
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
--osbe-row-columns as `org--gather-runs' counts them, would squeeze each below 30em in a narrow text column, as
Org's own 60em one is; so it widens past that column, up to 96vw, centred upon it, while a row that fits is as wide
as its column, no wider.")

(defcustom org-column-separation 0.02
  "In LaTeX, the space between adjacent :parallel or :tile columns of a row, as a fraction of \\linewidth."
  :type 'number
  :group 'org-special-block-extras)

(defconst org--run-marker-re
  "^[ \t]*\\(?:<!--\\|%\\)osbe:\\(/?\\)\\(column\\|tab\\)\\(?: \\([0-9.]+\\) \\(row\\|same\\)\\)?\\(?:-->\\)?[ \t]*$"
  "A marker line of `org--run-member': its slash, if it closes; its kind; and a column's weight and row-start.")

(defun org--runs (output)
  "Returns the runs of OUTPUT's members, as `org--run-member' marks them, each (KIND ITEM …), an ITEM being
(OPEN-BEG OPEN-END CLOSE-BEG CLOSE-END WEIGHT ROW-START?).  Members are adjacent when only whitespace is between
them, and they are of one kind, within one parent; a member's own members make runs of their own."
  (with-temp-buffer
    (insert output)
    (goto-char (point-min))
    (let (stack open runs)
      ;; `open' is an alist from each depth to its run so far, (KIND LAST-END ITEM …), its items newest first.
      (cl-flet ((finish (deeper-than)
                  (setq open (--remove (when (> (car it) deeper-than)
                                         (push (cons (nth 1 it) (reverse (nthcdr 3 it))) runs))
                                       open))))
        (while (re-search-forward org--run-marker-re nil t)
          (let ((kind (match-string 2)) (beg (1- (match-beginning 0))) (end (1- (match-end 0))))
            (if (not (equal (match-string 1) "/"))
                (let* ((depth (length stack)) (run (alist-get depth open)))
                  (unless (and run (equal (car run) kind)
                               (string-blank-p (buffer-substring (1+ (nth 1 run)) (1+ beg))))
                    (finish (1- depth))
                    (push (list depth kind end) open))
                  (push (list kind beg end (string-to-number (or (match-string 3) "1")) (equal (match-string 4) "row"))
                        stack))
              (-let* (((kind* open-beg open-end weight row?) (pop stack))
                      (run (alist-get (length stack) open)))
                (when kind*
                  (finish (length stack))
                  (when (and run (equal kind kind*))
                    (setf (nth 1 run) end)
                    (setcdr (cdr run) (cons (list open-beg open-end beg end weight row?) (cddr run)))))))))
        (finish -1))
      runs)))

(defun org--run-rows (items)
  "Returns ITEMS, of a run of columns, split into rows, each opening at an item that starts a new row."
  (let (rows)
    (dolist (item items)
      (if (and rows (not (nth 5 item))) (setcar rows (append (car rows) (list item))) (push (list item) rows)))
    (nreverse rows)))

(defun org--run-edits (run html?)
  "Returns the (BEG END TEXT) replacements of RUN's markers that gather it, for HTML or else LaTeX: in HTML, a div
about each row of columns, or about a tabset; in LaTeX, a minipage for each column, its width its share of the row."
  (-let (((kind . items) run))
	(if (equal kind "tab")
            (when html?
              (append (list (list (nth 0 (car items)) (nth 1 (car items)) "<div class=\"osbe-tabset\">"))
                      (--map (list (nth 0 it) (nth 1 it) "") (cdr items))
                      (--map (list (nth 2 it) (nth 3 it) "") (butlast items))
                      (let ((last (-last-item items))) (list (list (nth 2 last) (nth 3 last) "</div>")))))
	  (let ((edits
		 (--mapcat
		  (let* ((row it) (n (length row)) (total (-sum (--map (nth 4 it) row)))
			 (width (lambda (item) (format "%.3f" (* (/ (nth 4 item) (float total))
								 (- 1 (* org-column-separation (1- n))))))))
		    (if html?
			(append (list (list (nth 0 (car row)) (nth 1 (car row))
					    (format "<div class=\"osbe-columns\" style=\"--osbe-row-columns: %s;\">" n)))
				(--map (list (nth 0 it) (nth 1 it) "") (cdr row))
				(--map (list (nth 2 it) (nth 3 it) "") (butlast row))
				(let ((last (-last-item row))) (list (list (nth 2 last) (nth 3 last) "</div>"))))
		      ;; Adjacent minipages, sans a blank line between them, which would set each in a paragraph of its own.
		      (append (list (list (nth 0 (car row)) (nth 1 (car row))
					  (format "\\par\\noindent\\begin{minipage}[t]{%s\\linewidth}" (funcall width (car row)))))
			      (-zip-with (lambda (a b) (list (nth 2 a) (nth 1 b)
							     (format "\\end{minipage}\\hfill%%\n\\begin{minipage}[t]{%s\\linewidth}"
								     (funcall width b))))
					 (butlast row) (cdr row))
			      (let ((last (-last-item row))) (list (list (nth 2 last) (nth 3 last) "\\end{minipage}\\par\\medskip"))))))
		  (org--run-rows items))))
            ;; In LaTeX, the run is set apart from what is above it, as each row is from what is below it.
            (unless html? (setf (nth 2 (car edits)) (concat "\\par\\medskip" (nth 2 (car edits)))))
            edits))))

(defun org--gather-runs (output backend _info)
  "Returns OUTPUT with each run of adjacent :parallel and :tile blocks gathered into rows of columns, and of :tab
blocks into a tabset, as `org--run-member' marks them, and the markers axed.  In HTML, each row is a div, as
`org--columns-style' styles it, and each tabset a div that `org--tab-script' makes clickable; both go in the <head>,
else atop OUTPUT.  In LaTeX, each column is a minipage, as wide as its share of its row; a minipage never breaks
across pages, so a column taller than a page overflows it."
  (let ((html? (org-export-derived-backend-p backend 'html)))
    (if (not (and (or html? (org-export-derived-backend-p backend 'latex))
                  (string-match-p org--run-marker-re output)))
        output
      (let* ((runs (org--runs output))
             (edits (sort (--mapcat (org--run-edits it html?) runs) (lambda (a b) (> (car a) (car b)))))
             (head (and html?
                        (concat (and (--some (equal (car it) "column") runs)
                                     (format "<style>%s</style>\n" org--columns-style))
                                (and (--some (equal (car it) "tab") runs) (concat org--tab-script "\n"))))))
        (with-temp-buffer
          (insert output)
          (dolist (edit edits)
            (-let (((beg end text) edit))
              (delete-region (1+ beg) (1+ end))
              (goto-char (1+ beg))
              (insert text)))
          ;; A marker of no run, say in LaTeX's tabs, which gather nowhere, is axed too.
          (goto-char (point-min))
          (while (re-search-forward org--run-marker-re nil t) (replace-match ""))
          (when (org-string-nw-p head)
            (goto-char (point-min))
            (if (search-forward "</head>" nil t) (progn (goto-char (match-beginning 0)) (insert head))
              (goto-char (point-min))
              (insert head)))
          (buffer-string))))))

(defun org--share (share)
  "Returns the weight SHARE stands for: N% is N/100, a number itself, and t or nil 1; a whole weight stays whole.
  \"40%\"  ⇒  0.4;  \"250%\"  ⇒  2.5;  2  ⇒  2;  \"200%\"  ⇒  2;  t  ⇒  1"
  (let* ((share (string-trim (format "%s" (if (memq share '(t nil)) 1 share))))
         (weight (if (string-suffix-p "%" share) (/ (string-to-number share) 100.0) (string-to-number share))))
    (if (= weight (ffloor (float weight))) (truncate weight) weight)))

(org-defswitch :parallel (share &key render contents backend)
  "The result as one column of the row that adjacent :parallel blocks make, SHARE being its share of the row's width:
N%, as a :tile's is, or a plain weight, 1 being 100%; t is 100%, so columns and tiles share a row alike.
As the parallel block sets one block's parts side by side, this sets whole blocks.
  #+begin_src haskell :parallel 40%  …  #+begin_src python :parallel 60%  ⇒  one row, split 4 : 6
  #+begin_src haskell :parallel t    …  #+begin_src python :parallel 2    ⇒  one row, the second twice as wide
`org--gather-runs' gathers the run as we export: in HTML, a row wrapping beneath one another on a narrow page; in
LaTeX, minipages side by side; elsewhere, Markdown included, each block in turn."
  :values (("t" "a column, 100% as wide as each neighbour of 100%")
           ("40%" "a column, its 40% share of the row; shares are ratios, never needing sum to 100%")
           ("2" "twice as wide as a 100% neighbour, as is 200%"))
  :depth -68
  (let ((block (funcall render contents)))
    (if (org-export-markdown-p) block
      (org--run-member "column" block backend (format "%s same" (org--share share)) "osbe-column" ""))))

(defun org--tile-spec (spec)
  "Returns (ROW-START? WEIGHT TITLE) for a :tile SPEC, \"[\\n] [N%] [TITLE]\", WEIGHT being N/100; t, or no N%, is 1,
as a :parallel column's is, so tiles and columns share a row alike.
  \"\\n 40% Graph\"  ⇒  (t 0.4 \"Graph\");  Org  ⇒  (nil 1 \"Org\");  \"\\\\40% of users\"  ⇒  (nil 1 \"40% of users\")"
  (let* ((spec (if (eq spec t) "" (format "%s" spec)))
         (row-start? (string-prefix-p "\n" spec))
         (spec (string-trim spec)))
    (cond ((string-prefix-p "\\" spec) (list row-start? 1 (substring spec 1)))
          ((string-match "\\`[0-9]+\\(?:\\.[0-9]+\\)?%[ \t]*" spec)
           (list row-start? (org--share (string-trim (match-string 0 spec))) (substring spec (match-end 0))))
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
`org--gather-runs' gathers the run as we export: in HTML, a row of cards; in LaTeX, a row of `box'es, each in a
minipage; elsewhere, Markdown included, each block is a `box' of its own, one beneath another."
  :values (("t" "a src block's: titled by its language")
           ("Org" "a title of your own")
           ("\"40% Org\"" "a title, and a 40% share; shares are ratios, never needing sum to 100%")
           ("\"\\n Org\"" "a title, opening a new row beneath the last"))
  :depth -67
  (-let* (((row-start? weight title) (org--tile-spec spec))
          (block (funcall render contents)))
    (if (and (eq backend 'html) (not (org-export-markdown-p)))
        (org--run-member "column" block backend (format "%s %s" weight (if row-start? "row" "same"))
                         (if row-start? "osbe-column osbe-tile osbe-row-start" "osbe-column osbe-tile")
                         (if (string-empty-p title) ""
                           (format "<div class=\"osbe-tile-title\"><strong>%s</strong></div>\n"
                                   (org--export-inline title backend))))
      (let ((box (org--box-block backend block title)))
        (if (org-export-markdown-p) box
          (org--run-member "column" box backend (format "%s %s" weight (if row-start? "row" "same"))))))))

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

;;;; :showcase ---an html block's page, running beside its code

(defcustom org-showcase-max-height 420
  "The height, in pixels, past which the page of a :showcase html block scrolls."
  :type 'integer
  :group 'org-special-block-extras)

(defconst org--showcase-epilogue
  (concat "<base target=\"_blank\">"
          "<script>new ResizeObserver(() => parent.postMessage({osbeHeight: document.documentElement.offsetHeight}, '*'))"
          ".observe(document.documentElement)</script>")
  "What follows the code of a :showcase html block, in its page: its links open in a new tab, and it tells the document its height.")

(defun org--showcase-page (code)
  "Returns the HTML of an <iframe> that runs CODE, itself HTML, as tall as CODE's page, up to `org-showcase-max-height'."
  (concat (format "<iframe class=\"osbe-page\" title=\"The code, running\" loading=\"lazy\" sandbox=\"%s\" style=\"%s\" srcdoc=\"%s\"></iframe>\n"
                  ;; Sans allow-same-origin, so the code can't touch the document around it.
                  "allow-scripts allow-forms allow-popups allow-popups-to-escape-sandbox"
                  (concat "box-sizing: border-box; width: 100%; height: 60px; border: 0;")
                  (xml-escape-string (concat code org--showcase-epilogue)))
          (format "<script>(frame => addEventListener('message', e => {
  if (e.source === frame.contentWindow && e.data.osbeHeight) frame.style.height = Math.min(e.data.osbeHeight + 2, %s) + 'px'
}))(document.currentScript.previousElementSibling)</script>" org-showcase-max-height)))

(defun org--showcase-html-block (render contents showcase backend)
  "Returns an html src block's CONTENTS, by RENDER, beside the page they make: running, in an <iframe> of its own.
For SHOWCASE `results', the page is alone.  Outside HTML, nothing can run, so there's only the code."
  (let ((code (funcall render contents)))
    (if (or (org-export-markdown-p) (not (eq backend 'html))) code
      (let ((page (org--showcase-page (org-unescape-code-in-string contents)))
            (longest (apply #'max 0 (mapcar #'string-width (split-string contents "\n")))))
        (apply #'format (if (eq showcase 'results) "#+begin_export html\n%s\n#+end_export"
                          "#+begin_export html\n%s\n#+end_export\n%s\n#+begin_export html\n%s\n#+end_export")
               (if (eq showcase 'results) (list (org-escape-code-in-string page))
                 ;; The code stays a src block, so it keeps its colors, copy button, and file name.
                 (-let (((before between after) (org--showcase-cards longest "We write HTML …" "#fffdf8")))
                   (list before code (org-escape-code-in-string (concat between page after))))))))))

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
  "Shows what the :log block around point transpiles to, along each of `org-showcase-backends'; nil when there is none.
A src block's C-c C-c stays Babel's, running its code."
  (-when-let* ((block (org-element-lineage (org-element-at-point) (remq 'src-block org--switch-block-types) t))
               (site (org--block-switch-site block)))
    (when (plist-get (nth 5 site) :log)
      (let ((source (buffer-substring (org-element-property :begin block)
                                      (save-excursion (goto-char (org-element-property :end block))
                                                      (skip-chars-backward " \t\n") (point))))
            (org--log-inhibited t))
        (display-message-or-buffer
         (mapconcat (lambda (backend) (format "#+begin_%s ⟶ %s\n%s" (nth 3 site) backend (org--showcase-export source backend)))
                    org-showcase-backends "\n\n")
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
