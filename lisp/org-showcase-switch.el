;;; org-showcase-switch.el --- The :showcase switch: a block beside what it exports to, and a test that it still does  -*- lexical-binding: t; -*-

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

;; By way of example, C-c C-c within
;;
;;     #+begin_box Title :showcase t
;;     Hi *there*
;;     #+end_box
;;
;; snapshots what the box exports to just after it, as Babel does a src block's results:
;;
;;     #+RESULTS[3f1c0a92be]:
;;     :results:
;;     #+begin_export html
;;     <div style="padding: 1em; …"> <h3>Title</h3> <p> Hi <b>there</b> </p> </div>
;;     #+end_export
;;     #+begin_export latex
;;     …
;;     #+end_export
;;     :end:
;;
;; Upon export, the block shows as “We write Org …”, its source, then “… and get this”, its snapshot.  So a showcase is
;; three things at once:
;;
;; + In the docs, a demonstration: a block's source, then what it renders to.
;; + In the small, a test: each export checks the block still renders as its snapshot; see `org-showcase-check'.
;; + In the large, a test suite: `org-showcase-failures' checks every showcase of a file, along every snapshotted backend:
;;       (ert-deftest manual () (should-not (org-showcase-failures "manual.org")))
;;
;; A `live' showcase, `:showcase live', keeps no snapshot: its rendering varies by machine, say, so it is rendered afresh each
;; export and checks nothing; so C-c C-c in it is the block's own, such as a graph's.
;; A `:showcase "KEYS"' shows what pressing KEYS does to the block, rather than what it exports to; say, with ▮ for
;; the cursor, `:showcase "C-c C-v C-d"' around a tip shows it split in two.  KEYS are as `kbd' reads them, and answer
;; any prompts too: "M-x org-sort RET a".  The snapshot is then of the Org that results, along every backend alike.
;;
;; With `:ignore t', the source is just the contents, sans the #+begin_ and #+end_ lines; hence
;;
;;     #+begin_org :ignore t :showcase t
;;     /italics/ and _underline_
;;     #+end_org
;;
;; demonstrates plain Org; as does a section tagged :showcase:, whose heading stays atop it.  As in an example block, a contents line starting with “*” or “#+” may be escaped by
;; a comma, so a showcase may hold headings.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'dash)
(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'org-deflink)
(require 'org-block-switches)
(require 'org-block-export)
(require 'org-box-block)
(require 'org-block-header-args)
(require 'org-showcase-block)

(defcustom org-showcase-backends '(html latex)
  "The backends along which C-c C-c snapshots what a :showcase block renders to; see `org-showcase-refresh'."
  :type '(repeat symbol)
  :group 'org-special-block-extras)

(defcustom org-showcase-check 'warn
  "What an export does when a :showcase block no longer renders as its snapshot.

+ `error': stop the export, naming the block.
+ `warn': warn, naming the block, and show the snapshot all the same.
+ nil: neither.

The snapshot is shown, unless the block's source changed since it was taken; then, its rendering now is."
  :type '(choice (const :tag "Stop the export" error) (const :tag "Warn" warn) (const :tag "Neither" nil))
  :group 'org-special-block-extras)

;;;; A showcase's source, and what it renders to

(defun org--showcase-site-p (site)
  "Returns whether the block of SITE, from `org--block-switch-site', is a :showcase one.
An html src block isn't: it becomes a page, not Org's rendering of it; see `org--showcase-html-block'."
  (and site (plist-get (nth 5 site) :showcase) (not (org--html-src-block-p (nth 3 site) (nth 4 site)))))

(defun org--showcase-live-p (site)
  "Returns whether SITE's showcase is a `live' one, keeping no snapshot; e.g., `:showcase live'."
  (eq 'live (plist-get (nth 5 site) :showcase)))

(defun org--showcase-source (site backend)
  "(SITE, BACKEND) ↦ its block as written sans switches; for :ignore, just its contents.
Any :let applies to the contents, for BACKEND; commas escaping their lines are dropped, as in an example block;
and so are the snapshots of inner showcases, which are our bookkeeping, not what the writer wrote.
In similar spirit, [fn:-0-note] is [fn:note] again: an #+INCLUDE: so numbers the footnotes of each file it brings."
  (pcase-let* ((`(,_ ,_ ,_ ,name ,header ,switches) site)
               (contents (let ((case-fold-search t))
                           (->> (org--block-switch-site-contents site)
                                (replace-regexp-in-string org--showcase-snapshot-regexp "")
                                (replace-regexp-in-string "\\[fn:-[0-9]+-" "[fn:"))))
               (contents (-if-let (bindings (plist-get switches :let)) (org--block-let bindings contents backend) contents)))
    (org-unescape-code-in-string
     (cond ((plist-get switches :ignore) contents)
           ((eq (nth 6 site) 'section) (org--heading-source (org--showcase-heading-line site) (string-trim-right contents)))
           (t (org--block-source name (string-trim-right contents) header))))))

(defun org--showcase-heading-line (site)
  "Returns the heading line, as written, of SITE's section."
  (save-excursion (goto-char (car site)) (buffer-substring (line-beginning-position) (line-end-position))))

(defun org--showcase-section-site ()
  "Returns the site of the section whose heading point is on, as `org--block-switch-site' does a block's; else nil.
It is (BEGIN END 0 TITLE nil SWITCHES section BODY): BEGIN at its heading, BODY below its drawer, and END after its
last subsection's text ---before its snapshot, if any, which C-c C-c leaves just before the next heading.
For :ignore t, as the tag :showcase: has it, the showcase is of the contents alone, so BEGIN is BODY: the heading stays."
  (-when-let (switches (org--heading-switches-at-point))
    (let* ((begin (line-beginning-position))
           (body (save-excursion (org-end-of-meta-data) (point)))
           (end (save-excursion (org-end-of-subtree t t) (skip-chars-backward " \t\n") (max body (point))))
           (text (buffer-substring body end)))
      (when (let ((case-fold-search t)) (string-match (concat "\\(?:" org--showcase-snapshot-regexp "\\)\\'") text))
        (setq end (+ body (match-beginning 0))))
      (list (copy-marker (if (plist-get switches :ignore) body begin)) (copy-marker end t)
            0 (org-get-heading t t t t) nil switches 'section (copy-marker body)))))

(defvar org--math-ref-names-around)
(defvar org--math-ref-names-page)
(declare-function org--math-ref-names "org-math-refs")

(defvar org--showcase-heads nil
  "What the blocks of the last `org--showcase-export' need atop the document: (LATEX-HEADS HTML-HEADS).")

(defun org--showcase-export (source backend)
  "(SOURCE, BACKEND) ↦ Org SOURCE's body-only BACKEND export, as a document of its own, the same on every machine:
headings sans table of contents or numbers, src blocks sans htmlize's colors, `gensym' and Org's ids numbered.
What its blocks need atop the document is left in `org--showcase-heads'.  A [[NAME]] citing a tag of a math block on the
page around it resolves, as the page's own would; see `org--math-ref-names-around'."
  (let ((seed 0)
        (org-html-htmlize-output-type nil)
        (org-html-prefer-user-labels t)
        (org-export-with-toc nil)
        (org-export-with-section-numbers nil)
        ;; A citation, [[NAME]], of a tag in a math block beside the showcase, on the page around it, resolves still.
        ;; Mid-export, the page's, read ere its showcases were rewritten; else, as by C-c C-c, the buffer's own.
        ;; A showcase within a showcase has the names about its outer one, too.
        (org--math-ref-names-around (cond (org-export-current-backend
                                           (append org--math-ref-names-page org--math-ref-names-around))
                                          ((and (fboundp 'org--math-ref-names) (derived-mode-p 'org-mode))
                                           (org--math-ref-names))))
        ;; Last of all, as the blocks have rendered by then; and the links too, such as kbd:C-x.
        (org-export-filter-final-output-functions
         (append org-export-filter-final-output-functions
                 (list (lambda (output &rest _)
                         (setq org--showcase-heads (list org--latex-head-used org--html-head-used))
                         output)))))
    (setq org--showcase-heads nil)
    ;; Numbered, yet symbols still: a handler first called here is macroexpanded here, and macros' gensyms must be symbols.
    (cl-letf (((symbol-function 'gensym) (lambda (&rest _) (make-symbol (format "g%s" (cl-incf seed)))))
              ((symbol-function 'org-export-new-reference) (lambda (references) (1+ (length references)))))
      (string-trim (org-export-string-as (format "\n%s\n" source) backend t)))))

(defun org--showcase-keys (site)
  "Returns the keys whose pressing SITE's showcase shows, as `kbd' reads them; nil for one that shows an export."
  (let ((showcase (plist-get (nth 5 site) :showcase)))
    (and (stringp showcase) (string-replace "⏎" " RET " showcase))))

(defconst org--showcase-cursor "▮" "Marks, in the source of a `:showcase \"KEYS\"', where the cursor is when we press KEYS.")

(defun org--showcase-press (source keys)
  "Returns Org SOURCE as it is after we press KEYS at its ▮, else at its start; in a buffer of its own, by a keyboard macro.
So KEYS may answer prompts; yet all that they type must be within them, as a macro that runs out of keys is an error."
  (let ((buffer (generate-new-buffer " *showcase*"))
        ;; A space is a space in a prompt, rather than a completion.
        (minibuffer-local-completion-map (let ((map (make-sparse-keymap)))
                                           (set-keymap-parent map minibuffer-local-completion-map)
                                           (define-key map " " #'self-insert-command)
                                           map))
        (transient-mark-mode t) ; As we have it in Emacs, yet not in batch.
        (kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil) (interprogram-paste-function nil))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer buffer
            (insert source)
            (let ((org-inhibit-startup t)) (org-mode))
            (goto-char (point-min))
            (when (search-forward org--showcase-cursor nil t) (replace-match ""))
            ;; A macro acts on the selected window's buffer.
            (switch-to-buffer buffer)
            (execute-kbd-macro (kbd keys)))
          (with-current-buffer buffer (string-trim-right (buffer-substring-no-properties (point-min) (point-max)))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun org--showcase-rendering (site backend)
  "Returns what SITE's showcase shows beside its source: its BACKEND export, else the Org that its keys leave."
  (-if-let (keys (org--showcase-keys site))
      (progn (setq org--showcase-heads nil)
             (org--showcase-press (org--showcase-source site backend) keys))
    (org--showcase-export (org--showcase-source site backend) backend)))

(defun org--showcase-backends (site)
  "Returns the backends of SITE's snapshot: `org-showcase-backends', yet just `org' for keys, whose result is Org."
  (if (org--showcase-keys site) '(org) org-showcase-backends))

(defun org--showcase-hash (source)
  "SOURCE ↦ the hash its snapshot is stamped with, as #+RESULTS[HASH]:, so that a changed source is told apart."
  (substring (secure-hash 'sha1 source) 0 10))

(defun org--showcase-normalise (s)
  "S ↦ S without whitespace, downcased; renderings are compared so."
  (downcase (replace-regexp-in-string "[ \t\n\r]+" "" s)))

;;;; The snapshot: a #+RESULTS: drawer of export blocks, one per backend

(defconst org--showcase-snapshot-regexp
  "\n+[ \t]*#\\+results\\[[[:xdigit:]]\\{10\\}\\]:[ \t]*\n[ \t]*:results:[ \t]*\n\\(?:.*\n\\)*?[ \t]*:end:[ \t]*$"
  "A snapshot, as `org--showcase-refresh-site' writes it; its hash of 10 digits tells it apart from Babel's of 40.")

(defun org--showcase-snapshot (site)
  "SITE ↦ (END HASH RENDERINGS) of the #+RESULTS: drawer just after its block, if any; else nil.
END is the end of its :end: line; RENDERINGS is an alist (BACKEND . TEXT), from its export blocks."
  (save-excursion
    (goto-char (nth 1 site))
    (skip-chars-forward " \t\n")
    (beginning-of-line)
    (let ((case-fold-search t))
      (when (looking-at "[ \t]*#\\+results\\(?:\\[\\([[:xdigit:]]*\\)\\]\\)?:[ \t]*\n[ \t]*:results:[ \t]*$")
        (let ((hash (match-string 1)) (begin (match-end 0)))
          (when (re-search-forward "^[ \t]*:end:[ \t]*$" nil t)
            (let ((end (match-end 0)) renderings)
              (goto-char begin)
              (while (re-search-forward org--export-block-re end t)
                (push (cons (intern (downcase (match-string 1))) (string-trim (org-unescape-code-in-string (match-string 2))))
                      renderings))
              (list end hash (nreverse renderings)))))))))

(defun org--showcase-where (site)
  "SITE ↦ how a message names its showcase; e.g., “The box :showcase on line 7”."
  (format "The %s :showcase on line %s" (nth 3 site) (line-number-at-pos (nth 0 site))))

(defun org--showcase-problem (site source backend snapshot rendering)
  "↦ how SITE's showcase of SOURCE fails its SNAPSHOT along BACKEND, where it now renders to RENDERING; else nil."
  (pcase-let ((`(,_ ,hash ,renderings) snapshot)
              (where (org--showcase-where site)))
    (cond ((not (equal hash (org--showcase-hash source)))
           (format "%s changed since its snapshot; C-c C-c on it takes a new one" where))
          ((not (equal (org--showcase-normalise (alist-get backend renderings)) (org--showcase-normalise rendering)))
           (format "%s %s otherwise than its snapshot; C-c C-c on it takes a new one, if that is intended"
                   where (-if-let (keys (org--showcase-keys site)) (format "has %s do" keys) (format "renders to %s" backend)))))))

(defun org--showcase-sites (&optional outermost)
  "↦ the `org--block-switch-site' of each :showcase block, or section, of the buffer, the last first; if OUTERMOST, sans
those within others.  A buffer sans any “:showcase” has none, so is spared a parse."
  (let (sites)
    (when (save-excursion (goto-char (point-min)) (re-search-forward ":showcase\\(?::\\|\\_>\\)" nil t))
      (org-element-map (org-element-parse-buffer 'element) org--switch-block-types
        (lambda (block)
          (let ((site (org--block-switch-site block)))
            (when (org--showcase-site-p site) (push site sites)))))
      (org-map-entries (lambda ()
                         (let ((site (org--showcase-section-site))) (when (org--showcase-site-p site) (push site sites))))))
    (setq sites (sort sites (lambda (a b) (> (car a) (car b)))))
    (if (not outermost) sites
      (--remove (let ((inner it)) (--some (and (< (car it) (car inner)) (<= (nth 1 inner) (nth 1 it))) sites)) sites))))

;;;; In the large: every showcase of a file

(defun org-showcase-failures (&optional file)
  "FILE, else the current buffer, ↦ a list of each problem of a :showcase block that no longer renders as its snapshot.
Every snapshotted backend is checked; a showcase sans snapshot, or a `live' one, checks nothing.  By way of example,
  (ert-deftest manual () (should-not (org-showcase-failures \"manual.org\")))"
  (if file
      (with-temp-buffer
        (insert-file-contents file)
        (let ((default-directory (file-name-directory (expand-file-name file))) (org-inhibit-startup t))
          (org-mode)
          (org-showcase-failures)))
    (cl-loop for site in (reverse (org--showcase-sites))
             for snapshot = (and (not (org--showcase-live-p site)) (org--showcase-snapshot site))
             when snapshot
             append (cl-loop for (backend) in (nth 2 snapshot)
                             for source = (org--showcase-source site backend)
                             for problem = (org--showcase-problem site source backend snapshot (org--showcase-rendering site backend))
                             when problem collect problem
                             ;; A stale snapshot is stale along every backend; once is enough.
                             until (and problem (not (equal (nth 1 snapshot) (org--showcase-hash source))))))))

;;;; C-c C-c: take a showcase's snapshot

(defun org--showcase-site-at-point ()
  "↦ the `org--block-switch-site' of the innermost :showcase block around point; else nil."
  (cl-loop for block = (org-element-lineage (org-element-at-point) org--switch-block-types t)
           then (org-element-lineage block org--switch-block-types)
           while block
           for site = (org--block-switch-site block)
           when (org--showcase-site-p site) return site))

(defun org--showcase-section-site-at-point ()
  "Returns the site of the innermost :showcase section around point; else nil."
  (unless (org-before-first-heading-p)
    (save-excursion
      (org-back-to-heading t)
      (let (site)
        (while (and (not (org--showcase-site-p (setq site (org--showcase-section-site)))) (org-up-heading-safe)))
        (and (org--showcase-site-p site) site)))))

(defun org--showcase-refresh-site (site)
  "Snapshot what SITE's showcase renders to, along each of `org--showcase-backends', in a #+RESULTS: drawer after it."
  (pcase-let* ((`(,_ ,end ,indent) site)
               (snapshot (org--showcase-snapshot site))
               (blocks (mapconcat (lambda (backend)
                                    (format "#+begin_export %s\n%s\n#+end_export\n" backend
                                            (org-escape-code-in-string
                                             (condition-case err (org--showcase-rendering site backend)
                                               (error (user-error "%s fails to render: %s" (org--showcase-where site)
                                                                  (error-message-string err)))))))
                                  (org--showcase-backends site) ""))
               ;; The hash is of the source along the first backend, as `org--showcase-problem' checks it so.
               (drawer (format "#+RESULTS[%s]:\n:results:\n%s:end:"
                               (org--showcase-hash (org--showcase-source site (car (org--showcase-backends site)))) blocks)))
    (save-excursion
      (goto-char end)
      (delete-region end (if snapshot (car snapshot) end))
      (insert "\n\n" (replace-regexp-in-string "^" (make-string indent ?\s) drawer)))))

(defun org-showcase-refresh ()
  "Snapshot what the :showcase block around point renders to, along each of `org-showcase-backends', just after it.
↦ nil when point is in no :showcase block, or a `live' one, which keeps no snapshot, so that C-c C-c is left to others
---say, a live graph's own rendering; with a prefix argument, C-c C-c is left to them too."
  (interactive)
  (-when-let (site (and (not current-prefix-arg) (derived-mode-p 'org-mode) (org--showcase-site-at-point)))
    (unless (org--showcase-live-p site)
      (org--showcase-refresh-site site)
      (message "Snapshot taken, along %s" (mapconcat #'symbol-name (org--showcase-backends site) " and "))
      t)))

(defun org-showcase-refresh-section ()
  "Snapshots what the :showcase section around point renders to, as `org-showcase-refresh' does a block's; nil sans one.
It runs only where Org's own C-c C-c has nothing to do, so a table or checkbox within the section keeps its own."
  (-when-let (site (and (not current-prefix-arg) (derived-mode-p 'org-mode) (org--showcase-section-site-at-point)))
    (unless (org--showcase-live-p site)
      (org--showcase-refresh-site site)
      (message "Snapshot taken, along %s" (mapconcat #'symbol-name (org--showcase-backends site) " and "))
      t)))

(add-hook 'org-ctrl-c-ctrl-c-final-hook #'org-showcase-refresh-section)

(defun org-showcase-refresh-buffer ()
  "Snapshot every :showcase block of the buffer, as C-c C-c on each would; inner ones first, as they are their outer's source."
  (interactive)
  (let ((sites (--remove (org--showcase-live-p it) (org--showcase-sites))))
    (dolist (site sites)
      (org--showcase-refresh-site site))
    (message "%s snapshots taken" (length sites))))

;; Ahead of other C-c C-c actions: the writer of :showcase asked for this one.
(add-hook 'org-ctrl-c-ctrl-c-hook #'org-showcase-refresh -10)

;;;; In the small: each export shows, and checks, each showcase

(defconst org--showcase-write "We write Org …" "The caption of a showcase's source, as of a `showcase''s.")
(defconst org--showcase-get "… and get this" "The caption of what a showcase renders to, as of a `showcase''s.")

(defun org--showcase-cards (longest write color &optional get)
  "Returns the HTML before, between, and after a source, captioned WRITE, and its rendering, captioned GET: two cards.
LONGEST is the width of the source's longest line, and COLOR that of the cards."
  (let ((card (lambda (flex caption)
                (format "<div style=\"flex: %s; min-width: 0;\"><div style=\"font-weight: bold;\">%s</div>\
<div style=\"overflow-x: auto; padding: 1em;background-color: %s;border: 1px solid #ddd;border-top: 3px double #444;\
font-size: 0.9em;\"> "
                        flex caption (org-subtle-colors color)))))
    ;; A flex row that wraps: the source is as wide as its longest line, though at most 45%, its longer lines
    ;; wrapping; the rendering, at least 20em, takes the rest, by its huge grow factor; else it wraps beneath.
    (list (concat "<div class=\"osbe-showcase\" style=\"display: flex; flex-wrap: wrap; gap: 1em; margin: 1em 0;\">"
                  (funcall card (format "1 1 min(%.1fem, 45%%)" (+ 4 (* 0.6 longest))) write))
          (concat " </div></div>" (funcall card "999 1 20em" (or get org--showcase-get)))
          " </div></div></div>")))

(defun org--showcase-show (backend source rendering color)
  "Returns Org showing SOURCE, then its BACKEND RENDERING, in the format of a `showcase', each beneath its caption.
In HTML, they are cards of the given COLOR, side by side; yet one above the other on a page, such as a phone's, too
narrow to leave the rendering 20em.  In Markdown, the captions are bold; else, each is in a box."
  (cond
   ((org-export-markdown-p)
    (format "*%s*\n#+begin_src org\n%s\n#+end_src\n\n*%s*\n\n#+begin_export md\n%s\n#+end_export"
            org--showcase-write (org-escape-code-in-string source) org--showcase-get (org-escape-code-in-string rendering)))
   ((eq backend 'html)
    (-let* ((longest (apply #'max 0 (mapcar #'string-width (split-string source "\n"))))
            ((before between after) (org--showcase-cards longest org--showcase-write color)))
      (format "#+begin_export html\n%s\n#+end_export"
              (org-escape-code-in-string
               (concat before (format "<pre class=\"src src-org\" style=\"margin: 0; white-space: pre-wrap; \
overflow-wrap: anywhere;\">%s</pre>"
                                      (org-showcase--fontified source))
                       between rendering after)))))
   ;; These boxes take their colors as any box does.
   (t (concat (format "#+begin_box %s\n#+begin_example\n%s\n#+end_example\n#+end_box\n"
                      org--showcase-write (org-escape-code-in-string source))
              (format "#+begin_box %s\n#+begin_export %s\n%s\n#+end_export\n#+end_box"
                      org--showcase-get backend (org-escape-code-in-string rendering))))))

(defun org--showcase-show-keys (backend source keys result color)
  "Returns Org showing SOURCE, then the RESULT of pressing KEYS there, as `org--showcase-show' does a rendering."
  (let* ((keys (replace-regexp-in-string " *\\_<RET\\_>" " ⏎" (replace-regexp-in-string " *\\_<SPC\\_> *" " " (string-trim keys))))
         (get (format "… and press %s" keys)))
    (if (and (eq backend 'html) (not (org-export-markdown-p)))
        (-let* ((longest (apply #'max 0 (mapcar #'string-width (split-string source "\n"))))
                (pre (lambda (org) (format "<pre class=\"src src-org osbe-pressed\" style=\"margin: 0; padding: 0; border: 0; \
background: none; white-space: pre-wrap;\">%s</pre>"
                                           (org-showcase--fontified org))))
                ((before between after)
                 (org--showcase-cards longest org--showcase-write color
                                      (format "… and press <kbd>%s</kbd>" (org-html-encode-plain-text keys)))))
          (format "#+begin_export html\n%s\n#+end_export"
                  (org-escape-code-in-string (concat before (funcall pre source) between (funcall pre result) after))))
      ;; TeX's typewriter fonts have no ▮.
      (when (eq backend 'latex) (setq source (string-replace org--showcase-cursor "|" source)))
      (mapconcat (pcase-lambda (`(,caption . ,org))
                   (format (if (org-export-markdown-p) "*%s*\n#+begin_src org\n%s\n#+end_src\n"
                             "#+begin_box %s\n#+begin_example\n%s\n#+end_example\n#+end_box")
                           (if (eq backend 'latex) (string-replace "⏎" "RET" caption) caption) (org-escape-code-in-string org)))
                 `((,org--showcase-write . ,source) (,get . ,result)) "\n"))))

(defun org--showcase-rewrite (site backend)
  "Replace SITE's showcase, and its snapshot, by its showing along BACKEND, checked as `org-showcase-check' says.
Its other switches then apply to that showing; e.g., :folded t folds the showcase away."
  (pcase-let* ((`(,begin ,end ,_ ,name ,header ,switches) site)
               (snapshot (and (not (org--showcase-live-p site)) (org--showcase-snapshot site)))
               ;; A showcase's panels are boxes, whence a file's #+property: header-args:box :background-color colors them too.
               (color (format "%s" (or (plist-get (org--block-header-args `(special-block (:begin ,(marker-position begin))) "box")
                                                  :background-color)
                                       "#fffdf8")))
               ;; The source shows :ignore's effect, so the showing must not have it twice.
               (switches (org-plist-delete (copy-sequence switches) :ignore))
               (markdown? (org-export-markdown-p)))
    (org-replace-text-while-preserving-indentation
     (marker-position begin) (if snapshot (car snapshot) end)
     (org--block-with-switches
      name switches backend (org--block-switch-site-contents site)
      ;; Our own source, not the contents handed us: those have lost the #+begin_ line, and :ignore's effect.
      (lambda (_)
        (let* ((source (org--showcase-source site backend))
               (keys (org--showcase-keys site))
               (rendering (org--showcase-rendering site (if (and markdown? (not keys)) 'md backend)))
               ;; What keys do is the same along every backend, Markdown's included.
               (markdown? (and markdown? (not keys)))
               (along (if keys 'org backend))
               (problem (and snapshot (not markdown?) (alist-get along (nth 2 snapshot)) org-showcase-check
                             (org--showcase-problem site source along snapshot rendering)))
               (shown (if (and snapshot (not markdown?) (equal (nth 1 snapshot) (org--showcase-hash source)))
                          (or (alist-get along (nth 2 snapshot)) rendering)
                        rendering)))
          ;; The host document needs what the showcase's blocks need atop it.
          (pcase-let ((`(,latex ,html) org--showcase-heads))
            (dolist (it latex) (cl-pushnew it org--latex-head-used :test #'equal))
            (dolist (it html) (org-html-head-require it)))
          (when problem
            (if (eq org-showcase-check 'error) (user-error "%s" problem) (display-warning 'org-showcase-switch problem)))
          (if keys (org--showcase-show-keys backend source keys shown color)
            (org--showcase-show backend source shown color))))
      header))
    ;; A heading that stays is a showcase no more, lest the pass after #+INCLUDE: show it again.
    (when (and (eq (nth 6 site) 'section) (plist-get (nth 5 site) :ignore))
      (save-excursion
        (goto-char begin)
        (org-back-to-heading t)
        (org-toggle-tag "showcase" 'off)
        (dolist (it org-block-switches) (org-entry-delete nil (substring (symbol-name (car it)) 1)))))))

(defun org--rewrite-showcases (backend)
  "Replace each outermost :showcase block, and its snapshot, by its showing along BACKEND; see `org--showcase-rewrite'.
An inner :showcase block is part of its outer's source, so it is shown within the outer's rendering.
We run first of all the rewrites, on the block as written; and again later, for the blocks of #+INCLUDE: files."
  (setq backend (org--base-backend backend))
  (dolist (site (org--showcase-sites t))
    ;; Org prunes a commented subtree only later, so we spare rendering its showcases, which would show nowhere.
    (unless (save-excursion (goto-char (car site)) (org-in-commented-heading-p))
      (org--showcase-rewrite site backend))))

;; Org runs `org-export-before-processing-functions', then brings in each #+INCLUDE:, then has Babel replace each src
;; block by its results, and only then runs `org-export-before-parsing-functions'.  So a showcase of an #+INCLUDE:d file,
;; were it left to the latter, would have lost the src blocks it shows.
(defun org--rewrite-included-showcases (&rest _)
  "Replaces each showcase that an #+INCLUDE: brought, ere Babel gets to the src blocks within; while our mode is on."
  (when (and org-export-current-backend (memq #'org--rewrite-showcases org-export-before-processing-functions))
    (org--math-ref-names-record org-export-current-backend)
    (org--rewrite-showcases org-export-current-backend)))

(declare-function org--math-ref-names-record "org-math-refs")
(advice-add 'org-babel-exp-process-buffer :before #'org--rewrite-included-showcases)

(provide 'org-showcase-switch)
;;; org-showcase-switch.el ends here
