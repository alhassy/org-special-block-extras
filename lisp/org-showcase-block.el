;;; org-showcase-block.el --- A whole Org file beside the document it becomes, as one picture  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Musa Al-hassy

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

;; The :showcase switch shows a block beside what it exports to; a showcase shows a whole file so.  By way of example,
;; C-c C-c within
;;
;;     #+begin_showcase karate.org :as latex :file karate.png
;;     + Stances
;;     #+end_showcase
;;
;; exports karate.org to a PDF, and draws karate.png: on the left, the file's #+title: and its “Stances” section; on
;; the right, the PDF's first page.  A link to the picture is then put beneath the block:
;;
;;     # Picture 3f1c0a92be, of the showcase above; C-c C-c there retakes it.
;;     [[file:karate.png]]
;;
;; That link is what a reader sees, along any backend, and on GitHub, which runs no Lisp; the block itself exports to
;; nothing.  The hash is of the block and the file shown, so an export warns of a picture that is out of date.
;; It sits in a comment, rather than in a #+RESULTS:, as GitHub does not show what is beneath a #+RESULTS:.
;;
;; Full documentation at https://alhassy.com/org-special-block-extras

;;; Code:

(require 'dash)
(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'ox)
(require 'ox-html)
(require 'org-defblock)
(require 'org-ctrl-c-ctrl-c-for-special-block)
(require 'org-image-block)

;;;; The left: an excerpt of the file

(defun org-showcase--axe-asides ()
  "Axes what the buffer's reader is not here to see, and the blank lines it leaves: comments, drawers, and the
sections that are never exported, by a :noexport: tag or COMMENT."
  (dolist (aside (nreverse (org-element-map (org-element-parse-buffer)
                               '(comment comment-block drawer property-drawer headline)
                             (lambda (it)
                               (when (or (not (org-element-type-p it 'headline)) (org-element-property :commentedp it)
                                         (-intersection (org-element-property :tags it) org-export-exclude-tags))
                                 (cons (org-element-property :begin it) (copy-marker (org-element-property :end it)))))
                             nil nil '(drawer))))
    ;; The last first, so a section goes after those within it; whence its end is a marker.
    (delete-region (car aside) (save-excursion (goto-char (cdr aside)) (skip-chars-backward " \t\n" (car aside))
                                               (min (point-max) (1+ (point))))))
  (goto-char (point-min))
  (while (re-search-forward "\n\\([ \t]*\n\\)\\{2,\\}" nil t) (replace-match "\n\n")))

(defun org-showcase--keywords (as)
  "Returns the names of the keywords worth showing of a file exported along the backend AS: its title, author, and
date, and those AS itself declares; e.g., cheatsheet_url, … for `cheat-sheet'."
  (append '("title" "author" "date")
          (--keep (nth 1 it) (-some-> (org-export-get-backend (intern as)) (org-export-backend-options)))))

(defun org-showcase--keyword-regions (keyword)
  "Returns the (BEGIN . END) region of each of the buffer's #+KEYWORD: lines."
  (let ((case-fold-search t) regions)
    (goto-char (point-min))
    (while (re-search-forward (format "^[ \t]*#\\+%s:.*$" (regexp-quote keyword)) nil t)
      (push (cons (match-beginning 0) (match-end 0)) regions))
    regions))

(defun org-showcase--sections ()
  "Returns (HEADING BEGIN . END) for each section of the buffer, its subsections included, in order."
  (org-map-entries (lambda () (cons (org-get-heading t t t t)
                                    (cons (point) (save-excursion (org-end-of-subtree t) (point)))))))

(defun org-showcase--section-regions (name)
  "Returns the (BEGIN . END) region of each section whose heading starts with NAME; it is an error if none does."
  (let ((sections (org-showcase--sections)))
    (or (--keep (and (string-prefix-p name (car it) t) (cdr it)) sections)
        (user-error "#+begin_showcase: no heading starts with “%s”; the file has: %s" name
                    (string-join (-uniq (mapcar #'car sections)) ", ")))))

(defun org-showcase--body-regions ()
  "Returns the (BEGIN . END) region of each part of the buffer other than its opening #+keyword: lines."
  (append (--keep (unless (org-element-type-p it 'keyword)
                    (cons (org-element-property :begin it)
                          (save-excursion (goto-char (org-element-property :end it)) (skip-chars-backward " \t\n") (point))))
                  ;; What is above the first heading, if anything.
                  (org-element-contents (org-element-map (org-element-parse-buffer) 'section #'identity nil t 'headline)))
          (mapcar #'cdr (org-showcase--sections))))

(defun org-showcase--excerpt (org as keywords headings)
  "Returns the parts of ORG, a file's text, worth showing beside its export along AS, a string; in the file's order.
+ Its KEYWORDS, a list of names, whose absence is an error; if t, those of `org-showcase--keywords', if there.
+ The sections whose headings start so as one of HEADINGS; sans HEADINGS, all that is below its opening keywords.
What `org-showcase--axe-asides' axes is never shown."
  (with-temp-buffer
    (insert org)
    (delay-mode-hooks (let ((org-inhibit-startup t)) (org-mode)))
    (org-showcase--axe-asides)
    (let ((regions (sort (append (if (eq keywords t) (-mapcat #'org-showcase--keyword-regions (org-showcase--keywords as))
                                   (--mapcat (or (org-showcase--keyword-regions it)
                                                 (user-error "#+begin_showcase: the file has no #+%s: line" it))
                                             keywords))
                                 (if headings (-mapcat #'org-showcase--section-regions headings)
                                   (org-showcase--body-regions)))
                         (lambda (a b) (< (car a) (car b)))))
          (shown (point-min)) (excerpt ""))
      (pcase-dolist (`(,begin . ,end) regions)
        ;; A section within one already shown is shown already.
        (when (>= begin shown)
          (let ((between (buffer-substring-no-properties shown begin)))
            (setq excerpt (concat excerpt
                                  (cond ((string-empty-p excerpt) "")
                                        ((string-blank-p between) between)
                                        ((string-match-p "\\`[ \t]*#\\+[^ \t\n]+:" (buffer-substring begin end))
                                         "\n")
                                        (t "\n\n"))
                                  (buffer-substring-no-properties begin end))
                  shown end))))
      excerpt)))

(defconst org-showcase--styles
  '((org-document-info-keyword . "color: #0a7ab5") (org-meta-line . "color: #8a8674")
    (org-block-begin-line . "color: #8a8674") (org-block-end-line . "color: #8a8674")
    (org-showcase-bar . "color: #b5651d")
    (org-level-1 . "color: #1a1a1a; font-weight: bold; font-size: 116%")
    (org-level-2 . "color: #1a1a1a; font-weight: bold; font-size: 108%")
    (org-level-3 . "color: #1a1a1a; font-weight: bold") (org-level-4 . "color: #1a1a1a; font-weight: bold")
    (bold . "font-weight: bold") (italic . "font-style: italic") (underline . "text-decoration: underline")
    (org-link . "color: #0a7ab5") (org-code . "color: #7a3e9d") (org-verbatim . "color: #4d7a1f")
    (font-lock-keyword-face . "color: #7a3e9d") (font-lock-string-face . "color: #4d7a1f")
    (font-lock-comment-face . "color: #888; font-style: italic") (font-lock-type-face . "color: #b5651d")
    (font-lock-function-name-face . "color: #0a5a9c") (font-lock-builtin-face . "color: #7a3e9d")
    (font-lock-constant-face . "color: #b5651d"))
  "How each of Emacs' faces looks in a showcase: our own, so a picture is the same whatever the writer's theme.")

(defun org-showcase--fontified (org)
  "Returns ORG text as HTML, colored as Org buffers are, by `org-showcase--styles'."
  (with-temp-buffer
    (insert org)
    (delay-mode-hooks (let ((org-inhibit-startup t)) (org-mode)))
    (font-lock-ensure)
    ;; Org's faces color a table, or a keyword's line, whole; we want just its bars, or its name, colored.
    (pcase-dolist (`(,regexp . ,face) '(("^[ \t]*#\\+[^ \t\n]+:" . org-document-info-keyword)
                                        ("^[ \t]*|.*$" . nil)))
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (let ((end (match-end 0)))
          (if face
              (progn (put-text-property (match-beginning 0) end 'face face)
                     (put-text-property end (line-end-position) 'face nil))
            (goto-char (match-beginning 0))
            (while (search-forward "|" end t)
              (put-text-property (1- (point)) (point) 'face 'org-showcase-bar))
            (goto-char end)))))
    (cl-loop for start = (point-min) then end
             while (< start (point-max))
             for end = (next-single-property-change start 'face nil (point-max))
             for text = (org-html-encode-plain-text (buffer-substring-no-properties start end))
             for style = (string-join (--keep (and (symbolp it) (alist-get it org-showcase--styles))
                                              (ensure-list (get-text-property start 'face)))
                                      "; ")
             concat (if (string-empty-p style) text (format "<span style=\"%s\">%s</span>" style text)))))

;;;; The right: a page of the document the file becomes

(defun org-showcase--export (file as dir)
  "Exports Org FILE along the backend AS, such as `latex' or `html', into DIR; returns the PDF, or web page, made.
It is by the backend's own command, `org-AS-export-to-pdf' else `org-AS-export-to-html', from its library, ox-AS; so
any backend having one will do.  Nothing is written beside FILE."
  (let* ((export (or (--first (fboundp it) (list (intern (format "org-%s-export-to-pdf" as))
                                                 (intern (format "org-%s-export-to-html" as))))
                     (user-error "#+begin_showcase: no backend “%s” makes a PDF or a web page; is ox-%s loaded?" as as)))
         (output-name (symbol-function 'org-export-output-file-name))
         (visited (find-buffer-visiting file))
         (buffer (or visited (find-file-noselect file))))
    (unwind-protect
        (with-current-buffer buffer
          (when (buffer-modified-p) (user-error "#+begin_showcase: save %s first" (buffer-name)))
          (cl-letf (((symbol-function 'org-export-output-file-name)
                     (lambda (extension &optional subtreep _) (funcall output-name extension subtreep dir))))
            (save-excursion (save-restriction (widen) (expand-file-name (funcall export))))))
      (unless visited (kill-buffer buffer)))))

(defun org-showcase--screenshot (page png width height scale)
  "Writes PNG, a picture of web PAGE, a file, seen in a window of WIDTH×HEIGHT, at SCALE pixels to each of its own.
The page's scripts, such as MathJax, are given up to 10 seconds, by the page's clock, to finish."
  (unless org-image-block-browser
    (user-error "#+begin_showcase needs Chrome, or Chromium; see `org-image-block-browser'"))
  (org--image-run org-image-block-browser "--headless=new" "--disable-gpu" "--hide-scrollbars"
                  "--virtual-time-budget=10000"
                  (format "--force-device-scale-factor=%s" scale) (format "--window-size=%d,%d" width height)
                  (concat "--screenshot=" png) (concat "file://" page)))

(defun org-showcase--page-png (document page dir base)
  "Returns a PNG, in DIR, of the PAGE-th page of DOCUMENT, a PDF; or of the top of DOCUMENT, a web page.
BASE is the directory that a web page's relative links, such as its images, are relative to."
  (let ((png (expand-file-name "page.png" dir)))
    (if (string-suffix-p ".pdf" document)
        (org--image-run "pdftocairo" "-png" "-singlefile" "-r" "150" "-f" (format "%s" page) "-l" (format "%s" page)
                        document (file-name-sans-extension png))
      (with-temp-file document
        (insert-file-contents document)
        (when (re-search-forward "<head>" nil t)
          (insert (format "<base href=\"file://%s\">" (expand-file-name base)))))
      (org-showcase--screenshot document png 1200 965 1.5))
    png))

;;;; Both, side by side

(defconst org-showcase--page "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><style>
* { box-sizing: border-box }
body { margin: 0; padding: 0 28px 28px; width: 1600px; height: 800px; overflow: hidden; background: #eceff4;
       display: grid; grid-template: 58px 714px / minmax(0, 1fr) 70px auto; font-family: Helvetica, Arial, sans-serif;
       color: #445 }
h1 { margin: 18px 4px 0; font-size: 21px; font-weight: 600 }
section { position: relative; overflow: hidden; background: white; border-radius: 8px; box-shadow: 0 3px 14px #0003 }
pre { margin: 0; padding: 18px 20px; font: 15.5px/1.42 Menlo, Consolas, 'DejaVu Sans Mono', monospace; color: #333 }
.fade::after { content: ''; position: absolute; inset: auto 0 0; height: 110px; background: linear-gradient(#fff0, #fff) }
.arrow { align-self: center; text-align: center; font-size: 42px }
.page { display: flex; align-items: center } img { display: block; max-width: 888px; max-height: 714px }
</style></head><body>
<h1>%s</h1><i></i><h1>%s</h1>
<section class=\"%s\"><pre>%s</pre></section><div class=\"arrow\">→</div><section class=\"page\"><img src=\"%s\"></section>
</body></html>"
  "The picture, as a web page of 1600×800: captions, then the excerpt, an arrow, and the document's page.
Its arguments are the two captions, the excerpt's class, the excerpt, and the page's picture.")

(defun org-showcase--draw (png shown as keywords headings page write get)
  "Draws PNG: the excerpt of Org file SHOWN by KEYWORDS and HEADINGS, captioned WRITE, beside PAGE of its export AS,
captioned GET; see `org-showcase--excerpt'.
An excerpt too long for its card fades out."
  (require (intern (format "ox-%s" as)) nil t)
  (let ((dir (make-temp-file "org-showcase-" t)))
    (unwind-protect
        (let* ((excerpt (org-showcase--excerpt (org-showcase--text shown) as keywords headings))
               (document (org-showcase--export shown as dir))
               (picture (org-showcase--page-png document page dir (file-name-directory (expand-file-name shown))))
               (lines (split-string excerpt "\n"))
               (html (expand-file-name "showcase.html" dir)))
          (with-temp-file html
            (insert (format org-showcase--page (org-html-encode-plain-text write) (org-html-encode-plain-text get)
                            ;; A card has room for 30 lines or so; those far below it are never seen.
                            (if (length> lines 29) "fade" "")
                            (org-showcase--fontified (string-join (-take 60 lines) "\n"))
                            (file-name-nondirectory picture))))
          (make-directory (file-name-directory (expand-file-name png)) t)
          (org-showcase--screenshot html (expand-file-name png) 1600 800 1.25))
      (delete-directory dir t))))

;;;; The link beneath the block, and whether its picture is out of date

(defconst org-showcase--stamp "# Picture \\([[:xdigit:]]\\{10\\}\\), of the showcase above.*$"
  "The comment line beneath a showcase, telling which version of it the picture beneath that is of.")

(defun org-showcase--text (file)
  "Returns the text of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun org-showcase--hash (shown &rest args)
  "Returns the hash of a showcase of Org file SHOWN: of its text, and of ARGS, the rest of `org-showcase--draw''s."
  (substring (secure-hash 'sha1 (prin1-to-string (cons (org-showcase--text shown) args))) 0 10))

(defun org-showcase--stamp-beneath ()
  "Moves to the stamp beneath the showcase around point, and returns its hash; else, sans one, to the block's end; nil."
  (goto-char (org-element-property :end (org-special-block-at-point)))
  (skip-chars-backward " \t\n")
  (let ((end (point)))
    (skip-chars-forward " \t\n")
    (if (looking-at org-showcase--stamp) (match-string-no-properties 1)
      (goto-char end)
      nil)))

(defun org-showcase--put-link (hash file)
  "Stamps the showcase around point with HASH, and links to its picture FILE beneath it.
A link there that mentions FILE already is left as it is, as its writer may have dressed it up: say, as a link to
elsewhere, [[https://…][file:FILE]], or with an #+attr_html: line."
  (save-excursion
    (let* ((stamped (org-showcase--stamp-beneath))
           (begin (progn (when stamped (forward-line)) (point)))
           (end (progn (skip-chars-forward " \t\n") (skip-chars-forward "^\n")
                       (while (looking-at "\n[ \t]*[^ \t\n]") (forward-line) (end-of-line))
                       (point)))
           (link (string-trim (buffer-substring begin end)))
           (ours (string-search (format "file:%s]" file) link)))
      (when stamped (goto-char begin) (forward-line -1) (setq begin (point)))
      ;; Sans a stamp, what is beneath is ours only if it shows FILE; with one, it is ours, whatever it shows.
      (delete-region begin (if (or stamped ours) end begin))
      (goto-char begin)
      (insert (if stamped "" "\n\n") (format "# Picture %s, of the showcase above; C-c C-c there retakes it.\n" hash)
              (if ours link (format "[[file:%s]]" file))))))

(org-defblock showcase (&optional shown &key (as "latex") file (keywords t) (page 1) (write "We write Org …")
                              (get "… and get this") :manual "#showcases"
                              ;; The tag :showcase: is the switch's, for a section's contents.
                              :tag nil
                              :hover "C-c C-c draws :file, and links to it beneath the block; the block itself exports to nothing.
The body lists the sections to show, by how their headings start, as “+ Dachi”; sans any, the file
is shown from its beginning.  The #+title:, #+author:, and #+date: are shown, and the keywords of the
:as backend; else :keywords."
                              &context raw-contents)
  "A picture of a whole Org file, SHOWN, beside a page of the document it exports to; C-c C-c draws it.

  #+begin_showcase karate.org :as latex :file karate.png
  + Stances
  #+end_showcase

The body is a list of the sections to show, each by how its heading starts, as Stances for “* Stances ---Dachi”.
An empty body shows the file from its beginning.  Comments, drawers, and :noexport: sections are never shown.

ARGUMENTS

  SHOWN    The Org file, relative to this one.
  :as      The backend: latex by default; else html, beamer, or any having an `org-AS-export-to-pdf' or -html.
  :file    The picture drawn, a PNG, such as figs/karate.png.
  :keywords  The keywords to show, such as \"title author\", or nil for none; by default, the title, author, date,
           and those of the backend, such as #+latex_class: for latex.
  :page    Which of the PDF's pages to show, 1 by default.
  :write   The caption above the Org.
  :get     The caption above the document.

C-c C-c puts a link to the picture beneath the block, which is what every backend, and GitHub, shows; the block
exports to nothing.  An export warns when the file, or block, changed since the picture was drawn; it draws
nothing itself, as drawing exports the other file, which runs its src blocks."
  (ignore shown as file keywords page write get raw-contents)
  "")

(org-defblock-attribute showcase :arguments
  ((:shown "The Org file to show, relative to this one" ("karate.org" "a path of your own"))
   (:as "The backend that makes its document" ("latex" "a PDF; the default") ("html" "a web page") ("beamer" "slides"))
   (:file "The picture drawn, a PNG" ("figs/karate.png" "a path of your own"))
   (:keywords "The keywords to show; by default, the title, author, date, and the backend's own"
              ("\"title author\"" "just these") ("nil" "none"))
   (:page "Which of the PDF's pages to show" ("2"))
   (:write "The caption above the Org" ("\"We write Org …\""))
   (:get "The caption above the document" ("\"… and get a cheat sheet\""))))

(org-defblock-attribute showcase :example "
# C-c C-c draws karate.png: the “Stances” section of karate.org, beside its PDF's first page.
#+begin_showcase karate.org :as latex :file karate.png
+ Stances
#+end_showcase")

(cl-defun org-showcase--read (raw-contents &key shown (as "latex") file (keywords t) (page 1)
                                         (write "We write Org …") (get "… and get this") &allow-other-keys)
  "Returns (FILE SHOWN AS KEYWORDS HEADINGS PAGE WRITE GET), the arguments of `org-showcase--draw', from a showcase's own:
strings, save KEYWORDS, a list of names, or t; and HEADINGS, the items of the list RAW-CONTENTS, sans their bullets.
Any bullet will do, or none; even that of an escaped heading, “,* Dachi”."
  (cl-flet ((text (it) (format "%s" (or it ""))))
    (list (text file) (text shown) (text as)
          (if (eq keywords t) t (split-string (text keywords) "[ ,:#+]+" t))
          (--remove (string-empty-p it)
                    (--map (string-trim (replace-regexp-in-string "\\`[ \t]*,?\\(?:[-+]\\|\\*+\\|[0-9]+[.)]\\)[ \t]+" "" it))
                           (split-string raw-contents "\n" t)))
          (text page) (text write) (text get))))

(org-def-action showcase (&optional shown)
  "Draws the showcase's picture, and links to it beneath the block; see `org-showcase--draw'."
  (ignore shown)
  (pcase-let ((`(,file . ,(and spec `(,shown . ,_))) (org--block-action-call #'org-showcase--read 'shown)))
    (unless (file-regular-p shown) (user-error "#+begin_showcase: there is no file “%s”" shown))
    (unless (string-suffix-p ".png" file)
      (user-error "#+begin_showcase needs a :file to draw, such as :file %s.png" (file-name-base shown)))
    (message "Exporting %s, then drawing it …" shown)
    (apply #'org-showcase--draw file spec)
    (org-showcase--put-link (apply #'org-showcase--hash spec) file)
    (message "Drew %s" file)
    t))

(defun org-showcase--check (_backend)
  "Warns of each showcase of the buffer whose picture is not yet drawn, or is out of date.
A showcase whose file is absent is left be: say, on a build server, which has the picture alone."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (while (re-search-forward "^[ \t]*#\\+begin_showcase\\_>" nil t)
        (when (and (org-element-type-p (org-element-at-point) 'special-block) (not (org-in-commented-heading-p)))
          (pcase-let* ((`(,file . ,spec) (org--block-action-call #'org-showcase--read 'shown))
                       (stamp (save-excursion (org-showcase--stamp-beneath)))
                       (problem (cond ((not stamp) "is not drawn yet")
                                      ((not (file-regular-p (car spec))) nil)
                                      ((not (equal stamp (apply #'org-showcase--hash spec))) "is out of date"))))
            (when problem
              (display-warning 'org-special-block-extras
                               (format "The showcase of %s %s; C-c C-c on it draws %s" (car spec) problem file)))))))))

(provide 'org-showcase-block)
;;; org-showcase-block.el ends here
