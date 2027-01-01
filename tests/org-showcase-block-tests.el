;;; org-showcase-block-tests.el --- #+begin_showcase FILE: a whole Org file beside what it becomes  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-export-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(defconst org-showcase-test--karate "#+title: Karate \\\\ Sheet
#+author: Me
# A comment.
#+latex_class: article
#+latex_compiler: pdflatex

* Opening
Hello.
* Stances ---Dachi                                              :tag:
:PROPERTIES:
:CUSTOM_ID: stances
:END:
| Heiko | Natural |
# | Kiba | Straddle |

** Low ones
/Shiko/ & <b>

* Blocks
#+begin_src shell
# Kept, as it is code.
#+end_src")

(defmacro org-showcase-test--in-directory (org &rest body)
  "Runs BODY in a buffer of ORG, a file beside karate.org in a fresh directory, axed afterwards."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (make-temp-file "osbe-showcase-test-" t))) (default-directory dir) warnings)
     (ignore warnings)
     (write-region org-showcase-test--karate nil "karate.org")
     (unwind-protect
         (cl-letf (((symbol-function 'display-warning) (lambda (_ message &rest _) (push message warnings))))
           (org-special-block-extras-mode 1)
           (with-temp-buffer (setq default-directory dir) (insert ,org) (org-mode) (goto-char (point-min))
                             (search-forward "#+begin_showcase") ,@body))
       (delete-directory dir t))))

(defmacro org-showcase-test--undrawn (&rest body)
  "Runs BODY with pictures being empty files, so no tools are needed."
  `(cl-letf (((symbol-function 'org-showcase--draw) (lambda (png &rest _) (write-region "" nil png)))) ,@body))

;;; The excerpt

(defun org-showcase-test--excerpt (keywords &rest headings)
  "Returns the excerpt of our example, along LaTeX."
  (org-showcase--excerpt org-showcase-test--karate "latex" keywords headings))

(deftest "an excerpt has the title, author, and date, the backend's own keywords, and the sections listed, in the file's order, and nothing of what is between them" [showcase]
  (let ((stances "* Stances ---Dachi                                              :tag:\n| Heiko | Natural |\n\n** Low ones\n/Shiko/ & <b>")
        (keywords "#+title: Karate \\\\ Sheet\n#+author: Me\n#+latex_class: article\n#+latex_compiler: pdflatex\n"))
    (should (equal (org-showcase-test--excerpt t "Stances") (concat keywords "\n" stances)))
    (should (equal (org-showcase-test--excerpt t "blocks" "stances") (org-showcase-test--excerpt t "Stances" "Blocks")))
    (should (equal (org-showcase-test--excerpt nil "Stances") stances))
    (should (equal (org-showcase-test--excerpt '("author") "Low") "#+author: Me\n\n** Low ones\n/Shiko/ & <b>"))))

(deftest "each backend shows its own keywords; an unknown one, just the title, author, and date" [showcase]
  (let ((org "#+title: T\n#+email: e\n#+latex_class: c\n#+html_head: h\n* A"))
    (should (equal (org-showcase--excerpt org "latex" t nil) "#+title: T\n#+latex_class: c\n\n* A"))
    (should (equal (org-showcase--excerpt org "html" t nil) "#+title: T\n#+html_head: h\n* A"))
    (should (equal (org-showcase--excerpt org "nope" t nil) "#+title: T\n\n* A"))))

(deftest "neighbours are spaced as in the file, and a section within another is shown once" [showcase]
  (should (equal (org-showcase--excerpt "* A\na\n** B\nb\n* C\nc" "latex" t '("A" "B" "C")) "* A\na\n** B\nb\n* C\nc")))

(deftest "sans headings listed, all below the opening keywords is shown: prose before the first heading, or a file sans headings" [showcase]
  (should (equal (org-showcase--excerpt "#+email: me\n\nHi.\n\n+ x\n  + y\n\n* A\na" "latex" t nil) "Hi.\n\n+ x\n  + y\n\n* A\na"))
  (should (equal (org-showcase--excerpt "Just prose." "latex" t nil) "Just prose."))
  (should (equal (org-showcase--excerpt "" "latex" t nil) "")))

(deftest "comments, drawers, and sections never exported are left out; a src block keeps its own comments" [showcase]
  (let ((all (org-showcase-test--excerpt t)))
    (should (string-prefix-p "#+title: Karate" all))
    (should (string-search "* Opening\nHello." all))
    (should (string-search "# Kept, as it is code." all))
    (should-not (string-match-p "A comment\\|Kiba\\|CUSTOM_ID" all)))
  (should (equal (org-showcase--excerpt "* A\na\n* X :noexport:\nx\n** Y :noexport:\n** COMMENT Z\n* B\nb\n** COMMENT C\nc" "latex" t nil)
                 "* A\na\n* B\nb")))

(deftest "a heading, or keyword, not in the file is an error; for a heading, listing those that are" [showcase]
  (pcase-dolist (`(,keywords ,heading ,message) '((t "Kicks" "no heading starts with “Kicks”; the file has: Opening, Stances ---Dachi, Low ones, Blocks")
                                                  (("date") "Stances" "no #+date: line")))
    (should (string-search message (cadr (should-error (org-showcase-test--excerpt keywords heading) :type 'user-error))))))

(deftest "the body is a list of headings, whatever its bullets; :keywords, a string of names, however punctuated" [showcase]
  (should (equal '("Dachi" "Uke" "Te" "Geri" "Kata ---Forms" "Low ones" "3 points")
                 (nth 4 (org-showcase--read "+ Dachi\n- Uke\n * Te\n1. Geri\n\nKata ---Forms\n,** Low ones\n+ 3 points\n"))))
  (should (equal '(t nil ("title" "author") ("title" "author") ("title"))
                 (--map (nth 3 (apply #'org-showcase--read "" it))
                        '(() (:keywords nil) (:keywords "title author") (:keywords "#+title:, #+author:") (:keywords title))))))

(deftest "an excerpt is colored by our own styles, its text escaped yet otherwise as typed" [showcase]
  (let* ((org "#+title: Hi\n* Head\n| a | b |\n/x/ & <b>")
         (html (org-showcase--fontified org)))
    (should (string-search "<span style=\"color: #0a7ab5\">#+title:</span> Hi" html))
    (should (string-search "<span style=\"color: #b5651d\">|</span> a <span" html))
    (should (string-search "font-style: italic\">/x/</span> &amp; &lt;b&gt;" html))
    (should (equal (org-html-encode-plain-text org) (replace-regexp-in-string "</?span[^>]*>" "" html)))))

;;; The link beneath

(deftest "C-c C-c draws :file, stamps the block, and links to it beneath; again, it changes nothing" [showcase]
  (org-showcase-test--in-directory "#+begin_showcase karate.org :file figs.png\n * Stances\n#+end_showcase\n\nAfter."
    (org-showcase-test--undrawn (org-ctrl-c-ctrl-c))
    (should (file-exists-p "figs.png"))
    (let ((once (buffer-string)))
      (should (string-match-p "#\\+end_showcase\n\n# Picture [0-9a-f]\\{10\\}, of .*\n\\[\\[file:figs.png\\]\\]\n\nAfter\\.\\'" once))
      (org-showcase-test--undrawn (org-ctrl-c-ctrl-c))
      (should (equal once (buffer-string))))))

(deftest "a picture's link that its writer dressed up is kept, stamped or not; a renamed :file is linked to anew" [showcase]
  (org-showcase-test--in-directory "#+begin_showcase karate.org :file a.png\n#+end_showcase\n
#+attr_html: :width 80%\n[[https://x.com][file:a.png]]\n\nAfter."
    (dotimes (_ 2)
      (org-showcase-test--undrawn (org-ctrl-c-ctrl-c))
      (should (string-match-p "retakes it.\n#\\+attr_html: :width 80%\n\\[\\[https://x.com\\]\\[file:a.png\\]\\]\n\nAfter\\.\\'"
                              (buffer-string))))
    (save-excursion (goto-char (point-min)) (search-forward "a.png") (replace-match "b.png"))
    (org-showcase-test--undrawn (org-ctrl-c-ctrl-c))
    (should (string-match-p "retakes it.\n\\[\\[file:b.png\\]\\]\n\nAfter\\.\\'" (buffer-string)))))

(deftest "an unrelated paragraph beneath a showcase is left be" [showcase]
  (org-showcase-test--in-directory "#+begin_showcase karate.org :file a.png\n#+end_showcase\n\nSee [[file:b.png]]."
    (org-showcase-test--undrawn (org-ctrl-c-ctrl-c))
    (should (string-suffix-p "\n[[file:a.png]]\n\nSee [[file:b.png]]." (buffer-string)))))

(deftest "a showcase of no such file, or sans a PNG to draw, is an error, and leaves the buffer be" [showcase]
  (pcase-dolist (`(,header . ,message) '(("nope.org :file a.png" . "no file “nope.org”") ("karate.org" . "needs a :file")
                                         ("karate.org :file a.svg" . "needs a :file") (":file a.png" . "no file “”")))
    (org-showcase-test--in-directory (format "#+begin_showcase %s\n#+end_showcase" header)
      (let ((before (buffer-string)))
        (should (string-search message (cadr (should-error (org-ctrl-c-ctrl-c) :type 'user-error))))
        (should (equal before (buffer-string)))))))

;;; Export

(deftest "a showcase exports to its picture's link alone, along any backend; warning only when undrawn, or out of date" [showcase]
  (require 'ox-md)
  (org-showcase-test--in-directory "#+begin_showcase karate.org :file a.png\n+ Stances\n#+end_showcase"
    (cl-flet ((export (backend) (setq warnings nil) (org-export-as backend nil nil t)))
      (export 'html)
      (should (string-search "karate.org is not drawn yet; C-c C-c on it draws a.png" (car warnings)))
      (org-showcase-test--undrawn (org-ctrl-c-ctrl-c))
      (pcase-dolist (`(,backend . ,link) '((html . "<img src=\"a.png\"") (latex . "{a.png}") (md . "a.png")))
        (let ((out (export backend)))
          (should (string-search link out))
          (should-not (string-match-p "Stances\\|showcase\\|Picture" out))
          (should-not warnings)))
      ;; The file changes; or the block does; or the file is absent, as on a build server.
      (write-region "\nMore." nil "karate.org" t)
      (export 'html)
      (should (equal 1 (length warnings)))
      (should (string-search "is out of date" (car warnings)))
      (org-showcase-test--undrawn (org-ctrl-c-ctrl-c))
      (save-excursion (goto-char (point-min)) (search-forward "Stances") (replace-match "Blocks"))
      (export 'html)
      (should (string-search "is out of date" (car warnings)))
      (delete-file "karate.org")
      (export 'html)
      (should-not warnings))))

;;; Drawing, where the tools are at hand

(deftest "the file is exported by its backend's own command, within the directory given, leaving nothing beside it" [showcase]
  (org-showcase-test--in-directory "#+begin_showcase"
    (let ((out (file-name-as-directory (make-temp-file "osbe-showcase-out-" t))))
      (unwind-protect
          (progn (should (equal (expand-file-name "karate.html" out) (org-showcase--export "karate.org" "html" out)))
                 (should (file-exists-p (expand-file-name "karate.html" out)))
                 (should (equal '("karate.org") (directory-files "." nil "karate")))
                 (should-not (find-buffer-visiting "karate.org"))
                 (should (string-search "no backend “nope”"
                                        (cadr (should-error (org-showcase--export "karate.org" "nope" out) :type 'user-error)))))
        (delete-directory out t)))))

(deftest "C-c C-c draws a 2000×1000 picture, of a web page or a PDF alike" [showcase]
  (skip-unless (and org-image-block-browser (executable-find "pdflatex") (executable-find "pdftocairo")))
  (dolist (as '("html" "latex"))
    (org-showcase-test--in-directory (format "#+begin_showcase karate.org :as %s :file figs/a.png\n+ Stances\n#+end_showcase" as)
      (org-ctrl-c-ctrl-c)
      ;; A PNG's width and height are its bytes 16 to 23.
      (should (equal (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally "figs/a.png" nil 16 24)
                                       (string-to-list (buffer-string)))
                     '(0 0 7 208 0 0 3 232)))
      (should (equal '("karate.org") (directory-files "." nil "karate"))))))
