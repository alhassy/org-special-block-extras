;;; org-showcase-switch-tests.el --- Tests for the :showcase switch: a demonstration, a test in the small, a suite in the large  -*- lexical-binding: t; -*-

(unless (fboundp 'using)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

;;; C-c C-c: taking a snapshot

(org-deftest "C-c C-c on a :showcase block snapshots what it renders to, along HTML and LaTeX, stamped by its source" [showcase]
  :text "
#+begin_box Title :showcase t
Hi *there*
#+end_box"
  :at "Hi"
  (org-ctrl-c-ctrl-c)
  (should (string-match-p (format "#\\+end_box\n\n#\\+RESULTS\\[%s\\]:\n:results:\n#\\+begin_export html\n"
                                  (org--showcase-hash "#+begin_box Title\nHi *there*\n#+end_box"))
                          (buffer-string)))
  (should (s-contains? "Hi <b>there</b>" (buffer-string)))
  (should (s-contains? "#+begin_export latex\n\\definecolor" (buffer-string)))
  (should (string-suffix-p "#+end_export\n:end:" (buffer-string))))

(org-deftest "C-c C-c on a :showcase block replaces its snapshot, not adds another" [showcase]
  :text "
#+begin_box :showcase t
Hi
#+end_box"
  :at "Hi"
  (org-ctrl-c-ctrl-c)
  (search-forward "<p>\nHi") (replace-match "<p>\nHo")
  (goto-char (point-min)) (search-forward "Hi")
  (org-ctrl-c-ctrl-c)
  (should (= 1 (s-count-matches "#\\+RESULTS" (buffer-string))))
  (should-not (s-contains? "Ho" (buffer-string))))

(org-deftest "C-c C-c on a live showcase takes no snapshot, as it renders afresh each export; C-c C-c is the block's own" [showcase]
  :text "
#+begin_box :showcase live
Hi
#+end_box"
  :at "Hi"
  (should-not (org-showcase-refresh))
  (should-not (s-contains? "#+RESULTS" (buffer-string))))

;;; Upon export: a demonstration, and a test in the small

(defun org-showcase-switch-tests--snapshotted (text)
  "TEXT ↦ TEXT with each of its showcases snapshotted, as C-c C-c on each would."
  (with-org-test-buffer (:text text)
    (org-showcase-refresh-buffer)
    (buffer-string)))

(defun org-showcase-switch-tests--plain (html)
  "Returns HTML sans the styles of a showcase's source, whose colors are org-showcase-block-tests.el's concern."
  (replace-regexp-in-string "<span style=[^>]*>\\|</span>\\| style=\"margin: 0; white-space: pre-wrap;\"" "" html))

(deftest "a showcase exports as a showcase: its source sans switches, then its snapshot, each beneath its caption" [showcase]
  (let ((html (org-showcase-switch-tests--plain (org-export-string (org-showcase-switch-tests--snapshotted "
#+begin_box Title :showcase t
Hi *there*
#+end_box")))))
    (should (string-match-p (concat "We write Org …</div><div[^>]*> <pre class=\"src src-org\">#\\+begin_box Title\nHi \\*there\\*\n#\\+end_box</pre>"
                                    ".*… and get this</div><div[^>]*> <div style=[^>]*> <h3>Title</h3>\\s-*<p>\\s-*Hi <b>there</b>")
                            html))
    (should-not (s-contains? "RESULTS" html))))

(deftest "a showcase shows its snapshot, not its rendering now, when its source is as it was" [showcase]
  ;; As when the blog renders by a stale MELPA build of ours, which renders otherwise than the snapshot.
  (let* ((org (s-replace "<p>\nHi" "<p>\nPinned" (org-showcase-switch-tests--snapshotted "
#+begin_box :showcase t
Hi
#+end_box")))
         (org-showcase-check nil))
    (should (s-contains? "Pinned" (org-export-string org)))))

(deftest "a showcase whose source changed since its snapshot shows its rendering now" [showcase]
  (let* ((org (s-replace "\nHi\n" "\nAnew\n" (org-showcase-switch-tests--snapshotted "
#+begin_box :showcase t
Hi
#+end_box")))
         (org-showcase-check nil))
    (should (string-match-p "… and get this</div><div[^>]*> <div[^>]*> <h3></h3>\\s-*<p>\\s-*Anew" (org-export-string org)))))

(deftest "an export reports a showcase that renders otherwise than its snapshot, as org-showcase-check says" [showcase]
  (let ((org (s-replace "<p>\nHi" "<p>\nHo" (org-showcase-switch-tests--snapshotted "
#+begin_box :showcase t
Hi
#+end_box"))))
    (let ((org-showcase-check 'error))
      (should (equal (cadr (should-error (org-export-string org) :type 'user-error))
                     "The box :showcase on line 3 renders to html otherwise than its snapshot; C-c C-c on it takes a new one, if that is intended")))
    ;; Only the export's own backend is checked: the LaTeX snapshot is as rendered.
    (let ((org-showcase-check 'error))
      (should (org-export-string org 'latex)))))

(deftest "an export reports a showcase whose source changed since its snapshot" [showcase]
  (let ((org (s-replace "\nHi\n" "\nAnew\n" (org-showcase-switch-tests--snapshotted "
#+begin_box :showcase t
Hi
#+end_box")))
        (org-showcase-check 'error))
    (should (equal (cadr (should-error (org-export-string org) :type 'user-error))
                   "The box :showcase on line 3 changed since its snapshot; C-c C-c on it takes a new one"))))

(deftest "with :ignore t, a showcase's source is its contents alone; a comma escapes a heading, as in an example block" [showcase]
  (let ((html (org-showcase-switch-tests--plain (org-export-string "
#+begin_org :ignore t :showcase t
,* A heading
/italics/
#+end_org"))))
    (should (s-contains? "<pre class=\"src src-org\">* A heading\n/italics/</pre>" html))
    (should (string-match-p "… and get this</div><div[^>]*> <div id=\"outline-container-org0000001\" class=\"outline-2\">\n<h2 id=\"org0000001\">A heading</h2>" html))))

(deftest "a showcase's other switches apply to it; :let to its source, :folded to the whole showing" [showcase]
  (let ((html (org-showcase-switch-tests--plain (org-export-string "
#+begin_box :showcase t :let (WHO \"Jasim\") :folded \"Peek\"
Hi WHO
#+end_box"))))
    (should (string-match-p "<summary>.*Peek.*</summary>\n\\(?:<div[^>]*>\\)+We write Org …</div><div[^>]*> <pre class=\"src src-org\">#\\+begin_box\nHi Jasim\n" html))))

(deftest "an inner showcase's snapshot is not part of its outer's source, nor shown in it" [showcase]
  (let ((html (org-showcase-switch-tests--plain (org-export-string (org-showcase-switch-tests--snapshotted "
#+begin_org :ignore t :showcase t
#+begin_tip :showcase t
Inner.
#+end_tip
#+end_org")))))
    (should (s-contains? "<pre class=\"src src-org\">#+begin_tip :showcase t\nInner.\n#+end_tip</pre>" html))
    (should-not (s-contains? "RESULTS" html))))

(deftest "a showcase's panels take the box's color, which a file's header-args:box sets; cream by default" [showcase]
  (let ((showcase "#+begin_org :ignore t :showcase live\nHi\n#+end_org"))
    (should (= 2 (s-count-matches "background-color: #fffdf8;" (org-export-string showcase))))
    (should (= 2 (s-count-matches "background-color: #abcdef;"
                                  (org-export-string (concat "#+property: header-args:box :background-color \"#abcdef\"\n\n" showcase)))))))

;;; In the large: every showcase of a file

(org-deftest "org-showcase-failures names each showcase that renders otherwise than its snapshot, else is nil" [showcase]
  :text "
#+begin_box :showcase t
Hi
#+end_box

#+begin_box :showcase t
Bye
#+end_box"
  (org-showcase-refresh-buffer)
  (should-not (org-showcase-failures))
  (search-forward "<p>\nBye") (replace-match "<p>\nHo")
  (should (equal (org-showcase-failures)
                 (list (format "The box :showcase on line %s renders to html otherwise than its snapshot; C-c C-c on it takes a new one, if that is intended"
                               (progn (goto-char (point-min)) (search-forward "Bye") (1- (line-number-at-pos))))))))

(deftest "every showcase of the manual renders as its snapshot" [showcase manual]
  (let ((org-confirm-babel-evaluate nil)) ; Its guide's showcases define blocks.
    (should-not (org-showcase-failures (expand-file-name "~/org-special-block-extras/org-special-block-extras.org")))))

(deftest "every showcase of tests/demos.org, those that are tests rather than docs, renders as its snapshot" [showcase]
  (should-not (org-showcase-failures (expand-file-name "~/org-special-block-extras/tests/demos.org"))))

(org-deftest "a section's :showcase shows it as written, beside what it renders to; C-c C-c within it takes its snapshot" [showcase sections]
  :text "
* Greeting
:PROPERTIES:
:showcase: t
:END:
Hi *there*

* After
Untouched."
  :at "Hi"
  (org-ctrl-c-ctrl-c)
  (should (re-search-forward "^#\\+RESULTS\\[[[:xdigit:]]\\{10\\}\\]:" nil t))
  ;; The snapshot sits before the next heading, within the section, yet apart from its source.
  (should (< (point) (save-excursion (search-forward "* After"))))
  (should-not (org-showcase-failures))
  (let ((html (org-showcase-switch-tests--plain (org-export-as 'html nil nil t))))
    (should (string-match-p "We write Org …" html))
    (should (string-match-p "\\* Greeting\nHi \\*there\\*" html))
    (should (string-match-p "… and get this" html))
    (should (string-match-p "<b>there</b>" html))
    (should (string-match-p "Untouched" html)))
  (search-forward "<b>there</b>") (replace-match "<b>Here</b>")
  (should (string-match-p "The Greeting :showcase on line" (car (org-showcase-failures)))))

(org-deftest "a section tagged :showcase: keeps its heading, and shows its contents alone beside what they render to" [showcase sections]
  :text "
* Greeting :showcase:emacs:
:PROPERTIES:
:CUSTOM_ID: greet
:END:
Hi *there*

* After
Untouched."
  :at "Hi"
  (org-ctrl-c-ctrl-c)
  (should (re-search-forward "^#\\+RESULTS\\[[[:xdigit:]]\\{10\\}\\]:" nil t))
  (should-not (org-showcase-failures))
  (let* ((org-export-with-tags t) (html (org-showcase-switch-tests--plain (org-export-as 'html nil nil t))))
    (should (string-match-p "<h2 id=\"greet\">.*Greeting" html))
    (should (string-match-p "<pre class=\"src src-org\">Hi \\*there\\*</pre>" html))
    (should (string-match-p "<b>there</b>" html))
    (should (string-search "emacs" html))
    (should (= 1 (s-count-matches "We write Org …" html)))
    (should-not (string-search "showcase:" html))
    ;; Issue: the next heading was overwritten.
    (should (string-match-p "<h2[^>]*>.*After</h2>" html))))

(deftest "a page whose only keystroke or tooltip is in a showcase has their CSS and JS still; issue: it lacked both" [showcase]
  (let ((html (org-export-string-as "#+begin_org :ignore t :showcase t\nkbd:C-h_t [[tooltip:a][b]]\n#+end_org" 'html)))
    (should (string-search org--kbd-html-head html))
    (should (string-search "tooltip-box" html))))

(provide 'org-showcase-switch-tests)
(deftest "a showcase's [[NAME]] cites a math block's tag beside it, even one itself a showcase; issue: the link was unresolved" [showcase math]
  ;; A showcase renders its source as a document of its own, sans the page's math blocks, which showcases rewrite first.
  (dolist (math '("#+begin_math" "#+begin_math :showcase live"))
    (let ((html (org-showcase-switch-tests--plain (org-export-string (format "
#+begin_org :ignore t :showcase live
By [[splits][it]].
#+end_org

%s
a = b   teal:<<splits>>
#+end_math" math)))))
      (should (string-search "<a href=\"#mjx-eqn%3Asplits\">it</a>" html))
      ;; What we wrote is shown as written.
      (should (string-search "By [[splits][it]]." html)))))

(deftest "a showcase's maths cites a tag of prose's \\[…\\] within a showcase beside it; issue: the link led nowhere" [showcase math]
  (let ((html (org-export-string "
#+begin_org :ignore t :showcase live
\\[
x & = y   teal:<<telephone>>
\\]
#+end_org

#+name: calculation
#+begin_math :showcase live
  a
={ [[telephone][definition]] }
  b   orange:<<later>>
#+end_math

#+begin_org :ignore t :showcase live
By [[later][it]].
#+end_org")))
    (should (string-search "\\href{#mjx-eqn%3Atelephone}" html))
    (should (string-search "<a href=\"#mjx-eqn%3Alater\">it</a>" html))
    (should-not (string-search "osbe-link:" html))))

(deftest "an #+include:d showcase cites a tag of a math block beside it; issue: our manual, included, broke our blog's build" [showcase math]
  (let ((file (make-temp-file "included" nil ".org" "
#+begin_org :ignore t :showcase live
By [[splits][it]].
#+end_org

#+begin_math :showcase live
  a = b   teal:<<splits>>
#+end_math
")))
    (unwind-protect
        (should (string-search "<a href=\"#mjx-eqn%3Asplits\">it</a>" (org-export-string (format "#+include: %S" file))))
      (delete-file file))))

;;; org-showcase-switch-tests.el ends here

(deftest "a showcase's numbered gensyms are symbols still, as macros expanding a handler first called within it need" [showcase]
  (using (org-defblock gensym-check (&context raw-contents) (format "symbol? %s" (symbolp (gensym))))
    (should (string-search "symbol? t" (org--showcase-export "#+begin_gensym-check\n#+end_gensym-check" 'html)))))

(deftest "a showcase brought by an #+include: shows its footnotes' labels as written"
  (let ((file (make-temp-file "showcase" nil ".org" "#+begin_org :ignore t :showcase t\nHi[fn:a].\n\n[fn:a] A note.\n#+end_org\n")))
    (unwind-protect
        (let ((html (org-export-string-as (format "#+include: %s" file) 'html t)))
          (should (string-search "[fn:a]" html))
          (should-not (string-match-p "fn:-[0-9]" html)))
      (delete-file file))))
;;; :showcase "KEYS": what pressing keys does

(defconst org-showcase-switch-tests--split "#+begin_org :ignore t :showcase \"C-c C-v C-d\"
,#+begin_box Mind
One.
▮Two.
,#+end_box
#+end_org"
  "A showcase of splitting a block in two.")

(org-deftest "C-c C-c on a :showcase KEYS snapshots the Org that pressing KEYS at its ▮ leaves, and touches nothing else" [showcase keys]
  :text org-showcase-switch-tests--split
  :at "One"
  (org-ctrl-c-ctrl-c)
  (should (s-contains? "#+begin_export org
,#+begin_box Mind
One.
,#+end_box

,#+begin_box Mind
Two.
,#+end_box
#+end_export" (buffer-string)))
  (should (string-prefix-p org-showcase-switch-tests--split (buffer-string)))
  (should-not (s-contains? "begin_export html" (buffer-string)))
  (should-not (org-showcase-failures))
  (goto-char (point-max)) (search-backward "Two.") (replace-match "Too.")
  (should (string-match-p "has C-c C-v C-d do otherwise than its snapshot" (car (org-showcase-failures)))))

(deftest "a :showcase KEYS exports as its source, then what KEYS leave, captioned by KEYS: along HTML, LaTeX, and Markdown" [showcase keys]
  (let ((html (org-showcase-switch-tests--plain (org-export-string-as org-showcase-switch-tests--split 'html t)))
        (latex (org-export-string-as org-showcase-switch-tests--split 'latex t))
        (md (progn (require 'ox-md) (org-export-string-as org-showcase-switch-tests--split 'md t))))
    (should (string-match-p "▮Two" html))
    (should (string-match-p "press <kbd>C-c C-v C-d</kbd>" html))
    (should (= 3 (s-count-matches "begin_box Mind" html)))
    (should (string-match-p "|Two" latex))
    (should-not (string-match-p "▮" latex))
    (should (= 3 (s-count-matches "begin_box Mind" latex)))
    (should (string-match-p "press C-c C-v C-d" md))
    (should (= 3 (s-count-matches "begin_box Mind" md)))))

(deftest "a :showcase KEYS has prefix arguments, commands by name, and answers to prompts, spaces and ⏎ included" [showcase keys]
  (should (equal "Hi THERE" (org--showcase-press "Hi ▮there" "M-u")))
  (should (equal "Hi▮" (concat (org--showcase-press "▮Hi there you" "M-f C-u 2 M-d") "▮")))
  (should (equal "HI there" (org--showcase-press "Hi there" "M-x upcase-word RET")))
  (should (equal "#+begin_math :hints (beside folded)\nx\n#+end_math"
                 (org--showcase-press "#+begin_math\nx▮\n#+end_math" "C-c C-v C-j hints RET (beside SPC folded) RET"))))

(deftest "a :showcase KEYS whose keys err says so, and leaves no buffer behind" [showcase keys]
  (should-error (org--showcase-press "Hi" "M-x no-such-command-at-all RET"))
  (should-not (--some (string-prefix-p " *showcase*" (buffer-name it)) (buffer-list))))

(deftest "an #+include:d showcase keeps its src blocks, and runs them; issue: Babel had them first, so our guide's blocks were undefined" [showcase babel]
  (let ((file (make-temp-file "osbe-" nil ".org" "#+begin_org :ignore t :showcase t
,#+begin_src emacs-lisp :exports results :results none
(org-deflink osbe-included (label) \"Shout LABEL.\" :export (upcase label))
,#+end_src
[[osbe-included:hello]]
#+end_org"))
        (org-confirm-babel-evaluate nil))
    (unwind-protect
        (let ((html (org-showcase-switch-tests--plain (org-export-string-as (format "#+include: \"%s\"" file) 'html t))))
          (should (string-match-p "org-deflink osbe-included" html))
          (should (string-match-p "HELLO" html)))
      (delete-file file))))
