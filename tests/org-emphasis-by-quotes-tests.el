;;; org-emphasis-by-quotes-tests.el --- Tests for emphasis beside “curly quotes”, and dashes  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(defconst org-emphasis-tests--markers
  '(("*" "<b>x</b>" bold) ("/" "<i>x</i>" italic) ("_" "<span class=\"underline\">x</span>" underline)
    ("+" "<del>x</del>" (:strike-through t)) ("=" "<code>x</code>" org-verbatim) ("~" "<code>x</code>" org-code))
  "Each (MARKER HTML FACE): how Org shows an x between two MARKERs, when exported and in a buffer.")

(defun org-emphasis-tests--html (org)
  "Returns ORG, a line of prose, as HTML, sans its paragraph."
  (org-special-block-extras-mode 1)
  (string-trim (org-export-string-as org 'html t '(:with-toc nil)) "<p>\n*" "\n*</p>\n*"))

(deftest "each emphasis marker may hug each curly quote, on export, as it may \" and '" [emphasis]
  (pcase-dolist (`(,marker ,html ,_) org-emphasis-tests--markers)
    (pcase-dolist (`(,open . ,close) '(("“" . "”") ("‘" . "’") ("«" . "»")))
      (should (equal (org-emphasis-tests--html (concat "a " open marker "x" marker close " b"))
                     (concat "a " open html close " b"))))))

(deftest "each quoted emphasis ends at its own quote, rather than running on to a later one" [emphasis]
  (should (equal (org-emphasis-tests--html "a “~x~-like ~y~” and ~z~") "a “<code>x</code>-like <code>y</code>” and <code>z</code>")))

(deftest "a buffer shows quoted emphasis in its marker's face, as it's exported" [emphasis]
  (org-special-block-extras-mode 1)
  (pcase-dolist (`(,marker ,_ ,face) org-emphasis-tests--markers)
    (with-temp-buffer
      (insert "a “" marker "x" marker "” b")
      (org-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "x")
      (should (member face (ensure-list (get-text-property (1- (point)) 'face))))
      (should-not (get-text-property (1- (point-max)) 'face)))))

(deftest "a --- right before any markup, a link, or a quote, is a dash" [emphasis]
  (pcase-dolist (`(,marker ,html ,_) org-emphasis-tests--markers)
    (should (equal (org-emphasis-tests--html (concat "a ---" marker "x" marker "--- b")) (concat "a &mdash;" html "&mdash; b")))
    (should (equal (org-emphasis-tests--html (concat "a ---“" marker "x" marker "”")) (concat "a &mdash;“" html "”"))))
  (should (string-prefix-p "a &mdash;<a href" (org-emphasis-tests--html "a ---[[https://orgmode.org][Org]]"))))

(deftest "a --- is left be within code, and when special strings are off" [emphasis]
  (should (equal (org-emphasis-tests--html "~a ---~") "<code>a ---</code>"))
  (should (string-search "a ---<i>x</i>" (org-emphasis-tests--html "#+options: -:nil\na ---/x/"))))
