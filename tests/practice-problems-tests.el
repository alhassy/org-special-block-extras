;;; practice-problems-tests.el --- The manual's solutions to its practice problems do what those ask  -*- lexical-binding: t; -*-

;; The problems' examples are rendered by our package's own blocks, and a solution is but Lisp on a page, which nothing
;; runs.  So we run each, in an Emacs of its own ---since a solution takes the place of our block of that name--- then
;; render the examples anew.

(unless (fboundp 'deftest)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(defun practice-problems-tests--article ()
  "Returns the manual's practice problems, sans their snapshots."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "org-special-block-extras.org" "~/org-special-block-extras"))
    (re-search-forward "^\\* Practice problems")
    (let ((text (buffer-substring (match-beginning 0) (progn (re-search-forward "^\\* ") (match-beginning 0)))))
      (replace-regexp-in-string "^#\\+RESULTS\\(?:.\\|\n\\)*?\n:end:\n" "" text))))

(defun practice-problems-tests--between (start end)
  "Returns each text of the article that is between lines START and END."
  (mapcar #'cadr (s-match-strings-all (format "^%s\n\\(\\(?:.\\|\n\\)*?\\)\n%s$" (regexp-quote start) (regexp-quote end))
                                      (practice-problems-tests--article))))

(defun practice-problems-tests--render (org)
  "Returns the (HTML LATEX) of ORG by the solutions, each replacing our package's block of that name."
  (let ((script (make-temp-file "practice" nil ".el")) (out (make-temp-file "practice" nil ".out")))
    (with-temp-file script
      (insert (format "%S\n" `(progn (setq load-path ',load-path org-confirm-babel-evaluate nil)
                                     (require 'org-special-block-extras)
                                     (org-special-block-extras-mode 1)))
              (s-join "\n\n" (practice-problems-tests--between "#+begin_src emacs-lisp :eval never" "#+end_src"))
              (format "\n%S\n" `(let ((org-export-with-toc nil))
                                  (with-temp-file ,out
                                    (prin1 (list (substring-no-properties (org-export-string-as ,org 'html t))
                                                 (substring-no-properties (org-export-string-as ,org 'latex t)))
                                           (current-buffer)))))))
    (unwind-protect
        (let ((log (with-output-to-string
                     (call-process (expand-file-name invocation-name invocation-directory) nil standard-output nil
                                   "-Q" "--batch" "-l" script))))
          (with-temp-buffer
            (insert-file-contents out)
            (if (= (point-min) (point-max)) (error "The solutions fail to run: %s" (s-right 600 log))
              (read (current-buffer)))))
      (delete-file script)
      (delete-file out))))

(deftest "the solutions to our practice problems do what those ask, in HTML and in LaTeX" [practice-problems]
  (should (= 4 (length (practice-problems-tests--between "#+begin_src emacs-lisp :eval never" "#+end_src"))))
  (-let* ((examples (practice-problems-tests--between "#+begin_org :ignore t :showcase t" "#+end_org"))
          ((html latex) (practice-problems-tests--render
                         (concat (s-join "\n\n" examples) "\n\nSee [[spoiler:teal][The ((moon))]]."))))
    (dolist (text (list html latex))
      ;; twice, then stutter 3
      (should (= 5 (s-count-matches "Are we there yet\\?" text)))
      (should (s-contains? "It's very, very, very far" text))
      (should (s-contains? "It's very, very, very, very, very, very far" text))
      ;; rename
      (should (s-contains? "Joseph said to his father, Jacob: “I saw eleven stars.”" text))
      (should (s-contains? "And Yusuf was right." text))
      ;; tree
      (should (s-contains? "\\[\\frac{\\displaystyle p \\qquad p ⇒ q}{q}[\\text{Modus Ponens}]\\]" text))
      (should (s-contains? "\\[\\frac{\\displaystyle a = b \\qquad \\frac{\\displaystyle c = b}{b = c}[\\text{Sym}]}{a = c}\
[\\text{Trans}]\\]" text))
      ;; solution
      (should (s-matches? "Solution\\(?:.\\|\n\\)*Did you actually try\\?\\(?:.\\|\n\\)*Solution, for real\\(?:.\\|\n\\)*1 \\+ 1 = 2" text))
      (should-not (s-contains? "@@" text)))
    ;; spoiler
    (should (s-contains? "Canada is <span class=\"hide\">Ottawa</span>; of Australia, <span class=\"hide\">Canberra</span>." html))
    (should (s-contains? ".hide       { color: pink; background: pink; }" html))
    (should (s-contains? "The <span class=\"hide\">moon</span>" html))
    (should-not (s-contains? "&lt;span" html))
    (should (s-contains? "Canada is ((Ottawa))" latex))))

(provide 'practice-problems-tests)
;;; practice-problems-tests.el ends here
