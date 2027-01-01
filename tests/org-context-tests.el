;;; org-context-tests.el --- Tests for the anaphors that &context replaces  -*- lexical-binding: t; -*-

;; What &context itself does is tested along with each macro that has it.

(unless (fboundp 'deftest)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

;; TODO: Axe this in January 2029, along with `org--context-legacy'.
(deftest "until 2029, blocks, links, and tags may still use the anaphors o-NAME, yet are told to ask by &context; those asking are told nothing" [context]
  (let ((org-export-before-parsing-functions nil) messages)
    (cl-flet ((told (form)
                (setq messages nil)
                (cl-letf (((symbol-function 'message) (lambda (&rest it) (push (apply #'format it) messages))))
                  (eval form t))
                messages))
      (unwind-protect
          (progn
            (should (equal (told '(org-defblock-only legacy () "Old." (format "%s %s" o-backend o-raw-contents)))
                           '("‘org-defblock legacy’: deprecated, and gone in January 2029: o-backend, o-raw-contents.  Ask by &context instead: (org-defblock legacy (⋯ &context backend raw-contents) ⋯)")))
            (should (s-contains? "html Hi" (org--legacy-block 'html "Hi")))
            (should (equal (told '(org-deflink legacy () "Old." :face (list o-label) :export (format "%s %s %s" o-label o-description o-backend)))
                           '("‘org-deflink legacy’: deprecated, and gone in January 2029: o-label, o-description, o-backend.  Ask by &context instead: (org-deflink legacy (⋯ &context label description backend) ⋯)")))
            (should (equal (org--legacy-link "a" "b" 'latex) "a b latex"))
            (should (equal (funcall (org-link-get-parameter "legacy" :face) "a") '("a")))
            (should (equal (told '(org-deftag legacy () "Old." (insert (format "%s %s" o-heading (or o-tag-args o-properties o-drawer o-backend)))))
                           '("‘org-deftag legacy’: deprecated, and gone in January 2029: o-backend, o-heading, o-tag-args, o-properties, o-drawer.  Ask by &context instead: (org-deftag legacy (⋯ &context backend heading tag-args properties drawer) ⋯)")))
            (with-org-test-buffer (:text "* Hi :legacy_x:")
              (org--legacy-tag 'html)
              (should (equal (s-trim (buffer-string)) "* Hi (x)")))
            ;; The new way is silent.
            (should-not (told '(org-defblock-only legacy (&context backend contents) "New." (format "%s %s" backend contents))))
            (should-not (told '(org-deflink legacy (label &optional description &context backend) "New." :export (format "%s %s" label backend))))
            (should-not (told '(org-deftag legacy (&context heading) "New." (insert heading)))))
        (setq org-link-parameters (assoc-delete-all "legacy" org-link-parameters))
        (mapc #'fmakunbound '(org--legacy-block org--legacy-link org--legacy-tag))))))

(provide 'org-context-tests)
;;; org-context-tests.el ends here
