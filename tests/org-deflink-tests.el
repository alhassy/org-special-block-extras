;;; org-deflink-tests.el --- Tests for `org-deflink' -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

(deftest "Test that a simple org-deflink creates an export function."
  (org-deflink shout (label &optional description)
               "Capitalize text"
               [:help-echo "SHOUT!"]
               (upcase (or description label)))
  (should (fboundp 'org--shout-link))
  (should (equal (org--shout-link "hi" nil 'html) "HI"))
  (should (equal (org--shout-link "ho" "yo" 'html) "YO")))

(deftest "Ensure help-echo falls back to default when not explicitly provided."
  (org-deflink whisper () "Lowercase fallback")
  (let ((res (org-element-interpret-data
              '(link (:type "whisper" :path "HELLO")))))
    (should (string-match "HELLO" res))))

(deftest "Ensure local bindings work in both display and body."
  (org-deflink boldwrap (label &optional description)
               "Wrap with <b> tag"
               [:let (wraptag "<b>")
                     :help-echo "Boldify!"]
               (format "%s%s%s" wraptag (or description label) "</b>"))
  (should (equal (org--boldwrap-link "yes" nil 'html) "<b>yes</b>")))

(deftest "Test that a custom face is evaluated and returns a plist."
  (org-deflink greenlink (label &optional description)
               "Green text"
               [:face '(:foreground "green")]
               (format "<span style=\"color:green\">%s</span>" (or description label)))
  (let* ((face-fn (plist-get (cdr (assoc "greenlink" org-link-parameters)) :face)))
    (should (equal (funcall face-fn "green-text") '(:foreground "green")))))

(deftest "a link sans a :face of its own looks as Org's links do, so readers see they may click it"
  (unwind-protect
      (progn (org-deflink test-faceless (label) "A link sans a face." (format "%s" label))
             (should (eq (funcall (org-link-get-parameter "test-faceless" :face) "Fold") 'org-link)))
    (setq org-link-parameters (assoc-delete-all "test-faceless" org-link-parameters))))

(deftest "Test that :follow executes correctly and can use prefix arg."
  (let ((followed nil))
    (org-deflink test-follow (label)
                 "Follow test"
                 [:follow (setq followed label)]
                 (format "Ignored"))
    (let* ((follow-fn (plist-get (cdr (assoc "test-follow" org-link-parameters)) :follow)))
      (funcall follow-fn "payload" nil)
      (should (equal followed "payload")))))

(defvar org-deflink-test--keymap-actions nil
  "Scratch list populated by the keymaplink :keymap action in tests.")

(deftest "Test that keys are bound to the keymap properly."
  (setq org-deflink-test--keymap-actions nil)
  (org-deflink keymaplink ()
               "Test keys"
               [:keymap ("x" (push 'x org-deflink-test--keymap-actions))]
               (format "no-op"))
  (let* ((map (plist-get (cdr (assoc "keymaplink" org-link-parameters)) :keymap)))
    (should (keymapp map))
    (funcall (lookup-key map (kbd "x")))
    (should (equal org-deflink-test--keymap-actions '(x)))))

;;; Arglists: the label and description by position, all else by &context

(org-deflink test-arg-shout (label &optional description)
  "Shout the description, else the label."
  :export (upcase (or description label)))

(org-deflink test-arg-whisper (label &optional (description "psst") &context backend)
  "Whisper the label, with a default description, asking for the backend."
  :export (format "%s/%s/%s" (downcase label) description backend))

(org-deflink test-arg-face (label)
  "The arglist's names also reach the display forms, such as :face."
  :face (list :foreground label)
  :export label)

(define-org-call-test "org-deflink binds the arglist's first name to the label"
  :call (org--test-arg-shout-link "hi" nil 'html)
  :returns "HI")

(define-org-call-test "org-deflink binds the arglist's second name to the description"
  :call (org--test-arg-shout-link "hi" "yo" 'html)
  :returns "YO")

(define-org-call-test "org-deflink falls back to an arglist default, and gives the backend by &context"
  :call (org--test-arg-whisper-link "HI" nil 'latex)
  :returns "hi/psst/latex")

(deftest "org-deflink arglist names reach the :face display form"
  (should (equal '(:foreground "green")
                 (funcall (plist-get (cdr (assoc "test-arg-face" org-link-parameters)) :face) "green"))))

(deftest "a link's &context item not on offer, or one named as an argument too, is refused as the link expands"
  (should (string-match-p "‘org-deflink typo’ asks for :bakcend"
                          (cadr (should-error (macroexpand-all '(org-deflink typo (label &context bakcend) :export bakcend))))))
  (should (string-match-p "backend is both an argument and in &context"
                          (cadr (should-error (macroexpand-all '(org-deflink twice (label &key backend &context backend) :export label)))))))

(deftest "a link may ask for its format when hovered, and for the prefix argument when followed; elsewhere, each is nil"
  (unwind-protect
      (let (followed)
        (eval '(org-deflink test-context (label &context ((:format written)) prefix backend)
                 "Shows what it is given."
                 :help-echo (format "%s|%s|%s|%s" label written prefix backend)
                 :follow (message "%s|%s|%s|%s" label written prefix backend)
                 :export (format "%s|%s|%s|%s" label written prefix backend)) t)
        (should (equal (org--test-context-link "a" nil 'html) "a|nil|nil|html"))
        (cl-letf (((symbol-function 'message) (lambda (&rest it) (setq followed (apply #'format it)))))
          (funcall (org-link-get-parameter "test-context" :follow) "a" '(4)))
        (should (equal followed "a|nil|(4)|nil"))
        (pcase-dolist (`(,link . ,format) '(("test-context:a" . "plain") ("<test-context:a>" . "angle") ("[[test-context:a]]" . "bracket")))
          (with-org-test-buffer (:text link)
            (goto-char (point-min)) (search-forward "context")
            (should (equal (funcall (org-link-get-parameter "test-context" :help-echo) nil nil (point))
                           (format "a|%s|nil|nil" format))))))
    (setq org-link-parameters (assoc-delete-all "test-context" org-link-parameters))))

;;; Within Emacs: tooltips and navigation

(org-deftest "org-deflink's default tooltip shows a bracket link's description, leaving the kill ring alone"
  :text "See [[test-arg-shout:hi][hey there]]."
  (let ((kill-ring nil)
        (position (progn (goto-char (point-min)) (search-forward "hey") (point))))
    (should (s-contains-p "hey there" (funcall (org-link-get-parameter "test-arg-shout" :help-echo) nil nil position)))
    (should (null kill-ring))))

(org-deftest "org-this-link-next skips text that merely ends with the link's type"
  :text "[[test-arg-shout:a]], then xtest-arg-shout:no, then [[test-arg-shout:yes]]"
  (goto-char 3)
  (should (equal (org-link-at-point) "test-arg-shout:"))
  (org-this-link-next)
  (should (looking-at "yes")))

(deftest "C-h, C-n, and C-p keep their usual meaning in an Org buffer, off our links; issue #63"
  (with-temp-buffer
    (org-mode)
    (org-special-block-extras-mode 1)
    (should-not (eq (key-binding (kbd "C-h")) #'org-this-link-show-docs))
    (should-not (eq (key-binding (kbd "C-n")) #'org-this-link-next))
    (should-not (eq (key-binding (kbd "C-p")) #'org-this-link-previous))))

(provide 'org-deflink-tests)
;;; org-deflink-tests.el ends here

;;;; Named arguments

(deftest "a link's label may hold its block's arguments, as the block's own #+begin_ line does"
  (should (equal (org--box-link "Title :background-color pink" "Words" 'html)
                 (org--box-block 'html "Words" "Title" :background-color 'pink :contents-occur-as-link-description t)))
  (should-not (equal (org--box-link "Title :background-color pink" "Words" 'html)
                     (org--box-link "Title" "Words" 'html))))

(deftest "org-deflink's &key arguments are read from the label, each falling back to its default"
  (unwind-protect
      (progn
        (eval '(org-deflink test-keys (label &optional description &key (end "!") color &context backend)
                 "Shouts." :face (list :foreground color)
                 :export (format "%s%s%s" (or description label) end (if (eq backend 'html) (or color "") "?"))) t)
        (should (equal (org--test-keys-link "hi :color red" nil 'latex) "hi!?"))
        (should (equal (org--test-keys-link "hi" nil 'html) "hi!"))
        (should (equal (org--test-keys-link "hi :end ?!" nil 'html) "hi?!"))
        (should (equal (org--test-keys-link "hi there :color #ff0066 :end \"? ?\"" "yo" 'html) "yo? ?#ff0066"))
        ;; A :word we don't declare is the label's own; once the arguments open, it is a mistake.
        (should (equal (org--test-keys-link "mind :the gap" nil 'html) "mind :the gap!"))
        (should-error (org--test-keys-link "hi :end ? :colour red" nil 'html))
        ;; Within Emacs, too.
        (should (equal (funcall (org-link-get-parameter "test-keys" :face) "hi :color red") '(:foreground red)))
        (defvar org-babel-default-header-args:test-keys)
        (let ((org-babel-default-header-args:test-keys '((:end . "…"))))
          (should (equal (org--test-keys-link "hi" nil 'html) "hi…"))))
    (setq org-link-parameters (assoc-delete-all "test-keys" org-link-parameters))))

(deftest "a link's label is split at the first key it takes"
  (should (equal (org--link-arguments "Why not? :color red :n 2" '(:color :n)) '("Why not?" :color red :n 2)))
  (should (equal (org--link-arguments ":copy :title Mind the gap" '(:copy :title)) '("" :copy t :title "Mind the gap")))
  (should (equal (org--link-arguments "see :x" '(:color)) '("see :x")))
  (should (equal (org--link-arguments nil '(:color)) '(nil))))
