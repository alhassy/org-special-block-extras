;;; org-deftag-tests.el --- Tests for org-deftag: tags as functions on Org sections  -*- lexical-binding: t; -*-

(unless (fboundp 'define-org-call-test)
  (load-file (expand-file-name "~/org-special-block-extras/tests/org-test-utils.el")))

;; A tag that shows exactly what it was given: [heading | color | size | backend].
;; We unhook it at once, so it never rewrites the exports of other tests; the relation calls it directly.
(org-deftag test-shout (&optional color size &context heading backend)
  "Replace the heading with what the tag received."
  (insert (format "[%s | %s | %s | %s]" heading color size backend)))
(remove-hook 'org-export-before-parsing-functions #'org--test-shout-tag)

(snap-define-relation org-deftag (input output)
  "Running `org--test-shout-tag' over the Org INPUT yields OUTPUT, modulo trailing whitespace per line."
  (let ((actual (with-org-test-buffer (:text (lf-string input))
                  (org--test-shout-tag 'html)
                  (buffer-string)))
        (trim (lambda (s) (replace-regexp-in-string "[ \t]+$" "" s))))
    (should (equal (funcall trim output) (funcall trim actual)))
    (list :output actual)))

;;; Which sections a tag visits

(define-org-deftag-test "org-deftag rewrites each tagged section, consecutive siblings included, and leaves the rest be"
  :input "* One :test-shout_red:
          * Two :test-shout_blue:
          * Plain
          * Three :test-shout_green:"
  :output "[* One | red | nil | html]
[* Two | blue | nil | html]
* Plain
[* Three | green | nil | html]
")

;;; Where a tag's arguments come from

(define-org-deftag-test "org-deftag reads arguments from the tag, underscore-separated"
  :input "* Loud :test-shout_red_big:"
  :output "[* Loud | red | big | html]
")

(define-org-deftag-test "org-deftag reads arguments from properties when the tag is bare"
  :input "* Quiet :test-shout:
          :PROPERTIES:
          :COLOR: blue
          :SIZE: small
          :END:"
  :output "[* Quiet | blue | small | html]
")

(define-org-deftag-test "org-deftag reads omitted trailing arguments from properties"
  :input "* Mixed :test-shout_red:
          :PROPERTIES:
          :SIZE: small
          :END:"
  :output "[* Mixed | red | small | html]
")

(define-org-deftag-test "org-deftag prefers the tag over a property of the same name"
  :input "* Both :test-shout_red:
          :PROPERTIES:
          :COLOR: blue
          :END:"
  :output "[* Both | red | nil | html]
")

(define-org-deftag-test "org-deftag binds nil when neither tag nor property gives an argument"
  :input "* Bare :test-shout:"
  :output "[* Bare | nil | nil | html]
")

(define-org-deftag-test "org-deftag ignores case in tags and property names"
  :input "* Shouting :TEST-SHOUT:
          :PROPERTIES:
          :Color: blue
          :END:"
  :output "[* Shouting | blue | nil | html]
")

;;; Which sections, and which tags, are touched

(define-org-deftag-test "org-deftag keeps a section's other tags"
  :input "* Busy :draft:test-shout_red:keep:"
  :output "[* Busy :draft:keep: | red | nil | html]
")

(define-org-deftag-test "org-deftag leaves untagged sections untouched, property drawers and all"
  :input "* Plain
          :PROPERTIES:
          :CUSTOM_ID: plain-id
          :END:
          * Loud :test-shout_red:"
  :output "* Plain
:PROPERTIES:
:CUSTOM_ID: plain-id
:END:
[* Loud | red | nil | html]
")

(define-org-deftag-test "org-deftag does not fire for a tag that merely shares its name as a prefix"
  :input "* Different :test-shouty_red:"
  :output "* Different :test-shouty_red:")

(define-org-deftag-test "org-deftag rewrites every tagged section, at any depth"
  :input "* One :test-shout_red:
          ** Two :test-shout_blue:
          *** Three :test-shout:"
  :output "[* One | red | nil | html]
[** Two | blue | nil | html]
[*** Three | nil | nil | html]
")

;;; What the body asks for by &context, and the export hook

(deftest "org-deftag offers every property as properties, keyed by downcased keywords"
  (org-deftag test-props (&context properties)
    "Replace the heading with its properties."
    (insert (format "%S" properties)))
  (unwind-protect
      (with-org-test-buffer (:text "
* Heading :test-props:
:PROPERTIES:
:COLOR: blue
:Custom_Id: x
:END:
")
        (org--test-props-tag 'html)
        (should (equal "blue" (plist-get (car (read-from-string (buffer-string))) :color)))
        (should (equal "x" (plist-get (car (read-from-string (buffer-string))) :custom_id))))
    (remove-hook 'org-export-before-parsing-functions #'org--test-props-tag)))

(deftest "org-deftag runs during export, asking for the export backend"
  (org-deftag test-backend (&context backend)
    "Replace the heading with the backend's name."
    (insert (format "Exported to %s." backend)))
  (unwind-protect
      (progn
        (should (s-contains-p "Exported to latex." (org-export-string "* Heading :test-backend:" 'latex)))
        (should (s-contains-p "Exported to html." (org-export-string "* Heading :test-backend:" 'html))))
    (remove-hook 'org-export-before-parsing-functions #'org--test-backend-tag)))

(deftest "org-deftag returns its function and hooks it into export"
  (let ((org-export-before-parsing-functions nil))
    (should (eq #'org--test-hooked-tag (org-deftag test-hooked () "Do nothing." nil)))
    (should (memq #'org--test-hooked-tag org-export-before-parsing-functions))))

;;; Arglists: cl-defun-style, with defaults and &key

(org-deftag test-cl (&optional (color "pink") size &key (note "none"))
  "Replace the heading with COLOR, SIZE, and NOTE."
  (insert (format "[%s | %s | %s]" color size note)))
(remove-hook 'org-export-before-parsing-functions #'org--test-cl-tag)

(defun org-test--run-tag (tag input)
  "(TAG, INPUT) ↦ the Org INPUT after running the tag function TAG over it, for HTML."
  (with-org-test-buffer (:text (lf-string input))
    (funcall tag 'html)
    (s-trim (buffer-string))))

(define-org-call-test "cl-defun-style org-deftag falls back to &optional defaults"
  :call (org-test--run-tag #'org--test-cl-tag "* Heading :test-cl:")
  :returns "[pink | nil | none]")

(define-org-call-test "cl-defun-style org-deftag binds &key arguments from properties only, never from tag items"
  :call (org-test--run-tag #'org--test-cl-tag "* Heading :test-cl_red_big_ignored:
                                                 :PROPERTIES:
                                                 :NOTE: from the drawer
                                                 :END:")
  :returns "[red | big | from the drawer]")

(define-org-call-test "cl-defun-style org-deftag falls back to an &key default when the property is absent"
  :call (org-test--run-tag #'org--test-cl-tag "* Heading :test-cl_red_big_ignored:")
  :returns "[red | big | none]")

(define-org-call-test "org--deftag-parse-args reads cl-defun-style arglists"
  :call (org--deftag-parse-args '(&optional (color "pink") size &key note))
  :returns ((color "pink" t) (size nil t) (note nil nil)))

(deftest "org--deftag-parse-args rejects a flattened arglist"
  (should-error (org--deftag-parse-args '(color "pink" size nil))))

(deftest "org--deftag-parse-args rejects arguments before &optional or &key"
  (should-error (org--deftag-parse-args '(color &optional size))))

;;; Edge cases of headings: planning lines, colons in titles, and Org's special properties

(org-deftag test-special (&key file tags)
  "Replace the heading with FILE and TAGS, which only properties may give."
  (insert (format "[%s | %s]" file tags)))
(remove-hook 'org-export-before-parsing-functions #'org--test-special-tag)

(deftest "org-deftag removes a section's property drawer even beneath a planning line"
  (let ((result (org-test--run-tag #'org--test-shout-tag "* Heading :test-shout_red:
                                                            SCHEDULED: <2026-10-13 Tue>
                                                            :PROPERTIES:
                                                            :SIZE: big
                                                            :END:
                                                            Body.")))
    (should (s-contains-p "| red | big |" result))
    (should-not (s-contains-p ":PROPERTIES:" result))))

(define-org-call-test "org-deftag ignores its name within a heading's title, outside its trailing tags"
  :call (org-test--run-tag #'org--test-shout-tag "* Ratio a:test-shout:b")
  :returns "* Ratio a:test-shout:b")

(define-org-call-test "org-deftag binds &key arguments named after Org's special properties, such as FILE, only from the drawer"
  :call (org-test--run-tag #'org--test-special-tag "* Heading :test-special:")
  :returns "[nil | nil]")

(deftest "org-deftag gives a backend deriving from html, or latex, as html, or latex, as org-deflink does"
  (org-export-define-derived-backend 'osbe-derived-html 'html)
  (org-export-define-derived-backend 'osbe-derived-latex 'latex)
  (org-deftag test-backend (&context backend)
    "Replace the heading with the backend's name."
    (insert (format "Exported to %s." backend)))
  (unwind-protect
      (progn
        (should (s-contains-p "Exported to html." (org-export-string "* Heading :test-backend:" 'osbe-derived-html)))
        (should (s-contains-p "Exported to latex." (org-export-string "* Heading :test-backend:" 'osbe-derived-latex))))
    (remove-hook 'org-export-before-parsing-functions #'org--test-backend-tag)))

;;; What the body sees

(deftest "a tag's &context item not on offer, or one named as an argument too, is refused as the tag expands"
  (should (string-match-p "‘org-deftag typo’ asks for :headnig"
                          (cadr (should-error (macroexpand-all '(org-deftag typo (&context headnig) "Doc." headnig))))))
  (should (string-match-p "heading is both an argument and in &context"
                          (cadr (should-error (macroexpand-all '(org-deftag twice (&optional heading &context heading) "Doc." heading)))))))

(deftest "a tag's &context item may go by another name, an argument's default may use it, and nothing else of ours is seen"
  (let ((org-export-before-parsing-functions nil) (line "mine"))
    (eval `(let ((line ,line) (items "mine, too"))
             (org-deftag test-hygiene (&optional (title (string-trim-left text "[* ]+")) &context ((:heading text)))
               "Show what we see." (insert (format "%s | %s | %s" title line items))))
          t)
    (should (equal "Hi | mine | mine, too" (org-test--run-tag #'org--test-hygiene-tag "* Hi :test-hygiene:")))))

(provide 'org-deftag-tests)
;;; org-deftag-tests.el ends here
