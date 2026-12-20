;;; test-approve-ai-section.el --- Tests for an AI's answer in a section, and its order -*- lexical-binding: t; -*-

;;; Commentary:

;; The `section' output (decision D74): the answer after the
;; description, streamed, with markdown's faces and its paths as
;; buttons; how it went; outdated after a push; one for each action.
;; The `order' output: the diff's files in the order the answer names
;; them, at once.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-ai-section)
(require 'approve-ai-order)
(require 'approve-dev)
(require 'approve-test-helpers "helpers")

(defconst test-ai-section--path "internal/parser/parser.go"
  "A changed file of the medium fixture.")

(defmacro test-ai-section--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer, with an AI and no actions."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let* ((approve-clone-directories nil)
            (approve-use-nerd-icons nil)
            (approve-ai-actions nil)
            (approve-ai-actions-by-repository nil)
            (approve-ai-backend (approve-dev-make-ai-backend '("x")))
            (approve-diff-orders approve-diff-orders)
            (buffer (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))))))

(defun test-ai-section--start (&optional action label)
  "Start an answer of ACTION, LABEL, in the section output; return its callbacks."
  (approve-ai-section-output (list :action (or action 'summary) :label (or label "Summary")
                                   :name "claude")))

(defun test-ai-section--section (&optional action)
  "Return the section of ACTION's answer, after a redraw, or nil."
  (approve-pr-redraw)
  (approve-test-find-section 'approve-ai-section (or action 'summary)))

(defun test-ai-section--heading (section)
  "Return the heading of SECTION, without properties."
  (string-trim-right
   (buffer-substring-no-properties (oref section start)
                                   (save-excursion (goto-char (oref section start))
                                                   (line-end-position)))))

(defun test-ai-section--body (section)
  "Return the body of SECTION, without properties."
  (buffer-substring-no-properties (oref section content) (oref section end)))

(describe "approve-ai-section-output"
  (it "shows the answer after the description, as it comes, then whole"
    (test-ai-section--with-medium
      (let ((callbacks (test-ai-section--start))
            (head (substring (approve-pr-field 'headRefOid) 0 7)))
        (let ((section (test-ai-section--section)))
          (expect (test-ai-section--heading section)
                  :to-equal (concat "✦ Summary · claude · writing… · for " head))
          (let* ((siblings (oref (oref section parent) children))
                 (index (seq-position siblings section)))
            (expect (oref (nth (1- index) siblings) type)
                    :to-be 'approve-description-section)))
        (funcall (plist-get callbacks :on-text) "Adds a ")
        (funcall (plist-get callbacks :on-text) "parser.")
        (expect (test-ai-section--body (test-ai-section--section))
                :to-equal "  Adds a parser.\n\n")
        (funcall (plist-get callbacks :on-done) "Adds a parser, with tests.")
        (let ((section (test-ai-section--section)))
          (expect (test-ai-section--heading section)
                  :to-equal (concat "✦ Summary · claude · 0:00 · for " head))
          (expect (test-ai-section--body section)
                  :to-equal "  Adds a parser, with tests.\n\n")))))

  (it "shows the markdown with its faces, and the paths as buttons to the diff"
    (test-ai-section--with-medium
      (funcall (plist-get (test-ai-section--start) :on-done)
               (concat "# Parser\n\nSee `" test-ai-section--path ":13`."))
      (let ((section (test-ai-section--section)))
        (goto-char (oref section content))
        (search-forward "# Parser")
        (expect (get-text-property (1- (point)) 'face) :to-be-truthy)
        (expect (get-text-property (1- (point)) 'face)
                :to-equal (get-text-property (1- (point)) 'font-lock-face))
        (search-forward test-ai-section--path)
        (let ((button (button-at (1- (point)))))
          (expect button :to-be-truthy)
          (expect (button-get button 'approve-line) :to-be 13)
          (spy-on 'approve-nav-goto-diff-line)
          (push-button (1- (point)))
          (expect 'approve-nav-goto-diff-line :to-have-been-called-with
                  (list :kind 'line :path test-ai-section--path :side "RIGHT" :line 13))))))

  (it "says what failed, and when it was stopped, keeping what came"
    (test-ai-section--with-medium
      (let ((callbacks (test-ai-section--start)))
        (funcall (plist-get callbacks :on-text) "Half")
        (funcall (plist-get callbacks :on-error) "claude exited with code 1")
        (let ((section (test-ai-section--section)))
          (expect (test-ai-section--heading section) :to-match "· claude · failed · for ")
          (expect (test-ai-section--body section)
                  :to-equal "  Half\n  ✗ claude exited with code 1\n\n")))
      (let ((callbacks (test-ai-section--start)))
        (funcall (plist-get callbacks :on-text) "Some")
        (funcall (plist-get callbacks :on-stop) nil)
        (expect (test-ai-section--heading (test-ai-section--section))
                :to-match "· claude · stopped after 0:00 · for "))))

  (it "says it is outdated when the head isn't the one it was asked for"
    (test-ai-section--with-medium
      (funcall (plist-get (test-ai-section--start) :on-done) "Old.")
      (plist-put (approve-ai-section-answer 'summary) :head "0123456789abcdef")
      (expect (test-ai-section--heading (test-ai-section--section))
              :to-equal "✦ Summary · claude · 0:00 · for 0123456 · outdated")))

  (it "keeps one section for each action, in the actions' order, the last answer each"
    (test-ai-section--with-medium
      (let ((approve-ai-actions '((risks :label "Risks" :prompt "x" :output section)
                                  (summary :label "Summary" :prompt "y" :output section))))
        (funcall (plist-get (test-ai-section--start 'summary) :on-done) "First.")
        (funcall (plist-get (test-ai-section--start 'risks "Risks") :on-done) "Risky.")
        (funcall (plist-get (test-ai-section--start 'summary) :on-done) "Second.")
        (approve-pr-redraw)
        (let ((sections (seq-filter (lambda (section) (eq (oref section type) 'approve-ai-section))
                                    (oref magit-root-section children))))
          (expect (mapcar (lambda (section) (oref section value)) sections)
                  :to-equal '(risks summary))
          (expect (test-ai-section--body (cadr sections)) :to-equal "  Second.\n\n")))))

  (it "shows nothing without an AI"
    (test-ai-section--with-medium
      (funcall (plist-get (test-ai-section--start) :on-done) "A summary.")
      (let ((approve-ai-backend nil))
        (expect (test-ai-section--section) :to-be nil))
      (expect (test-ai-section--section) :to-be-truthy))))

(describe "approve-ai-order-output"
  (it "puts the diff's files in the order the answer names them, at once"
    (test-ai-section--with-medium
      (funcall (plist-get (approve-ai-order-output (list :action 'review :label "Review order"))
                          :on-done)
               "1. internal/parser/parser.go:13\n2. go.mod\n3. internal/parser/parser.go\nnot/a/file.go")
      (expect (approve-diff-order-current) :to-be 'review)
      (expect (plist-get (approve-ai-order 'review) :paths)
              :to-equal '("internal/parser/parser.go" "go.mod"))
      (expect (plist-get (approve-ai-order 'review) :head)
              :to-equal (approve-pr-field 'headRefOid))
      (let ((paths (mapcar (lambda (file) (alist-get 'path file)) (approve-sections-diff-files))))
        (expect (seq-take paths 4)
                :to-equal '("internal/parser/parser.go" "go.mod"
                            ".github/workflows/ci.yml" "CHANGELOG.md")))
      (expect (nth 1 (assq 'review approve-diff-orders)) :to-equal "Review order")))

  (it "says when the answer names no file of the pull request, and keeps the order"
    (test-ai-section--with-medium
      (spy-on 'message)
      (funcall (plist-get (approve-ai-order-output (list :action 'review :label "Review order"))
                          :on-done)
               "Start with the tests.")
      (expect (approve-diff-order-current) :to-be approve-diff-order)
      (expect 'message :to-have-been-called-with
              "Approve: %s named no file of the pull request" "Review order")))

  (it "sorts every file alike in a pull request without its order"
    (test-ai-section--with-medium
      (expect (funcall (approve-ai-order--key 'review) '((path . "go.mod"))) :to-be 0))))

(provide 'test-approve-ai-section)

;;; test-approve-ai-section.el ends here
