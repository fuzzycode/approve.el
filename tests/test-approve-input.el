;;; test-approve-input.el --- Tests for input buffers -*- lexical-binding: t; -*-

;;; Commentary:

;; Writing text in an input buffer: what C-c C-c and C-c C-k hand back,
;; the drafts kept for a target, the header line and the windows.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-input)
(require 'approve-test-helpers "helpers")

(defvar test-input--source nil
  "The buffer inputs are opened from.")

(defun test-input--open (&rest args)
  "Open an input from `test-input--source' with ARGS; return its buffer."
  (with-current-buffer test-input--source
    (apply #'approve-input-read args)))

(defun test-input--header (buffer)
  "Return the header line of BUFFER as text.
In batch, `format-mode-line' returns nothing, so this evaluates the
header line's form."
  (with-current-buffer buffer
    (substring-no-properties (eval (cadr header-line-format) t))))

(defun test-input--draft (target)
  "Return the draft of TARGET in `test-input--source'."
  (with-current-buffer test-input--source
    (approve-input-draft target)))

(defun test-input--kill-inputs ()
  "Kill every input buffer, keeping no draft."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*approve-input" (buffer-name buffer))
      (with-current-buffer buffer
        (setq approve-input--done t))
      (kill-buffer buffer))))

(describe "Input buffers"
  (before-each
    (setq test-input--source (generate-new-buffer "*test-input source*"))
    (switch-to-buffer test-input--source)
    (delete-other-windows))
  (after-each
    (test-input--kill-inputs)
    (kill-buffer test-input--source))

  (it "open below, in markdown, named after NAME, with INITIAL and point at its end"
    (let ((buffer (test-input--open :name "comment a.el:42" :initial "Hello")))
      (expect (buffer-name buffer) :to-equal "*approve-input: comment a.el:42*")
      (with-current-buffer buffer
        (expect (derived-mode-p 'gfm-mode) :to-be-truthy)
        (expect (buffer-string) :to-equal "Hello")
        (expect (point) :to-equal (point-max)))
      (expect (window-buffer (selected-window)) :to-be buffer)
      (expect (> (window-top-line (get-buffer-window buffer))
                 (window-top-line (get-buffer-window test-input--source)))
              :to-be-truthy)))

  (it "say in the header line what the text is for, where it goes, and the keys"
    (let ((header (test-input--header
                   (test-input--open :prompt "Comment on a.el:42"
                                     :context "pending review"))))
      (expect header :to-match "\\` Comment on a\\.el:42 · pending review ")
      (expect header :to-match "C-c C-c send · C-c C-k abort · C-c C-v preview\\'"))
    (expect (test-input--header (test-input--open :prompt "Review body"
                                                  :commit-label "submit"))
            :to-match "C-c C-c submit")
    (expect (test-input--header (test-input--open :prompt "New title" :single-line t))
            :to-match "C-c C-c send · C-c C-k abort\\'"))

  (it "name their keys even when hints are turned off, as they are bound"
    (let ((approve-show-hints nil)
          (buffer (test-input--open :prompt "Comment on a.el:42")))
      (expect (test-input--header buffer) :to-match "C-c C-c send · C-c C-k abort")
      (with-current-buffer buffer
        (use-local-map (define-keymap "C-c s" #'approve-input-commit
                                      "C-c C-k" #'approve-input-abort))
        ;; Rebound, it says the new key; unbound, the preview is left out.
        (expect (test-input--header buffer) :to-match "C-c s send · C-c C-k abort\\'"))))

  (it "hand the text to ON-COMMIT in the source buffer, and close"
    (let* ((sent nil)
           (buffer (test-input--open
                    :on-commit (lambda (text) (setq sent (list text (current-buffer)))))))
      (with-current-buffer buffer
        (insert "\n\nLooks good.\n\n  ")
        (approve-input-commit))
      (expect sent :to-equal (list "Looks good." test-input--source))
      (expect (buffer-live-p buffer) :to-be nil)
      (expect (window-list) :to-equal (list (selected-window)))
      (expect (window-buffer (selected-window)) :to-be test-input--source)))

  (it "refuse to send nothing, unless ALLOW-EMPTY"
    (let ((sent 'none))
      (with-current-buffer (test-input--open :on-commit (lambda (text) (setq sent text)))
        (insert "  \n")
        (expect (approve-input-commit) :to-throw 'user-error))
      (expect sent :to-be 'none)
      (with-current-buffer (test-input--open :allow-empty t
                                             :on-commit (lambda (text) (setq sent text)))
        (approve-input-commit))
      (expect sent :to-equal "")))

  (it "keep the text sent as the draft of its target until the caller drops it"
    (with-current-buffer (test-input--open :target '(reply "PRRT_1") :on-commit #'ignore)
      (insert "Done.")
      (approve-input-commit))
    (expect (test-input--draft '(reply "PRRT_1")) :to-equal "Done.")
    (with-current-buffer test-input--source
      (approve-input-clear-draft '(reply "PRRT_1")))
    (expect (test-input--draft '(reply "PRRT_1")) :to-be nil))

  (it "keep aborted text as a draft, and start from it next time"
    (let ((aborted nil))
      (with-current-buffer (test-input--open
                            :target '(reply "PRRT_1")
                            :on-abort (lambda () (setq aborted (current-buffer))))
        (insert "Half a thought")
        (approve-input-abort))
      (expect aborted :to-be test-input--source)
      (expect (window-list) :to-equal (list (selected-window)))
      (expect (test-input--draft '(reply "PRRT_1")) :to-equal "Half a thought")
      (with-current-buffer (test-input--open :target '(reply "PRRT_1") :initial "Other")
        (expect (buffer-string) :to-equal "Half a thought"))
      (with-current-buffer (test-input--open :target '(reply "PRRT_2") :initial "Other")
        (expect (buffer-string) :to-equal "Other"))))

  (it "drop the draft when the text is blank or what it started with"
    (with-current-buffer test-input--source
      (approve-session-map-put :drafts '(edit "IC_1") "Old draft"))
    (with-current-buffer (test-input--open :target '(edit "IC_1") :initial "Body")
      (erase-buffer)
      (insert "Body")
      (approve-input-abort))
    (expect (test-input--draft '(edit "IC_1")) :to-be nil)
    (with-current-buffer (test-input--open :target '(edit "IC_1") :initial "Body")
      (erase-buffer)
      (approve-input-abort))
    (expect (test-input--draft '(edit "IC_1")) :to-be nil))

  (it "keep the text of an input buffer killed without sending it"
    (with-current-buffer (test-input--open :target '(conversation))
      (insert "Unsent")
      (kill-buffer))
    (expect (test-input--draft '(conversation)) :to-equal "Unsent"))

  (it "keep no draft without a target"
    (with-current-buffer (test-input--open)
      (insert "Text")
      (approve-input-abort))
    (with-current-buffer test-input--source
      (expect (approve-session-get :drafts) :to-be nil)))

  (it "show the input already open for a target instead of a second one"
    (let ((first (test-input--open :target '(reply "PRRT_1"))))
      (with-current-buffer first
        (insert "Typing"))
      (select-window (get-buffer-window test-input--source))
      (expect (test-input--open :target '(reply "PRRT_1")) :to-be first)
      (expect (window-buffer (selected-window)) :to-be first)
      (with-current-buffer first
        (expect (buffer-string) :to-equal "Typing"))))

  (it "send the first line of a single-line input with RET or C-c C-c, trimmed"
    (let* ((sent nil)
           (buffer (test-input--open :single-line t :initial "  New title  "
                                     :on-commit (lambda (text) (setq sent text)))))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "\nignored")
        (expect (key-binding (kbd "RET")) :to-be #'approve-input-commit-line)
        (expect (key-binding (kbd "C-c C-c")) :to-be #'approve-input-commit)
        (approve-input-commit-line))
      (expect sent :to-equal "New title")))

  ;; Batch Emacs reads prompts from stdin, without a minibuffer, so
  ;; these run the minibuffer's setup in a buffer of their own.
  (it "give a minibuffer prompt of Approve C-c C-c, over the prompt's own keys"
    (let ((own (define-keymap "RET" #'exit-minibuffer "C-g" #'abort-minibuffers)))
      (with-temp-buffer
        (use-local-map own)
        (approve-input-with-submit-key
          (run-hooks 'minibuffer-setup-hook))
        (expect (key-binding (kbd "C-c C-c")) :to-be #'approve-input-minibuffer-submit)
        (expect (key-binding (kbd "RET")) :to-be #'exit-minibuffer))
      ;; Only the prompt it wraps: the setup is gone after it.
      (with-temp-buffer
        (use-local-map own)
        (run-hooks 'minibuffer-setup-hook)
        (expect (key-binding (kbd "C-c C-c")) :to-be nil))))

  (it "submit the minibuffer with C-c C-c by running what RET runs there"
    (let ((ran nil))
      (with-temp-buffer
        (use-local-map (define-keymap "RET" (lambda () (interactive) (setq ran this-command))))
        (approve-input-minibuffer-submit)
        (expect ran :to-be (key-binding (kbd "RET"))))))

  (it "stay open when the buffer the text was for is gone"
    (let ((buffer (test-input--open :on-commit #'ignore)))
      (kill-buffer test-input--source)
      (with-current-buffer buffer
        (insert "Precious")
        (expect (approve-input-commit) :to-throw 'user-error))
      (expect (buffer-live-p buffer) :to-be-truthy)
      (setq test-input--source (generate-new-buffer "*test-input source*")))))

(defun test-input--highlighted (buffer)
  "Return the text of the lines highlighted as a target in BUFFER."
  (with-current-buffer buffer
    (mapcar (lambda (overlay)
              (string-trim (approve-render-strip-decorations
                            (buffer-substring (overlay-start overlay)
                                              (overlay-end overlay)))))
            (sort (seq-filter (lambda (overlay)
                                (eq (overlay-get overlay 'face) 'approve-target))
                              (overlays-in (point-min) (point-max)))
                  (lambda (a b) (< (overlay-start a) (overlay-start b)))))))

(defconst test-input--range
  '(:kind lines :path "internal/parser/parser.go"
          :start-side "RIGHT" :start-line 13 :side "RIGHT" :line 14)
  "Two added lines of parser.go in the medium PR.")

(describe "The lines a comment is on"
  :var (pr)
  (before-all
    (approve-test-with-fixture "medium"
      (setq pr (approve-test-open-pr "medium"))
      (with-current-buffer pr
        (magit-section-show (approve-test-find-section 'approve-file-section
                                                       "internal/parser/parser.go")))))
  (after-all
    (kill-buffer pr))
  (before-each
    (switch-to-buffer pr)
    (delete-other-windows))
  (after-each
    (test-input--kill-inputs))

  (it "stay highlighted in the PR buffer, across redraws, until the input closes"
    (let ((buffer (with-current-buffer pr
                    (approve-input-read :lines test-input--range)))
          (lines '("if err != nil {" "return nil, fmt.Errorf(\"lookup 14: %w\", err)")))
      (expect (test-input--highlighted pr) :to-equal lines)
      (with-current-buffer pr
        (approve-pr-redraw))
      (expect (test-input--highlighted pr) :to-equal lines)
      (with-current-buffer buffer
        (approve-input-abort))
      (expect (test-input--highlighted pr) :to-be nil)))

  (it "suggest a change of their new side with C-c C-s, point in the block"
    (with-current-buffer (with-current-buffer pr
                           (approve-input-read :lines test-input--range
                                               :initial "Let callers override it:"))
      (expect (test-input--header (current-buffer)) :to-match "C-c C-s suggest\\'")
      (expect (key-binding (kbd "C-c C-s")) :to-be #'approve-input-insert-suggestion)
      (approve-input-insert-suggestion)
      (expect (buffer-string)
              :to-equal (concat "Let callers override it:\n```suggestion\n"
                                "\tif err != nil {\n"
                                "\t\treturn nil, fmt.Errorf(\"lookup 14: %w\", err)\n"
                                "```\n"))
      (expect (buffer-substring (line-beginning-position) (point))
              :to-equal "\t\treturn nil, fmt.Errorf(\"lookup 14: %w\", err)")
      (expect (test-input--header (current-buffer)) :not :to-match "suggest")))

  (it "suggest only the new side of a range over removed and added lines"
    (with-current-buffer (with-current-buffer pr
                           (approve-input-read
                            :suggest t
                            :lines (append '(:start-side "LEFT" :start-line 13)
                                           test-input--range)))
      (expect (buffer-string) :to-match "\\````suggestion\n\tif err != nil {\n")
      (expect (buffer-string) :not :to-match "oldStep")))

  (it "refuse to suggest without lines, or on removed lines only"
    (with-current-buffer (with-current-buffer pr (approve-input-read))
      (expect (approve-input-insert-suggestion) :to-throw 'user-error))
    (let ((removed '(:kind lines :path "internal/parser/parser.go"
                           :start-side "LEFT" :start-line 13 :side "LEFT" :line 14)))
      (with-current-buffer (with-current-buffer pr (approve-input-read :lines removed))
        (expect (test-input--header (current-buffer)) :not :to-match "suggest")
        (expect (approve-input-insert-suggestion) :to-throw 'user-error))
      (expect (with-current-buffer pr (approve-input-read :lines removed :suggest t))
              :to-throw 'user-error)))

  (it "keep no draft of a suggestion left as it was opened"
    (with-current-buffer (with-current-buffer pr
                           (approve-input-read :suggest t :lines test-input--range
                                               :target '(comment "suggest")))
      (approve-input-abort))
    (expect (with-current-buffer pr (approve-input-draft '(comment "suggest")))
            :to-be nil)))

(describe "The preview of an input"
  :var (pr sent)
  (before-all
    (approve-test-with-fixture "medium"
      (setq pr (approve-test-open-pr "medium"))))
  (after-all
    (kill-buffer pr))
  (before-each
    (switch-to-buffer pr)
    (delete-other-windows)
    (setq sent nil))
  (after-each
    (test-input--kill-inputs))

  (it "shows the text as GitHub renders it, beside the input, until it closes"
    (let ((approve-api-transport
           (lambda (request)
             (push request sent)
             (run-at-time 0 nil (plist-get request :on-success)
                          "<p>Ask <strong>@bob-example</strong></p>" nil)
             nil))
          (approve-api-timeout nil)
          (inhibit-message t)
          (input (with-current-buffer pr
                   (approve-input-read :name "comment a.el:42"))))
      (with-current-buffer input
        (insert "Ask **@bob-example**")
        (expect (key-binding (kbd "C-c C-v")) :to-be #'approve-input-preview)
        (approve-input-preview))
      (expect (plist-get (car sent) :resource) :to-equal "/markdown")
      (expect (plist-get (car sent) :reader) :to-be 'text)
      (expect (plist-get (car sent) :payload)
              :to-equal '((text . "Ask **@bob-example**") (mode . "gfm")
                          (context . "acme-example/rocket")))
      (let ((preview (approve-test-wait-for
                      (lambda () (get-buffer "*approve-preview: comment a.el:42*")))))
        (approve-test-wait-for (lambda () (get-buffer-window preview)))
        (with-current-buffer preview
          (expect (buffer-string) :to-equal "Ask @bob-example\n")
          (expect (get-text-property 5 'face) :to-equal 'bold))
        (with-current-buffer input
          (approve-input-abort))
        (expect (buffer-live-p preview) :to-be nil))))

  (it "has nothing to show for an empty text"
    (with-current-buffer (with-current-buffer pr (approve-input-read))
      (expect (approve-input-preview) :to-throw 'user-error)))

  (it "shows a title on the first line above the rest, which alone GitHub renders"
    (let ((approve-api-transport
           (lambda (request)
             (push request sent)
             (run-at-time 0 nil (plist-get request :on-success) "<p>Why.</p>" nil)
             nil))
          (approve-api-timeout nil)
          (inhibit-message t)
          (input (with-current-buffer pr
                   (approve-input-read :name "new" :title t))))
      (with-current-buffer input
        (insert "Fix the parser\n\nWhy.")
        (approve-input-preview))
      (expect (alist-get 'text (plist-get (car sent) :payload)) :to-equal "Why.")
      (let ((preview (approve-test-wait-for
                      (lambda () (get-buffer "*approve-preview: new*")))))
        (approve-test-wait-for (lambda () (with-current-buffer preview
                                            (> (buffer-size) 0))))
        (with-current-buffer preview
          (expect (buffer-string) :to-equal "Fix the parser\n\nWhy.\n")
          (expect (get-text-property 1 'face) :to-be 'approve-title))))))

(defconst test-input--metadata
  '(("queries/metadata/mentionable-users.graphql"
     (data (repository
            (__typename . "Repository") (id . "R_1")
            (mentionableUsers
             (totalCount . 2) (pageInfo (hasNextPage) (endCursor . "c"))
             (nodes ((__typename . "User") (id . "U_a") (login . "alice-example")
                     (name . "Alice Example"))
                    ((__typename . "User") (id . "U_z") (login . "zed-example")
                     (name . "Zed Example")))))))
    ("queries/metadata/recent-refs.graphql"
     (data (search (nodes ((__typename . "Issue") (id . "I_9") (number . 9)
                           (title . "Crash on empty files") (state . "OPEN"))
                          ((__typename . "PullRequest") (id . "PR_7") (number . 7)
                           (title . "Faster lexer") (state . "MERGED") (isDraft))))))
    ("/emojis"
     (tada . "https://github.githubassets.com/images/icons/emoji/unicode/1f389.png?v8")
     (taco . "https://github.githubassets.com/images/icons/emoji/unicode/1f32e.png?v8")
     (octocat . "https://github.githubassets.com/images/icons/emoji/octocat.png?v8")))
  "GitHub's answers to the metadata requests, by query file or resource.")

(defun test-input--metadata-transport (request)
  "Answer REQUEST from `test-input--metadata', later."
  (let ((body (cdr (assoc (or (plist-get request :name) (plist-get request :resource))
                          test-input--metadata))))
    (run-at-time 0 nil (plist-get request :on-success) (copy-tree body) nil)
    nil))

(defun test-input--complete (buffer text)
  "Put TEXT in the input BUFFER and return what completion offers after it.
The value is (CANDIDATES NOTES EXIT), or nil when nothing completes."
  (with-current-buffer buffer
    (erase-buffer)
    (insert text)
    (when-let* ((completion (approve-input-completion-at-point)))
      (pcase-let* ((`(,start ,end ,table . ,props) completion)
                   (candidates (all-completions (buffer-substring start end) table)))
        (list candidates
              (mapcar (plist-get props :annotation-function) candidates)
              (plist-get props :exit-function))))))

(describe "Completion in an input"
  :var (pr input)
  (before-all
    (approve-test-with-fixture "medium"
      (setq pr (approve-test-open-pr "medium")))
    (switch-to-buffer pr)
    (delete-other-windows)
    (approve-metadata-clear-cache)
    (let ((approve-api-transport #'test-input--metadata-transport)
          (approve-api-timeout nil))
      (setq input (with-current-buffer pr (approve-input-read)))
      (approve-test-wait-for (lambda ()
                               (with-current-buffer pr
                                 (and (approve-metadata 'mentionable-users)
                                      (approve-metadata 'refs)
                                      (approve-metadata 'emoji)))))))
  (after-all
    (test-input--kill-inputs)
    (kill-buffer pr)
    (approve-metadata-clear-cache))

  (it "offers people after @: the PR's first, its author ahead, never the viewer"
    (pcase-let ((`(,people ,notes) (test-input--complete input "Thanks @")))
      (expect (car people) :to-equal "alice-example")
      (expect (car notes) :to-equal "  Alice Example · author")
      (expect (car (last people)) :to-equal "zed-example")
      (expect (seq-count (lambda (login) (equal login "alice-example")) people)
              :to-equal 1)
      (expect people :to-contain "fixture-ci")
      (expect (nth (seq-position people "fixture-ci") notes) :to-equal "  bot")
      (expect people :not :to-contain "vera-example"))
    (expect (car (test-input--complete input "@bo")) :to-equal '("bob-example")))

  (it "finds people by name too, listed under it, and completes to the login"
    (pcase-let ((`(,people ,notes ,exit) (test-input--complete input "Thanks @Al")))
      (expect people :to-equal '("Alice Example"))
      (expect notes :to-equal '("  @alice-example · author"))
      (with-current-buffer input
        (insert "ice Example")
        (funcall exit "Alice Example" 'finished)
        (expect (buffer-string) :to-equal "Thanks @alice-example")))
    (expect (car (test-input--complete input "@zed")) :to-equal '("zed-example"))
    (expect (car (test-input--complete input "@Zed")) :to-equal '("Zed Example")))

  (it "finds people by name with the completion styles that leave matching to the table"
    (pcase-let ((`(,_ ,_ ,table . ,_)
                 (with-current-buffer input
                   (erase-buffer)
                   (insert "@")
                   (approve-input-completion-at-point))))
      (let ((completion-category-defaults nil)
            (completion-category-overrides nil))
        (dolist (style '(basic partial-completion substring emacs22))
          (let ((completion-styles (list style)))
            (expect (car (completion-all-completions "Zed" table nil 3))
                    :to-equal "Zed Example")
            (expect (completion-try-completion "Zed" table nil 3)
                    :to-equal '("Zed Example" . 11)))))
      ;; Orderless sends its patterns in `completion-regexp-list'.
      (let ((completion-regexp-list '("Exa" "Ze")))
        (expect (all-completions "" table) :to-equal '("Zed Example")))))

  (it "completes what names share up to a space, which would end the mention"
    (let ((table (approve-input--table '("fuzzycode" "borg") 'approve-person
                                       '(("Björn Larsson" "fuzzycode")
                                         ("Björn Borg" "borg")))))
      (expect (try-completion "Bj" table) :to-equal "Björn")
      (expect (all-completions "Bj" table) :to-equal '("Björn Larsson" "Björn Borg"))
      (expect (try-completion "Björn L" table) :to-equal "Björn Larsson")
      (expect (try-completion "fu" table) :to-equal "fuzzycode")
      (expect (test-completion "Björn Borg" table) :to-be-truthy)))

  (it "offers issues and pull requests after #, by number"
    (pcase-let ((`(,refs ,notes) (test-input--complete input "Fixes #")))
      (expect refs :to-contain "9")
      (expect (nth (seq-position refs "9") notes)
              :to-equal "  Crash on empty files · open issue")
      (expect (nth (seq-position refs "7") notes)
              :to-equal "  Faster lexer · merged pull request")))

  (it "offers emoji after a colon, and closes the one chosen"
    (pcase-let ((`(,emoji ,notes ,exit) (test-input--complete input "Nice :ta")))
      (expect emoji :to-equal '("tada" "taco"))
      (expect notes :to-equal '("  🎉" "  🌮"))
      (with-current-buffer input
        (insert "da")
        (funcall exit "tada" 'finished)
        (expect (buffer-string) :to-equal "Nice :tada:"))))

  (it "leaves e-mail addresses, URLs, headings and words alone"
    (dolist (text '("mail me@exa" "https://x" "a:b" "##" "x#1" "Note: "))
      (expect (test-input--complete input text) :to-be nil)))

  (it "inserts a mention with C-c @"
    (with-current-buffer input
      (expect (key-binding (kbd "C-c @")) :to-be #'approve-input-insert-mention)
      (erase-buffer)
      (insert "Ask ")
      (approve-input-insert-mention "bob-example")
      (insert "or @")
      (approve-input-insert-mention "carol-example")
      (expect (buffer-string) :to-equal "Ask @bob-example or @carol-example ")))

  (it "inserts the login of a person chosen by name with C-c @"
    (with-current-buffer input
      (erase-buffer)
      (insert "Ask ")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (car (all-completions "Zed" table)))))
        (call-interactively #'approve-input-insert-mention))
      (expect (buffer-string) :to-equal "Ask @zed-example "))))

(describe "Completion before the metadata arrives"
  (it "offers the people the PR shows"
    (approve-metadata-clear-cache)
    (let (pr)
      (approve-test-with-fixture "medium"
        (setq pr (approve-test-open-pr "medium")))
      (unwind-protect
          (let ((input (with-current-buffer pr (approve-input-read))))
            (expect (car (test-input--complete input "@"))
                    :to-equal '("alice-example" "dave-example" "bob-example"
                                "carol-example" "fixture-ci"))
            (expect (test-input--complete input ":ta") :to-be nil))
        (test-input--kill-inputs)
        (kill-buffer pr)))))

(defconst test-input--template
  (concat "Fix the parser\n"
          "\n"
          "<!-- Thanks for the change! -->\n"
          "## Description\n"
          "<!-- What does it change,\n"
          "     and why? -->\n"
          "\n"
          "## Type of change\n"
          "- [ ] Bug fix\n"
          "- [x] New feature\n"
          "\n"
          "```\n"
          "## not a heading\n"
          "- [ ] not a task\n"
          "```\n"
          "<!-- - [ ] nor this -->\n"
          "## Checklist\n"
          "## Notes\n")
  "A pull request's text: a title, then a template.")

(defun test-input--line-at (position)
  "Return the line at POSITION and the column of POSITION in it."
  (save-excursion
    (goto-char position)
    (list (buffer-substring-no-properties (line-beginning-position) (line-end-position))
          (current-column))))

(describe "Templates in an input"
  :var (input)
  (before-each
    (setq test-input--source (generate-new-buffer "*test-input source*"))
    (switch-to-buffer test-input--source)
    (delete-other-windows)
    (setq input (test-input--open :prompt "New pull request" :title t
                                  :initial test-input--template))
    (set-buffer input))
  (after-each
    (test-input--kill-inputs)
    (kill-buffer test-input--source))

  (it "go from place to place: the title, under headings past their hints, tasks"
    (goto-char (point-min))
    (expect (key-binding (kbd "C-c C-n")) :to-be #'approve-input-next-place)
    (expect (key-binding (kbd "C-c C-p")) :to-be #'approve-input-previous-place)
    (let ((visited nil))
      (while (condition-case nil (progn (approve-input-next-place) t) (user-error nil))
        (push (test-input--line-at (point)) visited))
      (expect (nreverse visited)
              :to-equal '(("Fix the parser" 14)
                          ("" 0)                     ; under Description
                          ("- [ ] Bug fix" 6)        ; under Type of change
                          ("- [x] New feature" 6)
                          ("## Checklist" 12)        ; a heading with none
                          ("" 0))))                  ; under Notes, at the end
    (approve-input-previous-place)
    (expect (test-input--line-at (point)) :to-equal '("## Checklist" 12))
    (goto-char (point-min))
    (expect (approve-input-previous-place) :to-throw 'user-error))

  (it "name the next place in the header line, in a template only"
    (expect (test-input--header input) :to-match "C-c C-n next place · C-c C-v preview\\'")
    (erase-buffer)
    (insert "Just text")
    (expect (test-input--header input) :not :to-match "next place"))

  (it "count the tasks done in the header line, as they are checked"
    (expect (test-input--header input) :to-match "New pull request · 1/2 tasks done ")
    (goto-char (point-min))
    (search-forward "Bug fix")
    (expect (key-binding (kbd "C-c C-x")) :to-be #'approve-input-toggle-task)
    (approve-input-toggle-task)
    (expect (test-input--line-at (line-beginning-position)) :to-equal '("- [x] Bug fix" 0))
    (expect (test-input--header input) :to-match "2/2 tasks done")
    (approve-input-toggle-task)
    (expect (test-input--header input) :to-match "1/2 tasks done"))

  (it "check every task of a region, or uncheck them when all are done"
    (let ((inhibit-message t)
          (start (progn (goto-char (point-min)) (search-forward "- [ ] Bug")
                        (line-beginning-position)))
          (end (progn (search-forward "New feature") (point))))
      (approve-input-toggle-task start end)
      (expect (buffer-substring-no-properties start end)
              :to-equal "- [x] Bug fix\n- [x] New feature")
      (approve-input-toggle-task start end)
      (expect (buffer-substring-no-properties start end)
              :to-equal "- [ ] Bug fix\n- [ ] New feature")
      (expect (approve-input-toggle-task (point-min) (save-excursion
                                                       (goto-char (point-min))
                                                       (line-end-position)))
              :to-throw 'user-error)))

  (it "make a list item a task, start one on an empty line, and say where they can't"
    (erase-buffer)
    (insert "Title\n\n* item\n  \nText")
    (goto-char (point-min))
    (forward-line 2)
    (approve-input-toggle-task)
    (forward-line 1)
    (approve-input-toggle-task)
    (insert "tests")
    (expect (buffer-string) :to-equal "Title\n\n* [ ] item\n  - [ ] tests\nText")
    (forward-line 1)
    (expect (approve-input-toggle-task) :to-throw 'user-error))

  (it "insert a <details> block, point in its summary, around the region if any"
    (erase-buffer)
    (insert "Title\n\nLog:")
    (expect (key-binding (kbd "C-c C-d")) :to-be #'approve-input-insert-details)
    (approve-input-insert-details)
    (insert "Output")
    (expect (buffer-string) :to-equal
            "Title\n\nLog:\n<details>\n<summary>Output</summary>\n\n\n\n</details>")
    (erase-buffer)
    (insert "Title\n\none\ntwo\nthree")
    (approve-input-insert-details (progn (goto-char (point-min)) (forward-line 3) (point))
                                  (point-max))
    (insert "Lines")
    (expect (buffer-string) :to-equal
            "Title\n\none\n<details>\n<summary>Lines</summary>\n\ntwo\nthree\n\n</details>"))

  (it "check a task with RET in evil's normal state, else do what markdown-do does"
    (goto-char (point-min))
    (search-forward "Bug fix")
    (approve-input-dwim)
    (expect (test-input--line-at (line-beginning-position)) :to-equal '("- [x] Bug fix" 0))
    (spy-on 'markdown-do)
    (goto-char (point-min))
    (approve-input-dwim)
    (expect 'markdown-do :to-have-been-called))

  (it "draw the title as one, and refuse to send none"
    (font-lock-ensure)
    (expect (get-text-property 1 'face) :to-be 'approve-input-title)
    (expect (memq 'approve-input-title (ensure-list (get-text-property
                                                     (progn (goto-char (point-min))
                                                            (forward-line 3) (point))
                                                     'face)))
            :to-be nil)
    (goto-char (point-min))
    (delete-region (point) (line-end-position))
    (expect (approve-input-commit) :to-throw 'user-error '("The first line is the title: write one")))

  (it "split a title from its body"
    (expect (approve-input-title-and-body "  Fix it \n\n \nBecause.\n\n")
            :to-equal '("Fix it" . "Because."))
    (expect (approve-input-title-and-body "Fix it") :to-equal '("Fix it" . ""))))

;;; test-approve-input.el ends here
