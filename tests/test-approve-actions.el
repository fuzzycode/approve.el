;;; test-approve-actions.el --- Tests for the action pipeline -*- lexical-binding: t; -*-

;;; Commentary:

;; The pipeline every change on GitHub runs (flow F00), in the medium
;; PR, with a fake SEND that the tests answer: what it refuses, the
;; text it asks for, the marks while GitHub has not answered, and what
;; success and failure leave behind.  One test goes through the
;; mutation queue to a fake transport.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-actions)
(require 'approve-test-helpers "helpers")

(defconst test-actions--path "internal/parser/parser.go"
  "The file of the medium PR the tests act on; it is expanded.")

(defconst test-actions--range
  '(:kind lines :path "internal/parser/parser.go"
          :start-side "RIGHT" :start-line 13 :side "RIGHT" :line 14)
  "Two added lines of parser.go in the medium PR.")

(defvar test-actions--sent nil
  "What the fake SEND got: (TEXT CALLBACK ERRORBACK BUFFER), or nil.")

(defvar test-actions--said nil
  "The last message shown, or nil.")

(defun test-actions--send (text callback errorback)
  "Fake SEND: remember TEXT, CALLBACK and ERRORBACK, answer nothing yet."
  (setq test-actions--sent (list text callback errorback (current-buffer))))

(defun test-actions--answer (result)
  "Confirm the last SEND with RESULT, as GitHub would."
  (funcall (nth 1 test-actions--sent) result))

(defun test-actions--refuse (err)
  "Fail the last SEND with ERR, as GitHub would."
  (funcall (nth 2 test-actions--sent) err))

(defun test-actions--marked (buffer)
  "Return the text of the lines of BUFFER marked in flight, in order.
No icon follows them (decision D14): a mark with one is returned as
\(TEXT ICON)."
  (with-current-buffer buffer
    (mapcar (lambda (overlay)
              (let ((text (string-trim (approve-render-strip-decorations
                                        (buffer-substring (overlay-start overlay)
                                                          (overlay-end overlay))))))
                (if (or (overlay-get overlay 'after-string)
                        (overlay-get overlay 'before-string))
                    (list text 'icon)
                  text)))
            (sort (seq-filter (lambda (overlay)
                                (eq (overlay-get overlay 'face) 'approve-inflight))
                              (overlays-in (point-min) (point-max)))
                  (lambda (a b) (< (overlay-start a) (overlay-start b)))))))

(defun test-actions--kill-inputs ()
  "Kill every input buffer, keeping no draft."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*approve-input" (buffer-name buffer))
      (with-current-buffer buffer
        (setq approve-input--done t))
      (kill-buffer buffer))))

(defun test-actions--file-marks ()
  "Return marks of the heading and the entry of `test-actions--path'."
  `((section approve-file-section ,test-actions--path)
    (section approve-file-entry-section ,test-actions--path)))

(defun test-actions--goto (text)
  "Move point to the first TEXT in the current buffer."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0)))

(describe "The action pipeline"
  :var (pr)
  (before-all
    (approve-test-with-fixture "medium"
      (setq pr (approve-test-open-pr "medium"))
      (with-current-buffer pr
        ;; A file's marks are on its diff heading and its row in the list.
        (approve-test-show-file-list)
        (magit-section-show (approve-test-find-section 'approve-file-section
                                                       test-actions--path)))))
  (after-all
    (kill-buffer pr))
  (before-each
    (setq test-actions--sent nil
          test-actions--said nil)
    (spy-on 'message :and-call-fake
            (lambda (format-string &rest args)
              (setq test-actions--said
                    (and format-string (apply #'format-message format-string args)))))
    (switch-to-buffer pr)
    (delete-other-windows)
    (with-current-buffer pr
      (deactivate-mark)
      (approve-session-put :inflight nil)
      (approve-session-put :drafts nil)
      (approve-action--decorate)))
  (after-each
    (test-actions--kill-inputs))

  (describe "approve-action-context"
    (it "is the context at point when the command applies to its kind"
      (with-current-buffer pr
        (test-actions--goto "internal/parser/lexer.go")
        (let ((context (approve-action-context '(file) "Put point on a file")))
          (expect (plist-get context :kind) :to-be 'file)
          (expect (plist-get context :path) :to-equal "internal/parser/lexer.go"))
        (expect (plist-get (approve-action-context) :kind) :to-be 'file)
        (expect (plist-get (approve-action-context
                            (lambda (context) (plist-get context :path)))
                           :kind)
                :to-be 'file)))

    (it "says what the command needs elsewhere"
      (with-current-buffer pr
        (test-actions--goto "internal/parser/lexer.go")
        (expect (approve-action-context '(thread) "Put point on a thread")
                :to-throw 'user-error '("Put point on a thread"))
        (expect (approve-action-context #'ignore "Put point on a thread")
                :to-throw 'user-error '("Put point on a thread"))))

    (it "applies to the section around point when not to the thing at point"
      (with-current-buffer pr
        (goto-char (oref (approve-test-find-section 'approve-issue-comment-section
                                                    "IC_kwDOVM-W6WgSu2tHHg")
                         start))
        (search-forward "@bob-example")
        (backward-char 2)
        (expect (plist-get (approve-context-at-point) :kind) :to-be 'user)
        (expect (plist-get (approve-action-context '(issue-comment)) :kind)
                :to-be 'issue-comment)
        (expect (plist-get (approve-action-context '(user issue-comment)) :kind)
                :to-be 'user)))

    (it "refuses where no pull request has loaded"
      (with-temp-buffer
        (expect (approve-action-context) :to-throw 'user-error
                '("Not in an Approve pull request buffer")))))

  (it "says why not, before asking for text or sending"
    (with-current-buffer pr
      (expect (approve-action-run :why-not "You can't resolve this thread"
                                  :input '(:prompt "Reply" :target (reply "x"))
                                  :send #'test-actions--send)
              :to-throw 'user-error '("You can't resolve this thread")))
    (expect test-actions--sent :to-be nil)
    (expect (one-window-p) :to-be-truthy))

  (it "marks the target in flight while GitHub has not answered, across redraws"
    (with-current-buffer pr
      (approve-action-run :marks (test-actions--file-marks) :send #'test-actions--send)
      (expect (car test-actions--sent) :to-be nil)
      (expect (nth 3 test-actions--sent) :to-be pr)
      (expect (length (approve-session-get :inflight)) :to-equal 1)
      (let ((marked (test-actions--marked pr)))
        (expect (length marked) :to-equal 2)
        (dolist (line marked)
          (expect line :to-match "parser\\.go")))
      (approve-pr-redraw)
      (expect (length (test-actions--marked pr)) :to-equal 2)
      (test-actions--answer nil)
      (expect (test-actions--marked pr) :to-be nil)
      (expect (approve-session-get :inflight) :to-be nil)))

  (it "marks diff lines, dimmed, with no icon"
    (with-current-buffer pr
      (approve-action-run :marks `((lines ,test-actions--range)) :send #'test-actions--send)
      (expect (test-actions--marked pr)
              :to-equal '("if err != nil {"
                          "return nil, fmt.Errorf(\"lookup 14: %w\", err)"))
      (test-actions--refuse '(approve-api-error "Nope"))
      (expect (test-actions--marked pr) :to-be nil)))

  (it "keeps the marks of two actions apart"
    (with-current-buffer pr
      (approve-action-run :marks (test-actions--file-marks) :send #'test-actions--send)
      (let ((first test-actions--sent))
        (approve-action-run :marks (test-actions--file-marks) :send #'test-actions--send)
        (expect (length (approve-session-get :inflight)) :to-equal 2)
        (funcall (nth 1 first) nil)
        (expect (length (approve-session-get :inflight)) :to-equal 1)
        (expect (length (test-actions--marked pr)) :to-equal 2)
        (test-actions--answer nil)
        (expect (test-actions--marked pr) :to-be nil))))

  (it "on success, runs DONE with the result, then redraws with the marks gone"
    (spy-on 'approve-pr-redraw :and-call-through)
    (let (done)
      (with-current-buffer pr
        (approve-action-run :marks (test-actions--file-marks) :send #'test-actions--send
                            :done (lambda (result)
                                    (setq done (list result (current-buffer)
                                                     (length (approve-session-get :inflight))))))
        (test-actions--answer 'the-result))
      (expect done :to-equal (list 'the-result pr 1))
      (expect 'approve-pr-redraw :to-have-been-called)
      (expect (test-actions--marked pr) :to-be nil)
      (expect test-actions--said :to-be nil)))

  (it "on failure, drops the marks and says what failed and why"
    (let ((done nil))
      (with-current-buffer pr
        (approve-action-run :what "resolve the thread" :marks (test-actions--file-marks)
                            :send #'test-actions--send
                            :done (lambda (_) (setq done t)))
        (test-actions--refuse '(approve-api-graphql-error "Could not resolve thread")))
      (expect done :to-be nil)
      (expect (test-actions--marked pr) :to-be nil)
      (expect (with-current-buffer pr (approve-session-get :inflight)) :to-be nil)
      (expect test-actions--said
              :to-equal "Approve: could not resolve the thread: Could not resolve thread")))

  (it "says when a rate limit resets"
    (with-current-buffer pr
      (approve-action-run :what "reply" :send #'test-actions--send)
      (test-actions--refuse (list 'approve-api-rate-limited "Rate limit"
                                  :reset (float-time (encode-time '(0 30 14 1 1 2027 nil nil nil))))))
    (expect test-actions--said :to-equal
            "Approve: could not reply: Rate limit (the limit resets at 14:30)"))

  (it "asks for the text first, starting from its draft, and drops the draft once sent"
    (with-current-buffer pr
      (approve-session-map-put :drafts '(reply "PRRT_x") "Draft"))
    (let ((input (with-current-buffer pr
                   (approve-action-run :what "reply"
                                       :input '(:prompt "Reply to @bob" :target (reply "PRRT_x"))
                                       :marks (test-actions--file-marks)
                                       :send #'test-actions--send))))
      (expect test-actions--sent :to-be nil)
      (with-current-buffer input
        (expect (buffer-string) :to-equal "Draft")
        (goto-char (point-max))
        (insert " and more")
        (approve-input-commit)))
    (expect (car test-actions--sent) :to-equal "Draft and more")
    (expect (length (test-actions--marked pr)) :to-equal 2)
    (expect (with-current-buffer pr (approve-input-draft '(reply "PRRT_x")))
            :to-equal "Draft and more")
    (with-current-buffer pr
      (test-actions--answer nil))
    (expect (with-current-buffer pr (approve-input-draft '(reply "PRRT_x"))) :to-be nil))

  (it "keeps the text as a draft when GitHub refuses it, and says so"
    (let ((input (with-current-buffer pr
                   (approve-action-run :what "reply"
                                       :input '(:target (reply "PRRT_y"))
                                       :send #'test-actions--send))))
      (with-current-buffer input
        (insert "Precious")
        (approve-input-commit)))
    (with-current-buffer pr
      (test-actions--refuse '(approve-api-network-error "Network down")))
    (expect (with-current-buffer pr (approve-input-draft '(reply "PRRT_y")))
            :to-equal "Precious")
    (expect test-actions--said :to-equal
            "Approve: could not reply: Network down; your text is kept as a draft"))

  (it "sends nothing when the text is aborted"
    (with-current-buffer (with-current-buffer pr
                           (approve-action-run :input '(:target (reply "PRRT_z"))
                                               :send #'test-actions--send))
      (insert "Later")
      (approve-input-abort))
    (expect test-actions--sent :to-be nil)
    (expect (with-current-buffer pr (approve-input-draft '(reply "PRRT_z")))
            :to-equal "Later"))

  (it "drops the marks when SEND fails before it starts"
    (with-current-buffer pr
      (expect (approve-action-run :marks (test-actions--file-marks)
                                  :send (lambda (&rest _) (error "Bug")))
              :to-throw 'error '("Bug"))
      (expect (approve-session-get :inflight) :to-be nil)
      (expect (test-actions--marked pr) :to-be nil)))

  (it "drops the marks and redraws when DONE fails"
    (spy-on 'approve-pr-redraw :and-call-through)
    (with-current-buffer pr
      (approve-action-run :marks (test-actions--file-marks) :send #'test-actions--send
                          :done (lambda (_) (error "Bug")))
      (expect (test-actions--answer nil) :to-throw 'error '("Bug"))
      (expect (approve-session-get :inflight) :to-be nil)
      (expect 'approve-pr-redraw :to-have-been-called)
      (expect (test-actions--marked pr) :to-be nil)))

  (it "patches the store from a mutation through the queue, then redraws"
    (let* ((thread (with-current-buffer pr
                     (oref (approve-test-find-section 'approve-thread-section) value)))
           (sent nil)
           (approve-api-timeout nil)
           (approve-api-transport
            (lambda (request)
              (setq sent request)
              (run-at-time 0 nil (plist-get request :on-success)
                           `((data (resolveReviewThread
                                    (thread (__typename . "PullRequestReviewThread")
                                            (id . ,thread) (isResolved . t)))))
                           nil)
              nil)))
      (spy-on 'approve-pr-redraw :and-call-through)
      (with-current-buffer pr
        (expect (approve-model-get "PullRequestReviewThread" thread 'isResolved) :to-be nil)
        (approve-action-run
         :what "resolve the thread"
         :marks `((section approve-thread-section ,thread))
         :send (lambda (_text callback errorback)
                 (approve-api-mutate
                  "mutation($id: ID!) { resolveReviewThread(input: {threadId: $id}) { thread { __typename id isResolved } } }"
                  `((id . ,thread))
                  :callback (lambda (data) (funcall callback (approve-model-patch data)))
                  :errorback errorback)))
        (expect (test-actions--marked pr) :not :to-be nil)
        (approve-test-wait-for (lambda () (null (approve-session-get :inflight))))
        (expect (plist-get sent :variables) :to-equal `((id . ,thread)))
        (expect (approve-model-get "PullRequestReviewThread" thread 'isResolved) :to-be t)
        (expect 'approve-pr-redraw :to-have-been-called)
        (expect (test-actions--marked pr) :to-be nil)))))

(describe "approve-action-target"
  :var (pr)
  (before-all
    (approve-test-with-fixture "medium"
      (setq pr (approve-test-open-pr "medium"))))
  (after-all
    (kill-buffer pr))
  (before-each
    (set-buffer pr)
    (approve-nav-goto-file test-actions--path)
    (goto-char (car (approve-diff-range-positions
                     (list :path test-actions--path :side "RIGHT" :line 15))))
    ;; As in a buffer that draws two threads under the line.
    (setq-local approve-context-threads-function
                (lambda (_pos) '("PRRT_kwDO85-qIzFQYiTYBM" "PRRT_kwDOkNvF9T3yvL1od7"))))
  (after-each
    (with-current-buffer pr
      (kill-local-variable 'approve-context-threads-function)))

  (it "is what the preflight takes at point, when it takes the line"
    (spy-on 'completing-read)
    (expect (plist-get (approve-action-target 'approve-comment) :kind) :to-be 'line)
    (expect (plist-get (approve-context-at-point) :threads)
            :to-equal '("PRRT_kwDO85-qIzFQYiTYBM" "PRRT_kwDOkNvF9T3yvL1od7"))
    (expect 'completing-read :not :to-have-been-called))

  (it "asks which of the line's threads, when the preflight takes several"
    (spy-on 'completing-read :and-call-fake (lambda (_prompt labels &rest _) (nth 1 labels)))
    (expect (plist-get (approve-action-target 'approve-reply) :thread-id)
            :to-equal "PRRT_kwDOkNvF9T3yvL1od7")
    (expect (spy-calls-args-for 'completing-read 0)
            :to-equal '("Which thread: "
                        ("@carol-example: This allocates on every call; hoist the buffer out of the l…"
                         "@vera-example: These three lines can be one call:")
                        nil t))
    ;; Quietly, as the menus ask, the first one.
    (expect (plist-get (approve-action-target 'approve-reply t) :thread-id)
            :to-equal "PRRT_kwDO85-qIzFQYiTYBM")
    (expect (spy-calls-count 'completing-read) :to-equal 1))

  (it "takes the one comment the preflight takes, without asking"
    (spy-on 'completing-read)
    (expect (approve-action-target 'approve-edit)
            :to-equal (append (approve-context--comment
                               'review-comment "PullRequestReviewComment"
                               "PRRC_kwDOekjTBMNbgPvJ0X" "PRRT_kwDOkNvF9T3yvL1od7")
                              '(:label "@vera-example: These three lines can be one call:")))
    (expect 'completing-read :not :to-have-been-called))

  (it "says why not when it takes none, and when the line has no threads"
    (approve-model-patch '((__typename . "PullRequestReviewComment")
                           (id . "PRRC_kwDOekjTBMNbgPvJ0X") (viewerCanUpdate)))
    (expect (approve-action-why-not 'approve-edit) :to-equal "You can't edit this comment")
    (approve-model-patch '((__typename . "PullRequestReviewComment")
                           (id . "PRRC_kwDOekjTBMNbgPvJ0X") (viewerCanUpdate . t)))
    (setq-local approve-context-threads-function #'ignore)
    (expect (approve-action-why-not 'approve-reply) :to-equal "No threads on this line")
    (expect (approve-action-why-not 'approve-resolve) :to-equal "No threads on this line")
    (expect (approve-action-why-not 'approve-suggest) :to-be nil)
    (expect (approve-action-why-not 'approve-discard-review) :to-be nil)))

(describe "approve-action-why-not"
  (after-each
    (put 'test-actions--command 'approve-preflight nil))

  (it "is nil for a command without a preflight, or whose preflight passes"
    (expect (approve-action-why-not 'test-actions--command) :to-be nil)
    (put 'test-actions--command 'approve-preflight (lambda () 'a-thread))
    (expect (approve-action-why-not 'test-actions--command) :to-be nil))

  (it "is the message of the user-error the preflight signals"
    (put 'test-actions--command 'approve-preflight
         (lambda () (user-error "%s" "You can't resolve this thread")))
    (expect (approve-action-why-not 'test-actions--command)
            :to-equal "You can't resolve this thread"))

  (it "lets other errors through: they are bugs, not reasons"
    (put 'test-actions--command 'approve-preflight (lambda () (error "Oops")))
    (expect (approve-action-why-not 'test-actions--command) :to-throw 'error)))

(provide 'test-approve-actions)

;;; test-approve-actions.el ends here
