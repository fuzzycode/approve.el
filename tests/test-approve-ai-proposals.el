;;; test-approve-ai-proposals.el --- Tests for an AI's proposed comments -*- lexical-binding: t; -*-

;;; Commentary:

;; The `proposals' output (decision D75): an answer in the form of
;; {comment-format} read as it streams, each comment placed under the
;; lines it quotes, or under its file, or before the files; counted in
;; the headings and bubbles; accepted as a comment through the comment
;; commands (a fake GitHub answers the mutations), edited first, or
;; dropped; many accepted at once; ]a and [a.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-ai-proposals)
(require 'approve-dev)
(require 'approve-test-helpers "helpers")

(defconst test-ai-proposals--path "internal/parser/parser.go"
  "A changed file of the medium fixture.")

(defvar test-ai-proposals--requests nil
  "The mutations sent to the fake GitHub, the last first.")

(defmacro test-ai-proposals--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer, with an AI.
Queries are answered from the fixture; a mutation gets an empty
answer, and is kept in `test-ai-proposals--requests'."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let* ((replay approve-api-transport)
            (approve-api-transport
             (lambda (request)
               (if (string-prefix-p "mutations/" (or (plist-get request :name) ""))
                   (progn
                     (push request test-ai-proposals--requests)
                     (let ((timer (run-at-time 0 nil (plist-get request :on-success)
                                               (test-ai-proposals--answer request)
                                               nil)))
                       (lambda () (cancel-timer timer))))
                 (funcall replay request))))
            (test-ai-proposals--requests nil)
            (approve-clone-directories nil)
            (approve-use-nerd-icons nil)
            (approve-show-hints t)
            (approve-ai-attribution "")
            (approve-ai-actions nil)
            (approve-ai-actions-by-repository nil)
            (approve-ai-backend (approve-dev-make-ai-backend '("x")))
            (approve-ai-buffer-display-action '(display-buffer-no-window (allow-no-window . t)))
            (buffer (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (dolist (other (buffer-list))
           (when (string-prefix-p "*approve-input" (buffer-name other))
             (with-current-buffer other
               (setq approve-input--done t))
             (kill-buffer other)))
         (when (buffer-live-p buffer)
           (kill-buffer buffer))))))

(defun test-ai-proposals--answer (request)
  "Return GitHub's answer to the mutation REQUEST: a new thread or comment."
  (if (equal (plist-get request :name) "mutations/add-comment.graphql")
      `((data (addComment (commentEdge (node (__typename . "IssueComment") (id . "IC_new")
                                             (body . "x") (bodyHTML . "<p>x</p>"))))))
    `((data (addPullRequestReviewThread
             (thread (__typename . "PullRequestReviewThread") (id . "PRRT_new") (isResolved)
                     (path . ,test-ai-proposals--path) (line . 13) (diffSide . "RIGHT")
                     (subjectType . "LINE")
                     (comments (totalCount . 1) (pageInfo (hasNextPage) (endCursor . "x"))
                               (nodes ((__typename . "PullRequestReviewComment")
                                       (id . "PRRC_new") (state . "PENDING")
                                       (body . "x") (bodyHTML . "<p>x</p>"))))))))))

(defun test-ai-proposals--sent ()
  "Return the query file and the sorted variables of the last mutation."
  (let ((request (car test-ai-proposals--requests)))
    (list (plist-get request :name)
          (sort (copy-sequence (plist-get request :variables))
                (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b))))))))

(defun test-ai-proposals--wait ()
  "Wait until no action waits for GitHub."
  (approve-test-wait-for (lambda () (null (approve-session-get :inflight)))))

(defun test-ai-proposals--comment (path lines body)
  "Return a comment in the form of {comment-format}: on PATH, LINES, BODY."
  (concat (format "<comment path=\"%s\">\n" path)
          (and lines (concat "<lines>\n" (string-join lines "\n") "\n</lines>\n"))
          body "\n</comment>\n"))

(defun test-ai-proposals--propose (&rest comments)
  "Give the proposals output an answer of COMMENTS; return its callbacks."
  (let ((callbacks (approve-ai-proposals-output
                    (list :action 'review :label "Review" :name "claude"))))
    (funcall (plist-get callbacks :on-done) (apply #'concat comments))
    callbacks))

(defun test-ai-proposals--box (id)
  "Return the section of the proposal ID, its file expanded, after a redraw."
  (approve-pr-redraw)
  (when-let* ((path (plist-get (approve-ai-proposals--get id) :path))
              (file (approve-test-find-section 'approve-file-section path)))
    (magit-section-show file))
  (approve-test-find-section 'approve-ai-proposal-section id))

(defun test-ai-proposals--text (section)
  "Return the text of SECTION, without properties."
  (buffer-substring-no-properties (oref section start) (oref section end)))

(defun test-ai-proposals--ids ()
  "Return the ids of the proposals kept, in order."
  (mapcar (lambda (proposal) (plist-get proposal :id)) (approve-ai-proposals)))

(describe "approve-ai-proposals-parse"
  (it "reads each comment: its path, the lines it quotes and its text"
    (let ((text (concat "Here they are:\n\n"
                        (test-ai-proposals--comment "a.el" '("+(foo)" "+(bar)") "Why both?")
                        "\n<comment path=\"b/b.el\">\nOn the file.\n</comment>\n")))
      (expect (car (approve-ai-proposals-parse text))
              :to-equal '((:path "a.el" :quote ("+(foo)" "+(bar)") :body "Why both?")
                          (:path "b.el" :quote nil :body "On the file.")))
      (expect (cdr (approve-ai-proposals-parse text)) :to-be (string-search "\n" text
                                                                            (- (length text) 2)))))

  (it "waits for a comment to close, and reads on from where it stopped"
    (let* ((first (test-ai-proposals--comment "a.el" '("+(foo)") "One."))
           (text (concat first "<comment path=\"a.el\">\nTw"))
           (read (approve-ai-proposals-parse text)))
      (expect (length (car read)) :to-be 1)
      (expect (car (approve-ai-proposals-parse (concat text "o.\n</comment>") (cdr read)))
              :to-equal '((:path "a.el" :quote nil :body "Two.")))))

  (it "leaves out fences and blank lines around the lines, and empty comments"
    (expect (car (approve-ai-proposals-parse
                  (concat "<comment path='a.el'>\n<lines>\n```diff\n\n-(old)\t \n```\n</lines>\n"
                          "Gone?\n</comment>\n<comment path=\"a.el\">\n\n</comment>\n"
                          "<comment path=\"a.el\">Inline.</comment>")))
            :to-equal '((:path "a.el" :quote ("-(old)") :body "Gone?")
                        (:path "a.el" :quote nil :body "Inline."))))

  (it "tells how to write them, in {comment-format}"
    (expect (approve-ai-slot-comment-format) :to-match "<comment path=")
    (expect (assq 'comment-format approve-ai-slots) :to-be-truthy)
    (expect (alist-get 'proposals approve-ai-outputs) :to-be 'approve-ai-proposals-output)))

(describe "approve-ai-proposals-place"
  :var (hunks)
  (before-all
    (approve-test-with-fixture "medium"
      (let* ((approve-clone-directories nil)
             (buffer (approve-test-open-pr "medium")))
        (with-current-buffer buffer
          (setq hunks (approve-diff-parse (alist-get 'patch (approve-diff-file-entry
                                                               test-ai-proposals--path)))))
        (kill-buffer buffer))))

  (it "finds a line by its text and marker, the first one that is it"
    (expect (approve-ai-proposals-place "p" '("+\tif err != nil {") hunks)
            :to-equal '(:kind line :path "p" :side "RIGHT" :line 13))
    (expect (approve-ai-proposals-place "p" '("-\tif err := oldStep(ctx, 13); err != nil {") hunks)
            :to-equal '(:kind line :path "p" :side "LEFT" :line 13))
    (expect (approve-ai-proposals-place "p" '("+    if err != nil {   ") hunks)
            :to-equal '(:kind line :path "p" :side "RIGHT" :line 13)))

  (it "finds lines next to each other in one hunk, from a removed one to an added one"
    (expect (approve-ai-proposals-place "p" '("-\t\treturn nil, err"
                                              "+\tif err != nil {")
                                        hunks)
            :to-equal '(:kind lines :path "p" :side "RIGHT" :line 13
                              :start-side "LEFT" :start-line 14)))

  (it "finds lines quoted without their markers"
    (expect (approve-ai-proposals-place "p" '("\tmetrics.Inc(\"step_130\")"
                                              "\tresult = append(result, value)")
                                        hunks)
            :to-equal '(:kind lines :path "p" :side "RIGHT" :line 131
                              :start-side "RIGHT" :start-line 130)))

  (it "finds nothing for lines that aren't in the diff, or blank ones"
    (expect (approve-ai-proposals-place "p" '("+\tnot in the diff") hunks) :to-be nil)
    (expect (approve-ai-proposals-place "p" '("+\tif err != nil {" "+\tnot next") hunks)
            :to-be nil)
    (expect (approve-ai-proposals-place "p" '("" " ") hunks) :to-be nil)))

(describe "approve-ai-proposals-output"
  (before-each
    (spy-on 'message))

  (it "draws each comment under its line as it closes, while the answer streams"
    (test-ai-proposals--with-medium
      (let ((callbacks (approve-ai-proposals-output
                        (list :action 'review :label "Review" :name "claude")))
            (comment (test-ai-proposals--comment test-ai-proposals--path
                                                 '("+\tif err != nil {") "Wrap the error?")))
        (funcall (plist-get callbacks :on-text) (substring comment 0 40))
        (expect (approve-ai-proposals) :to-be nil)
        (funcall (plist-get callbacks :on-text) (substring comment 40))
        (expect (length (approve-ai-proposals)) :to-be 1)
        (let* ((id (car (test-ai-proposals--ids)))
               (box (test-ai-proposals--box id)))
          (expect (oref (oref box parent) type) :to-be 'approve-line-section)
          (expect (oref (oref box parent) value)
                  :to-equal (list test-ai-proposals--path "RIGHT" 13))
          (expect (test-ai-proposals--text box) :to-match "╭─ ✦ Proposed · claude ─")
          (expect (test-ai-proposals--text box) :to-match "│ Wrap the error\\?\n")
          (expect (test-ai-proposals--text box)
                  :to-match "╰─ C-c C-c accept · c edit, then accept · k drop ─")
          (expect (get-text-property (oref box start) 'keymap) :to-be approve-ai-proposal-map))
        (funcall (plist-get callbacks :on-done) comment)
        (expect (length (approve-ai-proposals)) :to-be 1)
        (expect 'message :to-have-been-called-with
                "Approve: %s proposed %s%s" "claude" "1 comment" "; ] a goes to the next"))))

  (it "counts them in the headings and the line's bubble"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\tif err != nil {") "One.")
       (test-ai-proposals--comment test-ai-proposals--path '("+\t}") "Two.")
       (test-ai-proposals--comment "go.mod" '("+added setting 7") "Three."))
      (test-ai-proposals--box (car (test-ai-proposals--ids)))
      (let ((diff (approve-test-find-section 'approve-diff-section))
            (file (approve-test-find-section 'approve-file-section test-ai-proposals--path)))
        (expect (test-ai-proposals--text diff) :to-match "\\`[^\n]*✦ 3 proposed")
        (expect (buffer-substring-no-properties (oref file start) (oref file content))
                :to-match "✦ 2  💬")
        (let ((bubbles (mapcar (lambda (overlay)
                                 (substring-no-properties (overlay-get overlay 'before-string)))
                               (seq-filter (lambda (overlay) (overlay-get overlay 'approve-bubble))
                                           (overlays-in (oref file start) (oref file end))))))
          (expect (seq-some (lambda (bubble) (string-suffix-p " ✦ 1" bubble)) bubbles)
                  :to-be-truthy)
          ;; Line 15 has a thread already.
          (expect (seq-some (lambda (bubble) (string-match-p "💬 1  ✦ 1\\'" bubble)) bubbles)
                  :to-be-truthy)))))

  (it "puts one whose lines aren't in the diff under its file, and one on no file before the files"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\tnot in the diff") "Lost.")
       (test-ai-proposals--comment test-ai-proposals--path nil "On the file.")
       (test-ai-proposals--comment "nowhere.go" '("+x") "Elsewhere."))
      (pcase-let ((`(,lost ,whole ,elsewhere) (test-ai-proposals--ids)))
        (let ((box (test-ai-proposals--box lost)))
          (expect (oref (oref box parent) type) :to-be 'approve-diff-annotations-section)
          (expect (oref (oref box parent) value) :to-equal "Proposed")
          (expect (test-ai-proposals--text box)
                  :to-match "Proposed · claude · its lines aren't in the diff")
          (expect (test-ai-proposals--text box)
                  :to-match "│ \\+\tnot in the diff\n *│\n *│ Lost\\."))
        (expect (test-ai-proposals--text (test-ai-proposals--box whole))
                :to-match "Proposed · claude · on the whole file")
        (let ((box (test-ai-proposals--box elsewhere)))
          (expect (oref (oref (oref box parent) parent) type) :to-be 'approve-diff-section)
          (expect (test-ai-proposals--text box)
                  :to-match "on nowhere.go, not a file of this pull request")
          (expect (test-ai-proposals--text box) :to-match "C-c C-c comment on the pull request")))))

  (it "adds only the comments not there yet when the action runs again"
    (test-ai-proposals--with-medium
      (let ((one (test-ai-proposals--comment test-ai-proposals--path '("+\t}") "One.")))
        (test-ai-proposals--propose one)
        (test-ai-proposals--propose one (test-ai-proposals--comment "go.mod" nil "Two."))
        (expect (mapcar (lambda (proposal) (plist-get proposal :body)) (approve-ai-proposals))
                :to-equal '("One." "Two."))
        (test-ai-proposals--propose one)
        (expect 'message :to-have-been-called-with
                "Approve: %s proposed only comments that are here already" "claude"))))

  (it "shows an answer with no comment in a buffer, so nothing is lost"
    (test-ai-proposals--with-medium
      (spy-on 'approve-ai-buffer-output
              :and-return-value (list :on-text #'ignore :on-done #'ignore))
      (test-ai-proposals--propose "Looks good to me.")
      (expect 'approve-ai-buffer-output :to-have-been-called)
      (expect (approve-ai-proposals) :to-be nil)))

  (it "draws nothing without an AI"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\t}") "One."))
      (let ((approve-ai-backend nil))
        (approve-pr-redraw)
        (magit-section-show (approve-test-find-section 'approve-file-section
                                                       test-ai-proposals--path))
        (expect (approve-test-find-section 'approve-ai-proposal-section) :to-be nil)
        (expect (test-ai-proposals--text (approve-test-find-section 'approve-diff-section))
                :not :to-match "proposed")
        (expect (keymap-lookup approve-pr-mode-map "] a") :to-be nil)))))

(describe "Accepting and dropping a proposal"
  (before-each
    (spy-on 'message))

  (it "accepts it as it is with C-c C-c, on its lines, in the pending review"
    (test-ai-proposals--with-medium
      (let ((approve-ai-attribution "_Proposed by an AI._"))
        (test-ai-proposals--propose
         (test-ai-proposals--comment test-ai-proposals--path '("+\tif err != nil {")
                                     "Wrap the error?"))
        (let ((box (test-ai-proposals--box (car (test-ai-proposals--ids)))))
          (expect (test-ai-proposals--text box) :to-match "│ _Proposed by an AI._\n")
          (goto-char (oref box start))
          (call-interactively (key-binding (kbd "C-c C-c"))))
        (test-ai-proposals--wait)
        (expect (test-ai-proposals--sent)
                :to-equal `("mutations/add-pull-request-review-thread.graphql"
                            ((body . "Wrap the error?\n\n_Proposed by an AI._") (line . 13)
                             (path . ,test-ai-proposals--path)
                             (pullRequestId . "PR_kwDOPCDj7SnvM_RcFp") (side . "RIGHT")
                             (subjectType . "LINE"))))
        (expect (approve-ai-proposals) :to-be nil))))

  (it "accepts one whose lines aren't in the diff on its file, and one on no file in the conversation"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\tnot in the diff") "Lost.")
       (test-ai-proposals--comment "nowhere.go" nil "Elsewhere."))
      (pcase-let ((`(,lost ,elsewhere) (test-ai-proposals--ids)))
        (goto-char (oref (test-ai-proposals--box lost) start))
        (approve-ai-accept-proposal)
        (test-ai-proposals--wait)
        (expect (cadr (test-ai-proposals--sent))
                :to-equal `((body . "Lost.") (path . ,test-ai-proposals--path)
                            (pullRequestId . "PR_kwDOPCDj7SnvM_RcFp") (subjectType . "FILE")))
        (goto-char (oref (test-ai-proposals--box elsewhere) start))
        (approve-ai-accept-proposal)
        (test-ai-proposals--wait)
        (expect (car (test-ai-proposals--sent)) :to-equal "mutations/add-comment.graphql")
        (expect (alist-get 'body (cadr (test-ai-proposals--sent))) :to-equal "Elsewhere.")
        (expect (approve-ai-proposals) :to-be nil))))

  (it "opens the comment's input with its text on the key that comments, and on e"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\tif err != nil {")
                                   "Wrap the error?"))
      (let ((id (car (test-ai-proposals--ids))))
        (goto-char (oref (test-ai-proposals--box id) start))
        (expect (command-remapping 'approve-comment) :to-be 'approve-ai-edit-proposal)
        (expect (command-remapping 'approve-edit) :to-be 'approve-ai-edit-proposal)
        (expect (command-remapping 'approve-delete) :to-be 'approve-ai-drop-proposal)
        (spy-on 'approve-input-read)
        (approve-ai-edit-proposal)
        (let ((args (spy-calls-args-for 'approve-input-read 0)))
          (expect (plist-get args :initial) :to-equal "Wrap the error?")
          (expect (plist-get args :prompt)
                  :to-equal (concat "Comment on " test-ai-proposals--path ":13"))
          (expect (plist-get args :target)
                  :to-equal (list 'comment test-ai-proposals--path "RIGHT" 13 nil nil
                                  'proposal id))))))

  (it "runs its own commands when a menu runs the ones it remaps"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\tif err != nil {") "One."))
      (goto-char (oref (test-ai-proposals--box (car (test-ai-proposals--ids))) start))
      (expect (approve-action-why-not 'approve-delete) :to-be nil)
      (expect (approve-action-why-not 'approve-comment) :to-be nil)
      (spy-on 'approve-ai-edit-proposal)
      (call-interactively #'approve-comment)
      (expect 'approve-ai-edit-proposal :to-have-been-called)
      (approve-delete)
      (expect (approve-ai-proposals) :to-be nil)
      (goto-char (point-min))
      (expect (approve-action-why-not 'approve-delete) :to-equal "Put point on a comment")))

  (it "refuses one on its way to GitHub, and drops one"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\t}") "One.")
       (test-ai-proposals--comment "go.mod" nil "Two."))
      (pcase-let ((`(,one ,two) (test-ai-proposals--ids)))
        (goto-char (oref (test-ai-proposals--box one) start))
        (approve-session-add :inflight `(99 (section approve-ai-proposal-section ,one)))
        (expect (approve-ai-accept-proposal)
                :to-throw 'user-error '("That proposal is on its way to GitHub"))
        (approve-session-put :inflight nil)
        (approve-ai-drop-proposal)
        (expect (test-ai-proposals--ids) :to-equal (list two))
        (expect 'message :to-have-been-called-with "Approve: proposal dropped%s" "; 1 left")
        (goto-char (point-min))
        (expect (approve-ai-drop-proposal)
                :to-throw 'user-error '("Put point on a proposed comment")))))

  (it "accepts many at once, those of the file at point, once you say yes"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\t}") "One.")
       (test-ai-proposals--comment test-ai-proposals--path nil "Two.")
       (test-ai-proposals--comment "go.mod" nil "Three.")
       (test-ai-proposals--comment "nowhere.go" nil "Four."))
      (goto-char (oref (test-ai-proposals--box (car (test-ai-proposals--ids))) start))
      (spy-on 'y-or-n-p :and-return-value t)
      (call-interactively #'approve-ai-accept-proposals)
      (expect (spy-calls-args-for 'y-or-n-p 0)
              :to-equal (list (concat "Accept 2 comments proposed on " test-ai-proposals--path
                                      ", as they are, into your pending review? ")))
      (test-ai-proposals--wait)
      (expect (length test-ai-proposals--requests) :to-be 2)
      (expect (mapcar (lambda (proposal) (plist-get proposal :body)) (approve-ai-proposals))
              :to-equal '("Three." "Four."))
      ;; Off any file, all of them, but those on no file.
      (goto-char (point-min))
      (call-interactively #'approve-ai-accept-proposals)
      (test-ai-proposals--wait)
      (expect (mapcar (lambda (proposal) (plist-get proposal :body)) (approve-ai-proposals))
              :to-equal '("Four.")))))

(describe "]a and [a"
  (before-each
    (spy-on 'message))

  (it "go from one proposal to the next, opening their files"
    (test-ai-proposals--with-medium
      (test-ai-proposals--propose
       (test-ai-proposals--comment test-ai-proposals--path '("+\t}") "One.")
       (test-ai-proposals--comment "go.mod" '("+added setting 7") "Two."))
      (approve-pr-redraw)
      (goto-char (point-min))
      (expect (keymap-lookup approve-pr-mode-map "] a") :to-be 'approve-ai-next-proposal)
      (approve-ai-next-proposal)
      (let ((first (approve-ai-proposals--section-at)))
        (expect (plist-get (approve-ai-proposals--get (oref first value)) :body)
                :to-equal "Two.")
        (expect 'message :to-have-been-called-with "%s %s · %d of %d%s"
                "✦" "Proposed by claude" 1 2 " · ] a next")
        (approve-ai-next-proposal)
        (expect (plist-get (approve-ai-proposals--get
                            (oref (approve-ai-proposals--section-at) value))
                           :body)
                :to-equal "One.")
        (expect (approve-ai-next-proposal)
                :to-throw 'user-error '("No proposed comment after this"))
        (approve-ai-previous-proposal)
        (expect (approve-ai-proposals--section-at) :to-equal first))))

  (it "are on ]a and [a in evil's normal state, with an AI"
    (let ((bound nil))
      (cl-letf (((symbol-function 'evil-define-key*)
                 (lambda (state _map key def) (push (list state (key-description key) def) bound)))
                ((symbol-function 'evil-set-initial-state) #'ignore)
                ((symbol-function 'evil-add-command-properties) #'ignore))
        (load "approve-evil" nil t))
      (expect (member '(normal "] a" (menu-item "" approve-ai-next-proposal
                                                :filter approve-with-ai))
                      bound)
              :to-be-truthy)
      (expect (member '(normal "[ a" (menu-item "" approve-ai-previous-proposal
                                                :filter approve-with-ai))
                      bound)
              :to-be-truthy))))

(describe "The diff's annotations"
  (it "draw under a line, counted in its bubble, and in groups when they have no line"
    (approve-test-with-fixture "medium"
      (let* ((approve-clone-directories nil)
             (approve-use-nerd-icons nil)
             (approve-diff-annotation-functions
              (list (lambda (path _hunks)
                      (when (equal path test-ai-proposals--path)
                        (list (list :side "RIGHT" :line 16 :mark "†"
                                    :insert (lambda () (insert "under 16\n")))
                              (list :group "Elsewhere"
                                    :insert (lambda () (insert "no line\n"))))))))
             (approve-diff-note-functions (list (lambda (path) (if path "N1" "N0"))))
             (buffer (approve-test-open-pr "medium")))
        (unwind-protect
            (with-current-buffer buffer
              (let ((file (approve-test-find-section 'approve-file-section
                                                     test-ai-proposals--path)))
                (magit-section-show file)
                (let ((line (approve-test-find-section 'approve-line-section
                                                       (list test-ai-proposals--path "RIGHT" 16))))
                  (expect line :to-be-truthy)
                  (expect (oref line hidden) :to-be nil)
                  (expect (buffer-substring-no-properties (oref line content) (oref line end))
                          :to-match "under 16\n\\'")
                  (expect (substring-no-properties
                           (overlay-get (seq-find (lambda (overlay)
                                                    (overlay-get overlay 'approve-bubble))
                                                  (overlays-in (oref line start) (oref line end)))
                                        'before-string))
                          :to-match "† 1\\'"))
                (let ((group (approve-test-find-section 'approve-diff-annotations-section
                                                        "Elsewhere")))
                  (expect (buffer-substring-no-properties (oref group start) (oref group end))
                          :to-match "Elsewhere (1)\n *no line\n"))
                (expect (buffer-substring-no-properties (oref file start) (oref file content))
                        :to-match "N1")
                (expect (buffer-substring-no-properties
                         (point-min)
                         (oref (approve-test-find-section 'approve-diff-section) content))
                        :to-match "N0")))
          (kill-buffer buffer))))))

;;; test-approve-ai-proposals.el ends here
