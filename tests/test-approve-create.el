;;; test-approve-create.el --- Tests for creating a pull request -*- lexical-binding: t; -*-

;;; Commentary:

;; A new pull request (flow F24, decisions D61 and D63), as a user
;; makes one: where it comes from and goes into, what GitHub is asked,
;; what the buffer of the pull request to be shows, the title and
;; description it starts with, each written from it, the choices, and
;; what goes to GitHub when it is created.  A fake GitHub answers:
;; carol-example/rocket is a fork of acme-example/rocket, whose branch
;; feature/presets is two commits ahead of main.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-create)
(require 'approve-menus)
(require 'approve-test-helpers "helpers")

(defvar test-create--requests nil
  "The requests the fake GitHub received, the last first.")

(defvar test-create--answers nil
  "The fake GitHub's answers: (NAME-OR-RESOURCE . ANSWER).
ANSWER is the body, or a function of the request that returns it.  A
request with none fails with HTTP 404.")

(defconst test-create--viewer
  '((__typename . "User") (id . "U_carol") (login . "carol-example") (databaseId . 3)
    (name . "Carol") (url . "https://github.com/carol-example"))
  "Who creates the pull request.")

(defconst test-create--template
  "## Description\r\n<!-- What does it change? -->\r\n\r\n## Checklist\r\n- [ ] Tests\r\n"
  "The base repository's pull request template, as GitHub sends it.")

(defun test-create--repository (open)
  "Return the fork as the new-pull-request query answers, OPEN its parent's PRs.
It is a fresh copy, which a test may change."
  (copy-tree
   `((__typename . "Repository") (id . "R_fork") (name . "rocket")
     (nameWithOwner . "carol-example/rocket") (url . "https://github.com/carol-example/rocket")
     (isFork . t) (viewerPermission . "ADMIN")
     (owner (__typename . "User") (id . "U_carol") (login . "carol-example"))
     (defaultBranchRef (__typename . "Ref") (id . "REF_1") (name . "main"))
     (ref (__typename . "Ref") (id . "REF_2") (name . "feature/presets")
          (target (__typename . "Commit") (oid . "c2c2c2c2c2c2")))
     (pullRequests (nodes))
     (parent (__typename . "Repository") (id . "R_base") (name . "rocket")
             (nameWithOwner . "acme-example/rocket") (url . "https://github.com/acme-example/rocket")
             (viewerPermission . "WRITE")
             (owner (__typename . "Organization") (id . "O_acme") (login . "acme-example"))
             (defaultBranchRef (__typename . "Ref") (id . "REF_3") (name . "main"))
             (pullRequests (nodes ,@open))))))

(defun test-create--commit (sha message)
  "Return a commit of SHA with MESSAGE, as REST compare lists it."
  `((sha . ,sha) (node_id . ,(concat "C_" sha))
    (html_url . ,(concat "https://github.com/acme-example/rocket/commit/" sha))
    (commit (message . ,message)
            (author (name . "Carol") (email . "carol@example.com")
                    (date . "2026-10-02T10:00:00Z"))
            (committer (date . "2026-10-02T10:00:00Z")))
    (author (login . "carol-example") (node_id . "U_carol")
            (html_url . "https://github.com/carol-example"))))

(defun test-create--comparison (&rest commits)
  "Return REST's compare of the branches, with COMMITS, two by default."
  (let ((commits (or commits (list (test-create--commit "c1c1c1c1c1c1" "Add presets")
                                   (test-create--commit "c2c2c2c2c2c2" "Document presets")))))
    (copy-tree
     `((status . ,(if commits "diverged" "behind")) (ahead_by . ,(length commits)) (behind_by . 1)
       (total_commits . ,(length commits))
       (merge_base_commit (sha . "b0b0b0b0b0b0"))
       (commits ,@commits)
       (files ((filename . "presets.go") (status . "added") (additions . 2) (deletions . 0)
               (patch . "@@ -0,0 +1,2 @@\n+package presets\n+// Presets.") (sha . "f1"))
              ((filename . "README.md") (status . "modified") (additions . 1) (deletions . 2)
               (patch . "@@ -1,2 +1,1 @@\n-old\n-text\n+new") (sha . "f2")))))))

(defun test-create--render (request)
  "Render the markdown of REQUEST as the fake GitHub does: in a paragraph.
A hint, an HTML comment, stays one, so it doesn't show."
  (format "<p>%s</p>" (alist-get 'text (plist-get request :payload))))

(defun test-create--answers (&rest overrides)
  "Return the fake GitHub's answers, OVERRIDES first."
  (append
   overrides
   `(("/markdown" . test-create--render)
     ("queries/new-pull-request.graphql"
      . ((data (repository ,@(test-create--repository nil)) (viewer ,@test-create--viewer))))
     ("/repos/acme-example/rocket/compare/main...carol-example:feature/presets"
      . ,(test-create--comparison))
     ("queries/metadata/template-places.graphql"
      . ((data (repository (__typename . "Repository") (id . "R_base")
                           (github (__typename . "Tree") (id . "T_1")
                                   (entries ((name . "pull_request_template.md")
                                             (type . "blob"))))))))
     ("queries/metadata/template-texts.graphql"
      . ((data (repository (__typename . "Repository") (id . "R_base")
                           (file (__typename . "Blob") (id . "B_1")
                                 (text . ,test-create--template))))))
     ("queries/repository-branches.graphql"
      . ((data (repository (__typename . "Repository") (id . "R_base")
                           (nameWithOwner . "acme-example/rocket")
                           (defaultBranchRef (__typename . "Ref") (id . "REF_3") (name . "main"))
                           (refs (nodes ((__typename . "Ref") (id . "REF_4") (name . "develop"))
                                        ((__typename . "Ref") (id . "REF_3")
                                         (name . "main"))))))))
     ("mutations/create-pull-request.graphql"
      . ((data (createPullRequest
                (pullRequest (__typename . "PullRequest") (id . "PR_new") (number . 42)
                             (url . "https://github.com/acme-example/rocket/pull/42"))))))
     ("mutations/add-labels-to-labelable.graphql"
      . ((data (addLabelsToLabelable
                (labelable (__typename . "PullRequest") (id . "PR_new"))))))
     ("mutations/add-assignees-to-assignable.graphql"
      . ((data (addAssigneesToAssignable
                (assignable (__typename . "PullRequest") (id . "PR_new"))))))
     ("mutations/request-reviews.graphql"
      . ((data (requestReviews (pullRequest (__typename . "PullRequest") (id . "PR_new"))))))
     ("mutations/update-pull-request.graphql"
      . ((data (updatePullRequest
                (pullRequest (__typename . "PullRequest") (id . "PR_new")))))))))

(defun test-create--transport (request)
  "Answer REQUEST from `test-create--answers', later."
  (push request test-create--requests)
  (let* ((answer (cdr (assoc (or (plist-get request :name) (plist-get request :resource))
                             test-create--answers)))
         (body (if (functionp answer) (funcall answer request) (copy-tree answer)))
         (timer (if body
                    (run-at-time 0 nil (plist-get request :on-success) body nil)
                  (run-at-time 0 nil (plist-get request :on-failure)
                               '(:status 404 :payload ((message . "Not Found")))))))
    (lambda () (cancel-timer timer))))

(defun test-create--sent (name)
  "Return the variables of the requests for NAME, oldest first."
  (delq nil (mapcar (lambda (request)
                      (and (equal (plist-get request :name) name)
                           (plist-get request :variables)))
                    (reverse test-create--requests))))

(defun test-create--names ()
  "Return the names or resources of the requests sent, oldest first."
  (mapcar (lambda (request) (or (plist-get request :name) (plist-get request :resource)))
          (reverse test-create--requests)))

(defconst test-create--head
  '(:host "github.com" :owner "carol-example" :repo "rocket" :branch "feature/presets")
  "The branch a clone of the fork has checked out.")

(defun test-create--buffer ()
  "Return the buffer of the new pull request, or nil."
  (get-buffer "*approve-new: acme-example/rocket carol-example:feature/presets*"))

(defun test-create--input (&optional part)
  "Return the open input buffer of the new pull request's PART, or nil.
PART is `title' or `description'; without it, either."
  (seq-find (lambda (buffer)
              (and (string-prefix-p (format "*approve-input: new pull request %s" (or part ""))
                                    (buffer-name buffer))
                   (not (buffer-local-value 'approve-input--done buffer))))
            (buffer-list)))

(defun test-create--cleanup ()
  "Kill the buffers a test made, keeping no draft."
  (dolist (buffer (buffer-list))
    (when (string-match-p "\\`\\*approve-\\(input\\|new\\|preview\\)" (buffer-name buffer))
      (with-current-buffer buffer
        (when (derived-mode-p 'approve-input-mode)
          (setq approve-input--done t))
        (when (derived-mode-p 'approve-create-mode)
          (remove-hook 'kill-buffer-hook #'approve-create--keep-draft t)))
      (kill-buffer buffer)))
  (when-let* ((pr (get-buffer "*approve: acme-example/rocket#42*")))
    (kill-buffer pr))
  (clrhash approve-create--drafts))

(defmacro test-create--with-github (&rest body)
  "Run BODY with a fake GitHub, from a clone of the fork on feature/presets."
  (declare (indent 0) (debug t))
  `(let ((approve-api-transport #'test-create--transport)
         (approve-graphql-directory approve-test-graphql-directory)
         (approve-api-timeout nil)
         (approve-api-host nil)
         (approve-render-now approve-test-now)
         (approve-clone-directories nil)
         (inhibit-message t)
         (approve-create-head-functions (list (lambda () (copy-sequence test-create--head))))
         (approve-create-template 'github)
         (approve-create-template-by-repository nil)
         (test-create--answers (test-create--answers))
         (test-create--requests nil))
     (approve-metadata-clear-cache)
     (clrhash approve-create--drafts)
     (spy-on 'approve-pr-load)
     (switch-to-buffer (get-buffer-create "*test-create*"))
     (delete-other-windows)
     (unwind-protect
         (progn ,@body)
       (test-create--cleanup))))

(defun test-create--settled-p (buffer)
  "Return non-nil once BUFFER has loaded and its description is rendered."
  (with-current-buffer buffer
    (and (approve-create--ready-p)
         (when-let* ((body (approve-pr-field 'body)))
           (or (string-blank-p body)
               (approve-pr-field 'bodyHTML)
               approve-create--render-error)))))

(defun test-create--open ()
  "Start a new pull request here; wait until it has loaded; return its buffer."
  (approve-create-pull-request)
  (let ((buffer (test-create--buffer)))
    (approve-test-wait-for (lambda () (test-create--settled-p buffer)))
    buffer))

(defun test-create--description ()
  "Return the text of the description section of the new pull request."
  (with-current-buffer (test-create--buffer)
    (approve-test-section-text (approve-test-find-section 'approve-description-section))))

(defun test-create--mutations ()
  "Return the names of the mutations sent, oldest first."
  (seq-filter (lambda (name) (string-prefix-p "mutations/" name)) (test-create--names)))

(defun test-create--row (row)
  "Return the text of the header ROW of the new pull request's buffer."
  (with-current-buffer (test-create--buffer)
    (string-trim-right (approve-test-section-text (approve-test-find-section
                                                   'approve-meta-section row)))))

(describe "A new pull request"
  (it "comes from the branch checked out, into the default branch of the fork's parent"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (expect (car (test-create--sent "queries/new-pull-request.graphql"))
                :to-equal '((owner . "carol-example") (name . "rocket")
                            (branch . "feature/presets")
                            (qualifiedName . "refs/heads/feature/presets")))
        (expect (test-create--names)
                :to-contain "/repos/acme-example/rocket/compare/main...carol-example:feature/presets")
        (with-current-buffer buffer
          (expect (derived-mode-p 'approve-create-mode) :to-be-truthy)
          (expect (approve-model-meta :owner) :to-equal "acme-example")
          (expect (approve-model-meta :repo) :to-equal "rocket")
          (expect approve-create--header-line
                  :to-match "New pull request · acme-example/rocket main ← carol-example:feature/presets")
          (expect approve-create--header-line
                  :to-match "C-c C-c create · t title · d description · \\? menu"))
        (expect (test-create--row 'repository) :to-equal "Repository  acme-example/rocket")
        (expect (test-create--row 'branch)
                :to-equal "Branch      carol-example:feature/presets → main"))))

  (it "shows what GitHub compares: the commits, the diff without viewed marks, how far behind"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (expect (test-create--row 'changes)
                :to-equal "Changes     2 commits · 2 files · +3 −2 · main has 1 commit since")
        (with-current-buffer buffer
          (let ((commits (approve-test-find-section 'approve-commits-section))
                (diff (approve-test-find-section 'approve-diff-section)))
            (magit-section-show commits)
            (expect (approve-test-section-text commits) :to-match "Commits (2)")
            (expect (approve-test-section-text commits) :to-match "c1c1c1c  Add presets")
            (expect (approve-test-section-text diff) :to-match "\\`Diff (2)\n")
            (expect (approve-test-section-text diff) :not :to-match "viewed")
            (expect (approve-test-section-text diff) :to-match "presets.go")
            (expect (approve-pr-field 'baseRefOid) :to-equal "b0b0b0b0b0b0")
            (expect (approve-pr-field 'headRefOid) :to-equal "c2c2c2c2c2c2")
            ;; A line links to the comparison's page of files.
            (expect (approve-context-file-url "presets.go" "RIGHT" 1)
                    :to-equal (concat "https://github.com/acme-example/rocket/compare/"
                                      "main...carol-example:feature/presets#diff-"
                                      (secure-hash 'sha256 "presets.go") "R1")))))))

  (it "shows only itself, with the branch's title and the template as GitHub renders it"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (expect (test-create--input) :to-be nil)
        (expect (window-buffer (selected-window)) :to-be buffer)
        (expect (test-create--row 'title) :to-equal "Title       Feature/presets")
        (with-current-buffer buffer
          (expect (approve-pr-field 'body)
                  :to-equal (concat "## Description\n<!-- What does it change? -->\n\n"
                                    "## Checklist\n- [ ] Tests")))
        (expect (alist-get 'text (plist-get (seq-find (lambda (request)
                                                        (equal (plist-get request :resource)
                                                               "/markdown"))
                                                      test-create--requests)
                                            :payload))
                :to-match "\\`## Description\n")
        (expect (test-create--description) :to-match "\\`Description.*\n  ## Description")
        (expect (test-create--description) :not :to-match "What does it change")
        (expect (test-create--row 'template)
                :to-equal "Template    .github/pull_request_template.md"))))

  (it "starts as its one commit's message when there is no template"
    (test-create--with-github
      (let ((approve-create-template nil))
        (push (cons "/repos/acme-example/rocket/compare/main...carol-example:feature/presets"
                    (test-create--comparison
                     (test-create--commit "c1c1c1c1c1c1" "Add presets\n\nThey save typing.")))
              test-create--answers)
        (test-create--open)
        (expect (test-create--row 'title) :to-equal "Title       Add presets")
        (expect (test-create--description) :to-match "They save typing.")
        (expect (test-create--names) :not :to-contain "queries/metadata/template-places.graphql")
        (expect (test-create--row 'template) :to-equal "Template    None"))))

  (it "writes its title on one line, saved in its buffer, sending nothing"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (with-current-buffer buffer
          (approve-create-edit-title))
        (with-current-buffer (test-create--input 'title)
          (expect (buffer-string) :to-equal "Feature/presets")
          (expect approve-input-single-line-mode :to-be-truthy)
          (expect approve-input--context
                  :to-equal "new pull request into main from carol-example:feature/presets")
          (erase-buffer)
          (insert "Add presets")
          (approve-input-commit))
        (expect (test-create--input) :to-be nil)
        (expect (test-create--row 'title) :to-equal "Title       Add presets")
        (expect (test-create--mutations) :to-be nil))))

  (it "writes its description below, saved in its buffer and rendered by GitHub"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (with-current-buffer buffer
          (approve-create-describe))
        (let ((input (test-create--input 'description)))
          (expect (> (window-top-line (get-buffer-window input))
                     (window-top-line (get-buffer-window buffer)))
                  :to-be-truthy)
          (with-current-buffer input
            ;; Point is on the first place to write: under the first
            ;; heading, past its hint.
            (expect (line-number-at-pos) :to-equal 3)
            (insert "Presets save typing.")
            (approve-input-commit)))
        (expect (test-create--input) :to-be nil)
        (with-current-buffer buffer
          (expect (approve-pr-field 'body) :to-match "^Presets save typing.$"))
        (approve-test-wait-for (lambda () (test-create--settled-p buffer)))
        (expect (test-create--description) :to-match "Presets save typing.")
        (expect (test-create--mutations) :to-be nil))))

  (it "writes the part at point on RET or e: the title on its row, else the description"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (with-current-buffer buffer
          (goto-char (oref (approve-test-find-section 'approve-meta-section 'title) start))
          (approve-create-visit))
        (expect (test-create--input 'title) :not :to-be nil)
        (with-current-buffer (test-create--input 'title)
          (approve-input-abort))
        (with-current-buffer buffer
          (goto-char (oref (approve-test-find-section 'approve-description-section) start))
          (approve-create-edit))
        (expect (test-create--input 'description) :not :to-be nil))))

  (it "is created with its title, description and choices, then its own buffer shows it"
    (test-create--with-github
      (let* ((buffer (test-create--open))
             (window (get-buffer-window buffer)))
        (with-current-buffer buffer
          (spy-on 'approve-manage-read-labels :and-return-value
                  '(((__typename . "Label") (id . "LA_1") (name . "enhancement")
                     (color . "a2eeef"))))
          (spy-on 'approve-manage-read-assignees :and-return-value (list test-create--viewer))
          (spy-on 'approve-manage-read-reviewers :and-return-value
                  '(("@bob-example" user "U_bob" ""
                     ((__typename . "User") (id . "U_bob") (login . "bob-example")))
                    ("@acme-example/core" team "T_core" ""
                     ((__typename . "Team") (id . "T_core") (slug . "core")
                      (combinedSlug . "acme-example/core")))))
          (spy-on 'approve-manage-read-milestone :and-return-value
                  '(t . ((__typename . "Milestone") (id . "MI_1") (title . "1.0"))))
          (approve-create-set-labels)
          (approve-create-set-assignees)
          (approve-create-request-reviewers)
          (approve-create-set-milestone)
          (approve-create-toggle-draft))
        (expect (test-create--row 'labels) :to-equal "Labels       enhancement")
        (expect (test-create--row 'reviewers)
                :to-match "@bob-example .*@acme-example/core")
        (expect (test-create--row 'draft) :to-equal "Draft       Yes, not ready for review")
        ;; A title still open in its input is saved, then sent.
        (with-current-buffer buffer
          (approve-create-edit-title))
        (with-current-buffer (test-create--input 'title)
          (erase-buffer)
          (insert "Add presets"))
        (with-current-buffer buffer
          (approve-create-submit))
        (expect (test-create--input) :to-be nil)
        (approve-test-wait-for (lambda () (not (buffer-live-p buffer))))
        (expect (test-create--mutations)
                :to-equal '("mutations/create-pull-request.graphql"
                            "mutations/add-labels-to-labelable.graphql"
                            "mutations/add-assignees-to-assignable.graphql"
                            "mutations/request-reviews.graphql"
                            "mutations/update-pull-request.graphql"))
        (let ((created (car (test-create--sent "mutations/create-pull-request.graphql"))))
          (expect (alist-get 'repositoryId created) :to-equal "R_base")
          (expect (alist-get 'baseRefName created) :to-equal "main")
          (expect (alist-get 'headRefName created) :to-equal "carol-example:feature/presets")
          (expect (alist-get 'title created) :to-equal "Add presets")
          (expect (alist-get 'body created) :to-match "\\`## Description\n")
          (expect (alist-get 'draft created) :to-be t)
          (expect (alist-get 'maintainerCanModify created) :to-be t))
        (expect (alist-get 'labelIds (car (test-create--sent
                                           "mutations/add-labels-to-labelable.graphql")))
                :to-equal ["LA_1"])
        (expect (car (test-create--sent "mutations/request-reviews.graphql"))
                :to-equal '((pullRequestId . "PR_new") (userIds . ["U_bob"])
                            (teamIds . ["T_core"]) (botIds . [])))
        (expect (alist-get 'milestoneId (car (test-create--sent
                                              "mutations/update-pull-request.graphql")))
                :to-equal "MI_1")
        (let ((pr (get-buffer "*approve: acme-example/rocket#42*")))
          (expect (window-buffer window) :to-be pr)
          (expect 'approve-pr-load :to-have-been-called)
          (expect (car (approve-pr-recent))
                  :to-equal '(:host "github.com" :owner "acme-example" :repo "rocket"
                                    :number 42)))
        (expect (hash-table-count approve-create--drafts) :to-equal 0))))

  (it "keeps its title and description when GitHub refuses, and says why"
    (test-create--with-github
      (push (cons "mutations/create-pull-request.graphql"
                  '((errors ((message . "A pull request already exists for carol-example:feature/presets.")))))
            test-create--answers)
      (let ((buffer (test-create--open))
            (message nil))
        (spy-on 'message :and-call-fake (lambda (&rest args)
                                          (when (car args)
                                            (setq message (apply #'format-message args)))))
        (with-current-buffer buffer
          (approve-create--set 'title "Add presets")
          (approve-create-submit))
        (approve-test-wait-for (lambda () (and message (string-match-p "could not" message))))
        (expect message :to-match "Approve: could not create the pull request: A pull request already exists")
        (expect (buffer-live-p buffer) :to-be-truthy)
        (with-current-buffer buffer
          (expect (approve-pr-field 'title) :to-equal "Add presets")
          (expect (approve-action-why-not 'approve-create-submit) :to-be nil))
        (expect (test-create--sent "mutations/add-labels-to-labelable.graphql") :to-be nil))))

  (it "can't be created twice while GitHub creates it"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (with-current-buffer buffer
          (approve-create-submit)
          (expect (approve-action-why-not 'approve-create-submit)
                  :to-equal "The pull request is being created")
          (expect (approve-create-submit) :to-throw 'user-error))
        (approve-test-wait-for (lambda () (not (buffer-live-p buffer))))
        (expect (length (test-create--sent "mutations/create-pull-request.graphql"))
                :to-equal 1))))

  (it "keeps what was written for the session when its buffer is killed"
    (test-create--with-github
      (let ((buffer (test-create--open)))
        (with-current-buffer buffer
          (approve-create--set-body "Written.")
          (approve-create-edit-title))
        (with-current-buffer (test-create--input 'title)
          (erase-buffer)
          (insert "Not saved yet"))
        (with-current-buffer buffer
          (approve-create-abort))
        (expect (buffer-live-p buffer) :to-be nil)
        (expect (test-create--input) :to-be nil)
        (expect (hash-table-count approve-create--drafts) :to-equal 1)
        (let ((buffer (test-create--open)))
          (expect (hash-table-count approve-create--drafts) :to-equal 0)
          (with-current-buffer buffer
            (expect (approve-pr-field 'body) :to-equal "Written.")
            (expect (approve-pr-field 'title) :to-equal "Feature/presets")
            (approve-create-edit-title))
          (with-current-buffer (test-create--input 'title)
            (expect (buffer-string) :to-equal "Not saved yet"))))))

  (it "keeps nothing once killed unwritten"
    (test-create--with-github
      (with-current-buffer (test-create--open)
        (approve-create-abort))
      (expect (hash-table-count approve-create--drafts) :to-equal 0)))

  (it "pushes first what GitHub lacks of the branch, when the user says so"
    (test-create--with-github
      (let* ((pushed nil)
             (approve-create-head-functions
              (list (lambda ()
                      (append test-create--head
                              (list :local-branch "feature/presets" :remote "origin"
                                    :unpushed 2
                                    :push (lambda (callback)
                                            (setq pushed (length test-create--requests))
                                            (run-at-time 0 nil callback nil))))))))
        (spy-on 'y-or-n-p :and-return-value t)
        (test-create--open)
        (expect (spy-calls-args-for 'y-or-n-p 0)
                :to-equal '("Push the 2 commits of feature/presets that origin lacks first? "))
        (expect pushed :to-equal 0)
        (expect (test-create--row 'changes) :not :to-match "not pushed"))))

  (it "goes on with what GitHub has when the user doesn't push, and says so"
    (test-create--with-github
      (let ((approve-create-head-functions
             (list (lambda () (append test-create--head
                                      (list :unpushed 1 :push #'ignore))))))
        (spy-on 'y-or-n-p :and-return-value nil)
        (test-create--open)
        (expect (test-create--row 'changes) :to-match "· 1 commit not pushed\\'"))))

  (it "refuses a branch GitHub hasn't, and one that would go into itself"
    (test-create--with-github
      (let ((repository (test-create--repository nil)))
        (setf (alist-get 'ref repository) nil)
        (push (cons "queries/new-pull-request.graphql"
                    `((data (repository ,@repository) (viewer ,@test-create--viewer))))
              test-create--answers)
        (expect (approve-create-pull-request) :to-throw 'user-error
                '("GitHub has no branch feature/presets in carol-example/rocket: push it first"))
        (expect (test-create--buffer) :to-be nil))
      (let ((repository (test-create--repository nil))
            (approve-create-head-functions
             (list (lambda () (plist-put (copy-sequence test-create--head) :branch "main")))))
        (setf (alist-get 'parent repository) nil)
        (push (cons "queries/new-pull-request.graphql"
                    `((data (repository ,@repository) (viewer ,@test-create--viewer))))
              test-create--answers)
        (expect (approve-create-pull-request) :to-throw 'user-error))))

  (it "offers the open pull request of the branch instead of a second one"
    (test-create--with-github
      (push (cons "queries/new-pull-request.graphql"
                  `((data (repository
                           ,@(test-create--repository
                              '(((__typename . "PullRequest") (id . "PR_7") (number . 7)
                                 (url . "https://github.com/acme-example/rocket/pull/7")
                                 (title . "Presets") (baseRefName . "main")
                                 (headRepository (__typename . "Repository") (id . "R_fork")
                                                 (nameWithOwner . "carol-example/rocket"))))))
                          (viewer ,@test-create--viewer))))
            test-create--answers)
      (spy-on 'y-or-n-p :and-return-value t)
      (spy-on 'approve-pr-open)
      (expect (approve-create-pull-request) :to-be nil)
      (expect (spy-calls-args-for 'y-or-n-p 0)
              :to-equal '("#7 from carol-example:feature/presets into main is open already; show it? "))
      (expect (spy-calls-args-for 'approve-pr-open 0)
              :to-equal '((:host "github.com" :owner "acme-example" :repo "rocket" :number 7)))
      (expect (test-create--buffer) :to-be nil)))

  (it "has nothing to create when the base has every commit, and says so"
    (test-create--with-github
      (push (cons "/repos/acme-example/rocket/compare/main...carol-example:feature/presets"
                  (let ((comparison (test-create--comparison)))
                    (setf (alist-get 'ahead_by comparison) 0
                          (alist-get 'total_commits comparison) 0
                          (alist-get 'commits comparison) nil
                          (alist-get 'files comparison) nil)
                    comparison))
            test-create--answers)
      (approve-create-pull-request)
      (let ((buffer (test-create--buffer)))
        (approve-test-wait-for (lambda () (with-current-buffer buffer (not (approve-pr-loading-p)))))
        (expect (test-create--input) :to-be nil)
        (expect (test-create--row 'changes)
                :to-match "Nothing to merge: main has every commit of carol-example:feature/presets")
        (with-current-buffer buffer
          (expect (approve-create-submit) :to-throw 'user-error)
          (expect (approve-action-why-not 'approve-create-submit)
                  :to-match "nothing to merge")))))

  (it "goes into another branch, compared again: a title not written follows it"
    (test-create--with-github
      (push (cons "/repos/acme-example/rocket/compare/develop...carol-example:feature/presets"
                  (test-create--comparison (test-create--commit "c3c3c3c3c3c3" "One")))
            test-create--answers)
      (let ((buffer (test-create--open)))
        (with-current-buffer buffer
          (approve-create--set-body "Mine.")
          (approve-create-set-base "develop")
          (approve-test-wait-for (lambda () (not (approve-pr-loading-p))))
          (expect (approve-pr-field 'baseRefName) :to-equal "develop")
          (expect (approve-pr-field 'url)
                  :to-equal (concat "https://github.com/acme-example/rocket/compare/"
                                    "develop...carol-example:feature/presets?expand=1"))
          (expect (approve-pr-field 'title) :to-equal "One")
          (expect (approve-pr-field 'body) :to-equal "Mine."))
        (expect (test-create--row 'changes) :to-match "\\`Changes     1 commit · "))))

  (it "starts its description again from another template, the title kept"
    (test-create--with-github
      (let* ((approve-create-template '("First" "Second"))
             (buffer (test-create--open)))
        (with-current-buffer buffer
          (expect (approve-pr-field 'body) :to-equal "First")
          (approve-create--set 'title "My title")
          ;; A list of settings gives its first that gives one.
          (expect (length (approve-create--templates)) :to-equal 1)
          (spy-on 'y-or-n-p :and-return-value t)
          (spy-on 'approve-manage-read-one :and-return-value "approve-create-template")
          (let ((approve-create-template "Second"))
            (approve-create-pick-template))
          (expect 'y-or-n-p :not :to-have-been-called)
          (expect (approve-pr-field 'body) :to-equal "Second")
          (expect (approve-pr-field 'title) :to-equal "My title")
          ;; A description written in is replaced once the user says so.
          (approve-create--set-body "Written.")
          (let ((approve-create-template "Third"))
            (approve-create-pick-template))
          (expect 'y-or-n-p :to-have-been-called)
          (expect (approve-pr-field 'body) :to-equal "Third")
          ;; An open description gets it, to save.
          (approve-create-describe))
        (with-current-buffer buffer
          (let ((approve-create-template "Fourth"))
            (approve-create-pick-template))
          (expect (approve-pr-field 'body) :to-equal "Third"))
        (with-current-buffer (test-create--input 'description)
          (expect (buffer-string) :to-equal "Fourth\n")))))

  (it "is reached from its dispatch, every key of its buffer with it"
    (let ((reachable nil))
      (cl-labels ((walk (x)
                    (cond ((and (consp x) (keywordp (car x)) (plist-member x :command))
                           (push (plist-get x :command) reachable))
                          ((consp x) (walk (car x)) (walk (cdr x)))
                          ((vectorp x) (mapc #'walk x)))))
        (walk (get 'approve-create-dispatch 'transient--layout)))
      (map-keymap-internal (lambda (_key command)
                    (when (and (symbolp command) (commandp command)
                               (not (eq command 'approve-create-dispatch)))
                      (expect (list command (and (memq command reachable) t))
                              :to-equal (list command t))))
                  approve-create-mode-map)
      (expect (memq 'approve-create-pull-request
                    (let ((found nil))
                      (cl-labels ((walk (x)
                                    (cond ((and (consp x) (keywordp (car x))
                                                (plist-member x :command))
                                           (push (plist-get x :command) found))
                                          ((consp x) (walk (car x)) (walk (cdr x)))
                                          ((vectorp x) (mapc #'walk x)))))
                        (walk (get 'approve-dashboard-dispatch 'transient--layout)))
                      found))
              :not :to-be nil))))

(describe "The template of a new pull request"
  (it "is the setting of the repository, else the default one"
    (with-temp-buffer
      (let ((approve-create--base '((nameWithOwner . "acme-example/rocket")))
            (approve-create-template 'github)
            (approve-create-template-by-repository '(("^acme-example/" . "Ours")
                                                     ("rocket" . nil))))
        (expect (approve-create--template-setting) :to-equal "Ours")
        (setq approve-create-template-by-repository '(("^ACME-example/rocket$" . nil)))
        (expect (approve-create--template-setting) :to-be nil)
        (setq approve-create-template-by-repository nil)
        (expect (approve-create--template-setting) :to-be 'github))))

  (it "is text, a file's text, a function's, or the first of a list that gives one"
    (let ((file (make-temp-file "approve-template" nil ".md" "From a file\n")))
      (unwind-protect
          (cl-letf (((symbol-function 'approve-create--plist) (lambda () '(:base "main"))))
            (expect (approve-create--templates-of "Text") :to-equal
                    '((:path "approve-create-template" :text "Text")))
            (expect (plist-get (car (approve-create--templates-of (list 'file file))) :text)
                    :to-equal "From a file\n")
            (expect (approve-create--templates-of (lambda (pr) (format "Into %s" (plist-get pr :base))))
                    :to-equal '((:path "a function" :text "Into main")))
            (expect (approve-create--templates-of (list nil (lambda (_) nil) "Last"))
                    :to-equal '((:path "approve-create-template" :text "Last")))
            (expect (approve-create--github-wanted-p '(github "x")) :to-be t)
            (expect (approve-create--github-wanted-p (list 'file file)) :to-be nil))
        (delete-file file))))

  (it "leaves a title from the branch's name, as GitHub makes one"
    (expect (approve-create--humanize "feature/add-presets_now") :to-equal "Feature/add presets now")
    (expect (approve-create--humanize "") :to-equal "")))

;;; test-approve-create.el ends here
