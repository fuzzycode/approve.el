;;; test-approve-dashboard.el --- Tests for the dashboard -*- lexical-binding: t; -*-

;;; Commentary:

;; The dashboard (docs/ui.org, "Dashboard"; decision D39): a list per
;; entry of `approve-dashboard-sections', from GitHub's searches or the
;; pull requests opened in the session; loading, errors, a refresh of
;; one list, more of a list with +, answers that come too late, and
;; the commands on its rows and headings.  A fake transport answers
;; the requests.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-menus)
(require 'approve-test-helpers "helpers")

(defvar test-dashboard--requests nil
  "The requests the transport of the current test saw, newest first.")

(defvar test-dashboard--pending 0
  "How many requests the transport has not answered yet.")

(defvar test-dashboard--searches nil
  "What the fake GitHub finds: an alist of (SEARCH TOTAL . PRS).
SEARCH is the search as sent, is:pr included.  It sends PRS a page
at a time, its cursor the position after the page.")

(defvar test-dashboard--failing nil
  "An alist of (QUERY . STATUS): requests of QUERY fail with STATUS.")

(defvar test-dashboard--delays nil
  "Seconds to wait before answering, by request: a list used up in order.")

(defconst test-dashboard--viewer
  '((__typename . "User") (id . "U_me") (login . "me-example") (name . "Me")
    (url . "https://github.com/me-example"))
  "The viewer the fake GitHub knows.")

(defconst test-dashboard--details
  '((__typename . "PullRequest") (id . "PR_1234")
    (bodyText . "Retries failed requests with exponential back-off.")
    (mergeable . "CONFLICTING")
    (commitCount (totalCount . 3))
    (reviewRequests
     (nodes ((__typename . "ReviewRequest") (id . "RR_1")
             (requestedReviewer (__typename . "User") (login . "dave")))
            ((__typename . "ReviewRequest") (id . "RR_2")
             (requestedReviewer (__typename . "Team") (combinedSlug . "fuzzycode/core")))))
    (latestOpinionatedReviews
     (nodes ((__typename . "PullRequestReview") (id . "PRR_1") (state . "APPROVED")
             (author (login . "bob")) (onBehalfOf (nodes)))
            ((__typename . "PullRequestReview") (id . "PRR_2") (state . "CHANGES_REQUESTED")
             (author (login . "carol")) (onBehalfOf (nodes)))))
    ;; Erin only commented, on behalf of the docs team.
    (latestReviews
     (nodes ((__typename . "PullRequestReview") (id . "PRR_1") (state . "APPROVED")
             (author (login . "bob")) (onBehalfOf (nodes)))
            ((__typename . "PullRequestReview") (id . "PRR_3") (state . "COMMENTED")
             (author (login . "erin"))
             (onBehalfOf (nodes ((__typename . "Team") (id . "T_docs")
                                 (combinedSlug . "fuzzycode/docs")))))
            ((__typename . "PullRequestReview") (id . "PRR_4") (state . "COMMENTED")
             (author (login . "carol")) (onBehalfOf (nodes)))))
    (assignees (nodes ((__typename . "User") (id . "U_2") (login . "alice"))))
    (labels (nodes ((__typename . "Label") (id . "LA_1") (name . "enhancement")
                    (color . "a2eeef"))))
    (milestone (__typename . "Milestone") (id . "MI_1") (title . "0.2.0")
               (dueOn . "2026-12-30T00:00:00Z"))
    (closingIssuesReferences
     (nodes ((__typename . "Issue") (id . "I_1") (number . 12) (title . "Retries")
             (state . "OPEN")
             (repository (__typename . "Repository") (id . "R_1")
                         (nameWithOwner . "fuzzycode/approve")))
            ((__typename . "Issue") (id . "I_2") (number . 3) (title . "Flaky CI")
             (state . "CLOSED")
             (repository (__typename . "Repository") (id . "R_9")
                         (nameWithOwner . "acme/ci"))))))
  "The details the fake GitHub has of every pull request (eldoc's K).")

(defun test-dashboard--pr (number &rest fields)
  "Return pull request NUMBER of fuzzycode/approve as a search finds it.
FIELDS is a plist of field names and values that replace the
defaults: by @alice, open, updated two hours before `approve-test-now'."
  (let ((pr (copy-tree `((__typename . "PullRequest")
                         (id . ,(format "PR_%s" number))
                         (number . ,number)
                         (url . ,(format "https://github.com/fuzzycode/approve/pull/%s" number))
                         (title . ,(format "Pull request %s" number))
                         (state . "OPEN")
                         (isDraft)
                         (createdAt . "2026-10-01T12:00:00Z")
                         (updatedAt . "2026-10-04T10:00:00Z")
                         (author (__typename . "User") (id . "U_1") (login . "alice")
                                 (url . "https://github.com/alice"))
                         (authorAssociation . "MEMBER")
                         (repository (__typename . "Repository") (id . "R_1")
                                     (nameWithOwner . "fuzzycode/approve")
                                     (url . "https://github.com/fuzzycode/approve"))
                         (baseRefName . "main")
                         (headRefName . "feature/retry")
                         (headRefOid . ,(format "c0ffee%034d" number))
                         (additions . 340)
                         (deletions . 56)
                         (changedFiles . 12)
                         (commentCount (totalCount . 5))
                         (threadCount (totalCount . 15))
                         (reviewDecision . "CHANGES_REQUESTED")
                         (statusCheckRollup (__typename . "StatusCheckRollup")
                                            (id . ,(format "SCR_%s" number))
                                            (state . "PENDING"))))))
    (cl-loop for (field value) on fields by #'cddr
             do (setf (alist-get field pr) value))
    pr))

(defun test-dashboard--reply (request)
  "Return the fake GitHub's reply to REQUEST: (:body BODY) or (:status N)."
  (let ((name (plist-get request :name))
        (variables (plist-get request :variables)))
    (if-let* ((status (alist-get name test-dashboard--failing nil nil #'equal)))
        (list :status status)
      (pcase name
        ("queries/viewer.graphql"
         `(:body ((data (viewer ,@test-dashboard--viewer)))))
        ("queries/search-pull-requests.graphql"
         (let* ((found (cdr (assoc (alist-get 'search variables) test-dashboard--searches)))
                (prs (cdr found))
                (start (string-to-number (or (alist-get 'after variables) "0")))
                (end (min (length prs) (+ start (alist-get 'first variables)))))
           `(:body ((data (search (issueCount . ,(or (car found) 0))
                                  (pageInfo (hasNextPage . ,(< end (length prs)))
                                            (endCursor . ,(number-to-string end)))
                                  (nodes ,@(seq-subseq prs start end))))))))
        ("queries/pull-request-summary.graphql"
         (let ((number (alist-get 'number variables)))
           (if (equal (alist-get 'owner variables) "gone")
               '(:body ((data (repository (__typename . "Repository") (id . "R_2")
                                          (pullRequest)))))
             `(:body ((data (repository (__typename . "Repository") (id . "R_1")
                                        (pullRequest ,@(test-dashboard--pr number)))))))))
        ("queries/details/pull-request.graphql"
         `(:body ((data (repository (__typename . "Repository") (id . "R_1")
                                    (pullRequest ,@test-dashboard--details))))))
        (_ (list :status 404))))))

(defun test-dashboard--transport (request)
  "Answer REQUEST as the fake GitHub would, after its delay, if any."
  (push request test-dashboard--requests)
  (cl-incf test-dashboard--pending)
  (let* ((reply (test-dashboard--reply request))
         (timer (run-at-time
                 (or (pop test-dashboard--delays) 0) nil
                 (lambda ()
                   (cl-decf test-dashboard--pending)
                   (if (plist-get reply :status)
                       (funcall (plist-get request :on-failure)
                                (list :status (plist-get reply :status)
                                      :payload `((message . ,(if (= (plist-get reply :status) 401)
                                                                 "Bad credentials"
                                                               "Bad Gateway")))))
                     (funcall (plist-get request :on-success) (plist-get reply :body) nil))))))
    (lambda () (cancel-timer timer))))

(defmacro test-dashboard--with (sections &rest body)
  "Run BODY with the dashboard's lists SECTIONS and the fake GitHub.
No pull request was opened before; the dashboard is killed after."
  (declare (indent 1) (debug t))
  `(let ((approve-api-transport #'test-dashboard--transport)
         (approve-graphql-directory approve-test-graphql-directory)
         (approve-api-timeout nil)
         (approve-api-host nil)
         (approve-render-now approve-test-now)
         (approve-dashboard-sections ,sections)
         (approve-pr--recent nil)
         (test-dashboard--requests nil)
         (test-dashboard--pending 0)
         (test-dashboard--failing nil)
         (test-dashboard--delays nil)
         (inhibit-message t))
     (unwind-protect
         (progn ,@body)
       (when-let* ((buffer (get-buffer approve-dashboard-buffer-name)))
         (kill-buffer buffer)))))

(defun test-dashboard--settle ()
  "Wait until every list has loaded and the dashboard is redrawn."
  (approve-test-wait-for
   (lambda () (with-current-buffer approve-dashboard-buffer-name
                (and (zerop test-dashboard--pending)
                     (not (seq-some (lambda (list) (plist-get (cdr list) :loading))
                                    approve-dashboard--lists))
                     (not approve-dashboard--redraw-timer))))))

(defun test-dashboard--open ()
  "Open the dashboard, wait until it has loaded, and return its buffer."
  (let ((buffer (approve-dashboard)))
    (test-dashboard--settle)
    (set-buffer buffer)
    (goto-char (point-min))
    buffer))

(defun test-dashboard--searches-sent ()
  "Return the searches sent, oldest first, as (SEARCH . FIRST).
A later page's is (SEARCH FIRST . AFTER)."
  (mapcar (lambda (request)
            (let-alist (plist-get request :variables)
              (if .after
                  (cons .search (cons .first .after))
                (cons .search .first))))
          (seq-filter (lambda (request)
                        (equal (plist-get request :name)
                               "queries/search-pull-requests.graphql"))
                      (reverse test-dashboard--requests))))

(defun test-dashboard--goto (text)
  "Move point to the start of the first TEXT in the buffer."
  (goto-char (point-min))
  (unless (search-forward text nil t)
    (error "%S is not in the buffer" text))
  (goto-char (match-beginning 0)))

(defun test-dashboard--suffixes (prefix)
  "Return the suffixes of the transient PREFIX, as plists with :key and :command."
  (let ((found nil))
    (cl-labels ((walk (x)
                  (cond ((and (consp x) (keywordp (car x)) (plist-member x :command))
                         (push x found))
                        ((consp x) (walk (car x)) (walk (cdr x)))
                        ((vectorp x) (mapc #'walk x)))))
      (walk (get prefix 'transient--layout)))
    (nreverse found)))

(defconst test-dashboard--two
  '((:title "Needs my review" :filter "is:open review-requested:@me")
    (:title "My pull requests" :filter "is:open author:@me"))
  "Two lists of searches.")

(describe "The dashboard"
  :var (saved-icons)
  (before-all
    (setq saved-icons approve-use-nerd-icons
          approve-use-nerd-icons nil)
    (approve-icon-clear-cache))
  (after-all
    (setq approve-use-nerd-icons saved-icons)
    (approve-icon-clear-cache))
  (before-each
    (setq test-dashboard--searches
          (copy-tree
           `(("is:pr is:open review-requested:@me" 2
              ,(test-dashboard--pr 1234 'title "Add retry logic to the GraphQL client")
              ,(test-dashboard--pr 88 'title "Fix crash when opening empty files"))
             ("is:pr is:open author:@me" 0)))))

  (it "draws a title line, then a list per section with its count and rows"
    (test-dashboard--with (append test-dashboard--two
                                  '((:title "Recently viewed" :recent t)))
      (test-dashboard--open)
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (expect text :to-match "\\`Approve — pull requests +@me-example · [0-9][0-9]:[0-9][0-9] · g refresh\n\n")
        (expect text :to-match "^Needs my review (2)\n  ● #1234 +Add retry logic")
        (expect text :to-match "^  ● #88 +Fix crash when")
        (expect text :to-match "^My pull requests (0)\n  No pull requests\\.\n")
        (expect text :to-match "^Recently viewed (0)\n  None viewed in this session\\.\n"))
      (expect major-mode :to-be 'approve-dashboard-mode)
      (expect (buffer-name) :to-equal "*approve-dashboard*")))

  (it "lines up the columns of every list, with the lines each pull request changes"
    (setcdr (assoc "is:pr is:open author:@me" test-dashboard--searches)
            (list 1 (test-dashboard--pr 7 'title "Docs" 'additions 12013 'deletions 2
                                        'repository '((nameWithOwner . "acme/a-longer-name")))))
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (let ((first (progn (test-dashboard--goto "#1234")
                          (buffer-substring-no-properties (pos-bol) (pos-eol))))
            (other (progn (test-dashboard--goto "#7")
                          (buffer-substring-no-properties (pos-bol) (pos-eol)))))
        (expect (string-search "@alice" first) :to-be (string-search "@alice" other))
        (expect first :to-match "@alice    \\+340 −56  2h")
        (expect other :to-match "@alice  \\+12013  −2  2h"))))

  (it "fits its rows to the narrowest window, and draws them again when it changes"
    (test-dashboard--with test-dashboard--two
      (save-window-excursion
        (delete-other-windows)
        (test-dashboard--open)
        (expect (memq #'approve-dashboard--window-resized window-size-change-functions)
                :to-be-truthy)
        (test-dashboard--goto "#1234")
        (expect (string-width (buffer-substring-no-properties (pos-bol) (pos-eol)))
                :to-be (window-max-chars-per-line))
        ;; Redisplay calls it in a session; batch has none.
        (split-window-right)
        (approve-dashboard--window-resized (selected-window))
        (test-dashboard--settle)
        (expect (buffer-string) :to-match "#1234  Add retry…  fuzzycode/approve")
        (delete-other-windows)
        (approve-dashboard--window-resized (selected-window))
        (test-dashboard--settle)
        (test-dashboard--goto "#1234")
        (expect (string-width (buffer-substring-no-properties (pos-bol) (pos-eol)))
                :to-be (window-max-chars-per-line)))))

  (it "sends each search with is:pr and its limit, calling a filter function then"
    (let ((org "acme"))
      (test-dashboard--with `((:title "Mine" :filter "is:open author:@me" :limit 5)
                              (:title "Team" :filter ,(lambda () (format "org:%s" org)))
                              (:title "Many" :filter "is:open" :limit 500))
        (test-dashboard--open)
        (expect (test-dashboard--searches-sent)
                :to-equal '(("is:pr is:open author:@me" . 5)
                            ("is:pr org:acme" . 20)
                            ("is:pr is:open" . 100))))))

  (it "shows a list as loading until it answers, then keeps its rows while it loads again"
    (test-dashboard--with test-dashboard--two
      (with-current-buffer (approve-dashboard)
        (expect (buffer-string) :to-match "^Needs my review\n  ⟳ Loading…")
        (test-dashboard--settle)
        (test-dashboard--goto "#1234")
        (approve-dashboard-refresh-section)
        (expect (buffer-string) :to-match "^Needs my review (2) +⟳ loading…")
        (expect (buffer-string) :to-match "#1234")
        (test-dashboard--settle)
        (expect (buffer-string) :not :to-match "loading…"))))

  (it "collapses the lists marked :hidden at first"
    (test-dashboard--with '((:title "Shown" :filter "is:open author:@me")
                            (:title "Folded" :filter "is:open review-requested:@me" :hidden t))
      (test-dashboard--open)
      (expect (oref (approve-test-find-section 'approve-dashboard-list-section "Shown") hidden)
              :to-be nil)
      (expect (oref (approve-test-find-section 'approve-dashboard-list-section "Folded") hidden)
              :to-be-truthy)))

  (it "counts in a heading how many of what it finds a list shows, and nothing under"
    (setf (cadr (assoc "is:pr is:open review-requested:@me" test-dashboard--searches)) 23)
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (expect (buffer-string) :to-match "^Needs my review (2/23)\n")
      (expect (buffer-string) :to-match "^My pull requests (0)\n")
      (expect (buffer-string) :not :to-match "more")))

  (it "shows as many more as a list's limit with +, and as many when it loads again"
    (setcdr (assoc "is:pr is:open review-requested:@me" test-dashboard--searches)
            (cons 5 (mapcar #'test-dashboard--pr '(1 2 3 4 5))))
    (test-dashboard--with '((:title "Needs my review" :filter "is:open review-requested:@me"
                             :limit 2))
      (test-dashboard--open)
      (expect (buffer-string) :to-match "^Needs my review (2/5)\n  ● #1 .*\n  ● #2 .*\n\\'")
      (expect (keymap-lookup approve-dashboard-mode-map "+") :to-be 'approve-dashboard-load-more)
      (test-dashboard--goto "#2 ")
      (approve-dashboard-load-more)
      ;; It loads again, keeping its rows meanwhile.
      (expect (buffer-string) :to-match "^Needs my review (2/5) +⟳ loading…\n  ● #1 .*\n  ● #2 ")
      (test-dashboard--settle)
      (expect (buffer-string) :to-match "^Needs my review (4/5)\n  ● #1 .*\n  ● #2 .*\n  ● #3 .*\n  ● #4 ")
      (expect (buffer-substring-no-properties (pos-bol) (pos-eol)) :to-match "\\`  ● #2 ")
      (approve-dashboard-load-more)
      (test-dashboard--settle)
      (expect (buffer-string) :to-match "^Needs my review (5)\n")
      (expect (buffer-string) :to-match "#5 ")
      (expect (approve-dashboard-load-more) :to-throw 'user-error '("The list shows all it finds"))
      (approve-dashboard-refresh)
      (test-dashboard--settle)
      (expect (test-dashboard--searches-sent)
              :to-equal '(("is:pr is:open review-requested:@me" . 2)
                          ("is:pr is:open review-requested:@me" . 4)
                          ("is:pr is:open review-requested:@me" . 6)
                          ("is:pr is:open review-requested:@me" . 6)))))

  (it "asks for more than 100 pull requests in pages, each shown once"
    ;; GitHub's second page finds #1 again: it moved down the list meanwhile.
    (setcdr (assoc "is:pr is:open review-requested:@me" test-dashboard--searches)
            (cons 200 (mapcar #'test-dashboard--pr
                              (append (number-sequence 1 100) '(1) (number-sequence 101 200)))))
    (test-dashboard--with '((:title "Needs my review" :filter "is:open review-requested:@me"
                             :limit 100))
      (test-dashboard--open)
      (expect (buffer-string) :to-match "^Needs my review (100/200)\n")
      (test-dashboard--goto "Needs my review")
      (approve-dashboard-load-more)
      (test-dashboard--settle)
      (expect (cdr (test-dashboard--searches-sent))
              :to-equal '(("is:pr is:open review-requested:@me" . 100)
                          ("is:pr is:open review-requested:@me" 100 . "100")
                          ("is:pr is:open review-requested:@me" 1 . "200")))
      (expect (buffer-string) :to-match "^Needs my review (200)\n")
      (expect (how-many "^  ● #1 " (point-min) (point-max)) :to-be 1)
      (expect (buffer-string) :to-match "#200 ")))

  (it "shows more of the pull requests opened in the session with +"
    (test-dashboard--with '((:title "Recently viewed" :recent t :limit 1))
      (dolist (number '(1 2 3))
        (approve-pr-remember `(:host "github.com" :owner "fuzzycode" :repo "approve"
                               :number ,number)))
      (test-dashboard--open)
      (expect (buffer-string) :to-match "^Recently viewed (1/3)\n  ● #3 .*\n\\'")
      (test-dashboard--goto "#3 ")
      (approve-dashboard-load-more)
      (test-dashboard--settle)
      (expect (buffer-string) :to-match "^Recently viewed (2/3)\n  ● #3 .*\n  ● #2 .*\n\\'")))

  (it "says why + can't show more of a list, and the menu dims it"
    ;; GitHub's search finds 23 but gives 2: it gives no more than 1000.
    (setf (cadr (assoc "is:pr is:open review-requested:@me" test-dashboard--searches)) 23)
    (test-dashboard--with test-dashboard--two
      (with-current-buffer (approve-dashboard)
        (test-dashboard--goto "Needs my review")
        (expect (approve-action-why-not 'approve-dashboard-load-more)
                :to-equal "The list is loading")
        (test-dashboard--settle)
        (expect (approve-action-why-not 'approve-dashboard-load-more)
                :to-equal "GitHub gives no more of this search; open it on GitHub for the rest")
        (test-dashboard--goto "My pull requests")
        (expect (approve-action-why-not 'approve-dashboard-load-more)
                :to-equal "The list shows all it finds")
        (goto-char (point-min))
        (expect (approve-action-why-not 'approve-dashboard-load-more)
                :to-equal "Put point on a list of the dashboard")
        (setq test-dashboard--failing '(("queries/search-pull-requests.graphql" . 502)))
        (test-dashboard--goto "My pull requests")
        (approve-dashboard-refresh-section)
        (test-dashboard--settle)
        (expect (approve-dashboard-load-more) :to-throw 'user-error
                '("The list could not load; load it again first")))))

  (it "loads only the list at point again with G, keeping point on its row"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "#88")
      (forward-char 3)
      (setq test-dashboard--requests nil)
      (approve-dashboard-refresh-section)
      (test-dashboard--settle)
      (expect (test-dashboard--searches-sent)
              :to-equal '(("is:pr is:open review-requested:@me" . 20)))
      (expect (buffer-substring-no-properties (line-beginning-position) (point))
              :to-equal "  ● #88")
      (goto-char (point-min))
      (expect (approve-dashboard-refresh-section) :to-throw 'user-error)
      (expect (keymap-lookup approve-dashboard-mode-map "G")
              :to-be 'approve-dashboard-refresh-section)))

  (it "drops an answer that comes after the answer to a later request"
    (test-dashboard--with (list (car test-dashboard--two))
      (test-dashboard--open)
      (test-dashboard--goto "#1234")
      ;; The first request answers late, with a list that has changed since.
      (setq test-dashboard--delays '(0.2 0))
      (setcdr (assoc "is:pr is:open review-requested:@me" test-dashboard--searches)
              (list 1 (test-dashboard--pr 7 'title "Old answer")))
      (approve-dashboard-refresh-section)
      (setcdr (assoc "is:pr is:open review-requested:@me" test-dashboard--searches)
              (list 1 (test-dashboard--pr 8 'title "New answer")))
      (approve-dashboard-refresh-section)
      (test-dashboard--settle)
      (expect (buffer-string) :to-match "New answer")
      (expect (buffer-string) :not :to-match "Old answer")))

  (it "shows a list's error with how to retry it"
    (test-dashboard--with test-dashboard--two
      (setq test-dashboard--failing '(("queries/search-pull-requests.graphql" . 502)))
      (test-dashboard--open)
      (expect (buffer-string)
              :to-match "^Needs my review\n  ✗ Could not load the pull requests: Bad Gateway · G to retry")
      (expect (buffer-string) :to-match "@me-example")))

  (it "shows a filter that fails as its list's error"
    (test-dashboard--with `((:title "Broken" :filter ,(lambda () (error "No organization set")))
                            (:title "Nothing"))
      (test-dashboard--open)
      (expect (buffer-string) :to-match "^Broken\n  ✗ Could not load the pull requests: No organization set")
      (expect (buffer-string) :to-match "^Nothing\n  ✗ Could not load the pull requests: The list \"Nothing\" has neither")))

  (it "shows a token error once, instead of every list"
    (test-dashboard--with test-dashboard--two
      (setq test-dashboard--failing '(("queries/search-pull-requests.graphql" . 401)
                                      ("queries/viewer.graphql" . 401)))
      (test-dashboard--open)
      (let ((text (buffer-string)))
        (expect text :to-match "^✗ Could not use the GitHub token\\.\n  Bad credentials")
        (expect text :to-match "Approve asks ghub for the token")
        (expect text :to-match "g to retry")
        (expect text :not :to-match "Needs my review"))))

  (it "lists the pull requests opened in the session, newest first, without those GitHub lacks"
    (test-dashboard--with '((:title "Recently viewed" :recent t :limit 3))
      (approve-pr-remember '(:host "github.com" :owner "fuzzycode" :repo "approve" :number 1))
      (approve-pr-remember '(:host "github.com" :owner "gone" :repo "away" :number 2))
      (approve-pr-remember '(:host "github.com" :owner "fuzzycode" :repo "approve" :number 3))
      (approve-pr-remember '(:host "git.example.com" :owner "fuzzycode" :repo "approve" :number 4))
      (test-dashboard--open)
      (let ((summaries (seq-filter (lambda (request)
                                     (equal (plist-get request :name)
                                            "queries/pull-request-summary.graphql"))
                                   (reverse test-dashboard--requests))))
        (expect (mapcar (lambda (request) (alist-get 'number (plist-get request :variables)))
                        summaries)
                :to-equal '(4 3 2))
        (expect (plist-get (car summaries) :host) :to-equal "git.example.com/api/v3")
        (expect (plist-get (cadr summaries) :host) :to-equal "api.github.com"))
      ;; #1, past the limit, is counted but not asked for.
      (expect (buffer-string) :to-match "^Recently viewed (2/3)\n  ● #4 .*\n  ● #3 ")
      (expect (buffer-string) :not :to-match "#2 ")))

  (it "loads every list again each time it is asked for"
    (test-dashboard--with test-dashboard--two
      (let ((buffer (test-dashboard--open)))
        (expect (length (test-dashboard--searches-sent)) :to-be 2)
        (expect (approve-dashboard) :to-be buffer)
        (test-dashboard--settle)
        (expect (length (test-dashboard--searches-sent)) :to-be 4))))

  (it "is in the home directory, whatever buffer it is opened from (D56)"
    (test-dashboard--with test-dashboard--two
      (let ((elsewhere (file-name-as-directory temporary-file-directory)))
        (with-temp-buffer
          (setq default-directory elsewhere)
          (expect (buffer-local-value 'default-directory (approve-dashboard))
                  :to-equal (expand-file-name "~/")))
        (test-dashboard--settle)
        ;; A dashboard made before keeps no other directory.
        (with-current-buffer approve-dashboard-buffer-name
          (setq default-directory elsewhere))
        (with-temp-buffer
          (setq default-directory elsewhere)
          (expect (buffer-local-value 'default-directory (approve-dashboard))
                  :to-equal (expand-file-name "~/")))
        (test-dashboard--settle))))

  (it "opens a row's pull request with RET, and folds its list with TAB"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "Fix crash")
      (spy-on 'approve-pr-open)
      (approve-visit)
      (expect 'approve-pr-open :to-have-been-called-with
              '(:host "github.com" :owner "fuzzycode" :repo "approve" :number 88))
      (approve-section-toggle)
      (expect (oref (approve-test-find-section 'approve-dashboard-list-section
                                               "Needs my review")
                    hidden)
              :to-be-truthy)))

  (it "folds the list at point with zc and unfolds it with zo, from a row too"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (let ((list (approve-test-find-section 'approve-dashboard-list-section "Needs my review")))
        (test-dashboard--goto "Fix crash")
        (approve-section-hide)
        (expect (oref list hidden) :to-be-truthy)
        (expect (point) :to-equal (marker-position (oref list start)))
        (approve-section-hide)
        (expect (oref list hidden) :to-be-truthy)
        (approve-section-show)
        (expect (oref list hidden) :to-be nil)
        (approve-section-show)
        (expect (oref list hidden) :to-be nil))))

  (it "folds every list but the one at point with O, unfolding it"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (let ((mine (approve-test-find-section 'approve-dashboard-list-section "My pull requests"))
            (needs (approve-test-find-section 'approve-dashboard-list-section "Needs my review")))
        (test-dashboard--goto "#88")
        (approve-fold-others)
        (expect (oref mine hidden) :to-be-truthy)
        (expect (oref needs hidden) :to-be nil)
        (expect (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                :to-match "#88")
        (approve-section-hide)
        (goto-char (oref mine start))
        (approve-fold-others)
        (expect (oref mine hidden) :to-be nil)
        (expect (oref needs hidden) :to-be-truthy)
        (expect (keymap-lookup approve-dashboard-mode-map "O") :to-be 'approve-fold-others))))

  (it "folds and unfolds every list, and T toggles them all"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (let ((hidden (lambda ()
                      (mapcar (lambda (title)
                                (and (oref (approve-test-find-section
                                            'approve-dashboard-list-section title)
                                           hidden)
                                     t))
                              '("Needs my review" "My pull requests")))))
        (test-dashboard--goto "#88")
        (approve-dashboard-fold-lists)
        (expect (funcall hidden) :to-equal '(t t))
        (expect (approve-dashboard-lists-folded-p) :to-be-truthy)
        (expect (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                :to-match "\\`Needs my review (2)")
        ;; Lists stay folded when the dashboard loads again.
        (approve-dashboard-refresh)
        (test-dashboard--settle)
        (expect (funcall hidden) :to-equal '(t t))
        (approve-dashboard-unfold-lists)
        (expect (funcall hidden) :to-equal '(nil nil))
        (expect (keymap-lookup approve-dashboard-mode-map "T")
                :to-be 'approve-dashboard-toggle-lists)
        (approve-dashboard-toggle-lists)
        (expect (funcall hidden) :to-equal '(t t))
        (approve-dashboard-toggle-lists)
        (expect (funcall hidden) :to-equal '(nil nil)))))

  (it "opens a list's search on GitHub with o on its heading, and copies it with gy"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "My pull requests")
      (spy-on 'browse-url)
      (approve-browse)
      (expect 'browse-url :to-have-been-called-with
              "https://github.com/search?q=is%3Apr%20is%3Aopen%20author%3A%40me&type=pullrequests")
      (approve-copy)
      (expect (current-kill 0) :to-equal "is:pr is:open author:@me")
      (test-dashboard--goto "#1234")
      (approve-copy)
      (expect (current-kill 0) :to-equal "https://github.com/fuzzycode/approve/pull/1234")
      (goto-char (point-min))
      (expect (approve-browse) :to-throw 'user-error)))

  (it "copies a pull request's line, URL, sha, branch, title, repository and author under y"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (dolist (key '(("y y" . approve-dashboard-copy-line)
                     ("y u" . approve-dashboard-copy-url)
                     ("y s" . approve-dashboard-copy-short-sha)
                     ("y S" . approve-dashboard-copy-sha)
                     ("y b" . approve-dashboard-copy-branch)
                     ("y d" . approve-dashboard-copy-title)
                     ("y r" . approve-dashboard-copy-repository)
                     ("y a" . approve-dashboard-copy-author)))
        (expect (keymap-lookup approve-dashboard-mode-map (car key)) :to-be (cdr key)))
      ;; which-key and the like show labels, not the commands' names.
      (let ((labels nil))
        (map-keymap (lambda (event binding)
                      (push (cons (single-key-description event) (car binding)) labels))
                    approve-dashboard-copy-map)
        (expect (sort labels (lambda (a b) (string< (car a) (car b))))
                :to-equal '(("S" . "Sha") ("a" . "Author") ("b" . "Branch") ("d" . "Title")
                            ("r" . "Repository") ("s" . "Short sha") ("u" . "URL")
                            ("y" . "Line / search"))))
      (let ((y nil))
        (map-keymap (lambda (event binding)
                      (when (and (eq event ?y) (not y))
                        (setq y binding)))
                    approve-dashboard-mode-map)
        (expect y :to-equal (cons "copy" approve-dashboard-copy-map)))
      (cl-flet ((copied (command)
                  (funcall command)
                  (current-kill 0)))
        ;; Anywhere on the row, its end included.
        (test-dashboard--goto "#1234")
        (end-of-line)
        (expect (copied #'approve-dashboard-copy-line)
                :to-equal (concat "fuzzycode/approve#1234 Add retry logic to the GraphQL client"
                                  " (@alice) https://github.com/fuzzycode/approve/pull/1234"))
        (expect (copied #'approve-dashboard-copy-url)
                :to-equal "https://github.com/fuzzycode/approve/pull/1234")
        (expect (copied #'approve-dashboard-copy-short-sha) :to-equal "c0ffee0")
        (expect (copied #'approve-dashboard-copy-sha)
                :to-equal "c0ffee0000000000000000000000000000001234")
        (expect (copied #'approve-dashboard-copy-branch) :to-equal "feature/retry")
        (expect (copied #'approve-dashboard-copy-title)
                :to-equal "Add retry logic to the GraphQL client")
        (expect (copied #'approve-dashboard-copy-repository) :to-equal "fuzzycode/approve")
        (expect (copied #'approve-dashboard-copy-author) :to-equal "@alice")
        ;; C-u leaves the @ out.
        (let ((current-prefix-arg '(4)))
          (call-interactively #'approve-dashboard-copy-author))
        (expect (current-kill 0) :to-equal "alice"))))

  (it "copies a search and its URL from its heading with y y and y u, and nothing else"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "My pull requests")
      (approve-dashboard-copy-line)
      (expect (current-kill 0) :to-equal "is:pr is:open author:@me")
      (approve-dashboard-copy-url)
      (expect (current-kill 0)
              :to-equal "https://github.com/search?q=is%3Apr%20is%3Aopen%20author%3A%40me&type=pullrequests")
      (dolist (command '(approve-dashboard-copy-short-sha approve-dashboard-copy-sha
                         approve-dashboard-copy-branch approve-dashboard-copy-title
                         approve-dashboard-copy-repository approve-dashboard-copy-author))
        (expect (approve-action-why-not command) :to-equal "Put point on a pull request")
        (expect (funcall command) :to-throw 'user-error '("Put point on a pull request")))
      ;; The title line is neither.
      (goto-char (point-min))
      (dolist (command '(approve-dashboard-copy-line approve-dashboard-copy-url))
        (expect (approve-action-why-not command)
                :to-equal "Put point on a pull request, or on the heading of a search"))
      (test-dashboard--goto "#88")
      (dolist (command '(approve-dashboard-copy-line approve-dashboard-copy-url
                         approve-dashboard-copy-short-sha approve-dashboard-copy-author))
        (expect (approve-action-why-not command) :to-be nil))))

  (it "copies the line in the format the user picks, a string or a function"
    (let ((pr (test-dashboard--pr 7 'title "Docs" 'author nil 'headRefName "docs")))
      (let ((approve-dashboard-copy-line-format "[%r#%n: %t](%u) %s %S %b→%B by %a"))
        (expect (approve-dashboard-line-text pr)
                :to-equal (concat "[fuzzycode/approve#7: Docs](https://github.com/fuzzycode/approve/pull/7)"
                                  " c0ffee0 c0ffee0000000000000000000000000000000007"
                                  " docs→main by ghost")))
      (let ((approve-dashboard-copy-line-format
             (lambda (pr) (format "PR %s" (alist-get 'number pr)))))
        (expect (approve-dashboard-line-text pr) :to-equal "PR 7"))))

  (it "says there is nothing to copy when GitHub didn't send it"
    (setcdr (assoc "is:pr is:open author:@me" test-dashboard--searches)
            (list 1 (test-dashboard--pr 7 'headRefOid nil 'headRefName nil 'author nil)))
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "#7")
      (expect (approve-dashboard-copy-short-sha) :to-throw 'user-error '("Nothing to copy here"))
      (expect (approve-dashboard-copy-sha) :to-throw 'user-error '("Nothing to copy here"))
      (expect (approve-dashboard-copy-branch) :to-throw 'user-error '("Nothing to copy here"))
      (approve-dashboard-copy-author)
      (expect (current-kill 0) :to-equal "@ghost")
      (approve-dashboard-copy-author t)
      (expect (current-kill 0) :to-equal "ghost")))

  (it "describes a pull request and a search in the echo area"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "#1234")
      (expect (substring-no-properties
               (plist-get (approve-eldoc-describe (approve-context-at-point)) :echo))
              :to-equal (concat "#1234 Add retry logic to the GraphQL client — @alice (member)"
                                " · changes requested · checks running · 5 comments, 15 threads"
                                " · +340 −56 in 12 files · feature/retry → main"))
      (let ((doc (plist-get (approve-eldoc-describe (approve-context-at-point)) :doc)))
        (expect doc :to-match "Add retry logic to the GraphQL client")
        (expect doc :to-match "^Author +@alice (member)")
        (expect doc :to-match "^Review +changes requested")
        (expect doc :to-match "^Checks +◐ running")
        (expect doc :to-match "^Discussion +5 comments, 15 threads"))
      (test-dashboard--goto "Needs my review")
      (expect (substring-no-properties
               (plist-get (approve-eldoc-describe (approve-context-at-point)) :echo))
              :to-equal "Needs my review — is:pr is:open review-requested:@me — 2 found")
      (goto-char (point-max))
      (expect (approve-context-at-point) :to-be nil)))

  (it "names a draft, and leaves out what a pull request lacks, in the echo area"
    (setcdr (assoc "is:pr is:open author:@me" test-dashboard--searches)
            (list 1 (test-dashboard--pr 6 'title "WIP: move the settings to TOML"
                                        'isDraft t 'authorAssociation "NONE"
                                        'reviewDecision nil 'statusCheckRollup nil
                                        'commentCount '((totalCount . 0))
                                        'threadCount '((totalCount . 0))
                                        'additions 11 'deletions 10 'changedFiles 1)))
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "#6 ")
      (expect (substring-no-properties
               (plist-get (approve-eldoc-describe (approve-context-at-point)) :echo))
              :to-equal (concat "#6 WIP: move the settings to TOML — draft · @alice"
                                " · +11 −10 in 1 file · feature/retry → main"))))

  (it "names a queued pull request with its place in the merge queue, and when it merges (D65)"
    (setcdr (assoc "is:pr is:open author:@me" test-dashboard--searches)
            (list 1 (test-dashboard--pr 8 'isInMergeQueue t
                                        'mergeQueueEntry '((__typename . "MergeQueueEntry")
                                                           (id . "MQE_8") (position . 15)
                                                           (state . "AWAITING_CHECKS")
                                                           (estimatedTimeToMerge . 370))
                                        'reviewDecision "APPROVED")))
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (test-dashboard--goto "#8 ")
      (let ((description (approve-eldoc-describe (approve-context-at-point))))
        (expect (substring-no-properties (plist-get description :echo))
                :to-match "\\`#8 Pull request 8 — queued, 14 ahead · @alice (member) · approved")
        (let ((doc (substring-no-properties (plist-get description :doc))))
          (expect doc :to-match "^State +queued$")
          (expect doc :to-match "^Queue +14 pull requests ahead · about 6 minutes to merge$")))))

  (it "fetches who reviews it, its labels and the rest for the eldoc buffer"
    (test-dashboard--with test-dashboard--two
      (approve-eldoc-clear-cache)
      ;; Eldoc would show its buffer when the details arrive.
      (spy-on 'eldoc-print-current-symbol-info)
      (test-dashboard--open)
      (test-dashboard--goto "#1234")
      (let ((context (approve-context-at-point)))
        (expect (plist-get (approve-eldoc-describe-pull-request context nil) :details)
                :to-equal '(pull-request "fuzzycode" "approve" 1234 "github.com"))
        (expect (plist-get (approve-eldoc-describe context t) :doc)
                :to-match "loading details…")
        (test-dashboard--settle)
        (let ((request (car test-dashboard--requests)))
          (expect (plist-get request :name) :to-equal "queries/details/pull-request.graphql")
          (expect (plist-get request :variables)
                  :to-equal '((owner . "fuzzycode") (name . "approve") (number . 1234))))
        (let ((doc (substring-no-properties (plist-get (approve-eldoc-describe context) :doc))))
          (expect doc :to-match "^Changes +12 files · \\+340 −56 · 3 commits")
          (expect doc :to-match (concat "^Reviewers +✓ @bob  ✗ @carol  💬 @erin  💬 @fuzzycode/docs"
                                        "  ○ @dave  ○ @fuzzycode/core"))
          (expect doc :to-match "^Assignees +@alice")
          (expect doc :to-match "^Labels +enhancement")
          (expect doc :to-match "^Milestone +0.2.0 (due 2026-12-30)")
          (expect doc :to-match "^Closes +#12 Retries, acme/ci#3 Flaky CI (closed)")
          (expect doc :to-match "^Mergeable +no, it has conflicts")
          (expect doc :to-match "^Retries failed requests with exponential back-off\\.")
          (expect doc :not :to-match "loading details"))
        (approve-eldoc-clear-cache)))))

(describe "The dashboard's menu"
  (it "opens on ?, with the dashboard's keys, and reaches every command it binds"
    (expect (keymap-lookup approve-dashboard-mode-map "?") :to-be 'approve-dashboard-dispatch)
    (let ((suffixes (test-dashboard--suffixes 'approve-dashboard-dispatch))
          (bound nil))
      (dolist (suffix suffixes)
        (expect (commandp (plist-get suffix :command)) :to-be-truthy)
        (expect (keymap-lookup approve-dashboard-mode-map
                               (key-description (kbd (plist-get suffix :key))))
                :to-be (plist-get suffix :command)))
      (dolist (map (list approve-dashboard-mode-map approve-dashboard-copy-map))
        (map-keymap (lambda (_event binding)
                      ;; A labelled key, (LABEL . COMMAND), runs COMMAND.
                      (when (and (consp binding) (stringp (car binding)))
                        (setq binding (cdr binding)))
                      (when (and (symbolp binding)
                                 (string-prefix-p "approve-" (symbol-name binding)))
                        (push binding bound)))
                    map))
      (expect (seq-difference (delete-dups bound)
                              (cons 'approve-dashboard-dispatch
                                    (mapcar (lambda (suffix) (plist-get suffix :command))
                                            suffixes)))
              :to-equal nil)))

  (it "dims G outside a list"
    (test-dashboard--with test-dashboard--two
      (test-dashboard--open)
      (expect (approve-action-why-not 'approve-dashboard-refresh-section)
              :to-equal "Put point on a list of the dashboard")
      (test-dashboard--goto "#1234")
      (expect (approve-action-why-not 'approve-dashboard-refresh-section) :to-be nil))))

;;; test-approve-dashboard.el ends here
