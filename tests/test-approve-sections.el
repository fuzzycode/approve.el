;;; test-approve-sections.el --- Tests for the sections of the PR buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; What the header, metadata rows, pending review, description, commits,
;; file list and timeline show for the fixtures, and the things
;; (people, labels, commits) they carry for the context and eldoc.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-test-helpers "helpers")

(defvar test-sections--buffer nil
  "The loaded medium PR buffer the tests read.")

(defun test-sections--text (type &optional value)
  "Return the text of the first section of TYPE (and VALUE)."
  (with-current-buffer test-sections--buffer
    (let ((section (approve-test-find-section type value)))
      (unless section (error "No %s section" type))
      (approve-test-section-text section))))

(defun test-sections--thing-at (text)
  "Return the `approve-thing' at the first TEXT in the buffer."
  (with-current-buffer test-sections--buffer
    (goto-char (point-min))
    (search-forward text)
    (get-text-property (match-beginning 0) 'approve-thing)))

(describe "The sections of the medium PR"
  (before-all
    (let ((approve-use-nerd-icons nil))
      (approve-icon-clear-cache)
      (approve-test-with-fixture "medium"
        (setq test-sections--buffer (approve-test-open-pr "medium"))
        (with-current-buffer test-sections--buffer
          (approve-test-show-file-list)))))
  (after-all
    (kill-buffer test-sections--buffer)
    (approve-icon-clear-cache))

  (describe "header"
    (it "shows the author, repository, branches and dates as rows; the title is in the header line"
      (let ((lines (split-string (test-sections--text 'approve-header-section) "\n")))
        (expect (nth 0 lines) :to-equal "Author      @alice-example")
        (expect (nth 1 lines) :to-equal "Repository  acme-example/rocket")
        (expect (nth 2 lines) :to-equal "Branch      parser-rewrite → main")
        (expect (nth 3 lines) :to-equal "Opened      3 days ago · updated 23 hours ago")
        (expect (nth 4 lines) :to-match "\\`Reviewers ")))

    (it "says when and by whom a merged PR was merged"
      (cl-letf (((symbol-function 'approve-pr-fields)
                 (lambda (_fields)
                   '((createdAt . "2026-10-01T12:00:00Z") (updatedAt . "2026-10-04T10:00:00Z")
                     (merged . t) (mergedAt . "2026-10-04T11:00:00Z")
                     (mergedBy (login . "bob-example"))))))
        (let ((approve-render-now approve-test-now))
          (let ((dates (approve-sections--dates)))
            (expect (substring-no-properties dates)
                    :to-equal "3 days ago · updated 2 hours ago · merged 1 hour ago by @bob-example")
            ;; Dates look like the other rows' values; only the words are dim.
            (expect (get-text-property 0 'face dates) :to-be 'default)
            (expect (get-text-property (string-search "updated" dates) 'face dates)
                    :to-be 'approve-dim)))))

    (it "links the repository and carries the branches"
      (with-current-buffer test-sections--buffer
        (goto-char (point-min))
        (search-forward "acme-example/rocket")
        (expect (get-text-property (match-beginning 0) 'approve-url)
                :to-match "/acme-example/rocket\\'"))
      (expect (plist-get (test-sections--thing-at "parser-rewrite →") :kind) :to-be 'branch))

    (it "shows reviewers with their verdicts, who only commented, then who is asked"
      ;; Dave's review was dismissed and he is asked again: asked wins.
      (expect (test-sections--text 'approve-meta-section 'reviewers)
              :to-equal "Reviewers   ✓ @bob-example   ✗ @carol-example   💬 @vera-example   ○ @dave-example   ○ @acme-example/core\n"))

    (it "shows a team a member reviewed on behalf of, with that review's mark"
      (cl-letf (((symbol-function 'approve-pr-fields)
                 (lambda (_fields)
                   `((latestOpinionatedReviews
                      ((state . "APPROVED") (author (login . "ann"))
                       (onBehalfOf ((__typename . "Team") (id . "T_core")
                                    (combinedSlug . "acme/core")))))
                     (latestReviews
                      ((state . "COMMENTED") (author (login . "ann")))
                      ((state . "COMMENTED") (author (login . "bob"))
                       (onBehalfOf ((__typename . "Team") (id . "T_docs")
                                    (combinedSlug . "acme/docs")))))
                     (reviewRequests
                      ((requestedReviewer (__typename . "Team") (id . "T_web")
                                          (combinedSlug . "acme/web"))))))))
        (let ((approve-use-nerd-icons nil))
          (let ((row (approve-sections--reviewers)))
            (expect (substring-no-properties row)
                    :to-equal "✓ @ann   💬 @bob   ✓ @acme/core   💬 @acme/docs   ○ @acme/web")
            (expect (plist-get (get-text-property (string-search "@acme/core" row)
                                                  'approve-thing row)
                               :kind)
                    :to-be 'team)))))

    (it "wraps reviewers that don't fit, the next lines under the first one"
      (cl-letf (((symbol-function 'approve-pr-fields)
                 (lambda (_fields)
                   `((latestOpinionatedReviews
                      ,@(mapcar (lambda (login)
                                  `((state . "APPROVED") (author (login . ,login))))
                                '("ann" "bob" "cid")))
                     (reviewRequests
                      ,@(mapcar (lambda (login)
                                  `((requestedReviewer (__typename . "User")
                                                       (login . ,login))))
                                '("dan" "eve")))))))
        (let* ((approve-use-nerd-icons nil)
               (approve-page-width 40)
               (row (with-temp-buffer
                      (approve-sections-meta-row "Reviewers"
                                                  (approve-sections--reviewers)))))
          (expect (substring-no-properties row)
                  :to-equal (concat "Reviewers   ✓ @ann   ✓ @bob   ✓ @cid\n"
                                    "            ○ @dan   ○ @eve"))
          ;; Copying leaves the indentation out.
          (expect (approve-render-strip-decorations row)
                  :to-equal "Reviewers   ✓ @ann   ✓ @bob   ✓ @cid\n○ @dan   ○ @eve"))))

    (it "wraps labels, assignees and issues the same way"
      (cl-letf (((symbol-function 'approve-pr-field)
                 (lambda (field)
                   (pcase field
                     ('labels (mapcar (lambda (name) `((name . ,name) (color . "ededed")))
                                      '("bug" "parser" "performance" "lexer")))
                     ('assignees (mapcar (lambda (login) `((login . ,login)))
                                         '("alice-example" "bob-example" "carol-example")))
                     ('closingIssuesReferences
                      '(((number . 1) (title . "Slow")) ((number . 2) (title . "Wrong"))
                        ((number . 3) (title . "Crashes"))))))))
        (let ((approve-page-width 40))
          (with-temp-buffer
            (expect (substring-no-properties (approve-sections-meta-value 'labels))
                    :to-equal " bug   parser   performance \n             lexer ")
            (expect (substring-no-properties (approve-sections-meta-value 'assignees))
                    :to-equal "@alice-example  @bob-example\n            @carol-example")
            (expect (substring-no-properties (approve-sections-meta-value 'issues))
                    :to-equal "#1 Slow   #2 Wrong\n            #3 Crashes")))))

    (it "shows assignees, labels, milestone, closing issues and status"
      (expect (test-sections--text 'approve-meta-section 'assignees)
              :to-equal "Assignees   @alice-example\n")
      (expect (test-sections--text 'approve-meta-section 'labels)
              :to-equal "Labels       enhancement   area: parser \n")
      (expect (test-sections--text 'approve-meta-section 'milestone)
              :to-equal "Milestone   v1.2\n")
      (expect (test-sections--text 'approve-meta-section 'issues)
              :to-equal "Issues      #12 The parser is slow on large inputs\n")
      (expect (test-sections--text 'approve-meta-section 'status)
              :to-equal "Status      ✗ Changes requested · ✓ No conflicts · ✗ 2 of 6 checks passed\n"))

    (it "says in the State row, above Status, whether the PR can merge"
      (expect (test-sections--text 'approve-meta-section 'state)
              :to-equal "State       ✗ Blocked · changes requested · 1 check failing · 3 checks running\n")
      (with-current-buffer test-sections--buffer
        (expect (oref (approve-test-find-section 'approve-meta-section 'state) end)
                :to-equal (oref (approve-test-find-section 'approve-meta-section 'status)
                                start))))

    (it "says each state of a PR in the State row"
      (let* ((approve-use-nerd-icons nil)
             (pr nil)
             (state (lambda (&rest fields)
                      (setq pr (append fields '((state . "OPEN") (baseRefName . "main"))))
                      (substring-no-properties (approve-sections--state)))))
        (approve-icon-clear-cache)
        (cl-letf (((symbol-function 'approve-pr-fields)
                   (lambda (names) (mapcar (lambda (name) (assq name pr)) names)))
                  ((symbol-function 'approve-pr-field)
                   (lambda (name) (alist-get name pr))))
          (expect (funcall state '(state . "MERGED")) :to-equal "⮌ Merged")
          (expect (funcall state '(state . "CLOSED")) :to-equal "⊘ Closed")
          (expect (funcall state '(isDraft . t) '(mergeStateStatus . "DRAFT"))
                  :to-equal "◌ Draft")
          (expect (funcall state '(isInMergeQueue . t)
                           '(mergeQueueEntry (position . 15) (state . "QUEUED")))
                  :to-equal "⧗ Queued · 14 ahead")
          (expect (funcall state '(mergeable . "CONFLICTING") '(mergeStateStatus . "DIRTY")
                           '(reviewDecision . "REVIEW_REQUIRED"))
                  :to-equal "✗ Blocked · conflicts · review required")
          (expect (funcall state '(mergeable . "MERGEABLE") '(mergeStateStatus . "BEHIND")
                           '(reviewDecision . "APPROVED")
                           '(autoMergeRequest (mergeMethod . "SQUASH")))
                  :to-equal "✗ Blocked · behind main · auto-merge (squash)")
          (expect (funcall state '(mergeStateStatus . "BLOCKED") '(isMergeQueueEnabled . t)
                           '(autoMergeRequest (mergeMethod . "MERGE")))
                  :to-equal "✗ Blocked · rules of main · queued when ready")
          (expect (funcall state '(mergeable . "MERGEABLE") '(mergeStateStatus . "CLEAN"))
                  :to-equal "✓ Ready to merge")
          (expect (funcall state '(mergeStateStatus . "UNSTABLE")
                           '(statusCheckRollup
                             (contextCounts
                              (checkRunCountsByState ((state . "SUCCESS") (count . 4))
                                                     ((state . "FAILURE") (count . 1))))))
                  :to-equal "✓ Ready to merge · 1 check failing")
          (expect (funcall state '(mergeable . "UNKNOWN") '(mergeStateStatus . "UNKNOWN"))
                  :to-equal "● Open · checking whether it can merge")
          ;; Marked ready for review, GitHub still says DRAFT until it is loaded again.
          (expect (funcall state '(mergeStateStatus . "DRAFT"))
                  :to-equal "● Open · checking whether it can merge"))
        (approve-icon-clear-cache)))

    (it "carries what people, labels and issues are"
      (expect (plist-get (test-sections--thing-at "bob-example") :login) :to-equal "bob-example")
      (expect (plist-get (test-sections--thing-at "@acme-example/core") :kind) :to-be 'team)
      (expect (plist-get (test-sections--thing-at " enhancement ") :kind) :to-be 'label)
      (expect (plist-get (test-sections--thing-at "#12") :number) :to-equal 12)
      (expect (plist-get (test-sections--thing-at "v1.2") :kind) :to-be 'milestone)
      (expect (plist-get (test-sections--thing-at "parser-rewrite") :kind) :to-be 'branch)))

  (describe "pending review"
    (it "lists the viewer's pending comments with where they are"
      (let ((lines (split-string (test-sections--text 'approve-pending-review-section)
                                 "\n" t)))
        (expect (car lines) :to-match "\\`Your pending review (3)")
        (expect (nth 1 lines) :to-match "\\`  internal/parser/parser.go:134 +Is this branch reachable")
        (expect (nth 2 lines) :to-match "\\`  internal/engine/engine.go:365–367 ")
        (expect (length lines) :to-equal 4)))

    (it "lists its comments without the pending face"
      (with-current-buffer test-sections--buffer
        (let ((section (approve-test-find-section 'approve-pending-review-section)))
          (expect (seq-some (lambda (pos)
                              (memq 'approve-pending
                                    (ensure-list (get-text-property pos 'face))))
                            (number-sequence (oref section start) (1- (oref section end))))
                  :to-be nil)))))

  (describe "description"
    (it "shows the rendered body and its reactions"
      (expect (test-sections--text 'approve-description-section)
              :to-equal (concat "Description  e edit\n"
                                "  Rewrites the parser for speed and renames the queue to a scheduler.\n\n"
                                "  The lexer fixes come in a follow-up commit.\n\n"
                                "  Fixes #12.\n\n  👍 3  🚀 1\n\n")))

    (it "says it was edited right after its heading"
      (cl-letf (((symbol-function 'approve-pr-fields)
                 (lambda (_fields)
                   '((id . "PR_1") (bodyHTML . "<p>Hello</p>")
                     (lastEditedAt . "2026-10-04T10:00:00Z"))))
                ((symbol-function 'approve-model-root-ref) (lambda () t)))
        (with-temp-buffer
          (magit-section-mode)
          (let ((inhibit-read-only t))
            (magit-insert-section (root)
              (approve-insert-description-section)))
          (goto-char (point-min))
          (expect (buffer-substring-no-properties (point-min) (line-end-position))
                  :to-equal "Description · edited")
          (search-forward "edited")
          (expect (plist-get (get-text-property (match-beginning 0) 'approve-thing) :kind)
                  :to-be 'date)))))

  (describe "commits"
    (it "counts commits and marks those after the viewer's review"
      (let ((lines (split-string (test-sections--text 'approve-commits-section) "\n" t)))
        (expect (car lines) :to-match "\\`Commits (4) +2 new since your review")
        (expect (nth 2 lines) :to-match "\\`    6fa7df8  Rename the queue to scheduler .*← your review")
        (expect (nth 3 lines) :to-match "\\`  ┃ 71cc73d  Address review comments .* new\\'")))

    (it "carries each commit's oid"
      (expect (plist-get (test-sections--thing-at "dd4ac8a") :kind) :to-be 'commit))

    (it "shows a headline of 72 columns whole, the columns fitting the longest"
      (let* ((approve-render-now approve-test-now)
             (long (concat "fix(clone): fetch into the clone itself, "
                           "not whichever worktree is first"))
             (commits `(((oid . "a") (abbreviatedOid . "aaaaaaa")
                         (messageHeadline . ,long)
                         (author (name . "Ann Example"))
                         (committedDate . "2026-10-04T10:00:00Z"))
                        ((oid . "b") (abbreviatedOid . "bbbbbbb")
                         (messageHeadline . "Fix typo")
                         (author (user (login . "bob")))
                         (committedDate . "2026-10-01T12:00:00Z")
                         (statusCheckRollup (state . "SUCCESS")))))
             (columns (approve-sections--commit-columns commits))
             (lines (mapcar (lambda (commit)
                              (substring-no-properties
                               (approve-sections--commit-line commit columns nil nil)))
                            commits)))
        (expect (length long) :to-equal 72)
        (expect columns :to-equal '(72 11 11))
        (expect (nth 0 lines) :to-equal (concat "  aaaaaaa  " long "  Ann Example  2 hours ago"))
        (expect (nth 1 lines)
                :to-equal (concat "  bbbbbbb  " (approve-render-pad "Fix typo" 72)
                                  "  @bob         3 days ago   "
                                  (substring-no-properties
                                   (approve-sections--rollup-icon "SUCCESS"))))))

    (it "cuts an author longer than 20 columns"
      (let ((columns (approve-sections--commit-columns
                      '(((author (name . "A Very Long Example Name Indeed")))))))
        (expect (nth 1 columns) :to-equal 20))))

  (describe "files"
    (it "sums the files up in the heading"
      (expect (car (split-string (test-sections--text 'approve-files-section) "\n"))
              :to-match "\\`Files changed (30)  \\+987 −184 +2 unresolved file threads\\'"))

    (it "lists each file with its counts, bar and threads on the whole file"
      ;; parser.go has one thread on the file and four on lines: the
      ;; diff's heading counts those.
      (expect (test-sections--text 'approve-file-entry-section "internal/parser/parser.go")
              :to-match "\\`  internal/parser/parser.go +\\+21  −11  ██▒ +💬 1\n")
      (expect (test-sections--text 'approve-file-entry-section "internal/engine/engine.go")
              :not :to-match "💬")
      (expect (test-sections--text 'approve-file-entry-section "internal/engine/legacy.go")
              :to-match "\\`  internal/engine/legacy.go +\\+0  −38  ▒▒▒▒ "))

    (it "strikes through the path of a deleted file, not its padding"
      (with-current-buffer test-sections--buffer
        (let ((faces (lambda (path offset)
                       (let ((section (approve-test-find-section
                                       'approve-file-entry-section path)))
                         (goto-char (oref section start))
                         (search-forward path)
                         (ensure-list (get-text-property (+ (match-beginning 0) offset)
                                                         'face))))))
          (expect (funcall faces "internal/engine/legacy.go" 0)
                  :to-equal '(approve-file-deleted-path approve-path))
          (expect (funcall faces "internal/engine/legacy.go"
                           (length "internal/engine/legacy.go"))
                  :not :to-contain 'approve-file-deleted-path)
          (expect (funcall faces "internal/engine/engine.go" 0)
                  :to-equal '(approve-path)))))

    (it "marks red the threads that ask for changes, and only those (D34)"
      ;; carol's latest verdict requests changes; her thread on parser.go
      ;; is on the whole file, so the file list's mark is red and the
      ;; diff heading's, which counts threads on lines, is not.
      (with-current-buffer test-sections--buffer
        (let ((red (lambda (type path)
                     (let ((section (approve-test-find-section type path)))
                       (seq-some (lambda (pos)
                                   (memq 'approve-thread-mark-changes-requested
                                         (ensure-list (get-text-property pos 'face))))
                                 (number-sequence (oref section start)
                                                  (1- (or (oref section content)
                                                          (oref section end)))))))))
          (expect (funcall red 'approve-file-entry-section "internal/parser/parser.go")
                  :to-be-truthy)
          (expect (funcall red 'approve-file-section "internal/parser/parser.go")
                  :not :to-be-truthy)
          (expect (seq-filter (lambda (file)
                                (funcall red 'approve-file-entry-section
                                         (alist-get 'path file)))
                              (approve-pr-files))
                  :to-equal (list (seq-find (lambda (file)
                                              (equal (alist-get 'path file)
                                                     "internal/parser/parser.go"))
                                            (approve-pr-files)))))))

    (it "leaves out which files are viewed, which the diff's headings say"
      (with-current-buffer test-sections--buffer
        (let ((section (approve-test-find-section 'approve-file-entry-section
                                                  "internal/engine/legacy.go")))
          ;; legacy.go is viewed: it is neither marked nor dimmed.
          (expect (seq-some (lambda (pos)
                              (memq 'approve-viewed
                                    (ensure-list (get-text-property pos 'face))))
                            (number-sequence (oref section start) (1- (oref section end))))
                  :to-be nil)))))

  (describe "timeline"
    (it "starts with who opened the PR and ends the line"
      (let ((lines (split-string (test-sections--text 'approve-timeline-section) "\n" t)))
        (expect (car lines) :to-match "\\`Timeline (30) +14 new since your review\\'")
        (expect (nth 1 lines) :to-equal "  @alice-example opened this 3 days ago")
        (expect (car (last lines)) :to-equal "  ╰ C comment on this pull request")))

    (it "says no more is loading once the last page is in"
      (expect (test-sections--text 'approve-timeline-section)
              :not :to-match "more is loading"))

    (it "folds runs of commits and of labels"
      (let ((text (test-sections--text 'approve-timeline-section)))
        (expect text :to-match "  ├ ↑ @alice-example pushed 2 commits · 3 days ago\n  │     dd4ac8a  Add the new parser\n  │     6fa7df8  Rename")
        (expect text :to-match "  ├ 🏷 @alice-example added  enhancement   area: parser  · 3 days ago")))

    (it "shows comments and reviews with their verdict, body and code comments"
      (let ((text (test-sections--text 'approve-timeline-section)))
        (expect text :to-match "  ├ 💬 @bob-example commented · 3 days ago +r quote · \\+ react\n  │   Thanks! I'll take a look today.\n  │   👍 1\n")
        ;; Both came after the viewer's last review.
        (expect text :to-match "  ├ ✓ @bob-example approved · 1 day ago · 2 comments on code · new\n  ┃   Looks good to me.")
        (expect text :to-match "  ├ ✗ @carol-example requested changes · 1 day ago · 1 comment on code · new")))

    (it "shows events in words"
      (let ((text (test-sections--text 'approve-timeline-section)))
        (expect text :to-match "changed the title from “Parser rewrite” to “Rewrite the parser and engine scheduler”")
        (expect text :to-match "asked @acme-example/core for a review")
        (expect text :to-match "mentioned this in #12 The parser is slow")
        (expect text :not :to-match "acme-example/rocket#12")
        (expect text :to-match "force-pushed the branch from e99c61a to 6fa7df8")))

    (it "names the repository of a mention only when it is another one"
      (let ((approve-render-now approve-test-now)
            (approve-use-nerd-icons nil))
        (expect (substring-no-properties
                 (approve-timeline--event-text
                  '((__typename . "CrossReferencedEvent")
                    (actor (login . "carol-example"))
                    (createdAt . "2026-10-04T10:00:00Z")
                    (isCrossRepository . t)
                    (source (__typename . "Issue") (number . 7) (title . "Slow on ARM")
                            (url . "https://github.com/other-example/tool/issues/7")
                            (repository (nameWithOwner . "other-example/tool"))))))
                :to-match "mentioned this in other-example/tool#7 Slow on ARM")))

    (it "says who added it to the merge queue, and why it was taken out (D65)"
      (let ((approve-render-now approve-test-now)
            (approve-use-nerd-icons nil)
            (event (lambda (type &rest fields)
                     `((__typename . ,type) (id . "E_1")
                       (actor (__typename . "Bot") (login . "github-merge-queue"))
                       (createdAt . "2026-10-04T10:00:00Z") ,@fields))))
        (expect (substring-no-properties
                 (approve-timeline--event-text
                  (funcall event "AddedToMergeQueueEvent")))
                :to-match "\\`⧗ @github-merge-queue added this to the merge queue · ")
        (let ((text (approve-timeline--event-text
                     (funcall event "RemovedFromMergeQueueEvent" '(reason . "failed_checks")))))
          (expect (substring-no-properties text)
                  :to-match "removed this from the merge queue due to failed status checks · ")
          (expect (get-text-property (string-search "failed" text) 'face text)
                  :to-equal 'approve-check-failure))
        (expect (mapcar (lambda (reason)
                          (substring-no-properties
                           (approve-timeline--queue-removal reason)))
                        '("manual" "stack_invalidated" "something_new" nil))
                :to-equal '("due to a manual request"
                            "because a pull request earlier in the stack was removed"
                            "due to something new" "due to an unknown reason"))))

    (it "leaves out the merge queue's removal of a pull request it merged, as GitHub does"
      (let ((removed (lambda (reason)
                       `((__typename . "RemovedFromMergeQueueEvent") (reason . ,reason)))))
        (expect (approve-timeline--shown-p (funcall removed "merged")) :to-be nil)
        (expect (approve-timeline--shown-p (funcall removed "failed_checks")) :to-be-truthy)
        (expect (approve-timeline--shown-p '((__typename . "AddedToMergeQueueEvent")))
                :to-be-truthy)
        (expect (approve-timeline--shown-p '((__typename . "PullRequestReview")
                                             (state . "PENDING")))
                :to-be nil)))

    (it "draws the timeline's line left of comment bodies, left out on copy"
      (with-current-buffer test-sections--buffer
        (goto-char (point-min))
        (search-forward "Thanks! I'll take a look")
        (goto-char (match-beginning 0))
        (expect (buffer-substring-no-properties (line-beginning-position) (point))
                :to-equal "  │   ")
        (expect (filter-buffer-substring (line-beginning-position) (line-end-position))
                :to-equal "Thanks! I'll take a look today.")))

    (it "keeps empty lines free of trailing spaces"
      (with-current-buffer test-sections--buffer
        (goto-char (point-min))
        (expect (re-search-forward "^[ \t]+$" nil t) :to-be nil)))))

(describe "Indentation in the medium PR"
  (it "is text, never a line-prefix, which a collapsed body lends the next heading"
    (approve-test-with-fixture "medium"
      (let ((buffer (approve-test-open-pr "medium")))
        (unwind-protect
            (with-current-buffer buffer
              (magit-section-show-level-4-all)
              (expect (text-property-not-all (point-min) (point-max) 'line-prefix nil)
                      :to-be nil)
              ;; Each section starts at the start of its line, indentation
              ;; included, so hiding a body never hides part of a line.
              (magit-map-sections
               (lambda (section)
                 (save-excursion
                   (goto-char (oref section start))
                   (expect (bolp) :to-be t)
                   (when (oref section content)
                     (goto-char (oref section content))
                     (expect (bolp) :to-be t))))))
          (kill-buffer buffer))))))

(defun test-sections--check (name status conclusion &rest more)
  "Return a check run NAME with STATUS, CONCLUSION and MORE fields.
MORE alternates field names and values, as in `list'."
  (append `((__typename . "CheckRun") (id . ,(concat "CR_" name)) (name . ,name)
            (status . ,status) (conclusion . ,conclusion))
          (cl-loop for (key value) on more by #'cddr collect (cons key value))))

(describe "The checks (F16)"
  (describe "each"
    (it "went one of four ways: skipped and neutral runs are apart, as GitHub has them"
      (expect (mapcar #'approve-sections-check-kind
                      (list (test-sections--check "a" "COMPLETED" "SUCCESS")
                            (test-sections--check "b" "COMPLETED" "SKIPPED")
                            (test-sections--check "c" "COMPLETED" "NEUTRAL")
                            (test-sections--check "d" "COMPLETED" "CANCELLED")
                            (test-sections--check "e" "QUEUED" nil)
                            '((__typename . "StatusContext") (state . "EXPECTED"))))
              :to-equal '(success skipped skipped failure running running)))

    (it "says how long it ran, never less than a second"
      (expect (approve-sections-check-duration
               (test-sections--check "a" "COMPLETED" "SUCCESS"
                                     'startedAt "2026-10-01T10:00:00Z"
                                     'completedAt "2026-10-01T10:02:10Z"))
              :to-equal "2m 10s")
      ;; GitHub ends a skipped job before it starts; apps' checks take no time.
      (expect (approve-sections-check-duration
               (test-sections--check "b" "COMPLETED" "SKIPPED"
                                     'startedAt "2026-10-01T10:00:00Z"
                                     'completedAt "2026-10-01T09:59:59Z"))
              :to-be nil)
      (expect (approve-sections-check-duration
               (test-sections--check "c" "COMPLETED" "SUCCESS"
                                     'startedAt "2026-10-01T10:00:00Z"
                                     'completedAt "2026-10-01T10:00:00Z"))
              :to-be nil))

    (it "says its state in words where a time would say less"
      (expect (mapcar (lambda (check)
                        (substring-no-properties (approve-sections--check-when check)))
                      (list (test-sections--check "a" "IN_PROGRESS" nil)
                            (test-sections--check "b" "QUEUED" nil)
                            (test-sections--check "c" "COMPLETED" "SKIPPED")
                            (test-sections--check "d" "COMPLETED" "TIMED_OUT")
                            (test-sections--check "e" "COMPLETED" "FAILURE")
                            '((__typename . "StatusContext") (state . "PENDING"))))
              :to-equal '("running" "queued" "skipped" "timed out" "" "pending")))

    (it "keeps the end of its name when the name is too long"
      (let ((name "Test All / prebuild_apple_dependencies / Build Apple Slice (Debug, ios)"))
        (expect (approve-sections--shorten-check-name name 80) :to-equal name)
        (expect (approve-sections--shorten-check-name name 66)
                :to-equal "… / prebuild_apple_dependencies / Build Apple Slice (Debug, ios)")
        (expect (approve-sections--shorten-check-name name 50)
                :to-equal "… / Build Apple Slice (Debug, ios)")
        (expect (approve-sections--shorten-check-name name 20)
                :to-equal "…Slice (Debug, ios)"))))

  (it "come failing first, then running, passed and skipped; required first in each"
    (expect (mapcar (lambda (check) (alist-get 'name check))
                    (approve-sections-sort-checks
                     (list (test-sections--check "skipped" "COMPLETED" "SKIPPED")
                           (test-sections--check "passed" "COMPLETED" "SUCCESS")
                           (test-sections--check "required" "COMPLETED" "SUCCESS"
                                                 'isRequired t)
                           (test-sections--check "running" "IN_PROGRESS" nil)
                           (test-sections--check "failed" "COMPLETED" "FAILURE"))))
            :to-equal '("failed" "running" "required" "passed" "skipped")))

  (it "fold the passed and skipped ones beyond a few, and say which"
    (expect (substring-no-properties
             (approve-sections--more-checks
              (list (test-sections--check "a" "COMPLETED" "SUCCESS")
                    (test-sections--check "b" "COMPLETED" "SKIPPED"))))
            :to-equal "… 1 more passed, 1 skipped")
    (expect (substring-no-properties
             (approve-sections--more-checks
              (list (test-sections--check "b" "COMPLETED" "NEUTRAL"))))
            :to-equal "… 1 more skipped"))

  (describe "of the small PR"
    (it "count the skipped and neutral ones apart, and list them last, in grey"
      (let ((approve-use-nerd-icons nil))
        (approve-icon-clear-cache)
        (approve-test-with-fixture "small"
          (let ((buffer (approve-test-open-pr "small")))
            (unwind-protect
                (with-current-buffer buffer
                  (expect (substring-no-properties (approve-sections--status))
                          :to-match "✓ 2 of 2 checks passed\\'")
                  (magit-section-show (approve-test-find-section 'approve-checks-section))
                  (approve-pr--run-lazy-loaders)
                  (approve-test-wait-for (lambda () (approve-pr-loaded-p 'checks)))
                  (approve-pr-redraw)
                  (let ((lines (split-string (approve-test-section-text
                                              (approve-test-find-section
                                               'approve-checks-section))
                                             "\n" t)))
                    (expect (car lines)
                            :to-match "\\`Checks (4) .*✓ 2 passed · 2 skipped\\'")
                    (expect (cdr lines)
                            :to-equal
                            '("  ✓ Tests / test (3.12)  4m 00s   required  test (3.12): success"
                              "  ✓ Lint / lint          4m 00s             lint: success"
                              "  ⊘ Tests / deploy       skipped            deploy: skipped"
                              "  ⊘ Docs / docs          neutral            docs: neutral")))
                  (goto-char (point-min))
                  (search-forward "Tests / deploy       skipped")
                  (expect (get-text-property (1- (point)) 'face) :to-be 'approve-check-skipped)
                  (expect (get-text-property (+ (line-beginning-position) 2) 'face)
                          :to-be 'approve-check-skipped)
                  (expect (plist-get (approve-context-at-point) :url)
                          :to-match "/actions/runs/.*/job/"))
              (kill-buffer buffer)
              (approve-icon-clear-cache))))))))

(defmacro test-sections--with-checks (name &rest body)
  "Run BODY in the PR buffer of fixture NAME with its checks loaded.
The Checks section is expanded and icons are plain text."
  (declare (indent 1) (debug t))
  `(let ((approve-use-nerd-icons nil))
     (approve-icon-clear-cache)
     (approve-test-with-fixture ,name
       (let ((buffer (approve-test-open-pr ,name)))
         (unwind-protect
             (with-current-buffer buffer
               (magit-section-show (approve-test-find-section 'approve-checks-section))
               (approve-pr--run-lazy-loaders)
               (approve-test-wait-for (lambda () (approve-pr-loaded-p 'checks)))
               (approve-pr-redraw)
               ,@body)
           (kill-buffer buffer)
           (approve-icon-clear-cache))))))

(defun test-sections--checks-lines ()
  "Return the lines of the Checks section, its heading first."
  (split-string (approve-test-section-text (approve-test-find-section
                                            'approve-checks-section))
                "\n" t))

(defun test-sections--status (context state)
  "Return a commit status CONTEXT in STATE."
  `((__typename . "StatusContext") (id . ,(concat "SC_" context)) (context . ,context)
    (state . ,state)))

(describe "The checks in one list"
  (it "lose the \"… N more\" line once it is expanded"
    (let ((approve-checks-passed-shown 1))
      (test-sections--with-checks "small"
        (expect (cdr (test-sections--checks-lines))
                :to-equal
                '("  ✓ Tests / test (3.12)  4m 00s   required  test (3.12): success"
                  "  … 1 more passed, 2 skipped"))
        (goto-char (oref (approve-test-find-section 'approve-checks-more-section) start))
        (approve-section-toggle)
        ;; They show at once, and the line goes as the buffer redraws.
        (expect (length (test-sections--checks-lines)) :to-equal 6)
        (expect approve-pr--redraw-timer :to-be-truthy)
        (approve-pr-redraw)
        (expect (cdr (test-sections--checks-lines))
                :to-equal
                '("  ✓ Tests / test (3.12)  4m 00s   required  test (3.12): success"
                  "  ✓ Lint / lint          4m 00s             lint: success"
                  "  ⊘ Tests / deploy       skipped            deploy: skipped"
                  "  ⊘ Docs / docs          neutral            docs: neutral"))
        ;; Point is on the first check that was folded.
        (expect (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                :to-match "Lint / lint")
        ;; A check folds the checks, the line that was "…" too.
        (approve-section-toggle)
        (expect (oref (approve-test-find-section 'approve-checks-section) hidden) :to-be t)
        (approve-section-toggle)
        (approve-pr-redraw)
        (expect (length (test-sections--checks-lines)) :to-equal 5)))))

(describe "The checks in groups"
  (it "are grouped by workflow, app or state; a status by its context"
    (let ((run (test-sections--check "lint" "COMPLETED" "SUCCESS"
                                     'checkSuite '((app (name . "GitHub Actions"))
                                                   (workflowRun (workflow (name . "CI"))))))
          (app-run (test-sections--check "patch" "COMPLETED" "FAILURE"
                                         'checkSuite '((app (name . "Codecov")))))
          (status (test-sections--status "ci/circleci: build" "PENDING"))
          (bare (test-sections--status "Vercel" "SUCCESS")))
      (expect (mapcar #'approve-sections-check-workflow (list run app-run status bare))
              :to-equal '("CI" "Codecov" "ci" nil))
      (expect (mapcar #'approve-sections-check-app (list run app-run status bare))
              :to-equal '("GitHub Actions" "Codecov" "ci" nil))
      (expect (mapcar #'approve-sections-check-outcome (list run app-run status bare))
              :to-equal '("Passed" "Failed" "Running" "Passed"))))

  (it "come as their first checks would, then by title, \"Other\" last"
    (let ((groups (approve-sections-group-checks
                   (list (test-sections--check "b-passed" "COMPLETED" "SUCCESS")
                         (test-sections--check "other" "COMPLETED" "SUCCESS")
                         (test-sections--check "a-passed" "COMPLETED" "SUCCESS")
                         (test-sections--check "c-running" "IN_PROGRESS" nil)
                         (test-sections--check "b-failed" "COMPLETED" "FAILURE"))
                   (lambda (check)
                     (let ((name (alist-get 'name check)))
                       (unless (equal name "other")
                         (upcase (substring name 0 1))))))))
      (expect (mapcar (lambda (group)
                        (cons (car group) (mapcar (lambda (check) (alist-get 'name check))
                                                  (cdr group))))
                      groups)
              :to-equal '(("B" "b-failed" "b-passed")
                          ("C" "c-running")
                          ("A" "a-passed")
                          (nil "other")))))

  (it "put a check under \"Other\" when the grouping signals, and log it once"
    (spy-on 'approve-log-condition)
    ;; Outside buttercup's `debug-on-error', as in a user's Emacs.
    (let ((failing (lambda (_check) (error "Oops")))
          (debug-on-error nil))
      (expect (approve-sections-group-checks
               (list (test-sections--check "a" "COMPLETED" "SUCCESS")
                     (test-sections--check "b" "COMPLETED" "SUCCESS"))
               failing)
              :to-equal (list (cons nil (list (test-sections--check "a" "COMPLETED" "SUCCESS")
                                              (test-sections--check "b" "COMPLETED" "SUCCESS")))))
      (expect 'approve-log-condition :to-have-been-called-times 1)))

  (it "name a check without its group's title"
    (let ((run (test-sections--check "lint" "COMPLETED" "SUCCESS"
                                     'checkSuite '((workflowRun (workflow (name . "CI")))))))
      (expect (approve-sections--check-name-in run "CI") :to-equal "lint")
      (expect (approve-sections--check-name-in run "GitHub Actions") :to-equal "CI / lint")
      (expect (approve-sections--check-name-in run nil) :to-equal "CI / lint")
      (expect (approve-sections--check-name-in
               (test-sections--status "codecov/patch" "SUCCESS") "codecov")
              :to-equal "patch")))

  (it "follow the repository's grouping, else the default one"
    (let ((approve-checks-group-by 'state)
          (approve-checks-group-by-repository '(("^ACME-example/rocket$" . workflow))))
      (test-sections--with-checks "medium"
        (expect (test-sections--checks-lines)
                :to-equal
                '("Checks (6)  ✗ 2 passed · 1 failed · 3 running"
                  "  CI (3)  ✗ 2 passed · 1 failed"
                  "    ✗ test                   4m 00s   required  test: failure"
                  "    ✓ build (ubuntu-latest)  4m 00s   required  build (ubuntu-latest): success"
                  "    ✓ build (macos-latest)   4m 00s             build (macos-latest): success"
                  "  coverage (1)  ◐ 1 running"
                  "    ◐ patch                  pending            Waiting for the coverage report"
                  "  E2E (1)  ◐ 1 running"
                  "    ◐ e2e                    queued"
                  "  Lint (1)  ◐ 1 running"
                  "    ◐ lint                   running"))
        (expect (approve-test-find-section 'approve-checks-group-section '("CI" . t))
                :to-be-truthy)
        (setq-local approve-checks-group-by-repository nil)
        (approve-pr-redraw)
        (expect (mapcar (lambda (section) (oref section value))
                        (oref (approve-test-find-section 'approve-checks-section) children))
                :to-equal '(("Failed" . t) ("Running" . t) ("Passed"))))))

  (it "start expanded when a check failed or runs, collapsed otherwise"
    (let ((approve-checks-group-by 'state))
      (test-sections--with-checks "medium"
        (expect (mapcar (lambda (section) (oref section hidden))
                        (oref (approve-test-find-section 'approve-checks-section) children))
                :to-equal '(nil nil t))
        ;; A check folds its group.
        (goto-char (point-min))
        (search-forward "Lint / lint")
        (approve-section-toggle)
        (expect (oref (approve-test-find-section 'approve-checks-group-section
                                                 '("Running" . t))
                      hidden)
                :to-be t)))))

(describe "approve-sections-insert-each"
  (it "inserts sections after their siblings, with markers, drawn bodies included"
    (with-temp-buffer
      (let ((inhibit-read-only t))
        (magit-insert-section (approve-root-section)
          (magit-insert-section (first)
            (insert "first\n"))
          (approve-sections-insert-each
           '(1 2 3)
           (lambda (n)
             ;; The third starts folded; the others draw their body at once.
             (magit-insert-section (item n (= n 3))
               (magit-insert-heading (format "item %d\n" n))
               (approve-sections-lazy-body
                 (let ((start (point)))
                   (magit-insert-section (child n)
                     (insert (format "child %d\n" n)))
                   (approve-sections-insert-body start)))))))
        (let ((items (cdr (oref magit-root-section children))))
          (expect (mapcar (lambda (section) (oref section value))
                          (oref magit-root-section children))
                  :to-equal '(nil 1 2 3))
          (dolist (section items)
            (expect (markerp (oref section start)) :to-be t)
            (expect (markerp (oref section content)) :to-be t)
            (expect (markerp (oref section end)) :to-be t)
            (expect (magit-section-at (oref section start)) :to-be section))
          (expect (buffer-string)
                  :to-equal "first\nitem 1\n  child 1\nitem 2\n  child 2\nitem 3\n")
          (magit-section-show (nth 2 items))
          (magit-section-hide (nth 0 items))
          (expect (buffer-string)
                  :to-equal "first\nitem 1\n  child 1\nitem 2\n  child 2\nitem 3\n  child 3\n")
          (expect (magit-section-at (oref (nth 2 items) start)) :to-be (nth 2 items))
          (expect (oref (car (oref (nth 2 items) children)) value) :to-be 3))))))

;;; test-approve-sections.el ends here
