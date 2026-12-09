;;; approve-timeline.el --- The timeline of a pull request -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Björn Larsson

;; Author: Björn Larsson <develop@bjornlarsson.net>
;; URL: https://github.com/fuzzycode/approve.el

;; This file is not part of GNU Emacs.

;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:

;; The above copyright notice and this permission notice shall be included in
;; all copies or substantial portions of the Software.

;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.  IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;;; Commentary:

;; The Timeline section: the PR's timeline as GitHub's conversation
;; tab shows it (docs/ui.org, "Middle: checks, commits, timeline"):
;; conversation comments, reviews, pushes and events, on a line that
;; runs from "opened this" to the end.
;;
;; Each item is a section of its own: `approve-issue-comment-section',
;; `approve-review-section' or `approve-event-section', valued by the
;; node id of its (first) timeline item.  Runs of small things are
;; folded into one item: consecutive commits into "pushed N commits",
;; consecutive replies of one person into one "reviewed".  The event
;; types shown are `approve-timeline-event-types'; the merge queue's
;; say who added the pull request to it, and why it was taken out
;; (decision D65).  A comment or review
;; that someone else published after the viewer's last review is new:
;; its heading says "new", the line beside it is heavy, ┃, in
;; `approve-new', and the section's heading counts them (decision D44).
;;
;; Layer rules: this is the renderer layer.  It reads the store
;; through selectors and inserts text; it never changes the store or
;; calls the network.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'magit-section)
(require 'approve-model)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-html)
(require 'approve-render)
(require 'approve-thread)
(require 'approve-pr)
(require 'approve-sections)

(defcustom approve-timeline-event-types
  '("IssueComment" "PullRequestReview" "PullRequestCommit"
    "HeadRefForcePushedEvent" "BaseRefForcePushedEvent"
    "LabeledEvent" "UnlabeledEvent" "AssignedEvent" "UnassignedEvent"
    "RenamedTitleEvent" "MilestonedEvent" "DemilestonedEvent"
    "ReadyForReviewEvent" "ConvertToDraftEvent"
    "ReviewRequestedEvent" "ReviewRequestRemovedEvent" "ReviewDismissedEvent"
    "BaseRefChangedEvent" "HeadRefDeletedEvent" "HeadRefRestoredEvent"
    "MergedEvent" "ClosedEvent" "ReopenedEvent" "CrossReferencedEvent"
    "AddedToMergeQueueEvent" "RemovedFromMergeQueueEvent")
  "Timeline items the Timeline section shows, by GraphQL type name.
A pull request taken out of its merge queue because it merged never
shows: GitHub's timeline leaves it out, as the merge says it.
To hide label and assignment events:

  (setq approve-timeline-event-types
        (seq-difference approve-timeline-event-types
                        \\='(\"LabeledEvent\" \"UnlabeledEvent\"
                          \"AssignedEvent\" \"UnassignedEvent\")))"
  :type '(repeat string)
  :group 'approve)

(defclass approve-timeline-section (magit-section) ()
  "The timeline of the pull request.")
(defclass approve-issue-comment-section (magit-section) ()
  "A conversation comment; its value is the comment id.")
(defclass approve-review-section (magit-section) ()
  "A submitted review; its value is the review id.")
(defclass approve-event-section (magit-section) ()
  "Something that happened to the PR; its value is the event id.")

;;; Folding the timeline

(defun approve-timeline--reply-review-p (item)
  "Return non-nil if ITEM is a review with only code comments.
GitHub makes such a review for every reply to a thread."
  (let-alist item
    (and (equal .__typename "PullRequestReview")
         (equal .state "COMMENTED")
         (or (null .bodyHTML) (string-blank-p .bodyHTML)))))

(defun approve-timeline--same-run-p (run item)
  "Return non-nil if ITEM continues RUN, a list of folded items."
  (let ((last (car run)))
    (cond
     ((equal (alist-get '__typename item) "PullRequestCommit")
      (equal (alist-get '__typename last) "PullRequestCommit"))
     ((approve-timeline--reply-review-p item)
      (and (approve-timeline--reply-review-p last)
           (equal (let-alist item .author.login) (let-alist last .author.login))))
     ((member (alist-get '__typename item) '("LabeledEvent" "UnlabeledEvent"))
      (and (equal (alist-get '__typename item) (alist-get '__typename last))
           (equal (let-alist item .actor.login) (let-alist last .actor.login)))))))

(defun approve-timeline--shown-p (item)
  "Return non-nil if the Timeline section shows ITEM.
Its type must be one of `approve-timeline-event-types'.  Pending
reviews, which only the viewer sees, and the merge queue's removal of
a pull request it merged, which the merge says, are left out."
  (let-alist item
    (and (member .__typename approve-timeline-event-types)
         (not (equal .state "PENDING"))
         (not (and (equal .__typename "RemovedFromMergeQueueEvent")
                   (member .reason '("merged" "merge")))))))

(defun approve-timeline-items ()
  "Return the timeline as a list of runs, each a list of items in order.
Items are those `approve-timeline--shown-p' says are shown."
  (let ((runs nil))
    (dolist (item (approve-model-nodes (approve-pr-field 'timelineItems)))
      (when (approve-timeline--shown-p item)
        (if (and runs (approve-timeline--same-run-p (car runs) item))
            (push item (car runs))
          (push (list item) runs))))
    (nreverse (mapcar #'reverse runs))))

;;; Items

(defun approve-timeline--who (item)
  "Return who did ITEM: its author or actor."
  (approve-render-user (or (alist-get 'author item) (alist-get 'actor item))))

(defun approve-timeline--line (icon item &rest words)
  "Return the heading of ITEM: ICON, who, WORDS and when."
  (concat icon " " (approve-timeline--who item) " "
          (apply #'concat words)
          (approve-face " · " 'approve-dim)
          (approve-render-date (alist-get 'createdAt item))))

(defun approve-timeline--label (label)
  "Return LABEL as a coloured box."
  (let-alist label
    (approve-thing (approve-face (format " %s " .name) (approve-label-face .color))
                   (list :kind 'label :name .name :color .color
                         :description .description :url .url))))

(defun approve-timeline--commit (commit)
  "Return the abbreviated oid of COMMIT, as a thing."
  (let-alist commit
    (approve-thing (approve-face (or .abbreviatedOid "") 'approve-hash)
                   (list :kind 'commit :oid .oid :url .url))))

(defun approve-timeline--reviewer (reviewer)
  "Return REVIEWER, a user or a team, as text."
  (let-alist reviewer
    (if (member .__typename '("Team" "EnterpriseTeam"))
        (approve-thing (approve-face (concat "@" (or .combinedSlug .slug)) 'approve-user)
                       (list :kind 'team :slug (or .combinedSlug .slug) :url .url))
      (approve-render-user reviewer))))

(defun approve-timeline--review-verb (state)
  "Return the icon and verb of a review in STATE."
  (pcase state
    ("APPROVED" (cons (approve-icon 'approved 'approve-approved)
                      (approve-face "approved" 'approve-approved)))
    ("CHANGES_REQUESTED" (cons (approve-icon 'changes-requested 'approve-changes-requested)
                               (approve-face "requested changes"
                                             'approve-changes-requested)))
    ("DISMISSED" (cons (approve-icon 'dismissed 'approve-dim)
                       (approve-face "reviewed (dismissed)" 'approve-dim)))
    (_ (cons (approve-icon 'commented 'approve-commented) "reviewed"))))

(defconst approve-timeline--queue-removals
  '(("already_merged" "due to" "it being already merged")
    ("checks_timed_out" "due to" "no response for status checks")
    ("failed_checks" "due to" "failed status checks")
    ("ci_failure" "due to" "failed status checks")
    ("merge_conflict" "due to" "a conflict with the base branch")
    ("merged" "due to" "the pull request being merged")
    ("merge" "due to" "the pull request being merged")
    ("manual" "due to" "a manual request")
    ("git_tree_invalid" "due to" "an unknown Git error")
    ("queue_cleared" "due to" "the queue being cleared")
    ("queue_clear" "due to" "the queue being cleared")
    ("roll_back" "due to" "a roll back")
    ("invalid_merge_commit" "due to" "invalid changes in the merge commit")
    ("branch_protection_failure" "due to" "branch protection failures")
    ("stack_invalidated" "because" "a pull request earlier in the stack was removed")
    ("stack_parent_unmerged" "because"
     "a pull request earlier in the stack was unmerged and was not in the queue")
    ("stack_out_of_order" "because"
     "the pull requests in the stack were not ordered correctly in the queue"))
  "Why the merge queue removed a pull request, as GitHub's timeline says it.
Each is (REASON CONNECTOR WORDS): GitHub's `reason' of a
RemovedFromMergeQueueEvent, and how its timeline words it (decision
D65).")

(defun approve-timeline--queue-removal (reason)
  "Return why the merge queue removed the pull request, for REASON.
REASON is GitHub's, such as \"failed_checks\": \"due to failed status
checks\", the words red when checks or the merge failed.  A reason
GitHub doesn't word is said as it is; none is \"due to an unknown
reason\", as GitHub says it."
  (pcase-let ((`(,connector ,words) (cdr (assoc reason approve-timeline--queue-removals))))
    (cond (words
           (concat (approve-face (concat connector " ") 'approve-dim)
                   (if (member reason '("failed_checks" "ci_failure" "checks_timed_out"
                                        "merge_conflict" "invalid_merge_commit"
                                        "branch_protection_failure" "git_tree_invalid"))
                       (approve-face words 'approve-check-failure)
                     (approve-face words 'approve-dim))))
          ((and reason (not (string-empty-p reason)))
           (approve-face (concat "due to " (string-replace "_" " " reason)) 'approve-dim))
          (t (approve-face "due to an unknown reason" 'approve-dim)))))

(defun approve-timeline--event-text (item)
  "Return the heading of the event ITEM, or nil for an unknown one."
  (let-alist item
    (let ((dim (lambda (text) (approve-face text 'approve-dim))))
      (pcase .__typename
        ((or "HeadRefForcePushedEvent" "BaseRefForcePushedEvent")
         (approve-timeline--line
          (approve-icon 'push) item
          (funcall dim (if (equal .__typename "BaseRefForcePushedEvent")
                           "force-pushed the base branch from "
                         "force-pushed the branch from "))
          (approve-timeline--commit .beforeCommit) (funcall dim " to ")
          (approve-timeline--commit .afterCommit)))
        ("AssignedEvent"
         (approve-timeline--line (approve-icon 'person) item (funcall dim "assigned ")
                                     (approve-render-user .assignee)))
        ("UnassignedEvent"
         (approve-timeline--line (approve-icon 'person) item (funcall dim "unassigned ")
                                     (approve-render-user .assignee)))
        ("RenamedTitleEvent"
         (approve-timeline--line (approve-icon 'pending-comment) item
                                     (funcall dim "changed the title from ")
                                     (format "“%s”" .previousTitle) (funcall dim " to ")
                                     (format "“%s”" .currentTitle)))
        ("MilestonedEvent"
         (approve-timeline--line (approve-icon 'milestone) item
                                     (funcall dim "added this to ") .milestoneTitle))
        ("DemilestonedEvent"
         (approve-timeline--line (approve-icon 'milestone) item
                                     (funcall dim "removed this from ") .milestoneTitle))
        ("ReadyForReviewEvent"
         (approve-timeline--line (approve-icon 'open 'approve-state-open) item
                                     (funcall dim "marked this ready for review")))
        ("ConvertToDraftEvent"
         (approve-timeline--line (approve-icon 'draft 'approve-state-draft) item
                                     (funcall dim "marked this as a draft")))
        ("ReviewRequestedEvent"
         (approve-timeline--line (approve-icon 'requested) item
                                     (funcall dim "asked ")
                                     (approve-timeline--reviewer .requestedReviewer)
                                     (funcall dim " for a review")))
        ("ReviewRequestRemovedEvent"
         (approve-timeline--line (approve-icon 'requested) item
                                     (funcall dim "no longer asks ")
                                     (approve-timeline--reviewer .requestedReviewer)
                                     (funcall dim " for a review")))
        ("ReviewDismissedEvent"
         (approve-timeline--line (approve-icon 'dismissed) item
                                     (funcall dim "dismissed a review")
                                     (if (and .dismissalMessage
                                              (not (string-empty-p .dismissalMessage)))
                                         (concat (funcall dim ": ") .dismissalMessage)
                                       "")))
        ("BaseRefChangedEvent"
         (approve-timeline--line (approve-icon 'push) item
                                     (funcall dim "changed the base branch from ")
                                     (approve-face (or .previousRefName "") 'approve-branch)
                                     (funcall dim " to ")
                                     (approve-face (or .currentRefName "") 'approve-branch)))
        ("HeadRefDeletedEvent"
         (approve-timeline--line (approve-icon 'closed 'approve-dim) item
                                     (funcall dim "deleted the branch")))
        ("HeadRefRestoredEvent"
         (approve-timeline--line (approve-icon 'open) item
                                     (funcall dim "restored the branch")))
        ("MergedEvent"
         (approve-timeline--line (approve-icon 'merged 'approve-state-merged) item
                                     (approve-face "merged" 'approve-state-merged)
                                     (funcall dim " commit ")
                                     (approve-timeline--commit .mergeCommit)
                                     (funcall dim " into ")
                                     (approve-face (or .mergeRefName "") 'approve-branch)))
        ("ClosedEvent"
         (approve-timeline--line (approve-icon 'closed 'approve-state-closed) item
                                     (approve-face "closed this" 'approve-state-closed)))
        ("ReopenedEvent"
         (approve-timeline--line (approve-icon 'open 'approve-state-open) item
                                     (approve-face "reopened this" 'approve-state-open)))
        ("AddedToMergeQueueEvent"
         (approve-timeline--line (approve-icon 'queued 'approve-state-queued) item
                                 (funcall dim "added this to the merge queue")))
        ("RemovedFromMergeQueueEvent"
         (approve-timeline--line (approve-icon 'queued 'approve-dim) item
                                 (funcall dim "removed this from the merge queue ")
                                 (approve-timeline--queue-removal .reason)))
        ("CrossReferencedEvent"
         ;; Like GitHub: "#12" from this repository, "owner/repo#12" from another.
         (approve-timeline--line
          (approve-icon 'issue) item (funcall dim "mentioned this in ")
          (let ((other .isCrossRepository))
            (let-alist .source
              (concat (propertize (approve-face (format "%s#%s"
                                                        (if other
                                                            (or .repository.nameWithOwner "")
                                                          "")
                                                        .number)
                                                'approve-link)
                                  'approve-url .url
                                  'approve-thing (list :kind 'ref :number .number
                                                       :url .url :title .title))
                      " " (or .title ""))))))))))

(defun approve-timeline--gutter-body (start &optional new)
  "Draw the timeline's line left of the text inserted since START.
NEW if the entry is new since the viewer's last review: the line is
heavy there, ┃, in `approve-new'."
  (approve-render-prefix start (point)
                         (if new
                             (approve-face "┃   " 'approve-new)
                           (approve-face "│   " 'approve-thread-border))))

(defun approve-timeline--new-mark (item new)
  "Return \" · new\" for the entry of ITEM when NEW, else \"\"."
  (if new
      (concat (approve-face " · " 'approve-dim) (approve-render-new (alist-get 'id item)))
    ""))

(defun approve-timeline-new-p (run &optional since)
  "Return non-nil if RUN, an entry of the timeline, is new.
It is when one of its comments or reviews was published after the
viewer's last review, or after SINCE (`approve-pr-new-p')."
  (let ((since (or since (approve-pr-last-review-time))))
    (and since
         (seq-some (lambda (item)
                     (and (member (alist-get '__typename item)
                                  '("IssueComment" "PullRequestReview"))
                          (approve-pr-new-p item since)))
                   run))))

(defun approve-timeline--insert-run (run &optional since)
  "Insert RUN, a list of timeline items folded into one entry.
A comment or review published after SINCE, the viewer's last review,
is marked new (decision D44)."
  (let* ((item (car run))
         (type (alist-get '__typename item))
         (id (alist-get 'id item))
         (new (and since (approve-timeline-new-p run since)))
         (branch (approve-face "├ " 'approve-thread-border)))
    (cond
     ((equal type "IssueComment")
      (magit-insert-section (approve-issue-comment-section id)
        (magit-insert-heading
          (approve-render-justify
           (concat branch
                   (approve-timeline--line
                    (approve-icon 'commented) item
                    (approve-face "commented" 'approve-dim)
                    (if (alist-get 'lastEditedAt item)
                        (concat (approve-face " · " 'approve-dim) (approve-render-edited item))
                      ""))
                   (approve-timeline--new-mark item new))
           (approve-render-hints '(approve-reply "quote") '(approve-react "react"))))
        (let ((start (point)))
          (approve-thread-insert-comment-body item)
          (approve-timeline--gutter-body start new))))
     ((equal type "PullRequestReview")
      (let* ((verb (approve-timeline--review-verb (alist-get 'state item)))
             (comments (apply #'+ (mapcar (lambda (review)
                                            (or (let-alist review .commentCount.totalCount) 0))
                                          run))))
        (magit-insert-section (approve-review-section id)
          (magit-insert-heading
            (concat branch
                    (approve-timeline--line (car verb) item (cdr verb))
                    (if (> comments 0)
                        (approve-face (format " · %d comment%s on code" comments
                                              (if (= comments 1) "" "s"))
                                      'approve-dim)
                      "")
                    (approve-timeline--new-mark item new)))
          (unless (approve-timeline--reply-review-p item)
            (let ((start (point)))
              (approve-thread-insert-comment-body item)
              (approve-timeline--gutter-body start new))))))
     ((equal type "PullRequestCommit")
      (let ((commits (mapcar (lambda (node) (alist-get 'commit node)) run)))
        (magit-insert-section (approve-event-section id)
          (magit-insert-heading
            (concat branch
                    (approve-icon 'push) " "
                    (approve-render-git-actor (let-alist (car commits) .author))
                    (approve-face (format " pushed %d commit%s" (length commits)
                                          (if (cdr commits) "s" ""))
                                  'approve-dim)
                    (approve-face " · " 'approve-dim)
                    (approve-render-date (let-alist (car (last commits)) .committedDate))))
          (let ((start (point)))
            (dolist (commit commits)
              (insert "  " (approve-timeline--commit commit) "  "
                      (or (alist-get 'messageHeadline commit) "") "\n"))
            (approve-timeline--gutter-body start)))))
     ((member type '("LabeledEvent" "UnlabeledEvent"))
      (magit-insert-section (approve-event-section id)
        (insert branch
                (approve-timeline--line
                 (approve-icon 'label) item
                 (approve-face (if (equal type "LabeledEvent") "added " "removed ")
                               'approve-dim)
                 (mapconcat (lambda (event)
                              (approve-timeline--label (alist-get 'label event)))
                            run " "))
                "\n")))
     (t
      (when-let* ((text (approve-timeline--event-text item)))
        (magit-insert-section (approve-event-section id)
          (insert branch text "\n")))))))

(defun approve-insert-timeline-section ()
  "Insert the timeline: comments, reviews, pushes and events."
  (let* ((connection (approve-pr-field 'timelineItems))
         (runs (approve-timeline-items))
         (since (approve-pr-last-review-time))
         (new (and since (seq-count (lambda (run) (approve-timeline-new-p run since))
                                    runs)))
         (bar (approve-face "│" 'approve-thread-border)))
    (magit-insert-section (approve-timeline-section)
      (magit-insert-heading
        (approve-sections-heading
         "Timeline" (and connection (length runs))
         (and new (> new 0)
              (approve-face (format "%d new since your review" new) 'approve-new))))
      (let ((start (point)))
        (if (not connection)
            (insert (or (approve-sections-state 'timeline "the timeline") ""))
          (let-alist (approve-pr-fields '(author createdAt))
            (insert (approve-render-user .author)
                    (approve-face " opened this " 'approve-dim)
                    (approve-render-date .createdAt) "\n"))
          (dolist (run runs)
            (insert bar "\n")
            (approve-timeline--insert-run run since))
          (when (approve-model-truncated-p connection)
            (insert bar "\n" (approve-face "┆ more is loading…" 'approve-loading) "\n"))
          (insert bar "\n"
                  (approve-face "╰" 'approve-thread-border)
                  (if-let* ((hints (approve-render-hints
                                    '(approve-comment-on-pr "comment on this pull request"))))
                      (concat " " hints)
                    "")
                  "\n"))
        (approve-sections-insert-body start))
      (insert "\n"))))

(provide 'approve-timeline)

;;; approve-timeline.el ends here
