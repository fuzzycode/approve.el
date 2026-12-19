;;; approve-text.el --- The pull request as text -*- lexical-binding: t; -*-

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

;; The pull request as markdown, for a paste into a chat or an agent,
;; and for the prompts of an AI (decisions D68, D69).  Each function
;; returns a part of it, from the store, or nil when the pull request
;; has nothing for it:
;;
;;   `approve-text-title'           the title
;;   `approve-text-header'          the title, then the pull request,
;;                                  its author, branches, size and link
;;   `approve-text-description'     the description, as it was written
;;   `approve-text-diff'            the files of the diff, in git's format
;;   `approve-text-file'            one file's diff
;;   `approve-text-hunk'            one hunk, as a patch
;;   `approve-text-lines'           the lines of a range, a region's
;;   `approve-text-thread'          a thread: its lines and comments
;;   `approve-text-open-threads'    the unresolved threads
;;   `approve-text-pending-review'  the viewer's pending comments
;;   `approve-text-commits'         the commits
;;   `approve-text-failing-checks'  the checks that failed
;;
;; `approve-text-pull-request' joins the parts `approve-text-parts'
;; names, each under a heading.  The diff and the threads are those of
;; the files the diff shows, in its order: with filters on, those that
;; pass (decisions D54, D58).  Code is in fenced blocks longer than
;; any fence inside them (`approve-text-fence'); comments are quoted.
;; Nothing is fetched: what isn't loaded, the text says is missing.
;;
;; Layer rules: this is the renderer layer.  It reads the store and
;; the session through selectors and returns strings without
;; properties; it never changes them, inserts text or calls the
;; network.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'approve-model)
(require 'approve-session)
(require 'approve-pr)
(require 'approve-render)
(require 'approve-sections)
(require 'approve-diff)

(defcustom approve-text-parts '(header description diff open-threads)
  "The parts of the pull request as text, in order.
`approve-text-pull-request' joins them, each but the header under a
heading of its own, and leaves out a part the pull request has
nothing for, such as its unresolved threads when there are none.
Each is one of:
  `header'          the title, then the pull request, its author,
                    branches, size and link
  `description'     the description, as it was written
  `diff'            the files the diff shows, in its order, in
                    git's format
  `open-threads'    the unresolved threads on those files
  `pending-review'  your pending review's comments
  `commits'         the commits, by their first lines
  `failing-checks'  the checks that failed
or a function of no arguments, run in the pull request's buffer,
that returns markdown (its own heading included) or nil.  To add
the commits after the description:

  (setq approve-text-parts
        \\='(header description commits diff open-threads))"
  :type '(repeat (choice (const :tag "Title, pull request, author, link" header)
                         (const :tag "Description" description)
                         (const :tag "Diff" diff)
                         (const :tag "Unresolved threads" open-threads)
                         (const :tag "Your pending review" pending-review)
                         (const :tag "Commits" commits)
                         (const :tag "Failing checks" failing-checks)
                         (function :tag "Function")))
  :group 'approve)

;;; Blocks

(defun approve-text--plain (string)
  "Return STRING without properties, its lines ending in newlines alone.
GitHub keeps the CRLF line ends a browser wrote in comments."
  (and string (string-replace "\r\n" "\n" (substring-no-properties string))))

(defun approve-text--join (blocks)
  "Return BLOCKS, strings that end in a newline, with blank lines between.
Nil and empty blocks are left out; nil when none is left."
  (when-let* ((blocks (seq-remove (lambda (block) (or (null block) (string-empty-p block)))
                                  blocks)))
    (string-join blocks "\n")))

(defun approve-text--paragraph (text)
  "Return TEXT without blank lines around it, ending in a newline, or nil."
  (when-let* ((text (approve-text--plain text))
              (text (string-trim text "\n*" "[ \t\n]*"))
              ((not (string-blank-p text))))
    (concat text "\n")))

(defun approve-text-fence (text &optional info)
  "Return TEXT as a fenced code block, with INFO after the opening fence.
INFO is the language, such as \"diff\".  The fence has a backtick
more than the longest run of them that starts a line of TEXT, and
three at least, so no line of TEXT closes the block.

Example: (approve-text-fence \"+a\" \"diff\") => \"```diff\\n+a\\n```\\n\""
  (let ((longest 2) (start 0))
    (while (string-match "^ \\{0,3\\}\\(`\\{3,\\}\\)" text start)
      (setq longest (max longest (length (match-string 1 text)))
            start (match-end 0)))
    (let ((fence (make-string (1+ longest) ?`)))
      (concat fence (or info "") "\n" text
              (if (or (string-empty-p text) (string-suffix-p "\n" text)) "" "\n")
              fence "\n"))))

(defun approve-text-quote (text)
  "Return TEXT, markdown, as a block quote: each of its lines after \"> \"."
  (concat (mapconcat (lambda (line) (if (string-blank-p line) ">" (concat "> " line)))
                     (split-string (string-trim (approve-text--plain text) "\n*" "[ \t\n]*")
                                   "\n")
                     "\n")
          "\n"))

(defun approve-text--place (path &optional start end)
  "Return PATH, and the lines from START to END: \"a.el:40\", \"a.el:40-42\".
That is how `approve-copy' writes them.  Without END, PATH alone."
  (cond ((null end) path)
        ((or (null start) (eql start end)) (format "%s:%s" path end))
        (t (format "%s:%s-%s" path start end))))

(defun approve-text--count (count noun)
  "Return COUNT NOUN, the noun in the plural unless COUNT is 1: \"3 files\"."
  (format "%d %s%s" count noun (if (= count 1) "" "s")))

;;; The diff

(defun approve-text--diff-line (line)
  "Return LINE, (KIND OLD NEW TEXT), as a line of a unified diff."
  (pcase-let ((`(,kind ,_old ,_new ,text) line))
    (concat (pcase kind ('add "+") ('del "-") ('ctx " ") (_ "")) text "\n")))

(defun approve-text--old-path (file entry)
  "Return the path FILE had before, from its REST ENTRY, else its path."
  (or (alist-get 'previous_filename entry) (alist-get 'path file)))

(defun approve-text--git-header (file entry &optional hunks)
  "Return the header git writes before the diff of FILE.
FILE is an alist of `approve-pr-files', ENTRY its REST entry or nil.
It is the diff --git line, a rename or copy, and with HUNKS, the
---  and +++ lines git writes before hunks."
  (let* ((path (alist-get 'path file))
         (type (alist-get 'changeType file))
         (old (approve-text--old-path file entry)))
    (concat (format "diff --git a/%s b/%s\n" old path)
            (unless (equal old path)
              (let ((verb (if (equal type "COPIED") "copy" "rename")))
                (format "%s from %s\n%s to %s\n" verb old verb path)))
            (when hunks
              (format "--- %s\n+++ %s\n"
                      (if (equal type "ADDED") "/dev/null" (concat "a/" old))
                      (if (equal type "DELETED") "/dev/null" (concat "b/" path)))))))

(defun approve-text--file-diff (file)
  "Return the diff of FILE in git's format, or why the store has none.
FILE is an alist of `approve-pr-files'.  The value is (DIFF . WHY):
DIFF the text, or nil and WHY a few words, such as \"not loaded\"."
  (let* ((path (alist-get 'path file))
         (type (alist-get 'changeType file))
         (entry (approve-diff-file-entry path))
         (patch (alist-get 'patch entry)))
    (cond
     ((and patch (not (string-empty-p patch)))
      (cons (concat (approve-text--git-header file entry t)
                    (string-trim-right patch "\n+")
                    "\n")
            nil))
     ((approve-diff-binary-p file entry)
      (cons (concat (approve-text--git-header file entry)
                    (format "Binary files %s and %s differ\n"
                            (if (equal type "ADDED")
                                "/dev/null"
                              (concat "a/" (approve-text--old-path file entry)))
                            (if (equal type "DELETED") "/dev/null" (concat "b/" path))))
            nil))
     ((and (zerop (+ (alist-get 'additions file) (alist-get 'deletions file)))
           (or entry (member type '("RENAMED" "COPIED"))))
      (cons (approve-text--git-header file entry) nil))
     (entry (cons nil "too large for GitHub to send"))
     (t (cons nil "not loaded")))))

(defun approve-text--filter-words ()
  "Return the diff's filters that are on, in words, or nil.
Such as \"path ~ _test and owned by @alice\"."
  (when-let* ((filters (approve-session-get :filters)))
    (mapconcat #'approve-sections-filter-name filters
               (if (eq (approve-session-get :filter-combine) 'or) " or " " and "))))

(defun approve-text-diff (&optional files)
  "Return the diff of FILES as markdown: git's format, in a fenced block.
FILES are alists of `approve-pr-files', by default those the diff
shows, in its order (`approve-sections-diff-files').  With a filter
on, a line before the diff says how many of all they are, and
which filter.  The files the store holds no diff of are named after
the block, each with why.  Nil when there are no FILES and no filter."
  (let* ((filters (and (null files) (approve-text--filter-words)))
         (files (or files (approve-sections-diff-files)))
         (diffs nil) (missing nil))
    (dolist (file files)
      (pcase-let ((`(,diff . ,why) (approve-text--file-diff file)))
        (if diff
            (push diff diffs)
          (push (format "`%s` (%s)" (alist-get 'path file) why) missing))))
    (when (or files filters)
      (approve-text--join
       (list (and filters
                  (format "%d of the %s pass the filter %s.\n" (length files)
                          (approve-text--count (or (approve-pr-field 'changedFiles)
                                                   (length (approve-pr-files)))
                                               "changed file")
                          filters))
             (and diffs (approve-text-fence (apply #'concat (nreverse diffs)) "diff"))
             (and missing (concat "No diff here of " (string-join (nreverse missing) ", ")
                                  ".\n")))))))

(defun approve-text-file (path)
  "Return the diff of the changed file PATH as markdown, or nil.
It is `approve-text-diff' of that file alone."
  (when-let* ((file (approve-pr-file path)))
    (approve-text-diff (list file))))

(defun approve-text-hunk (path header)
  "Return the hunk of PATH whose header is HEADER, as a fenced patch, or nil.
HEADER is its @@ line, as in the value of its section.  The patch
has the file's header, so git applies it as it is."
  (when-let* ((file (approve-pr-file path))
              (entry (approve-diff-file-entry path))
              (hunk (seq-find (lambda (hunk) (equal (approve-diff-hunk-header hunk) header))
                              (approve-diff-parse (alist-get 'patch entry)))))
    (approve-text-fence (concat (approve-text--git-header file entry t)
                                header "\n"
                                (mapconcat #'approve-text--diff-line
                                           (approve-diff-hunk-lines hunk) ""))
                        "diff")))

(defun approve-text-lines (range)
  "Return the diff lines of RANGE as markdown, after their place, or nil.
RANGE is a plist with :path, :side and :line, and :start-side and
:start-line for more than one line, as the context of a region has
it (`approve-context-at-point', kind `lines').  The place is written
\"path:40-42\", and the lines are a fenced diff; a range over more
than one hunk has each later hunk's header before its lines.  Nil
when the store has no such lines."
  (when-let* ((hunks (approve-diff-range-hunks range)))
    (concat (approve-text--place (plist-get range :path)
                                 (or (plist-get range :start-line) (plist-get range :line))
                                 (plist-get range :line))
            "\n\n"
            (approve-text-fence
             (mapconcat (lambda (group)
                          (concat (unless (eq group (car hunks))
                                    (concat (approve-diff-hunk-header (car group)) "\n"))
                                  (mapconcat #'approve-text--diff-line (cdr group) "")))
                        hunks "")
             "diff"))))

;;; Threads

(defun approve-text--comment (comment)
  "Return the review or conversation COMMENT: who wrote it, its text quoted."
  (let-alist comment
    (concat "@" (or .author.login "ghost")
            (and (equal .state "PENDING") " (pending)")
            (if .isMinimized
                (format " (hidden%s)\n"
                        (if .minimizedReason (concat ": " (downcase .minimizedReason)) ""))
              (concat ":\n" (approve-text-quote (or .body "")))))))

(defun approve-text--thread (thread)
  "Return THREAD, a resolved PullRequestReviewThread, as markdown.
See `approve-text-thread'."
  (let-alist thread
    (let* ((file-p (equal .subjectType "FILE"))
           (notes (delq nil (list (and file-p "the file")
                                  (and .isOutdated "outdated")
                                  (and .isResolved "resolved"))))
           (lines (and (not file-p) .line
                       (approve-diff-range-lines
                        (list :path .path :side .diffSide :line .line
                              :start-side .startDiffSide :start-line .startLine))))
           (comments (approve-model-nodes .comments))
           (more (- (or (approve-model-total-count .comments) (length comments))
                    (length comments))))
      (approve-text--join
       (append
        (list (concat "### "
                      (approve-text--place .path
                                           (and (not file-p) (or .startLine .originalStartLine))
                                           (and (not file-p) (or .line .originalLine)))
                      (and notes (format " (%s)" (string-join notes ", ")))
                      "\n")
              (and lines (approve-text-fence (mapconcat #'approve-text--diff-line lines "")
                                             "diff")))
        (mapcar #'approve-text--comment comments)
        (list (and (> more 0)
                   (format "%s more on GitHub.\n" (approve-text--count more "comment")))))))))

(defun approve-text-thread (id)
  "Return the review thread ID as markdown, or nil when the store hasn't it.
A heading with its place (\"### a.el:40-42\", and whether it is on
the file, outdated or resolved), the lines it is on, as a fenced
diff, then each comment: who wrote it, its text quoted."
  (when (approve-model-has-entity-p "PullRequestReviewThread" id)
    (approve-text--thread (approve-model-get "PullRequestReviewThread" id))))

(defun approve-text-open-threads (&optional files)
  "Return the unresolved threads on FILES as markdown, or nil for none.
FILES are as for `approve-text-diff', by default those the diff
shows, in its order.  Each file's threads are in the order the diff
draws them (`approve-diff-threads-in-order'), each as
`approve-text-thread' writes it."
  (let ((by-path (make-hash-table :test #'equal)))
    (dolist (thread (approve-pr-list-fields 'reviewThreads '(id path isResolved)))
      (let-alist thread
        (unless .isResolved
          (push (approve-model-get "PullRequestReviewThread" .id)
                (gethash .path by-path)))))
    (unless (zerop (hash-table-count by-path))
      (approve-text--join
       (mapcan (lambda (file)
                 (let ((path (alist-get 'path file)))
                   (when-let* ((threads (gethash path by-path)))
                     (mapcar #'approve-text--thread
                             (approve-diff-threads-in-order path (nreverse threads))))))
               (or files (approve-sections-diff-files)))))))

;;; The rest of the pull request

(defun approve-text-title ()
  "Return the title of the pull request, or nil before it is loaded."
  (approve-text--plain (approve-pr-field 'title)))

(defun approve-text--state ()
  "Return the state of the pull request in a word, or nil when it is open."
  (let-alist (approve-pr-fields '(isDraft merged closed))
    (cond (.merged "merged") (.closed "closed") (.isDraft "draft"))))

(defun approve-text-header ()
  "Return the head of the pull request as markdown, or nil before it is loaded.
The title as a heading, then a list: the pull request and its
state, its author, its branches, its size and its link."
  (when (approve-model-root-ref)
    (let-alist (approve-pr-fields '(title number url author baseRefName headRefName
                                          isCrossRepository headRepositoryOwner
                                          baseRepository additions deletions
                                          changedFiles))
      (let ((state (approve-text--state)))
        (concat "# " (approve-text--plain .title) "\n\n"
                (format "- Pull request: %s#%s%s\n"
                        (or .baseRepository.nameWithOwner
                            (format "%s/%s" (approve-model-meta :owner) (approve-model-meta :repo)))
                        .number (if state (format " (%s)" state) ""))
                (format "- Author: @%s\n" (or .author.login "ghost"))
                (format "- Branches: %s%s into %s\n"
                        (if (and .isCrossRepository .headRepositoryOwner.login)
                            (concat .headRepositoryOwner.login ":")
                          "")
                        .headRefName .baseRefName)
                (format "- Changes: %s, +%s -%s\n"
                        (approve-text--count (or .changedFiles 0) "file")
                        (or .additions 0) (or .deletions 0))
                (format "- Link: %s\n" .url))))))

(defun approve-text-description ()
  "Return the description of the pull request, its markdown, or nil for none."
  (approve-text--paragraph (approve-pr-field 'body)))

(defun approve-text-pending-review ()
  "Return the viewer's pending review as markdown, or nil when there is none.
How many comments it has, then each: a heading with its place, a
reply's said to be one, and its text quoted."
  (when-let* ((review (approve-pr-pending-review))
              (comments (approve-model-nodes (alist-get 'comments review))))
    (approve-text--join
     (cons (format "%s, not submitted yet.\n" (approve-text--count (length comments) "comment"))
           (mapcar (lambda (comment)
                     (let-alist comment
                       (let ((file-p (equal .subjectType "FILE")))
                         (concat "### " (if .replyTo "Reply on " "")
                                 (approve-text--place .path
                                                      (and (not file-p)
                                                           (or .startLine .originalStartLine))
                                                      (and (not file-p) (or .line .originalLine)))
                                 "\n\n" (approve-text-quote (or .body ""))))))
                   comments)))))

(defun approve-text-commits ()
  "Return the commits as a markdown list, oldest first, or nil for none.
Each is its short sha, its first line and its author.  While they
load, the text says they aren't loaded."
  (if-let* ((commits (mapcar (lambda (node) (alist-get 'commit node))
                             (approve-model-nodes (approve-pr-field 'commits)))))
      (mapconcat (lambda (commit)
                   (let-alist commit
                     (format "- %s %s (%s)\n" .abbreviatedOid (or .messageHeadline "")
                             (substring-no-properties
                              (approve-render-git-actor .author)))))
                 commits "")
    (when (or (approve-pr-loading-p 'commits) (approve-pr-error 'commits))
      "Not loaded.\n")))

(defun approve-text--check-url (check)
  "Return the link of CHECK: its details, else its page, or nil."
  (let-alist check (or .detailsUrl .targetUrl .url)))

(defun approve-text-failing-checks ()
  "Return the checks that failed as a markdown list, or nil when none did.
Each is its name, how it ended and its link.  The checks load when
the Checks section is first expanded; before, the text says how
many failed, from the counts the pull request comes with."
  (let* ((contexts (approve-model-nodes
                    (let-alist (approve-pr-field 'statusCheckRollup) .contexts)))
         (failed (seq-filter (lambda (check)
                               (eq (approve-sections-check-kind check) 'failure))
                             contexts))
         (count (nth 1 (approve-sections-check-counts))))
    (cond
     (failed
      (mapconcat (lambda (check)
                   (concat "- " (approve-sections-check-name check)
                           ": " (approve-sections-check-state check)
                           (if-let* ((url (approve-text--check-url check)))
                               (format " (%s)" url)
                             "")
                           "\n"))
                 failed ""))
     ((and (null contexts) count (> count 0))
      (format "%s failed; %s when the Checks section is expanded.\n"
              (approve-text--count count "check")
              (if (= count 1) "its name loads" "their names load"))))))

;;; The pull request

(defconst approve-text--parts
  '((description "Description" approve-text-description)
    (diff "Diff" approve-text-diff)
    (open-threads "Unresolved threads" approve-text-open-threads)
    (pending-review "Your pending review" approve-text-pending-review)
    (commits "Commits" approve-text-commits)
    (failing-checks "Failing checks" approve-text-failing-checks))
  "The parts of `approve-text-parts' under a heading: (PART HEADING FUNCTION).")

(defun approve-text--part (part)
  "Return PART of `approve-text-parts' as markdown, or nil."
  (if-let* ((entry (assq part approve-text--parts)))
      (when-let* ((text (funcall (nth 2 entry))))
        (concat "## " (nth 1 entry) "\n\n" text))
    (cond ((eq part 'header) (approve-text-header))
          ((functionp part) (approve-text--plain (funcall part))))))

(defun approve-text-pull-request ()
  "Return the pull request as markdown: the parts of `approve-text-parts'.
Nil before it is loaded."
  (when (approve-model-root-ref)
    (approve-text--join (mapcar #'approve-text--part approve-text-parts))))

(provide 'approve-text)

;;; approve-text.el ends here
