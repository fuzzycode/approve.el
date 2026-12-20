;;; approve-commands.el --- The commands that change a pull request -*- lexical-binding: t; -*-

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

;; The commands of a PR buffer that change the pull request on GitHub
;; (docs/ui.org, "Keys"), each a run of the action pipeline (F00):
;;
;;   u   `approve-toggle-viewed'       F04  the file at point, viewed or not;
;;                                          with a region, the files it
;;                                          touches, in one request (D62)
;;   U   `approve-mark-viewed-and-next'
;;                                     F04  the same, marking viewed only,
;;                                          then the next unviewed file (D67)
;;   c   `approve-comment'             F05  on the lines, region or file at
;;                                          point; elsewhere on the PR (F10)
;;   s   `approve-suggest'             F06  a suggested change of the lines
;;   r   `approve-reply'               F07  to the thread at point; on a
;;                                          conversation comment, quote it
;;   R   `approve-resolve'             F07  resolve or unresolve the thread
;;   e   `approve-edit'                F08  your comment or review body
;;   k   `approve-delete'              F08  your comment
;;   C   `approve-comment-on-pr'       F10  in the conversation, quoting
;;   +   `approve-react'               F11  to the comment, review or
;;                                          description at point
;;   H   `approve-hide'                hide the comment or review at
;;                                          point, or show it again
;;
;; S (submit) and X (discard) act on the pending review as a whole:
;; approve-review.el and approve-menus.el.  Evil's keys are in
;; approve-evil.el.  In a file view (approve-file.el), c, s, u and U
;; work on its lines that are in the diff, as in the diff, and r, R,
;; e, k and + on the threads of the line at point, asking which when
;; there are several (`approve-action-target').  A clone's buffer
;; (approve-feedback.el) has them all in its map.
;;
;; Each command starts with its preflight, `approve-commands--NAME-preflight':
;; what it acts on, or a `user-error' saying why it can't run here.
;; Its `approve-preflight' property names it, so the dispatch menu
;; dims the command where it can't run (`approve-action-why-not').
;; The commands of threads and comments reach it through
;; `approve-action-target', which tries the threads of the line where
;; they are drawn as overlays.
;;
;; Layer rules: this is the actions layer.  The commands read the
;; context at point and the store, and leave the rest to the pipeline
;; and the mutations, which keep the store true (decision D35).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'magit-section)
(require 'approve-log)
(require 'approve-model)
(require 'approve-context)
(require 'approve-diff)
(require 'approve-input)
(require 'approve-mutations)
(require 'approve-actions)
(require 'approve-review)
(require 'approve-pr)
(require 'approve-nav)
(require 'approve-file)
(require 'approve-render)
(require 'approve-manage)

;;; Helpers

(defun approve-commands-location (target)
  "Return where TARGET is, such as \"a.go:13–14\", \"a.go:7\" or \"a.go\".
A range from a removed line to an added one says which side each end
is on, as GitHub does: \"a.go:-13–+14\"."
  (let ((path (plist-get target :path))
        (line (plist-get target :line))
        (start (plist-get target :start-line))
        (side (plist-get target :side))
        (start-side (or (plist-get target :start-side) (plist-get target :side))))
    (cond ((null line) path)
          ((and start (not (equal start-side side)))
           (format "%s:%s%s–%s%s" path (if (equal start-side "LEFT") "-" "+") start
                   (if (equal side "LEFT") "-" "+") line))
          ((and start (not (eql start line)))
           (format "%s:%s–%s" path start line))
          (t (format "%s:%s" path line)))))

(defun approve-commands--author (typename id)
  "Return the login of the author of the entity TYPENAME ID, or \"ghost\"."
  (or (alist-get 'login (approve-model-get typename id 'author)) "ghost"))

(defun approve-commands--body (typename id)
  "Return the markdown body of TYPENAME ID, with Unix line ends."
  (replace-regexp-in-string "\r\n" "\n" (or (approve-model-get typename id 'body) "")))

(defun approve-commands--quote (text)
  "Return TEXT quoted as markdown, followed by an empty line."
  (concat (mapconcat (lambda (line) (if (string-empty-p line) ">" (concat "> " line)))
                     (split-string (string-trim-right text) "\n")
                     "\n")
          "\n\n"))

(defun approve-commands--region-text ()
  "Return the text of the region as copying gives it, or nil.
Copying leaves out decorations such as line numbers (decision D28).
The region is deactivated: the command has taken it (and evil leaves
its visual state)."
  (when (use-region-p)
    (prog1 (filter-buffer-substring (region-beginning) (region-end))
      (deactivate-mark))))

(defun approve-commands--comment-entity (context)
  "Return (TYPENAME . ID) of the comment or review CONTEXT is on, or nil."
  (pcase (plist-get context :kind)
    ('issue-comment (cons "IssueComment" (plist-get context :comment-id)))
    ('review-comment (cons "PullRequestReviewComment" (plist-get context :comment-id)))
    ('review (cons "PullRequestReview" (plist-get context :review-id)))))

(defun approve-commands--thread-of (comment-id)
  "Return the id of the thread holding the review comment COMMENT-ID, or nil."
  (let ((comment (approve-model-make-ref "PullRequestReviewComment" comment-id)))
    (approve-model-ref-id
     (seq-find (lambda (thread)
                 (member comment (approve-model-nodes (approve-model-raw-field thread 'comments))))
               (approve-model-nodes (approve-model-raw-field (approve-model-root-ref)
                                                             'reviewThreads))))))

(defun approve-commands--show-at (section)
  "Move point to SECTION in every window of the buffer, showing it."
  (let ((parent (oref section parent)))
    (while parent
      (when (oref parent hidden)
        (magit-section-show parent))
      (setq parent (oref parent parent))))
  (goto-char (oref section start))
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (set-window-point window (point))))

(defun approve-commands--goto-after-redraw (type value)
  "After the next redraw, move point to the section of TYPE with VALUE."
  (let ((buffer (current-buffer))
        (go nil))
    (setq go (lambda ()
               (remove-hook 'approve-pr-redraw-hook go t)
               (when-let* ((section (and magit-root-section
                                         (approve-commands--find-section type value))))
                 (with-current-buffer buffer
                   (approve-commands--show-at section)))))
    (add-hook 'approve-pr-redraw-hook go nil t)))

(defun approve-commands--find-section (type value)
  "Return the first section of TYPE whose value is VALUE, or nil."
  (let ((found nil))
    (magit-map-sections (lambda (section)
                          (when (and (not found) (eq (oref section type) type)
                                     (equal (oref section value) value))
                            (setq found section)))
                        magit-root-section)
    found))

;;; Viewed (v)

(defun approve-commands--viewed-state (path)
  "Return the viewed state of the changed file PATH."
  (alist-get 'viewerViewedState
             (seq-find (lambda (file) (equal (alist-get 'path file) path))
                       (approve-pr-list-fields 'files '(path viewerViewedState)))))

(defun approve-commands--viewed-states ()
  "Return a table of the viewed state of each changed file, by path."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (file (approve-pr-list-fields 'files '(path viewerViewedState)))
      (puthash (alist-get 'path file) (alist-get 'viewerViewedState file) table))
    table))

(defun approve-commands--path-table (paths)
  "Return a table of PATHS, to tell quickly whether a path is one of them."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (path paths)
      (puthash path t table))
    table))

(defun approve-commands--file-section-at-point ()
  "Return the diff's file section point is in, or nil."
  (let ((section (magit-current-section)))
    (while (and section (not (eq (oref section type) 'approve-file-section)))
      (setq section (oref section parent)))
    section))

(defun approve-commands--file-sections ()
  "Return the sections of the files of the file list and the diff.
They are in buffer order: the file list's entries, then the diff's
files."
  (when magit-root-section
    (seq-filter (lambda (section)
                  (memq (oref section type) '(approve-file-entry-section approve-file-section)))
                (seq-mapcat (lambda (top)
                              (and (memq (oref top type)
                                         '(approve-files-section approve-diff-section))
                                   (oref top children)))
                            (oref magit-root-section children)))))

(defun approve-commands--region-file-sections ()
  "Return the sections of the files the region touches, in buffer order.
They are the files of the file list and of the diff whose text the
region covers, if only a part of it: from a file's heading to
another's, or from a line of one file's diff to a line of another's.
A region that ends at the start of a line leaves that line out, as
evil's selection of whole lines ends there.  Return nil without an
active region, and when it touches no file."
  (when (use-region-p)
    (let* ((start (region-beginning))
           (end (save-excursion
                  (goto-char (region-end))
                  (if (and (bolp) (> (point) start)) (1- (point)) (point)))))
      (seq-filter (lambda (section)
                    (and (<= (oref section start) end) (> (oref section end) start)))
                  (approve-commands--file-sections)))))

(defun approve-commands--fold-viewed (paths)
  "Fold the diffs of PATHS, now viewed.
Return the section of the last of them in the diff, or nil."
  (let ((table (approve-commands--path-table paths))
        (last nil))
    (dolist (section (approve-commands--file-sections))
      (when (and (eq (oref section type) 'approve-file-section)
                 (gethash (oref section value) table))
        (magit-section-hide section)
        (setq last section)))
    last))

(defun approve-commands--viewed-in-diff-p ()
  "Return non-nil if the files to mark viewed were picked in the diff.
That is the region touching a file of the diff, else point in one.
Else they were picked in the file list, or in a file view."
  (and (or (seq-find (lambda (section)
                       (eq (oref section type) 'approve-file-section))
                     (approve-commands--region-file-sections))
           (approve-commands--file-section-at-point))
       t))

(defun approve-commands--next-unviewed (paths type)
  "Move to the first file after the last of PATHS that is not viewed.
The files are the sections of TYPE: `approve-file-section', the
diff's, whose next is expanded and shown from its heading, or
`approve-file-entry-section', the file list's.  When none after it
is unviewed, point goes to the last of PATHS and the echo area says
so (decision D67)."
  (let* ((table (approve-commands--path-table paths))
         (states (approve-commands--viewed-states))
         (sections (seq-filter (lambda (section) (eq (oref section type) type))
                               (approve-commands--file-sections)))
         (last (car (last (seq-filter (lambda (section)
                                        (gethash (oref section value) table))
                                      sections))))
         (next (seq-find (lambda (section)
                           (not (equal (gethash (oref section value) states) "VIEWED")))
                         (cdr (memq last sections)))))
    (cond ((and next (eq type 'approve-file-section))
           (approve-nav-goto-file (oref next value))
           (approve-commands--show-at next))
          (next (approve-commands--show-at next))
          (t (when last
               (approve-commands--show-at last))
             (message "Approve: no unviewed file after this")))))

(defun approve-commands--viewed-preflight ()
  "Return the paths of the files `approve-toggle-viewed' acts on.
They are the files the region touches in the file list or the diff
\(decision D62), else the file at point.  Signal a `user-error' when
there is none."
  (if-let* ((sections (approve-commands--region-file-sections)))
      (seq-uniq (mapcar (lambda (section) (oref section value)) sections))
    (list (plist-get (approve-action-context
                      (lambda (context)
                        (and (plist-get context :path)
                             (memq (plist-get context :kind)
                                   '(file line lines thread code))))
                      "Put point on a file, in the file list or the diff")
                     :path))))

(put 'approve-toggle-viewed 'approve-preflight #'approve-commands--viewed-preflight)

(defun approve-commands--report-unmarked (targets marked viewed)
  "Say which of the files TARGETS GitHub left out of MARKED, if any.
VIEWED says whether they were to be marked viewed."
  (let* ((table (approve-commands--path-table marked))
         (missed (seq-remove (lambda (path) (gethash path table)) targets)))
    (when missed
      (message "Approve: could not mark %d of %d files %s: %s%s (see %s)"
               (length missed) (length targets) (if viewed "viewed" "not viewed")
               (string-join (seq-take missed 3) ", ")
               (if (nthcdr 3 missed) ", …" "")
               approve-log-buffer-name))))

(defun approve-commands--set-viewed (targets viewed done)
  "Mark the files TARGETS viewed, or not viewed when VIEWED is nil (F04).
One file goes in one request, several in one request with a field
for each (decision D62).  Once GitHub has answered, the echo area
names the files it left out, and DONE is called in the PR buffer
with the paths of those it marked."
  (let ((several (cdr targets)))
    (approve-action-run
     :what (format "mark %s %s"
                   (if several (format "%d files" (length targets)) (car targets))
                   (if viewed "viewed" "not viewed"))
     :marks (mapcan (lambda (path)
                      `((section approve-file-section ,path)
                        (section approve-file-entry-section ,path)))
                    targets)
     :send (lambda (_text callback errorback)
             (if several
                 (approve-mutation-set-files-viewed targets viewed
                                                    :callback callback :errorback errorback)
               (approve-mutation-set-file-viewed (car targets) viewed
                                                 :callback callback :errorback errorback)))
     :done (lambda (result)
             (let ((marked (if several result targets)))
               (when several
                 (approve-commands--report-unmarked targets marked viewed))
               (funcall done marked))))))

(defun approve-toggle-viewed ()
  "Mark the file at point viewed, or not viewed when it is (flow F04).
Point may be on the file in the file list, on its heading or any
line of its diff, or in its file view.  Marking it viewed folds its
diff, and point stays on the file: \\<approve-pr-mode-map>\\[approve-mark-viewed-and-next] marks it and goes on
to the next unviewed file instead (decision D67).

With an active region, act on every file it touches in the file
list or the diff, in one request (decision D62): from a file's
heading to another's, or evil's selection of their lines (\\`V').
When one of them is not viewed, mark those that are not viewed; when
all are, mark them all not viewed."
  (interactive)
  (let* ((paths (approve-commands--viewed-preflight))
         (in-diff (approve-commands--viewed-in-diff-p))
         (states (approve-commands--viewed-states))
         (viewed-p (lambda (path) (equal (gethash path states) "VIEWED")))
         (viewed (seq-every-p viewed-p paths)))
    (deactivate-mark)
    (approve-commands--set-viewed
     (if viewed paths (seq-remove viewed-p paths)) (not viewed)
     (lambda (marked)
       (unless viewed
         (when-let* ((last (approve-commands--fold-viewed marked)))
           (when in-diff
             (approve-commands--show-at last))))))))

(put 'approve-mark-viewed-and-next 'approve-preflight #'approve-commands--viewed-preflight)

(defun approve-mark-viewed-and-next ()
  "Mark the file at point viewed, then go to the next unviewed file (D67).
The file folds and point goes to the first file after it that is not
viewed, expanded, to read the files one after another as GitHub's
\"Viewed\" box does.  A file viewed already is not marked again:
point goes on all the same.  Unlike \\<approve-pr-mode-map>\\[approve-toggle-viewed], it never marks a
file not viewed.

Point may be wherever \\[approve-toggle-viewed] works.  In the file list, point
goes to the next unviewed entry.  In a file view, the next unviewed
file is shown in its own view, as \\[approve-visit-file] shows a file, in the
diff's order.  When no file after it is unviewed, the echo area says
so.

With an active region, mark the files it touches that are not
viewed, in one request (decision D62), and go on after the last."
  (interactive)
  (let* ((paths (approve-commands--viewed-preflight))
         (view (and approve-file-mode (current-buffer)))
         (type (if (approve-commands--viewed-in-diff-p)
                   'approve-file-section
                 'approve-file-entry-section))
         (states (approve-commands--viewed-states))
         (targets (seq-remove (lambda (path) (equal (gethash path states) "VIEWED")) paths))
         (move-on (lambda ()
                    (if view
                        (when (buffer-live-p view)
                          (with-current-buffer view
                            (approve-file-show-next-unviewed)))
                      (approve-commands--next-unviewed paths type)))))
    (deactivate-mark)
    (if targets
        (approve-commands--set-viewed targets t
                                      (lambda (marked)
                                        (approve-commands--fold-viewed marked)
                                        (funcall move-on)))
      (funcall move-on))))

;;; Comments on code (c, s)

(defun approve-commands--check-region (context)
  "Signal a `user-error' when the region is on diff lines CONTEXT can't hold.
A region over diff lines gives a `lines' context only when it stays
in one file; it must stay in one hunk too (decision D32)."
  (when (use-region-p)
    (let ((on-diff (lambda (pos)
                     (save-excursion
                       (goto-char pos)
                       (get-text-property (line-beginning-position) 'approve-line)))))
      (cond
       ((eq (plist-get context :kind) 'lines)
        (unless (approve-diff-range-lines context)
          (user-error "A range must stay in one hunk of the diff")))
       ((or (funcall on-diff (region-beginning)) (funcall on-diff (region-end)))
        (user-error "A range must start and end on lines of one file's diff"))))))

(defun approve-commands--check-code (context)
  "Signal a `user-error' when CONTEXT is a line GitHub takes no comment on.
That is a line of a file's text that is not in the diff (kind
`code'); its :why says why when it is a clone's line (edited here,
or not in the pull request's diff)."
  (when (eq (plist-get context :kind) 'code)
    (user-error "%s" (or (plist-get context :why)
                         (format "Line %s is not in the diff: GitHub takes comments only on lines of the diff"
                                 (plist-get context :line))))))

(defun approve-commands--code-target (context)
  "Return the target of a comment on CONTEXT: lines, or a whole file."
  (if (eq (plist-get context :kind) 'file)
      (list :kind 'file :path (plist-get context :path))
    context))

(defun approve-commands--target-key (target)
  "Return the draft target of a comment on TARGET."
  (list 'comment (plist-get target :path) (plist-get target :side) (plist-get target :line)
        (plist-get target :start-side) (plist-get target :start-line)))

(cl-defun approve-commands-comment-on-code (context &key single suggest text initial
                                                    target-key done marks)
  "Comment on the code of CONTEXT: a line, lines or a file (flow F05).
SINGLE asks for a single comment, published at once; else it joins
the pending review, or starts one.  SUGGEST starts the text with a
suggested change of the lines.

TEXT, when non-nil, is the comment, sent as it is, without an
input; else an input asks for it, which INITIAL fills unless a draft
of its TARGET-KEY does (by default the draft of a comment there,
`approve-commands--target-key').  DONE, when non-nil, is called with
GitHub's answer once it has the comment, and MARKS are shown waiting
for it with the lines or file (`approve-action-run').  An AI's
proposed comment is accepted so (approve-ai-proposals.el)."
  (deactivate-mark)
  (let* ((target (approve-commands--code-target context))
         (lines (and (memq (plist-get context :kind) '(line lines)) context))
         (location (approve-commands-location target))
         (path (plist-get target :path)))
    (approve-action-run
     :what (format "comment on %s" location)
     :input (and (null text)
                 (list :prompt (format "%s on %s" (if suggest "Suggest a change" "Comment")
                                       location)
                       :context (approve-review-comment-note single)
                       :target (or target-key (approve-commands--target-key target))
                       :name (format "comment %s" (replace-regexp-in-string "–" "-" location))
                       :initial initial :lines lines :suggest suggest))
     :marks (append marks
                    (if lines
                        `((lines ,lines))
                      `((section approve-file-section ,path)
                        (section approve-file-entry-section ,path))))
     :send (lambda (input callback errorback)
             (approve-review-send-comment target (or text input) :single single
                                          :callback callback :errorback errorback))
     :done done)))

(defun approve-commands--comment-on-code (context single suggest)
  "Comment on the code of CONTEXT: a line, lines or a file.
SINGLE asks for a single comment; SUGGEST starts the text with a
suggested change of the lines."
  (approve-commands-comment-on-code context :single single :suggest suggest))

(defun approve-commands--comment-preflight ()
  "Return the context `approve-comment' acts on.
On code (lines, a region over them, a file) it is that; elsewhere
the comment goes to the conversation.  Signal a `user-error' when
the region is on lines a comment can't hold, on a line of a file
view that is not in the diff (GitHub takes comments only there), or,
off code, when the conversation is locked."
  (let ((context (approve-action-context)))
    (approve-commands--check-region context)
    (approve-commands--check-code context)
    (unless (memq (plist-get context :kind) '(line lines file))
      (approve-commands--conversation-preflight))
    context))

(put 'approve-comment 'approve-preflight #'approve-commands--comment-preflight)

(defun approve-comment (&optional prefix)
  "Comment on what is at point (flow F05).
On a line of the diff, or a region over lines of one hunk (evil's
visual lines too), comment on those lines; on a file, on the whole
file.  The comment joins your pending review or starts one; with a
PREFIX argument it is a single comment, published at once (see
`approve-comment-default').  Anywhere else, comment on the pull
request (`approve-comment-on-pr'), where PREFIX quotes the comment
at point.  On what remaps it, such as an AI's proposed comment, run
that instead (`approve-action-remapped')."
  (interactive "P")
  (if-let* ((other (approve-action-remapped 'approve-comment)))
      (call-interactively other)
    (let ((context (approve-commands--comment-preflight)))
      (if (memq (plist-get context :kind) '(line lines file))
          (approve-commands--comment-on-code context (approve-review-single-p prefix) nil)
        (approve-comment-on-pr prefix)))))

(defun approve-commands--suggest-preflight ()
  "Return the context of the lines `approve-suggest' acts on.
Signal a `user-error' when point is on no lines of the diff, or the
region is on lines a comment can't hold."
  (let ((context (approve-action-context
                  (lambda (context) (memq (plist-get context :kind) '(line lines code)))
                  "Put point on added or unchanged lines of the diff")))
    (approve-commands--check-region context)
    (approve-commands--check-code context)
    context))

(put 'approve-suggest 'approve-preflight #'approve-commands--suggest-preflight)

(defun approve-suggest (&optional prefix)
  "Suggest a change of the lines at point, or in the region (flow F06).
The comment starts with a suggestion block holding their new
version, for you to edit into what it should be.  PREFIX is as for
`approve-comment'."
  (interactive "P")
  (approve-commands--comment-on-code (approve-commands--suggest-preflight)
                                     (approve-review-single-p prefix) t))

;;; Threads (r, R)

(defun approve-commands--thread-location (thread)
  "Return where THREAD, an alist from the store, is."
  (let-alist thread
    (approve-commands-location
     (list :path .path
           :line (and (not (equal .subjectType "FILE")) .line)
           :start-line .startLine :side .diffSide
           :start-side (or .startDiffSide .diffSide)))))

(defun approve-commands--reply-preflight ()
  "Return what `approve-reply' acts on, as a plist.
:context is the context at point.  On a thread or a comment in one,
:thread-id is the thread and :thread its fields; on a comment of the
timeline there is no thread, and the reply is a conversation
comment.  Signal a `user-error' when point is on neither, the
viewer may not reply to the thread, or the conversation is locked."
  (let ((context (approve-action-context '(thread review-comment issue-comment review)
                                         "Put point on a thread or a comment")))
    (if (memq (plist-get context :kind) '(issue-comment review))
        (progn (approve-commands--conversation-preflight)
               (list :context context))
      (let* ((thread-id (or (plist-get context :thread-id)
                            (approve-commands--thread-of (plist-get context :comment-id))
                            (user-error "That comment is in no thread")))
             (thread (approve-model-get "PullRequestReviewThread" thread-id
                                        '(path line startLine diffSide startDiffSide
                                               subjectType viewerCanReply comments))))
        (unless (alist-get 'viewerCanReply thread)
          (user-error "%s" "You can't reply to this thread"))
        (list :context context :thread-id thread-id :thread thread)))))

(put 'approve-reply 'approve-preflight #'approve-commands--reply-preflight)

(defun approve-reply (&optional quote)
  "Reply to the thread at point (flow F07).
With a QUOTE prefix argument, the reply starts by quoting the
comment at point; with an active region, by quoting the region.  On
a comment of the timeline, comment on the pull request quoting
it (`approve-comment-on-pr')."
  (interactive "P")
  (let* ((target (approve-action-target 'approve-reply))
         (thread-id (plist-get target :thread-id)))
    (if (null thread-id)
        (approve-comment-on-pr t)
      (let* ((thread (plist-get target :thread))
             (comment-id (or (plist-get (plist-get target :context) :comment-id)
                             (alist-get 'id (car (approve-model-nodes
                                                  (alist-get 'comments thread))))))
             (location (approve-commands--thread-location thread))
             (quoted (or (approve-commands--region-text)
                         (and quote comment-id
                              (approve-commands--body "PullRequestReviewComment" comment-id)))))
        (approve-action-run
         :what "reply"
         :input (list :prompt (format "Reply to @%s on %s"
                                      (approve-commands--author "PullRequestReviewComment"
                                                                comment-id)
                                      location)
                      :context (if (approve-pr-pending-review) "pending review" "published at once")
                      :target (list 'reply thread-id)
                      :name (format "reply %s" (replace-regexp-in-string "–" "-" location))
                      :initial (and quoted (approve-commands--quote quoted)))
         :marks `((section approve-thread-section ,thread-id))
         :send (lambda (text callback errorback)
                 (approve-mutation-add-reply thread-id text
                                             :callback callback :errorback errorback)))))))

(defun approve-commands--resolve-preflight ()
  "Return (THREAD-ID . RESOLVED) of the thread `approve-resolve' acts on.
Signal a `user-error' when point is on no thread, or the viewer may
not resolve it (or unresolve it, when it is resolved)."
  (let* ((context (approve-action-context
                   (lambda (context) (plist-get context :thread-id))
                   "Put point on a thread"))
         (id (plist-get context :thread-id))
         (thread (approve-model-get "PullRequestReviewThread" id
                                    '(isResolved viewerCanResolve viewerCanUnresolve)))
         (resolved (alist-get 'isResolved thread)))
    (unless (alist-get (if resolved 'viewerCanUnresolve 'viewerCanResolve) thread)
      (user-error "%s" (format "You can't %s this thread" (if resolved "unresolve" "resolve"))))
    (cons id resolved)))

(put 'approve-resolve 'approve-preflight #'approve-commands--resolve-preflight)

(defun approve-resolve ()
  "Resolve the thread at point, or unresolve it when it is resolved (flow F07)."
  (interactive)
  (pcase-let ((`(,id . ,resolved) (approve-action-target 'approve-resolve)))
    (approve-action-run
     :what (if resolved "unresolve the thread" "resolve the thread")
     :marks `((section approve-thread-section ,id))
     :send (lambda (_text callback errorback)
             (funcall (if resolved
                          #'approve-mutation-unresolve-thread
                        #'approve-mutation-resolve-thread)
                      id :callback callback :errorback errorback)))))

;;; Own text (e, k)

(defun approve-commands--comment-marks (typename id)
  "Return the marks of the comment or review TYPENAME ID."
  (pcase typename
    ("IssueComment" `((section approve-issue-comment-section ,id)))
    ("PullRequestReview" `((section approve-review-section ,id)))
    (_ `((section approve-comment-section ,id)
         (section approve-pending-comment-section ,id)))))

(defun approve-commands--edit-preflight ()
  "Return the context `approve-edit' acts on.
Signal a `user-error' when point is on no comment, review or
description, or on text the viewer may not edit."
  (let* ((context (approve-action-context
                   '(issue-comment review-comment review pending-review description)
                   "Put point on a comment or a review you wrote, or the description")))
    (pcase (plist-get context :kind)
      ('description (approve-manage--update-preflight))
      ('pending-review nil)
      (_ (pcase-let ((`(,typename . ,id) (approve-commands--comment-entity context)))
           (unless (approve-model-get typename id 'viewerCanUpdate)
             (user-error "%s" (format "You can't edit this %s"
                                      (if (equal typename "PullRequestReview")
                                          "review"
                                        "comment")))))))
    context))

(put 'approve-edit 'approve-preflight #'approve-commands--edit-preflight)

(defun approve-edit ()
  "Edit your comment or review body at point (flow F08).
The text starts as you wrote it; sending it unchanged sends nothing.
On the pending review, write the body you will submit it with
\(`approve-edit-review-body'); on the description, edit it
\(`approve-edit-description').  On what remaps it, such as an AI's
proposed comment, run that instead (`approve-action-remapped')."
  (interactive)
  (if-let* ((other (approve-action-remapped 'approve-edit)))
      (call-interactively other)
    (approve-commands--edit)))

(defun approve-commands--edit ()
  "Edit the comment or review body at point; see `approve-edit'."
  (let ((context (approve-action-target 'approve-edit)))
    (pcase (plist-get context :kind)
      ('pending-review (approve-edit-review-body))
      ('description (approve-edit-description))
      (_
       (pcase-let* ((`(,typename . ,id) (approve-commands--comment-entity context))
                    (review (equal typename "PullRequestReview"))
                    (body (approve-commands--body typename id)))
         (approve-action-run
          :what (if review "edit the review" "edit the comment")
          :input (list :prompt (if review "Edit the review" "Edit the comment")
                       :target (list 'edit id) :name (format "edit %s" id)
                       :initial body)
          :marks (approve-commands--comment-marks typename id)
          :send (lambda (text callback errorback)
                  (if (equal text (string-trim-right body))
                      (progn (message "Approve: the text is unchanged")
                             (funcall callback nil))
                    (funcall (pcase typename
                               ("IssueComment" #'approve-mutation-update-issue-comment)
                               ("PullRequestReview" #'approve-mutation-update-review)
                               (_ #'approve-mutation-update-review-comment))
                             id text :callback callback :errorback errorback)))))))))

(defun approve-commands--delete-preflight ()
  "Return (TYPENAME . ID) of the comment `approve-delete' acts on.
Signal a `user-error' when point is on no comment, or the viewer may
not delete it."
  (let ((entity (approve-commands--comment-entity
                 (approve-action-context '(issue-comment review-comment)
                                         "Put point on a comment"))))
    (unless (approve-model-get (car entity) (cdr entity) 'viewerCanDelete)
      (user-error "You can't delete this comment"))
    entity))

(put 'approve-delete 'approve-preflight #'approve-commands--delete-preflight)

(defun approve-delete ()
  "Delete the comment at point, after asking (flow F08).
Deleting the last comment of a review without a body deletes the
review too, as GitHub does.  On what remaps it, such as an AI's
proposed comment, run that instead (`approve-action-remapped')."
  (interactive)
  (if-let* ((other (approve-action-remapped 'approve-delete)))
      (call-interactively other)
    (approve-commands--delete)))

(defun approve-commands--delete ()
  "Delete the comment at point, after asking; see `approve-delete'."
  (pcase-let* ((`(,typename . ,id) (approve-action-target 'approve-delete))
               (comment (approve-model-get typename id '(viewerDidAuthor author state))))
    (when (y-or-n-p (format "Delete %s%s comment? "
                            (if (alist-get 'viewerDidAuthor comment)
                                "your"
                              (format "@%s's" (or (let-alist comment .author.login) "ghost")))
                            (if (equal (alist-get 'state comment) "PENDING") " pending" "")))
      (approve-action-run
       :what "delete the comment"
       :marks (approve-commands--comment-marks typename id)
       :send (lambda (_text callback errorback)
               (funcall (if (equal typename "IssueComment")
                            #'approve-mutation-delete-issue-comment
                          #'approve-mutation-delete-review-comment)
                        id :callback callback :errorback errorback))))))

;;; Reactions (+)

(defconst approve-commands--reactions
  '(("THUMBS_UP" . "thumbs up") ("THUMBS_DOWN" . "thumbs down") ("LAUGH" . "laugh")
    ("HOORAY" . "hooray") ("CONFUSED" . "confused") ("HEART" . "heart")
    ("ROCKET" . "rocket") ("EYES" . "eyes"))
  "GitHub's reactions, in its order, with their names: (CONTENT . NAME).")

(defun approve-commands--react-preflight ()
  "Return (TYPENAME . ID) of what `approve-react' reacts to.
Signal a `user-error' when point is on no comment, review or
description, or the viewer may not react to it."
  (let* ((context (approve-action-context
                   '(issue-comment review-comment review description)
                   "Put point on a comment, a review or the description"))
         (entity (if (eq (plist-get context :kind) 'description)
                     (cons "PullRequest" (approve-model-ref-id (approve-model-root-ref)))
                   (approve-commands--comment-entity context))))
    (unless (approve-model-get (car entity) (cdr entity) 'viewerCanReact)
      (user-error "%s" "You can't react to this"))
    entity))

(put 'approve-react 'approve-preflight #'approve-commands--react-preflight)

(defun approve-commands--reaction-note (given count)
  "Return the note of a reaction COUNT people gave, the viewer too when GIVEN.
Example: \"✓ you and 2 others\"."
  (let ((others (1- count)))
    (cond
     (given (concat (approve-manage-mark t) " "
                    (approve-manage-note
                     (cond ((<= others 0) "you")
                           ((= others 1) "you and 1 other")
                           (t (format "you and %d others" others))))))
     ((> count 0) (concat "  " (approve-manage-note
                                (if (= count 1) "1 person" (format "%d people" count))))))))

(defun approve-commands--react-prompt (typename id)
  "Return the prompt for reacting to TYPENAME ID."
  (pcase typename
    ("PullRequest" "React to the description: ")
    ("PullRequestReview" (format "React to @%s's review: "
                                 (approve-commands--author typename id)))
    (_ (format "React to @%s's comment: " (approve-commands--author typename id)))))

(defun approve-react ()
  "React to the comment, review or description at point (flow F11).
Choose one of GitHub's reactions; one you gave already, marked ✓,
is taken back."
  (interactive)
  (pcase-let* ((`(,typename . ,id) (approve-action-target 'approve-react))
               (groups (approve-model-get typename id 'reactionGroups))
               (candidates
                (mapcar (lambda (reaction)
                          (let ((group (seq-find (lambda (group)
                                                   (equal (alist-get 'content group)
                                                          (car reaction)))
                                                 groups)))
                            (list (concat (approve-render-reaction-icon (car reaction)) "  "
                                          (cdr reaction))
                                  (car reaction)
                                  (alist-get 'viewerHasReacted group)
                                  (or (let-alist group .reactors.totalCount) 0))))
                        approve-commands--reactions))
               (choice (approve-manage-read-one
                        (approve-commands--react-prompt typename id)
                        (mapcar #'car candidates)
                        :notes (mapcar (lambda (candidate)
                                         (cons (car candidate)
                                               (approve-commands--reaction-note
                                                (nth 2 candidate) (nth 3 candidate))))
                                       candidates)
                        :category 'approve-reaction))
               (`(,_ ,content ,given ,_) (assoc choice candidates)))
    (approve-action-run
     :what (if given "take the reaction back" "react")
     :marks (if (equal typename "PullRequest")
                '((section approve-description-section nil))
              (approve-commands--comment-marks typename id))
     :send (lambda (_text callback errorback)
             (approve-mutation-react id content :remove given
                                     :callback callback :errorback errorback)))))

;;; Hidden comments (H)

(defconst approve-commands--hide-reasons
  '(("Spam" . "SPAM") ("Abuse" . "ABUSE") ("Off topic" . "OFF_TOPIC")
    ("Outdated" . "OUTDATED") ("Duplicate" . "DUPLICATE") ("Resolved" . "RESOLVED")
    ("Low quality" . "LOW_QUALITY"))
  "The reasons GitHub shows for a hidden comment: (NAME . CLASSIFIER).")

(defun approve-commands--hide-preflight ()
  "Return (TYPENAME ID HIDDEN) of the comment `approve-hide' acts on.
HIDDEN is non-nil when it is hidden, to be shown again.  Signal a
`user-error' when point is on no comment or review, or the viewer
may not hide it (or show it, when it is hidden)."
  (pcase-let* ((`(,typename . ,id)
                (approve-commands--comment-entity
                 (approve-action-context '(issue-comment review-comment review)
                                         "Put point on a comment or a review")))
               (comment (approve-model-get typename id
                                           '(isMinimized viewerCanMinimize viewerCanUnminimize)))
               (hidden (alist-get 'isMinimized comment)))
    (unless (alist-get (if hidden 'viewerCanUnminimize 'viewerCanMinimize) comment)
      (user-error "%s" (if hidden "You can't show this again" "You can't hide this")))
    (list typename id hidden)))

(put 'approve-hide 'approve-preflight #'approve-commands--hide-preflight)

(defun approve-hide ()
  "Hide the comment or review at point, or show it again when it is hidden.
Hiding asks for the reason GitHub shows instead of the text, such as
off topic or outdated.  Those who may moderate the repository can
hide what others wrote."
  (interactive)
  (pcase-let* ((`(,typename ,id ,hidden) (approve-action-target 'approve-hide))
               (reason (unless hidden
                         (cdr (assoc (approve-manage-read-one
                                      (format "Hide @%s's %s, because: "
                                              (approve-commands--author typename id)
                                              (if (equal typename "PullRequestReview")
                                                  "review"
                                                "comment"))
                                      (mapcar #'car approve-commands--hide-reasons))
                                     approve-commands--hide-reasons)))))
    (approve-action-run
     :what (if hidden "show the comment" "hide the comment")
     :marks (approve-commands--comment-marks typename id)
     :send (lambda (_text callback errorback)
             (approve-mutation-set-hidden id (not hidden) :reason reason
                                          :callback callback :errorback errorback)))))

;;; The conversation (C)

(defun approve-commands--conversation-preflight ()
  "Return the context at point, where `approve-comment-on-pr' may comment.
Signal a `user-error' when the conversation is locked to the viewer."
  (prog1 (approve-action-context)
    (when (and (approve-pr-field 'locked) (not (approve-pr-viewer-can 'update)))
      (user-error "The conversation is locked"))))

(put 'approve-comment-on-pr 'approve-preflight #'approve-commands--conversation-preflight)

(cl-defun approve-commands-comment-on-conversation (&key text initial target-key done marks)
  "Comment on the pull request, in its conversation (flow F10).
TEXT, when non-nil, is the comment, published as it is, without an
input; else an input asks for it, which INITIAL fills unless a draft
of its TARGET-KEY does, by default the conversation's.  DONE, when
non-nil, is called with the comment once GitHub has it, after point
is sent to it; MARKS are shown waiting for it with the timeline.
The viewer can't comment on a conversation locked to them."
  (let ((number (approve-pr-field 'number)))
    (approve-action-run
     :what "comment on the pull request"
     :why-not (and (approve-pr-field 'locked) (not (approve-pr-viewer-can 'update))
                   "The conversation is locked")
     :input (and (null text)
                 (list :prompt (format "Comment on #%s" number) :context "conversation"
                       :target (or target-key '(conversation))
                       :name (format "comment #%s" number)
                       :initial initial))
     :marks (append marks '((section approve-timeline-section nil)))
     :send (lambda (input callback errorback)
             (approve-mutation-add-comment (or text input)
                                           :callback callback :errorback errorback))
     :done (lambda (comment)
             (approve-commands--goto-after-redraw 'approve-issue-comment-section
                                                  (approve-model-ref-id comment))
             (when done
               (funcall done comment))))))

(defun approve-comment-on-pr (&optional quote)
  "Comment on the pull request, in its conversation (flow F10).
With an active region, the comment starts by quoting it; with a
QUOTE prefix argument, by quoting the comment at point.  Point goes
to the comment once GitHub has it."
  (interactive "P")
  (let* ((context (approve-commands--conversation-preflight))
         (entity (approve-commands--comment-entity context))
         (quoted (or (approve-commands--region-text)
                     (and quote entity (approve-commands--body (car entity) (cdr entity))))))
    (approve-commands-comment-on-conversation
     :initial (and quoted (not (string-blank-p quoted))
                   (approve-commands--quote quoted)))))

;;; Keys

(keymap-set approve-pr-mode-map "u" #'approve-toggle-viewed)
(keymap-set approve-pr-mode-map "U" #'approve-mark-viewed-and-next)
(keymap-set approve-pr-mode-map "c" #'approve-comment)
(keymap-set approve-pr-mode-map "s" #'approve-suggest)
(keymap-set approve-pr-mode-map "r" #'approve-reply)
(keymap-set approve-pr-mode-map "R" #'approve-resolve)
(keymap-set approve-pr-mode-map "e" #'approve-edit)
(keymap-set approve-pr-mode-map "k" #'approve-delete)
(keymap-set approve-pr-mode-map "C" #'approve-comment-on-pr)
(keymap-set approve-pr-mode-map "+" #'approve-react)
(keymap-set approve-pr-mode-map "H" #'approve-hide)

(keymap-set approve-file-mode-map "u" #'approve-toggle-viewed)
(keymap-set approve-file-mode-map "U" #'approve-mark-viewed-and-next)
(keymap-set approve-file-mode-map "c" #'approve-comment)
(keymap-set approve-file-mode-map "s" #'approve-suggest)
(keymap-set approve-file-mode-map "r" #'approve-reply)
(keymap-set approve-file-mode-map "R" #'approve-resolve)
(keymap-set approve-file-mode-map "e" #'approve-edit)
(keymap-set approve-file-mode-map "k" #'approve-delete)
(keymap-set approve-file-mode-map "+" #'approve-react)

(provide 'approve-commands)

;;; approve-commands.el ends here
