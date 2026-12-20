;;; approve-ai-proposals.el --- An AI's proposed comments, in the diff -*- lexical-binding: t; -*-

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

;; The `proposals' output of the AI's actions (decision D75, flow
;; F25): the comments an AI proposes, under their lines in the diff,
;; kept in the session until the user accepts or drops each.  Approve
;; ships no review: the user's action asks for one, and {comment-format}
;; tells the AI how to write its comments so Approve can place them:
;;
;;   (review :key "r" :label "Review" :output proposals
;;           :prompt "Review this diff.\n\n{diff}\n\n{comment-format}")
;;
;; The AI quotes the lines each comment is about, and Approve finds
;; them in the file's diff, anew at each redraw, so a push moves them
;; with their text.  One whose lines aren't in the diff goes under its
;; file, and is a comment on the file; one on no file of the pull
;; request goes before the files, and is a comment on the pull
;; request.  Each proposal comes as its comment closes, while the
;; answer streams; running the action again adds those not there yet.
;;
;; On a proposal, C-c C-c accepts it as it is; the keys that comment
;; and edit (c, e) open the comment's input with its text first; the
;; key that deletes (k, evil's D) drops it.  ]a and [a go from one to
;; the next.  Accepting is the comment command's work (approve-
;; commands.el): the comment joins the pending review, and only S
;; publishes it (decisions D22, D68), but for one on no file, a
;; comment of the conversation, published as it is accepted.
;; `approve-ai-accept-proposals' accepts many as they are: those of a
;; region, of the file at point, or all; no key runs it.
;;
;; Layer rules: an AI module, at the top (docs/architecture.org,
;; "Layers").  It keeps the proposals in the PR buffer's session
;; (:ai-proposals) and draws them through the diff's annotations
;; (`approve-diff-annotation-functions' and
;; `approve-diff-note-functions'), where approve.el puts them; what it
;; sends to GitHub goes through the comment commands.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'magit-section)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-model)
(require 'approve-session)
(require 'approve-pr)
(require 'approve-sections)
(require 'approve-diff)
(require 'approve-thread)
(require 'approve-commands)
(require 'approve-nav)
(require 'approve-ai)
(require 'approve-ai-buffer)
(require 'approve-ai-section)

;;; The format

(defconst approve-ai-proposals-format
  "Write each comment you propose in this form, one after the other:

<comment path=\"lisp/example.el\">
<lines>
+the line of the diff it is about, as the diff shows it
</lines>
What you say about it, in GitHub's markdown.
</comment>

- path is the path of a changed file of the pull request, as it is
  after b/ in the diff.
- <lines> holds the line the comment is about, copied from the diff
  with its first character (+, - or a space), or a few lines next to
  each other in one hunk: enough that they appear only once in the
  file's diff.  Leave <lines> out for a comment on the whole file.
- To suggest new text for those lines, put it in a ```suggestion
  block in the comment.
- Only the comments are kept: write nothing outside them.  With
  nothing to propose, say so in one line."
  "How an AI writes the comments it proposes, for {comment-format}.
Approve reads its answer so (`approve-ai-proposals-parse').")

;;;###autoload
(defun approve-ai-slot-comment-format ()
  "Return how an AI writes the comments it proposes; for {comment-format}."
  approve-ai-proposals-format)

;;; Reading an answer

(defconst approve-ai-proposals--open-regexp "^[ \t]*<comment\\([^>\n]*\\)>[ \t]*\n?"
  "The line that opens a proposed comment, its attributes in group 1.")

(defconst approve-ai-proposals--path-regexp "\\(?:path\\|file\\)=[\"']\\([^\"'\n]*\\)[\"']"
  "The path among a comment's attributes, in group 1.")

(defun approve-ai-proposals--quote (text)
  "Return the lines of TEXT, a comment's <lines>, as the diff's lines.
Blank lines around them and fences go, and so does whitespace at
their ends; a line keeps its first character, the diff's marker."
  (let ((lines (seq-remove (lambda (line) (string-prefix-p "```" (string-trim-left line)))
                           (mapcar #'string-trim-right (split-string text "\n")))))
    (while (and lines (string-blank-p (car lines)))
      (pop lines))
    (setq lines (reverse lines))
    (while (and lines (string-blank-p (car lines)))
      (pop lines))
    (nreverse lines)))

(defun approve-ai-proposals--read (attributes inner)
  "Return the proposal of a comment with ATTRIBUTES and INNER text, or nil.
It is a plist: :path, :quote, the lines of its <lines>, and :body,
its markdown.  Nil when it says nothing."
  (let* ((path (and (string-match approve-ai-proposals--path-regexp attributes)
                    (string-trim (match-string 1 attributes))))
         (inner (string-trim-left inner))
         (lines nil))
    (when (string-match "\\`<lines>[ \t]*\n?\\(\\(?:.\\|\n\\)*?\\)</lines>" inner)
      (let ((end (match-end 0)))
        (setq lines (approve-ai-proposals--quote (match-string 1 inner))
              inner (substring inner end))))
    (let ((body (string-trim inner)))
      (unless (string-empty-p body)
        (list :path (and path (not (string-empty-p path)) (string-remove-prefix "b/" path))
              :quote lines :body body)))))

(defun approve-ai-proposals-parse (text &optional start)
  "Return the comments TEXT proposes after START, and where the last ends.
TEXT is an AI's answer in the form of `approve-ai-proposals-format';
START is a position in it, 0 by default.  The value is (PROPOSALS .
END): PROPOSALS a list of plists, each with :path, :quote and :body
\(`approve-ai-proposals--read'), and END where the last comment
closes, or START.  A comment that has not closed yet waits: reading
again from END, with more of the answer, finds it.

Example:
  (approve-ai-proposals-parse
   \"<comment path=\\\"a.el\\\">\\n<lines>\\n+(foo)\\n</lines>\\nWhy?\\n</comment>\")
  => (((:path \"a.el\" :quote (\"+(foo)\") :body \"Why?\")) . 55)"
  (let ((case-fold-search nil)
        (pos (or start 0))
        (end (or start 0))
        (found nil))
    (while (and (string-match approve-ai-proposals--open-regexp text pos)
                (let ((attributes (match-string 1 text))
                      (open (match-end 0)))
                  (when (string-match "</comment>" text open)
                    (let ((close (match-beginning 0))
                          (after (match-end 0)))
                      (push (approve-ai-proposals--read attributes (substring text open close))
                            found)
                      (setq pos after
                            end after))))))
    (cons (nreverse (delq nil found)) end)))

;;; Placing a proposal

(defun approve-ai-proposals--split (line)
  "Return LINE of a quote as (MARKER . CODE): MARKER is ?+, ?-, ?\\s or nil."
  (if (and (> (length line) 0) (memq (aref line 0) '(?+ ?- ?\s)))
      (cons (aref line 0) (substring line 1))
    (cons nil line)))

(defun approve-ai-proposals--match-p (quoted line strict)
  "Return non-nil if QUOTED, a line of a quote, is the diff LINE.
QUOTED is (MARKER . CODE); LINE is (KIND OLD NEW TEXT).  STRICT
compares the code after the marker, which says the kind of line;
else the code with or without it, of any kind of line."
  (pcase-let ((`(,kind ,_ ,_ ,text) line)
              (`(,marker . ,code) quoted))
    (and (memq kind '(add del ctx))
         (let ((text (string-trim text)))
           (if strict
               (and (pcase marker (?+ (eq kind 'add)) (?- (eq kind 'del)) (_ t))
                    (equal (string-trim code) text))
             (or (equal (string-trim code) text)
                 (equal (string-trim (concat (and marker (string marker)) code)) text)))))))

(defun approve-ai-proposals--end (line)
  "Return the end of a range that LINE, (KIND OLD NEW TEXT), is: (SIDE . N)."
  (if (eq (car line) 'del)
      (cons "LEFT" (nth 1 line))
    (cons "RIGHT" (nth 2 line))))

(defun approve-ai-proposals--range (path lines)
  "Return the range of LINES, diff lines of PATH next to each other.
It is a context of kind `line' or `lines', as a comment takes it."
  (let ((end (approve-ai-proposals--end (car (last lines))))
        (start (approve-ai-proposals--end (car lines))))
    (if (cdr lines)
        (list :kind 'lines :path path :side (car end) :line (cdr end)
              :start-side (car start) :start-line (cdr start))
      (list :kind 'line :path path :side (car end) :line (cdr end)))))

(defun approve-ai-proposals--find (quoted hunks strict)
  "Return the first lines of HUNKS that are QUOTED, a list of (MARKER . CODE).
STRICT is as for `approve-ai-proposals--match-p'."
  (let ((count (length quoted)))
    (seq-some (lambda (hunk)
                (let* ((lines (approve-diff-hunk-lines hunk))
                       (left (length lines))
                       (found nil))
                  (while (and (not found) (>= left count))
                    (when (cl-every (lambda (quoted-line line)
                                      (approve-ai-proposals--match-p quoted-line line strict))
                                    quoted lines)
                      (setq found (seq-take lines count)))
                    (setq lines (cdr lines)
                          left (1- left)))
                  found))
              hunks)))

(defun approve-ai-proposals-place (path quote hunks)
  "Return the range of the lines QUOTE names in HUNKS, the patch of PATH.
QUOTE is a proposal's :quote, the diff's lines as the AI copied
them.  They are found in one hunk, next to each other, in order,
by their text, whitespace around it aside; the first such lines are
the range, a context of kind `line' or `lines'.  The markers (+, -)
are trusted first, then the text alone.  Nil when they aren't
there, or QUOTE has no line but blank ones."
  (let ((quoted (mapcar #'approve-ai-proposals--split quote)))
    (when (seq-some (lambda (line) (not (string-blank-p (cdr line)))) quoted)
      (when-let* ((lines (or (approve-ai-proposals--find quoted hunks t)
                             (approve-ai-proposals--find quoted hunks nil))))
        (approve-ai-proposals--range path lines)))))

;;; The proposals kept

;; The session's :ai-proposals is a list of proposals, in the order
;; they came: plists of :id, :action, :name (the AI's), :path, :quote,
;; :body and :shown (the text drawn, with its faces, for the text it
;; was made of).

(defvar approve-ai-proposals--count 0
  "The id of the last proposal kept.")

(defun approve-ai-proposals ()
  "Return the current buffer's proposed comments, in the order they came."
  (approve-session-get :ai-proposals))

(defun approve-ai-proposals--get (id)
  "Return the proposal ID, or nil."
  (seq-find (lambda (proposal) (eql (plist-get proposal :id) id)) (approve-ai-proposals)))

(defun approve-ai-proposals--same-p (a b)
  "Return non-nil if the proposals A and B say the same at the same place."
  (and (equal (plist-get a :path) (plist-get b :path))
       (equal (plist-get a :quote) (plist-get b :quote))
       (equal (plist-get a :body) (plist-get b :body))))

(defun approve-ai-proposals--add (buffer proposals start)
  "Keep PROPOSALS, read from an answer, in BUFFER's session; return how many.
START is what the output was given (`approve-ai-outputs').  One that
says the same at the same place as one kept is left out."
  (with-current-buffer buffer
    (let ((kept (approve-ai-proposals))
          (added 0))
      (dolist (proposal proposals)
        (unless (seq-some (apply-partially #'approve-ai-proposals--same-p proposal) kept)
          (setq kept (append kept
                             (list (append (list :id (cl-incf approve-ai-proposals--count)
                                                 :action (plist-get start :action)
                                                 :name (plist-get start :name)
                                                 :shown nil)
                                           proposal))))
          (cl-incf added)))
      (when (> added 0)
        (approve-session-put :ai-proposals kept)
        (approve-pr-schedule-redraw buffer))
      added)))

(defun approve-ai-proposals--remove (buffer id)
  "Drop the proposal ID of BUFFER, which redraws soon."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (approve-session-put :ai-proposals
                           (seq-remove (lambda (proposal) (eql (plist-get proposal :id) id))
                                       (approve-ai-proposals)))
      (approve-pr-schedule-redraw buffer))))

;;; The output

(defun approve-ai-proposals--counted (count)
  "Return COUNT proposed comments in words: \"3 comments\"."
  (format "%d comment%s" count (if (= count 1) "" "s")))

(defun approve-ai-proposals--done (start answer found added)
  "Say how ANSWER went: FOUND proposals in it, ADDED of them new.
START is what the output was given.  An answer with no proposal
Approve could read shows in an answer's buffer, so nothing is lost."
  (let ((name (or (plist-get start :name) "The AI")))
    (cond
     ((and (= found 0) (not (string-blank-p answer)))
      (let ((callbacks (approve-ai-buffer-output start)))
        (funcall (plist-get callbacks :on-text) answer)
        (funcall (plist-get callbacks :on-done) answer))
      (message "Approve: %s proposed no comment in the form of {comment-format}; its answer is in a buffer"
               name))
     ((= found 0) (message "Approve: %s proposed no comment" name))
     ((= added 0) (message "Approve: %s proposed only comments that are here already" name))
     (t (message "Approve: %s proposed %s%s" name (approve-ai-proposals--counted added)
                 (if-let* ((key (approve-render-key 'approve-ai-next-proposal)))
                     (format "; %s goes to the next" key)
                   ""))))))

;;;###autoload
(defun approve-ai-proposals-output (start)
  "The `proposals' output: comments proposed under their lines (D75).
START is as `approve-ai-outputs' gives it.  Each comment of the
answer, in the form of `approve-ai-proposals-format', is kept in the
session and drawn in the diff as it closes, while the answer
streams; one like a proposal kept is left out.  Nothing reaches
GitHub until the user accepts one."
  (let ((buffer (current-buffer))
        (text "")
        (read 0)
        (found 0)
        (added 0))
    (list :on-text (lambda (piece)
                     (setq text (concat text piece))
                     (pcase-let ((`(,proposals . ,end) (approve-ai-proposals-parse text read)))
                       (setq read end)
                       (cl-incf found (length proposals))
                       (cl-incf added (approve-ai-proposals--add buffer proposals start))))
          :on-done (lambda (answer)
                     ;; The answer is the text streamed, when it streamed.
                     (let ((rest (nthcdr found (car (approve-ai-proposals-parse answer)))))
                       (cl-incf found (length rest))
                       (cl-incf added (approve-ai-proposals--add buffer rest start)))
                     (approve-ai-proposals--done start answer found added)))))

;;; Drawing

(defvar-keymap approve-ai-proposal-map
  :doc "Keys on a proposed comment in the diff (decision D75).
The keys that comment, edit and delete act on the proposal there."
  "C-c C-c" #'approve-ai-accept-proposal
  "<remap> <approve-comment>" #'approve-ai-edit-proposal
  "<remap> <approve-edit>" #'approve-ai-edit-proposal
  "<remap> <approve-delete>" #'approve-ai-drop-proposal)

(defclass approve-ai-proposal-section (magit-section) ()
  "A comment an AI proposed; its value is the proposal's id.")

(defun approve-ai-proposals--on-file-p (proposal)
  "Return non-nil if PROPOSAL is on a changed file of the pull request."
  (when-let* ((path (plist-get proposal :path)))
    (approve-pr-file path)))

(defun approve-ai-proposals--rule (left text)
  "Return a rule of a proposal's box: LEFT, TEXT, then lines to its width."
  (let* ((head (concat (approve-face left 'approve-ai) text))
         (fill (- (approve-thread-width) (string-width head) 1)))
    (concat head (if (> fill 0)
                     (approve-face (concat " " (make-string fill ?─)) 'approve-ai)
                   ""))))

(defun approve-ai-proposals--where (proposal placed)
  "Return why PROPOSAL is not under its lines, in words, or nil when PLACED."
  (cond (placed nil)
        ((not (approve-ai-proposals--on-file-p proposal))
         (if (plist-get proposal :path)
             (format "on %s, not a file of this pull request" (plist-get proposal :path))
           "on no file"))
        ((plist-get proposal :quote) "its lines aren't in the diff")
        (t "on the whole file")))

(defun approve-ai-proposals--text (proposal)
  "Return the text PROPOSAL sends: its body, with the attribution if set."
  (approve-ai-attributed (plist-get proposal :body)))

(defun approve-ai-proposals--shown (proposal)
  "Return the text of PROPOSAL with markdown's faces, made once for each text."
  (let ((text (approve-ai-proposals--text proposal))
        (shown (plist-get proposal :shown)))
    (if (and shown (equal (car shown) text))
        (cdr shown)
      (let ((string (approve-ai-section-fontify text)))
        (plist-put proposal :shown (cons text string))
        string))))

(defun approve-ai-proposals--hint (key label)
  "Return the hint of KEY, which does LABEL, or nil without KEY."
  (and key (concat (approve-face key 'approve-hint-key) " " (approve-face label 'approve-hint))))

(defun approve-ai-proposals--footer (proposal)
  "Return the closing rule of PROPOSAL's box, with its keys."
  (let ((hints (and approve-show-hints
                    (delq nil
                          (list (approve-ai-proposals--hint
                                 (when-let* ((keys (where-is-internal 'approve-ai-accept-proposal
                                                                      approve-ai-proposal-map t)))
                                   (key-description keys))
                                 (if (approve-ai-proposals--on-file-p proposal)
                                     "accept"
                                   "comment on the pull request"))
                                (approve-ai-proposals--hint (approve-render-key 'approve-comment)
                                                            "edit, then accept")
                                (approve-ai-proposals--hint (approve-render-key 'approve-delete)
                                                            "drop"))))))
    (approve-ai-proposals--rule "╰─" (if hints
                                         (concat " " (mapconcat #'identity hints
                                                                (approve-face " · " 'approve-hint)))
                                       ""))))

(defun approve-ai-proposals--insert (proposal placed)
  "Insert PROPOSAL as a box, at column 0; PLACED if it is under its lines.
Its keys are those of `approve-ai-proposal-map'."
  (let* ((start (point))
         (where (approve-ai-proposals--where proposal placed))
         (section
          (magit-insert-section (approve-ai-proposal-section (plist-get proposal :id))
            (magit-insert-heading
              (approve-ai-proposals--rule
               "╭─ "
               (approve-render-join
                (list (concat (approve-icon 'ai 'approve-ai) " "
                              (approve-face "Proposed" 'approve-ai))
                      (and (plist-get proposal :name)
                           (approve-face (plist-get proposal :name) 'approve-dim))
                      (and where (approve-face where 'approve-dim))))))
            (let ((body (point)))
              (when (and where (plist-get proposal :quote))
                (insert (approve-face (concat (string-join (plist-get proposal :quote) "\n") "\n")
                                      'approve-dim)
                        "\n"))
              (insert (approve-ai-proposals--shown proposal) "\n")
              (approve-render-prefix body (point) (approve-face "│ " 'approve-ai)))
            (insert (approve-ai-proposals--footer proposal) "\n"))))
    ;; No body to fold, as a thread's: the line it is under folds it.
    (oset section content nil)
    (oset section hidden nil)
    (put-text-property start (point) 'keymap approve-ai-proposal-map)))

(defun approve-ai-proposals--annotation (proposal hunks)
  "Return PROPOSAL as an annotation of the diff, placed in HUNKS."
  (let* ((range (and hunks (plist-get proposal :quote)
                     (approve-ai-proposals-place (plist-get proposal :path)
                                                 (plist-get proposal :quote) hunks))))
    (list :side (plist-get range :side) :line (plist-get range :line)
          :group "Proposed" :mark (approve-icon 'ai 'approve-ai)
          :insert (lambda () (approve-ai-proposals--insert proposal range)))))

;;;###autoload
(defun approve-ai-proposals-annotations (path hunks)
  "Return the proposals on PATH, whose patch parses to HUNKS, to draw.
For `approve-diff-annotation-functions', where approve.el puts it:
each goes under its lines, or else under its file.  With PATH nil,
those on no file of the pull request."
  (when-let* ((proposals (approve-ai-proposals)))
    (mapcar (lambda (proposal) (approve-ai-proposals--annotation proposal hunks))
            (if path
                (seq-filter (lambda (proposal) (equal (plist-get proposal :path) path))
                            proposals)
              (seq-remove #'approve-ai-proposals--on-file-p proposals)))))

;;;###autoload
(defun approve-ai-proposals-note (path)
  "Return how many comments are proposed on PATH, or in all with PATH nil.
For `approve-diff-note-functions', where approve.el puts it: \"✦ 2\"
on a file's heading, \"✦ 3 proposed\" on the Diff's.  Nil for none."
  (when-let* ((proposals (approve-ai-proposals)))
    (let ((count (if path
                     (seq-count (lambda (proposal) (equal (plist-get proposal :path) path))
                                proposals)
                   (length proposals))))
      (when (> count 0)
        (concat (approve-icon 'ai 'approve-ai)
                (approve-face (format (if path " %d" " %d proposed") count) 'approve-ai))))))

;;; At point

(defun approve-ai-proposals--section-at (&optional pos)
  "Return the section of the proposal at POS, point by default, or nil."
  (let ((section (magit-section-at (or pos (point)))))
    (while (and section (not (eq (oref section type) 'approve-ai-proposal-section)))
      (setq section (oref section parent)))
    section))

(defun approve-ai-proposals--in-flight-p (id)
  "Return non-nil if the proposal ID is on its way to GitHub."
  (let ((mark `(section approve-ai-proposal-section ,id)))
    (seq-some (lambda (entry) (member mark (cdr entry))) (approve-session-get :inflight))))

(defun approve-ai-proposals--preflight ()
  "Return the proposal at point, which may be accepted or dropped.
Signal a `user-error' when there is none, or it is on its way."
  (unless (derived-mode-p 'approve-pr-mode)
    (user-error "Not in an Approve pull request buffer"))
  (let ((proposal (or (when-let* ((section (approve-ai-proposals--section-at)))
                        (approve-ai-proposals--get (oref section value)))
                      (user-error "Put point on a proposed comment"))))
    (when (approve-ai-proposals--in-flight-p (plist-get proposal :id))
      (user-error "That proposal is on its way to GitHub"))
    proposal))

;;; Accepting and dropping

(defun approve-ai-proposals--target (proposal)
  "Return where PROPOSAL goes once accepted, a context.
The range of its lines, else its file (kind `file'), else the pull
request's conversation (kind `conversation')."
  (let ((path (plist-get proposal :path)))
    (if (approve-ai-proposals--on-file-p proposal)
        (or (and (plist-get proposal :quote)
                 (approve-ai-proposals-place
                  path (plist-get proposal :quote)
                  (approve-diff-parse (alist-get 'patch (approve-diff-file-entry path)))))
            (list :kind 'file :path path))
      (list :kind 'conversation))))

(defun approve-ai-proposals--send (proposal &optional edit)
  "Accept PROPOSAL: comment its text where it goes (flow F25).
With EDIT, the comment's input opens with its text first.  Once
GitHub has the comment, the proposal goes."
  (let* ((buffer (current-buffer))
         (id (plist-get proposal :id))
         (text (approve-ai-proposals--text proposal))
         (target (approve-ai-proposals--target proposal))
         (done (lambda (_) (approve-ai-proposals--remove buffer id)))
         (marks `((section approve-ai-proposal-section ,id))))
    (if (eq (plist-get target :kind) 'conversation)
        (approve-commands-comment-on-conversation
         :text (unless edit text) :initial (and edit text)
         :target-key (list 'conversation 'proposal id) :done done :marks marks)
      (approve-commands-comment-on-code
       target :text (unless edit text) :initial (and edit text)
       :target-key (list 'comment (plist-get target :path) (plist-get target :side)
                         (plist-get target :line) (plist-get target :start-side)
                         (plist-get target :start-line) 'proposal id)
       :done done :marks marks))))

(defun approve-ai-accept-proposal ()
  "Accept the comment an AI proposed at point, as it is (flow F25).
It joins your pending review, on its lines, or on its file when its
lines aren't in the diff, as a comment you write does; \\<approve-pr-mode-map>\\[approve-submit-review]
publishes it (decisions D22, D68).  One on no file of the pull
request is a comment of its conversation, published at once.  Once
GitHub has it, the proposal goes."
  (interactive)
  (approve-ai-proposals--send (approve-ai-proposals--preflight)))

(defun approve-ai-edit-proposal ()
  "Edit the comment an AI proposed at point, then accept it (flow F25).
The comment's input opens with its text; sending it comments as
`approve-ai-accept-proposal' does, and the proposal goes.  Aborting
keeps the proposal, and the text as a draft of it."
  (interactive)
  (approve-ai-proposals--send (approve-ai-proposals--preflight) t))

(defun approve-ai-drop-proposal ()
  "Drop the comment an AI proposed at point."
  (interactive)
  (let ((proposal (approve-ai-proposals--preflight)))
    (approve-ai-proposals--remove (current-buffer) (plist-get proposal :id))
    (let ((left (length (approve-ai-proposals))))
      (message "Approve: proposal dropped%s"
               (if (> left 0) (format "; %d left" left) "")))))

;; The menus dim them where they can't run (decision D06), as on the
;; keys they remap (`approve-action-remapped').
(dolist (command '(approve-ai-accept-proposal approve-ai-edit-proposal approve-ai-drop-proposal))
  (put command 'approve-preflight #'approve-ai-proposals--preflight))

(defun approve-ai-proposals--in-region ()
  "Return the proposals drawn in the region, in buffer order."
  (let ((start (region-beginning))
        (end (region-end))
        (ids nil))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (when-let* ((section (approve-ai-proposals--section-at)))
          (cl-pushnew (oref section value) ids))
        (forward-line 1)))
    (delq nil (mapcar #'approve-ai-proposals--get (nreverse ids)))))

(defun approve-ai-proposals--of-file-at-point ()
  "Return the path of the diff's file at point, or nil."
  (let ((section (magit-current-section)))
    (while (and section (not (eq (oref section type) 'approve-file-section)))
      (setq section (oref section parent)))
    (and section (oref section value))))

(defun approve-ai-proposals--many ()
  "Return the proposals `approve-ai-accept-proposals' takes, with where.
The value is (PROPOSALS . WORDS): those of the region, else of the
file at point, else all of them; WORDS say which, \"on a.el\"."
  (cond ((use-region-p) (cons (approve-ai-proposals--in-region) "in the region"))
        ((when-let* ((path (approve-ai-proposals--of-file-at-point)))
           (cons (seq-filter (lambda (proposal) (equal (plist-get proposal :path) path))
                             (approve-ai-proposals))
                 (format "on %s" path))))
        (t (cons (approve-ai-proposals) "on this pull request"))))

;;;###autoload
(defun approve-ai-accept-proposals (proposals)
  "Accept PROPOSALS, comments an AI proposed, as they are (flow F25).
Interactively, those of the region, else of the diff's file at
point, else all, once you say yes.  Each is accepted as
`approve-ai-accept-proposal' accepts one, into your pending review,
but those on no file of the pull request, which would be published
at once: accept them one at a time.  No key runs it (decision D68):
accepting one at a time keeps each one read."
  (interactive
   (progn
     (unless (derived-mode-p 'approve-pr-mode)
       (user-error "Not in an Approve pull request buffer"))
     (pcase-let* ((`(,proposals . ,words) (approve-ai-proposals--many))
                  (proposals (seq-filter #'approve-ai-proposals--on-file-p proposals)))
       (unless proposals
         (user-error "No comment proposed %s to accept as it is" words))
       (deactivate-mark)
       (unless (y-or-n-p (format "Accept %s proposed %s, as they are, into your pending review? "
                                 (approve-ai-proposals--counted (length proposals)) words))
         (user-error "Nothing accepted"))
       (list proposals))))
  (let ((sent 0))
    (dolist (proposal proposals)
      (unless (or (not (approve-ai-proposals--on-file-p proposal))
                  (approve-ai-proposals--in-flight-p (plist-get proposal :id)))
        (approve-ai-proposals--send proposal)
        (cl-incf sent)))
    (message "Approve: accepting %s" (approve-ai-proposals--counted sent))))

;;; Moving from one to the next (]a, [a)

(defun approve-ai-proposals--places ()
  "Return the sections of the diff that may hold proposals, in order.
Those are the files with proposals and the group of those on no file."
  (when-let* ((proposals (approve-ai-proposals))
              (diff (and magit-root-section
                         (seq-find (lambda (section)
                                     (eq (oref section type) 'approve-diff-section))
                                   (oref magit-root-section children)))))
    (let ((paths (mapcar (lambda (proposal) (plist-get proposal :path)) proposals)))
      (seq-filter (lambda (section)
                    (pcase (oref section type)
                      ('approve-file-section (member (oref section value) paths))
                      ('approve-diff-annotations-section t)))
                  (oref diff children)))))

(defun approve-ai-proposals--next (forward)
  "Return the section of the next proposal, after point if FORWARD.
Files are expanded to find it; a file that turns out not to hold
one is collapsed again."
  (let* ((pos (point))
         (places (if forward
                     (seq-filter (lambda (section) (> (oref section end) pos))
                                 (approve-ai-proposals--places))
                   (reverse (seq-filter (lambda (section) (< (oref section start) pos))
                                        (approve-ai-proposals--places))))))
    (catch 'found
      (dolist (place places)
        (let ((hidden (oref place hidden))
              (sections nil))
          (when hidden
            (magit-section-show place))
          (magit-map-sections (lambda (section)
                                (when (eq (oref section type) 'approve-ai-proposal-section)
                                  (push section sections)))
                              place)
          (setq sections (nreverse sections))
          (when-let* ((section (if forward
                                   (seq-find (lambda (s) (> (oref s start) pos)) sections)
                                 (seq-find (lambda (s) (< (oref s start) pos))
                                           (reverse sections)))))
            (throw 'found section))
          (when hidden
            (magit-section-hide place))))
      nil)))

(defun approve-ai-proposals--rank (proposal files)
  "Return where the diff draws PROPOSAL, to sort by: (FILE LINE).
FILES is a hash table from the paths the diff shows to their rank,
from 1.  One on no file comes first, one on a file not shown last."
  (let ((file (gethash (plist-get proposal :path) files)))
    (cond
     ((not (approve-ai-proposals--on-file-p proposal)) (list 0 0))
     ((null file) (list most-positive-fixnum 0))
     (t
      (let* ((path (plist-get proposal :path))
             (hunks (approve-diff-parse (alist-get 'patch (approve-diff-file-entry path))))
             (range (and (plist-get proposal :quote)
                         (approve-ai-proposals-place path (plist-get proposal :quote) hunks)))
             (end (and range (cons (plist-get range :side) (plist-get range :line)))))
        (list file (or (and end (seq-position (mapcan (lambda (hunk)
                                                        (copy-sequence
                                                         (approve-diff-hunk-lines hunk)))
                                                      hunks)
                                              end
                                              (lambda (line end)
                                                (and (memq (car line) '(add del ctx))
                                                     (equal (approve-ai-proposals--end line)
                                                            end)))))
                       most-positive-fixnum)))))))

(defun approve-ai-proposals--in-order ()
  "Return the current buffer's proposals in the order the diff draws them."
  (let ((files (make-hash-table :test #'equal))
        (rank 0))
    (dolist (file (approve-sections-diff-files))
      (puthash (alist-get 'path file) (cl-incf rank) files))
    (mapcar #'cdr
            (sort (mapcar (lambda (proposal)
                            (cons (approve-ai-proposals--rank proposal files) proposal))
                          (approve-ai-proposals))
                  (lambda (a b)
                    (or (< (car (car a)) (car (car b)))
                        (and (= (car (car a)) (car (car b)))
                             (< (cadr (car a)) (cadr (car b))))))))))

(defun approve-ai-proposals--go (forward)
  "Move to the next proposal, or the previous one unless FORWARD."
  (unless (derived-mode-p 'approve-pr-mode)
    (user-error "Not in an Approve pull request buffer"))
  (unless (approve-ai-proposals)
    (user-error "No comment proposed here"))
  (let* ((section (or (approve-ai-proposals--next forward)
                      (user-error (if forward "No proposed comment after this"
                                    "No proposed comment before this"))))
         (proposal (approve-ai-proposals--get (oref section value)))
         (ordered (approve-ai-proposals--in-order))
         (index (or (seq-position ordered proposal #'eq) 0))
         (key (and (< (1+ index) (length ordered))
                   (approve-render-key 'approve-ai-next-proposal))))
    (approve-nav-goto section)
    (message "%s %s · %d of %d%s"
             (approve-icon 'ai 'approve-ai)
             (if (plist-get proposal :name)
                 (format "Proposed by %s" (plist-get proposal :name))
               "Proposed")
             (1+ index) (length ordered)
             (if key (format " · %s next" key) ""))))

;;;###autoload
(defun approve-ai-next-proposal ()
  "Move to the next comment an AI proposed, in the diff (decision D75)."
  (interactive)
  (approve-ai-proposals--go t))

;;;###autoload
(defun approve-ai-previous-proposal ()
  "Move to the previous comment an AI proposed, in the diff."
  (interactive)
  (approve-ai-proposals--go nil))

(provide 'approve-ai-proposals)

;;; approve-ai-proposals.el ends here
