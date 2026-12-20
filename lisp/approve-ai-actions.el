;;; approve-ai-actions.el --- The AI's actions, their prompts and the AI menu -*- lexical-binding: t; -*-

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

;; What one asks an AI about a pull request (decisions D68, D71).  An
;; action is a prompt, where it applies and where its answer goes, in
;; `approve-ai-actions'.  Approve ships none: the actions are the
;; user's.
;;
;;   (setopt approve-ai-actions
;;           '((tested :key "t" :label "Is this tested?"
;;                     :prompt "Which tests cover these lines?\n\n{lines}")))
;;
;; A prompt is a string whose slots, such as {lines} or {diff}, are
;; filled with the pull request as markdown (approve-text.el, decision
;; D69); `approve-ai-slots' holds them, and one may add one's own.
;; {question} reads a question in the minibuffer (decision D72), so an
;; action that asks about what is at point is a line:
;;
;;   (ask :label "Ask about this" :prompt "{question}\n\n{at-point}")
;;
;; Where an action applies follows from its slots: one with {lines}
;; on lines of the diff, one with {thread} on a thread, one with the
;; pull request's slots alone anywhere; :when says otherwise.  Its
;; answer goes to an output of `approve-ai-outputs', a buffer of its
;; own by default, or to a function.  Some repositories may have
;; actions of their own (`approve-ai-actions-by-repository').
;;
;; I (`approve-ai-menu') opens the menu of the actions, those that
;; don't apply at point dimmed; `approve-ai-run-action' runs one by
;; name.  -e in the menu, or C-u, shows the prompt to edit before it
;; goes.
;;
;; An action whose :when names kinds of input is a draft (decision
;; D73): C-c C-g in such an input runs it (approve-ai-draft.el), and
;; its answer becomes the input's text, the `input' output.  {text}
;; is what the input says:
;;
;;   (body :when review-body
;;         :prompt "Sum up my comments:\n\n{pending-review}\n\n{text}")
;;
;; An action with :auto runs on its own, once for each head commit
;; of a pull request, when it has loaded (decision D74): with the
;; `section' output, a summary after the description, or with the
;; `order' output, the diff's files in the order the AI names them.
;;
;; The `proposals' output puts the comments an AI proposes under their
;; lines in the diff, to accept or drop (approve-ai-proposals.el,
;; decision D75); {comment-format} tells the AI how to write them:
;;
;;   (review :label "Review" :output proposals
;;           :prompt "Review this diff.\n\n{diff}\n\n{comment-format}")
;;
;; Layer rules: an AI module, at the top (docs/architecture.org,
;; "Layers").  It reads the store through approve-text.el, point
;; through approve-context.el and approve-nav.el, and asks the AI
;; through approve-ai.el alone.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'approve-faces)
(require 'approve-log)
(require 'approve-model)
(require 'approve-context)
(require 'approve-pr)
(require 'approve-text)
(require 'approve-nav)
(require 'approve-commands)
(require 'approve-input)
(require 'approve-ai)
(require 'approve-ai-buffer)

;; The outputs of their own modules, loaded when an answer first goes there.
(autoload 'approve-ai-draft-output "approve-ai-draft")
(autoload 'approve-ai-section-output "approve-ai-section")
(autoload 'approve-ai-order-output "approve-ai-order")
(autoload 'approve-ai-proposals-output "approve-ai-proposals")
(autoload 'approve-ai-slot-comment-format "approve-ai-proposals")

;;; Options

(defcustom approve-ai-actions nil
  "What one asks the AI, in the AI menu or in an input: (NAME . PROPERTIES).
NAME is a symbol.  PROPERTIES is a plist:

  :label   what the menu calls it, and the header line while it
           runs, such as \"Is this tested?\"
  :prompt  what is sent: a string whose slots, such as {lines},
           are filled (`approve-ai-slots'); or a function of the
           place at point (`approve-ai-here') that returns such a
           string; or a variable that holds either
  :key     its key in the menu, a string; by default the first
           letter of its label that no other action has.  k and -e
           are the menu's own
  :when    where it applies, when its slots don't say: a list of
           `lines', `hunk', `file' and `thread', to apply on any of
           them, or a function of the place at point that returns
           non-nil where it applies.  By default it applies where
           its prompt's slots can be filled: with {thread} on a
           thread, with the pull request's slots alone anywhere.
           Kinds of input (`approve-ai-input-kinds'), such as
           `review-body' or (reply comment), make it a draft:
           \\<approve-input-mode-map>\\[approve-ai-draft] runs it in such an input
  :output  where the answer goes: a name in `approve-ai-outputs',
           `buffer' by default, or a function as they are.  A
           draft's is `input': the answer becomes the input's text
  :system  the instructions, in place of `approve-ai-system-prompt':
           a string with slots, a function or a variable, as :prompt
  :edit    non-nil to show the prompt to edit before it goes, always
  :auto    non-nil to run it on its own, once for each head commit
           of a pull request: when it has loaded, and again when
           \\<approve-pr-mode-map>\\[approve-pr-refresh] loads a new head.  Only an action that applies
           anywhere and asks no {question}, only when no request
           runs, and without the prompt to edit (decision D74)

Approve ships none: they are yours (decisions D71, D73, D74, D75).  To
ask whether the lines at point are tested, to draft the review's
body from your comments, to sum up each pull request as it loads,
and to have comments proposed under their lines:

  (setopt approve-ai-actions
          \\='((tested :key \"t\" :label \"Is this tested?\"
                     :prompt \"Which tests cover these lines?\\n\\n{lines}\")
            (body :label \"Draft the body\" :when review-body
                  :prompt \"Sum up my comments:\\n\\n{pending-review}\")
            (summary :key \"s\" :label \"Summary\" :output section :auto t
                     :prompt \"Sum up this pull request:\\n\\n{pull-request}\")
            (review :key \"r\" :label \"Review\" :output proposals
                    :prompt \"Review this diff.\\n\\n{diff}\\n\\n{comment-format}\")))"
  :type '(alist :key-type (symbol :tag "Name")
                :value-type (plist :key-type symbol :value-type sexp
                                   :options ((:label string)
                                             (:prompt (choice string function variable))
                                             (:key string)
                                             (:when sexp)
                                             (:output (choice symbol function))
                                             (:system (choice string function variable))
                                             (:edit boolean)
                                             (:auto boolean))))
  :group 'approve-ai)

(defcustom approve-ai-actions-by-repository nil
  "Actions for some repositories: an alist of (REGEXP . ACTIONS).
In a pull request of a repository whose \"OWNER/NAME\" a REGEXP
matches, ignoring case, its ACTIONS join `approve-ai-actions', in
order; each REGEXP that matches adds its own.  They are entries of
the same form.  One with the name of an action there changes it: its
properties win and the others stay, and :hidden non-nil leaves the
action out.  To use another prompt for one organization's pull
requests:

  (setopt approve-ai-actions-by-repository
          \\='((\"^my-org/\" (review :prompt my-org-review-prompt))))"
  :type '(alist :key-type (regexp :tag "Repository")
                :value-type (alist :key-type (symbol :tag "Name")
                                   :value-type (plist :key-type symbol :value-type sexp)))
  :group 'approve-ai)

(defcustom approve-ai-slots
  '((title approve-text-title)
    (header approve-text-header)
    (description approve-text-description)
    (diff approve-text-diff)
    (open-threads approve-text-open-threads)
    (pending-review approve-text-pending-review)
    (commits approve-text-commits)
    (failing-checks approve-text-failing-checks)
    (pull-request approve-text-pull-request)
    (question approve-ai-slot-question)
    (comment-format approve-ai-slot-comment-format)
    (text approve-ai-slot-text input)
    (at-point approve-ai-slot-at-point point)
    (lines approve-text-lines lines)
    (hunk approve-ai-slot-hunk hunk)
    (file approve-text-file file)
    (thread approve-text-thread thread))
  "The slots of a prompt: (NAME FUNCTION [THING]).
{NAME} in a prompt is replaced with the markdown FUNCTION returns,
called in the pull request's buffer as the action starts; a slot
that isn't here stays as it is.  With no THING, FUNCTION reads the
pull request and is called with no argument.  With one, it is called
with that thing at point, and the action applies only where there is
one:

  `lines'   the lines of a region of the diff, or the line at point,
            a range as `approve-text-lines' takes it
  `hunk'    the hunk, (PATH . HEADER)
  `file'    the changed file's path
  `thread'  the thread's id
  `point'   the place at point (`approve-ai-here'): it applies
            anywhere
  `input'   the input a draft is for (`approve-ai-draft-here'),
            a plist: :kind, :text and :prompt among others

The pull request's slots are its {title}, its {header} (title,
author, branches, size and link), {description}, {diff} (the files
the diff shows, in its order), {open-threads}, your
{pending-review}, {commits}, {failing-checks}, and {pull-request},
the parts of `approve-text-parts'.  {question} is read in the
minibuffer as the action starts (decision D72).  {comment-format}
says how to write the comments the `proposals' output puts under
their lines (`approve-ai-proposals-format', decision D75).  {text}
is what an input says, which a draft replaces: its region's, else
all of it (decision D73).  At point: {lines}, {hunk}, {file},
{thread}, and {at-point}, what \\<approve-pr-mode-map>\\[approve-copy-markdown] copies, or in an
input what it is on.

A FUNCTION may read anything.  A slot of your review guidelines,
read from a file each time a prompt has it:

  (defun my-approve-guidelines ()
    (with-temp-buffer
      (insert-file-contents \"~/review-guidelines.md\")
      (buffer-string)))
  (add-to-list \\='approve-ai-slots \\='(guidelines my-approve-guidelines))"
  :type '(repeat (list (symbol :tag "Name")
                       (function :tag "Function")
                       (choice :tag "Needs" :value nil
                               (const :tag "The pull request alone" nil)
                               (const :tag "Lines" lines)
                               (const :tag "A hunk" hunk)
                               (const :tag "A changed file" file)
                               (const :tag "A thread" thread)
                               (const :tag "Whatever is at point" point)
                               (const :tag "An input" input))))
  :group 'approve-ai)

(defcustom approve-ai-outputs
  '((buffer . approve-ai-buffer-output)
    (input . approve-ai-draft-output)
    (section . approve-ai-section-output)
    (order . approve-ai-order-output)
    (proposals . approve-ai-proposals-output))
  "Where an action's answer goes: an alist of (NAME . FUNCTION).
An action names one in its :output (`approve-ai-actions').  FUNCTION
is called in the pull request's buffer as the request goes, with a
plist: :action, the action's name; :label; :prompt, as it is sent;
:here, the place at point (`approve-ai-here'); :about, that place in
words when the action acts on it, such as \"Line a.el:42\", else nil;
:slots, the texts the prompt's slots were filled with, an alist of
\(NAME . TEXT); :name, the AI's (`approve-ai-backend-name').  It
returns the callbacks of the answer, a plist; each is optional, and
each is called in the pull request's buffer:

  :on-text   with each piece of the answer as it comes
  :on-done   with the whole answer
  :on-error  with what failed
  :on-stop   with nil, when it is stopped

None of them sends anything to GitHub (decision D68).  `buffer'
shows the answer in a buffer of its own; `input' makes it the text
of the input a draft is for (decision D73); `section' shows it in a
section of the PR buffer, after the description, and `order' puts
the diff's files in the order it names them (decision D74);
`proposals' puts the comments it proposes under their lines in the
diff, to accept or drop (decision D75).  To copy it when it is done:

  (defun my-approve-ai-copy (_start)
    (list :on-done (lambda (answer) (kill-new answer))))
  (add-to-list \\='approve-ai-outputs \\='(copy . my-approve-ai-copy))"
  :type '(alist :key-type (symbol :tag "Name") :value-type (function :tag "Function"))
  :group 'approve-ai)

;;; The place at point

(defconst approve-ai--things '(lines hunk file thread)
  "The things at point an action can apply on.")

(defvar approve-ai-input-kinds
  '((review-body . "the review's body")
    (comment . "a comment")
    (reply . "a reply")
    (edit . "an edited comment")
    (conversation . "a conversation comment")
    (title . "the title")
    (description . "the description")
    (merge-message . "a merge's message")
    (auto-merge-message . "an auto-merge's message")
    (close-comment . "a closing comment")
    (reopen-comment . "a reopening comment")
    (commit-suggestions . "a commit of suggestions"))
  "The kinds of input a draft can be for, each with its words: (KIND . WORDS).
A KIND is what `approve-input-purpose' says: the first element of
the input's target.  An action's :when names them to draft in such
inputs (`approve-ai-actions', decision D73).")

(defun approve-ai-input-words (kind)
  "Return KIND, a kind of input, in words, such as \"the review's body\"."
  (or (alist-get kind approve-ai-input-kinds)
      (if kind (format "a %s" kind) "this text")))

(defun approve-ai--where-kinds (where)
  "Return the kinds of input WHERE, an action's :when, names."
  (seq-filter (lambda (kind) (assq kind approve-ai-input-kinds))
              (cond ((and where (symbolp where)) (list where))
                    ((and (consp where) (not (functionp where))) where))))

(defun approve-ai--thing-key (thing)
  "Return the key of THING in a place at point, such as :lines."
  (intern (concat ":" (symbol-name thing))))

(defun approve-ai-here ()
  "Return the place at point, which an action reads: a plist.
:context is `approve-context-at-point''s.  The others are there when
point is on them: :lines, a range of diff lines (a region's, or the
line at point); :hunk, (PATH . HEADER); :file, the changed file's
path; :thread, the thread's id."
  (let* ((context (approve-context-at-point))
         (kind (plist-get context :kind))
         (file (or (approve-nav-file-at-point)
                   (and (memq kind '(line lines thread)) (plist-get context :path))))
         (hunk (approve-nav-hunk-at-point))
         (thread (approve-nav-thread-at-point context)))
    (append (list :context context)
            (and (memq kind '(line lines)) (list :lines context))
            (and hunk (list :hunk hunk))
            (and file (list :file file))
            (and thread (list :thread thread)))))

(defun approve-ai--here-words (here)
  "Return what is at HERE, in words for a heading, or nil.
The most precise thing: \"Lines a.el:41–42\", \"The thread on
a.el:40\", \"A hunk of a.el\", or the file's path.  In an input, what
its header line says it is for."
  (let ((context (plist-get here :context))
        (lines (plist-get here :lines))
        (input (plist-get here :input)))
    (cond (input
           (or (plist-get input :prompt)
               (let ((words (approve-ai-input-words (plist-get input :kind))))
                 (concat (upcase (substring words 0 1)) (substring words 1)))))
          ((plist-get here :thread)
           (if (plist-get context :path)
               (concat "The thread on " (approve-commands-location context))
             "The thread"))
          (lines
           (concat (if (and (plist-get lines :start-line)
                            (not (and (eql (plist-get lines :start-line) (plist-get lines :line))
                                      (equal (plist-get lines :start-side)
                                             (plist-get lines :side)))))
                       "Lines "
                     "Line ")
                   (approve-commands-location lines)))
          ((plist-get here :hunk)
           (format "A hunk of %s" (car (plist-get here :hunk))))
          ((plist-get here :file)))))

(defun approve-ai--thing-words (thing)
  "Return THING, a thing at point an action needs, in words."
  (pcase thing
    ('lines "lines of the diff")
    ('hunk "a hunk")
    ('file "a changed file")
    ('thread "a thread")
    ('input "an input")
    (_ (symbol-name thing))))

;;; Slots and prompts

(defconst approve-ai--slot-regexp "{\\([a-z][a-z0-9-]*\\)}"
  "A slot in a prompt: {name}.")

(defun approve-ai-slot-at-point (here)
  "Return what is at HERE, the place at point, as markdown; for {at-point}.
It is what \\[approve-copy-markdown] copies there: the lines of a
region of the diff, a thread, a hunk, a changed file's diff, else
the pull request.  It reads HERE alone, not point, so an action runs
again on the place it ran on.  In an input, it is what the input is
on: its lines, its thread, its file, else the pull request."
  (let* ((context (plist-get here :context))
         (kind (plist-get context :kind)))
    (cond ((plist-get here :input)
           (cond ((plist-get here :lines) (approve-text-lines (plist-get here :lines)))
                 ((plist-get here :thread) (approve-text-thread (plist-get here :thread)))
                 ((plist-get here :file) (approve-text-file (plist-get here :file)))
                 (t (approve-text-pull-request))))
          ((eq kind 'lines) (approve-text-lines context))
          ((plist-get here :thread) (approve-text-thread (plist-get here :thread)))
          ((plist-get here :hunk) (approve-ai-slot-hunk (plist-get here :hunk)))
          ((eq kind 'file) (approve-text-file (plist-get context :path)))
          (t (approve-text-pull-request)))))

(defvar approve-ai-question-history nil
  "The questions asked of the AI, for {question}.")

(defun approve-ai-slot-question ()
  "Read a question in the minibuffer, for {question}.
The questions asked before are its history.  An empty one asks
nothing: it signals a `user-error'."
  (let ((question (string-trim
                   (approve-input-with-submit-key
                     (read-string (format "Ask %s: " (or (approve-ai-backend-name) "the AI"))
                                  nil 'approve-ai-question-history)))))
    (when (string-empty-p question)
      (user-error "No question asked"))
    question))

(defun approve-ai-slot-text (input)
  "Return what INPUT says, the text a draft replaces; for {text}.
INPUT is the input of `approve-ai-draft-here'."
  (plist-get input :text))

(defun approve-ai-slot-hunk (hunk)
  "Return HUNK, (PATH . HEADER), as a patch in markdown; for {hunk}."
  (approve-text-hunk (car hunk) (cdr hunk)))

(defun approve-ai--slots-in (template)
  "Return the entries of `approve-ai-slots' that TEMPLATE has, in order."
  (let ((case-fold-search nil)
        (start 0)
        (found nil))
    (while (string-match approve-ai--slot-regexp template start)
      (when-let* ((slot (assq (intern (match-string 1 template)) approve-ai-slots)))
        (cl-pushnew slot found :test #'eq))
      (setq start (match-end 0)))
    (nreverse found)))

(defun approve-ai--slot-value (slot here)
  "Return the text of SLOT, an entry of `approve-ai-slots', at HERE.
Signal a `user-error' when it needs a thing HERE hasn't."
  (pcase-let ((`(,name ,function ,thing) slot))
    (or (cond ((null thing) (funcall function))
              ((eq thing 'point) (funcall function here))
              (t (funcall function
                          (or (plist-get here (approve-ai--thing-key thing))
                              (user-error "Nothing for {%s} here: it needs %s"
                                          name (approve-ai--thing-words thing))))))
        "")))

(defun approve-ai-fill (template here)
  "Return TEMPLATE with its slots filled for HERE, the place at point.
Each slot of `approve-ai-slots' in it, {name}, is replaced with its
text, computed once; anything else in braces stays.  The texts put in
are not read again for slots."
  (car (approve-ai--fill template here nil)))

(defun approve-ai--fill (template here texts)
  "Fill TEMPLATE's slots for HERE; return (TEXT . TEXTS).
TEXTS is an alist of (NAME . TEXT), the slots filled already, which
are not computed again; the TEXTS returned has those of TEMPLATE
too.  See `approve-ai-fill'."
  (let ((case-fold-search nil)
        (start 0)
        (parts nil))
    (while (string-match approve-ai--slot-regexp template start)
      (let* ((from (match-beginning 0))
             (to (match-end 0))
             (name (intern (match-string 1 template)))
             (slot (assq name approve-ai-slots)))
        (push (substring template start from) parts)
        (push (cond ((not slot) (substring template from to))
                    ((assq name texts) (alist-get name texts))
                    (t (let ((text (approve-ai--slot-value slot here)))
                         (push (cons name text) texts)
                         text)))
              parts)
        (setq start to)))
    (push (substring template start) parts)
    (cons (apply #'concat (nreverse parts)) texts)))

(defun approve-ai--template (value)
  "Return VALUE, an action's :prompt or :system, as a string or a function.
A variable gives its value."
  (if (and value (symbolp value) (boundp value) (not (functionp value)))
      (symbol-value value)
    value))

(defun approve-ai--text (value here &optional texts)
  "Return VALUE, an action's :prompt or :system, as text for HERE.
The value is (TEXT . TEXTS): TEXT is nil when VALUE gives none.  A
function is called with HERE; a string, or what the function
returns, has its slots filled.  TEXTS, the slots filled already, are
used again, and returned with those filled now (`approve-ai--fill')."
  (let ((template (approve-ai--template value)))
    (when (functionp template)
      (setq template (funcall template here)))
    (if (stringp template)
        (approve-ai--fill template here texts)
      (cons nil texts))))

;;; Actions

(defun approve-ai--repository ()
  "Return the current buffer's repository, \"OWNER/NAME\"."
  (format "%s/%s" (approve-model-meta :owner) (approve-model-meta :repo)))

(defun approve-ai-actions-here ()
  "Return the actions of the current buffer's pull request, in order.
They are those of `approve-ai-actions', changed and added to by
`approve-ai-actions-by-repository'.  Each is a plist, its name in
:name, its :label its name's when it has none, and its :key the one
the menu gives it."
  (let ((actions (mapcar (lambda (entry) (cons (car entry) (cdr entry)))
                         approve-ai-actions))
        (repository (approve-ai--repository)))
    (pcase-dolist (`(,regexp . ,more) approve-ai-actions-by-repository)
      (when (let ((case-fold-search t))
              (string-match-p regexp repository))
        (pcase-dolist (`(,name . ,properties) more)
          (if-let* ((old (assq name actions)))
              (setcdr old (append properties (cdr old)))
            (setq actions (append actions (list (cons name properties))))))))
    (approve-ai--keys
     (delq nil (mapcar (lambda (entry)
                         (let ((properties (cdr entry)))
                           (unless (plist-get properties :hidden)
                             (append (list :name (car entry)
                                           :label (or (plist-get properties :label)
                                                      (symbol-name (car entry))))
                                     properties))))
                       actions)))))

(defun approve-ai--keys (actions)
  "Return ACTIONS, each with a :key: its own, or a free letter of its label.
That is the first letter or digit of the label that neither another
action's key nor the menu's own k is, else the first free one.  A
draft, which the menu doesn't show, gets none."
  (let ((taken (cons "k" (delq nil (mapcar (lambda (action) (plist-get action :key))
                                           actions)))))
    (mapcar (lambda (action)
              (if (or (plist-get action :key) (approve-ai-input-action-p action))
                  action
                (let ((key (seq-find (lambda (key) (not (member key taken)))
                                     (mapcar #'string
                                             (concat (seq-filter (lambda (char)
                                                                   (or (<= ?a char ?z) (<= ?0 char ?9)))
                                                                 (downcase (plist-get action :label)))
                                                     "abcdefghijlmnopqrstuvwxyz0123456789")))))
                  (push key taken)
                  (append (list :key key) action))))
            actions)))

(defun approve-ai--action (name)
  "Return the action NAME of the current buffer's pull request, or nil."
  (seq-find (lambda (action) (eq (plist-get action :name) name))
            (approve-ai-actions-here)))

(defun approve-ai--needs (action)
  "Return the things at point ACTION's prompt needs, from its slots.
A list of `lines', `hunk', `file', `thread', `point' and `input'; nil
for a prompt that reads the pull request alone, or that is a
function."
  (let ((template (approve-ai--template (plist-get action :prompt))))
    (and (stringp template)
         (delete-dups (delq nil (mapcar (lambda (slot) (nth 2 slot))
                                        (approve-ai--slots-in template)))))))

(defun approve-ai-action-at-point-p (action)
  "Return non-nil if ACTION acts on what is at point, not on the pull request.
That is one with a :when, or whose prompt has a slot of a thing at
point; the AI menu shows it under what is at point."
  (or (plist-get action :when) (approve-ai--needs action)))

(defun approve-ai-input-action-p (action)
  "Return non-nil if ACTION is a draft, for input buffers (decision D73).
That is one whose :when names kinds of input
\(`approve-ai-input-kinds'), whose :output is `input', or whose
prompt has {text}.  `approve-ai-draft' runs it in an input; the AI
menu leaves it out."
  (or (approve-ai--where-kinds (plist-get action :when))
      (eq (plist-get action :output) 'input)
      (memq 'input (approve-ai--needs action))))

(defun approve-ai-action-applies-p (action here)
  "Return non-nil if ACTION applies at HERE, a place at point.
Its :when says where (`approve-ai-actions'); without one, it applies
where its prompt's slots can be filled.  A draft applies only in an
input (HERE has :input), of a kind its :when names, else in any;
other actions never do."
  (let ((where (plist-get action :when))
        (input (plist-get here :input)))
    (cond ((xor input (approve-ai-input-action-p action))
           nil)
          ((approve-ai--where-kinds where)
           (memq (plist-get input :kind) (approve-ai--where-kinds where)))
          ((and where (symbolp where) (memq where approve-ai--things))
           (plist-get here (approve-ai--thing-key where)))
          ((functionp where) (funcall where here))
          ((consp where)
           (seq-some (lambda (thing) (plist-get here (approve-ai--thing-key thing))) where))
          (t (seq-every-p (lambda (thing)
                            (or (eq thing 'point)
                                (plist-get here (approve-ai--thing-key thing))))
                          (approve-ai--needs action))))))

(defun approve-ai--why-not (action &optional here)
  "Return why ACTION doesn't apply at HERE, the place at point, a sentence."
  (let* ((where (plist-get action :when))
         (kinds (approve-ai--where-kinds where))
         (things (cond ((and where (symbolp where) (memq where approve-ai--things)) (list where))
                       ((functionp where) nil)
                       ((consp where) where)
                       (t (remq 'point (approve-ai--needs action))))))
    (cond ((and (approve-ai-input-action-p action) (not (plist-get here :input)))
           (format "%s drafts the text of an input: %s there"
                   (plist-get action :label)
                   (or (approve-render-key 'approve-ai-draft) "C-c C-g")))
          (kinds
           (format "%s drafts %s" (plist-get action :label)
                   (mapconcat #'approve-ai-input-words kinds " or ")))
          ((and things (not (plist-get here :input)))
           (format "%s applies on %s" (plist-get action :label)
                   (mapconcat #'approve-ai--thing-words things
                              (if (consp where) " or " " and "))))
          (t (format "%s doesn't apply here" (plist-get action :label))))))

(defun approve-ai--output (action)
  "Return the function of ACTION's output (`approve-ai-outputs').
A draft's is `input' by default, another's `buffer'."
  (let ((output (or (plist-get action :output)
                    (if (approve-ai-input-action-p action) 'input 'buffer))))
    (cond ((and (symbolp output) (assq output approve-ai-outputs))
           (alist-get output approve-ai-outputs))
          ((functionp output) output)
          (t (user-error "No output %s: see `approve-ai-outputs'" output)))))

;;; Running an action

(defun approve-ai--check ()
  "Signal a `user-error' unless an action can run in the current buffer.
It runs in a pull request's buffer, once the pull request has
loaded, with an AI set."
  (unless (derived-mode-p 'approve-pr-mode)
    (user-error "Not in an Approve pull request buffer"))
  (unless approve-ai-backend
    (user-error "No AI is set: see `approve-ai-backend'"))
  (unless (approve-model-root-ref)
    (user-error "Wait until the pull request has loaded")))

(defun approve-ai--send (action here prompt system texts)
  "Ask the AI PROMPT, with SYSTEM, for ACTION at HERE; non-nil if it went.
The answer goes to ACTION's output.  TEXTS are the texts of the
prompt's slots, an alist of (NAME . TEXT), which the output gets."
  (let* ((label (plist-get action :label))
         (callbacks (funcall (approve-ai--output action)
                             (list :action (plist-get action :name) :label label
                                   :prompt prompt :here here
                                   :about (and (approve-ai-action-at-point-p action)
                                               (approve-ai--here-words here))
                                   :slots texts
                                   :name (approve-ai-backend-name)))))
    (or (approve-ai-request prompt :label label :system system
                            :on-text (plist-get callbacks :on-text)
                            :on-done (plist-get callbacks :on-done)
                            :on-error (plist-get callbacks :on-error)
                            :on-stop (plist-get callbacks :on-stop))
        (when-let* ((on-stop (plist-get callbacks :on-stop)))
          (funcall on-stop nil)
          nil))))

(defun approve-ai--edit (action here prompt system texts)
  "Show PROMPT of ACTION to edit; sending it asks the AI, with SYSTEM.
HERE is the place it was filled for, and TEXTS its slots' texts."
  (let ((name (or (approve-ai-backend-name) "the AI")))
    (approve-input-read
     :prompt (format "Prompt: %s" (plist-get action :label))
     :context (format "to %s" name)
     :name (format "AI prompt %s" (plist-get action :name))
     :initial prompt
     :commit-label (format "send to %s" name)
     :on-commit (lambda (text) (approve-ai--send action here text system texts)))))

(defun approve-ai--read-action ()
  "Read the name of an action that applies at point."
  (approve-ai--check)
  (let* ((here (approve-ai-here))
         (all (approve-ai-actions-here))
         (actions (seq-filter (lambda (action) (approve-ai-action-applies-p action here)) all))
         (choices (mapcar (lambda (action)
                            (cons (plist-get action :label) (plist-get action :name)))
                          actions)))
    (unless all
      (user-error "No AI actions: see `approve-ai-actions'"))
    (unless actions
      (user-error "No AI action applies here"))
    (cdr (assoc (approve-input-with-submit-key
                  (completing-read "AI action: " choices nil t))
                choices))))

(defun approve-ai-input-actions (here)
  "Return the drafts of the current buffer's pull request that apply at HERE.
HERE is an input's place (`approve-ai-draft-here'); they are the
actions `approve-ai-draft' chooses from, in order."
  (seq-filter (lambda (action) (approve-ai-action-applies-p action here))
              (approve-ai-actions-here)))

;;;###autoload
(defun approve-ai-run-action (name &optional edit here)
  "Run the AI action NAME on what is at point, in a pull request's buffer.
NAME is the symbol of an action of `approve-ai-actions'.  Its prompt
is filled for the place at point and sent; the answer goes to its
output.  Interactively, read which action, among those that apply
here.  With EDIT, interactively the prefix argument, or when the
action has :edit, the prompt shows first in an input buffer, to
edit; \\<approve-input-mode-map>\\[approve-input-commit] sends it.  HERE, a place
`approve-ai-here' returned, runs it there instead of at point: an
answer's buffer asks again so (decision D72), and an input drafts
so, with its own place (`approve-ai-draft-here', decision D73)."
  (interactive (list (approve-ai--read-action) current-prefix-arg))
  (approve-ai--check)
  (let* ((action (or (approve-ai--action name)
                     (user-error "No AI action %s: see `approve-ai-actions'" name)))
         (at-point (null here))
         (here (or here (approve-ai-here))))
    (unless (approve-ai-action-applies-p action here)
      (user-error "%s" (approve-ai--why-not action here)))
    (when (approve-ai--make-way (plist-get action :label))
      (pcase-let* ((`(,prompt . ,texts) (approve-ai--text (plist-get action :prompt) here))
                   (`(,system . ,texts) (approve-ai--text (plist-get action :system) here texts)))
        (unless prompt
          (user-error "The AI action %s has no prompt" name))
        (when (and at-point (use-region-p))
          (deactivate-mark))
        (if (or edit (plist-get action :edit))
            (approve-ai--edit action here prompt system texts)
          (approve-ai--send action here prompt system texts))))))

;;; Actions that run on their own (:auto)

(defconst approve-ai--auto-place '(:context nil)
  "The place an :auto action runs on: none at point, the pull request.")

(defun approve-ai--asks-p (action)
  "Return non-nil if ACTION's prompt or instructions ask a {question}."
  (seq-some (lambda (value)
              (let ((template (approve-ai--template value)))
                (and (stringp template)
                     (assq 'question (approve-ai--slots-in template)))))
            (list (plist-get action :prompt) (plist-get action :system))))

(defun approve-ai-auto-p (action)
  "Return non-nil if ACTION runs on its own (decision D74).
That is one with :auto that applies anywhere, the pull request, and
asks no {question}."
  (and (plist-get action :auto)
       (approve-ai-action-applies-p action approve-ai--auto-place)
       (not (approve-ai--asks-p action))))

(defun approve-ai-run-auto ()
  "Run the next action that runs on its own and hasn't for this head.
Those are the actions of `approve-ai-actions' with :auto
\(`approve-ai-auto-p'), each once for each head commit of the pull
request, in their order, one at a time (decision D74).  It does
nothing until the pull request has loaded, without an AI, or while
a request runs: a later redraw tries again.  A failure is logged.
For `approve-pr-redraw-hook', where approve.el puts it."
  (when (and (derived-mode-p 'approve-pr-mode)
             approve-ai-backend
             (approve-model-root-ref)
             (not (approve-pr-loading-p))
             (not (approve-session-get :fatal))
             (not (approve-ai-running)))
    (when-let* ((head (approve-pr-field 'headRefOid))
                (action (seq-find (lambda (action)
                                    (and (approve-ai-auto-p action)
                                         (not (equal (approve-session-map-get
                                                      :ai-auto (plist-get action :name))
                                                     head))))
                                  (approve-ai-actions-here))))
      (approve-session-map-put :ai-auto (plist-get action :name) head)
      (condition-case-unless-debug err
          (pcase-let* ((here approve-ai--auto-place)
                       (`(,prompt . ,texts) (approve-ai--text (plist-get action :prompt) here))
                       (`(,system . ,texts) (approve-ai--text (plist-get action :system)
                                                              here texts)))
            (when prompt
              (approve-ai--send action here prompt system texts)))
        (error
         (approve-log-condition (format "The AI action %s, on its own" (plist-get action :name))
                                err))))))

(defun approve-ai--menu-edit-p ()
  "Return non-nil if the AI menu's -e is on, for the action run from it."
  (and (eq transient-current-command 'approve-ai-menu)
       (member "--edit" (transient-args 'approve-ai-menu))
       t))

(defun approve-ai-action-command (name)
  "Return a command that runs the AI action NAME, to bind to a key.
It is `approve-ai-action-NAME'.  With a prefix argument, or -e in
the AI menu, it shows the prompt to edit first.

  (keymap-set approve-pr-mode-map \"C-c t\"
              (approve-ai-action-command \\='tested))"
  (let ((command (intern (format "approve-ai-action-%s" name))))
    (defalias command
      (lambda (&optional edit)
        (interactive (list (or current-prefix-arg (approve-ai--menu-edit-p))))
        (approve-ai-run-action name edit))
      (format "Run the AI action `%s' of `approve-ai-actions'.
With a prefix argument EDIT, show its prompt to edit first." name))
    command))

;;; The AI menu (I)

(defvar approve-ai--menu-here nil
  "The place at point when the AI menu opened, which its suffixes read.")

(defun approve-ai--menu-heading ()
  "Return the heading of the AI menu: the pull request, and which AI."
  (concat (propertize "AI" 'face 'transient-heading) "  "
          (propertize (string-trim-right
                       (format "#%s %s" (approve-model-meta :number)
                               (truncate-string-to-width
                                (or (approve-pr-field 'title) "") 50 nil nil "…")))
                      'face 'approve-title)
          (if-let* ((name (approve-ai-backend-name)))
              (concat "  " (propertize (format "via %s" name) 'face 'approve-dim))
            "")))

(defun approve-ai--at-point-heading ()
  "Return the heading of the AI menu's actions on what is at point."
  (propertize (or (approve-ai--here-words approve-ai--menu-here) "At point")
              'face 'transient-heading))

(defun approve-ai--menu-suffixes (at-point)
  "Return the AI menu's suffixes, of the actions at point when AT-POINT.
Else those of the actions on the pull request.  An action that
doesn't apply at point is dimmed; drafts are left out (decision D73).
With no action at all, the first group says where they go."
  (let ((actions (seq-remove #'approve-ai-input-action-p (approve-ai-actions-here))))
    (transient-parse-suffixes
     'approve-ai-menu
     (if (and at-point (null actions))
         '((:info "No actions yet: `approve-ai-actions' holds yours"))
       (mapcar (lambda (action)
                 (list (plist-get action :key) (plist-get action :label)
                       (approve-ai-action-command (plist-get action :name))
                       :inapt-if (lambda ()
                                   (not (approve-ai-action-applies-p action approve-ai--menu-here)))))
               (seq-filter (lambda (action)
                             (eq (and (approve-ai-action-at-point-p action) t) at-point))
                           actions))))))

;;;###autoload (autoload 'approve-ai-menu "approve-ai-actions" nil t)
(transient-define-prefix approve-ai-menu ()
  "The AI's actions on what is at point, or on the pull request (D71).
They are those of `approve-ai-actions'; one that doesn't apply at
point is dimmed.  -e shows the prompt to edit before it goes.  k
stops the request that runs for the pull request."
  [:description approve-ai--menu-heading
   [:description approve-ai--at-point-heading
    :class transient-column
    :setup-children (lambda (_) (approve-ai--menu-suffixes t))]
   ["The pull request"
    :class transient-column
    :setup-children (lambda (_) (approve-ai--menu-suffixes nil))]]
  [["Request"
    ("k" "Stop" approve-ai-stop :inapt-if-not approve-ai-running)]
   ["Options"
    ("-e" "Edit the prompt first" "--edit")]]
  (interactive)
  (approve-ai--check)
  (setq approve-ai--menu-here (approve-ai-here))
  (transient-setup 'approve-ai-menu))

(provide 'approve-ai-actions)

;;; approve-ai-actions.el ends here
