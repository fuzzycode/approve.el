;;; approve-input.el --- Buffers to write comments in -*- lexical-binding: t; -*-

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

;; `approve-input-read' opens a buffer below the current one, to write
;; a comment, a reply, a review body, a description or a title in
;; (docs/ui.org, "Comment input buffer"; docs/architecture.org, "Input
;; buffers").  The text is markdown, in `approve-input-mode', derived
;; from `gfm-mode' (decision D11).  C-c C-c hands it to the command
;; that opened the buffer; C-c C-k aborts.
;;
;;   (approve-input-read
;;    :prompt "Reply to bob on a.el:42" :context "pending review"
;;    :target '(reply "PRRT_1") :name "reply a.el:42"
;;    :on-commit (lambda (text) (message "Sending %s" text)))
;;
;; - A target names what the text is for.  Text that was aborted, or
;;   sent and not confirmed by GitHub yet, stays as a draft under its
;;   target in the session of the buffer the input was opened from
;;   (:drafts), and opening the same target again starts from it.  The
;;   command that sent the text drops the draft with
;;   `approve-input-clear-draft' once GitHub has it, so a failed request
;;   loses nothing (flow F00, decision D14).  Killing the PR buffer
;;   drops its drafts (decision D02 allows that).
;; - The header line says what the text is for and where it goes, and
;;   names the keys.
;; - The lines a comment is on (:lines, a range as approve-diff.el
;;   reads them) stay highlighted in the buffer it was opened from,
;;   across its redraws, until the text is sent or aborted.  C-c C-s
;;   suggests a change of them: a suggestion block holding their new
;;   side (flow F06).
;; - C-c C-v shows the text as GitHub will show it: GitHub renders the
;;   markdown (REST /markdown) and approve-html draws it, in a window
;;   beside the input.
;; - C-c C-n and C-c C-p go to the next and previous place to write in
;;   a template: the text under a heading, after a <!-- hint -->, a
;;   task's text.  C-c C-x checks or unchecks a task (- [ ]), every one
;;   of the region, or makes a list item a task; the header line counts
;;   the tasks done.  C-c C-d inserts a <details> block, which GitHub
;;   shows folded, around the region if there is one (decision D60).
;; - An input may take a title on its first line (:title, a new pull
;;   request): it looks like one, the preview shows it as one, and an
;;   empty title is not sent.
;; - Completion at point (M-TAB, or corfu and the like) offers people
;;   after @, issues and pull requests after #, and emoji after a
;;   colon; C-c @ inserts a mention.  The people the PR shows come
;;   first.  The rest is repository metadata (approve-metadata.el,
;;   decision D24), fetched in the background when an input opens.
;; - Opening the same target twice shows the buffer already open.
;; - C-c C-c sends in every input, a line or more; a title's one line
;;   is sent by RET too.  `approve-input-with-submit-key' gives the
;;   minibuffer prompts of Approve the same key: C-c C-c does there what
;;   RET does (decision D40).
;;
;; Layer rules: this is the input layer, beside the buffers.  It keeps
;; drafts in the session of the buffer it was opened from and never
;; sends anything itself: the caller's ON-COMMIT does.  It reads the
;; store of that buffer and its repository's metadata.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'markdown-mode)
(require 'approve-session)
(require 'approve-faces)
(require 'approve-render)
(require 'approve-html)
(require 'approve-queries)
(require 'approve-metadata)
(require 'approve-diff)

;;; Options

(defcustom approve-input-display-action
  '((display-buffer-reuse-window display-buffer-below-selected)
    (window-height . 12))
  "How an input buffer is shown: a `display-buffer' action.
The default shows it where it is already shown, else below the
window it was asked for in, 12 lines high.  When it is done, its
window goes away again (or shows what it showed before).  To write
in the window of the pull request instead:

  (setq approve-input-display-action
        \\='((display-buffer-same-window)))"
  :type 'sexp
  :group 'approve)

(defcustom approve-input-preview-display-action
  '((display-buffer-in-side-window) (side . right) (window-width . 0.4))
  "How the preview of an input buffer is shown: a `display-buffer' action.
The default shows it in a side window on the right.  To show it
below the input instead:

  (setq approve-input-preview-display-action
        \='((display-buffer-below-selected)))"
  :type 'sexp
  :group 'approve)

;;; State of an input buffer

(defvar-local approve-input--source nil
  "The buffer the input was opened from; drafts and ON-COMMIT go there.")

(defvar-local approve-input--source-window nil
  "The window that was selected when the input was opened.")

(defvar-local approve-input--target nil
  "What the text is for, the key of its draft, or nil for no draft.")

(defvar-local approve-input--initial nil
  "The text the caller started the buffer with, or nil.")

(defvar-local approve-input--prompt nil
  "What the text is for, as the header line says it.")

(defvar-local approve-input--context nil
  "Where the text goes, as the header line says it after the prompt.")

(defvar-local approve-input--commit-label "send"
  "What \\<approve-input-mode-map>\\[approve-input-commit] does, for the header line.")

(defvar-local approve-input--allow-empty nil
  "Non-nil if an empty text may be sent.")

(defvar-local approve-input--on-commit nil
  "Function called with the text, in the source buffer, when it is sent.")

(defvar-local approve-input--on-abort nil
  "Function called with no arguments, in the source buffer, on abort.")

(defvar-local approve-input--done nil
  "Non-nil once the text was sent or aborted.")

(defvar-local approve-input--lines nil
  "The range of diff lines the text is about, or nil.
A context plist of kind `line' or `lines', as approve-diff.el reads
ranges.")

(defvar-local approve-input--overlays nil
  "Overlays highlighting `approve-input--lines' in the source buffer.")

(defvar-local approve-input--code nil
  "The new side of `approve-input--lines', a list of lines, or nil.
A suggestion block starts with them.")

(defvar-local approve-input--preview nil
  "The buffer showing the preview of this input, or nil.")

(defvar-local approve-input--title nil
  "Non-nil if the first line of the text is a title, as a pull request's.")

(defvar-local approve-input--outline nil
  "What the text holds, as of `buffer-chars-modified-tick' TICK.
A list (TICK DONE TOTAL TEMPLATE): how many tasks are done and how
many there are, and whether it has headings, tasks or hints.")

;;; Modes

(defvar-keymap approve-input-mode-map
  :doc "Keymap of `approve-input-mode'."
  "C-c C-c" #'approve-input-commit
  "C-c C-k" #'approve-input-abort
  "C-c C-s" #'approve-input-insert-suggestion
  "C-c C-v" #'approve-input-preview
  "C-c C-n" #'approve-input-next-place
  "C-c C-p" #'approve-input-previous-place
  "C-c C-x" #'approve-input-toggle-task
  "C-c C-d" #'approve-input-insert-details
  "C-c @" #'approve-input-insert-mention)

(define-derived-mode approve-input-mode gfm-mode "Approve-Input"
  "Major mode of the buffers comments and other text are written in.
The text is GitHub-flavoured markdown.  \\[approve-input-commit] sends it,
\\[approve-input-abort] aborts and keeps it as a draft.  Lines are not
filled: GitHub keeps a comment's line breaks, so long lines wrap on
screen (`visual-line-mode').

In a template, \\[approve-input-next-place] and \\[approve-input-previous-place] go to the next and previous
place to write, \\[approve-input-toggle-task] checks a task, and \\[approve-input-insert-details] folds text away
in a <details> block.

\\{approve-input-mode-map}"
  :group 'approve
  (setq-local header-line-format '(:eval (approve-input--header-line)))
  (visual-line-mode 1)
  (font-lock-add-keywords nil '((approve-input--match-title 0 'approve-input-title t)) t)
  (add-hook 'kill-buffer-hook #'approve-input--killed nil t)
  (add-hook 'completion-at-point-functions #'approve-input-completion-at-point nil t)
  ;; Evil users start in insert state (decision D17).
  (when (featurep 'evil)
    (require 'approve-evil)))

(defvar-keymap approve-input-single-line-mode-map
  :doc "Keymap of `approve-input-single-line-mode'."
  "RET" #'approve-input-commit-line)

(define-minor-mode approve-input-single-line-mode
  "Minor mode of an input buffer for one line, such as a title.
\\<approve-input-single-line-mode-map>\\[approve-input-commit-line] sends the first line, trimmed, as \\<approve-input-mode-map>\\[approve-input-commit] does."
  :keymap approve-input-single-line-mode-map
  :group 'approve)

;;; Minibuffer prompts

(defun approve-input-minibuffer-submit ()
  "Submit the minibuffer as \\`RET' does there.
\\<approve-input-minibuffer-map>Approve's prompts bind it to \\[approve-input-minibuffer-submit], the key that sends
every text Approve asks for, so the same key applies a choice too
\(`approve-input-with-submit-key').  It runs what \\`RET' runs, so a
completion UI such as Vertico submits its way."
  (interactive)
  (let ((command (key-binding (kbd "RET"))))
    (unless (commandp command)
      (user-error "RET submits nothing here"))
    (setq this-command command)
    (call-interactively command)))

(defvar-keymap approve-input-minibuffer-map
  :doc "Keys Approve adds to its minibuffer prompts."
  "C-c C-c" #'approve-input-minibuffer-submit)

(defmacro approve-input-with-submit-key (&rest body)
  "Run BODY, whose minibuffer prompt `approve-input-minibuffer-map' joins.
\\<approve-input-minibuffer-map>There \\[approve-input-minibuffer-submit] submits as \\`RET' does.  Wrap every
prompt of Approve where \\`RET' submits, so that key applies or sends
everywhere: in input buffers, one line or more, and in the
minibuffer (decision D40).  Only the first minibuffer BODY opens
gets the key.

Example:
  (approve-input-with-submit-key
    (completing-read \"Label: \" \\='(\"bug\" \"docs\") nil t))"
  (declare (indent 0) (debug t))
  `(minibuffer-with-setup-hook
       (lambda ()
         (use-local-map (make-composed-keymap approve-input-minibuffer-map
                                              (current-local-map))))
     ,@body))

;;; Drafts

(defun approve-input-draft (target)
  "Return the draft of TARGET in the current PR buffer's session, or nil."
  (approve-session-map-get :drafts target))

(defun approve-input-clear-draft (target)
  "Forget the draft of TARGET in the current PR buffer's session.
Call it once GitHub has the text that was sent for TARGET."
  (approve-session-map-remove :drafts target))

(defun approve-input--keep-draft (text)
  "Keep TEXT as the draft of this input's target, in its source buffer.
A blank TEXT, or the text the input started with, drops the draft
instead.  Return non-nil if a draft was kept."
  (let ((target approve-input--target)
        (initial (approve-input--clean (or approve-input--initial ""))))
    (when (and target (buffer-live-p approve-input--source))
      (with-current-buffer approve-input--source
        (if (or (string-blank-p text) (equal text initial))
            (progn (approve-input-clear-draft target) nil)
          (approve-session-map-put :drafts target text)
          t)))))

;;; Header line

(defun approve-input--key (command)
  "Return the key of COMMAND in an input buffer, as text, or nil."
  (approve-render-key command))

(defun approve-input--hints ()
  "Return the key hints of the header line, or nil.
After sending and aborting comes the next place to write, in a
template (`approve-input-next-place'); then the suggestion, while the
text is on code and has none yet, else the preview, unless it is one
line.  They name the keys that run the commands here, and show even
when `approve-show-hints' is nil: an input buffer must say how to
leave."
  (approve-render-key-hints
   (list (list #'approve-input-commit approve-input--commit-label)
         (list #'approve-input-abort "abort")
         (and (approve-input--template-p)
              (list #'approve-input-next-place "next place"))
         (cond
          ((and approve-input--code (not (approve-input--suggestion-p)))
           (list #'approve-input-insert-suggestion "suggest"))
          ((not approve-input-single-line-mode)
           (list #'approve-input-preview "preview"))))))

(defun approve-input--header-line ()
  "Return the header line of an input buffer.
It says what the text is for and where it goes, how many of its
tasks are done when it has some, then the keys, at the right edge."
  (let ((left (approve-render-join
               (list (approve-face (or approve-input--prompt "Text") 'approve-input-prompt)
                     (and approve-input--context
                          (approve-face-add approve-input--context
                                            'approve-input-context))
                     (approve-input--tasks-text))))
        (hints (approve-input--hints)))
    (concat " " left
            (and hints
                 (concat " "
                         (propertize " " 'display
                                     `(space :align-to (- right ,(1+ (string-width hints)))))
                         hints)))))

;;; Opening

(defun approve-input--open-from (source)
  "Return the input buffers opened from SOURCE and not done yet."
  (seq-filter (lambda (buffer)
                (with-current-buffer buffer
                  (and (derived-mode-p 'approve-input-mode)
                       (not approve-input--done)
                       (eq approve-input--source source))))
              (buffer-list)))

(defun approve-input--find (source target)
  "Return the live input buffer opened from SOURCE for TARGET, or nil."
  (and target
       (seq-find (lambda (buffer)
                   (equal (buffer-local-value 'approve-input--target buffer) target))
                 (approve-input--open-from source))))

(defun approve-input-find (target &optional source)
  "Return the input buffer open for TARGET, or nil.
It is one opened from SOURCE, the current buffer by default, and
not sent or aborted yet."
  (approve-input--find (or source (current-buffer)) target))

;;; Highlighting the lines

(defun approve-input--unhighlight ()
  "Remove the highlight of this input's lines."
  (mapc #'delete-overlay approve-input--overlays)
  (setq approve-input--overlays nil))

(defun approve-input--highlight ()
  "Highlight this input's lines in its source buffer, where they are drawn."
  (approve-input--unhighlight)
  (when (and approve-input--lines (buffer-live-p approve-input--source))
    (let ((lines approve-input--lines))
      (setq approve-input--overlays
            (with-current-buffer approve-input--source
              (mapcar (lambda (start)
                        (let ((overlay (make-overlay
                                        start (save-excursion
                                                (goto-char start)
                                                (line-beginning-position 2)))))
                          (overlay-put overlay 'face 'approve-target)
                          overlay))
                      (approve-diff-range-positions lines)))))))

(defun approve-input--rehighlight ()
  "Highlight the lines of the inputs open from this buffer again.
A redraw draws the lines anew, so it runs after each one."
  (dolist (buffer (approve-input--open-from (current-buffer)))
    (with-current-buffer buffer
      (approve-input--highlight))))

(cl-defun approve-input-read (&key prompt context target name initial lines suggest
                                   single-line title allow-empty (commit-label "send")
                                   display on-commit on-abort)
  "Open a buffer to write text in, and return it.
PROMPT says what the text is for, such as \"Comment on a.el:41–42\";
CONTEXT where it goes, such as \"pending review\".  Both start the
header line.  NAME names the buffer: *approve-input: NAME*.

TARGET is what the text is for, any value compared with `equal',
such as (reply \"PRRT_1\").  The draft of TARGET, if there is one,
fills the buffer; else INITIAL does.  An aborted text, or a sent one,
becomes the draft of TARGET (in the session of the current buffer)
until the caller drops it with `approve-input-clear-draft'.  When an
input for TARGET is already open, it is shown instead.  With no
TARGET, no draft is kept.

\\<approve-input-mode-map>LINES is the range of diff lines the text is
about, a context plist of kind `line' or `lines' (from
`approve-context-at-point').  They stay highlighted in the current
buffer until the text is sent or aborted, and \\[approve-input-insert-suggestion]
suggests a change of them.  SUGGEST starts the text with that
suggestion, after INITIAL, with point in it (unless a draft fills
the buffer); it signals a `user-error' when LINES have no new side
to change.

SINGLE-LINE asks for one line (a title): RET sends it, and only its
first line counts.  TITLE makes the first line a title, the rest a
body, as a pull request's (`approve-input-title-and-body'): it is
drawn as one, previewed as one, and must not be empty.  ALLOW-EMPTY
lets an empty text be sent (a review body).  COMMIT-LABEL says what
sending does, for the header line: \"send\" by default.  DISPLAY is
the `display-buffer' action that shows the buffer,
`approve-input-display-action' by default.

ON-COMMIT is called with the text when it is sent; ON-ABORT with no
arguments when it is aborted.  Both run in the current buffer (the
one the input is for), after the input's window is gone.  Leading
blank lines and trailing whitespace are not part of the text.

Example:
  (approve-input-read :prompt \"Edit comment\" :target \\='(edit \"IC_1\")
                      :name \"edit IC_1\" :initial \"Old text\"
                      :on-commit (lambda (text) (message \"%s\" text)))"
  (let ((source (current-buffer))
        (display (or display approve-input-display-action)))
    (if-let* ((open (approve-input--find source target)))
        (progn (pop-to-buffer open display) open)
      (let* ((draft (and target (approve-input-draft target)))
             (suggest (and suggest (not draft)))
             (code (if suggest
                       (approve-input--new-side source lines)
                     (and lines (ignore-error user-error
                                  (approve-input--new-side source lines)))))
             (window (selected-window))
             (buffer (generate-new-buffer
                      (format "*approve-input: %s*" (or name "text")))))
        (with-current-buffer buffer
          (approve-input-mode)
          (setq approve-input--source source
                approve-input--source-window window
                approve-input--target target
                approve-input--initial initial
                approve-input--prompt prompt
                approve-input--context context
                approve-input--commit-label commit-label
                approve-input--allow-empty allow-empty
                approve-input--on-commit on-commit
                approve-input--on-abort on-abort
                approve-input--lines lines
                approve-input--code code
                approve-input--title title)
          (when single-line
            (approve-input-single-line-mode 1))
          (insert (or draft initial ""))
          (when suggest
            (approve-input-insert-suggestion)
            (setq approve-input--initial (buffer-string)))
          (approve-input--highlight))
        (add-hook 'approve-pr-redraw-hook #'approve-input--rehighlight nil t)
        (unless single-line
          (approve-input--prefetch))
        (pop-to-buffer buffer display)
        (when draft
          (message "Approve: your draft is back"))
        buffer))))

;;; Suggestions

(defun approve-input--new-side (source lines)
  "Return the code of the new side of LINES, as a list of lines.
LINES is a range, as for `approve-input-read'; its code comes from the
patches in SOURCE's store.  Signal a `user-error' saying why when
there is none."
  (unless lines
    (user-error "Suggestions are written on lines of the diff"))
  (unless (buffer-live-p source)
    (user-error "The buffer this text was for is gone"))
  (let ((range (with-current-buffer source
                 (approve-diff-range-lines lines))))
    (unless range
      (user-error "Those lines of %s are not in its diff" (plist-get lines :path)))
    (or (mapcar (lambda (line) (nth 3 line))
                (seq-filter (lambda (line) (memq (car line) '(add ctx))) range))
        (user-error "Suggestions change the new version: comment on added or unchanged lines"))))

(defun approve-input--suggestion-p ()
  "Return non-nil if the text has a suggestion block."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^[ \t]*```+[ \t]*suggestion" nil t)))

(defun approve-input--fence (code)
  "Return a code fence longer than any run of backticks in CODE."
  (let ((longest 2))
    (dolist (line code)
      (let ((start 0))
        (while (string-match "`+" line start)
          (setq longest (max longest (- (match-end 0) (match-beginning 0)))
                start (match-end 0)))))
    (make-string (1+ longest) ?`)))

(defun approve-input-insert-suggestion ()
  "Insert a suggestion block holding the lines the comment is on.
GitHub shows it as a change of those lines, which the author can
apply: edit them into what they should be.  Only the new side of the
lines goes in; point ends after the last of them."
  (interactive)
  (let* ((code (or approve-input--code
                   (approve-input--new-side approve-input--source approve-input--lines)))
         (fence (approve-input--fence code))
         end)
    (unless (bolp)
      (insert "\n"))
    (insert fence "suggestion\n" (string-join code "\n"))
    (setq end (point))
    (insert "\n" fence "\n")
    (goto-char end)))

;;; Templates: places to write, tasks, details

;; A template, such as a pull request's (decision D60), is markdown
;; with headings to write under, hints in HTML comments that GitHub
;; doesn't show, and tasks to check.  The text is read again for each
;; command: an input holds a few kilobytes.

(defconst approve-input--task-regexp
  (rx bol (* blank) (or (in "-*+") (seq (+ digit) (in ".)"))) (+ blank)
      "[" (group (in " xX")) "]" (or (+ blank) eol))
  "Regexp matching a task, a list item with a box: \"- [ ] Tests pass\".
Group 1 is the box's mark; the match ends where the task's text starts.")

(defconst approve-input--item-regexp
  (rx bol (* blank) (or (in "-*+") (seq (+ digit) (in ".)"))) (+ blank))
  "Regexp matching a list item up to where its text starts.")

(defconst approve-input--heading-regexp
  (rx bol (** 1 6 "#") (+ blank) (not blank))
  "Regexp matching a heading, such as \"## Description\".")

(defconst approve-input--fence-regexp
  (rx bol (* blank) (or "```" "~~~"))
  "Regexp matching the line that starts or ends a block of code.")

(defun approve-input--hint-p ()
  "Return non-nil if the line at point starts with a hint, an HTML comment.
GitHub doesn't show those: templates say there what to write."
  (looking-at-p (rx (* blank) "<!--")))

(defun approve-input--skip-hint ()
  "Move from the start of a hint to the line after its end."
  (if (search-forward "-->" nil t)
      (forward-line 1)
    (goto-char (point-max))))

(defun approve-input--text-start ()
  "Return where the text of the line at point starts.
That is after a task's box or a list item's marker, else after the
indentation."
  (save-excursion
    (cond ((looking-at approve-input--task-regexp) (match-end 0))
          ((looking-at approve-input--item-regexp) (match-end 0))
          (t (back-to-indentation) (point)))))

(defun approve-input--place-under (position &optional heading)
  "Return where the text goes under the line at POSITION, or nil.
The line is a HEADING or a hint.  The place is on the first line
after it and the hints under it: a blank line, or the start of the
text there.  When a heading comes next, or nothing, a HEADING's place
is the end of its own line, and a hint has none."
  (save-excursion
    (goto-char position)
    (if (approve-input--hint-p)
        (approve-input--skip-hint)
      (forward-line 1))
    (while (and (not (eobp)) (approve-input--hint-p))
      (approve-input--skip-hint))
    (if (or (and (eobp) (not (bolp)))
            (looking-at-p approve-input--heading-regexp))
        (and heading (progn (goto-char position) (line-end-position)))
      (approve-input--text-start))))

(defun approve-input--scan (function)
  "Call FUNCTION with each line that holds a heading, a task or a hint.
FUNCTION is called with `heading', `task' or `hint', point at the
start of the line.  Lines in blocks of code and inside hints are
passed by, and so is the first line of an input with a title."
  (save-excursion
    (goto-char (point-min))
    (when approve-input--title
      (forward-line 1))
    (let ((code nil))
      (while (not (eobp))
        (cond
         ((looking-at-p approve-input--fence-regexp)
          (setq code (not code))
          (forward-line 1))
         (code (forward-line 1))
         ((approve-input--hint-p)
          (save-excursion (funcall function 'hint))
          (approve-input--skip-hint))
         (t
          (cond ((looking-at-p approve-input--heading-regexp)
                 (save-excursion (funcall function 'heading)))
                ((looking-at-p approve-input--task-regexp)
                 (save-excursion (funcall function 'task))))
          (forward-line 1)))))))

(defun approve-input--places ()
  "Return the places to write in the text, in order.
They are the end of a title on the first line; where the text goes
under each heading and after each hint (`approve-input--place-under');
and the text of each task, after its box."
  (let ((places (and approve-input--title
                     (list (save-excursion (goto-char (point-min)) (line-end-position))))))
    (approve-input--scan
     (lambda (kind)
       (push (pcase kind
               ('heading (approve-input--place-under (point) t))
               ('hint (approve-input--place-under (point)))
               ('task (approve-input--text-start)))
             places)))
    (sort (delete-dups (delq nil places)) #'<)))

(defun approve-input-next-place ()
  "Go to the next place to write, as a template has them.
The places are the title on the first line, when the text has one;
the text under each heading, past the hints under it (HTML comments,
which GitHub doesn't show); and the text of each task (- [ ])."
  (interactive)
  (goto-char (or (seq-find (lambda (place) (> place (point))) (approve-input--places))
                 (user-error "No place to write after this one"))))

(defun approve-input-previous-place ()
  "Go to the previous place to write, as `approve-input-next-place' has them."
  (interactive)
  (goto-char (or (car (last (seq-filter (lambda (place) (< place (point)))
                                        (approve-input--places))))
                 (user-error "No place to write before this one"))))

(defun approve-input--task-done-p ()
  "Return non-nil if the task matched by `approve-input--task-regexp' is done."
  (not (equal (match-string 1) " ")))

(defun approve-input--set-task (done)
  "Check the task just matched when DONE, else uncheck it.
The match is of `approve-input--task-regexp'."
  (save-excursion
    (replace-match (if done "x" " ") t t nil 1)))

(defun approve-input--outline ()
  "Return what the text holds: (DONE TOTAL TEMPLATE).
DONE and TOTAL count its tasks; TEMPLATE is non-nil when it has
headings, tasks or hints.  It is kept until the text changes, as the
header line asks for it at each redisplay."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car approve-input--outline) tick)
      (let ((done 0) (total 0) (template nil))
        (approve-input--scan
         (lambda (kind)
           (setq template t)
           (when (and (eq kind 'task) (looking-at approve-input--task-regexp))
             (cl-incf total)
             (when (approve-input--task-done-p)
               (cl-incf done)))))
        (setq approve-input--outline (list tick done total template))))
    (cdr approve-input--outline)))

(defun approve-input--template-p ()
  "Return non-nil if the text has headings, tasks or hints, as a template."
  (nth 2 (approve-input--outline)))

(defun approve-input--tasks-text ()
  "Return how many of the text's tasks are done, for the header line, or nil."
  (pcase-let ((`(,done ,total) (approve-input--outline)))
    (when (> total 0)
      (approve-face (format "%d/%d task%s done" done total (if (= total 1) "" "s"))
                    (if (= done total) 'approve-approved 'approve-dim)))))

(defun approve-input--toggle-tasks (start end)
  "Check every task from START to END, or uncheck them when all are done."
  (let ((tasks nil))
    (save-excursion
      (goto-char start)
      (beginning-of-line)
      (while (< (point) end)
        (when (looking-at approve-input--task-regexp)
          (push (cons (copy-marker (point)) (approve-input--task-done-p)) tasks))
        (forward-line 1))
      (unless tasks
        (user-error "No tasks in the region"))
      (let ((done (not (seq-every-p #'cdr tasks))))
        (dolist (task tasks)
          (goto-char (car task))
          (looking-at approve-input--task-regexp)
          (approve-input--set-task done)
          (set-marker (car task) nil))
        (message "%s %d task%s" (if done "Checked" "Unchecked")
                 (length tasks) (if (cdr tasks) "s" ""))))))

(defun approve-input-toggle-task (&optional start end)
  "Check the task at point, or uncheck it.
A task is a list item with a box, \"- [ ] Tests pass\": GitHub shows
it as a checkbox, and counts the tasks done.  With a region from
START to END, check every task in it, or uncheck them all when they
are done.  On a list item without a box, give it one; on an empty
line, start a task."
  (interactive (and (use-region-p) (list (region-beginning) (region-end))))
  (cond
   (start (approve-input--toggle-tasks start end))
   ((save-excursion (beginning-of-line) (looking-at approve-input--task-regexp))
    (approve-input--set-task (not (approve-input--task-done-p))))
   ((save-excursion (beginning-of-line) (looking-at approve-input--item-regexp))
    (save-excursion
      (goto-char (match-end 0))
      (insert "[ ] ")))
   ((save-excursion (beginning-of-line) (looking-at-p (rx (* blank) eol)))
    (back-to-indentation)
    (delete-region (point) (line-end-position))
    (insert "- [ ] "))
   (t (user-error "%s" (substitute-command-keys
                        "Not a task or a list item; \\[approve-input-toggle-task] on an empty line starts a task")))))

(defun approve-input-dwim ()
  "Check or uncheck the task at point; elsewhere, what `markdown-do' does.
That follows a link or a footnote.  Evil's normal state has it on
\\`RET' in input buffers."
  (interactive)
  (if (save-excursion (beginning-of-line) (looking-at-p approve-input--task-regexp))
      (approve-input-toggle-task)
    (markdown-do)))

(defun approve-input-insert-details (&optional start end)
  "Insert a <details> block: text that GitHub shows folded, under a summary.
With a region from START to END, the block holds its lines.  Point
ends in the summary, to name it.  The blank lines around the text
let GitHub render the markdown in it."
  (interactive (and (use-region-p) (list (region-beginning) (region-end))))
  (let ((text "")
        summary)
    (if start
        (let* ((from (save-excursion (goto-char start) (line-beginning-position)))
               (to (save-excursion (goto-char end)
                                   (when (and (bolp) (> (point) from))
                                     (backward-char))
                                   (line-end-position))))
          (setq text (buffer-substring-no-properties from to))
          (delete-region from to)
          (goto-char from)
          (deactivate-mark))
      (unless (save-excursion (beginning-of-line) (looking-at-p (rx (* blank) eol)))
        (end-of-line)
        (insert "\n"))
      (delete-region (line-beginning-position) (line-end-position)))
    (insert "<details>\n<summary>")
    (setq summary (point))
    (insert "</summary>\n\n" text "\n\n</details>")
    (goto-char summary)))

;;; Titles

(defun approve-input-title-and-body (text)
  "Return TEXT, a title on its first line and a body, as (TITLE . BODY).
TITLE is the first line, trimmed; BODY the rest, without the blank
lines before it and the whitespace after it.

Example:
  (approve-input-title-and-body \"Fix it\\n\\nBecause.\")
  => (\"Fix it\" . \"Because.\")"
  (let ((lines (split-string text "\n")))
    (cons (string-trim (car lines))
          (string-trim (string-join (cdr lines) "\n")
                       "\\(?:[ \t]*\n\\)+" "[ \t\n]+"))))

(defun approve-input--match-title (limit)
  "Match the first line of an input with a title, for font-lock, up to LIMIT."
  (when approve-input--title
    (let ((end (save-excursion (goto-char (point-min)) (line-end-position))))
      (when (and (< (point) end) (< (point) limit))
        (set-match-data (list (max (point) (point-min)) end))
        (goto-char end)
        t))))

;;; Completion

(defconst approve-input--metadata '(mentionable-users refs emoji)
  "The repository metadata input buffers complete from.")

(defun approve-input--prefetch ()
  "Fetch what completion needs, in the background, unless it is there.
Run it in the buffer the input is for; a buffer without a
repository fetches nothing."
  (when (approve-model-meta :owner)
    (dolist (kind approve-input--metadata)
      (approve-metadata-fetch kind))))

(defun approve-input--people ()
  "Return the people one can mention, as (LOGIN NAME . NOTE), in order.
The people the PR shows come first, its author ahead, then the
others who can be mentioned in the repository.  NAME is their name,
or nil; NOTE says who wrote the PR and who is a bot.  The viewer is
left out.  Run it in the buffer the input is for."
  (let ((author (alist-get 'login (approve-pr-field 'author)))
        (viewer (approve-model-meta :viewer))
        (seen (make-hash-table :test #'equal))
        (people nil))
    (dolist (person (append (approve-pr-people) (approve-metadata 'mentionable-users)))
      (let ((login (alist-get 'login person))
            (name (alist-get 'name person)))
        (unless (or (null login) (equal login viewer) (gethash login seen))
          (puthash login t seen)
          (push (cons login
                      (cons (and name (not (string-empty-p name)) name)
                            (approve-render-join
                             (list (and (equal login author) "author")
                                   (and (equal (alist-get '__typename person) "Bot") "bot"))
                             " · ")))
                people))))
    (nreverse people)))

(defun approve-input--mentions (people)
  "Return the completion of a mention of PEOPLE, as (CANDIDATES . ALIASES).
PEOPLE is as `approve-input--people' gives them.  CANDIDATES and
ALIASES are as `approve-input--completion' takes them: the logins,
annotated with the names, and the names, which stand for the logins
they are annotated with.  A name that is a login too, or someone
else's name already, is left out."
  (let ((taken (make-hash-table :test #'equal)))
    (dolist (person people)
      (puthash (car person) t taken))
    (cons (mapcar (pcase-lambda (`(,login ,name . ,note))
                    (cons login (approve-render-join (list name note) " · ")))
                  people)
          (seq-keep (pcase-lambda (`(,login ,name . ,note))
                      (when (and name (not (gethash name taken)))
                        (puthash name t taken)
                        (cons name (cons login (approve-render-join
                                                (list (concat "@" login) note)
                                                " · ")))))
                    people))))

(defun approve-input--ref-state (ref)
  "Return the state of REF, an issue or pull request, in words."
  (let-alist ref
    (concat (cond ((and .isDraft (equal .state "OPEN")) "draft")
                  (.state (downcase .state))
                  (t ""))
            (if (equal .__typename "PullRequest") " pull request" " issue"))))

(defun approve-input--refs ()
  "Return the issues and pull requests one can refer to, as (NUMBER . NOTE).
They are the issues the PR closes, then those of the repository
updated last.  NUMBER is a string; NOTE the title and state.  Run it
in the buffer the input is for."
  (let* ((prefix (format "/%s/%s/" (approve-model-meta :owner) (approve-model-meta :repo)))
         (closes (seq-filter (lambda (issue)
                               (string-search prefix (or (alist-get 'url issue) "")))
                             (approve-model-nodes (approve-pr-field 'closingIssuesReferences))))
         (seen (make-hash-table :test #'equal))
         (refs nil))
    (dolist (ref (append closes (approve-metadata 'refs)))
      (let ((number (alist-get 'number ref)))
        (when (and number (not (gethash number seen)))
          (puthash number t seen)
          (push (cons (number-to-string number)
                      (concat (alist-get 'title ref) " · " (approve-input--ref-state ref)))
                refs))))
    (nreverse refs)))

(defun approve-input--table (candidates category &optional aliases)
  "Return a completion table of CANDIDATES, strings kept in their order.
CATEGORY is the completion category, such as `approve-person'.
ALIASES is a list of (ALIAS STRING . NOTE): ALIAS stands for STRING,
one of CANDIDATES, as a person's name stands for their login.  A
candidate the text doesn't match is offered as an alias of it that
the text does match, so each comes once, under what was typed;
`approve-input--unalias' gives the candidate back.  Matching is what
`all-completions' does, the patterns of `completion-regexp-list'
included, so the styles that leave matching to the table find a
candidate by its alias: basic, partial-completion, substring and
orderless do.  Those that score every candidate themselves, such as
flex since Emacs 31, find it by itself only."
  (let ((metadata `(metadata (category . ,category)
                             (display-sort-function . identity)
                             (cycle-sort-function . identity))))
    (if (null aliases)
        (lambda (string predicate action)
          (if (eq action 'metadata)
              metadata
            (complete-with-action action candidates string predicate)))
      (let ((by-candidate (make-hash-table :test #'equal))
            (strings (append candidates (mapcar #'car aliases))))
        (dolist (alias (reverse aliases))
          (push (car alias) (gethash (cadr alias) by-candidate)))
        (lambda (string predicate action)
          (pcase action
            ('metadata metadata)
            ((or 't 'nil)
             (let ((matches
                    (delq nil
                          (mapcar (lambda (candidate)
                                    (seq-some (lambda (text)
                                                (car (all-completions
                                                      string (list text) predicate)))
                                              (cons candidate
                                                    (gethash candidate by-candidate))))
                                  candidates))))
               (if action matches (approve-input--try string matches))))
            (_ (complete-with-action action strings string predicate))))))))

(defun approve-input--try (string matches)
  "Return what STRING completes to among MATCHES, as `try-completion' does.
The part several share stops before a space it would add, as a
mention ends at a space: half a name could no longer be completed."
  (let ((common (try-completion string matches)))
    (if (and (stringp common)
             (cdr matches)
             (string-match "[[:space:]]" common (min (length string) (length common))))
        (substring common 0 (match-beginning 0))
      common)))

(defun approve-input--unalias (string aliases)
  "Return the string STRING stands for in ALIASES, or STRING itself.
ALIASES is as `approve-input--table' takes them.  Case matters, as
STRING is what completion chose: a login is never taken for a name."
  (or (cadr (assoc string aliases)) string))

(defun approve-input--annotation (candidates &optional aliases)
  "Return the annotation function of CANDIDATES and ALIASES.
They are as `approve-input--completion' takes them: it gives the
note of a string after two spaces, or nil."
  (let ((notes (make-hash-table :test #'equal)))
    (dolist (candidate candidates)
      (puthash (car candidate) (cdr candidate) notes))
    (dolist (alias aliases)
      (puthash (car alias) (cddr alias) notes))
    (lambda (string)
      (let ((note (gethash string notes)))
        (and note (not (string-empty-p note)) (concat "  " note))))))

(defun approve-input--completion (start end candidates category
                                        &optional exit aliases)
  "Return the completion of the text from START to END from CANDIDATES.
CANDIDATES is a list of (STRING . NOTE); NOTE annotates STRING.
ALIASES is a list of (ALIAS STRING . NOTE), as `approve-input--table'
takes them: a completed alias is replaced by its STRING.  CATEGORY is
as for `approve-input--table'; EXIT is the function run after a
completion, or nil.  Return nil without CANDIDATES."
  (when candidates
    (append
     (list start end (approve-input--table (mapcar #'car candidates) category aliases)
           :annotation-function (approve-input--annotation candidates aliases)
           :exclusive 'no)
     (cond (aliases
            (list :exit-function
                  (lambda (string status)
                    (let ((for (approve-input--unalias string aliases))
                          (from (- (point) (length string))))
                      (when (and (not (equal for string))
                                 (memq status '(finished exact sole))
                                 (>= from (point-min))
                                 (equal (buffer-substring-no-properties from (point))
                                        string))
                        (delete-region from (point))
                        (insert for))
                      (when exit
                        (funcall exit for status))))))
           (exit (list :exit-function exit))))))

(defun approve-input--close-emoji (_string status)
  "Close a completed emoji with a colon, unless one follows; STATUS says."
  (when (and (memq status '(finished sole)) (not (eq (char-after) ?:)))
    (insert ":")))

(defun approve-input-completion-at-point ()
  "Complete a mention, a reference or an emoji before point.
After @ come people (the PR's first), by login or by name: one found
by name is listed under it, and completes to the login.  After # come
issues and pull requests by number, after a colon emoji by name.
None of them completes after a letter or digit, so e-mail addresses
and URLs are left alone.  For `completion-at-point-functions'."
  (when (buffer-live-p approve-input--source)
    (let ((source approve-input--source)
          (bol (line-beginning-position))
          (end (point)))
      (cond
       ((looking-back "\\(?:^\\|[^[:alnum:]_`/@]\\)@\\([[:alnum:]-]*\\)" bol)
        (pcase-let ((`(,candidates . ,aliases)
                     (approve-input--mentions
                      (with-current-buffer source (approve-input--people)))))
          (approve-input--completion (match-beginning 1) end candidates
                                     'approve-person nil aliases)))
       ((looking-back "\\(?:^\\|[^[:alnum:]_&/#]\\)#\\([0-9]*\\)" bol)
        (approve-input--completion (match-beginning 1) end
                                   (with-current-buffer source (approve-input--refs))
                                   'approve-reference))
       ((looking-back "\\(?:^\\|[^[:alnum:]_:/]\\):\\([[:alnum:]_+-]+\\)" bol)
        (approve-input--completion (match-beginning 1) end
                                   (mapcar (lambda (emoji) (cons (car emoji) (or (cdr emoji) "")))
                                           (with-current-buffer source
                                             (approve-metadata 'emoji)))
                                   'approve-emoji #'approve-input--close-emoji))))))

(defun approve-input-insert-mention (login)
  "Insert a mention of LOGIN, such as @octocat.
Interactively, choose among the people the PR shows (first) and
those who can be mentioned in its repository, by login or by name."
  (interactive
   (pcase-let* ((`(,candidates . ,aliases)
                 (approve-input--mentions
                  (if (buffer-live-p approve-input--source)
                      (with-current-buffer approve-input--source (approve-input--people))
                    (user-error "The buffer this text was for is gone"))))
                (completion-extra-properties
                 (list :annotation-function
                       (approve-input--annotation candidates aliases))))
     (list (approve-input--unalias
            (approve-input-with-submit-key
              (completing-read "Mention: " (approve-input--table (mapcar #'car candidates)
                                                                  'approve-person
                                                                  aliases)))
            aliases))))
  (unless (eq (char-before) ?@)
    (insert "@"))
  (insert login " "))

;;; Preview

(define-derived-mode approve-input-preview-mode special-mode "Approve-Preview"
  "Major mode of the preview of an input buffer: its text as GitHub shows it."
  :group 'approve
  (add-function :filter-return (local 'filter-buffer-substring-function)
                #'approve-render-strip-decorations '((depth . 90))))

(defun approve-input--show-preview (html &optional title)
  "Show HTML, the text of this input as GitHub renders it, in its preview.
TITLE, when non-nil, is shown above it, as a pull request's."
  (let ((buffer (if (buffer-live-p approve-input--preview)
                    approve-input--preview
                  (setq approve-input--preview
                        (generate-new-buffer
                         (replace-regexp-in-string "\\`\\*approve-input" "*approve-preview"
                                                   (buffer-name)))))))
    (with-current-buffer buffer
      (approve-input-preview-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (when title
          (insert (approve-face title 'approve-title) "\n\n"))
        (approve-html-insert html)
        (goto-char (point-min))))
    (display-buffer buffer approve-input-preview-display-action)))

(defun approve-input-preview ()
  "Show the text as GitHub will show it, in a window beside it.
GitHub renders the markdown, mentions and references included; the
preview changes nothing there.  Ask again after a change.  A title on
the first line shows above the rest, as GitHub shows a pull request's."
  (interactive)
  (let* ((text (approve-input-text))
         (parts (and approve-input--title (approve-input-title-and-body text)))
         (markdown (if parts (cdr parts) text))
         (input (current-buffer)))
    (when (string-empty-p text)
      (user-error "There is nothing to preview yet"))
    (unless (buffer-live-p approve-input--source)
      (user-error "The buffer this text was for is gone"))
    (if (string-empty-p markdown)
        (approve-input--show-preview "" (car parts))
      (with-current-buffer approve-input--source
        (approve-query-markdown
         markdown
         :callback (lambda (html)
                     (when (buffer-live-p input)
                       (with-current-buffer input
                         (approve-input--show-preview html (car parts))))))))))

;;; Sending and aborting

(defun approve-input--clean (text)
  "Return TEXT as it would be sent from the current input buffer.
That is without leading blank lines and trailing whitespace; in a
single-line input, the first line, trimmed.  An input with a title
keeps its first line, even blank: it is the title."
  (cond
   (approve-input-single-line-mode
    (string-trim (car (split-string text "\n"))))
   (approve-input--title (string-trim-right text))
   (t (string-trim-right (replace-regexp-in-string "\\`\\(?:[ \t]*\n\\)+" "" text)))))

(defun approve-input-text ()
  "Return the text of the current input buffer as it would be sent.
That is without leading blank lines and trailing whitespace; in a
single-line input, the first line, trimmed."
  (approve-input--clean (buffer-substring-no-properties (point-min) (point-max))))

(defun approve-input--close ()
  "Close the current input buffer: its window, then the buffer itself."
  (let ((buffer (current-buffer))
        (source-window approve-input--source-window))
    (setq approve-input--done t)
    (approve-input--unhighlight)
    (when (buffer-live-p approve-input--preview)
      (kill-buffer approve-input--preview))
    (when-let* ((window (get-buffer-window buffer)))
      (quit-restore-window window 'kill))
    (when (buffer-live-p buffer)
      (kill-buffer buffer))
    (when (window-live-p source-window)
      (select-window source-window))))

(defun approve-input-commit ()
  "Send the text: hand it to the command that opened this buffer.
The text stays the draft of its target until GitHub has it."
  (interactive)
  (let ((text (approve-input-text))
        (source approve-input--source)
        (on-commit approve-input--on-commit))
    (when (and (string-empty-p text) (not approve-input--allow-empty))
      (user-error "There is nothing to send; %s aborts"
                  (or (approve-input--key #'approve-input-abort) "approve-input-abort")))
    (when (and approve-input--title
               (string-empty-p (car (approve-input-title-and-body text))))
      (user-error "The first line is the title: write one"))
    (unless (buffer-live-p source)
      (user-error "The buffer this text was for is gone; copy the text from here"))
    (approve-input--keep-draft text)
    (approve-input--close)
    (when on-commit
      (with-current-buffer source
        (funcall on-commit text)))))

(defun approve-input-commit-line ()
  "Send the one line of a single-line input, as \\<approve-input-mode-map>\\[approve-input-commit] does.
It is \\`RET' there, which ends a line; \\[approve-input-commit] sends
every text Approve asks for, a line or more, so the header line
names that one."
  (interactive)
  (approve-input-commit))

(defun approve-input-abort ()
  "Abort: close this buffer, keeping its text as a draft of its target.
Writing for the same target again starts from the draft."
  (interactive)
  (let ((kept (approve-input--keep-draft (approve-input-text)))
        (source approve-input--source)
        (on-abort approve-input--on-abort))
    (approve-input--close)
    (when kept
      (message "Approve: kept your text as a draft"))
    (when (and on-abort (buffer-live-p source))
      (with-current-buffer source
        (funcall on-abort)))))

(defun approve-input--killed ()
  "Keep the text of an input buffer killed without sending or aborting.
The highlight of its lines and its preview go away in any case."
  (approve-input--unhighlight)
  (when (buffer-live-p approve-input--preview)
    (kill-buffer approve-input--preview))
  (unless approve-input--done
    (setq approve-input--done t)
    (approve-input--keep-draft (approve-input-text))))

;; C-u g in a PR buffer forgets the metadata completion uses, too.
(add-hook 'approve-pr-clear-cache-functions #'approve-metadata-clear-cache)

(provide 'approve-input)

;;; approve-input.el ends here
