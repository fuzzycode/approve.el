;;; approve-ai-draft.el --- The AI drafts an input's text -*- lexical-binding: t; -*-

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

;; C-c C-g in an input buffer has the AI draft its text, or rewrite
;; what it says (decision D73).  Approve ships no draft: an action of
;; `approve-ai-actions' whose :when names a kind of input
;; (`approve-ai-input-kinds') is one.  The review's body, from your
;; pending comments:
;;
;;   (setopt approve-ai-actions
;;           '((body :label "Draft the body" :when review-body
;;                   :prompt "Sum up my comments:\n\n{pending-review}")))
;;
;; Its prompt may have {text}, what the input says (the region's, when
;; one is active), to rewrite it, and the slots of what the input is
;; on: {lines} for a comment on lines, {thread} for a reply,
;; {at-point} for either.  When several drafts apply, C-c C-g asks
;; which; C-u C-c C-g shows the prompt to edit first.
;;
;; The answer goes to the `input' output: once it is done, it replaces
;; the text (or the region) as one change, which undo takes back, and
;; `approve-ai-attribution' ends it when set.  Meanwhile the input's
;; header line says what runs, and the input stays yours to type in.
;; Nothing is sent: C-c C-c sends, as for any text (decision D68).
;;
;; Layer rules: an AI module, at the top (docs/architecture.org,
;; "Layers").  It reads the input through `approve-input-purpose',
;; runs the action through approve-ai-actions.el, and writes in the
;; input buffer alone.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-input)
(require 'approve-ai)
(require 'approve-ai-actions)

;;; The input's place

(defun approve-ai-draft-here ()
  "Return the place a draft reads in the current input buffer: a plist.
:input is the input: :kind, :target, :prompt and :context as
`approve-input-purpose' says them, :single-line, :buffer, and :text,
what it says, the region's when one is active, else all of it.  The
others are there when the input is on them: :lines, its range of
diff lines; :thread, the thread a reply is on; :file, the path of
the file a comment is on."
  (let* ((purpose (approve-input-purpose))
         (kind (plist-get purpose :kind))
         (target (plist-get purpose :target))
         (lines (plist-get purpose :lines))
         (file (or (plist-get lines :path)
                   (and (eq kind 'comment) (stringp (nth 1 target)) (nth 1 target)))))
    (append (list :input (list :kind kind :target target
                               :prompt (plist-get purpose :prompt)
                               :context (plist-get purpose :context)
                               :single-line (plist-get purpose :single-line)
                               :buffer (current-buffer)
                               :text (if (use-region-p)
                                         (buffer-substring-no-properties (region-beginning)
                                                                         (region-end))
                                       (approve-input-text))))
            (and lines (list :lines lines))
            (and (eq kind 'reply) (stringp (nth 1 target)) (list :thread (nth 1 target)))
            (and file (list :file file)))))

;;; Drafting

(defun approve-ai-draft--source ()
  "Return the pull request's buffer the current input is for.
Signal a `user-error' when it is gone, or isn't a pull request's."
  (let ((source (plist-get (approve-input-purpose) :source)))
    (unless (buffer-live-p source)
      (user-error "The buffer this text was for is gone"))
    (unless (provided-mode-derived-p (buffer-local-value 'major-mode source) 'approve-pr-mode)
      (user-error "The AI drafts in a pull request's inputs only, for now"))
    source))

(defun approve-ai-draft--choose (here)
  "Return the name of the draft to run at HERE, an input's place.
With several, ask which.  Run it in the pull request's buffer."
  (let ((actions (approve-ai-input-actions here)))
    (cond ((null actions)
           (user-error "No AI action drafts %s: see `approve-ai-actions'"
                       (approve-ai-input-words (plist-get (plist-get here :input) :kind))))
          ((null (cdr actions))
           (plist-get (car actions) :name))
          (t
           (let ((choices (mapcar (lambda (action)
                                    (cons (plist-get action :label) (plist-get action :name)))
                                  actions)))
             (cdr (assoc (approve-input-with-submit-key
                           (completing-read "Draft with: " choices nil t))
                         choices)))))))

;;;###autoload
(defun approve-ai-draft (&optional edit)
  "Have the AI draft the text of this input, or rewrite what it says.
It runs a draft of `approve-ai-actions': an action whose :when names
this kind of input, such as `review-body' (decision D73); with
several, it asks which.  The answer replaces the text, or the region
when one is active, as one change that \\[undo] takes back; nothing
is sent.  With EDIT, the prefix argument, the prompt shows first, to
edit."
  (interactive "P")
  (unless (derived-mode-p 'approve-input-mode)
    (user-error "Not in an Approve input buffer"))
  (let* ((source (approve-ai-draft--source))
         (here (approve-ai-draft-here))
         (input (plist-get here :input)))
    (unless (plist-get input :kind)
      (user-error "There is nothing for the AI to draft here"))
    (unless (buffer-local-value 'approve-ai-backend source)
      (user-error "No AI is set: see `approve-ai-backend'"))
    (let ((name (with-current-buffer source (approve-ai-draft--choose here)))
          (region (use-region-p)))
      (setq here (plist-put here :input
                            (append input
                                    (list :start (copy-marker (if region (region-beginning) (point-min)))
                                          :end (copy-marker (if region (region-end) (point-max)) t)))))
      (when region
        (deactivate-mark))
      (with-current-buffer source
        (approve-ai-run-action name edit here)))))

;;; The `input' output

(defvar-local approve-ai-draft--running nil
  "The AI's draft that runs for this input, or nil: (:label :name :start).")

(defun approve-ai-draft--tick (buffer)
  "Draw BUFFER's header line anew, for the clock of its draft."
  (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
    (with-current-buffer buffer
      (force-mode-line-update))))

(defun approve-ai-draft--end (buffer)
  "Say in BUFFER's header line that its draft no longer runs."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq approve-ai-draft--running nil)
      (force-mode-line-update))))

(defun approve-ai-draft--text (answer single-line)
  "Return ANSWER as a draft's text: trimmed; for a SINGLE-LINE input, one line."
  (let ((text (string-trim answer)))
    (if single-line
        (string-trim (car (split-string text "\n")))
      text)))

(defun approve-ai-draft--attribute ()
  "End the current input's text with `approve-ai-attribution', unless it has it."
  (let ((attribution (string-trim (or approve-ai-attribution ""))))
    (unless (or (string-empty-p attribution)
                (save-excursion
                  (goto-char (point-min))
                  (search-forward attribution nil t)))
      (save-excursion
        (goto-char (point-max))
        (skip-chars-backward " \t\n")
        (delete-region (point) (point-max))
        (insert "\n\n" attribution)))))

(defun approve-ai-draft--put (input answer name)
  "Put ANSWER, the draft of the AI NAME, in INPUT, between its markers.
It is one change that undo takes back.  INPUT is a draft's input
\(`approve-ai-draft-here'), with :start and :end.  When its buffer is
gone, the answer goes to the kill ring."
  (let ((buffer (plist-get input :buffer))
        (text (approve-ai-draft--text answer (plist-get input :single-line)))
        (name (or name "the AI")))
    (cond
     ((string-empty-p text)
      (message "Approve: %s drafted nothing" name))
     ((not (buffer-live-p buffer))
      (kill-new text)
      (message "Approve: the input closed before the draft of %s came; it is in the kill ring"
               name))
     (t
      (with-current-buffer buffer
        (let ((start (plist-get input :start))
              (end (plist-get input :end))
              (after nil))
          (undo-boundary)
          (with-undo-amalgamate
            (goto-char start)
            (delete-region start end)
            (insert text)
            (setq after (point))
            (unless (plist-get input :single-line)
              (approve-ai-draft--attribute)))
          (undo-boundary)
          (goto-char after)
          (dolist (window (get-buffer-window-list buffer nil t))
            (set-window-point window after))
          (set-marker start nil)
          (set-marker end nil)
          (message "Approve: drafted by %s; %s takes it back"
                   name (or (approve-render-key #'undo) "undo"))))))))

;;;###autoload
(defun approve-ai-draft-output (start)
  "The `input' output: the answer becomes the text of the input it is for.
START is as `approve-ai-outputs' gives it; its :here is an input's
place (`approve-ai-draft-here'), with :start and :end, markers
around the text to replace.  While the AI writes, the input's header
line says so; once it is done, the answer replaces the text, with
`approve-ai-attribution' after it.  An input closed before it is
done puts the answer in the kill ring instead (decision D73)."
  (let* ((input (plist-get (plist-get start :here) :input))
         (buffer (plist-get input :buffer))
         (clock nil))
    (unless (plist-get input :start)
      (user-error "The `input' output drafts in an input: %s there"
                  (or (approve-render-key 'approve-ai-draft) "approve-ai-draft")))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq approve-ai-draft--running (list :label (plist-get start :label)
                                              :name (plist-get start :name)
                                              :start (current-time)))
        (force-mode-line-update))
      (setq clock (run-at-time 1 1 #'approve-ai-draft--tick buffer)))
    (let ((end (lambda (_)
                 (when clock
                   (cancel-timer clock))
                 (approve-ai-draft--end buffer))))
      (list :on-done (lambda (answer)
                       (funcall end nil)
                       (approve-ai-draft--put input answer (plist-get start :name)))
            :on-error end
            :on-stop end))))

;;; The input's header line

(defun approve-ai-draft-header-line ()
  "Return the input's header line part for its draft, while it runs, or nil.
Such as \"✦ Draft the body · claude · 0:12\".  For
`approve-input-header-line-functions'."
  (when-let* ((running approve-ai-draft--running))
    (concat (approve-icon 'ai 'approve-ai) " "
            (approve-render-join
             (list (approve-face (plist-get running :label) 'approve-ai)
                   (plist-get running :name)
                   (approve-ai-elapsed (plist-get running :start)))))))

(add-hook 'approve-input-header-line-functions #'approve-ai-draft-header-line)

;;;###autoload
(defun approve-ai-draft-hints ()
  "Return the key hint of a draft when one applies to the current input.
None while one runs.  For `approve-input-hint-functions'."
  (unless approve-ai-draft--running
    (condition-case nil
        (let ((source (approve-ai-draft--source))
              (here (approve-ai-draft-here)))
          (when (and (plist-get (plist-get here :input) :kind)
                     (with-current-buffer source (approve-ai-input-actions here)))
            (list (list #'approve-ai-draft "draft"))))
      (error nil))))

(provide 'approve-ai-draft)

;;; approve-ai-draft.el ends here
