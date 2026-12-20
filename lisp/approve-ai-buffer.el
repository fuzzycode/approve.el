;;; approve-ai-buffer.el --- An AI's answer in a buffer of its own -*- lexical-binding: t; -*-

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

;; The `buffer' output of the AI's actions (decisions D71, D72): the
;; answer streamed into a read-only buffer of its own, in markdown,
;; one for each pull request, *approve-ai: OWNER/REPO#N*.  It shows
;; beside the PR buffer as the answer starts, and the PR buffer keeps
;; the focus.  A new answer replaces the last.  Its header line says
;; what was asked, about what, of which AI, and how it went; a
;; {question} the action asked shows above the answer.
;;
;; The paths of the pull request's files in the answer, with a line or
;; not (lisp/a.el:42), are buttons that go there in the diff.  a asks
;; again: the same action on the same place, anew.  y copies the
;; question and the answer.  Nothing in it reaches GitHub.
;;
;; Layer rules: an AI module, at the top (docs/architecture.org,
;; "Layers").  It draws what approve-ai-actions.el hands it; it reads
;; the store for the pull request's name and files, and goes to a line
;; through approve-nav.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'markdown-mode)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-model)
(require 'approve-nav)
(require 'approve-ai)

(declare-function approve-ai-run-action "approve-ai-actions" (name &optional edit here))
(declare-function approve-evil-setup-ai-buffer "approve-evil" ())

(defcustom approve-ai-buffer-display-action
  '((display-buffer-reuse-window display-buffer-pop-up-window)
    (inhibit-same-window . t))
  "How the buffer of an AI's answer is shown, a `display-buffer' action.
It is shown as the answer starts, unless a window shows it already,
and the buffer the action ran from keeps the focus."
  :type 'sexp
  :group 'approve-ai)

(defvar-local approve-ai-buffer--answer nil
  "What this buffer's answer is, a plist.
:label, what was asked; :about, of what, in words, or nil; :name,
the AI's name; :number, the pull request's; :start and :end, when
it started and ended; :status, `running', `done', `failed' or
`stopped'; :source, the buffer the action ran from; :action and
:here, the action and the place it ran on, to ask again.")

(defvar-local approve-ai-buffer--answer-start 1
  "Where the answer starts in this buffer, after the question.")

;;; The buffer

(defun approve-ai-buffer--hints ()
  "Return the key hints of the header line, or nil."
  (approve-render-hints '(approve-ai-buffer-again "ask again")
                        '(approve-ai-buffer-copy "copy")
                        '(quit-window "quit")))

(defun approve-ai-buffer--header-line ()
  "Return the header line of an AI's answer buffer.
It says what was asked, for which pull request, about what, of which
AI, and how it went, then the keys at the right edge: \"✦ Is this
tested? · #202 · Line a.el:42 · claude · 0:42\"."
  (let* ((answer approve-ai-buffer--answer)
         (start (plist-get answer :start))
         (end (plist-get answer :end))
         (took (and start end (approve-ai-elapsed start end)))
         (hints (approve-ai-buffer--hints)))
    (concat " " (approve-icon 'ai 'approve-ai) " "
            (approve-render-join
             (list (approve-face (or (plist-get answer :label) "The AI's answer") 'approve-ai)
                   (and (plist-get answer :number) (format "#%s" (plist-get answer :number)))
                   (and (plist-get answer :about) (approve-face (plist-get answer :about) 'approve-path))
                   (plist-get answer :name)
                   (pcase (plist-get answer :status)
                     ('running (approve-face "writing…" 'approve-dim))
                     ('done took)
                     ('failed (approve-face "failed" 'error))
                     ('stopped (approve-face (concat "stopped" (and took (concat " after " took)))
                                             'approve-dim)))))
            (and hints
                 (concat " " (propertize " " 'display
                                         `(space :align-to (- right ,(1+ (string-width hints)))))
                         hints)))))

(defvar-keymap approve-ai-buffer-mode-map
  :doc "Keymap of `approve-ai-buffer-mode'."
  "a" #'approve-ai-buffer-again
  "y" #'approve-ai-buffer-copy
  "q" #'quit-window)

(define-derived-mode approve-ai-buffer-mode gfm-view-mode "Approve-AI"
  "An AI's answer about a pull request, in markdown (decisions D71, D72).
It is read-only.  The paths of the pull request's files in it are
buttons: \\<approve-ai-buffer-mode-map>\\[push-button] goes there in the diff.  \\[approve-ai-buffer-again] asks again, \\[approve-ai-buffer-copy] copies the
question and the answer, \\[quit-window] puts it away.  Nothing in it
reaches GitHub.

\\{approve-ai-buffer-mode-map}"
  (setq-local header-line-format '(:eval (approve-ai-buffer--header-line)))
  (visual-line-mode 1)
  ;; Evil's keys, with the first buffer that may need them (D17).
  (when (featurep 'evil)
    (require 'approve-evil)
    (approve-evil-setup-ai-buffer)))

(defun approve-ai-buffer--name ()
  "Return the name of the answer buffer of the current buffer's pull request."
  (format "*approve-ai: %s/%s#%s*" (approve-model-meta :owner)
          (approve-model-meta :repo) (approve-model-meta :number)))

(defun approve-ai-buffer--question (question)
  "Return QUESTION as it goes above the answer: a quote, then a blank line."
  (concat (mapconcat (lambda (line) (concat "> " line))
                     (split-string question "\n")
                     "\n")
          "\n\n"))

;;; Links to the diff

(define-button-type 'approve-ai-buffer-location
  'action #'approve-ai-buffer--follow
  'follow-link t
  'face 'approve-link
  'help-echo "RET: go there in the diff")

(defconst approve-ai-buffer--path-regexp
  (concat "\\(?:^\\|[^[:alnum:]_./-]\\)"
          "\\([[:alnum:]_.][[:alnum:]_./-]*[[:alnum:]_]\\)"
          "\\(?::\\([0-9]+\\)\\(?:[-–][0-9]+\\)?\\)?")
  "A path in an answer, perhaps with a line or lines: a.el, a.el:42, a.el:41-42.
Group 1 is the path, 2 the first line.")

(defun approve-ai-buffer--paths (source)
  "Return a table of the paths of the files of SOURCE's pull request, or nil."
  (when (buffer-live-p source)
    (with-current-buffer source
      (let ((files (ignore-errors (approve-pr-files))))
        (when files
          (let ((table (make-hash-table :test #'equal :size (length files))))
            (dolist (file files)
              (puthash (alist-get 'path file) t table))
            table))))))

(defun approve-ai-buffer--link (buffer)
  "Make buttons of the paths in BUFFER's answer that are files of its pull request."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (approve-ai-buffer-link-paths (point-min) (point-max)
                                    (plist-get approve-ai-buffer--answer :source)))))

(defun approve-ai-buffer-link-paths (start end source &optional text)
  "Make buttons of the paths from START to END that are files of SOURCE's PR.
SOURCE is the pull request's buffer.  A path with a line, such as
a.el:42, goes to the line in its diff there; one without, to the
file's diff.  Other paths stay text.  With TEXT, the buttons are
text properties, for a buffer that is drawn again from scratch,
such as a PR buffer; else overlays, which font-lock leaves alone."
  (when-let* ((paths (approve-ai-buffer--paths source)))
    (save-excursion
      (goto-char start)
      (let ((case-fold-search nil)
            (end (copy-marker end)))
        (while (re-search-forward approve-ai-buffer--path-regexp end t)
          (let ((path (match-string-no-properties 1)))
            (when (gethash path paths)
              (funcall (if text #'make-text-button #'make-button)
                       (match-beginning 1) (match-end 0)
                       :type 'approve-ai-buffer-location
                       'approve-source source
                       'approve-path path
                       'approve-line (and (match-beginning 2)
                                          (string-to-number (match-string 2)))))))
        (set-marker end nil)))))

(defun approve-ai-buffer-paths (text source)
  "Return the paths of the files of SOURCE's pull request that TEXT names.
They are in the order TEXT first names them, each once.  SOURCE is
the pull request's buffer.  A path is found as the buttons of
`approve-ai-buffer-link-paths' are, with a line or not."
  (when-let* ((paths (approve-ai-buffer--paths source)))
    (let ((case-fold-search nil)
          (start 0)
          (found nil))
      (while (string-match approve-ai-buffer--path-regexp text start)
        (let ((path (match-string-no-properties 1 text)))
          (when (gethash path paths)
            (cl-pushnew path found :test #'equal)))
        (setq start (max (match-end 0) (1+ start))))
      (nreverse found))))

(defun approve-ai-buffer--follow (button)
  "Go to BUTTON's path and line in the diff of the pull request.
The line when the diff shows it, else the file's diff
\(`approve-nav-goto-diff-line')."
  (let ((source (button-get button 'approve-source))
        (path (button-get button 'approve-path))
        (line (button-get button 'approve-line)))
    (unless (buffer-live-p source)
      (user-error "The pull request's buffer is gone"))
    (with-current-buffer source
      (approve-nav-goto-diff-line
       (if line
           (list :kind 'line :path path :side "RIGHT" :line line)
         (list :kind 'code :path path))))))

;;; Writing the answer

(defun approve-ai-buffer--insert (buffer text &optional face)
  "Insert TEXT at the end of BUFFER, in FACE when given.
Windows on BUFFER keep their place: the answer is read from its start."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert (approve-face text face)))))))

(defun approve-ai-buffer--end (buffer status)
  "Note in BUFFER that its answer ended with STATUS, and redraw its header line.
The paths in it become buttons."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq approve-ai-buffer--answer
            (plist-put (plist-put approve-ai-buffer--answer :status status)
                       :end (current-time)))
      (approve-ai-buffer--link buffer)
      (force-mode-line-update t))))

(defun approve-ai-buffer--done (buffer answer)
  "Put the whole ANSWER in BUFFER, in place of the pieces that streamed in."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless (equal (buffer-substring-no-properties approve-ai-buffer--answer-start (point-max))
                     answer)
        (let ((inhibit-read-only t))
          (delete-region approve-ai-buffer--answer-start (point-max))
          (save-excursion
            (goto-char (point-max))
            (insert answer))))))
  (approve-ai-buffer--end buffer 'done))

(defun approve-ai-buffer--fail (buffer why)
  "Say in BUFFER that its answer failed, and WHY, after what came of it."
  (when (buffer-live-p buffer)
    (approve-ai-buffer--insert
     buffer (concat (if (with-current-buffer buffer
                          (= (point-max) approve-ai-buffer--answer-start))
                        ""
                      "\n\n")
                    "✗ " why "\n")
     'error)
    (approve-ai-buffer--end buffer 'failed)))

(defun approve-ai-buffer-output (start)
  "Show an AI's answer in a buffer of its own; the output `buffer'.
START is what `approve-ai-outputs' gives an output as the request
goes; its :label, :about and :name start the buffer's header line,
the {question} of its :slots goes above the answer, and its :action
and :here let \\<approve-ai-buffer-mode-map>\\[approve-ai-buffer-again] ask again.  The buffer is that of the
current buffer's pull request, emptied, and
`approve-ai-buffer-display-action' shows it unless a window does.
Return the callbacks that write the answer into it as it comes."
  (let ((buffer (get-buffer-create (approve-ai-buffer--name)))
        (source (current-buffer))
        (number (approve-model-meta :number))
        (question (alist-get 'question (plist-get start :slots))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'approve-ai-buffer-mode)
        (approve-ai-buffer-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (remove-overlays)
        (when question
          (insert (approve-ai-buffer--question question))))
      (setq approve-ai-buffer--answer-start (point-max))
      (setq approve-ai-buffer--answer
            (list :label (plist-get start :label) :about (plist-get start :about)
                  :name (plist-get start :name) :number number
                  :start (current-time) :status 'running
                  :source source :action (plist-get start :action)
                  :here (plist-get start :here))))
    (unless (get-buffer-window buffer)
      (display-buffer buffer approve-ai-buffer-display-action))
    (list :on-text (lambda (text) (approve-ai-buffer--insert buffer text))
          :on-done (lambda (answer) (approve-ai-buffer--done buffer answer))
          :on-error (lambda (why) (approve-ai-buffer--fail buffer why))
          :on-stop (lambda (_)
                     (approve-ai-buffer--end buffer 'stopped)))))

;;; Commands

(defun approve-ai-buffer-again (&optional edit)
  "Ask again what this answer answers: the same action, on the same place.
A new answer takes this one's place, and a {question} is asked anew;
the question and the answer here are not sent.  With a prefix
argument EDIT, show the prompt to edit first (decision D72)."
  (interactive "P")
  (let* ((answer approve-ai-buffer--answer)
         (source (plist-get answer :source))
         (action (plist-get answer :action)))
    (unless action
      (user-error "Nothing to ask again here"))
    (unless (buffer-live-p source)
      (user-error "The pull request's buffer is gone"))
    (with-current-buffer source
      (approve-ai-run-action action edit (plist-get answer :here)))))

(defun approve-ai-buffer-copy ()
  "Copy the question and the answer, as markdown, to go on elsewhere."
  (interactive)
  (let ((text (string-trim (buffer-substring-no-properties (point-min) (point-max)))))
    (when (string-empty-p text)
      (user-error "No answer yet"))
    (kill-new text)
    (message "Copied %s as markdown"
             (if (> approve-ai-buffer--answer-start 1) "the question and the answer" "the answer"))))

(provide 'approve-ai-buffer)

;;; approve-ai-buffer.el ends here
