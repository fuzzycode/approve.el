;;; approve-ai.el --- AI, for those who plug one in -*- lexical-binding: t; -*-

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

;; AI, for those who plug one in (decision D68).  Everything in
;; Approve works without it: with `approve-ai-backend' nil, the
;; default, nothing about AI shows or runs, and this file never loads.
;;
;; The backend is the user's AI, plugged in as one function of a
;; request, or as a command (decision D70):
;;
;;   (setopt approve-ai-backend "claude -p")            ; any CLI's print mode
;;   (setopt approve-ai-backend #'approve-ai-gptel)     ; gptel's model
;;   (setopt approve-ai-backend #'approve-ai-llm)       ; an llm provider
;;
;; `approve-ai-request' sends a prompt for the pull request of the
;; current buffer.  Nothing waits on it: each pull request runs one
;; request at a time, the header line says what runs and for how
;; long, and `approve-ai-stop' stops it.  The answer goes to the
;; callbacks its caller gave, in the PR buffer; none of them publishes
;; anything (decision D68).
;;
;; Layer rules: this file sits at the top, as approve-feedback.el
;; does (docs/architecture.org, "Layers").  The core never requires
;; it; it may read the store, the clones and the PR buffer's header
;; line.  Only it and its adapters (approve-ai-command.el,
;; approve-ai-gptel.el, approve-ai-llm.el) call an AI.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'approve-log)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-model)
(require 'approve-clone)
(require 'approve-pr)
(require 'approve-ai-command)

(defgroup approve-ai nil
  "AI, for those who plug one in (decision D68)."
  :group 'approve)

;;; The backend

;;;###autoload
(defcustom approve-ai-backend nil
  "The user's AI, which Approve asks; nil for none, the default.
With none, nothing about AI shows or runs (decision D68).  It is:

- A command, a string or a list of strings: a program that reads a
  prompt on its input and writes the answer, as a coding agent's
  print mode does (`approve-ai-command'):

    (setopt approve-ai-backend \"claude -p\")
    (setopt approve-ai-backend
            \\='(\"pi\" \"-p\" \"--append-system-prompt\" \"{system}\"))

- A function, called with a request, such as `approve-ai-gptel' or
  `approve-ai-llm', or one's own.  The request is a plist:

    :prompt        the text to answer
    :system        the instructions (`approve-ai-system-prompt')
    :pull-request  the pull request: :host, :owner, :repo, :number
    :directory     the worktree that has the pull request's branch
                   checked out, when a clone has one (decision
                   D45), else nil
    :on-text       to call with each piece of the answer as it
                   comes; a backend that doesn't stream never does
    :on-done       to call once with the whole answer, a string
    :on-error      to call once with a message saying what failed

  It returns at once, with a function of no arguments that stops
  the request, or nil.  It may signal an error when it can't start.
  A repository to be kept away from one's AI is the function's to
  refuse: Approve doesn't ask before it sends (decision D68).

    (setopt approve-ai-backend
            (lambda (request)
              (let ((pr (plist-get request :pull-request)))
                (when (equal (plist-get pr :owner) \"my-employer\")
                  (error \"Not with this AI\")))
              (approve-ai-command \"claude -p\" request)))

Approve stores no keys and no model's settings: they stay where the
AI keeps them."
  :type '(choice (const :tag "None" nil)
                 (string :tag "A command")
                 (repeat :tag "A command and its arguments" string)
                 (function :tag "A function of a request"))
  :group 'approve-ai)

(defcustom approve-ai-system-prompt
  "You help a person review a GitHub pull request, in Emacs, through \
Approve.  The pull request comes as markdown: its description, its diff \
in git's format, its threads.  Answer in GitHub-flavored markdown, \
briefly and concretely; name places as path:line.  You advise only: \
nothing you write is posted unless the person sends it."
  "The instructions every request gives the AI, as its :system.
A backend that has no system prompt puts them before the prompt."
  :type 'string
  :group 'approve-ai)

(defcustom approve-ai-attribution ""
  "What text an AI wrote ends with, where you send it from; empty for nothing.
Empty, the default, marks nothing: the text is yours once you send
it (decision D68).  Else an AI's draft of an input ends with it,
after a blank line, where you see it and may remove it before you
send; a text that has it already doesn't get it again, and a title
never does.  A proposed comment shows with it, and is sent so
\(decision D75).

  (setopt approve-ai-attribution \"_Drafted with an AI._\")"
  :type 'string
  :group 'approve-ai)

(defun approve-ai-attributed (text)
  "Return TEXT, an AI's, ending with `approve-ai-attribution' when it is set.
After a blank line; TEXT that has it already is returned as it is."
  (let ((attribution (string-trim (or approve-ai-attribution ""))))
    (if (or (string-empty-p attribution) (string-search attribution text))
        text
      (concat (string-trim-right text) "\n\n" attribution))))

(defun approve-ai--command-p (backend)
  "Return non-nil if BACKEND is a command: a string or a list of strings."
  (or (stringp backend)
      (and (consp backend) (proper-list-p backend) (seq-every-p #'stringp backend))))

(defun approve-ai-backend-name (&optional backend)
  "Return a short name of BACKEND, for display, or nil.
BACKEND defaults to `approve-ai-backend'.  A command's name is its
program's, such as \"claude\"; a function's is its symbol's, without
\"approve-ai-\"; an anonymous function has none."
  (let ((backend (or backend approve-ai-backend)))
    (cond ((approve-ai--command-p backend) (approve-ai-command-name backend))
          ((and backend (symbolp backend))
           (string-remove-prefix "approve-ai-" (symbol-name backend))))))

(defun approve-ai--call (backend request)
  "Send REQUEST to BACKEND and return the function that stops it."
  (if (approve-ai--command-p backend)
      (approve-ai-command backend request)
    (funcall backend request)))

;;; The request that runs

(defvar-local approve-ai--running nil
  "The AI request of this PR buffer's pull request, or nil.
A plist: :token, the request's own object; :label, what it does;
:name, the backend's name; :start, when it started; :stop, the
function that stops it; :clock, the header line's timer; :on-stop.")

(defun approve-ai--pr-buffer ()
  "Return the PR buffer of the pull request the current buffer shows.
That is the buffer that owns its store.  Signal a `user-error' in
any other buffer."
  (let ((owner (ignore-errors (approve-model-owner-buffer))))
    (unless (and owner (eq (buffer-local-value 'major-mode owner) 'approve-pr-mode))
      (user-error "Not in an Approve pull request buffer"))
    owner))

(defun approve-ai-running ()
  "Return what the AI does for the pull request of the current buffer, or nil.
That is the label of the request that runs, such as \"proposing
comments\"."
  (when-let* ((owner (ignore-errors (approve-model-owner-buffer))))
    (plist-get (buffer-local-value 'approve-ai--running owner) :label)))

(defun approve-ai-elapsed (start &optional end)
  "Return the time from START to END as minutes and seconds, such as \"0:42\".
END is now by default; an hour or more has hours too: \"1:02:05\"."
  (let ((seconds (max 0 (floor (float-time (time-subtract end start))))))
    (if (>= seconds 3600)
        (format "%d:%02d:%02d" (/ seconds 3600) (% (/ seconds 60) 60) (% seconds 60))
      (format "%d:%02d" (/ seconds 60) (% seconds 60)))))

(defun approve-ai-header-line ()
  "Return the header line's part for the AI request that runs, or nil.
It says what runs, with which backend and for how long:
\"✦ proposing comments · claude · 0:42\".  For
`approve-pr-header-line-functions'."
  (when-let* ((owner (ignore-errors (approve-model-owner-buffer)))
              (running (buffer-local-value 'approve-ai--running owner)))
    (concat (approve-icon 'ai 'approve-ai) " "
            (approve-render-join
             (list (approve-face (plist-get running :label) 'approve-ai)
                   (plist-get running :name)
                   (approve-ai-elapsed (plist-get running :start)))))))

(add-hook 'approve-pr-header-line-functions #'approve-ai-header-line 90)

(defun approve-ai--tick (owner)
  "Draw OWNER's header line anew, for the clock of its AI request."
  (when (and (buffer-live-p owner) (get-buffer-window owner t))
    (with-current-buffer owner
      (approve-pr-update-header-line))))

(defun approve-ai--current-p (owner token)
  "Return non-nil if TOKEN's request is the one that runs in OWNER."
  (and (buffer-live-p owner)
       (eq (plist-get (buffer-local-value 'approve-ai--running owner) :token) token)))

(defun approve-ai--end ()
  "Forget the request that runs in the current PR buffer, and say so.
Return what it was."
  (let ((running approve-ai--running))
    (when running
      (setq approve-ai--running nil)
      (when-let* ((clock (plist-get running :clock)))
        (cancel-timer clock))
      (approve-pr-update-header-line))
    running))

(defun approve-ai--run-callback (label function argument)
  "Call FUNCTION with ARGUMENT, a callback of the request LABEL.
An error in it is logged and said, without stopping Approve."
  (when function
    (condition-case-unless-debug err
        (funcall function argument)
      (error
       (approve-log-condition (format "The AI's answer, %s" label) err)
       (message "Approve: the answer of %s could not be used: %s"
                label (error-message-string err))))))

(defun approve-ai--callbacks (owner token label on-text on-done on-error)
  "Return the callbacks of a request, as (ON-TEXT ON-DONE ON-ERROR).
Each runs the caller's in OWNER while TOKEN's request is the one that
runs there, and does nothing after it was stopped or replaced.
ON-DONE and ON-ERROR end the request first; ON-ERROR then says what
failed in the echo area, with LABEL."
  (list
   (lambda (text)
     (when (approve-ai--current-p owner token)
       (with-current-buffer owner
         (approve-ai--run-callback label on-text text))))
   (lambda (answer)
     (when (approve-ai--current-p owner token)
       (with-current-buffer owner
         (approve-ai--end)
         (approve-ai--run-callback label on-done answer))))
   (lambda (why)
     (when (approve-ai--current-p owner token)
       (with-current-buffer owner
         (approve-ai--end)
         (approve-log 'warn "The AI failed, %s: %s" label why)
         (approve-ai--run-callback label on-error why)
         (message "Approve: %s failed: %s" label why))))))

(defun approve-ai--directory ()
  "Return the worktree that has the pull request's branch checked out, or nil.
It is found among the clones of `approve-clone-directories', asking
which when several are as good (decision D45).  A failure is logged:
the request goes without a directory."
  (condition-case-unless-debug err
      (let-alist (approve-pr-fields '(headRefName headRepository))
        (when-let* ((name .headRepository.nameWithOwner)
                    (head (split-string name "/"))
                    (host (approve-model-meta :host)))
          (approve-clone-pull-request-worktree
           (list :host host :owner (car head) :repo (cadr head) :branch .headRefName)
           (list :host host :owner (approve-model-meta :owner)
                 :repo (approve-model-meta :repo)))))
    (error (approve-log-condition "The worktree of the pull request, for the AI" err)
           nil)))

(defun approve-ai--stop-on-kill ()
  "Stop the AI request of the PR buffer being killed, for `kill-buffer-hook'."
  (when approve-ai--running
    (approve-ai--stop)))

(defun approve-ai--stop ()
  "Stop the request that runs in the current PR buffer; return its label.
Its function stops it, then its :on-stop is called; nothing it sends
after that arrives."
  (when-let* ((running (approve-ai--end)))
    (let ((label (plist-get running :label)))
      (when-let* ((stop (plist-get running :stop)))
        (condition-case-unless-debug err
            (funcall stop)
          (error (approve-log-condition (format "Stopping the AI, %s" label) err))))
      (approve-ai--run-callback label (plist-get running :on-stop) nil)
      label)))

(defun approve-ai--make-way (label)
  "Make way for a request LABEL in the current PR buffer; non-nil if it may go.
When one runs, ask whether to stop it and start LABEL; stop it when
the user says yes, else say it goes on and return nil (decision D70)."
  (cond ((not approve-ai--running) t)
        ((y-or-n-p (format "Stop %s (%s) and start %s? "
                           (plist-get approve-ai--running :label)
                           (approve-ai-elapsed (plist-get approve-ai--running :start))
                           label))
         (approve-ai--stop)
         t)
        (t (message "Approve: %s goes on" (plist-get approve-ai--running :label))
           nil)))

(cl-defun approve-ai-request (prompt &key label system on-text on-done on-error on-stop)
  "Ask `approve-ai-backend' PROMPT, for the pull request of the current buffer.
LABEL says what the request does, as the header line shows it while
it runs: \"proposing comments\".  SYSTEM, the instructions, defaults
to `approve-ai-system-prompt'.  The request goes with the worktree
that has the pull request's branch checked out, when a clone has
one (decision D45).  Return non-nil when it went.

Nothing waits on it.  The callbacks run in the PR buffer: ON-TEXT
with each piece of the answer as it comes, when the backend streams;
then ON-DONE with the whole answer, or ON-ERROR with what failed,
which the echo area says too.  ON-STOP, called with nil, when it is
stopped: by `approve-ai-stop', by a new request, or when the PR
buffer is killed.  An error in a callback is logged and said.

Each pull request runs one request at a time: when one runs, the
user is asked whether to stop it and start this one, and nil is
returned when they keep it (decision D70)."
  (let ((backend approve-ai-backend)
        (owner (approve-ai--pr-buffer))
        (label (or label "asking the AI")))
    (unless backend
      (user-error "No AI is set: see `approve-ai-backend'"))
    (with-current-buffer owner
      (unless (approve-model-root-ref)
        (user-error "Wait until the pull request has loaded"))
      (when (approve-ai--make-way label)
        (let* ((directory (approve-ai--directory))
               (token (list label))
               (callbacks (approve-ai--callbacks owner token label on-text on-done on-error))
               (request (list :prompt prompt
                              :system (or system approve-ai-system-prompt)
                              :pull-request (list :host (approve-model-meta :host)
                                                  :owner (approve-model-meta :owner)
                                                  :repo (approve-model-meta :repo)
                                                  :number (approve-model-meta :number))
                              :directory directory
                              :on-text (nth 0 callbacks)
                              :on-done (nth 1 callbacks)
                              :on-error (nth 2 callbacks))))
          (setq approve-ai--running
                (list :token token :label label
                      :name (approve-ai-backend-name backend)
                      :start (current-time)
                      :clock (run-at-time 1 1 #'approve-ai--tick owner)
                      :on-stop on-stop))
          (add-hook 'kill-buffer-hook #'approve-ai--stop-on-kill nil t)
          (approve-pr-update-header-line)
          (approve-log 'info "The AI, %s: %s, %d characters, in %s" label
                       (or (approve-ai-backend-name backend) "a function")
                       (length prompt) (or directory "no worktree"))
          (condition-case-unless-debug err
              (let ((stop (approve-ai--call backend request)))
                (when (approve-ai--current-p owner token)
                  (setq approve-ai--running (plist-put approve-ai--running :stop stop))))
            (error (funcall (nth 2 callbacks) (error-message-string err))))
          t)))))

;;;###autoload
(defun approve-ai-stop ()
  "Stop the AI request that runs for the pull request at hand.
What came in so far stays where it went."
  (interactive)
  (with-current-buffer (approve-ai--pr-buffer)
    (if-let* ((label (approve-ai--stop)))
        (message "Approve: stopped %s" label)
      (user-error "No AI runs for this pull request"))))

(provide 'approve-ai)

;;; approve-ai.el ends here
