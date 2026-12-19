;;; approve-ai-command.el --- An AI that is a command: a CLI's print mode -*- lexical-binding: t; -*-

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

;; The universal adapter to the user's AI (decisions D68, D70): a
;; command that reads a prompt on its input and writes the answer on
;; its output, as every coding agent's print mode does.
;;
;;   (setopt approve-ai-backend "claude -p")
;;   (setopt approve-ai-backend '("pi" "-p" "--append-system-prompt" "{system}"))
;;
;; `approve-ai' runs a backend that is a string or a list through
;; `approve-ai-command'; a backend function of one's own can call it
;; too.  The command runs in the request's :directory, the worktree
;; that has the pull request's branch, else in an empty temporary
;; directory, deleted when it ends: an agent with tools reads the
;; code around the diff when a clone has it, and nothing else when
;; none has.
;;
;; Layer rules: this file runs a process and touches no buffer of
;; Approve's; it knows nothing of pull requests.  Only the AI's
;; modules use it, and only `approve-ai' calls it (docs/architecture.org).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst approve-ai-command--system-slot "{system}"
  "The text an argument of a command holds where the instructions go.")

(defun approve-ai-command--arguments (command)
  "Return COMMAND as a list of strings: a program and its arguments.
COMMAND is a string, split as a shell would, or a list of strings."
  (let ((arguments (if (stringp command) (split-string-shell-command command) command)))
    (unless (and (consp arguments) (seq-every-p #'stringp arguments))
      (error "Not a command: %S" command))
    arguments))

(defun approve-ai-command-name (command)
  "Return the name of COMMAND's program, such as \"claude\", for display.
COMMAND is as `approve-ai-command' takes it."
  (file-name-nondirectory (car (approve-ai-command--arguments command))))

(defun approve-ai-command--input (arguments system prompt)
  "Return ARGUMENTS and the input of a command, as (ARGUMENTS . INPUT).
SYSTEM, the instructions, go where an argument holds
`approve-ai-command--system-slot', else before PROMPT on the input,
a blank line between them."
  (let ((slot (seq-some (lambda (argument)
                          (string-search approve-ai-command--system-slot argument))
                        arguments))
        (system (or system "")))
    (cons (if slot
              (mapcar (lambda (argument)
                        (string-replace approve-ai-command--system-slot system argument))
                      arguments)
            arguments)
          (if (or slot (string-empty-p system))
              prompt
            (concat system "\n\n" prompt)))))

(defun approve-ai-command--failure (name process errors)
  "Return why PROCESS, the command NAME, failed, from its ERRORS buffer."
  (let ((said (and (buffer-live-p errors)
                   (with-current-buffer errors
                     (string-trim (buffer-substring-no-properties
                                   (max (point-min) (- (point-max) 400))
                                   (point-max)))))))
    (concat (if (eq (process-status process) 'signal)
                (format "%s was killed by signal %d" name (process-exit-status process))
              (format "%s exited with code %d" name (process-exit-status process)))
            (and (not (string-empty-p (or said "")))
                 (concat ": " (car (last (split-string said "\n" t))))))))

;;;###autoload
(defun approve-ai-command (command request)
  "Answer REQUEST, an AI backend's request, with COMMAND (decision D70).
COMMAND is a program and its arguments: a string, split as a shell
would, or a list of strings.  It is given the prompt on its input and
its output is the answer, as a coding agent's print mode does:
\"claude -p\", \"pi -p\", \"llm\", \"ollama run llama3\".

REQUEST is a plist as `approve-ai-backend' describes it.  Its
:system, the instructions, replace \"{system}\" in the arguments, as
in (\"claude\" \"-p\" \"--append-system-prompt\" \"{system}\");
without one, they go before the prompt on the input.  The command
runs in :directory, else in an empty temporary directory, deleted
when it ends.  Its output goes to :on-text as it comes, then whole,
trimmed, to :on-done; a command that fails calls :on-error with its
exit code and the last line it wrote on its error output.  Return a
function that stops it.  Signal an error when the program isn't
found.

A backend of one's own can call it, to run a command its way:

  (setopt approve-ai-backend
          (lambda (request)
            (approve-ai-command \\='(\"claude\" \"-p\" \"--model\" \"sonnet\")
                                request)))"
  (let* ((arguments (approve-ai-command--arguments command))
         (name (file-name-nondirectory (car arguments)))
         (call (approve-ai-command--input arguments (plist-get request :system)
                                          (plist-get request :prompt)))
         (directory (plist-get request :directory))
         (temporary (unless directory (make-temp-file "approve-ai-" t)))
         (default-directory (file-name-as-directory (or directory temporary)))
         (process-environment (cons "NO_COLOR=1" process-environment))
         (errors (generate-new-buffer " *approve-ai-command errors*"))
         (on-text (plist-get request :on-text))
         (chunks nil)
         (ended nil)
         process stderr)
    (unless (executable-find (car arguments))
      (when temporary (delete-directory temporary t))
      (kill-buffer errors)
      (error "No program %s: install it, or put it on `exec-path'" (car arguments)))
    (cl-labels
        ((clean-up ()
           (when (process-live-p stderr) (delete-process stderr))
           (when (buffer-live-p errors) (kill-buffer errors))
           (when (and temporary (file-directory-p temporary))
             (ignore-errors (delete-directory temporary t))))
         (end ()
           ;; Once the process has exited and its error output is
           ;; read, or a moment after, should a child it left hold
           ;; that open.
           (unless ended
             (setq ended t)
             (unwind-protect
                 (if (and (eq (process-status process) 'exit)
                          (zerop (process-exit-status process)))
                     (funcall (plist-get request :on-done)
                              (string-trim (apply #'concat (nreverse chunks))))
                   (funcall (plist-get request :on-error)
                            (approve-ai-command--failure name process errors)))
               (clean-up)))))
      (setq stderr (make-pipe-process
                    :name (format "approve-ai %s errors" name)
                    :buffer errors :noquery t
                    :coding 'utf-8-unix
                    :sentinel (lambda (_ _)
                                (unless (or ended (process-live-p process)) (end)))))
      (setq process
            (condition-case err
                (make-process
                 :name (format "approve-ai %s" name)
                 :command (car call)
                 :connection-type 'pipe
                 :coding 'utf-8-unix
                 :noquery t
                 :stderr stderr
                 :filter (lambda (_ text)
                           (push text chunks)
                           (when on-text (funcall on-text text)))
                 :sentinel (lambda (_ _)
                             (unless (process-live-p process)
                               (if (process-live-p stderr)
                                   (run-at-time 0.5 nil #'end)
                                 (end)))))
              (error (setq ended t) (clean-up) (signal (car err) (cdr err)))))
      ;; A command that exits before it has read its input says why
      ;; through its exit code, which the sentinel reports.
      (ignore-error error
        (process-send-string process (cdr call))
        (process-send-eof process))
      (lambda ()
        (unless ended
          (setq ended t)
          (when (process-live-p process) (delete-process process))
          (clean-up))))))

(provide 'approve-ai-command)

;;; approve-ai-command.el ends here
