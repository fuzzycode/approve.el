;;; test-approve-ai.el --- Tests for the AI's backend -*- lexical-binding: t; -*-

;;; Commentary:

;; The user's AI, plugged in (decisions D68, D70), with a fake backend
;; (`approve-dev-make-ai-backend') and no AI package: what a request
;; gives the backend, the answer streamed to its callbacks in the PR
;; buffer, the header line while it runs, failures, stopping it, one
;; request at a time for each pull request, and the fake itself.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-ai)
(require 'approve-dev)
(require 'approve-test-helpers "helpers")

(defmacro test-ai--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer, without clones."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let ((approve-clone-directories nil)
           (buffer (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))))))

(defun test-ai--header-line ()
  "Return the current PR buffer's header line, without properties."
  (substring-no-properties approve-pr--header-line))

(defun test-ai--recorder (answer)
  "Return (BACKEND . LOG): a fake backend that answers ANSWER, and its log.
LOG is a cons whose car holds the requests it was given, newest first."
  (let ((log (list nil)))
    (cons (approve-dev-make-ai-backend
           (lambda (request) (push request (car log)) answer))
          log)))

(describe "approve-ai-backend-name"
  (it "names a command by its program"
    (expect (approve-ai-backend-name "claude -p") :to-equal "claude")
    (expect (approve-ai-backend-name '("/usr/local/bin/pi" "-p")) :to-equal "pi"))

  (it "names a function by its symbol, without approve-ai-"
    (expect (approve-ai-backend-name #'approve-ai-gptel) :to-equal "gptel")
    (expect (approve-ai-backend-name 'my-ai) :to-equal "my-ai"))

  (it "has no name for an anonymous function"
    (expect (approve-ai-backend-name (lambda (_) nil)) :to-be nil)))

(describe "approve-ai-request"
  (it "says how to set an AI when none is"
    (test-ai--with-medium
      (let ((approve-ai-backend nil))
        (expect (approve-ai-request "Hi") :to-throw 'user-error))))

  (it "works only for a pull request"
    (with-temp-buffer
      (let ((approve-ai-backend (approve-dev-make-ai-backend '("x"))))
        (expect (approve-ai-request "Hi") :to-throw 'user-error))))

  (it "gives the backend the prompt, the instructions and the pull request"
    (test-ai--with-medium
      (let* ((fake (test-ai--recorder "ok"))
             (approve-ai-backend (car fake))
             (done nil))
        (approve-ai-request "What changed?" :label "asking"
                            :on-done (lambda (answer) (setq done answer)))
        (approve-test-wait-for (lambda () done))
        (let ((request (car (cadr fake))))
          (expect (plist-get request :prompt) :to-equal "What changed?")
          (expect (plist-get request :system) :to-equal approve-ai-system-prompt)
          (expect (plist-get request :pull-request)
                  :to-equal (approve-test-pr-plist "medium"))
          ;; No clone has the branch: the backend decides where to run.
          (expect (plist-get request :directory) :to-be nil)))))

  (it "takes instructions of the caller's own"
    (test-ai--with-medium
      (let* ((fake (test-ai--recorder "ok"))
             (approve-ai-backend (car fake))
             (done nil))
        (approve-ai-request "Hi" :system "Be terse."
                            :on-done (lambda (answer) (setq done answer)))
        (approve-test-wait-for (lambda () done))
        (expect (plist-get (car (cadr fake)) :system) :to-equal "Be terse."))))

  (it "streams the answer, then gives it whole, in the PR buffer"
    (test-ai--with-medium
      (let ((approve-ai-backend (approve-dev-make-ai-backend
                                 '("Line one.\nLine two.\n")))
            (pieces nil) (where nil) (done nil))
        (expect (approve-ai-request "Hi" :label "asking"
                                    :on-text (lambda (text)
                                               (push text pieces)
                                               (setq where (current-buffer)))
                                    :on-done (lambda (answer) (setq done answer)))
                :to-be-truthy)
        (approve-test-wait-for (lambda () done))
        (expect (nreverse pieces) :to-equal '("Line one.\n" "Line two.\n"))
        (expect where :to-be buffer)
        (expect done :to-equal "Line one.\nLine two.")
        (expect (approve-ai-running) :to-be nil))))

  (it "says in the header line what runs, with which AI and for how long"
    (test-ai--with-medium
      (let ((approve-ai-backend (approve-dev-make-ai-backend '("ok") 60))
            (approve-use-nerd-icons nil))
        (spy-on 'approve-ai-backend-name :and-return-value "claude")
        (approve-ai-request "Hi" :label "proposing comments")
        (expect (approve-ai-running) :to-equal "proposing comments")
        (expect (test-ai--header-line)
                :to-match "✦ proposing comments · claude · 0:00")
        (approve-ai-stop)
        (expect (test-ai--header-line) :not :to-match "proposing comments"))))

  (it "counts the minutes and hours it runs"
    (let ((now (current-time)))
      (expect (approve-ai--elapsed (time-subtract now 42)) :to-equal "0:42")
      (expect (approve-ai--elapsed (time-subtract now 125)) :to-equal "2:05")
      (expect (approve-ai--elapsed (time-subtract now 3725)) :to-equal "1:02:05")))

  (it "draws the clock anew each second while the buffer shows"
    (test-ai--with-medium
      (let ((approve-ai-backend (approve-dev-make-ai-backend '("ok") 60)))
        (approve-ai-request "Hi")
        (let ((clock (plist-get approve-ai--running :clock)))
          (expect (timerp clock) :to-be-truthy)
          (expect (timer--repeat-delay clock) :to-equal 1)
          (approve-ai-stop)
          (expect (memq clock timer-list) :to-be nil)))))

  (it "says what failed, and calls the caller's on-error"
    (test-ai--with-medium
      (let ((approve-ai-backend (approve-dev-make-ai-backend
                                 '((error "claude exited with code 1: no credits"))))
            (why nil))
        (spy-on 'message :and-call-through)
        (approve-ai-request "Hi" :label "summing up"
                            :on-error (lambda (message) (setq why message)))
        (approve-test-wait-for (lambda () why))
        (expect why :to-equal "claude exited with code 1: no credits")
        (expect 'message :to-have-been-called-with
                "Approve: %s failed: %s" "summing up"
                "claude exited with code 1: no credits")
        (expect (approve-ai-running) :to-be nil))))

  (it "reports a backend that can't start as a failure"
    (test-ai--with-medium
      (let ((approve-ai-backend (lambda (_) (error "Not with this AI")))
            (debug-on-error nil)
            (why nil))
        (approve-ai-request "Hi" :on-error (lambda (message) (setq why message)))
        (expect why :to-equal "Not with this AI")
        (expect (approve-ai-running) :to-be nil))))

  (it "keeps a failing callback from breaking Approve"
    (test-ai--with-medium
      (let ((approve-ai-backend (approve-dev-make-ai-backend '("ok")))
            (debug-on-error nil))
        (spy-on 'message)
        (approve-ai-request "Hi" :label "asking"
                            :on-done (lambda (_) (error "Boom")))
        (approve-test-wait-for (lambda () (not (approve-ai-running))))
        (approve-test-wait-for
         (lambda () (spy-calls-count 'message)))
        (expect (car (spy-calls-args-for 'message 0))
                :to-equal "Approve: the answer of %s could not be used: %s"))))

  (it "runs a command backend through approve-ai-command"
    (test-ai--with-medium
      (let ((approve-ai-backend '("cat"))
            (done nil))
        (approve-ai-request "The prompt" :system "The rules"
                            :on-done (lambda (answer) (setq done answer)))
        (approve-test-wait-for (lambda () done) 10)
        (expect done :to-equal "The rules\n\nThe prompt")))))

(describe "approve-ai-stop"
  (it "stops the request, calls on-stop, and drops what comes after"
    (test-ai--with-medium
      (let* ((sent nil) (stopped nil) (got nil)
             (approve-ai-backend
              (lambda (request)
                (setq sent request)
                (lambda () (setq stopped t)))))
        (approve-ai-request "Hi" :label "asking"
                            :on-text (lambda (text) (push text got))
                            :on-done (lambda (answer) (push answer got))
                            :on-stop (lambda (_) (push 'stopped got)))
        (spy-on 'message)
        (approve-ai-stop)
        (expect stopped :to-be t)
        (expect 'message :to-have-been-called-with "Approve: stopped %s" "asking")
        (funcall (plist-get sent :on-text) "late")
        (funcall (plist-get sent :on-done) "late")
        (expect got :to-equal '(stopped))
        (expect (approve-ai-running) :to-be nil))))

  (it "says when nothing runs"
    (test-ai--with-medium
      (expect (approve-ai-stop) :to-throw 'user-error)))

  (it "stops the request when the PR buffer is killed"
    (approve-test-with-fixture "medium"
      (let* ((approve-clone-directories nil)
             (stopped nil)
             (approve-ai-backend (lambda (_) (lambda () (setq stopped t))))
             (buffer (approve-test-open-pr "medium")))
        (with-current-buffer buffer
          (approve-ai-request "Hi"))
        (kill-buffer buffer)
        (expect stopped :to-be t)))))

(describe "One request at a time for each pull request"
  (it "stops the one that runs and starts the new one, when the user agrees"
    (test-ai--with-medium
      (let* ((stops 0)
             (approve-ai-backend (lambda (_) (lambda () (cl-incf stops))))
             (old-stopped nil))
        (approve-ai-request "One" :label "proposing comments"
                            :on-stop (lambda (_) (setq old-stopped t)))
        (spy-on 'y-or-n-p :and-return-value t)
        (expect (approve-ai-request "Two" :label "summing up") :to-be-truthy)
        (expect (car (spy-calls-args-for 'y-or-n-p 0))
                :to-match "\\`Stop proposing comments (0:0[0-9]) and start summing up\\? \\'")
        (expect old-stopped :to-be t)
        (expect stops :to-equal 1)
        (expect (approve-ai-running) :to-equal "summing up"))))

  (it "keeps the one that runs when the user says no"
    (test-ai--with-medium
      (let ((approve-ai-backend (lambda (_) #'ignore)))
        (approve-ai-request "One" :label "proposing comments")
        (spy-on 'y-or-n-p :and-return-value nil)
        (expect (approve-ai-request "Two" :label "summing up") :to-be nil)
        (expect (approve-ai-running) :to-equal "proposing comments")))))

(describe "approve-dev-make-ai-backend"
  (it "answers each request with the next answer, the last one again"
    (let ((backend (approve-dev-make-ai-backend '("one" "two")))
          (answers nil))
      (dotimes (_ 3)
        (funcall backend (list :on-done (lambda (answer) (push answer answers)))))
      (approve-test-wait-for (lambda () (= (length answers) 3)))
      (expect (nreverse answers) :to-equal '("one" "two" "two"))))

  (it "answers nothing before it returns, and nothing once stopped"
    (let* ((got nil)
           (stop (funcall (approve-dev-make-ai-backend '("a\nb"))
                          (list :on-text (lambda (text) (push text got))
                                :on-done (lambda (answer) (push answer got))))))
      (expect got :to-be nil)
      (funcall stop)
      (accept-process-output nil 0.05)
      (expect got :to-be nil))))

(describe "Without a backend"
  (it "loads none of the AI's modules with Approve"
    (let ((output
           (with-temp-buffer
             (call-process (expand-file-name invocation-name invocation-directory)
                           nil t nil "-Q" "--batch"
                           "--eval" (format "(setq load-path '%S)" load-path)
                           "--eval" "(progn (require 'approve)
                                     (princ (format \"loaded %S\"
                                       (seq-filter (lambda (feature)
                                                     (string-prefix-p \"approve-ai\"
                                                                      (symbol-name feature)))
                                                   features))))")
             (buffer-string))))
      (expect output :to-match "^loaded nil$"))))

(provide 'test-approve-ai)

;;; test-approve-ai.el ends here
