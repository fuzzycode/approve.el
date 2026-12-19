;;; test-approve-ai-packages.el --- Tests for the gptel and llm adapters -*- lexical-binding: t; -*-

;;; Commentary:

;; The adapters to gptel and llm (decision D70), with neither package
;; installed: each stands in for its package with functions that
;; answer as the package does.  The tests check what each adapter
;; sends, how it turns the package's answers into :on-text, :on-done
;; and :on-error, how it stops, and what it says when its package is
;; missing.

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'approve-ai-gptel)
(require 'approve-ai-llm)

(defmacro test-ai-packages--providing (feature &rest body)
  "Run BODY as if FEATURE were loaded, and not after."
  (declare (indent 1) (debug t))
  `(progn
     (push ,feature features)
     (unwind-protect (progn ,@body)
       (setq features (delq ,feature features)))))

(defun test-ai-packages--request (log)
  "Return a request whose callbacks push what they get on LOG's car."
  (list :prompt "The diff" :system "Be brief." :directory nil
        :on-text (lambda (text) (push (list 'text text) (car log)))
        :on-done (lambda (answer) (push (list 'done answer) (car log)))
        :on-error (lambda (why) (push (list 'error why) (car log)))))

(describe "approve-ai-gptel"
  (it "says gptel is needed when it isn't installed"
    (expect (locate-library "gptel") :to-be nil)
    (expect (approve-ai-gptel (test-ai-packages--request (list nil)))
            :to-throw 'error))

  (describe "with gptel"
    (let (sent callback info-stream aborted tools)
      (before-each
        (setq sent nil callback nil aborted nil tools 'unset)
        (fset 'gptel-request
              (lambda (prompt &rest keys)
                (setq sent (cons prompt keys)
                      callback (plist-get keys :callback)
                      tools (bound-and-true-p gptel-use-tools))
                (list 'fsm)))
        (fset 'gptel-abort (lambda (buffer) (setq aborted buffer))))
      (after-each
        (fmakunbound 'gptel-request)
        (fmakunbound 'gptel-abort))

      (it "sends the prompt and the instructions, streaming, without tools"
        (test-ai-packages--providing 'gptel
          (approve-ai-gptel (test-ai-packages--request (list nil)))
          (expect (car sent) :to-equal "The diff")
          (expect (plist-get (cdr sent) :system) :to-equal "Be brief.")
          (expect (plist-get (cdr sent) :stream) :to-be t)
          (expect tools :to-be nil)))

      (it "streams the pieces, then gives the answer whole"
        (test-ai-packages--providing 'gptel
          (let ((log (list nil)))
            (approve-ai-gptel (test-ai-packages--request log))
            (funcall callback "One " '(:stream t))
            (funcall callback '(reasoning . "thinking") '(:stream t))
            (funcall callback "two.\n" '(:stream t))
            (funcall callback t '(:stream t))
            (expect (reverse (car log))
                    :to-equal '((text "One ") (text "two.\n") (done "One two."))))))

      (it "gives the answer whole when gptel doesn't stream"
        (test-ai-packages--providing 'gptel
          (let ((log (list nil)))
            (approve-ai-gptel (test-ai-packages--request log))
            (funcall callback " All of it. " nil)
            (expect (car log) :to-equal '((done "All of it.")))
            (ignore info-stream))))

      (it "says what failed, with gptel's status"
        (test-ai-packages--providing 'gptel
          (let ((log (list nil)))
            (approve-ai-gptel (test-ai-packages--request log))
            (funcall callback nil '(:status "HTTP 401: invalid key"))
            (expect (car log) :to-equal '((error "gptel: HTTP 401: invalid key"))))))

      (it "stops through gptel-abort, in a buffer of the request's own"
        (test-ai-packages--providing 'gptel
          (let* ((log (list nil))
                 (stop (approve-ai-gptel (test-ai-packages--request log))))
            (funcall stop)
            (expect (bufferp aborted) :to-be-truthy)
            (expect (buffer-live-p aborted) :to-be nil)
            (funcall callback 'abort nil)
            (expect (car log) :to-be nil)))))))

(describe "approve-ai-llm"
  (it "says llm is needed when it isn't installed"
    (expect (locate-library "llm") :to-be nil)
    (let ((approve-ai-llm-provider 'provider))
      (expect (approve-ai-llm (test-ai-packages--request (list nil))) :to-throw 'error)))

  (it "says a provider is needed when none is set"
    (test-ai-packages--providing 'llm
      (let ((approve-ai-llm-provider nil))
        (expect (approve-ai-llm (test-ai-packages--request (list nil))) :to-throw 'error))))

  (describe "with llm"
    (let (made partial done failed canceled)
      (before-each
        (setq made nil partial nil done nil failed nil canceled nil)
        (fset 'llm-make-chat-prompt
              (lambda (content &rest keys) (setq made (cons content keys)) 'prompt))
        (fset 'llm-chat-streaming
              (lambda (provider prompt on-partial on-done on-error &optional _)
                (setq partial on-partial done on-done failed on-error)
                (list 'handle provider prompt)))
        (fset 'llm-cancel-request (lambda (handle) (setq canceled handle))))
      (after-each
        (fmakunbound 'llm-make-chat-prompt)
        (fmakunbound 'llm-chat-streaming)
        (fmakunbound 'llm-cancel-request))

      (it "sends the prompt to the provider, the instructions as its context"
        (test-ai-packages--providing 'llm
          (let ((approve-ai-llm-provider 'my-provider))
            (approve-ai-llm (test-ai-packages--request (list nil)))
            (expect made :to-equal '("The diff" :context "Be brief.")))))

      (it "gives :on-text what is new of the text so far, then the answer"
        (test-ai-packages--providing 'llm
          (let ((approve-ai-llm-provider 'my-provider)
                (log (list nil)))
            (approve-ai-llm (test-ai-packages--request log))
            (funcall partial "One")
            (funcall partial "One two")
            (funcall partial "One two")
            (funcall done "One two.\n")
            (expect (reverse (car log))
                    :to-equal '((text "One") (text " two") (done "One two."))))))

      (it "says what failed"
        (test-ai-packages--providing 'llm
          (let ((approve-ai-llm-provider 'my-provider)
                (log (list nil)))
            (approve-ai-llm (test-ai-packages--request log))
            (funcall failed 'error "connection refused")
            (expect (car log) :to-equal '((error "llm: connection refused"))))))

      (it "stops through llm-cancel-request"
        (test-ai-packages--providing 'llm
          (let* ((approve-ai-llm-provider 'my-provider)
                 (log (list nil))
                 (stop (approve-ai-llm (test-ai-packages--request log))))
            (funcall stop)
            (expect canceled :to-equal '(handle my-provider prompt))
            (funcall done "late")
            (expect (car log) :to-be nil)))))))

(provide 'test-approve-ai-packages)

;;; test-approve-ai-packages.el ends here
