;;; test-approve-ai-buffer.el --- Tests for an AI's answer buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; The `buffer' output (decision D71): the answer streamed into a
;; read-only markdown buffer of the pull request's own, then put in
;; whole; its header line; failures and stops; a new answer in place
;; of the last.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-ai-buffer)
(require 'approve-test-helpers "helpers")

(defconst test-ai-buffer--name "*approve-ai: acme-example/rocket#202*"
  "The answer buffer of the medium fixture's pull request.")

(defmacro test-ai-buffer--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer; kill its answer buffer after."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let ((approve-clone-directories nil)
           (approve-use-nerd-icons nil)
           (approve-ai-buffer-display-action '(display-buffer-no-window (allow-no-window . t)))
           (buffer (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))
         (when (get-buffer test-ai-buffer--name)
           (kill-buffer test-ai-buffer--name))))))

(defun test-ai-buffer--start ()
  "Start an answer in the buffer output; return its callbacks."
  (approve-ai-buffer-output (list :action 'tested :label "Is this tested?" :name "claude")))

(defun test-ai-buffer--header-line ()
  "Return the answer buffer's header line, without properties."
  (with-current-buffer test-ai-buffer--name
    (substring-no-properties (approve-ai-buffer--header-line))))

(defun test-ai-buffer--text ()
  "Return the answer buffer's text, without properties."
  (with-current-buffer test-ai-buffer--name
    (buffer-substring-no-properties (point-min) (point-max))))

(describe "approve-ai-buffer-output"
  (it "shows the answer as it comes, then whole, in a read-only markdown buffer"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start)))
        (with-current-buffer test-ai-buffer--name
          (expect (derived-mode-p 'approve-ai-buffer-mode 'gfm-view-mode) :to-be-truthy)
          (expect buffer-read-only :to-be-truthy))
        (expect (test-ai-buffer--header-line)
                :to-equal " ✦ Is this tested? · acme-example/rocket#202 · claude · writing…")
        (funcall (plist-get callbacks :on-text) "Line one.\n")
        (funcall (plist-get callbacks :on-text) "Line **two**")
        (expect (test-ai-buffer--text) :to-equal "Line one.\nLine **two**")
        (funcall (plist-get callbacks :on-done) "Line one.\nLine **two**.")
        (expect (test-ai-buffer--text) :to-equal "Line one.\nLine **two**.")
        (expect (test-ai-buffer--header-line)
                :to-equal " ✦ Is this tested? · acme-example/rocket#202 · claude · 0:00"))))

  (it "says what failed after what came, and when it was stopped"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start)))
        (funcall (plist-get callbacks :on-text) "Half an answer")
        (funcall (plist-get callbacks :on-error) "claude exited with code 1: no credit")
        (expect (test-ai-buffer--text)
                :to-equal "Half an answer\n\n✗ claude exited with code 1: no credit\n")
        (expect (test-ai-buffer--header-line) :to-match "· claude · failed\\'"))
      (let ((callbacks (test-ai-buffer--start)))
        (funcall (plist-get callbacks :on-error) "No AI")
        (expect (test-ai-buffer--text) :to-equal "✗ No AI\n"))
      (let ((callbacks (test-ai-buffer--start)))
        (funcall (plist-get callbacks :on-text) "Some")
        (funcall (plist-get callbacks :on-stop) nil)
        (expect (test-ai-buffer--text) :to-equal "Some")
        (expect (test-ai-buffer--header-line) :to-match "· claude · stopped after 0:00\\'"))))

  (it "puts a new answer in place of the last, in the same buffer"
    (test-ai-buffer--with-medium
      (funcall (plist-get (test-ai-buffer--start) :on-done) "First.")
      (let ((first (get-buffer test-ai-buffer--name)))
        (funcall (plist-get (approve-ai-buffer-output (list :label "Sum it up" :name "pi"))
                            :on-text)
                 "Second")
        (expect (get-buffer test-ai-buffer--name) :to-be first)
        (expect (test-ai-buffer--text) :to-equal "Second")
        (expect (test-ai-buffer--header-line) :to-match "\\` ✦ Sum it up · .* · pi · writing…"))))

  (it "shows the buffer, and leaves the focus where it was"
    (test-ai-buffer--with-medium
      (let ((approve-ai-buffer-display-action nil)
            (window (selected-window)))
        (spy-on 'display-buffer :and-call-through)
        (test-ai-buffer--start)
        (expect 'display-buffer :to-have-been-called)
        (expect (selected-window) :to-be window))))

  (it "lets the answer go when its buffer was killed"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start)))
        (kill-buffer test-ai-buffer--name)
        (funcall (plist-get callbacks :on-text) "Late")
        (funcall (plist-get callbacks :on-done) "Late.")
        (funcall (plist-get callbacks :on-error) "Late")
        (funcall (plist-get callbacks :on-stop) nil)
        (expect (get-buffer test-ai-buffer--name) :to-be nil)))))

(provide 'test-approve-ai-buffer)

;;; test-approve-ai-buffer.el ends here
