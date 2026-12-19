;;; test-approve-ai-command.el --- Tests for the command adapter -*- lexical-binding: t; -*-

;;; Commentary:

;; An AI that is a command, a CLI's print mode (decision D70), run
;; for real with sh and cat: the prompt on its input, the
;; instructions in a {system} slot or before the prompt, the output
;; streamed then whole, failures with their exit code and error
;; output, where it runs, and stopping it.

;;; Code:

(require 'buttercup)
(require 'approve-ai-command)
(require 'approve-test-helpers "helpers")

(defun test-ai-command--run (command &rest request)
  "Run COMMAND for REQUEST, a plist, and return what happened.
The value is a plist: :pieces, what :on-text got, in order; :done,
the answer; :error, the failure; :stop, the stop function."
  (let* ((result (list :pieces nil :done nil :error nil))
         (stop (approve-ai-command
                command
                (append request
                        (list :on-text (lambda (text)
                                         (plist-put result :pieces
                                                    (append (plist-get result :pieces)
                                                            (list text))))
                              :on-done (lambda (answer) (plist-put result :done answer))
                              :on-error (lambda (why) (plist-put result :error why)))))))
    (plist-put result :stop stop)))

(defun test-ai-command--wait (result)
  "Wait until RESULT, from `test-ai-command--run', is done or failed."
  (approve-test-wait-for (lambda () (or (plist-get result :done) (plist-get result :error)))
                         10)
  result)

(describe "approve-ai-command"
  (it "gives the prompt on the input, the instructions before it"
    (let ((result (test-ai-command--wait
                   (test-ai-command--run "cat" :prompt "The diff" :system "Be brief."))))
      (expect (plist-get result :done) :to-equal "Be brief.\n\nThe diff")))

  (it "gives the prompt alone without instructions"
    (let ((result (test-ai-command--wait (test-ai-command--run '("cat") :prompt "The diff"))))
      (expect (plist-get result :done) :to-equal "The diff")))

  (it "puts the instructions where an argument has {system}"
    (let ((result (test-ai-command--wait
                   (test-ai-command--run
                    '("sh" "-c" "printf '[%s]' \"$1\"; cat" "sh" "--rules={system}")
                    :prompt "The diff" :system "Be brief."))))
      (expect (plist-get result :done) :to-equal "[--rules=Be brief.]The diff")))

  (it "splits a string as a shell would"
    (let ((result (test-ai-command--wait
                   (test-ai-command--run "sh -c 'echo \"one two\"'" :prompt ""))))
      (expect (plist-get result :done) :to-equal "one two")))

  (it "streams the output as it comes, then gives it whole and trimmed"
    (let ((result (test-ai-command--wait
                   (test-ai-command--run '("sh" "-c" "echo one; sleep 0.2; echo two")
                                         :prompt ""))))
      (expect (apply #'concat (plist-get result :pieces)) :to-equal "one\ntwo\n")
      (expect (length (plist-get result :pieces)) :to-be-greater-than 1)
      (expect (plist-get result :done) :to-equal "one\ntwo")))

  (it "keeps the text as UTF-8 both ways"
    (let ((result (test-ai-command--wait (test-ai-command--run "cat" :prompt "Räksmörgås ✦"))))
      (expect (plist-get result :done) :to-equal "Räksmörgås ✦")))

  (it "says how a command failed: its exit code and the last line of its errors"
    (let ((result (test-ai-command--wait
                   (test-ai-command--run
                    '("sh" "-c" "echo partial; echo warming up >&2; echo 'no credits' >&2; exit 3")
                    :prompt ""))))
      (expect (plist-get result :done) :to-be nil)
      (expect (plist-get result :error) :to-equal "sh exited with code 3: no credits")))

  (it "keeps its error output out of the answer"
    (let ((result (test-ai-command--wait
                   (test-ai-command--run '("sh" "-c" "echo noise >&2; echo answer")
                                         :prompt ""))))
      (expect (plist-get result :done) :to-equal "answer")))

  (it "runs in the request's directory"
    (let* ((directory (make-temp-file "approve-ai-test-" t))
           (result (unwind-protect
                       (test-ai-command--wait
                        (test-ai-command--run "pwd" :prompt "" :directory directory))
                     (delete-directory directory t))))
      (expect (file-truename (plist-get result :done))
              :to-equal (file-truename directory))))

  (it "runs in an empty temporary directory without one, gone after"
    (let* ((result (test-ai-command--wait
                    (test-ai-command--run '("sh" "-c" "pwd; ls -A | wc -l") :prompt "")))
           (lines (split-string (plist-get result :done) "\n")))
      (expect (file-name-nondirectory (car lines)) :to-match "\\`approve-ai-")
      (expect (string-trim (cadr lines)) :to-equal "0")
      (expect (file-exists-p (car lines)) :to-be nil)))

  (it "stops the command, which then says nothing"
    (let* ((result (test-ai-command--run '("sh" "-c" "sleep 10; echo late") :prompt ""))
           (processes (lambda ()
                        (seq-filter (lambda (process)
                                      (string-prefix-p "approve-ai" (process-name process)))
                                    (process-list)))))
      (expect (funcall processes) :not :to-be nil)
      (funcall (plist-get result :stop))
      (accept-process-output nil 0.2)
      (expect (funcall processes) :to-be nil)
      (expect (plist-get result :done) :to-be nil)
      (expect (plist-get result :error) :to-be nil)))

  (it "signals an error when the program isn't found"
    (expect (approve-ai-command "approve-no-such-program -p"
                                (list :prompt "" :on-done #'ignore :on-error #'ignore))
            :to-throw 'error))

  (it "names a command by its program"
    (expect (approve-ai-command-name "/opt/bin/claude -p") :to-equal "claude")
    (expect (approve-ai-command-name '("pi" "-p")) :to-equal "pi")))

(provide 'test-approve-ai-command)

;;; test-approve-ai-command.el ends here
