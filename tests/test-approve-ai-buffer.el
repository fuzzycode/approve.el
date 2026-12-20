;;; test-approve-ai-buffer.el --- Tests for an AI's answer buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; The `buffer' output (decisions D71, D72): the answer streamed into a
;; read-only markdown buffer of the pull request's own, then put in
;; whole; its header line; the question above the answer; failures and
;; stops; a new answer in place of the last; the paths that go to the
;; diff; asking again and copying.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-ai-buffer)
(require 'approve-ai-actions)
(require 'approve-dev)
(require 'approve-test-helpers "helpers")

(defconst test-ai-buffer--name "*approve-ai: acme-example/rocket#202*"
  "The answer buffer of the medium fixture's pull request.")

(defconst test-ai-buffer--path "internal/parser/parser.go"
  "A changed file of the medium fixture.")

(defmacro test-ai-buffer--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer; kill its answer buffer after."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let ((approve-clone-directories nil)
           (approve-use-nerd-icons nil)
           (approve-show-hints nil)
           (approve-ai-actions nil)
           (approve-ai-actions-by-repository nil)
           (approve-ai-buffer-display-action '(display-buffer-no-window (allow-no-window . t)))
           (buffer (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))
         (when (get-buffer test-ai-buffer--name)
           (kill-buffer test-ai-buffer--name))))))

(defun test-ai-buffer--start (&rest more)
  "Start an answer in the buffer output, with MORE of its start; return its callbacks."
  (approve-ai-buffer-output (append more (list :action 'tested :label "Is this tested?"
                                               :name "claude"))))

(defun test-ai-buffer--header-line ()
  "Return the answer buffer's header line, without properties."
  (with-current-buffer test-ai-buffer--name
    (substring-no-properties (approve-ai-buffer--header-line))))

(defun test-ai-buffer--text ()
  "Return the answer buffer's text, without properties."
  (with-current-buffer test-ai-buffer--name
    (buffer-substring-no-properties (point-min) (point-max))))

(defun test-ai-buffer--buttons ()
  "Return the answer buffer's buttons: (TEXT PATH LINE) each, in order."
  (with-current-buffer test-ai-buffer--name
    (let ((buttons nil)
          (button (next-button (point-min) t)))
      (while button
        (push (list (button-label button) (button-get button 'approve-path)
                    (button-get button 'approve-line))
              buttons)
        (setq button (next-button (button-end button))))
      (nreverse buttons))))

(defun test-ai-buffer--goto-line (text)
  "Move point to the diff line of \`test-ai-buffer--path' with TEXT."
  (let ((section (approve-test-find-section 'approve-file-section test-ai-buffer--path)))
    (magit-section-show section)
    (goto-char (oref section start))
    (search-forward text)
    (beginning-of-line)))

(describe "approve-ai-buffer-output"
  (it "shows the answer as it comes, then whole, in a read-only markdown buffer"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start)))
        (with-current-buffer test-ai-buffer--name
          (expect (derived-mode-p 'approve-ai-buffer-mode 'gfm-view-mode) :to-be-truthy)
          (expect buffer-read-only :to-be-truthy))
        (expect (test-ai-buffer--header-line)
                :to-equal " ✦ Is this tested? · #202 · claude · writing…")
        (funcall (plist-get callbacks :on-text) "Line one.\n")
        (funcall (plist-get callbacks :on-text) "Line **two**")
        (expect (test-ai-buffer--text) :to-equal "Line one.\nLine **two**")
        (funcall (plist-get callbacks :on-done) "Line one.\nLine **two**.")
        (expect (test-ai-buffer--text) :to-equal "Line one.\nLine **two**.")
        (expect (test-ai-buffer--header-line)
                :to-equal " ✦ Is this tested? · #202 · claude · 0:00"))))

  (it "says what it is about, and puts the question above the answer"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start :about "Line a.el:42"
                                              :slots '((question . "Why?\nAnd how?")
                                                       (lines . "the lines")))))
        (expect (test-ai-buffer--header-line)
                :to-equal " ✦ Is this tested? · #202 · Line a.el:42 · claude · writing…")
        (expect (test-ai-buffer--text) :to-equal "> Why?\n> And how?\n\n")
        (funcall (plist-get callbacks :on-text) "Because")
        (funcall (plist-get callbacks :on-done) "Because.")
        (expect (test-ai-buffer--text) :to-equal "> Why?\n> And how?\n\nBecause."))
      (let ((callbacks (test-ai-buffer--start :slots '((question . "Why?")))))
        (funcall (plist-get callbacks :on-error) "No AI")
        (expect (test-ai-buffer--text) :to-equal "> Why?\n\n✗ No AI\n"))))

  (it "says what failed after what came, and when it was stopped"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start)))
        (funcall (plist-get callbacks :on-text) "Half an answer")
        (funcall (plist-get callbacks :on-error) "claude exited with code 1: no credit")
        (expect (test-ai-buffer--text)
                :to-equal "Half an answer\n\n✗ claude exited with code 1: no credit\n")
        (with-current-buffer test-ai-buffer--name
          (expect (get-text-property (1- (point-max)) 'font-lock-face) :to-be 'error))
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

  (it "shows the buffer, unless a window does, and leaves the focus where it was"
    (test-ai-buffer--with-medium
      (let ((approve-ai-buffer-display-action nil)
            (window (selected-window)))
        (spy-on 'display-buffer :and-call-through)
        (test-ai-buffer--start)
        (expect 'display-buffer :to-have-been-called-times 1)
        (expect (selected-window) :to-be window)
        (test-ai-buffer--start)
        (expect 'display-buffer :to-have-been-called-times 1))))

  (it "names its keys at the right of the header line, with hints on"
    (test-ai-buffer--with-medium
      (test-ai-buffer--start)
      (let ((approve-show-hints t))
        (expect (test-ai-buffer--header-line)
                :to-match "writing… +a ask again · y copy · q quit\\'"))))

  (it "lets the answer go when its buffer was killed"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start)))
        (kill-buffer test-ai-buffer--name)
        (funcall (plist-get callbacks :on-text) "Late")
        (funcall (plist-get callbacks :on-done) "Late.")
        (funcall (plist-get callbacks :on-error) "Late")
        (funcall (plist-get callbacks :on-stop) nil)
        (expect (get-buffer test-ai-buffer--name) :to-be nil)))))

(describe "The paths in an answer"
  (it "are buttons when they are the pull request's files, with a line or not"
    (test-ai-buffer--with-medium
      (funcall (plist-get (test-ai-buffer--start) :on-done)
               (concat "See `" test-ai-buffer--path ":13`, and "
                       test-ai-buffer--path ":20-24.\n"
                       "Also " test-ai-buffer--path ". Not b/" test-ai-buffer--path
                       ", nor other/parser.go:3."))
      (expect (test-ai-buffer--buttons)
              :to-equal `((,(concat test-ai-buffer--path ":13") ,test-ai-buffer--path 13)
                          (,(concat test-ai-buffer--path ":20-24") ,test-ai-buffer--path 20)
                          (,test-ai-buffer--path ,test-ai-buffer--path nil)))))

  (it "come when the answer stops or fails too, from what came"
    (test-ai-buffer--with-medium
      (let ((callbacks (test-ai-buffer--start)))
        (funcall (plist-get callbacks :on-text) (concat "In " test-ai-buffer--path ":13"))
        (expect (test-ai-buffer--buttons) :to-be nil)
        (funcall (plist-get callbacks :on-stop) nil)
        (expect (length (test-ai-buffer--buttons)) :to-be 1))
      (let ((callbacks (test-ai-buffer--start)))
        (funcall (plist-get callbacks :on-text) (concat "In " test-ai-buffer--path))
        (funcall (plist-get callbacks :on-error) "Lost")
        (expect (length (test-ai-buffer--buttons)) :to-be 1))))

  (it "go to the line in the diff, or to the file, in the pull request's buffer"
    (test-ai-buffer--with-medium
      (funcall (plist-get (test-ai-buffer--start) :on-done)
               (concat test-ai-buffer--path ":13 and " test-ai-buffer--path))
      (let ((pr (current-buffer))
            (where nil))
        (spy-on 'approve-nav-goto-diff-line
                :and-call-fake (lambda (_context) (setq where (current-buffer))))
        (with-current-buffer test-ai-buffer--name
          (goto-char (point-min))
          (push-button)
          (expect 'approve-nav-goto-diff-line
                  :to-have-been-called-with
                  (list :kind 'line :path test-ai-buffer--path :side "RIGHT" :line 13))
          (forward-button 1)
          (push-button)
          (expect 'approve-nav-goto-diff-line
                  :to-have-been-called-with (list :kind 'code :path test-ai-buffer--path))
          (expect where :to-be pr)))))

  (it "say so when the pull request's buffer is gone"
    (test-ai-buffer--with-medium
      (funcall (plist-get (test-ai-buffer--start) :on-done) test-ai-buffer--path)
      (kill-buffer (current-buffer))
      (with-current-buffer test-ai-buffer--name
        (goto-char (point-min))
        (expect (push-button) :to-throw 'user-error (list (format-message "The pull request's buffer is gone")))))))

(describe "Asking again and copying"
  (it "asks again: the same action on the same place, a question anew"
    (test-ai-buffer--with-medium
      (let* ((prompts nil)
             (approve-ai-backend (approve-dev-make-ai-backend
                                  (lambda (request) (push (plist-get request :prompt) prompts) "ok")))
             (approve-ai-actions '((ask :label "Ask" :prompt "{question}\n\n{lines}")))
             (pr (current-buffer)))
        (test-ai-buffer--goto-line "if err != nil {")
        (let ((lines (approve-text-lines (plist-get (approve-ai-here) :lines))))
          (spy-on 'read-string :and-return-value "Why?")
          (approve-ai-run-action 'ask)
          (approve-test-wait-for (lambda () (not (approve-ai-running))))
          (goto-char (point-min))
          (spy-on 'read-string :and-return-value "And then?")
          (with-current-buffer test-ai-buffer--name
            (approve-ai-buffer-again))
          (with-current-buffer pr
            (approve-test-wait-for (lambda () (not (approve-ai-running)))))
          (expect prompts :to-equal (list (concat "And then?\n\n" lines)
                                          (concat "Why?\n\n" lines)))
          (expect (test-ai-buffer--text) :to-equal "> And then?\n\nok")))))

  (it "has nothing to ask again without an action, or its pull request's buffer"
    (test-ai-buffer--with-medium
      (approve-ai-buffer-output (list :label "Direct" :name "claude"))
      (with-current-buffer test-ai-buffer--name
        (expect (approve-ai-buffer-again) :to-throw 'user-error '("Nothing to ask again here")))
      (test-ai-buffer--start)
      (kill-buffer (current-buffer))
      (with-current-buffer test-ai-buffer--name
        (expect (approve-ai-buffer-again)
                :to-throw 'user-error (list (format-message "The pull request's buffer is gone"))))))

  (it "copies the question and the answer, as markdown"
    (test-ai-buffer--with-medium
      (funcall (plist-get (test-ai-buffer--start :slots '((question . "Why?"))) :on-done)
               "Because.\n")
      (let ((kill-ring nil)
            (inhibit-message t))
        (with-current-buffer test-ai-buffer--name
          (approve-ai-buffer-copy))
        (expect (car kill-ring) :to-equal "> Why?\n\nBecause."))))

  (it "is on a, y and q, and on a, gy and q in evil's normal state"
    (expect (keymap-lookup approve-ai-buffer-mode-map "a") :to-be 'approve-ai-buffer-again)
    (expect (keymap-lookup approve-ai-buffer-mode-map "y") :to-be 'approve-ai-buffer-copy)
    (expect (keymap-lookup approve-ai-buffer-mode-map "q") :to-be 'quit-window)
    (let ((bound nil))
      (cl-letf (((symbol-function 'evil-define-key*)
                 (lambda (state map key def) (push (list state map (key-description key) def) bound)))
                ((symbol-function 'evil-set-initial-state) #'ignore)
                ((symbol-function 'evil-add-command-properties) #'ignore))
        (load "approve-evil" nil t)
        (approve-evil-setup-ai-buffer))
      (dolist (binding '(("a" . approve-ai-buffer-again) ("g y" . approve-ai-buffer-copy)
                         ("q" . quit-window)))
        (expect (member (list 'normal approve-ai-buffer-mode-map (car binding) (cdr binding))
                        bound)
                :to-be-truthy)))))

(provide 'test-approve-ai-buffer)

;;; test-approve-ai-buffer.el ends here
