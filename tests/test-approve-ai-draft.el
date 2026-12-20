;;; test-approve-ai-draft.el --- Tests for the AI's drafts in inputs -*- lexical-binding: t; -*-

;;; Commentary:

;; Drafts (decision D73): C-c C-g in an input runs the user's action
;; for its kind, and the answer replaces the text (or the region) as
;; one change undo takes back, with the attribution after it; what the
;; header line says meanwhile; choosing among several; the input
;; closed first; the key and its hint only with an AI.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-ai-draft)
(require 'approve-dev)
(require 'approve-test-helpers "helpers")

(defconst test-ai-draft--path "internal/parser/parser.go"
  "A changed file of the medium fixture.")

(defconst test-ai-draft--thread "PRRT_kwDO85-qIzFQYiTYBM"
  "A thread of the medium fixture, on `test-ai-draft--path'.")

(defconst test-ai-draft--body
  '(body :label "Draft the body" :when review-body :prompt "Rewrite:\n\n{text}")
  "A draft of the review's body.")

(defvar test-ai-draft--pr nil
  "The medium fixture's PR buffer, which inputs are opened from.")

(defmacro test-ai-draft--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer, with no actions or clones.
The input buffers it opens are killed after."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let* ((approve-clone-directories nil)
            (approve-use-nerd-icons nil)
            (approve-ai-actions nil)
            (approve-ai-actions-by-repository nil)
            (approve-ai-attribution "")
            (approve-ai-backend nil)
            (test-ai-draft--pr (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer test-ai-draft--pr ,@body)
         (dolist (buffer (buffer-list))
           (when (string-prefix-p "*approve-input" (buffer-name buffer))
             (with-current-buffer buffer
               (setq approve-input--done t))
             (kill-buffer buffer)))
         (when (buffer-live-p test-ai-draft--pr)
           (kill-buffer test-ai-draft--pr))))))

(defun test-ai-draft--open (&rest args)
  "Open an input from the PR buffer with ARGS; return it.
A review body by default."
  (with-current-buffer test-ai-draft--pr
    (apply #'approve-input-read
           (append args (list :prompt "Review body" :target '(review-body)
                              :name "review body")))))

(defun test-ai-draft--text (input)
  "Return the text of INPUT, without properties."
  (with-current-buffer input
    (buffer-substring-no-properties (point-min) (point-max))))

(defun test-ai-draft--header (input)
  "Return the header line of INPUT, without properties."
  (with-current-buffer input
    (substring-no-properties (approve-input--header-line))))

(defun test-ai-draft--backend (log &optional answer)
  "Return a fake backend that pushes each request to the car of LOG.
It answers ANSWER, or never when ANSWER is nil: the test calls the
request's callbacks itself."
  (lambda (request)
    (push request (car log))
    (when answer
      (run-at-time 0 nil (lambda () (funcall (plist-get request :on-done) answer))))
    #'ignore))

(describe "approve-ai-draft-here"
  (it "says what the input is for and what it says"
    (test-ai-draft--with-medium
      (let ((input (test-ai-draft--open :initial "My notes\n\n")))
        (with-current-buffer input
          (let ((place (plist-get (approve-ai-draft-here) :input)))
            (expect (plist-get place :kind) :to-be 'review-body)
            (expect (plist-get place :target) :to-equal '(review-body))
            (expect (plist-get place :prompt) :to-equal "Review body")
            (expect (plist-get place :text) :to-equal "My notes")
            (expect (plist-get place :buffer) :to-be input)
            ;; The region's text, when one is active.
            (transient-mark-mode 1)
            (goto-char (point-min))
            (set-mark (+ (point) 2))
            (expect (plist-get (plist-get (approve-ai-draft-here) :input) :text)
                    :to-equal "My"))))))

  (it "has the lines a comment is on, its file, and the thread a reply is on"
    (test-ai-draft--with-medium
      (let ((section (approve-test-find-section 'approve-file-section test-ai-draft--path)))
        (magit-section-show section)
        (goto-char (oref section start))
        (search-forward "if err != nil {"))
      (let* ((lines (approve-context-at-point))
             (comment (approve-input-read :prompt "Comment" :lines lines :name "c"
                                          :target (list 'comment test-ai-draft--path
                                                        "RIGHT" 13 nil nil)))
             (reply (approve-input-read :prompt "Reply" :name "r"
                                        :target (list 'reply test-ai-draft--thread))))
        (let ((place (with-current-buffer comment (approve-ai-draft-here))))
          (expect (plist-get (plist-get place :input) :kind) :to-be 'comment)
          (expect (plist-get place :lines) :to-equal lines)
          (expect (plist-get place :file) :to-equal test-ai-draft--path)
          (expect (plist-get place :thread) :to-be nil))
        (let ((place (with-current-buffer reply (approve-ai-draft-here))))
          (expect (plist-get place :thread) :to-equal test-ai-draft--thread)
          (expect (plist-get place :lines) :to-be nil)
          ;; {at-point} in an input is what it is on.
          (expect (approve-ai-slot-at-point place)
                  :to-equal (approve-text-thread test-ai-draft--thread)))))))

(describe "approve-ai-draft"
  (it "replaces the text with the draft, as one change that undo takes back"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-backend (test-ai-draft--backend log "A body.\n"))
             (approve-ai-actions (list test-ai-draft--body))
             (input (test-ai-draft--open :initial "My notes")))
        (with-current-buffer input
          (approve-ai-draft))
        (approve-test-wait-for (lambda () (equal (test-ai-draft--text input) "A body.")))
        (expect (plist-get (car (car log)) :prompt) :to-equal "Rewrite:\n\nMy notes")
        (with-current-buffer input
          (expect (point) :to-be (point-max))
          (let ((last-command nil))
            (undo)))
        (expect (test-ai-draft--text input) :to-equal "My notes"))))

  (it "replaces the region alone, when one is active"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-backend (test-ai-draft--backend log "better"))
             (approve-ai-actions (list test-ai-draft--body))
             (input (test-ai-draft--open :initial "Keep this, fix that.")))
        (with-current-buffer input
          (transient-mark-mode 1)
          (goto-char 12)
          (set-mark 20)
          (approve-ai-draft)
          (expect (region-active-p) :not :to-be-truthy))
        (expect (plist-get (car (car log)) :prompt) :to-equal "Rewrite:\n\nfix that")
        (approve-test-wait-for (lambda () (string-search "better" (test-ai-draft--text input))))
        (expect (test-ai-draft--text input) :to-equal "Keep this, better."))))

  (it "ends the draft with the attribution when it is set, once"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-attribution "_Drafted with an AI._")
             (approve-ai-backend (test-ai-draft--backend log))
             (approve-ai-actions (list test-ai-draft--body))
             (input (test-ai-draft--open)))
        (with-current-buffer input
          (approve-ai-draft))
        (funcall (plist-get (car (car log)) :on-done) "A body.")
        (expect (test-ai-draft--text input) :to-equal "A body.\n\n_Drafted with an AI._")
        (with-current-buffer input
          (approve-ai-draft))
        (funcall (plist-get (car (car log)) :on-done) "Another.\n\n_Drafted with an AI._")
        (expect (test-ai-draft--text input) :to-equal "Another.\n\n_Drafted with an AI._"))))

  (it "drafts one line in a title, without the attribution"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-attribution "_Drafted with an AI._")
             (approve-ai-backend (test-ai-draft--backend log))
             (approve-ai-actions '((title :label "Title" :when title :prompt "{diff}")))
             (input (approve-input-read :prompt "Title" :target '(title) :name "title"
                                        :single-line t :initial "Old")))
        (with-current-buffer input
          (approve-ai-draft))
        (funcall (plist-get (car (car log)) :on-done) "\nFix the parser\n\nBecause.")
        (expect (test-ai-draft--text input) :to-equal "Fix the parser"))))

  (it "says while it runs, in the input's header line, with its key hint otherwise"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-backend (test-ai-draft--backend log))
             (approve-ai-actions (list test-ai-draft--body))
             (input (test-ai-draft--open :initial "x")))
        (expect (test-ai-draft--header input) :to-match "C-c C-c send · C-c C-k abort · C-c C-g draft")
        (with-current-buffer input
          (approve-ai-draft))
        (expect (test-ai-draft--header input) :to-match "\\` Review body · ✦ Draft the body · 0:00 ")
        (expect (test-ai-draft--header input) :not :to-match "C-c C-g")
        (expect (approve-ai-running) :to-equal "Draft the body")
        (funcall (plist-get (car (car log)) :on-done) "Done.")
        (expect (test-ai-draft--header input) :not :to-match "✦")
        (expect (approve-ai-running) :to-be nil))))

  (it "ends what the header line says when it fails or is stopped, and keeps the text"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-backend (test-ai-draft--backend log))
             (approve-ai-actions (list test-ai-draft--body))
             (input (test-ai-draft--open :initial "Mine")))
        (with-current-buffer input
          (approve-ai-draft))
        (funcall (plist-get (car (car log)) :on-error) "No credit")
        (expect (test-ai-draft--header input) :not :to-match "✦")
        (with-current-buffer input
          (approve-ai-draft))
        (approve-ai-stop)
        (expect (test-ai-draft--header input) :not :to-match "✦")
        (expect (test-ai-draft--text input) :to-equal "Mine"))))

  (it "asks which draft when several apply, and says when none does"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-backend (test-ai-draft--backend log))
             (approve-ai-actions `(,test-ai-draft--body
                                   (short :label "Shorter" :output input :prompt "Shorten {text}")
                                   (reply :label "Reply" :when reply :prompt "{thread}")
                                   (sum :label "Sum it up" :prompt "{title}")))
             (input (test-ai-draft--open :initial "Long text")))
        (spy-on 'completing-read :and-return-value "Shorter")
        (with-current-buffer input
          (approve-ai-draft))
        (expect (nth 1 (spy-calls-args-for 'completing-read 0))
                :to-equal '(("Draft the body" . body) ("Shorter" . short)))
        (expect (plist-get (car (car log)) :prompt) :to-equal "Shorten Long text")
        (approve-ai-stop)
        (let ((approve-ai-actions '((reply :label "Reply" :when reply :prompt "{thread}"))))
          (with-current-buffer input
            (expect (approve-ai-draft)
                    :to-throw 'user-error
                    (list (format-message "No AI action drafts %s: see `approve-ai-actions'"
                                          "the review's body"))))))))

  (it "shows the prompt to edit first with a prefix argument"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (approve-ai-backend (test-ai-draft--backend log))
             (approve-ai-actions (list test-ai-draft--body))
             (input (test-ai-draft--open :initial "Notes")))
        (with-current-buffer input
          (approve-ai-draft t))
        (expect (car log) :to-be nil)
        (with-current-buffer "*approve-input: AI prompt body*"
          (expect (approve-input-text) :to-equal "Rewrite:\n\nNotes")
          (goto-char (point-max))
          (insert " Briefly.")
          (approve-input-commit))
        (expect (plist-get (car (car log)) :prompt) :to-equal "Rewrite:\n\nNotes Briefly.")
        (funcall (plist-get (car (car log)) :on-done) "Short.")
        (expect (test-ai-draft--text input) :to-equal "Short."))))

  (it "puts the draft in the kill ring when the input closed before it came"
    (test-ai-draft--with-medium
      (let* ((log (list nil))
             (kill-ring nil)
             (approve-ai-backend (test-ai-draft--backend log))
             (approve-ai-actions (list test-ai-draft--body))
             (input (test-ai-draft--open :initial "Notes")))
        (with-current-buffer input
          (approve-ai-draft)
          (approve-input-abort))
        (funcall (plist-get (car (car log)) :on-done) "A body.")
        (expect (current-kill 0) :to-equal "A body."))))

  (it "drafts nothing in an input that isn't for a kind of text"
    (test-ai-draft--with-medium
      (let* ((approve-ai-backend (test-ai-draft--backend (list nil)))
             (approve-ai-actions (list test-ai-draft--body))
             (input (approve-input-read :prompt "Prompt" :name "prompt")))
        (with-current-buffer input
          (expect (approve-ai-draft)
                  :to-throw 'user-error '("There is nothing for the AI to draft here"))
          (expect (approve-ai-draft-hints) :to-be nil))))))

(describe "Drafts and the AI menu"
  (it "are drafts by their :when's kinds of input, their output, or {text}"
    (expect (approve-ai-input-action-p '(:prompt "x" :when review-body)) :to-be-truthy)
    (expect (approve-ai-input-action-p '(:prompt "x" :when (lines reply))) :to-be-truthy)
    (expect (approve-ai-input-action-p '(:prompt "x" :output input)) :to-be-truthy)
    (expect (approve-ai-input-action-p '(:prompt "Fix {text}")) :to-be-truthy)
    (expect (approve-ai-input-action-p '(:prompt "{lines}" :when lines)) :not :to-be-truthy))

  (it "apply in inputs alone, of a kind their :when names, else in any"
    (let ((input '(:input (:kind reply)))
          (line '(:lines (:kind line))))
      (expect (approve-ai-action-applies-p '(:prompt "x" :when (reply comment)) input)
              :to-be-truthy)
      (expect (approve-ai-action-applies-p '(:prompt "x" :when review-body) input)
              :not :to-be-truthy)
      (expect (approve-ai-action-applies-p '(:prompt "Fix {text}") input) :to-be-truthy)
      (expect (approve-ai-action-applies-p '(:prompt "x" :when review-body) line)
              :not :to-be-truthy)
      ;; An action of the menu never applies in an input.
      (expect (approve-ai-action-applies-p '(:prompt "{title}") input) :not :to-be-truthy)
      (expect (approve-ai-action-applies-p '(:prompt "{title}") line) :to-be-truthy)
      (expect (approve-ai--why-not '(:label "Body" :prompt "x" :when review-body) line)
              :to-equal "Body drafts the text of an input: C-c C-g there")
      (expect (approve-ai--why-not '(:label "Body" :prompt "x" :when (review-body reply))
                                   input)
              :to-equal "Body drafts the review's body or a reply")))

  (it "are left out of the AI menu, and get no key there"
    (test-ai-draft--with-medium
      (let ((approve-ai-actions (list test-ai-draft--body
                                      '(sum :label "Sum it up" :prompt "{title}"))))
        (setq approve-ai--menu-here (approve-ai-here))
        (expect (mapcar (lambda (action) (plist-get action :key)) (approve-ai-actions-here))
                :to-equal '(nil "s"))
        (expect (mapcar (lambda (suffix)
                          (plist-get (if (keywordp (cadr suffix)) (cdr suffix) (nth 2 suffix))
                                     :description))
                        (approve-ai--menu-suffixes nil))
                :to-equal '("Sum it up"))))))

(describe "C-c C-g"
  (it "is in input buffers only when an AI is set"
    (let ((approve-ai-backend nil))
      (expect (keymap-lookup approve-input-mode-map "C-c C-g") :to-be nil)
      (expect (approve--ai-draft-hints) :to-be nil))
    (let ((approve-ai-backend "claude -p"))
      (expect (keymap-lookup approve-input-mode-map "C-c C-g") :to-be 'approve-ai-draft))))

(provide 'test-approve-ai-draft)

;;; test-approve-ai-draft.el ends here
