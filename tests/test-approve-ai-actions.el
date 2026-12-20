;;; test-approve-ai-actions.el --- Tests for the AI's actions and menu -*- lexical-binding: t; -*-

;;; Commentary:

;; The user's actions (decision D71), with a fake backend and no AI
;; package: the place at point, the slots of a prompt, where an action
;; applies, the actions of a repository, running one (its prompt, its
;; output, editing it first, one request at a time) and the AI menu.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-ai-actions)
(require 'approve-ai-section)
(require 'approve-dev)
(require 'approve-test-helpers "helpers")

(defconst test-ai-actions--path "internal/parser/parser.go"
  "A changed file of the medium fixture, with a thread.")

(defconst test-ai-actions--thread "PRRT_kwDO85-qIzFQYiTYBM"
  "A thread of the medium fixture, on `test-ai-actions--path'.")

(defmacro test-ai-actions--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer, without clones or actions.
The answer buffers it makes are killed after."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let ((approve-clone-directories nil)
           (approve-ai-actions nil)
           (approve-ai-actions-by-repository nil)
           (approve-ai-buffer-display-action '(display-buffer-no-window (allow-no-window . t)))
           (buffer (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))
         (dolist (other (buffer-list))
           (when (string-prefix-p "*approve-ai: " (buffer-name other))
             (kill-buffer other)))))))

(defun test-ai-actions--recorder (answer)
  "Return (BACKEND . LOG): a fake backend that answers ANSWER, and its log.
LOG is a cons whose car holds the requests it was given, newest first."
  (let ((log (list nil)))
    (cons (approve-dev-make-ai-backend
           (lambda (request) (push request (car log)) answer))
          log)))

(defun test-ai-actions--goto-file ()
  "Move point to the heading of `test-ai-actions--path', its diff shown."
  (let ((section (approve-test-find-section 'approve-file-section test-ai-actions--path)))
    (magit-section-show section)
    (goto-char (oref section start))))

(defun test-ai-actions--goto-line (text)
  "Move point to the diff line of `test-ai-actions--path' with TEXT."
  (test-ai-actions--goto-file)
  (search-forward text)
  (beginning-of-line))

(defun test-ai-actions--suffixes (at-point)
  "Return the AI menu's suffixes, at point when AT-POINT, as plists."
  (mapcar (lambda (suffix) (if (keywordp (cadr suffix)) (cdr suffix) (nth 2 suffix)))
          (approve-ai--menu-suffixes at-point)))

(describe "approve-ai-here"
  (it "has the line at point, its hunk and its file on a line of the diff"
    (test-ai-actions--with-medium
      (test-ai-actions--goto-line "if err != nil {")
      (let ((here (approve-ai-here)))
        (expect (plist-get (plist-get here :lines) :line) :to-be 13)
        (expect (car (plist-get here :hunk)) :to-equal test-ai-actions--path)
        (expect (plist-get here :file) :to-equal test-ai-actions--path)
        (expect (plist-get here :thread) :to-be nil)
        (expect (approve-ai--here-words here)
                :to-equal "Line internal/parser/parser.go:13"))))

  (it "has the region's lines on a region of the diff"
    (test-ai-actions--with-medium
      (test-ai-actions--goto-line "if err := oldStep(ctx, 13)")
      (let ((transient-mark-mode t))
        (push-mark (point) t t)
        (search-forward "if err != nil {")
        (let ((here (approve-ai-here)))
          (expect (plist-get (plist-get here :lines) :kind) :to-be 'lines)
          (expect (approve-ai--here-words here)
                  :to-equal "Lines internal/parser/parser.go:-13–+13")))))

  (it "has the thread on a thread, and its file"
    (test-ai-actions--with-medium
      (test-ai-actions--goto-file)
      (search-forward "Done, it is reused now.")
      (let ((here (approve-ai-here)))
        (expect (plist-get here :thread) :to-equal test-ai-actions--thread)
        (expect (plist-get here :file) :to-equal test-ai-actions--path)
        (expect (plist-get here :lines) :to-be nil)
        (expect (approve-ai--here-words here) :to-match "\\`The thread"))))

  (it "has the file alone on its heading, and nothing on the pull request's"
    (test-ai-actions--with-medium
      (test-ai-actions--goto-file)
      (let ((here (approve-ai-here)))
        (expect (plist-get here :file) :to-equal test-ai-actions--path)
        (expect (plist-get here :hunk) :to-be nil)
        (expect (approve-ai--here-words here) :to-equal test-ai-actions--path))
      (goto-char (point-min))
      (let ((here (approve-ai-here)))
        (expect (seq-filter #'keywordp here) :to-equal '(:context))
        (expect (approve-ai--here-words here) :to-be nil)))))

(describe "approve-ai-fill"
  (it "fills the pull request's slots with its markdown"
    (test-ai-actions--with-medium
      (expect (approve-ai-fill "Title: {title}\n\n{description}" (approve-ai-here))
              :to-equal (concat "Title: " (approve-text-title) "\n\n"
                                (approve-text-description)))
      (expect (approve-ai-fill "{pull-request}" (approve-ai-here))
              :to-equal (approve-text-pull-request))))

  (it "fills the slots of what is at point"
    (test-ai-actions--with-medium
      (test-ai-actions--goto-line "if err != nil {")
      (let ((here (approve-ai-here)))
        (expect (approve-ai-fill "{lines}" here)
                :to-equal (approve-text-lines (plist-get here :lines)))
        (expect (approve-ai-fill "{hunk}" here)
                :to-equal (approve-text-hunk test-ai-actions--path
                                             (cdr (plist-get here :hunk))))
        (expect (approve-ai-fill "{file}" here)
                :to-equal (approve-text-file test-ai-actions--path))
        (expect (approve-ai-fill "{at-point}" here)
                :to-equal (car (approve-nav-markdown-at-point))))))

  (it "leaves what isn't a slot as it is, braces included"
    (test-ai-actions--with-medium
      (expect (approve-ai-fill "{nope} {\"a\": 1} {Title} {}" (approve-ai-here))
              :to-equal "{nope} {\"a\": 1} {Title} {}")))

  (it "computes a slot once, and doesn't read what it put in for slots"
    (test-ai-actions--with-medium
      (let* ((calls 0)
             (approve-ai-slots (cons (list 'loop (lambda () (cl-incf calls) "{title}"))
                                     approve-ai-slots)))
        (expect (approve-ai-fill "{loop} and {loop}" (approve-ai-here))
                :to-equal "{title} and {title}")
        (expect calls :to-be 1))))

  (it "says what a slot needs when point isn't on it"
    (test-ai-actions--with-medium
      (expect (approve-ai-fill "{thread}" (approve-ai-here))
              :to-throw 'user-error '("Nothing for {thread} here: it needs a thread"))))

  (it "fills {at-point} from the place it was given, not from point"
    (test-ai-actions--with-medium
      (test-ai-actions--goto-line "if err != nil {")
      (let ((here (approve-ai-here))
            (hunk (car (approve-nav-markdown-at-point))))
        (goto-char (point-min))
        (expect (approve-ai-fill "{at-point}" here) :to-equal hunk))
      (test-ai-actions--goto-file)
      (search-forward "Done, it is reused now.")
      (let ((here (approve-ai-here)))
        (goto-char (point-min))
        (expect (approve-ai-fill "{at-point}" here)
                :to-equal (approve-text-thread test-ai-actions--thread)))
      (expect (approve-ai-fill "{at-point}" (approve-ai-here))
              :to-equal (approve-text-pull-request))))

  (it "reads a {question} in the minibuffer, and refuses an empty one"
    (test-ai-actions--with-medium
      (let ((approve-ai-backend "claude -p"))
        (spy-on 'read-string :and-return-value "  Why a loop?  ")
        (expect (approve-ai-fill "Q: {question}" (approve-ai-here)) :to-equal "Q: Why a loop?")
        (expect (car (spy-calls-args-for 'read-string 0)) :to-equal "Ask claude: ")
        (expect (nth 2 (spy-calls-args-for 'read-string 0)) :to-be 'approve-ai-question-history)
        (spy-on 'read-string :and-return-value " ")
        (expect (approve-ai-fill "{question}" (approve-ai-here))
                :to-throw 'user-error '("No question asked"))))))

(describe "Where an action applies"
  (it "follows from its slots: those of what is at point, or anywhere"
    (test-ai-actions--with-medium
      (let ((lines '(:name a :prompt "{lines}"))
            (thread '(:name b :prompt "{thread} in {file}"))
            (anywhere '(:name c :prompt "{title} {diff}"))
            (here '(:name d :prompt "Explain {at-point}")))
        (test-ai-actions--goto-line "if err != nil {")
        (let ((place (approve-ai-here)))
          (expect (approve-ai-action-applies-p lines place) :to-be-truthy)
          (expect (approve-ai-action-applies-p thread place) :not :to-be-truthy)
          (expect (approve-ai-action-applies-p anywhere place) :to-be-truthy)
          (expect (approve-ai-action-applies-p here place) :to-be-truthy))
        (goto-char (point-min))
        (expect (approve-ai-action-applies-p lines (approve-ai-here)) :not :to-be-truthy)
        (expect (approve-ai-action-applies-p here (approve-ai-here)) :to-be-truthy)
        ;; The menu shows those on what is at point apart.
        (expect (approve-ai-action-at-point-p lines) :to-be-truthy)
        (expect (approve-ai-action-at-point-p here) :to-be-truthy)
        (expect (approve-ai-action-at-point-p anywhere) :not :to-be-truthy))))

  (it "follows its :when, a thing, a list of them, or a function"
    (test-ai-actions--with-medium
      (test-ai-actions--goto-file)
      (let ((place (approve-ai-here)))
        (expect (approve-ai-action-applies-p '(:prompt "{title}" :when hunk) place)
                :not :to-be-truthy)
        (expect (approve-ai-action-applies-p '(:prompt "{title}" :when (hunk file)) place)
                :to-be-truthy)
        (expect (approve-ai-action-applies-p
                 (list :prompt "{title}" :when (lambda (here) (plist-get here :file)))
                 place)
                :to-be-truthy)
        (expect (approve-ai-action-applies-p '(:prompt "{title}" :when ignore) place)
                :not :to-be-truthy))))

  (it "reads the slots of a prompt in a variable, and none of a function's"
    (defvar test-ai-actions--prompt)
    (let ((test-ai-actions--prompt "{thread}"))
      (expect (approve-ai--needs '(:prompt test-ai-actions--prompt)) :to-equal '(thread))
      (expect (approve-ai--needs (list :prompt (lambda (_) "{thread}"))) :to-be nil)))

  (it "says where it applies when it doesn't"
    (expect (approve-ai--why-not '(:label "Tested?" :prompt "{lines} of {file}"))
            :to-equal "Tested? applies on lines of the diff and a changed file")
    (expect (approve-ai--why-not '(:label "Tested?" :prompt "x" :when (hunk thread)))
            :to-equal "Tested? applies on a hunk or a thread")
    (expect (approve-ai--why-not (list :label "Tested?" :prompt "x" :when #'ignore))
            :to-equal "Tested? doesn't apply here")))

(describe "approve-ai-actions-here"
  (it "has none of Approve's own: the actions are the user's"
    (expect (default-value 'approve-ai-actions) :to-be nil)
    (test-ai-actions--with-medium
      (expect (approve-ai-actions-here) :to-be nil)))

  (it "gives each a name, a label and a key: its own, or a free letter of its label"
    (test-ai-actions--with-medium
      (let ((approve-ai-actions '((kept :key "x" :label "Keep" :prompt "{title}")
                                  (keen :label "Keen eyes" :prompt "{title}")
                                  (seek :label "Seek" :prompt "{title}")
                                  (plain :prompt "{title}"))))
        (expect (mapcar (lambda (action)
                          (list (plist-get action :name) (plist-get action :label)
                                (plist-get action :key)))
                        (approve-ai-actions-here))
                ;; k is the menu's own; e is Keen's by the time Seek
                ;; looks.
                :to-equal '((kept "Keep" "x") (keen "Keen eyes" "e")
                            (seek "Seek" "s") (plain "plain" "p"))))))

  (it "changes, adds and hides actions in the repositories a regexp matches"
    (test-ai-actions--with-medium
      (let* ((approve-ai-actions '((review :label "Review" :prompt "{diff}")
                                   (gone :label "Gone" :prompt "{title}")))
             (original (copy-tree approve-ai-actions))
             (approve-ai-actions-by-repository
              '(("^ACME-example/" (review :prompt "Ours: {diff}") (gone :hidden t))
                ("/rocket$" (extra :label "Extra" :prompt "{title}"))
                ("^someone-else/" (other :label "Other" :prompt "{title}"))))
             (actions (approve-ai-actions-here)))
        (expect (mapcar (lambda (action) (plist-get action :name)) actions)
                :to-equal '(review extra))
        (expect (plist-get (car actions) :prompt) :to-equal "Ours: {diff}")
        (expect (plist-get (car actions) :label) :to-equal "Review")
        (expect approve-ai-actions :to-equal original)))))

(describe "approve-ai-run-action"
  (it "sends the action's prompt, filled at point, and shows the answer in a buffer"
    (test-ai-actions--with-medium
      (let* ((fake (test-ai-actions--recorder "Line one.\nLine two."))
             (approve-ai-backend (car fake))
             (approve-ai-actions '((tested :label "Is this tested?"
                                           :prompt "Which tests cover these?\n\n{lines}"))))
        (test-ai-actions--goto-line "if err != nil {")
        (approve-ai-run-action 'tested)
        (expect (approve-ai-running) :to-equal "Is this tested?")
        (let ((answer (get-buffer "*approve-ai: acme-example/rocket#202*")))
          (approve-test-wait-for
           (lambda () (eq (plist-get (buffer-local-value 'approve-ai-buffer--answer answer)
                                     :status)
                          'done)))
          (expect (with-current-buffer answer (buffer-string))
                  :to-equal "Line one.\nLine two."))
        (let ((request (car (cadr fake))))
          (expect (plist-get request :prompt)
                  :to-equal (concat "Which tests cover these?\n\n"
                                    (approve-text-lines (plist-get (approve-ai-here) :lines))))
          (expect (plist-get request :system) :to-equal approve-ai-system-prompt)))))

  (it "sends the action's own instructions, filled too"
    (test-ai-actions--with-medium
      (let* ((fake (test-ai-actions--recorder "ok"))
             (approve-ai-backend (car fake))
             (approve-ai-actions '((sum :label "Sum" :prompt "{diff}"
                                        :system "You review {title}."))))
        (approve-ai-run-action 'sum)
        (approve-test-wait-for (lambda () (car (cadr fake))))
        (expect (plist-get (car (cadr fake)) :system)
                :to-equal (concat "You review " (approve-text-title) ".")))))

  (it "takes a prompt from a function of the place at point"
    (test-ai-actions--with-medium
      (let* ((fake (test-ai-actions--recorder "ok"))
             (approve-ai-backend (car fake))
             (approve-ai-actions
              `((sum :label "Sum" :prompt ,(lambda (here)
                                             (if (plist-get here :file) "A file" "{title}"))))))
        (approve-ai-run-action 'sum)
        (approve-test-wait-for (lambda () (car (cadr fake))))
        (expect (plist-get (car (cadr fake)) :prompt) :to-equal (approve-text-title)))))

  (it "refuses where the action doesn't apply, saying where it does"
    (test-ai-actions--with-medium
      (let* ((fake (test-ai-actions--recorder "ok"))
             (approve-ai-backend (car fake))
             (approve-ai-actions '((tested :label "Is this tested?" :prompt "{lines}"))))
        (expect (approve-ai-run-action 'tested)
                :to-throw 'user-error '("Is this tested? applies on lines of the diff"))
        (expect (approve-ai-run-action 'nope) :to-throw 'user-error)
        (expect (car (cadr fake)) :to-be nil))))

  (it "needs an AI, and a pull request's buffer"
    (test-ai-actions--with-medium
      (let ((approve-ai-backend nil)
            (approve-ai-actions '((sum :label "Sum" :prompt "{title}"))))
        (expect (approve-ai-run-action 'sum)
                :to-throw 'user-error
                (list (format-message "No AI is set: see `approve-ai-backend'")))))
    (with-temp-buffer
      (let ((approve-ai-backend (approve-dev-make-ai-backend '("ok"))))
        (expect (approve-ai-run-action 'sum) :to-throw 'user-error))))

  (it "asks before it stops the request that runs, and fills nothing when kept"
    (test-ai-actions--with-medium
      (let* ((calls 0)
             (approve-ai-slots (cons (list 'counted (lambda () (cl-incf calls) "x"))
                                     approve-ai-slots))
             (approve-ai-backend (approve-dev-make-ai-backend '("ok") 60))
             (approve-ai-actions '((one :label "One" :prompt "{counted}")
                                   (two :label "Two" :prompt "{counted}")))
             (inhibit-message t))
        (approve-ai-run-action 'one)
        (expect calls :to-be 1)
        (spy-on 'y-or-n-p :and-return-value nil)
        (approve-ai-run-action 'two)
        (expect 'y-or-n-p :to-have-been-called)
        (expect calls :to-be 1)
        (expect (approve-ai-running) :to-equal "One")
        (spy-on 'y-or-n-p :and-return-value t)
        (approve-ai-run-action 'two)
        (expect calls :to-be 2)
        (expect (approve-ai-running) :to-equal "Two")
        (approve-ai-stop))))

  (it "shows the prompt to edit first, and sends what the user sends"
    (test-ai-actions--with-medium
      (let* ((fake (test-ai-actions--recorder "ok"))
             (approve-ai-backend (car fake))
             (approve-ai-actions '((sum :label "Sum" :prompt "Sum up {title}")
                                   (always :label "Always" :prompt "Hi" :edit t)))
             (title (approve-text-title)))
        (approve-ai-run-action 'sum t)
        (let ((input (get-buffer "*approve-input: AI prompt sum*")))
          (expect (with-current-buffer input (buffer-string))
                  :to-equal (concat "Sum up " title))
          (expect (approve-ai-running) :to-be nil)
          (with-current-buffer input
            (goto-char (point-max))
            (insert ", briefly")
            (approve-input-commit)))
        (approve-test-wait-for (lambda () (car (cadr fake))))
        (expect (plist-get (car (cadr fake)) :prompt)
                :to-equal (concat "Sum up " title ", briefly"))
        (set-buffer buffer)
        (approve-test-wait-for (lambda () (not (approve-ai-running))))
        (approve-ai-run-action 'always)
        (let ((input (get-buffer "*approve-input: AI prompt always*")))
          (expect input :to-be-truthy)
          (with-current-buffer input
            (approve-input-abort)))
        (expect (length (cadr fake)) :to-be 1))))

  (it "gives the answer to the action's output, a name or a function"
    (test-ai-actions--with-medium
      (let* ((approve-ai-backend (approve-dev-make-ai-backend '("All good.")))
             (started nil) (answer nil)
             (output (lambda (start)
                       (setq started start)
                       (list :on-done (lambda (text) (setq answer text)))))
             (approve-ai-outputs (cons (cons 'mine output) approve-ai-outputs))
             (approve-ai-actions `((named :label "Named" :prompt "{title}" :output mine)
                                   (direct :label "Direct" :prompt "{title}" :output ,output)
                                   (bad :label "Bad" :prompt "{title}" :output nowhere))))
        (approve-ai-run-action 'named)
        (approve-test-wait-for (lambda () answer))
        (expect answer :to-equal "All good.")
        (expect (plist-get started :action) :to-be 'named)
        (expect (plist-get started :label) :to-equal "Named")
        (expect (plist-get started :prompt) :to-equal (approve-text-title))
        (expect (plist-get (plist-get started :here) :context) :to-be-truthy)
        (expect (plist-get started :about) :to-be nil)
        (expect (plist-get started :slots) :to-equal (list (cons 'title (approve-text-title))))
        (setq answer nil)
        (approve-ai-run-action 'direct)
        (approve-test-wait-for (lambda () answer))
        (expect (plist-get started :action) :to-be 'direct)
        (expect (approve-ai-run-action 'bad)
                :to-throw 'user-error
                (list (format-message "No output nowhere: see `approve-ai-outputs'"))))))

  (it "tells the output what it acts on, and the slots' texts, a question asked once"
    (test-ai-actions--with-medium
      (let* ((approve-ai-backend (approve-dev-make-ai-backend '("ok")))
             (started nil)
             (output (lambda (start) (setq started start) nil))
             (approve-ai-actions
              `((ask :label "Ask" :prompt "{question}\n\n{lines}" :system "On {question}"
                     :output ,output))))
        (spy-on 'read-string :and-return-value "Why?")
        (test-ai-actions--goto-line "if err != nil {")
        (approve-ai-run-action 'ask)
        (expect 'read-string :to-have-been-called-times 1)
        (expect (plist-get started :about) :to-equal "Line internal/parser/parser.go:13")
        (expect (alist-get 'question (plist-get started :slots)) :to-equal "Why?")
        (expect (alist-get 'lines (plist-get started :slots))
                :to-equal (approve-text-lines (plist-get (approve-ai-here) :lines)))
        (approve-test-wait-for (lambda () (not (approve-ai-running)))))))

  (it "runs on a place it is given, wherever point is"
    (test-ai-actions--with-medium
      (let* ((fake (test-ai-actions--recorder "ok"))
             (approve-ai-backend (car fake))
             (approve-ai-actions '((tested :label "Is this tested?" :prompt "{lines}"))))
        (test-ai-actions--goto-line "if err != nil {")
        (let ((here (approve-ai-here)))
          (goto-char (point-min))
          (approve-ai-run-action 'tested nil here)
          (approve-test-wait-for (lambda () (car (cadr fake))))
          (expect (plist-get (car (cadr fake)) :prompt)
                  :to-equal (approve-text-lines (plist-get here :lines)))))))

  (it "reads which action, among those that apply here"
    (test-ai-actions--with-medium
      (let ((approve-ai-backend (approve-dev-make-ai-backend '("ok")))
            (approve-ai-actions '((tested :label "Is this tested?" :prompt "{lines}")
                                  (sum :label "Sum it up" :prompt "{title}")))
            (offered nil))
        (spy-on 'completing-read
                :and-call-fake (lambda (_prompt choices &rest _)
                                 (setq offered (mapcar #'car choices))
                                 "Sum it up"))
        (expect (approve-ai--read-action) :to-be 'sum)
        (expect offered :to-equal '("Sum it up"))
        (let ((approve-ai-actions nil))
          (expect (approve-ai--read-action)
                  :to-throw 'user-error
                  (list (format-message "No AI actions: see `approve-ai-actions'"))))))))

(describe "approve-ai-menu"
  (it "puts the actions on what is at point apart from those on the pull request"
    (test-ai-actions--with-medium
      (let ((approve-ai-actions '((tested :key "t" :label "Is this tested?" :prompt "{lines}")
                                  (thread :label "Sum up the thread" :prompt "{thread}")
                                  (sum :key "s" :label "Sum it up" :prompt "{title}"))))
        (test-ai-actions--goto-line "if err != nil {")
        (setq approve-ai--menu-here (approve-ai-here))
        (let ((at-point (test-ai-actions--suffixes t))
              (pull-request (test-ai-actions--suffixes nil)))
          (expect (mapcar (lambda (suffix) (plist-get suffix :key)) at-point)
                  :to-equal '("t" "u"))
          (expect (mapcar (lambda (suffix) (plist-get suffix :description)) pull-request)
                  :to-equal '("Sum it up"))
          (expect (plist-get (car pull-request) :command) :to-be 'approve-ai-action-sum)
          ;; Dimmed where it doesn't apply: the thread's, on a line.
          (expect (mapcar (lambda (suffix) (and (funcall (plist-get suffix :inapt-if)) t))
                          at-point)
                  :to-equal '(nil t)))
        (expect (substring-no-properties (approve-ai--at-point-heading))
                :to-equal "Line internal/parser/parser.go:13"))))

  (it "says where the actions go when there are none"
    (test-ai-actions--with-medium
      (setq approve-ai--menu-here (approve-ai-here))
      (expect (test-ai-actions--suffixes t)
              :to-equal '((:description "No actions yet: `approve-ai-actions' holds yours")))
      (expect (test-ai-actions--suffixes nil) :to-be nil)))

  (it "runs an action from its command, editing the prompt first with -e or C-u"
    (test-ai-actions--with-medium
      (let ((approve-ai-backend (approve-dev-make-ai-backend '("ok")))
            (approve-ai-actions '((sum :label "Sum it up" :prompt "{title}"))))
        (spy-on 'approve-ai-run-action)
        (let ((command (approve-ai-action-command 'sum)))
          (call-interactively command)
          (expect 'approve-ai-run-action :to-have-been-called-with 'sum nil)
          (let ((current-prefix-arg '(4)))
            (call-interactively command))
          (expect 'approve-ai-run-action :to-have-been-called-with 'sum '(4))
          (spy-on 'transient-args :and-return-value '("--edit"))
          (let ((transient-current-command 'approve-ai-menu))
            (call-interactively command))
          (expect 'approve-ai-run-action :to-have-been-called-with 'sum t)))))

  (it "opens only with an AI, in a pull request's buffer"
    (test-ai-actions--with-medium
      (let ((approve-ai-backend nil))
        (expect (approve-ai-menu) :to-throw 'user-error))))

  (it "is on I and in the dispatch only when an AI is set"
    (let ((approve-ai-backend nil))
      (expect (keymap-lookup approve-pr-mode-map "I") :to-be nil)
      (expect (approve-with-ai t) :to-be nil))
    (let ((approve-ai-backend "claude -p"))
      (expect (keymap-lookup approve-pr-mode-map "I") :to-be 'approve-ai-menu)
      (expect (approve-with-ai t) :to-be t))
    (let ((suffix (transient-get-suffix 'approve-dispatch "I")))
      (expect suffix :to-be-truthy)))

  (it "is on I in evil's normal and visual states, with an AI"
    (let ((bound nil))
      (cl-letf (((symbol-function 'evil-define-key*)
                 (lambda (state _map key def) (push (list state (key-description key) def) bound)))
                ((symbol-function 'evil-set-initial-state) #'ignore)
                ((symbol-function 'evil-add-command-properties) #'ignore))
        (load "approve-evil" nil t))
      (dolist (state '(normal visual))
        (expect (member (list state "I" '(menu-item "" approve-ai-menu :filter approve-with-ai))
                        bound)
                :to-be-truthy)))))

(describe "Actions with :auto"
  (it "run once the pull request has loaded, once for each head commit"
    (approve-test-with-fixture "medium"
      (let* ((recorder (test-ai-actions--recorder "A summary."))
             (approve-clone-directories nil)
             (approve-ai-backend (car recorder))
             (approve-ai-actions-by-repository nil)
             (approve-ai-actions '((summary :label "Summary" :output section :auto t
                                            :prompt "Sum up {title}")))
             (buffer (approve-test-open-pr "medium")))
        (unwind-protect
            (with-current-buffer buffer
              (approve-test-wait-for
               (lambda () (equal (plist-get (approve-ai-section-answer 'summary) :status) 'done)))
              (expect (length (car (cdr recorder))) :to-be 1)
              (expect (plist-get (car (car (cdr recorder))) :prompt)
                      :to-match "\\`Sum up ")
              (approve-pr-redraw)
              (expect (length (car (cdr recorder))) :to-be 1)
              ;; A new head: as if g loaded a push.
              (approve-session-map-put :ai-auto 'summary "an older head")
              (approve-pr-redraw)
              (expect (length (car (cdr recorder))) :to-be 2))
          (kill-buffer buffer)))))

  (it "run one at a time, in order, and not while another request runs"
    (test-ai-actions--with-medium
      (let* ((log (list nil))
             (approve-ai-backend (lambda (request) (push request (car log)) #'ignore))
             (approve-ai-actions '((one :label "One" :output section :auto t :prompt "1")
                                   (two :label "Two" :output section :auto t :prompt "2"))))
        (approve-ai-run-auto)
        (approve-ai-run-auto)
        (expect (mapcar (lambda (request) (plist-get request :prompt)) (car log))
                :to-equal '("1"))
        (funcall (plist-get (car (car log)) :on-done) "Done.")
        (approve-ai-run-auto)
        (expect (mapcar (lambda (request) (plist-get request :prompt)) (car log))
                :to-equal '("2" "1"))
        (approve-ai-stop))))

  (it "run only on the pull request, asking nothing, and only with :auto"
    (expect (approve-ai-auto-p '(:prompt "{title}" :auto t)) :to-be-truthy)
    (expect (approve-ai-auto-p '(:prompt "{at-point}" :auto t)) :to-be-truthy)
    (expect (approve-ai-auto-p '(:prompt "{title}")) :not :to-be-truthy)
    (expect (approve-ai-auto-p '(:prompt "{lines}" :auto t)) :not :to-be-truthy)
    (expect (approve-ai-auto-p '(:prompt "{question} {title}" :auto t)) :not :to-be-truthy)
    (expect (approve-ai-auto-p '(:prompt "x" :system "{question}" :auto t)) :not :to-be-truthy)
    (expect (approve-ai-auto-p '(:prompt "x" :when review-body :auto t)) :not :to-be-truthy))

  (it "don't run until the pull request has loaded, nor without an AI"
    (test-ai-actions--with-medium
      (let ((approve-ai-actions '((one :label "One" :output section :auto t :prompt "1"))))
        (spy-on 'approve-ai--send)
        (let ((approve-ai-backend nil))
          (approve-ai-run-auto))
        (let ((approve-ai-backend "claude -p"))
          (spy-on 'approve-pr-loading-p :and-return-value t)
          (approve-ai-run-auto))
        (expect 'approve-ai--send :not :to-have-been-called)))))

(provide 'test-approve-ai-actions)

;;; test-approve-ai-actions.el ends here
