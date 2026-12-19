;;; test-approve-text.el --- Tests for the pull request as text -*- lexical-binding: t; -*-

;;; Commentary:

;; The pull request as markdown (decision D69), from the medium PR:
;; each part, the diff in git's format and what it says of the files
;; it has no diff of, the threads in the diff's order, filters and the
;; order, fences that nothing closes early, and copying what is at
;; point.

;;; Code:

(require 'buttercup)
(require 'approve)
(require 'approve-text)
(require 'approve-test-helpers "helpers")

(defmacro test-text--with-medium (&rest body)
  "Run BODY in a freshly loaded medium PR buffer, at its start."
  (declare (indent 0) (debug t))
  `(approve-test-with-fixture "medium"
     (let ((approve-diff-order 'github)
           (buffer (approve-test-open-pr "medium")))
       (unwind-protect
           (with-current-buffer buffer
             (goto-char (point-min))
             ,@body)
         (kill-buffer buffer)))))

(defun test-text--headings (text)
  "Return the lines of TEXT that start with ### , without it."
  (let ((headings nil) (start 0))
    (while (string-match "^### \\(.*\\)$" text start)
      (push (match-string 1 text) headings)
      (setq start (match-end 0)))
    (nreverse headings)))

(defun test-text--diff-paths (text)
  "Return the new paths of the diff --git lines of TEXT, in order."
  (let ((paths nil) (start 0))
    (while (string-match "^diff --git a/[^ ]+ b/\\(.*\\)$" text start)
      (push (match-string 1 text) paths)
      (setq start (match-end 0)))
    (nreverse paths)))

(describe "approve-text-fence"
  (it "fences text, with a language after the opening fence"
    (expect (approve-text-fence "+a" "diff") :to-equal "```diff\n+a\n```\n")
    (expect (approve-text-fence "a\n") :to-equal "```\na\n```\n"))

  (it "is longer than any fence a line of the text could close it with"
    (expect (approve-text-fence " ```\n ````el\n") :to-equal "`````\n ```\n ````el\n`````\n")
    ;; Four spaces make an indented block, and a + no fence.
    (expect (approve-text-fence "    ````\n+````\n") :to-equal "```\n    ````\n+````\n```\n")))

(describe "approve-text-quote"
  (it "quotes each line, blank ones too, and drops CRLF and blank ends"
    (expect (approve-text-quote "a\r\n\r\nb\r\n\n") :to-equal "> a\n>\n> b\n")))

(describe "The parts of the pull request"
  (it "begin with a header: the title, then who, where, how much and the link"
    (test-text--with-medium
      (expect (approve-text-header)
              :to-equal (concat "# Rewrite the parser and engine scheduler\n\n"
                                "- Pull request: acme-example/rocket#202\n"
                                "- Author: @alice-example\n"
                                "- Branches: parser-rewrite into main\n"
                                "- Changes: 30 files, +987 -184\n"
                                "- Link: https://github.com/acme-example/rocket/pull/202\n"))
      (expect (approve-text-title) :to-equal "Rewrite the parser and engine scheduler")))

  (it "have the description as it was written, markdown and all"
    (test-text--with-medium
      (expect (approve-text-description)
              :to-match "\\`Rewrites the parser for speed.*\n\nThe lexer fixes.*\n\nFixes #12\\.\n\\'")))

  (it "list the commits by their first lines, and the viewer's pending comments"
    (test-text--with-medium
      (expect (approve-text-commits)
              :to-match "\\`- dd4ac8a Add the new parser (@alice-example)\n")
      (expect (length (split-string (approve-text-commits) "\n" t)) :to-equal 4)
      (let ((pending (approve-text-pending-review)))
        (expect pending :to-match "\\`3 comments, not submitted yet\\.\n")
        (expect (test-text--headings pending)
                :to-equal '("internal/parser/parser.go:134"
                            "internal/engine/engine.go:365-367"
                            "internal/config/config.go:65"))
        (expect pending :to-match "\n> Is this branch reachable after the lexer change\\?\n"))))

  (it "say how many checks failed, and which once the checks are loaded"
    (test-text--with-medium
      (expect (approve-text-failing-checks)
              :to-equal "1 check failed; its name loads when the Checks section is expanded.\n")
      (magit-section-show (approve-test-find-section 'approve-checks-section))
      (approve-pr--run-lazy-loaders)
      (approve-test-wait-for (lambda () (approve-pr-loaded-p 'checks)))
      (expect (approve-text-failing-checks) :to-match "\\`- [^\n]+: failure (https://[^)]+)\n\\'"))))

(describe "The diff as text"
  (it "is the files in git's format, in one fenced block"
    (test-text--with-medium
      (let ((diff (approve-text-diff)))
        (expect diff :to-match "\\````diff\ndiff --git a/.github/workflows/ci.yml b/.github/workflows/ci.yml\n--- a/.github/workflows/ci.yml\n\\+\\+\\+ b/.github/workflows/ci.yml\n@@ ")
        (expect diff :to-match "\n```\n\\'")
        (expect (length (test-text--diff-paths diff)) :to-equal 30)
        (expect diff :to-match (regexp-quote "--- a/internal/engine/legacy.go\n+++ /dev/null\n"))
        (expect diff :to-match (regexp-quote "Binary files /dev/null and b/assets/logo.png differ\n")))))

  (it "says what was renamed or copied, as git does"
    (test-text--with-medium
      (let ((diff (approve-text-diff)))
        (expect diff :to-match (regexp-quote (concat "diff --git a/internal/engine/queue.go b/internal/engine/scheduler.go\n"
                                                     "rename from internal/engine/queue.go\n"
                                                     "rename to internal/engine/scheduler.go\n")))
        (expect diff :to-match (regexp-quote "copy to internal/render/templates/page.tmpl\n")))))

  (it "names the files it has no diff of, and why"
    (test-text--with-medium
      (let* ((table (approve-model-extra :patches))
             (entry (gethash "go.sum" table)))
        (puthash "go.sum" (seq-remove (lambda (field) (eq (car field) 'patch)) entry) table)
        (remhash "Makefile" table)
        (let ((diff (approve-text-diff)))
          (expect (test-text--diff-paths diff) :not :to-contain "go.sum")
          (expect (test-text--diff-paths diff) :not :to-contain "Makefile")
          (expect diff :to-match (concat "\n```\n\nNo diff here of `Makefile` (not loaded), "
                                         "`go.sum` (too large for GitHub to send)\\.\n\\'"))))))

  (it "has the files that pass the filters, in the diff's order, and says so"
    (test-text--with-medium
      (let ((approve-filters (cons (list "g" "Go files"
                                         (lambda ()
                                           (lambda (file)
                                             (string-suffix-p ".go" (alist-get 'path file)))))
                                   approve-filters)))
        (approve-filter-toggle "g")
        (approve-diff-order-set 'headers)
        (let ((diff (approve-text-diff)))
          (expect diff :to-match "\\`19 of the 30 changed files pass the filter Go files\\.\n\n```diff\n")
          (expect (test-text--diff-paths diff)
                  :to-equal (mapcar (lambda (file) (alist-get 'path file))
                                    (approve-sections-diff-files)))
          (expect (length (test-text--diff-paths diff)) :to-equal 19))
        (expect (seq-every-p (lambda (heading) (string-match-p "\\.go\\b" heading))
                             (test-text--headings (approve-text-open-threads)))
                :to-be-truthy))))

  (it "has a file, a hunk as a patch, and the lines of a range, across hunks too"
    (test-text--with-medium
      (expect (test-text--diff-paths (approve-text-file "internal/parser/parser.go"))
              :to-equal '("internal/parser/parser.go"))
      (let* ((path "internal/parser/parser.go")
             (hunks (approve-diff-parse (alist-get 'patch (approve-diff-file-entry path))))
             (second (approve-diff-hunk-header (nth 1 hunks)))
             (hunk (approve-text-hunk path second)))
        (expect hunk :to-match (concat "\\````diff\ndiff --git a/" path " b/" path "\n--- a/" path
                                       "\n\\+\\+\\+ b/" path "\n" (regexp-quote second) "\n"))
        (expect (approve-text-hunk path "@@ -1 +1 @@ nowhere") :to-be nil)
        (let* ((first-line (car (last (approve-diff-hunk-lines (car hunks)))))
               (last-line (car (approve-diff-hunk-lines (nth 1 hunks))))
               (lines (approve-text-lines
                       (list :path path
                             :start-side (if (eq (car first-line) 'del) "LEFT" "RIGHT")
                             :start-line (if (eq (car first-line) 'del)
                                             (nth 1 first-line)
                                           (nth 2 first-line))
                             :side (if (eq (car last-line) 'del) "LEFT" "RIGHT")
                             :line (if (eq (car last-line) 'del)
                                       (nth 1 last-line)
                                     (nth 2 last-line))))))
          (expect lines :to-match (concat "\\`internal/parser/parser.go:[0-9]+-[0-9]+\n\n```diff\n"
                                          "[^\n]*\n" (regexp-quote second) "\n[^\n]*\n```\n\\'")))))))

(describe "Threads as text"
  (it "have their place, their lines and each comment, quoted"
    (test-text--with-medium
      (expect (approve-text-thread "PRRT_kwDO85-qIzFQYiTYBM")
              :to-equal (concat "### internal/parser/parser.go:15\n\n"
                                "```diff\n+\t}\n```\n\n"
                                "@carol-example:\n"
                                "> This allocates on every call; hoist the buffer out of the loop.\n\n"
                                "@alice-example:\n> Done, it is reused now.\n\n"
                                "@carol-example:\n> Thanks!\n"))
      (expect (approve-text-thread "PRRT_missing") :to-be nil)))

  (it "are the unresolved ones, by file in the diff's order, and in each as it draws them"
    (test-text--with-medium
      (let* ((text (approve-text-open-threads))
             (headings (test-text--headings text))
             (unresolved (seq-remove (lambda (thread) (alist-get 'isResolved thread))
                                     (approve-pr-list-fields 'reviewThreads '(isResolved)))))
        (expect (length headings) :to-equal (length unresolved))
        (expect (seq-filter (lambda (heading) (string-prefix-p "internal/parser/parser.go" heading))
                            headings)
                :to-equal '("internal/parser/parser.go (the file)"
                            "internal/parser/parser.go:15"
                            "internal/parser/parser.go:129-131"
                            "internal/parser/parser.go:134"
                            "internal/parser/parser.go:61 (outdated)"))
        (expect text :to-match "\n@vera-example (pending):\n> Is this branch reachable")))))

(describe "approve-text-pull-request"
  (it "joins the parts of approve-text-parts under their headings"
    (test-text--with-medium
      (let ((text (approve-text-pull-request)))
        (expect text :to-match "\\`# Rewrite the parser and engine scheduler\n")
        (expect (seq-filter (lambda (line) (string-prefix-p "## " line))
                            (split-string text "\n"))
                :to-equal '("## Description" "## Diff" "## Unresolved threads")))))

  (it "takes the user's parts and functions, and leaves out those with nothing"
    (test-text--with-medium
      (let ((approve-text-parts (list 'commits
                                      (lambda () "## Mine\n\nHello.\n")
                                      'pending-review
                                      (lambda () nil))))
        (expect (approve-text-pull-request)
                :to-match "\\`## Commits\n\n- dd4ac8a [^\n]+\n\\(- [^\n]+\n\\)\\{3\\}\n## Mine\n\nHello\\.\n\n## Your pending review\n\n3 comments")))))

(describe "approve-copy-markdown"
  (it "copies the pull request, a file, a hunk, a thread or a region's lines, as is at point"
    (test-text--with-medium
      (let ((kill-ring nil) (inhibit-message t))
        (approve-copy-markdown)
        (expect (car kill-ring) :to-equal (approve-text-pull-request))
        (magit-section-show (approve-test-find-section 'approve-file-section
                                                       "internal/parser/parser.go"))
        (goto-char (oref (approve-test-find-section 'approve-file-section
                                                    "internal/parser/parser.go")
                         start))
        (approve-copy-markdown)
        (expect (car kill-ring) :to-equal (approve-text-file "internal/parser/parser.go"))
        (let ((hunk (approve-test-find-section 'approve-hunk-section)))
          (goto-char (oref hunk start))
          (forward-line 2)
          (approve-copy-markdown)
          (expect (car kill-ring) :to-equal (approve-text-hunk (car (oref hunk value))
                                                               (cdr (oref hunk value)))))
        (goto-char (point-min))
        (search-forward "Done, it is reused now.")
        (approve-copy-markdown)
        (expect (car kill-ring) :to-equal (approve-text-thread "PRRT_kwDO85-qIzFQYiTYBM"))
        (goto-char (point-min))
        (search-forward "if err := oldStep(ctx, 13)")
        (let ((transient-mark-mode t))
          (push-mark (point) t t)
          (search-forward "if err != nil {")
          (approve-copy-markdown)
          (expect (car kill-ring)
                  :to-match "\\`internal/parser/parser.go:13\n\n```diff\n-\tif err := oldStep(ctx, 13)")
          (expect (region-active-p) :to-be nil)))))

  (it "is in the dispatch menu"
    (expect (transient-get-suffix 'approve-dispatch "Y") :to-be-truthy)))

;;; test-approve-text.el ends here
