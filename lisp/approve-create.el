;;; approve-create.el --- Create a pull request -*- lexical-binding: t; -*-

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

;; Creating a pull request (docs/flows.org, F24; decisions D61 and
;; D63).  Its buffer is the control center: it shows the pull request
;; to be, each part is written from it, and it creates it.
;;
;;   M-x approve-create-pull-request
;;
;; - Where it is run in a clone, the pull request comes from the branch
;;   checked out, as `approve-create-head-functions' say (approve.el
;;   puts the clone's there; the core never requires it, decision
;;   D36), and goes into the default branch of the repository, or of
;;   the one a fork was made from.  Commits GitHub lacks are pushed
;;   first when the user says so.  With C-u, or outside a clone, the
;;   repository and the branches are read from GitHub's lists.
;; - The new pull request's buffer (`approve-create-mode') shows where
;;   it goes, what it holds and what will come with it: its title, the
;;   branches, the commits and the diff GitHub compares (REST compare),
;;   drawn by the PR buffer's renderers, the reviewers, assignees,
;;   labels, milestone and draft state, which the PR buffer's keys
;;   choose (l a A M D), the template, and the description as GitHub
;;   renders it.  Its store's root is the pull request to be: nothing
;;   in it is GitHub's until it is created.
;; - The title and the description start as GitHub would have them:
;;   the one commit's title, else the branch's name in words; the
;;   repository's template as GitHub finds it, or the user's
;;   (`approve-create-template').  t writes the title on one line, d
;;   the description below (C-c C-n goes from place to place in it,
;;   C-c C-x checks a task, C-c C-d inserts a <details> block:
;;   approve-input.el, decision D60).  C-c C-c there saves the part
;;   here, and nothing goes to GitHub.
;; - C-c C-c in the buffer creates it (createPullRequest), with what a
;;   part still open says, then gives it the choices, and shows its own
;;   buffer.  The title and the description are kept for the session
;;   when the buffer is killed, until GitHub has them.
;;
;; Layer rules: this is the actions layer, with the buffer of a pull
;; request to be.  It reads the store, asks through the operations and
;; the pickers of approve-manage.el, and leaves the sending to the
;; action pipeline and the mutations.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'magit-section)
(require 'approve-api)
(require 'approve-log)
(require 'approve-model)
(require 'approve-session)
(require 'approve-queries)
(require 'approve-mutations)
(require 'approve-metadata)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-pr)
(require 'approve-sections)
(require 'approve-diff)
(require 'approve-input)
(require 'approve-actions)
(require 'approve-nav)
(require 'approve-manage)
(require 'approve-eldoc)

;;; Options

(defconst approve-create--template-choices
  '((const :tag "The repository's, as GitHub finds it" github)
    (const :tag "None" nil)
    (string :tag "This text")
    (list :tag "The text of a file" (const file) file)
    (function :tag "A function"))
  "The kinds of template `approve-create-template' takes.")

(defconst approve-create--template-type
  `(choice ,@approve-create--template-choices
           (repeat :tag "The first of these that gives a text"
                   (choice ,@approve-create--template-choices)))
  "The customization type of a template setting.")

(defcustom approve-create-template 'github
  "The template the description of a new pull request starts from.

  `github'      the repository's, as GitHub finds it on its default
                branch: pull_request_template (any case, with an
                extension such as .md or none) in .github/, the root
                or docs/, else in the owner's .github repository.
                When a PULL_REQUEST_TEMPLATE directory holds more,
                RET on the Template row picks another.
  nil           none
  a string      that text
  (file FILE)   the text of FILE
  a function    called with the pull request to be, a plist (:owner
                :repo :base :head :commits), it returns the text, or
                nil for none
  a list        of these: the first that gives a text

With no template, the description of a pull request of one commit
starts as that commit's message, as on GitHub.
`approve-create-template-by-repository' says otherwise for some
repositories.  To use your own where a repository has none:

  (setq approve-create-template \\='(github (file \"~/notes/pull-request.md\")))"
  :type approve-create--template-type
  :group 'approve)

(defcustom approve-create-template-by-repository nil
  "The template of new pull requests in some repositories.
An alist of (REGEXP . TEMPLATE).  The first REGEXP that matches the
\"OWNER/NAME\" of the repository a pull request goes into, ignoring
case, says its TEMPLATE, as `approve-create-template' does for the
others.  To have none in one repository:

  (setq approve-create-template-by-repository
        \\='((\"^acme/scratch$\" . nil)))"
  :type `(alist :key-type (regexp :tag "Repository") :value-type ,approve-create--template-type)
  :group 'approve)

(defcustom approve-create-input-display-action
  '((display-buffer-reuse-window display-buffer-below-selected)
    (window-height . 0.5))
  "How the description of a new pull request is shown while it is written.
A `display-buffer' action.  The default shows it below its buffer,
half as high, as a template is longer than a comment.  To write in
the same window:

  (setq approve-create-input-display-action
        \\='((display-buffer-same-window)))"
  :type 'sexp
  :group 'approve)

(defcustom approve-create-sections-hook
  '(approve-create-insert-header-section
    approve-create-insert-description-section
    approve-insert-commits-section
    approve-insert-diff-section)
  "The sections of a new pull request's buffer, in order.
The commits and the diff are the PR buffer's.  Add, remove and
reorder them with `approve-add-section-hook'."
  :type 'hook
  :group 'approve)

(defvar approve-create-head-functions nil
  "Functions that say which branch a new pull request comes from.
Each is called with no arguments where the command was run and
returns the branch on GitHub, a plist (:host :owner :repo :branch),
or nil.  The first that returns one wins.  It may also have :clone,
:local-branch and :remote, and :unpushed, the number of commits the
remote lacks (t when it lacks the branch), with :push, a function of
a CALLBACK that pushes them and calls CALLBACK with nil, or git's
error.  approve.el puts `approve-clone-new-pull-request-head' here.")

;;; State

(defvar-local approve-create--head nil
  "Where the pull request comes from: a plist of `approve-create-head-functions'.
Its :repository is GitHub's, from graphql/queries/new-pull-request.graphql.")

(defvar-local approve-create--base nil
  "The repository the pull request goes into, as GitHub gave it.")

(defvar-local approve-create--template nil
  "The template the description started from, a plist (:path :text), or nil.")

(defvar-local approve-create--initial nil
  "The title and description GitHub would give the pull request: (TITLE . BODY).
Nil until its comparison and templates are in.  The pull request's
own, its `title' and `body', start as these and follow them until
they are written (`approve-create--fill').")

(defvar-local approve-create--rendered-body nil
  "The description whose rendering is shown, or asked of GitHub.")

(defvar-local approve-create--render-error nil
  "Why GitHub could not render the description, an error, or nil.")

(defvar-local approve-create--created nil
  "Non-nil once GitHub has the pull request: nothing is kept then.")

(defvar-local approve-create--header-line nil
  "The header line of the buffer, computed at each redraw.")

(defvar approve-create--drafts (make-hash-table :test #'equal)
  "What was written for new pull requests whose buffer was killed.
By `approve-create--key'; each is a plist (:title :body :template
:drafts): the title and description, the template the description
started from, and the drafts of their inputs, ((TARGET . TEXT) ...).
They are kept for the session, so writing one again starts from it.")

;;; The pull request to be

(defun approve-create--same-repository-p (one other)
  "Return non-nil if ONE and OTHER, GitHub's repositories, are the same."
  (equal (alist-get 'id one) (alist-get 'id other)))

(defun approve-create--cross-p ()
  "Return non-nil if the pull request comes from another repository, a fork."
  (not (approve-create--same-repository-p (plist-get approve-create--head :repository)
                                          approve-create--base)))

(defun approve-create--head-ref ()
  "Return the head as GitHub names it in the base repository.
That is its branch, or OWNER:BRANCH for a fork's."
  (if (approve-create--cross-p)
      (format "%s:%s" (plist-get approve-create--head :owner)
              (plist-get approve-create--head :branch))
    (plist-get approve-create--head :branch)))

(defun approve-create--name (repository)
  "Return the OWNER/NAME of REPOSITORY, GitHub's."
  (alist-get 'nameWithOwner repository))

(defun approve-create--key ()
  "Return the key of the pull request to be, which its kept text is under.
It doesn't name the base branch, which may change while it is
written."
  (list (approve-model-meta :host)
        (approve-create--name approve-create--base)
        (approve-create--name (plist-get approve-create--head :repository))
        (plist-get approve-create--head :branch)))

(defun approve-create--target (part)
  "Return the target of the input of PART, `title' or `description'.
It is the key of its draft (`approve-input-read')."
  (cons 'new-pull-request (cons part (approve-create--key))))

(defun approve-create--compare-url (base-repository base head &optional files)
  "Return GitHub's page that opens a pull request of HEAD into BASE.
BASE-REPOSITORY is GitHub's; HEAD is as `approve-create--head-ref'.
With FILES, the comparison's page, whose anchors name its files."
  (format "%s/compare/%s...%s%s" (alist-get 'url base-repository)
          (url-hexify-string base (append '(?/) url-unreserved-chars))
          (url-hexify-string head (append '(?/ ?:) url-unreserved-chars))
          (if files "" "?expand=1")))

(defun approve-create--urls (base-branch)
  "Return the root's URLs for BASE-BRANCH: its page and its files' page."
  (let ((head-ref (approve-create--head-ref)))
    `((url . ,(approve-create--compare-url approve-create--base base-branch head-ref))
      (filesUrl . ,(approve-create--compare-url approve-create--base base-branch head-ref
                                                t)))))

(defun approve-create--root (base-branch viewer)
  "Return the pull request to be into BASE-BRANCH, by VIEWER, for the store.
It has the fields the PR buffer's renderers read: the branches, the
author, the choices, empty, and its page on GitHub, GitHub's page to
open it, with the page of its files (`filesUrl', which links to its
lines).  Its id is not GitHub's: it names the branches."
  (let ((head-ref (approve-create--head-ref)))
    `((__typename . "PullRequest")
      (id . ,(format "approve-new:%s:%s" (approve-create--name approve-create--base)
                     head-ref))
      (state . "OPEN")
      (baseRefName . ,base-branch)
      (headRefName . ,(plist-get approve-create--head :branch))
      (isCrossRepository . ,(approve-create--cross-p))
      (headRepositoryOwner (login . ,(plist-get approve-create--head :owner)))
      (headRefOid . ,(let-alist (plist-get approve-create--head :repository)
                       .ref.target.oid))
      (author . ,viewer)
      (isDraft)
      (assignees)
      (labels)
      (reviewRequests)
      (milestone)
      ,@(approve-create--urls base-branch))))

(defun approve-create--patch (field value)
  "Make VALUE the FIELD of the pull request to be, without redrawing."
  (approve-model-patch `((__typename . "PullRequest")
                         (id . ,(approve-model-ref-id (approve-model-root-ref)))
                         (,field . ,value))))

(defun approve-create--set (field value)
  "Make VALUE the FIELD of the pull request to be, and redraw."
  (approve-create--patch field value)
  (approve-create-redraw))

(defun approve-create--commits ()
  "Return the commits of the pull request to be, oldest first."
  (mapcar (lambda (node) (alist-get 'commit node))
          (approve-model-nodes (approve-pr-field 'commits))))

(defun approve-create--open-pull-request (base-branch)
  "Return the open pull request of the head into BASE-BRANCH, or nil.
GitHub allows one; it is among the base repository's that
graphql/queries/new-pull-request.graphql found."
  (let ((head (approve-create--name (plist-get approve-create--head :repository)))
        (branch (plist-get approve-create--head :branch)))
    (seq-find (lambda (pr)
                (let-alist pr
                  (and (equal .baseRefName base-branch)
                       (string-equal-ignore-case (or .headRepository.nameWithOwner "") head)
                       branch)))
              (let-alist approve-create--base .pullRequests.nodes))))

;;; Templates

(defun approve-create--template-setting ()
  "Return the template setting of the repository the pull request goes into.
It is `approve-create-template-by-repository''s for it, else
`approve-create-template'."
  (let ((name (approve-create--name approve-create--base))
        (case-fold-search t))
    (if-let* ((entry (seq-find (lambda (entry) (string-match-p (car entry) name))
                               approve-create-template-by-repository)))
        (cdr entry)
      approve-create-template)))

(defun approve-create--github-wanted-p (&optional setting)
  "Return non-nil if SETTING, the template setting by default, needs GitHub's."
  (let ((setting (or setting (approve-create--template-setting))))
    (or (eq setting 'github)
        (and (consp setting) (not (functionp setting)) (not (eq (car setting) 'file))
             (memq 'github setting)
             t))))

(defun approve-create--plist ()
  "Return the pull request to be, as a template function is given it."
  (list :owner (approve-model-meta :owner) :repo (approve-model-meta :repo)
        :base (approve-pr-field 'baseRefName) :head (approve-create--head-ref)
        :commits (approve-create--commits)))

(defun approve-create--templates-of (setting)
  "Return the templates SETTING gives, each (:path :text), or nil.
SETTING is as `approve-create-template'; GitHub's are those fetched
\(the metadata `templates').  A list gives those of its first that
gives any."
  (pcase setting
    ('github (approve-metadata 'templates))
    ('nil nil)
    ((pred stringp) (list (list :path "approve-create-template" :text setting)))
    (`(file ,file)
     (list (list :path (abbreviate-file-name file)
                 :text (with-temp-buffer
                         (insert-file-contents (expand-file-name file))
                         (buffer-string)))))
    ((pred functionp)
     (when-let* ((text (funcall setting (approve-create--plist))))
       (list (list :path "a function" :text text))))
    ((pred consp) (seq-some #'approve-create--templates-of setting))))

(defun approve-create--templates ()
  "Return the templates the pull request may start from, the default first."
  (condition-case err
      (approve-create--templates-of (approve-create--template-setting))
    (file-error
     (message "Approve: could not read the template: %s" (error-message-string err))
     nil)))

(defun approve-create--template-name (template)
  "Return the name of TEMPLATE, a plist, as the Template row says it."
  (let ((from (plist-get template :repository)))
    (concat (plist-get template :path)
            (and from (not (equal from (approve-create--name approve-create--base)))
                 (concat " from " from)))))

;;; The title and the description

(defun approve-create--humanize (branch)
  "Return BRANCH as GitHub makes a title of it: words, the first capitalized.
Example: \"feature/add-presets\" => \"Feature/add presets\"."
  (let ((words (replace-regexp-in-string "[-_]" " " branch)))
    (if (string-empty-p words)
        words
      (concat (upcase (substring words 0 1)) (substring words 1)))))

(defun approve-create--commit-body (commit)
  "Return the message of COMMIT after its first paragraph's line."
  (string-trim (string-join (cdr (split-string (or (alist-get 'message commit) "") "\n"))
                            "\n")))

(defun approve-create--initial-parts (template)
  "Return the title and description a new pull request starts as: (TITLE . BODY).
TEMPLATE is a plist (:path :text), or nil.  As on GitHub, the title
is the commit's of a pull request of one commit, else its branch's
name in words; the description is the template, else that one
commit's message after its title."
  (let* ((commits (approve-create--commits))
         (one (and (= (length commits) 1) (car commits))))
    (cons (if one
              (alist-get 'messageHeadline one)
            (approve-create--humanize (plist-get approve-create--head :branch)))
          (string-trim-right (cond (template (plist-get template :text))
                                   (one (approve-create--commit-body one))
                                   (t ""))))))

(defun approve-create--fill ()
  "Give the pull request the title and description GitHub would.
A part written here, or kept from an earlier buffer, stays; the
others follow what GitHub would give, as the branch it goes into or
the templates change.  GitHub renders the description."
  (let* ((template (or approve-create--template (car (approve-create--templates))))
         (parts (approve-create--initial-parts template))
         (old approve-create--initial)
         (title (approve-pr-field 'title))
         (body (approve-pr-field 'body)))
    (setq approve-create--initial parts
          approve-create--template template)
    (when (or (null title) (equal title (car old)))
      (approve-create--patch 'title (car parts)))
    (when (or (null body) (equal body (cdr old)))
      (approve-create--patch 'body (cdr parts)))
    (approve-create--render-body)))

(defun approve-create--render-body ()
  "Ask GitHub to render the description, as the pull request will show it.
Its section shows the HTML once it is in.  A description rendered
already, or being rendered, is not asked for again, unless that
failed."
  (let ((body (approve-pr-field 'body))
        (buffer (current-buffer)))
    (when (and body (or approve-create--render-error
                        (not (equal body approve-create--rendered-body))))
      (setq approve-create--rendered-body body
            approve-create--render-error nil)
      (approve-create--patch 'bodyHTML nil)
      (unless (string-blank-p body)
        (approve-query-markdown
         body :progress "Rendering the description"
         :callback (lambda (html) (approve-create--rendered buffer body html nil))
         :errorback (lambda (err) (approve-create--rendered buffer body nil err)))))))

(defun approve-create--rendered (buffer body html err)
  "Show HTML, GitHub's rendering of BODY, or why not, ERR, in BUFFER.
The answer for a description changed since is dropped."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (equal body approve-create--rendered-body)
        (setq approve-create--render-error err)
        (approve-create--patch 'bodyHTML html)
        (approve-create-redraw)))))

(defun approve-create--set-body (body)
  "Make BODY the description of the pull request; GitHub renders it."
  (approve-create--patch 'body body)
  (approve-create--render-body)
  (approve-create-redraw))

(defun approve-create--input (part)
  "Return the open input buffer of PART, `title' or `description', or nil."
  (approve-input-find (approve-create--target part)))

(defun approve-create--inputs ()
  "Return the open input buffers of the title and the description."
  (delq nil (mapcar #'approve-create--input '(title description))))

;;; Loading

(defun approve-create--track (keys err)
  "Note that the queries KEYS are done, failed with ERR if non-nil."
  (dolist (key keys)
    (approve-session-remove :loading key)
    (if err
        (approve-session-map-put :errors key err)
      (approve-session-add :loaded key))))

(defun approve-create-load ()
  "Ask GitHub what the pull request holds, and for its templates.
The comparison of its branches (`approve-query-compare') fills the
commits and the diff; the templates are fetched when the setting
wants GitHub's.  The buffer redraws as each arrives, and the title
and the description are filled in once both are in."
  (let ((buffer (current-buffer))
        (keys '(files commits patches)))
    (dolist (key keys)
      (approve-session-add :loading key)
      (approve-session-map-remove :errors key))
    (approve-query-compare
     (approve-pr-field 'baseRefName) (approve-create--head-ref)
     :callback (lambda ()
                 (approve-create--track keys nil)
                 (approve-create--arrived buffer))
     :errorback (lambda (err)
                  (approve-create--track keys err)
                  (approve-create--arrived buffer)))
    (when (approve-create--github-wanted-p)
      (approve-session-add :loading 'templates)
      (approve-session-map-remove :errors 'templates)
      (approve-metadata-fetch
       'templates
       :callback (lambda (_templates)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (approve-create--track '(templates) nil)
                       (approve-create--arrived buffer))))
       :errorback (lambda (err)
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer
                        (approve-create--track '(templates) err)
                        (approve-create--arrived buffer))))))
    (approve-create--render-body)
    (approve-create-redraw)))

(defun approve-create--ready-p ()
  "Return non-nil when the pull request's commits and templates are in."
  (and (not (approve-pr-loading-p))
       (approve-pr-loaded-p 'commits)))

(defun approve-create--arrived (buffer)
  "Redraw BUFFER as data arrived; once all of it is in, fill in its text.
The title and the description are GitHub's until they are written
\(`approve-create--fill').  Nothing opens by itself: the buffer is
where each part is written from."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (approve-create--ready-p)
        (approve-create--fill))
      (approve-create-redraw))))

(defun approve-create-refresh (&optional clear-caches)
  "Ask GitHub again what the new pull request holds.
The choices, the title and the description stay.  With a prefix
argument CLEAR-CACHES, also forget the templates and the
repository's other metadata."
  (interactive "P")
  (approve-create--check)
  (when clear-caches
    (approve-metadata-clear-cache))
  (approve-create-load))

;;; Drawing

(defconst approve-create--rows
  '(title repository branch changes reviewers assignees labels milestone draft template)
  "The rows of the header of a new pull request's buffer, in order.")

(defun approve-create--changes ()
  "Return the Changes row's value: what the pull request holds, or why not."
  (let-alist (approve-pr-fields '(comparison changedFiles additions deletions baseRefName))
    (let ((err (approve-pr-error 'commits))
          (open (approve-create--open-pull-request .baseRefName))
          (unpushed (plist-get approve-create--head :unpushed)))
      (approve-render-join
       (list
        (cond
         (err (concat (approve-face (format "Could not compare: %s"
                                            (approve-api-error-message err))
                                    'approve-error)
                      " " (approve-render-retry-hint)))
         ((approve-pr-loading-p 'commits) (approve-face "Loading…" 'approve-loading))
         ((eql .comparison.aheadBy 0)
          (approve-face (format "Nothing to merge: %s has every commit of %s"
                                .baseRefName (approve-create--head-ref))
                        'approve-error))
         (.comparison
          (approve-render-join
           (list (format "%d commit%s" .comparison.totalCommits
                         (if (eql .comparison.totalCommits 1) "" "s"))
                 (format "%d file%s" .changedFiles (if (eql .changedFiles 1) "" "s"))
                 (approve-sections-counts (or .additions 0) (or .deletions 0))
                 (and (> (or .comparison.behindBy 0) 0)
                      (approve-face (format "%s has %d commit%s since" .baseRefName
                                            .comparison.behindBy
                                            (if (eql .comparison.behindBy 1) "" "s"))
                                    'approve-dim))))))
        (and unpushed
             (approve-face (if (eq unpushed t)
                               "the branch is not pushed"
                             (format "%d commit%s not pushed" unpushed
                                     (if (eql unpushed 1) "" "s")))
                           'approve-outdated))
        (and open
             (approve-face (format "#%s from %s into %s is open already"
                                   (alist-get 'number open) (approve-create--head-ref)
                                   .baseRefName)
                           'approve-error)))))))

(defun approve-create--template-row ()
  "Return the Template row's value: the template the text starts from.
It is the one picked, else the first offered, which the text takes."
  (let* ((offered (and (approve-pr-loaded-p 'commits) (approve-create--templates)))
         (template (or approve-create--template (car offered)))
         (err (approve-pr-error 'templates)))
    (cond
     ((approve-pr-loading-p 'templates) (approve-face "Loading…" 'approve-loading))
     (err (approve-face (format "Could not fetch the templates: %s"
                                (approve-api-error-message err))
                        'approve-error))
     (template
      (concat (approve-create--template-name template)
              (and (cdr offered)
                   (approve-face (format "  %d of %d · %s"
                                         (1+ (or (seq-position offered template) 0))
                                         (length offered)
                                         (substitute-command-keys
                                          "\\<approve-create-mode-map>\\[approve-create-visit] for another"))
                                 'approve-dim)))))))

(defun approve-create--row-value (row)
  "Return the value of ROW of the header, text or nil for none."
  (pcase row
    ('title (if-let* ((title (approve-pr-field 'title)))
                (approve-face title 'approve-title)
              (and (approve-pr-loading-p) (approve-face "Loading…" 'approve-loading))))
    ('repository (let ((name (approve-create--name approve-create--base)))
                   (propertize name 'approve-url (alist-get 'url approve-create--base))))
    ('changes (approve-create--changes))
    ('draft (if (approve-pr-field 'isDraft)
                (approve-face "Yes, not ready for review" 'approve-state-draft)
              "No"))
    ('template (approve-create--template-row))
    (_ (approve-sections-meta-value row))))

(defun approve-create-insert-header-section ()
  "Insert the header of a new pull request: what it is, where it goes.
Its rows are the title, the repository, the branches, the changes,
the reviewers, assignees, labels and milestone it will have,
whether it is a draft, and the template its description started
from.  RET on a row changes it."
  (magit-insert-section (approve-header-section)
    (dolist (row approve-create--rows)
      (magit-insert-section (approve-meta-section row)
        (insert (approve-sections-meta-row (capitalize (symbol-name row))
                                           (approve-create--row-value row))
                "\n")))
    (insert "\n")))

(defun approve-create--description-failure (err)
  "Return the line saying GitHub could not render the description, for ERR."
  (concat (approve-icon 'error 'approve-error) " "
          (approve-face (format "Could not render the description: %s"
                                (approve-api-error-message err))
                        'approve-error)
          (approve-face " · " 'approve-dim)
          (approve-render-retry-hint)
          "\n"))

(defun approve-create-insert-description-section ()
  "Insert the description the pull request will have, as GitHub shows it.
GitHub renders its markdown, so a template's hints don't show; its
markdown shows instead when GitHub could not.  RET on it writes it."
  (magit-insert-section (approve-description-section)
    (magit-insert-heading
      (approve-sections-heading "Description" nil
                                (approve-render-hints '(approve-create-edit "edit"))))
    (let ((start (point))
          (body (approve-pr-field 'body))
          (html (approve-pr-field 'bodyHTML)))
      (cond
       ((null body)
        (insert (if (approve-pr-loading-p)
                    (approve-render-loading)
                  (approve-render-empty "Written once GitHub has compared the branches."))))
       ((string-blank-p body)
        (insert (approve-render-empty "No description provided.")))
       (approve-create--render-error
        (insert (approve-create--description-failure approve-create--render-error)
                "\n" body "\n"))
       ((null html)
        (insert (approve-render-loading "the description")))
       ((not (approve-html-insert html))
        (insert (approve-render-empty "No description provided."))))
      (approve-sections-insert-body start))
    (insert "\n")))

(defun approve-create--compute-header-line ()
  "Return the header line: the new pull request, its branches, the keys.
In evil's normal state, where t and d are a motion and an operator,
the keys name the one that edits the part at point."
  (let* ((title (approve-face "New pull request" (list (list :height approve-title-height)
                                                       'approve-title)))
         (where (concat (approve-create--name approve-create--base) " "
                        (approve-face (or (approve-pr-field 'baseRefName) "?") 'approve-branch)
                        (approve-face " ← " 'approve-dim)
                        (approve-face (approve-create--head-ref) 'approve-branch)))
         (loading (and (approve-pr-loading-p)
                       (approve-face "loading…" 'approve-loading)))
         (hints (approve-render-key-hints
                 `((approve-create-submit "create")
                   ,@(if (approve-render-key #'approve-create-describe)
                         '((approve-create-edit-title "title")
                           (approve-create-describe "description"))
                       '((approve-create-edit "edit")))
                   (approve-create-dispatch "menu")))))
    (concat " " (approve-render-justify (approve-render-join (list title where loading))
                                        hints))))

(defun approve-create-redraw ()
  "Draw the new pull request's buffer again from its store.
Point stays where it was, and folded sections stay folded."
  (approve-redraw-sections
   (lambda () (magit-run-section-hook 'approve-create-sections-hook)))
  (setq approve-create--header-line (approve-create--compute-header-line))
  (force-mode-line-update))

;;; The mode

(defvar-keymap approve-create-mode-map
  :doc "Keymap of `approve-create-mode'."
  "C-c C-c" #'approve-create-submit
  "C-c C-k" #'approve-create-abort
  "g" #'approve-create-refresh
  "e" #'approve-create-edit
  "d" #'approve-create-describe
  "t" #'approve-create-edit-title
  "l" #'approve-create-set-labels
  "a" #'approve-create-set-assignees
  "A" #'approve-create-request-reviewers
  "M" #'approve-create-set-milestone
  "D" #'approve-create-toggle-draft
  "b" #'approve-create-set-base
  "RET" #'approve-create-visit
  "<remap> <magit-section-toggle>" #'approve-section-toggle
  "O" #'approve-fold-others
  "o" #'approve-browse
  "y" #'approve-copy
  "K" #'approve-show-details)

(define-derived-mode approve-create-mode magit-section-mode "Approve-New"
  "Major mode of the buffer of a pull request to be created (flow F24).
It shows the pull request to be: its title, where it goes, what it
holds, what comes with it and its description.  Each part is
written from here (\\[approve-create-edit-title] the title, \\[approve-create-describe] the description),
and \\[approve-create-submit] creates it.

\\{approve-create-mode-map}"
  :group 'approve
  (setq-local magit-section-highlight-current nil)
  (setq-local header-line-format 'approve-create--header-line)
  (setq-local revert-buffer-function (lambda (&rest _) (approve-create-refresh)))
  (setq-local approve-render-refresh-command #'approve-create-refresh)
  (add-function :filter-return (local 'filter-buffer-substring-function)
                #'approve-render-strip-decorations '((depth . 90)))
  (add-hook 'kill-buffer-hook #'approve-create--keep-draft nil t)
  (approve-eldoc-setup)
  ;; Evil's bindings load with the first buffer that may need them
  ;; (decision D17).
  (when (featurep 'evil)
    (require 'approve-evil)))

(defun approve-create--check ()
  "Signal a `user-error' unless this is a new pull request's buffer."
  (unless (and (derived-mode-p 'approve-create-mode) (approve-model-root-ref))
    (user-error "Not in the buffer of a new pull request")))

;;; Drafts

(defun approve-create--part-drafts ()
  "Return the drafts of the inputs of the title and description.
Each is (TARGET . TEXT)."
  (delq nil (mapcar (lambda (part)
                      (let ((target (approve-create--target part)))
                        (when-let* ((text (approve-input-draft target)))
                          (cons target text))))
                    '(title description))))

(defun approve-create--keep-draft ()
  "Keep what was written for the pull request, for the session.
Killing its buffer drops its session; the title and the description
are kept apart when they were written, with the drafts of their
inputs, so writing the same pull request again starts from them.  A
part still open in its input keeps its text as a draft, as aborting
it does.  Once GitHub has the pull request, nothing is kept."
  (when (and (approve-model-root-ref) (not approve-create--created))
    (dolist (input (approve-create--inputs))
      (with-current-buffer input
        (approve-input-abort)))
    (let ((key (approve-create--key))
          (parts (cons (approve-pr-field 'title) (approve-pr-field 'body)))
          (drafts (approve-create--part-drafts)))
      (if (or drafts (not (equal parts (or approve-create--initial '(nil)))))
          (puthash key (list :title (car parts) :body (cdr parts)
                             :template approve-create--template :drafts drafts)
                   approve-create--drafts)
        (remhash key approve-create--drafts)))))

(defun approve-create--restore-draft ()
  "Take back what was written in an earlier buffer of the pull request."
  (let ((key (approve-create--key)))
    (when-let* ((kept (gethash key approve-create--drafts)))
      (remhash key approve-create--drafts)
      (approve-create--patch 'title (plist-get kept :title))
      (approve-create--patch 'body (plist-get kept :body))
      (setq approve-create--template (plist-get kept :template))
      (pcase-dolist (`(,target . ,text) (plist-get kept :drafts))
        (approve-session-map-put :drafts target text))
      (message "Approve: what you wrote is back"))))

;;; Creating it

(defun approve-create--why-not ()
  "Return why the pull request can't be created now, or nil."
  (let-alist (approve-pr-fields '(comparison baseRefName title))
    (cond
     ((approve-session-get :inflight) "The pull request is being created")
     ((approve-pr-loading-p) "Wait until the pull request has loaded")
     ((approve-pr-error 'commits)
      (substitute-command-keys
       "GitHub could not compare the branches; \\<approve-create-mode-map>\\[approve-create-refresh] tries again"))
     ((eql .comparison.aheadBy 0)
      (format "There is nothing to merge: %s has every commit of %s"
              .baseRefName (approve-create--head-ref)))
     ((when-let* ((open (approve-create--open-pull-request .baseRefName)))
        (format "#%s from %s into %s is open already" (alist-get 'number open)
                (approve-create--head-ref) .baseRefName)))
     ((null .title) "Wait until the pull request has loaded")
     ((string-blank-p .title)
      (substitute-command-keys
       "The pull request needs a title: \\<approve-create-mode-map>\\[approve-create-edit-title] writes it")))))

(defun approve-create--preflight ()
  "Return the root of the pull request to be, if it can be created now.
Signal a `user-error' saying why not, otherwise."
  (approve-create--check)
  (when-let* ((why (approve-create--why-not)))
    (user-error "%s" why))
  (approve-model-root-ref))

(defun approve-create--parts-preflight ()
  "Return the root when the title and the description can be written.
They can once they start as GitHub would have them, which needs its
comparison; signal a `user-error' saying why not, otherwise."
  (approve-create--check)
  (unless (approve-pr-field 'title)
    (user-error "%s" (if (and (approve-pr-error 'commits) (not (approve-pr-loading-p)))
                         (substitute-command-keys
                          "GitHub could not compare the branches; \\<approve-create-mode-map>\\[approve-create-refresh] tries again")
                       "Wait until the pull request has loaded")))
  (approve-model-root-ref))

(put 'approve-create-submit 'approve-preflight #'approve-create--preflight)
(dolist (command '(approve-create-edit approve-create-describe approve-create-edit-title
                   approve-create-pick-template))
  (put command 'approve-preflight #'approve-create--parts-preflight))

(defun approve-create--choices ()
  "Return the choices to give the pull request once created, a plist.
:labels, :assignees and :milestone are ids; :reviewers is a list of
\(KIND . ID), KIND `user', `team' or `bot'."
  (let ((ids (lambda (things) (mapcar (lambda (thing) (alist-get 'id thing)) things))))
    (list :labels (funcall ids (approve-pr-field 'labels))
          :assignees (funcall ids (approve-pr-field 'assignees))
          :reviewers (mapcar #'cdr (approve-manage-requested))
          :milestone (alist-get 'id (approve-pr-field 'milestone)))))

(defun approve-create--give (choices callback)
  "Give the pull request of the current PR buffer CHOICES, one after the other.
CHOICES are as `approve-create--choices'.  CALLBACK is called with
what could not be given, a list of messages, once all are sent: one
that fails doesn't stop the others, as the pull request exists."
  (let* ((failures nil)
         (reviewers (plist-get choices :reviewers))
         (kind (lambda (wanted)
                 (delq nil (mapcar (lambda (entry) (and (eq (car entry) wanted) (cdr entry)))
                                   reviewers))))
         (steps
          (delq nil
                (list
                 (and (plist-get choices :labels)
                      (cons "add the labels"
                            (lambda (done fail)
                              (approve-mutation-set-labels (plist-get choices :labels) nil
                                                           :callback done :errorback fail))))
                 (and (plist-get choices :assignees)
                      (cons "assign people"
                            (lambda (done fail)
                              (approve-mutation-set-assignees (plist-get choices :assignees) nil
                                                              :callback done :errorback fail))))
                 (and reviewers
                      (cons "ask for reviews"
                            (lambda (done fail)
                              (approve-mutation-request-reviews
                               :users (funcall kind 'user) :teams (funcall kind 'team)
                               :bots (funcall kind 'bot)
                               :callback done :errorback fail))))
                 (and (plist-get choices :milestone)
                      (cons "set the milestone"
                            (lambda (done fail)
                              (approve-mutation-set-milestone (plist-get choices :milestone)
                                                              :callback done :errorback fail))))))))
    (cl-labels ((next (steps)
                  (if (null steps)
                      (funcall callback (nreverse failures))
                    (funcall (cdar steps)
                             (lambda (_result) (next (cdr steps)))
                             (lambda (err)
                               (push (format "could not %s: %s" (caar steps)
                                             (approve-api-error-message err))
                                     failures)
                               (next (cdr steps)))))))
      (next steps))))

(defun approve-create--created (pr choices callback)
  "Open the buffer of PR, just created, unseen; give it CHOICES; call CALLBACK.
PR is GitHub's answer (id, number, url).  The buffer loads once the
choices are sent; CALLBACK gets a plist of :buffer and :failures."
  (let* ((buffer (approve-pr-setup-buffer (approve-parse-url (alist-get 'url pr)))))
    (with-current-buffer buffer
      (approve-model-load `((__typename . "PullRequest") (id . ,(alist-get 'id pr))
                            (number . ,(alist-get 'number pr)) (url . ,(alist-get 'url pr)))
                          t)
      (approve-create--give
       choices
       (lambda (failures)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (approve-pr-load)))
         (funcall callback (list :buffer buffer :failures failures)))))))

(defun approve-create--send (callback errorback)
  "Create the pull request with its title, description and choices.
CALLBACK and ERRORBACK are the action pipeline's (F00); its
command checked that it can be created."
  (approve-create--check)
  (let ((choices (approve-create--choices)))
    (approve-mutation-create-pull-request
     :repository-id (alist-get 'id approve-create--base)
     :base (approve-pr-field 'baseRefName)
     :head (approve-create--head-ref)
     :title (approve-pr-field 'title) :body (or (approve-pr-field 'body) "")
     :draft (approve-pr-field 'isDraft)
     :maintainer-can-modify (approve-create--cross-p)
     :callback (lambda (pr) (approve-create--created pr choices callback))
     :errorback errorback)))

(defun approve-create--done (result)
  "Show the pull request just created, from RESULT, in place of its buffer.
RESULT is the plist of `approve-create--created'.  The new pull
request's buffer goes once the action is over, keeping nothing."
  (let* ((buffer (plist-get result :buffer))
         (failures (plist-get result :failures))
         (create (current-buffer))
         (window (get-buffer-window create)))
    (setq approve-create--created t)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (approve-pr-remember (approve-parse-url (approve-pr-field 'url))))
      (if (window-live-p window)
          (set-window-buffer window buffer)
        (pop-to-buffer-same-window buffer))
      (message "%s" (concat (format "Approve: created #%s" (with-current-buffer buffer
                                                            (approve-pr-field 'number)))
                            (and failures (concat ", but " (string-join failures "; "))))))
    (run-at-time 0 nil (lambda ()
                         (when (buffer-live-p create)
                           (kill-buffer create))))))

(defun approve-create-submit ()
  "Create the pull request, with its title, description and choices.
A title or description still open in its input is saved first, as
\\<approve-input-mode-map>\\[approve-input-commit] there saves it: what it shows is what is sent.  Once
GitHub has it, its own buffer takes the window."
  (interactive)
  (approve-create--preflight)
  (dolist (input (approve-create--inputs))
    (with-current-buffer input
      (approve-input-commit)))
  (approve-action-run
   :what "create the pull request"
   :send (lambda (_text callback errorback) (approve-create--send callback errorback))
   :done #'approve-create--done))

(defun approve-create-abort ()
  "Close the new pull request's buffer, creating nothing.
The title and the description, and a part still open, are kept for
the session: writing the same pull request again starts from them."
  (interactive)
  (approve-create--check)
  (let ((key (approve-create--key)))
    (kill-buffer (current-buffer))
    (when (gethash key approve-create--drafts)
      (message "Approve: kept what you wrote for this pull request"))))

;;; Writing its parts

(defun approve-create--input-context ()
  "Return where the pull request goes, for the header line of its inputs."
  (format "new pull request into %s from %s" (approve-pr-field 'baseRefName)
          (approve-create--head-ref)))

(defun approve-create-edit-title ()
  "Write the title of the pull request, on one line.
It starts as GitHub's would: the one commit's title, else the
branch's name in words.  \\<approve-input-mode-map>\\[approve-input-commit] there saves it here; nothing
goes to GitHub until \\<approve-create-mode-map>\\[approve-create-submit] creates the pull request."
  (interactive)
  (approve-create--parts-preflight)
  (let ((target (approve-create--target 'title)))
    (approve-input-read
     :prompt "Title" :context (approve-create--input-context)
     :target target :name (format "new pull request title %s" (approve-create--head-ref))
     :initial (approve-pr-field 'title) :single-line t :commit-label "save"
     :on-commit (lambda (text)
                  (approve-input-clear-draft target)
                  (approve-create--set 'title text)))))

(defun approve-create-describe ()
  "Write the description of the pull request.
It opens below (`approve-create-input-display-action') as it is: at
first the template (`approve-create-template'), with point on its
first place to write.  \\<approve-input-mode-map>\\[approve-input-commit] there saves it here, where GitHub
renders it; nothing goes to GitHub until \\<approve-create-mode-map>\\[approve-create-submit] creates the
pull request."
  (interactive)
  (approve-create--parts-preflight)
  (let* ((target (approve-create--target 'description))
         (fresh (not (or (approve-create--input 'description) (approve-input-draft target))))
         (input (approve-input-read
                 :prompt "Description" :context (approve-create--input-context)
                 :target target
                 :name (format "new pull request description %s" (approve-create--head-ref))
                 :initial (approve-pr-field 'body) :allow-empty t :commit-label "save"
                 :display approve-create-input-display-action
                 :on-commit (lambda (text)
                              (approve-input-clear-draft target)
                              (approve-create--set-body text)))))
    ;; A template starts on its first place to write; other text at
    ;; its end, to go on writing.
    (when (and fresh (buffer-live-p input))
      (with-current-buffer input
        (goto-char (point-min))
        (condition-case nil
            (approve-input-next-place)
          (user-error (goto-char (point-max))))
        (when-let* ((window (get-buffer-window input)))
          (set-window-point window (point)))))
    input))

(defun approve-create-edit ()
  "Write the part of the pull request at point.
On the Title row, its title (\\[approve-create-edit-title]); elsewhere, its description
\(\\[approve-create-describe])."
  (interactive)
  (let ((context (approve-context-of-sections)))
    (if (and (eq (plist-get context :kind) 'meta) (eq (plist-get context :row) 'title))
        (approve-create-edit-title)
      (approve-create-describe))))

(defun approve-create-pick-template ()
  "Start the description again from another of the repository's templates.
The description is replaced, after asking when it was written in;
the title stays.  An open description gets the template, to save."
  (interactive)
  (approve-create--parts-preflight)
  (let* ((templates (or (approve-create--templates)
                        (user-error "No template to pick from here")))
         (names (mapcar #'approve-create--template-name templates))
         (choice (approve-manage-read-one
                  "Template: " names :category 'approve-template
                  :default (and approve-create--template
                                (approve-create--template-name approve-create--template))))
         (template (nth (or (seq-position names choice) 0) templates))
         (target (approve-create--target 'description))
         (input (approve-create--input 'description))
         (text (cond (input (with-current-buffer input (approve-input-text)))
                     ((approve-input-draft target))
                     (t (approve-pr-field 'body))))
         (old (and approve-create--template
                   (string-trim (plist-get approve-create--template :text))))
         (new (string-trim-right (plist-get template :text))))
    (when (or (member (string-trim (or text "")) (list "" old))
              (y-or-n-p "Replace the description you wrote with the template? "))
      (setq approve-create--template template)
      (if input
          (with-current-buffer input
            (erase-buffer)
            (insert new "\n")
            (goto-char (point-min)))
        (approve-input-clear-draft target)
        (approve-create--set-body new))
      (approve-create-redraw))))

;;; Choices

(defun approve-create--choices-preflight ()
  "Return the root when the pull request's choices can be changed here."
  (approve-create--check)
  (approve-model-root-ref))

(dolist (command '(approve-create-set-labels approve-create-set-assignees
                   approve-create-request-reviewers approve-create-set-milestone
                   approve-create-toggle-draft approve-create-set-base))
  (put command 'approve-preflight #'approve-create--choices-preflight))

(defun approve-create-set-labels ()
  "Choose the labels the pull request will have, among the repository's."
  (interactive)
  (approve-create--choices-preflight)
  (approve-create--set 'labels (approve-manage-read-labels)))

(defun approve-create-set-assignees ()
  "Choose who will be assigned to the pull request."
  (interactive)
  (approve-create--choices-preflight)
  (approve-create--set 'assignees (approve-manage-read-assignees)))

(defun approve-create-request-reviewers ()
  "Choose who will be asked to review the pull request.
The people who can be assigned in the repository are offered, and
the teams of its organization; never you, the author."
  (interactive)
  (approve-create--choices-preflight)
  (approve-create--set 'reviewRequests
                       (mapcar (lambda (candidate)
                                 `((requestedReviewer . ,(nth 4 candidate))))
                               (approve-manage-read-reviewers))))

(defun approve-create-set-milestone ()
  "Choose the milestone the pull request will be in, or none."
  (interactive)
  (approve-create--choices-preflight)
  (pcase-let ((`(,changed . ,milestone) (approve-manage-read-milestone)))
    (when changed
      (approve-create--set 'milestone milestone))))

(defun approve-create-toggle-draft ()
  "Make the pull request a draft, not ready for review yet, or not."
  (interactive)
  (approve-create--choices-preflight)
  (approve-create--set 'isDraft (not (approve-pr-field 'isDraft)))
  (message "Approve: the pull request will be %s"
           (if (approve-pr-field 'isDraft) "a draft" "ready for review")))

(defun approve-create--read-branch (repository prompt &optional default host)
  "Read a branch of REPOSITORY, GitHub's, with PROMPT; DEFAULT first.
Its branches are offered, the newest commit's first; HOST is the API
host.  Another name may be typed."
  (let* ((answer (approve-create--wait
                  (format "ask GitHub for the branches of %s" (approve-create--name repository))
                  (lambda (callback errorback)
                    (approve-query-branches (alist-get 'login (alist-get 'owner repository))
                                            (alist-get 'name repository)
                                            :host host :callback callback :errorback errorback))))
         (default (or default (let-alist answer .defaultBranchRef.name)))
         (names (mapcar (lambda (ref) (alist-get 'name ref)) (let-alist answer .refs.nodes)))
         (names (if default (cons default (delete default names)) names)))
    (approve-input-with-submit-key
      (completing-read (format-prompt prompt default)
                       (approve-manage-table names nil 'approve-branch)
                       nil nil nil nil default))))

(defun approve-create-set-base (branch)
  "Make BRANCH, of the base repository, the branch the pull request goes into.
Interactively, its branches are offered, its default branch first.
GitHub compares the branches again."
  (interactive
   (progn
     (approve-create--choices-preflight)
     (list (approve-create--read-branch approve-create--base "Into branch"
                                        (approve-pr-field 'baseRefName) (approve-query-host)))))
  (approve-create--choices-preflight)
  (unless (equal branch (approve-pr-field 'baseRefName))
    (approve-model-patch `((__typename . "PullRequest")
                           (id . ,(approve-model-ref-id (approve-model-root-ref)))
                           (baseRefName . ,branch)
                           ,@(approve-create--urls branch)))
    (approve-create-load)))

;;; Visiting

(defconst approve-create--row-commands
  '((title . approve-create-edit-title)
    (branch . approve-create-set-base)
    (reviewers . approve-create-request-reviewers)
    (assignees . approve-create-set-assignees)
    (labels . approve-create-set-labels)
    (milestone . approve-create-set-milestone)
    (draft . approve-create-toggle-draft)
    (template . approve-create-pick-template))
  "The commands RET runs on the rows of a new pull request's header.")

(defun approve-create-visit ()
  "Change the part at point, or follow the thing at point.
On the rows of the title, the branches, reviewers, assignees,
labels, milestone, draft and template, change them; in the
description, write it, but on a link, follow it.  Elsewhere, as
\\[approve-visit] does: a commit shows in Magit or on GitHub, a line
of the diff the whole file."
  (interactive)
  (let ((context (approve-context-of-sections)))
    (if-let* ((command (pcase (plist-get context :kind)
                         ('meta (alist-get (plist-get context :row)
                                           approve-create--row-commands))
                         ('description
                          (and (eq (plist-get (approve-context-at-point) :kind) 'description)
                               #'approve-create-describe)))))
        (call-interactively command)
      (approve-visit))))

;;; Starting

(defun approve-create--wait (what start)
  "Call START with a CALLBACK and an ERRORBACK, and wait until one is called.
Return what CALLBACK got.  WHAT says what is waited for, such as \"ask
GitHub about fix\": the echo area says it meanwhile, and a
`user-error' says it could not be done when ERRORBACK gets an error
\(an approve-api error, or a message).  \\[keyboard-quit] stops waiting."
  (let* ((none (make-symbol "none"))
         (value none)
         (failure nil))
    (funcall start
             (lambda (result) (setq value result))
             (lambda (err) (setq failure (or err "it failed"))))
    (when (and (eq value none) (not failure))
      (with-temp-message (format "Approve: waiting to %s..." what)
        (while (and (eq value none) (not failure))
          (accept-process-output nil 0.05))))
    (when failure
      (user-error "Could not %s: %s" what (if (stringp failure)
                                              failure
                                            (approve-api-error-message failure))))
    value))

(defun approve-create--head-here ()
  "Return the branch a new pull request comes from here, or nil.
It is the first one of `approve-create-head-functions'.  A function
that fails is logged and passed over."
  (run-hook-wrapped 'approve-create-head-functions
                    (lambda (function)
                      (condition-case-unless-debug err
                          (funcall function)
                        (error (approve-log-condition "The branch of a new pull request" err)
                               nil)))))

(defun approve-create--default-repository ()
  "Return the OWNER/NAME of the repository of the current Approve buffer, or nil."
  (when-let* ((owner (ignore-errors (approve-model-meta :owner))))
    (format "%s/%s" owner (approve-model-meta :repo))))

(defun approve-create--read-head (here)
  "Read where a new pull request comes from: a repository and its branch.
HERE, the branch where the command runs, or nil, gives the defaults.
Return a plist (:host :owner :repo :branch)."
  (let* ((host (or (plist-get here :host) (approve-api-web-host)))
         (api-host (approve-api-host-from-web-host host))
         (default (if here
                      (format "%s/%s" (plist-get here :owner) (plist-get here :repo))
                    (approve-create--default-repository)))
         (names (ignore-errors
                  (approve-create--wait
                   "ask GitHub for your repositories"
                   (lambda (callback errorback)
                     (approve-query-viewer-repositories
                      :host api-host :callback callback :errorback errorback)))))
         (names (if default (cons default (delete default names)) names))
         (name (approve-input-with-submit-key
                 (completing-read (format-prompt "Pull request in repository" default)
                                  (approve-manage-table names nil 'approve-repository)
                                  nil nil nil nil default)))
         (parts (split-string name "/")))
    (unless (and (= (length parts) 2) (not (member "" parts)))
      (user-error "Not a repository: %s; write it OWNER/NAME" name))
    (let* ((repository `((name . ,(cadr parts)) (nameWithOwner . ,name)
                         (owner (login . ,(car parts)))))
           (branch (approve-create--read-branch
                    repository "From branch"
                    (and here (equal name default) (plist-get here :branch))
                    api-host)))
      (if (and here (equal name default) (equal branch (plist-get here :branch)))
          here
        (list :host host :owner (car parts) :repo (cadr parts) :branch branch)))))

(defun approve-create--offer-push (head)
  "Push what GitHub lacks of HEAD, a branch, if it has any and the user says so.
HEAD is as `approve-create-head-functions' give it.  The push is
waited for."
  (when-let* ((unpushed (plist-get head :unpushed))
              (push (plist-get head :push)))
    (let ((branch (or (plist-get head :local-branch) (plist-get head :branch)))
          (remote (or (plist-get head :remote) "its remote")))
      (when (y-or-n-p (if (eq unpushed t)
                          (format "GitHub hasn't %s; push it to %s first? " branch remote)
                        (format "Push the %d commit%s of %s that %s lacks first? "
                                unpushed (if (eql unpushed 1) "" "s") branch remote)))
        (approve-create--wait (format "push %s to %s" branch remote)
                              (lambda (callback errorback)
                                (funcall push (lambda (failure)
                                                (if failure
                                                    (funcall errorback failure)
                                                  (funcall callback t))))))
        (setq head (plist-put (copy-sequence head) :unpushed nil)))))
  head)

(defun approve-create--buffer-name (base head)
  "Return the name of the buffer of a new pull request of HEAD into BASE.
BASE is the base repository's OWNER/NAME, HEAD as GitHub names it."
  (format "*approve-new: %s %s*" base head))

(defun approve-create--setup (head base-repository base-branch viewer)
  "Make the current buffer the new pull request of HEAD into BASE-BRANCH.
HEAD is a branch with its :repository; BASE-REPOSITORY is GitHub's;
VIEWER is who will author it.  Its directory is HEAD's clone, else as
a PR buffer's (decision D56)."
  (approve-create-mode)
  (setq default-directory
        (file-name-as-directory
         (or (plist-get head :clone)
             (approve-pr-directory (list :host (plist-get head :host)
                                         :owner (alist-get 'login (alist-get 'owner base-repository))
                                         :repo (alist-get 'name base-repository))))))
  (approve-model-init (list :host (plist-get head :host)
                            :owner (alist-get 'login (alist-get 'owner base-repository))
                            :repo (alist-get 'name base-repository)
                            :viewer (alist-get 'login viewer)))
  (setq approve-create--head head
        approve-create--base base-repository)
  (approve-model-load (approve-create--root base-branch viewer) t)
  (approve-create--restore-draft)
  (approve-create-load))

(defun approve-create--start (head ask)
  "Open the buffer of a new pull request of HEAD, a branch (flow F24).
HEAD is a plist as `approve-create-head-functions' give it.  It goes
into the default branch of the repository a fork was made from, else
of its own; with ASK, the repository and the branch are read.
Return the buffer, or nil when an open pull request was shown."
  (let* ((head (approve-create--offer-push head))
         (owner (plist-get head :owner))
         (repo (plist-get head :repo))
         (branch (plist-get head :branch))
         (api-host (approve-api-host-from-web-host (plist-get head :host)))
         (data (approve-create--wait
                (format "ask GitHub about %s" branch)
                (lambda (callback errorback)
                  (approve-query-new-pull-request owner repo branch :host api-host
                                                  :callback callback :errorback errorback))))
         (repository (or (alist-get 'repository data)
                         (user-error "GitHub has no repository %s/%s, or the token can't read it"
                                     owner repo)))
         (head (plist-put (copy-sequence head) :repository repository))
         (choices (delq nil (list (alist-get 'parent repository) repository)))
         (base-repository
          (if (and ask (cdr choices))
              (let ((names (mapcar #'approve-create--name choices)))
                (nth (seq-position names (approve-manage-read-one
                                          "Into repository: " names :default (car names)))
                     choices))
            (car choices)))
         (default-branch (or (let-alist base-repository .defaultBranchRef.name)
                             (user-error "%s has no branch yet"
                                         (approve-create--name base-repository))))
         (base-branch (if ask
                          (approve-create--read-branch base-repository "Into branch"
                                                       default-branch api-host)
                        default-branch)))
    (unless (alist-get 'ref repository)
      (user-error "GitHub has no branch %s in %s/%s: push it first" branch owner repo))
    (when (and (approve-create--same-repository-p repository base-repository)
               (equal branch base-branch))
      (user-error (substitute-command-keys
                   "%s is the branch it would go into: check out the branch to propose, or \\[universal-argument] \\[approve-create-pull-request] to choose")
                  branch))
    (let* ((head-ref (if (approve-create--same-repository-p repository base-repository)
                         branch
                       (format "%s:%s" owner branch)))
           (name (approve-create--buffer-name (approve-create--name base-repository) head-ref))
           (open (let ((approve-create--head head)
                       (approve-create--base base-repository))
                   (approve-create--open-pull-request base-branch))))
      (if (and open
               (y-or-n-p (format "#%s from %s into %s is open already; show it? "
                                 (alist-get 'number open) head-ref base-branch)))
          (progn (approve-pr-open (approve-parse-url (alist-get 'url open)))
                 nil)
        (let ((buffer (get-buffer name)))
          (if (and buffer (with-current-buffer buffer (derived-mode-p 'approve-create-mode)))
              (with-current-buffer buffer
                (unless (equal base-branch (approve-pr-field 'baseRefName))
                  (approve-create-set-base base-branch)))
            (setq buffer (generate-new-buffer name))
            (with-current-buffer buffer
              (approve-create--setup head base-repository base-branch (alist-get 'viewer data))))
          (pop-to-buffer-same-window buffer)
          buffer)))))

;;;###autoload
(defun approve-create-pull-request (&optional ask)
  "Create a pull request on GitHub (flow F24).
Run in a clone, it proposes the branch checked out there, pushing
first what GitHub lacks of it if you say so, into the default branch
of the repository, or of the one it was forked from.  With a prefix
argument ASK, or where there is no clone, it asks for the
repository, the branch and the branch it goes into.

A buffer shows the pull request to be, and each part of it is
written from there: its title, where it goes, its commits and its
diff, what comes with it (reviewers, assignees, labels, milestone,
draft), which its keys choose, and its description, which starts as
the repository's template (`approve-create-template').
\\<approve-create-mode-map>\\[approve-create-submit] there creates it."
  (interactive "P")
  (let ((here (approve-create--head-here)))
    (approve-create--start (if (and here (not ask)) here (approve-create--read-head here))
                           (or ask (not here)))))

(provide 'approve-create)

;;; approve-create.el ends here
