;;; approve-dashboard.el --- The dashboard of pull requests -*- lexical-binding: t; -*-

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

;; The dashboard (docs/ui.org, "Dashboard"; docs/flows.org, F01;
;; decision D39): the lists of pull requests a review starts from, a
;; section each, as `approve-dashboard-sections' says.
;;
;;   Approve — pull requests                      @bjornlarsson · 10:42 · g refresh
;;
;;   ▾ Needs my review (3)
;;     ● #1234  Add retry logic to the GraphQL client  fuzzycode/approve  @alice  +340 −56  2h  ◐  ✗
;;   ▸ Recently viewed (10)
;;
;; - A list is a GitHub search (a string, or a function that returns
;;   one), or the pull requests opened in this Emacs session
;;   (`approve-pr-recent'), each of them asked for anew.  approve-list.el
;;   draws the rows, laid out together for every list so their columns
;;   line up, in the narrowest window that shows the dashboard; it is
;;   drawn again when that window's width changes.
;; - `approve-dashboard' shows the buffer and loads every list again; g
;;   (`approve-dashboard-refresh') does the same, G
;;   (`approve-dashboard-refresh-section') loads the list at point.  A
;;   list keeps its rows while it loads, and an answer to a request
;;   made before the list's last one is dropped.
;; - A heading counts what the list finds, "(20/23)" when it shows
;;   fewer.  + (`approve-dashboard-load-more') shows as many more as
;;   its :limit: the list loads again with them, and keeps that many
;;   when it loads again.
;; - RET, o, TAB and K are the PR buffer's commands (approve-nav.el,
;;   approve-eldoc.el): on a row they open or describe its pull
;;   request; on the heading of a search, o opens the search on
;;   GitHub.  TAB folds a list, T every list, O every list but
;;   the one at point (in evil, zo zc za one list, zM zm and zR zr every
;;   list, zp the others).
;; - y is a prefix of keys that copy a part of the pull request at
;;   point, in evil's normal state too (decision D59): y y the line of
;;   `approve-dashboard-copy-line-format', y u its URL, y s and y S its
;;   head commit's sha, short and whole, y b its head branch, y d its
;;   title, y r its repository and y a its author.  On the heading of a
;;   search, y y copies the search and y u its URL on GitHub.
;; - Like a PR buffer, the dashboard shows a token error once, instead
;;   of in every list.
;;
;; Layer rules: this is the buffers layer.  It runs queries
;; (approve-queries) and draws what they answer with the renderers.  It
;; keeps GitHub's answers as they are, in the buffer: lists have no
;; store.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'format-spec)
(require 'url-util)
(require 'magit-section)
(require 'approve-api)
(require 'approve-context)
(require 'approve-queries)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-list)
(require 'approve-pr)
(require 'approve-sections)
(require 'approve-nav)
(require 'approve-eldoc)

;;; Options

(defcustom approve-dashboard-sections
  '((:title "Needs my review"
     :filter "is:open review-requested:@me sort:updated-desc")
    (:title "My pull requests"
     :filter "is:open author:@me sort:updated-desc")
    (:title "Involved"
     :filter "is:open involves:@me -author:@me -review-requested:@me sort:updated-desc"
     :limit 10 :hidden t)
    (:title "Recently viewed" :recent t :limit 10 :hidden t))
  "The lists of the dashboard, in order.
Each is a plist:

  :title   the heading of the list; each list needs its own
  :filter  a GitHub search, such as \"is:open author:@me\", or a
           function of no arguments that returns one when the list
           loads.  \"is:pr\" is added when it says nothing of the type.
  :recent  non-nil for the pull requests opened in this Emacs
           session, newest first, instead of a search
  :limit   how many pull requests it shows at first, at most 100,
           and how many more + adds (`approve-dashboard-load-more');
           `approve-dashboard-limit' when absent
  :hidden  non-nil to show it collapsed at first

A search finds pull requests in every state unless it says
\"is:open\", in the order GitHub likes unless it says \"sort:\".
For the open pull requests of an organization, newest first:

  (add-to-list \\='approve-dashboard-sections
               \\='(:title \"My team\"
                 :filter (lambda () (format \"is:open org:%s\" my-org))
                 :limit 10)
               t)"
  :type '(repeat (plist :options ((:title string)
                                  (:filter (choice string function))
                                  (:recent boolean)
                                  (:limit natnum)
                                  (:hidden boolean))))
  :group 'approve)

(defcustom approve-dashboard-limit 20
  "How many pull requests a list of the dashboard shows at first.
+ on a list (`approve-dashboard-load-more') shows as many more.  A
list's :limit in `approve-dashboard-sections' says otherwise for it.
GitHub sends at most 100 at once.

  (setq approve-dashboard-limit 30)"
  :type 'natnum
  :group 'approve)

(defcustom approve-dashboard-copy-line-format "%r#%n %t (@%a) %u"
  "What y y (`approve-dashboard-copy-line') copies for a pull request.
A string, in which `format-spec' puts

  %r  the repository, owner/name
  %n  the number
  %t  the title
  %a  the author's login, without @; ghost for a deleted account
  %u  the URL
  %s  the head commit's sha, short; %S whole
  %b  the head branch; %B the base branch

or a function that is called with the pull request, an alist in
the shape of graphql/fragments/pull-request-summary.graphql, and
returns the text.  For a link in Markdown:

  (setq approve-dashboard-copy-line-format \"[%r#%n: %t](%u)\")"
  :type '(choice string function)
  :group 'approve)

;;; State

(defconst approve-dashboard-buffer-name "*approve-dashboard*"
  "The name of the dashboard's buffer.")

(defvar-local approve-dashboard--lists nil
  "What the lists of the dashboard hold, as an alist of (TITLE . STATE).
STATE is a plist:
:loaded   non-nil once a request for it has answered
:prs      the pull requests of the last answer, in order
:total    how many there are in all: what the search finds, or the
          rows of the recently viewed and those not asked for
:more     non-nil when GitHub has more of them than :prs, for
          `approve-dashboard-load-more' to show
:pages    how many times its :limit it shows, 1 when absent; each
          `approve-dashboard-load-more' adds one
:search   the search it sent, is:pr included, or nil
:loading  non-nil while a request for it is out
:error    the error of its last request, or nil
:serial   the number of its last request; the answers to earlier
          ones are dropped.")

(defvar approve-dashboard--serial 0
  "The number of the last request for a list of the dashboard.")

(defvar-local approve-dashboard--viewer nil
  "The viewer, a user alist, once GitHub has said who it is.")

(defvar-local approve-dashboard--refreshed nil
  "When every list of the dashboard was last loaded again, or nil.")

(defvar-local approve-dashboard--fatal nil
  "A token error, shown instead of the lists, or nil.")

(defvar-local approve-dashboard--redraw-timer nil
  "Timer of the scheduled redraw, or nil.")

(defvar-local approve-dashboard--window-width nil
  "The width of the windows the dashboard was last drawn for, or nil.
It is `approve-render-window-width' then; its rows fit it.")

(defun approve-dashboard--state (title)
  "Return the state of the list TITLE, a plist, or nil."
  (cdr (assoc title approve-dashboard--lists)))

(defun approve-dashboard--put (title &rest props)
  "Set PROPS, keys and values, in the state of the list TITLE."
  (let ((state (approve-dashboard--state title)))
    (cl-loop for (key value) on props by #'cddr
             do (setq state (plist-put state key value)))
    (setf (alist-get title approve-dashboard--lists nil nil #'equal) state)))

(defun approve-dashboard--limit (spec)
  "Return how many pull requests the list of SPEC shows at first."
  (min 100 (or (plist-get spec :limit) approve-dashboard-limit)))

(defun approve-dashboard--want (spec)
  "Return how many pull requests the list of SPEC asks for now.
Its :limit, as many times as its :pages say."
  (* (approve-dashboard--limit spec)
     (or (plist-get (approve-dashboard--state (plist-get spec :title)) :pages) 1)))

(defun approve-dashboard--filter (spec)
  "Return the search of SPEC: its :filter, or what that function returns."
  (let ((filter (plist-get spec :filter)))
    (cond ((functionp filter) (funcall filter))
          ((stringp filter) filter)
          (t (error "The list %S has neither a :filter nor :recent"
                    (plist-get spec :title))))))

(defun approve-dashboard--search-url (search)
  "Return the URL of SEARCH on GitHub, the pull requests it finds."
  (format "https://%s/search?q=%s&type=pullrequests"
          (approve-api-web-host) (url-hexify-string search)))

;;; Loading

(defun approve-dashboard--note-fatal (err)
  "Make ERR the error of the whole dashboard if it is a token error.
Every request fails the same way then; the echo area says it once."
  (when (and (eq (car-safe err) 'approve-api-unauthorized)
             (not approve-dashboard--fatal))
    (setq approve-dashboard--fatal err)
    (message "Approve: could not load the dashboard: %s"
             (car (split-string (approve-api-error-message err) "\n")))))

(defun approve-dashboard--add-new (prs more)
  "Return PRS, then those of MORE that are not among them, by id.
A search's later page finds a pull request again when it moved up
the list meanwhile."
  (let ((ids (mapcar (lambda (pr) (alist-get 'id pr)) prs)))
    (append prs (seq-remove (lambda (pr) (member (alist-get 'id pr) ids)) more))))

(defun approve-dashboard--load-search (spec answer)
  "Ask GitHub for the pull requests of SPEC's search; call ANSWER with them.
It asks for as many as the list shows now (`approve-dashboard--want'),
in pages of at most 100, GitHub's largest.  ANSWER takes the keys
and values to set in the list's state."
  (let ((search (approve-query-pull-request-search (approve-dashboard--filter spec)))
        (want (approve-dashboard--want spec))
        (prs nil))
    (approve-dashboard--put (plist-get spec :title) :search search)
    (cl-labels
        ((page (after)
           (approve-query-search
            search
            :first (min 100 (- want (length prs)))
            :after after
            :callback
            (lambda (result)
              (let-alist (alist-get 'pageInfo result)
                (setq prs (approve-dashboard--add-new prs (alist-get 'nodes result)))
                (if (and .hasNextPage .endCursor (< (length prs) want))
                    (page .endCursor)
                  (funcall answer :loaded t :prs prs
                           :total (alist-get 'issueCount result)
                           :more (and .hasNextPage t)))))
            :errorback (lambda (err) (funcall answer :error err)))))
      (page nil))))

(defun approve-dashboard--load-recent (spec answer)
  "Ask GitHub for the pull requests opened in the session, as SPEC limits.
Each is asked for by itself, all at once; ANSWER is called once
they all answered, with the rows in the order they were opened.  A
pull request GitHub no longer has, or that the token can't read, is
left out; any other error is the list's."
  (let* ((recent (approve-pr-recent))
         (prs (seq-take recent (approve-dashboard--want spec)))
         (left-out (- (length recent) (length prs)))
         (rows (make-vector (length prs) nil))
         (left (length prs))
         (failure nil)
         (settle (lambda ()
                   (when (zerop (cl-decf left))
                     (if failure
                         (funcall answer :error failure)
                       (let ((rows (delq nil (append rows nil))))
                         (funcall answer :loaded t :prs rows
                                  :total (+ (length rows) left-out)
                                  :more (> left-out 0))))))))
    (if (null prs)
        (funcall answer :loaded t :prs nil :total 0 :more nil)
      (seq-do-indexed
       (lambda (pr index)
         (approve-query-summary
          pr
          :callback (lambda (row)
                      (aset rows index row)
                      (funcall settle))
          :errorback (lambda (err)
                       (unless (eq (car-safe err) 'approve-api-not-found)
                         (setq failure (or failure err)))
                       (funcall settle))))
       prs))))

(defun approve-dashboard--load (spec)
  "Load the list of SPEC, an entry of `approve-dashboard-sections', again.
Its rows stay until the answer arrives, which redraws the buffer.
The answer to an earlier request for the list is dropped."
  (let* ((title (plist-get spec :title))
         (serial (cl-incf approve-dashboard--serial))
         (buffer (current-buffer))
         (answer (lambda (&rest props)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when (eql serial (plist-get (approve-dashboard--state title) :serial))
                         (apply #'approve-dashboard--put title :loading nil props)
                         (approve-dashboard--note-fatal (plist-get props :error))
                         (approve-dashboard--schedule-redraw)))))))
    (approve-dashboard--put title :serial serial :loading t :error nil)
    (condition-case err
        (if (plist-get spec :recent)
            (approve-dashboard--load-recent spec answer)
          (approve-dashboard--load-search spec answer))
      ;; A filter that fails, or a list without one, is that list's error.
      (error (funcall answer :error err)))))

(defun approve-dashboard--load-viewer ()
  "Ask GitHub who the viewer is, for the title line."
  (approve-query-viewer
   :callback (lambda (viewer)
               (setq approve-dashboard--viewer viewer)
               (approve-dashboard--schedule-redraw))
   :errorback (lambda (err)
                (approve-dashboard--note-fatal err)
                (approve-dashboard--schedule-redraw))))

;;; Drawing

(defclass approve-dashboard-list-section (magit-section) ()
  "A list of the dashboard; its value is the list's title.")

(defun approve-dashboard--title-line (width)
  "Return the title line: what the buffer is, who the viewer is, and when.
Its right part ends at column WIDTH."
  (approve-render-justify
   (approve-face "Approve — pull requests" 'approve-title)
   (approve-render-join
    (list (and approve-dashboard--viewer (approve-render-user approve-dashboard--viewer))
          (and approve-dashboard--refreshed
               (approve-face (format-time-string "%H:%M" approve-dashboard--refreshed)
                             'approve-dim))
          (approve-render-hints '(approve-dashboard-refresh "refresh"))))
   width))

(defun approve-dashboard--search-thing (spec state)
  "Return the thing of the search of SPEC, whose list has STATE, or nil."
  (when-let* ((search (plist-get state :search)))
    (list :kind 'search :title (plist-get spec :title) :search search
          :total (plist-get state :total) :url (approve-dashboard--search-url search))))

(defun approve-dashboard--count (state)
  "Return the count on the heading of a list with STATE.
How many pull requests it finds, or how many of them it shows and
how many it finds, \"20/23\", when it shows fewer."
  (let ((shown (length (plist-get state :prs)))
        (total (plist-get state :total)))
    (if (and total (< shown total))
        (format "%d/%d" shown total)
      total)))

(defun approve-dashboard--rows (spec)
  "Return the pull requests the list of SPEC shows, in order.
None before its first answer, or when its last request failed."
  (let ((state (approve-dashboard--state (plist-get spec :title))))
    (and (plist-get state :loaded)
         (not (plist-get state :error))
         (plist-get state :prs))))

(defun approve-dashboard--insert-list (spec layout width)
  "Insert the list of SPEC, an entry of `approve-dashboard-sections'.
Its rows are laid out by LAYOUT, from `approve-list-layout'; what
its heading has on the right ends at column WIDTH."
  (let* ((title (plist-get spec :title))
         (state (approve-dashboard--state title))
         (thing (approve-dashboard--search-thing spec state))
         (shown (and (plist-get state :loaded) (not (plist-get state :error)))))
    (magit-insert-section (approve-dashboard-list-section title (plist-get spec :hidden))
      (let ((heading (approve-sections-heading
                      title (and shown (approve-dashboard--count state))
                      (and shown (plist-get state :loading)
                           (concat (approve-icon 'loading 'approve-loading) " "
                                   (approve-face "loading…" 'approve-loading)))
                      width)))
        (magit-insert-heading (if thing (approve-thing heading thing) heading)))
      (cond
       ((plist-get state :error)
        (insert approve-list-indentation
                (approve-render-failure "the pull requests" (plist-get state :error)
                                        'approve-dashboard-refresh-section)))
       ((not (plist-get state :loaded))
        (insert approve-list-indentation (approve-render-loading)))
       (t
        (approve-list-insert (plist-get state :prs)
                             (if (plist-get spec :recent)
                                 "None viewed in this session."
                               "No pull requests.")
                             layout))))))

(defun approve-dashboard--insert ()
  "Insert the dashboard: its title line, then its lists or a token error.
The rows of every list are laid out together, so their columns line
up, in the narrowest window that shows the dashboard; what is on the
right of the title line and the headings ends where the rows do."
  (let* ((prs (seq-mapcat #'approve-dashboard--rows approve-dashboard-sections))
         (layout (approve-list-layout prs))
         (width (if prs (approve-list-layout-width layout) (approve-render-width))))
    (setq approve-dashboard--window-width (approve-render-window-width))
    (insert (approve-dashboard--title-line width) "\n\n")
    (if approve-dashboard--fatal
        (approve-render-insert-fatal "Could not use the GitHub token."
                                     (approve-api-error-message approve-dashboard--fatal)
                                     (approve-pr-token-hint)
                                     'approve-dashboard-refresh)
      (dolist (spec approve-dashboard-sections)
        (approve-dashboard--insert-list spec layout width)))))

(defun approve-dashboard--cancel-redraw ()
  "Cancel the scheduled redraw of the current buffer."
  (when (timerp approve-dashboard--redraw-timer)
    (cancel-timer approve-dashboard--redraw-timer))
  (setq approve-dashboard--redraw-timer nil))

(defun approve-dashboard-redraw ()
  "Draw the dashboard again from what its lists hold.
Point stays on the same row, and collapsed lists stay collapsed."
  (approve-dashboard--cancel-redraw)
  (approve-redraw-sections #'approve-dashboard--insert))

(defun approve-dashboard--redraw-now (buffer)
  "Redraw BUFFER, the dashboard, if it is alive."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (approve-dashboard-redraw))))

(defun approve-dashboard--schedule-redraw ()
  "Redraw the dashboard after `approve-pr-redraw-delay'.
Answers that arrive before then share that one redraw."
  (unless (timerp approve-dashboard--redraw-timer)
    (setq approve-dashboard--redraw-timer
          (run-at-time approve-pr-redraw-delay nil
                       #'approve-dashboard--redraw-now (current-buffer)))))

(defun approve-dashboard--window-resized (_window)
  "Redraw the dashboard when the windows that show it are no longer as wide.
Its rows fit the narrowest one.  It is in the dashboard's
`window-size-change-functions', which also run when a window starts
showing it."
  (unless (eql approve-dashboard--window-width (approve-render-window-width))
    (approve-dashboard--schedule-redraw)))

;;; Commands

(defun approve-dashboard--spec-at-point ()
  "Return the entry of `approve-dashboard-sections' of the list at point.
Nil when point is in none."
  (let ((section (magit-current-section)))
    (while (and section (not (eq (oref section type) 'approve-dashboard-list-section)))
      (setq section (oref section parent)))
    (and section
         (seq-find (lambda (spec) (equal (plist-get spec :title) (oref section value)))
                   approve-dashboard-sections))))

(defun approve-dashboard--check-mode ()
  "Signal a `user-error' unless the current buffer is the dashboard."
  (unless (derived-mode-p 'approve-dashboard-mode)
    (user-error "Not in the Approve dashboard")))

(defun approve-dashboard-refresh (&optional clear-caches)
  "Load every list of the dashboard again.
The lists keep their rows until the new ones arrive.  With a prefix
argument CLEAR-CACHES, also ask who the viewer is and forget cached
rendering and extended details (`approve-pr-clear-cache-functions')."
  (interactive "P")
  (approve-dashboard--check-mode)
  (when clear-caches
    (setq approve-dashboard--viewer nil)
    (run-hooks 'approve-pr-clear-cache-functions))
  (let ((titles (mapcar (lambda (spec) (plist-get spec :title)) approve-dashboard-sections)))
    (setq approve-dashboard--lists
          (seq-filter (lambda (entry) (member (car entry) titles)) approve-dashboard--lists)))
  (setq approve-dashboard--fatal nil
        approve-dashboard--refreshed (current-time))
  (unless approve-dashboard--viewer
    (approve-dashboard--load-viewer))
  (dolist (spec approve-dashboard-sections)
    (approve-dashboard--load spec))
  (approve-dashboard-redraw))

(defun approve-dashboard--list-preflight ()
  "Return the entry of the list at point, or say to move to one.
It is the preflight of `approve-dashboard-refresh-section', which
the dashboard's menu asks whether to dim it (decision D06)."
  (or (approve-dashboard--spec-at-point)
      (user-error "Put point on a list of the dashboard")))

(defun approve-dashboard-refresh-section ()
  "Load the list at point again; the others stay as they are."
  (interactive)
  (approve-dashboard--check-mode)
  (approve-dashboard--load (approve-dashboard--list-preflight))
  (approve-dashboard-redraw))

(put 'approve-dashboard-refresh-section 'approve-preflight
     #'approve-dashboard--list-preflight)

(defun approve-dashboard--more-preflight ()
  "Return the entry of the list at point, or say why it can't show more.
It is the preflight of `approve-dashboard-load-more', which the
dashboard's menu asks whether to dim it (decision D06)."
  (let* ((spec (approve-dashboard--list-preflight))
         (state (approve-dashboard--state (plist-get spec :title))))
    (cond ((or (plist-get state :loading) (not (plist-get state :loaded)))
           (user-error "The list is loading"))
          ((plist-get state :error)
           (user-error "The list could not load; load it again first"))
          ((plist-get state :more) spec)
          ((< (length (plist-get state :prs)) (or (plist-get state :total) 0))
           (user-error "GitHub gives no more of this search; open it on GitHub for the rest"))
          (t (user-error "The list shows all it finds")))))

(defun approve-dashboard-load-more ()
  "Show more of the list at point: as many more as its :limit.
The list loads again with them, keeping its rows meanwhile, and
shows as many each time it loads again, until the dashboard is
killed.  GitHub's search finds at most 1000."
  (interactive)
  (approve-dashboard--check-mode)
  (let* ((spec (approve-dashboard--more-preflight))
         (title (plist-get spec :title)))
    (approve-dashboard--put title :pages
                            (1+ (or (plist-get (approve-dashboard--state title) :pages) 1)))
    (approve-dashboard--load spec)
    (approve-dashboard-redraw)))

(put 'approve-dashboard-load-more 'approve-preflight
     #'approve-dashboard--more-preflight)

(defun approve-dashboard--list-sections ()
  "Return the sections of the dashboard's lists, in order."
  (and magit-root-section
       (seq-filter (lambda (section)
                     (eq (oref section type) 'approve-dashboard-list-section))
                   (oref magit-root-section children))))

(defun approve-dashboard-lists-folded-p ()
  "Return non-nil if every list of the dashboard is folded."
  (seq-every-p (lambda (section) (oref section hidden))
               (approve-dashboard--list-sections)))

(defun approve-dashboard-fold-lists ()
  "Fold every list of the dashboard to its heading.
Point in a list goes to its heading.  Each list stays folded when
the dashboard loads again, until it is unfolded."
  (interactive)
  (approve-dashboard--check-mode)
  (mapc #'magit-section-hide (approve-dashboard--list-sections)))

(defun approve-dashboard-unfold-lists ()
  "Unfold every list of the dashboard."
  (interactive)
  (approve-dashboard--check-mode)
  (mapc #'magit-section-show (approve-dashboard--list-sections)))

(defun approve-dashboard-toggle-lists ()
  "Fold every list of the dashboard, or unfold them all if they are folded."
  (interactive)
  (if (approve-dashboard-lists-folded-p)
      (approve-dashboard-unfold-lists)
    (approve-dashboard-fold-lists)))

;;; Copying

(defconst approve-dashboard--short-sha-length 7
  "How many characters of a sha are its short form, as GitHub shows it.")

(defun approve-dashboard--pr-preflight ()
  "Return the pull request of the row at point, or say to move to one.
It is the preflight of the commands that copy a part of it, which
the dashboard's menu asks whether to dim them (decision D06)."
  (let ((context (approve-context-at-point)))
    (or (and (eq (plist-get context :kind) 'pull-request)
             (plist-get (plist-get context :thing) :pr))
        (user-error "Put point on a pull request"))))

(defun approve-dashboard--row-or-search-preflight ()
  "Return the context of the row or search heading at point.
Say to move to one when point is on neither.  It is the preflight
of `approve-dashboard-copy-line' and `approve-dashboard-copy-url'."
  (let ((context (approve-context-at-point)))
    (if (memq (plist-get context :kind) '(pull-request search))
        context
      (user-error "Put point on a pull request, or on the heading of a search"))))

(defun approve-dashboard--short-sha (sha)
  "Return the short form of SHA, a commit's oid, or nil for nil."
  (and sha (substring sha 0 (min (length sha) approve-dashboard--short-sha-length))))

(defun approve-dashboard-line-text (pr)
  "Return the line that stands for PR, a pull request, when it is copied.
It is `approve-dashboard-copy-line-format', filled in for PR.

Example, with the default format:
  (approve-dashboard-line-text pr)
  => \"fuzzycode/approve#1234 Add retry logic (@alice) https://github.com/…\""
  (let ((spec approve-dashboard-copy-line-format))
    (if (functionp spec)
        (funcall spec pr)
      (let-alist pr
        (format-spec spec
                     `((?r . ,(or .repository.nameWithOwner ""))
                       (?n . ,(format "%s" (or .number "")))
                       (?t . ,(or .title ""))
                       (?a . ,(or .author.login "ghost"))
                       (?u . ,(or .url ""))
                       (?s . ,(or (approve-dashboard--short-sha .headRefOid) ""))
                       (?S . ,(or .headRefOid ""))
                       (?b . ,(or .headRefName ""))
                       (?B . ,(or .baseRefName ""))))))))

(defun approve-dashboard--copy-part (function)
  "Copy what FUNCTION returns for the pull request at point.
FUNCTION takes the pull request and returns a text, or nil when
GitHub didn't send it."
  (approve-nav-copy-string (funcall function (approve-dashboard--pr-preflight))))

(defun approve-dashboard-copy-line ()
  "Copy the pull request at point as a line, or the search of the heading.
The line is `approve-dashboard-copy-line-format' filled in:
fuzzycode/approve#1234 Add retry logic (@alice) https://github.com/…
by default."
  (interactive)
  (let ((context (approve-dashboard--row-or-search-preflight)))
    (approve-nav-copy-string
     (if (eq (plist-get context :kind) 'search)
         (plist-get context :value)
       (approve-dashboard-line-text (plist-get (plist-get context :thing) :pr))))))

(defun approve-dashboard-copy-url ()
  "Copy the URL of the pull request at point, or of the heading's search.
A search's URL is its page on GitHub."
  (interactive)
  (approve-nav-copy-string (plist-get (approve-dashboard--row-or-search-preflight) :url)))

(defun approve-dashboard-copy-short-sha ()
  "Copy the short sha of the head commit of the pull request at point."
  (interactive)
  (approve-dashboard--copy-part
   (lambda (pr) (approve-dashboard--short-sha (alist-get 'headRefOid pr)))))

(defun approve-dashboard-copy-sha ()
  "Copy the whole sha of the head commit of the pull request at point."
  (interactive)
  (approve-dashboard--copy-part (lambda (pr) (alist-get 'headRefOid pr))))

(defun approve-dashboard-copy-branch ()
  "Copy the name of the head branch of the pull request at point.
It is the branch's name alone, without the owner of a fork."
  (interactive)
  (approve-dashboard--copy-part (lambda (pr) (alist-get 'headRefName pr))))

(defun approve-dashboard-copy-title ()
  "Copy the title of the pull request at point."
  (interactive)
  (approve-dashboard--copy-part (lambda (pr) (alist-get 'title pr))))

(defun approve-dashboard-copy-repository ()
  "Copy the repository of the pull request at point, as owner/name."
  (interactive)
  (approve-dashboard--copy-part (lambda (pr) (let-alist pr .repository.nameWithOwner))))

(defun approve-dashboard-copy-author (&optional bare)
  "Copy the author of the pull request at point, as @login (decision D33).
With a prefix argument BARE, copy the login without @.  A deleted
account's is ghost, as GitHub shows it."
  (interactive "P")
  (approve-dashboard--copy-part
   (lambda (pr)
     (let ((login (or (let-alist pr .author.login) "ghost")))
       (if bare login (concat "@" login))))))

(dolist (command '(approve-dashboard-copy-short-sha approve-dashboard-copy-sha
                   approve-dashboard-copy-branch approve-dashboard-copy-title
                   approve-dashboard-copy-repository approve-dashboard-copy-author))
  (put command 'approve-preflight #'approve-dashboard--pr-preflight))

(dolist (command '(approve-dashboard-copy-line approve-dashboard-copy-url))
  (put command 'approve-preflight #'approve-dashboard--row-or-search-preflight))

;;; Mode

(defvar-keymap approve-dashboard-copy-map
  :doc "The keys of the dashboard that copy, under y (decision D59).
On a pull request they copy a part of it; on the heading of a
search, y and u copy the search and its URL on GitHub.  In evil's
normal state, y holds this map too (approve-evil.el), so a key
bound here works in both.  Each key has a label, (LABEL . COMMAND),
which which-key and the like show instead of the command's name.")

;; Bound outside the `defvar-keymap', so that loading the file again
;; binds them anew.
(keymap-set approve-dashboard-copy-map "y" '("Line / search" . approve-dashboard-copy-line))
(keymap-set approve-dashboard-copy-map "u" '("URL" . approve-dashboard-copy-url))
(keymap-set approve-dashboard-copy-map "s" '("Short sha" . approve-dashboard-copy-short-sha))
(keymap-set approve-dashboard-copy-map "S" '("Sha" . approve-dashboard-copy-sha))
(keymap-set approve-dashboard-copy-map "b" '("Branch" . approve-dashboard-copy-branch))
(keymap-set approve-dashboard-copy-map "d" '("Title" . approve-dashboard-copy-title))
(keymap-set approve-dashboard-copy-map "r" '("Repository" . approve-dashboard-copy-repository))
(keymap-set approve-dashboard-copy-map "a" '("Author" . approve-dashboard-copy-author))

(defun approve-dashboard-copy-prefix ()
  "Return what y is bound to in the dashboard: `approve-dashboard-copy-map'.
It is labelled copy, which which-key and the like show for y; evil's
normal state binds y to it too."
  (cons "copy" approve-dashboard-copy-map))

(defvar-keymap approve-dashboard-mode-map
  :doc "Keymap of `approve-dashboard-mode'."
  :parent magit-section-mode-map)

;; Bound here rather than in the `defvar-keymap', which leaves a map
;; that exists as it is: loading this file again then binds new keys.
(keymap-set approve-dashboard-mode-map "g" #'approve-dashboard-refresh)
(keymap-set approve-dashboard-mode-map "G" #'approve-dashboard-refresh-section)
(keymap-set approve-dashboard-mode-map "+" #'approve-dashboard-load-more)
(keymap-set approve-dashboard-mode-map "RET" #'approve-visit)
(keymap-set approve-dashboard-mode-map "<remap> <magit-section-toggle>"
            #'approve-section-toggle)
(keymap-set approve-dashboard-mode-map "T" #'approve-dashboard-toggle-lists)
(keymap-set approve-dashboard-mode-map "O" #'approve-fold-others)
(keymap-set approve-dashboard-mode-map "o" #'approve-browse)
(keymap-set approve-dashboard-mode-map "y" (approve-dashboard-copy-prefix))
(keymap-set approve-dashboard-mode-map "K" #'approve-show-details)

(define-derived-mode approve-dashboard-mode magit-section-mode "Approve-Dashboard"
  "Major mode of the dashboard of pull requests.
Its lists come from `approve-dashboard-sections';
\\[approve-dashboard-refresh] loads them again, \\[approve-dashboard-refresh-section] the one at point, and
\\[approve-dashboard-load-more] shows more of the one at point.

\\{approve-dashboard-mode-map}"
  :group 'approve
  (setq-local revert-buffer-function #'approve-dashboard--revert)
  (setq-local truncate-lines t)
  (add-function :filter-return (local 'filter-buffer-substring-function)
                #'approve-render-strip-decorations '((depth . 90)))
  (add-hook 'kill-buffer-hook #'approve-dashboard--cancel-redraw nil t)
  (add-hook 'window-size-change-functions #'approve-dashboard--window-resized nil t)
  (approve-eldoc-setup)
  ;; Evil's bindings load with the first buffer that may need them
  ;; (decision D17); evil sets this buffer's keymaps up after this.
  (when (featurep 'evil)
    (require 'approve-evil)))

(defun approve-dashboard--revert (&rest _)
  "Load every list again, as `revert-buffer-function'."
  (approve-dashboard-refresh))

;;;###autoload
(defun approve-dashboard ()
  "Show the dashboard of pull requests, every list loaded anew (flow F01).
The lists are those of `approve-dashboard-sections': searches on
GitHub, and the pull requests opened in this Emacs session.  RET on
a row opens its pull request.  The buffer is in the home directory,
as it belongs to no repository (decision D56).  Return the buffer."
  (interactive)
  (let ((buffer (get-buffer-create approve-dashboard-buffer-name)))
    (with-current-buffer buffer
      (setq default-directory (expand-file-name "~/"))
      (unless (derived-mode-p 'approve-dashboard-mode)
        (approve-dashboard-mode)))
    ;; Shown first, so that its rows fit the window from the start.
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (approve-dashboard-refresh))
    buffer))

(provide 'approve-dashboard)

;;; approve-dashboard.el ends here
