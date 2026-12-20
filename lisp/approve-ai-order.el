;;; approve-ai-order.el --- The diff's files in the order an AI names them -*- lexical-binding: t; -*-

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

;; The `order' output of the AI's actions (decision D74): the diff's
;; files in the order the answer names them, an order of
;; `approve-diff-orders' (decision D58) named after the action.  The
;; files it doesn't name come after, in GitHub's order.  When the
;; answer is done, the diff goes in that order at once; = s in the
;; filter menu goes on to the next.  The order is kept for the
;; session with the head commit it was asked for; with :auto, the
;; action runs again for a new head.
;;
;;   (order :key "o" :label "Review order" :output order :auto t
;;          :prompt "The paths, one a line, in the order to review them:\n\n{diff}")
;;
;; Layer rules: an AI module, at the top (docs/architecture.org,
;; "Layers").  It keeps the order in the PR buffer's session
;; (:ai-orders) and hands it to approve-filter.el, which owns the
;; diff's order.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'approve-model)
(require 'approve-session)
(require 'approve-pr)
(require 'approve-filter)
(require 'approve-ai-buffer)

;; The session's :ai-orders is an alist of (ACTION . ORDER): ORDER is a
;; plist of :head, the head commit it was asked for, :paths, the paths
;; in the order the answer names them, and :ranks, a table of each
;; path's place.

(defun approve-ai-order (action)
  "Return the order ACTION's answer gave, kept for the session, or nil.
ACTION is an action's name.  The order is a plist: :head, the head
commit it was asked for, and :paths, in the order the answer named
them."
  (approve-session-map-get :ai-orders action))

(defun approve-ai-order--key (action)
  "Return the sort key function of the order of ACTION.
A file the answer named sorts by its place in it; the others after,
in GitHub's order.  In a pull request without the order, every file
sorts the same."
  (lambda (file)
    (let ((ranks (plist-get (approve-ai-order action) :ranks)))
      (if ranks
          (gethash (alist-get 'path file) ranks (hash-table-count ranks))
        0))))

(defun approve-ai-order--put (action label head answer)
  "Keep the order ANSWER names for ACTION, LABEL, asked for HEAD; use it.
Say so when ANSWER names no file of the pull request."
  (if-let* ((paths (approve-ai-buffer-paths answer (current-buffer))))
      (let ((ranks (make-hash-table :test #'equal :size (length paths))))
        (seq-do-indexed (lambda (path index) (puthash path index ranks)) paths)
        (approve-session-map-put :ai-orders action
                                 (list :head head :paths paths :ranks ranks))
        (approve-diff-order-register action label (approve-ai-order--key action))
        (approve-diff-order-set action))
    (message "Approve: %s named no file of the pull request" label)))

;;;###autoload
(defun approve-ai-order-output (start)
  "The `order' output: the diff's files in the order the answer names them.
START is as `approve-ai-outputs' gives it.  When the answer is done,
its order joins `approve-diff-orders', named after the action, and
the diff goes in it (decision D74)."
  (let ((buffer (current-buffer))
        (action (plist-get start :action))
        (label (plist-get start :label))
        (head (approve-pr-field 'headRefOid)))
    (list :on-done (lambda (answer)
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (approve-ai-order--put action label head answer)))))))

(provide 'approve-ai-order)

;;; approve-ai-order.el ends here
