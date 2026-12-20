;;; approve.el --- Review GitHub pull requests -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Björn Larsson

;; Author: Björn Larsson <develop@bjornlarsson.net>
;; Maintainer: Björn Larsson <develop@bjornlarsson.net>
;; URL: https://github.com/fuzzycode/approve.el
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (eldoc "1.14") (transient "0.7") (magit-section "4.0") (magit "4.0") (markdown-mode "2.5") (ghub "5.0") (dash "2.19") (nerd-icons "0.1"))
;; Keywords: tools, vc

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

;; Approve reviews GitHub pull requests from Emacs: find them, read them,
;; comment on code and submit reviews.  All durable state lives on GitHub.
;;
;; This file is the entry point: the `approve' customization group, the
;; autoloaded commands, and parsing of pull request URLs.  It sits in the
;; top layer (docs/architecture.org, "Layers") and may require any other
;; module; no other module may require it.

;;; Code:

(require 'seq)
(require 'thingatpt)

(defgroup approve nil
  "Review GitHub pull requests."
  :group 'tools
  :prefix "approve-"
  :link '(url-link :tag "Homepage" "https://github.com/fuzzycode/approve.el"))

(require 'approve-pr)
(require 'approve-input)
(require 'approve-changes)
(require 'approve-sections)
(require 'approve-timeline)
(require 'approve-diff)
(require 'approve-file)
(require 'approve-context)
(require 'approve-text)
(require 'approve-nav)
(require 'approve-filter)
(require 'approve-menus)
(require 'approve-eldoc)
(require 'approve-actions)
(require 'approve-review)
(require 'approve-commands)
(require 'approve-suggestions)
(require 'approve-manage)
(require 'approve-merge)
(require 'approve-dashboard)
(require 'approve-create)
(require 'approve-clone)
(require 'approve-feedback)

(declare-function magit-add-section-hook "magit-section")

;;; Extras for a local clone

;; The core never requires the clone modules (decision D36); they join
;; it here, on the hooks it offers.
(add-hook 'approve-visit-commit-functions #'approve-clone-show-commit)
(add-hook 'approve-pr-redraw-hook #'approve-feedback-follow-pr-buffer)
(add-hook 'approve-pr-mode-hook #'approve-feedback-setup-pr-buffer)
(add-hook 'approve-changes-hook #'approve-feedback-follow-changes)
(add-hook 'approve-pr-clear-cache-functions #'approve-clone-clear-cache)
(add-hook 'approve-pr-directory-functions #'approve-clone-pull-request-directory)
(add-hook 'approve-create-head-functions #'approve-clone-new-pull-request-head)

;;; AI, for those who plug one in

;; The core never requires the AI's modules (decisions D36, D68): with
;; no AI set, none of them loads, and nothing of them shows.  With
;; one, I opens the AI menu, in the buffer and from the dispatch,
;; C-c C-g drafts an input's text (decision D73), the answers of the
;; `section' output show after the description, actions with :auto
;; run on their own once a pull request has loaded (D74), and the
;; comments an AI proposed show in the diff, ]a and [a going from one
;; to the next (D75).
(autoload 'approve-ai-menu "approve-ai-actions" nil t)
(autoload 'approve-ai-run-action "approve-ai-actions" nil t)
(autoload 'approve-ai-run-auto "approve-ai-actions")
(autoload 'approve-ai-stop "approve-ai" nil t)
(autoload 'approve-ai-draft "approve-ai-draft" nil t)
(autoload 'approve-ai-draft-hints "approve-ai-draft")
(autoload 'approve-ai-insert-sections "approve-ai-section")
(autoload 'approve-ai-proposals-annotations "approve-ai-proposals")
(autoload 'approve-ai-proposals-note "approve-ai-proposals")
(autoload 'approve-ai-next-proposal "approve-ai-proposals" nil t)
(autoload 'approve-ai-previous-proposal "approve-ai-proposals" nil t)
(autoload 'approve-ai-accept-proposals "approve-ai-proposals" nil t)

(defun approve-with-ai (command)
  "Return COMMAND when an AI is set (`approve-ai-backend'), else nil.
A key bound to (menu-item \"\" COMMAND :filter approve-with-ai) is
there only with an AI (decision D68)."
  (and (bound-and-true-p approve-ai-backend) command))

(keymap-set approve-pr-mode-map "I" '(menu-item "" approve-ai-menu :filter approve-with-ai))
(transient-append-suffix 'approve-dispatch "X"
  '("I" "AI…" approve-ai-menu :if (lambda () (approve-with-ai t))))
(keymap-set approve-input-mode-map "C-c C-g"
            '(menu-item "" approve-ai-draft :filter approve-with-ai))

(defun approve--ai-draft-hints ()
  "Return the key hint of an AI's draft in an input, only with an AI set.
For `approve-input-hint-functions': it loads no AI module without one."
  (and (approve-with-ai t) (approve-ai-draft-hints)))

(add-hook 'approve-input-hint-functions #'approve--ai-draft-hints)

(defun approve-insert-ai-sections ()
  "Insert the sections of the AI's answers, only with an AI set.
For `approve-pr-sections-hook', after the description, where it is
by default; it loads no AI module without an AI (decision D74)."
  (when (approve-with-ai t)
    (approve-ai-insert-sections)))

(magit-add-section-hook 'approve-pr-sections-hook #'approve-insert-ai-sections
                        #'approve-insert-description-section t)

(defun approve--ai-run-auto ()
  "Run an AI action with :auto when one is due, only with an AI set.
For `approve-pr-redraw-hook' (decision D74)."
  (when (approve-with-ai t)
    (approve-ai-run-auto)))

(add-hook 'approve-pr-redraw-hook #'approve--ai-run-auto)

(keymap-set approve-pr-mode-map "] a"
            '(menu-item "" approve-ai-next-proposal :filter approve-with-ai))
(keymap-set approve-pr-mode-map "[ a"
            '(menu-item "" approve-ai-previous-proposal :filter approve-with-ai))

(defun approve--ai-proposals (path hunks)
  "Return the comments an AI proposed on PATH, only with an AI set.
For `approve-diff-annotation-functions'; HUNKS are PATH's patch.  It
loads no AI module without an AI (decision D75)."
  (and (approve-with-ai t) (approve-ai-proposals-annotations path hunks)))

(add-hook 'approve-diff-annotation-functions #'approve--ai-proposals)

(defun approve--ai-proposals-note (path)
  "Return how many comments an AI proposed on PATH, only with an AI set.
For `approve-diff-note-functions'; PATH nil counts them all."
  (and (approve-with-ai t) (approve-ai-proposals-note path)))

(add-hook 'approve-diff-note-functions #'approve--ai-proposals-note)

;;;###autoload
(defalias 'approve-add-section-hook #'magit-add-section-hook
  "Add a section inserter to an Approve section hook.
Takes the same arguments as `magit-add-section-hook'; use it to add,
remove or reorder the sections of Approve buffers.")

;;; Pull request URLs

(defun approve--default-url ()
  "Return a pull request URL at point or in the kill ring, or nil."
  (seq-find #'approve-parse-url
            (delq nil (list (thing-at-point 'url t)
                            (ignore-errors (current-kill 0 t))))))

;;;###autoload
(defun approve (url)
  "Open the GitHub pull request at URL for review (flow F01).
Interactively, the prompt offers a pull request URL at point or in
the kill ring.  An open buffer of the pull request is shown as it
is; \\[approve-pr-refresh] there loads it again.

Example: (approve \"https://github.com/magit/magit/pull/5000\")"
  (interactive
   (let ((default (approve--default-url)))
     (list (approve-input-with-submit-key
             (read-string (format-prompt "Pull request URL" default)
                          nil nil default)))))
  (approve-pr-open (or (approve-parse-url url)
                       (user-error "Not a pull request URL: %s" url))))

(provide 'approve)

;;; approve.el ends here
