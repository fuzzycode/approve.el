;;; approve-ai-section.el --- An AI's answer in a section of the PR buffer -*- lexical-binding: t; -*-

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

;; The `section' output of the AI's actions (decision D74): the answer
;; in a section of the PR buffer, after the description, one for each
;; action, named after it.  It streams in, and is kept for the session
;; with the head commit it was asked for; after a push it says it is
;; outdated, until the action runs again.  With :auto, it runs again
;; on its own for the new head (approve-ai-actions.el):
;;
;;   (summary :key "s" :label "Summary" :output section :auto t
;;            :prompt "Sum up this pull request:\n\n{pull-request}")
;;
;; The AI's markdown shows with markdown-mode's faces, its markup
;; kept, and the paths of the pull request's files in it are buttons
;; to the diff, as in an answer's buffer.  Nothing in it reaches
;; GitHub.
;;
;; Layer rules: an AI module, at the top (docs/architecture.org,
;; "Layers").  It keeps its answers in the PR buffer's session
;; (:ai-sections) and draws them where approve.el puts
;; `approve-ai-insert-sections' on `approve-pr-sections-hook', after
;; the description.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'magit-section)
(require 'markdown-mode)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-model)
(require 'approve-session)
(require 'approve-pr)
(require 'approve-sections)
(require 'approve-ai)
(require 'approve-ai-buffer)
(require 'approve-ai-actions)

;;; The answers kept

;; The session's :ai-sections is an alist of (ACTION . ANSWER): ANSWER
;; is a plist of :label, :about, :name (the AI's), :head (the head
;; commit it was asked for), :start, :end, :status (`running', `done',
;; `failed' or `stopped'), :text, :why (what failed) and :shown (the
;; text with its faces, for the text it was made of).

(defun approve-ai-section-answer (action)
  "Return the answer of ACTION kept for the section output, or nil.
ACTION is an action's name.  The answer is a plist: :label, :name,
:head, :status, :text and others."
  (approve-session-map-get :ai-sections action))

(defun approve-ai-section--update (buffer action &rest properties)
  "Change the answer of ACTION in BUFFER by PROPERTIES, and redraw soon.
PROPERTIES are a plist set on the answer; :append adds to its text."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((answer (approve-ai-section-answer action)))
        (while properties
          (let ((key (pop properties))
                (value (pop properties)))
            (if (eq key :append)
                (setq answer (plist-put answer :text (concat (plist-get answer :text) value)))
              (setq answer (plist-put answer key value)))))
        (approve-session-put :ai-sections
                             (mapcar (lambda (entry)
                                       (if (eq (car entry) action) (cons action answer) entry))
                                     (approve-session-get :ai-sections)))
        (approve-pr-schedule-redraw buffer)))))

;;;###autoload
(defun approve-ai-section-output (start)
  "The `section' output: the answer in a section of the PR buffer (D74).
START is as `approve-ai-outputs' gives it.  The section comes after
the description, one for each action, and holds its last answer for
the session, with the head commit it was asked for.  It streams in;
the PR buffer redraws as it comes."
  (let ((buffer (current-buffer))
        (action (plist-get start :action)))
    (approve-session-map-put
     :ai-sections action
     (list :label (plist-get start :label) :about (plist-get start :about)
           :name (plist-get start :name) :head (approve-pr-field 'headRefOid)
           :start (current-time) :status 'running :text ""))
    (approve-pr-schedule-redraw buffer)
    (list :on-text (lambda (text)
                     (approve-ai-section--update buffer action :append text))
          :on-done (lambda (answer)
                     (approve-ai-section--update buffer action :text answer :status 'done
                                                 :end (current-time)))
          :on-error (lambda (why)
                      (approve-ai-section--update buffer action :status 'failed :why why
                                                  :end (current-time)))
          :on-stop (lambda (_)
                     (approve-ai-section--update buffer action :status 'stopped
                                                 :end (current-time))))))

;;; Drawing

(defun approve-ai-section-fontify (text)
  "Return TEXT, markdown, with markdown-mode's faces and its markup kept.
The faces are those of `gfm-mode', as `face' and `font-lock-face',
so they show with or without font-lock; no other property is kept."
  (with-temp-buffer
    (insert text)
    (let ((markdown-hide-markup nil))
      (delay-mode-hooks (gfm-mode))
      (font-lock-ensure))
    (let ((result (buffer-substring-no-properties (point-min) (point-max)))
          (pos (point-min)))
      (while (< pos (point-max))
        (let ((next (next-single-property-change pos 'face nil (point-max)))
              (face (get-text-property pos 'face)))
          (when face
            (add-text-properties (1- pos) (1- next) (list 'face face 'font-lock-face face)
                                 result))
          (setq pos next)))
      result)))

(defun approve-ai-section--shown (answer)
  "Return the text of ANSWER with its faces, made once for each text."
  (let ((text (plist-get answer :text))
        (shown (plist-get answer :shown)))
    (if (and shown (eq (car shown) text))
        (cdr shown)
      (let ((string (approve-ai-section-fontify (string-trim text))))
        (plist-put answer :shown (cons text string))
        string))))

(defun approve-ai-section--heading (answer)
  "Return the heading of ANSWER's section.
It names the action, what it was about, the AI, how it went and the
head commit it was asked for, outdated when that isn't the head:
\"✦ Summary · claude · 0:42 · for e5f6a7b\"."
  (let* ((start (plist-get answer :start))
         (end (plist-get answer :end))
         (took (and start end (approve-ai-elapsed start end)))
         (head (plist-get answer :head)))
    (concat (approve-icon 'ai 'approve-ai) " "
            (approve-render-join
             (list (approve-sections-title (or (plist-get answer :label) "The AI's answer"))
                   (and (plist-get answer :about)
                        (approve-face (plist-get answer :about) 'approve-path))
                   (and (plist-get answer :name) (approve-face (plist-get answer :name) 'approve-dim))
                   (pcase (plist-get answer :status)
                     ('running (approve-face "writing…" 'approve-dim))
                     ('done (and took (approve-face took 'approve-dim)))
                     ('failed (approve-face "failed" 'error))
                     ('stopped (approve-face (concat "stopped" (and took (concat " after " took)))
                                             'approve-dim)))
                   (and head
                        (concat (approve-face "for " 'approve-dim)
                                (approve-face (substring head 0 (min 7 (length head)))
                                              'approve-hash)))
                   (and head (not (equal head (approve-pr-field 'headRefOid)))
                        (approve-face "outdated" 'approve-outdated)))))))

(defun approve-ai-section--insert (action answer)
  "Insert the section of ANSWER, the last answer of ACTION."
  (magit-insert-section (approve-ai-section action)
    (magit-insert-heading (approve-ai-section--heading answer))
    (let ((start (point))
          (text (plist-get answer :text)))
      (unless (string-blank-p text)
        (insert (approve-ai-section--shown answer) "\n")
        (approve-ai-buffer-link-paths start (point) (current-buffer) t))
      (when (eq (plist-get answer :status) 'failed)
        (insert (approve-face (concat "✗ " (or (plist-get answer :why) "failed")) 'error)
                "\n"))
      (approve-sections-insert-body start))
    (insert "\n")))

;;;###autoload
(defun approve-ai-insert-sections ()
  "Insert the sections of the answers of the `section' output (D74).
One for each action, in the order of `approve-ai-actions'.  For
`approve-pr-sections-hook', after the description, where approve.el
puts it."
  (when-let* ((answers (approve-session-get :ai-sections)))
    (let* ((names (mapcar (lambda (action) (plist-get action :name))
                          (ignore-errors (approve-ai-actions-here))))
           (rank (lambda (entry) (or (seq-position names (car entry)) (length names)))))
      (dolist (entry (sort (copy-sequence answers)
                           (lambda (a b) (< (funcall rank a) (funcall rank b)))))
        (approve-ai-section--insert (car entry) (cdr entry))))))

(provide 'approve-ai-section)

;;; approve-ai-section.el ends here
