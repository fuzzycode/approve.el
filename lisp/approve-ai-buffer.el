;;; approve-ai-buffer.el --- An AI's answer in a buffer of its own -*- lexical-binding: t; -*-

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

;; The `buffer' output of the AI's actions (decision D71): the answer
;; streamed into a read-only buffer of its own, in markdown, one for
;; each pull request, *approve-ai: OWNER/REPO#N*.  It shows beside the
;; PR buffer as the answer starts, and the PR buffer keeps the focus.
;; A new answer replaces the last.  Its header line says what was
;; asked, of which AI, and how it went.  Nothing in it reaches GitHub.
;;
;; Layer rules: an AI module, at the top (docs/architecture.org,
;; "Layers").  It draws what approve-ai-actions.el hands it; it reads
;; the store for the pull request's name alone.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'markdown-mode)
(require 'approve-faces)
(require 'approve-icons)
(require 'approve-render)
(require 'approve-model)
(require 'approve-ai)

(defcustom approve-ai-buffer-display-action
  '((display-buffer-reuse-window display-buffer-pop-up-window)
    (inhibit-same-window . t))
  "How the buffer of an AI's answer is shown, a `display-buffer' action.
It is shown as the answer starts, and the buffer the action ran from
keeps the focus."
  :type 'sexp
  :group 'approve-ai)

(defvar-local approve-ai-buffer--answer nil
  "What this buffer's answer is, a plist.
:label, what was asked; :name, the AI's name; :pull-request, as
\"OWNER/REPO#N\"; :start and :end, when it started and ended;
:status, `running', `done', `failed' or `stopped'.")

(defun approve-ai-buffer--header-line ()
  "Return the header line of an AI's answer buffer.
It says what was asked, for which pull request, of which AI, and how
it went: \"✦ Is this tested? · acme/rocket#202 · claude · 0:42\"."
  (let* ((answer approve-ai-buffer--answer)
         (start (plist-get answer :start))
         (end (plist-get answer :end))
         (took (and start end (approve-ai-elapsed start end))))
    (concat " " (approve-icon 'ai 'approve-ai) " "
            (approve-render-join
             (list (approve-face (or (plist-get answer :label) "The AI's answer") 'approve-ai)
                   (plist-get answer :pull-request)
                   (plist-get answer :name)
                   (pcase (plist-get answer :status)
                     ('running (approve-face "writing…" 'approve-dim))
                     ('done took)
                     ('failed (approve-face "failed" 'error))
                     ('stopped (approve-face (concat "stopped" (and took (concat " after " took)))
                                             'approve-dim))))))))

(define-derived-mode approve-ai-buffer-mode gfm-view-mode "Approve-AI"
  "An AI's answer about a pull request, in markdown (decision D71).
It is read-only; \\<approve-ai-buffer-mode-map>\\[kill-current-buffer] closes it.
Nothing in it reaches GitHub."
  (setq-local header-line-format '(:eval (approve-ai-buffer--header-line)))
  (visual-line-mode 1))

(defun approve-ai-buffer--name ()
  "Return the name of the answer buffer of the current buffer's pull request."
  (format "*approve-ai: %s/%s#%s*" (approve-model-meta :owner)
          (approve-model-meta :repo) (approve-model-meta :number)))

(defun approve-ai-buffer--insert (buffer text &optional face)
  "Insert TEXT at the end of BUFFER, in FACE when given.
Windows on BUFFER keep their place: the answer is read from its start."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert (if face (propertize text 'face face) text)))))))

(defun approve-ai-buffer--end (buffer status)
  "Note in BUFFER that its answer ended with STATUS, and redraw its header line."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq approve-ai-buffer--answer
            (plist-put (plist-put approve-ai-buffer--answer :status status)
                       :end (current-time)))
      (force-mode-line-update t))))

(defun approve-ai-buffer--done (buffer answer)
  "Put the whole ANSWER in BUFFER, in place of the pieces that streamed in."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless (equal (buffer-string) answer)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert answer)
          (goto-char (point-min))))))
  (approve-ai-buffer--end buffer 'done))

(defun approve-ai-buffer--fail (buffer why)
  "Say in BUFFER that its answer failed, and WHY, after what came of it."
  (when (buffer-live-p buffer)
    (approve-ai-buffer--insert
     buffer (concat (if (zerop (buffer-size buffer)) "" "\n\n") "✗ " why "\n") 'error)
    (approve-ai-buffer--end buffer 'failed)))

(defun approve-ai-buffer-output (start)
  "Show an AI's answer in a buffer of its own; the output `buffer'.
START is what `approve-ai-outputs' gives an output as the request
goes; its :label and :name start the buffer's header line.  The
buffer is that of the current buffer's pull request, emptied, and
`approve-ai-buffer-display-action' shows it.  Return the callbacks
that write the answer into it as it comes."
  (let ((buffer (get-buffer-create (approve-ai-buffer--name)))
        (pull-request (format "%s/%s#%s" (approve-model-meta :owner)
                              (approve-model-meta :repo) (approve-model-meta :number))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'approve-ai-buffer-mode)
        (approve-ai-buffer-mode))
      (let ((inhibit-read-only t))
        (erase-buffer))
      (setq approve-ai-buffer--answer
            (list :label (plist-get start :label) :name (plist-get start :name)
                  :pull-request pull-request :start (current-time) :status 'running)))
    (display-buffer buffer approve-ai-buffer-display-action)
    (list :on-text (lambda (text) (approve-ai-buffer--insert buffer text))
          :on-done (lambda (answer) (approve-ai-buffer--done buffer answer))
          :on-error (lambda (why) (approve-ai-buffer--fail buffer why))
          :on-stop (lambda (_)
                     (approve-ai-buffer--end buffer 'stopped)))))

(provide 'approve-ai-buffer)

;;; approve-ai-buffer.el ends here
