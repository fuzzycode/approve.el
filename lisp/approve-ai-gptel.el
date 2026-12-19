;;; approve-ai-gptel.el --- An AI through gptel -*- lexical-binding: t; -*-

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

;; An adapter to the user's AI (decisions D68, D70): gptel, with the
;; model, backend and keys the user set up for it.
;;
;;   (setopt approve-ai-backend #'approve-ai-gptel)
;;
;; gptel is not one of Approve's dependencies: it loads when the
;; first request goes, and Approve works the same without it.
;;
;; Layer rules: as approve-ai-command.el, this file calls the user's
;; AI and knows nothing of pull requests; only `approve-ai' calls it.

;;; Code:

(require 'subr-x)

(declare-function gptel-request "ext:gptel-request")
(declare-function gptel-abort "ext:gptel-request")
(defvar gptel-use-tools)

;;;###autoload
(defun approve-ai-gptel (request)
  "Answer REQUEST, an AI backend's request, through gptel (decision D70).
REQUEST is a plist as `approve-ai-backend' describes it.  gptel's
model and backend answer, as the user set them; its tools are off,
as Approve asks for text.  The answer streams when gptel streams.
Return a function that stops it.  Signal an error when gptel isn't
installed."
  (unless (require 'gptel nil t)
    (error "`approve-ai-gptel' needs gptel: install it, or set `approve-ai-backend' to another"))
  ;; A buffer of the request's own: gptel stops requests by buffer.
  (let* ((buffer (generate-new-buffer " *approve-ai-gptel*"))
         (on-text (plist-get request :on-text))
         (chunks nil)
         (ended nil)
         (end (lambda (function argument)
                (unless ended
                  (setq ended t)
                  (when (buffer-live-p buffer)
                    (kill-buffer buffer))
                  (funcall function argument)))))
    (with-current-buffer buffer
      (setq default-directory (or (plist-get request :directory) default-directory))
      (condition-case err
          (let ((gptel-use-tools nil))
            (gptel-request (plist-get request :prompt)
              :system (plist-get request :system)
              :stream t
              :callback
              (lambda (response info)
                (cond
                 ((eq response 'abort))
                 ((and (stringp response) (plist-get info :stream))
                  (push response chunks)
                  (when on-text (funcall on-text response)))
                 ((stringp response)
                  (funcall end (plist-get request :on-done) (string-trim response)))
                 ((eq response t)
                  (funcall end (plist-get request :on-done)
                           (string-trim (apply #'concat (nreverse chunks)))))
                 ((null response)
                  (funcall end (plist-get request :on-error)
                           (format "gptel: %s" (or (plist-get info :status) "no answer"))))
                 ;; Reasoning, and tools, which are off, are no part
                 ;; of the answer.
                 ))))
        (error (setq ended t)
               (kill-buffer buffer)
               (signal (car err) (cdr err)))))
    (lambda ()
      (unless ended
        (setq ended t)
        (when (buffer-live-p buffer)
          (gptel-abort buffer)
          (kill-buffer buffer))))))

(provide 'approve-ai-gptel)

;;; approve-ai-gptel.el ends here
