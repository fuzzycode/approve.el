;;; approve-ai-llm.el --- An AI through the llm package -*- lexical-binding: t; -*-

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

;; An adapter to the user's AI (decisions D68, D70): the llm package,
;; with a provider of the user's.
;;
;;   (require 'llm-ollama)
;;   (setopt approve-ai-llm-provider (make-llm-ollama :chat-model "qwen3"))
;;   (setopt approve-ai-backend #'approve-ai-llm)
;;
;; llm is not one of Approve's dependencies: it loads when the first
;; request goes, and Approve works the same without it.
;;
;; Layer rules: as approve-ai-command.el, this file calls the user's
;; AI and knows nothing of pull requests; only `approve-ai' calls it.

;;; Code:

(require 'subr-x)

(declare-function llm-make-chat-prompt "ext:llm")
(declare-function llm-chat-streaming "ext:llm")
(declare-function llm-cancel-request "ext:llm")

(defcustom approve-ai-llm-provider nil
  "The llm provider `approve-ai-llm' asks, or nil for none.
It is an object of the llm package, such as one of Ollama's:

  (require \\='llm-ollama)
  (setopt approve-ai-llm-provider (make-llm-ollama :chat-model \"qwen3\"))

An ellama user can give it `ellama-provider'.  Its keys and settings
stay the provider's: Approve stores none (decision D68)."
  :type 'sexp
  :group 'approve-ai)

;;;###autoload
(defun approve-ai-llm (request)
  "Answer REQUEST, an AI backend's request, through llm (decision D70).
REQUEST is a plist as `approve-ai-backend' describes it; the
provider is `approve-ai-llm-provider', and :system its context.
The answer streams.  Return a function that stops it.  Signal an
error when llm isn't installed or no provider is set."
  (unless (require 'llm nil t)
    (error "`approve-ai-llm' needs the llm package: install it, or set `approve-ai-backend' to another"))
  (unless approve-ai-llm-provider
    (error "`approve-ai-llm' needs a provider: set `approve-ai-llm-provider'"))
  (let* ((on-text (plist-get request :on-text))
         (system (plist-get request :system))
         (sent "")
         (ended nil)
         (end (lambda (function argument)
                (unless ended
                  (setq ended t)
                  (funcall function argument))))
         (handle (llm-chat-streaming
                  approve-ai-llm-provider
                  (llm-make-chat-prompt (plist-get request :prompt)
                                        :context (and system (not (string-empty-p system))
                                                      system))
                  ;; llm gives all the text so far; :on-text, what is new.
                  (lambda (text)
                    (when (and (stringp text) (not ended))
                      (let ((new (if (string-prefix-p sent text)
                                     (substring text (length sent))
                                   text)))
                        (setq sent text)
                        (when (and on-text (not (string-empty-p new)))
                          (funcall on-text new)))))
                  (lambda (text)
                    (funcall end (plist-get request :on-done)
                             (string-trim (if (stringp text) text (format "%s" text)))))
                  (lambda (_type message)
                    (funcall end (plist-get request :on-error)
                             (format "llm: %s" message))))))
    (lambda ()
      (unless ended
        (setq ended t)
        (llm-cancel-request handle)))))

(provide 'approve-ai-llm)

;;; approve-ai-llm.el ends here
