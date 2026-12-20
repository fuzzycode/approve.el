;;; load.el --- Load Approve from this checkout into a running Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; To try Approve in the Emacs you work in, from this checkout:
;;
;;   M-x load-file RET ~/workspace/approve/dev/load.el RET
;;
;; Loading it again reloads every module (compiled ones when `make
;; build' ran) and redraws the open PR buffers and the dashboard, so a
;; fix shows at once; options left at their default take a changed default,
;; faces their new spec, and keymaps their new bindings, in place.
;; A module whose source is newer than its .elc loads from the source,
;; about four times slower: a warning names them, and `make build' then
;; a load again compiles them.
;; Dependencies the Emacs lacks (often ghub and treepy) come from the
;; project's Cask (`make install').  It turns on `approve-dev-offline-mode' with
;; `approve-dev-offline-fallback': the fixture PRs open without a token,
;; any other URL goes to GitHub.  Then: M-x approve RET URL RET.
;;
;; Not part of the package.

;;; Code:

(defvar approve-dev-load-order
  '(approve-log approve-graphql approve-api approve-api-paging approve-api-queue
    approve-api-url approve-model approve-session approve-queries approve-codeowners approve-metadata approve-clone approve-lines
    approve-faces approve-icons approve-html approve-render approve-pr approve-changes approve-thread
    approve-sections approve-timeline approve-diff approve-context approve-nav
    approve-eldoc approve-input approve-filter approve-mutations approve-actions approve-review approve-commands
    approve-suggestions approve-manage approve-merge approve-list approve-dashboard approve-menus approve-feedback approve approve-dev)
  "Modules in the order they are reloaded; others follow, by name.")

(let* ((root (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
       (lisp (expand-file-name "lisp" root))
       (elpa (expand-file-name (format ".cask/%s/elpa" emacs-version) root))
       ;; The modules loaded from their source, not compiled.
       (uncompiled nil))
  (add-to-list 'load-path lisp)
  ;; Dependencies this Emacs lacks come from the project's Cask.
  (dolist (dir (and (file-directory-p elpa)
                    (directory-files elpa t "\\`[^.]")))
    (let ((package (replace-regexp-in-string "-[0-9.]+\\'" "" (file-name-nondirectory dir))))
      (when (and (file-directory-p dir) (not (locate-library package)))
        (add-to-list 'load-path dir t))))
  (unless (locate-library "ghub")
    (user-error "Approve needs its dependencies: run `make install' in %s" root))
  (let* ((names (mapcar #'file-name-base (directory-files lisp nil "\\`approve.*\\.el\\'")))
         (order (append (mapcar #'symbol-name approve-dev-load-order)
                        (seq-difference names (mapcar #'symbol-name approve-dev-load-order))))
         ;; Options still at their default follow a changed default; a
         ;; reload alone keeps the old value.
         (defaults nil))
    (mapatoms (lambda (symbol)
                (when (and (string-prefix-p "approve-" (symbol-name symbol))
                           (boundp symbol)
                           (get symbol 'standard-value)
                           (ignore-errors
                             (equal (symbol-value symbol)
                                    (eval (car (get symbol 'standard-value)) t))))
                  (push symbol defaults))))
    ;; Lists the modules fill as they load start empty again, so what a
    ;; module no longer adds goes away.
    (dolist (registry '(approve-pr-header-line-functions approve-pr-lazy-loaders
                        approve-pr-load-hook approve-pr-clear-cache-functions
                        approve-visit-commit-functions approve-diff-annotation-functions
                        approve-diff-note-functions))
      (when (boundp registry)
        (set registry nil)))
    ;; `defface' leaves a face it has defined before as it was; without
    ;; its old spec, the reload gives it the new one.  Faces the user
    ;; customized keep theirs.
    (dolist (face (face-list))
      (when (and (string-prefix-p "approve-" (symbol-name face))
                 (not (get face 'saved-face))
                 (not (get face 'customized-face)))
        (put face 'face-defface-spec nil)))
    ;; `defvar-keymap' leaves a keymap it has defined before as it was.
    ;; Its bindings are made again in the same keymap, before the
    ;; modules bind more in it, so the buffers, modes and prefix keys
    ;; that hold it have the new ones.
    (dolist (name names)
      (with-temp-buffer
        (insert-file-contents (expand-file-name (concat name ".el") lisp))
        (goto-char (point-min))
        (while (re-search-forward "^(defvar-keymap \\(approve-[^ \n]+\\)" nil t)
          (let ((symbol (intern (match-string 1))))
            (goto-char (match-beginning 0))
            (let ((form (read (current-buffer))))
              (when (and (boundp symbol) (keymapp (symbol-value symbol)))
                (setcdr (symbol-value symbol)
                        (cdr (eval (nth 2 (macroexpand-1 form)) t)))))))))
    ;; A stale .elc, left by a build that did not finish, never wins over
    ;; its newer source.
    (let ((load-prefer-newer t))
      (dolist (name order)
        (when (and (member name names)
                   (or (not (equal name "approve-evil")) (featurep 'evil)))
          (let* ((source (expand-file-name (concat name ".el") lisp))
                 (compiled (concat source "c")))
            (unless (and (file-exists-p compiled)
                         (not (file-newer-than-file-p source compiled)))
              (push name uncompiled)))
          (load (expand-file-name name lisp) nil t)
          ;; Its options still at their default take the new one now,
          ;; before the modules after it add to them (approve.el puts
          ;; its sections on the sections hook).
          (dolist (symbol defaults)
            (when (equal (file-name-base (or (symbol-file symbol 'defvar) "")) name)
              (setq defaults (delq symbol defaults))
              (let ((value (eval (car (get symbol 'standard-value)) t)))
                (unless (equal (symbol-value symbol) value)
                  (funcall (or (get symbol 'custom-set) #'set-default) symbol value))))))))
    (dolist (symbol defaults)
      (let ((value (eval (car (get symbol 'standard-value)) t)))
        (unless (equal (symbol-value symbol) value)
          (funcall (or (get symbol 'custom-set) #'set-default) symbol value)))))
  (approve-icon-clear-cache)
  (approve-html-clear-cache)
  (setq approve-dev-offline-fallback t)
  (approve-dev-offline-mode 1)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond ((derived-mode-p 'approve-pr-mode) (approve-pr-redraw))
            ((derived-mode-p 'approve-dashboard-mode) (approve-dashboard-redraw)))
      ;; Evil keeps the keymaps a buffer had: give it the new ones.
      (when (and (derived-mode-p 'approve-pr-mode 'approve-dashboard-mode 'approve-file-mode)
                 (bound-and-true-p evil-local-mode)
                 (fboundp 'evil-normalize-keymaps))
        (evil-normalize-keymaps))))
  (message "Approve loaded from %s; fixture PRs replay, other URLs go to GitHub" root)
  (when uncompiled
    (display-warning
     'approve
     (format "%d module%s loaded uncompiled, about four times slower: %s.  Run `make build' in %s, then load dev/load.el again."
             (length uncompiled) (if (cdr uncompiled) "s" "")
             (mapconcat #'identity (nreverse uncompiled) ", ") root))))

;;; load.el ends here
