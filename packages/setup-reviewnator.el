;;; setup-reviewnator.el --- Review pull requests in a git worktree -*- lexical-binding: t; -*-

;;; Commentary:

;; Loads reviewnator from its local checkout `~/workspace/reviewnator'
;; (https://github.com/ovistoica/reviewnator) on first use.  Nothing of
;; it loads at startup.  Once the package settles, this becomes a
;; `:vc' install.

;;; Code:

(declare-function reviewnator-git-review-worktree-root "reviewnator-git" (directory))
(declare-function reviewnator-source-maybe-enable "reviewnator" ())

(declare-function reviewnator-prepare-editor-services "reviewnator" ())

(defun my/reviewnator-call-for-review-file (function)
  "Load reviewnator and call FUNCTION when visiting a file of a review worktree.
Do nothing once reviewnator is loaded: its own hook entries take over.
The check reads files only (`reviewnator-git-review-worktree-root'), so
reviewnator and Magit load only for a review file."
  (unless (featurep 'reviewnator)
    (when buffer-file-name
      (require 'reviewnator-git)
      (when (reviewnator-git-review-worktree-root (file-name-directory buffer-file-name))
        (require 'reviewnator)
        (funcall function)))))

(defun my/reviewnator-source-maybe-enable ()
  "Load reviewnator when the visited file is in a review worktree.
Then turn on its read-only source mode.  Once reviewnator is loaded its
own `find-file-hook' entry takes over."
  (my/reviewnator-call-for-review-file #'reviewnator-source-maybe-enable))

(defun my/reviewnator-prepare-editor-services ()
  "Load reviewnator when this file's major mode is set up in a review worktree.
Then let it prepare LSP for the file.  `lsp' starts from major-mode hooks
and `hack-local-variables-hook', before `find-file-hook', so the first
review file of a session needs reviewnator loaded this early.  Once
reviewnator is loaded its own `change-major-mode-after-body-hook' entry
takes over."
  (my/reviewnator-call-for-review-file #'reviewnator-prepare-editor-services))

(use-package reviewnator
  :ensure nil ; local checkout; `use-package-always-ensure' would try ELPA
  :load-path "~/workspace/reviewnator"
  :commands (reviewnator-open)
  ;; Makes `C-x g' in a review worktree review-aware before the first `C-x v p'.
  :hook (magit-status-mode . reviewnator-status-maybe-enable)
  :bind ("C-x v p" . reviewnator-open)
  :init
  ;; Depth -50, as reviewnator's own entry: before clj-refactor's
  ;; `cljr--add-ns-if-blank-clj-file' (depth 0) writes into an empty file.
  (add-hook 'find-file-hook #'my/reviewnator-source-maybe-enable -50)
  ;; Before the mode hooks that start `lsp', so lsp-mode knows the root.
  (add-hook 'change-major-mode-after-body-hook #'my/reviewnator-prepare-editor-services))

(provide 'setup-reviewnator)
;;; setup-reviewnator.el ends here
