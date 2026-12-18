;;; setup-pr-review.el --- Review pull requests of a code host in Magit -*- lexical-binding: t; -*-

;;; Commentary:

;; Loads the pr-review package from `packages/pr-review/' on first use.
;; The package lives in its own directory so it can move to its own
;; repository later; nothing in that directory loads at startup.

;;; Code:

(declare-function pr-review-git-review-worktree-root "pr-review-git" (directory))
(declare-function pr-review-source-maybe-enable "pr-review" ())

(declare-function pr-review-prepare-editor-services "pr-review" ())

(defun my/pr-review-call-for-review-file (function)
  "Load pr-review and call FUNCTION when the visited file is in a review worktree.
Do nothing once pr-review is loaded: its own hook entries take over.
The check reads files only (`pr-review-git-review-worktree-root'), so
pr-review and Magit load only for a review file."
  (unless (featurep 'pr-review)
    (when buffer-file-name
      (require 'pr-review-git)
      (when (pr-review-git-review-worktree-root (file-name-directory buffer-file-name))
        (require 'pr-review)
        (funcall function)))))

(defun my/pr-review-source-maybe-enable ()
  "Load pr-review when the visited file is in a review worktree.
Then turn on its read-only source mode.  Once pr-review is loaded its own
`find-file-hook' entry takes over."
  (my/pr-review-call-for-review-file #'pr-review-source-maybe-enable))

(defun my/pr-review-prepare-editor-services ()
  "Load pr-review when this file's major mode is set up in a review worktree.
Then let it prepare LSP for the file.  `lsp' starts from major-mode hooks
and `hack-local-variables-hook', before `find-file-hook', so the first
review file of a session needs pr-review loaded this early.  Once
pr-review is loaded its own `change-major-mode-after-body-hook' entry
takes over."
  (my/pr-review-call-for-review-file #'pr-review-prepare-editor-services))

(use-package pr-review
  :ensure nil ; local package; `use-package-always-ensure' would try ELPA
  :load-path "packages/pr-review"
  :commands (pr-review-open)
  ;; Makes `C-x g' in a review worktree review-aware before the first `C-x v p'.
  :hook (magit-status-mode . pr-review-status-maybe-enable)
  :bind ("C-x v p" . pr-review-open)
  :init
  ;; Depth -50, as pr-review's own entry: before clj-refactor's
  ;; `cljr--add-ns-if-blank-clj-file' (depth 0) writes into an empty file.
  (add-hook 'find-file-hook #'my/pr-review-source-maybe-enable -50)
  ;; Before the mode hooks that start `lsp', so lsp-mode knows the root.
  (add-hook 'change-major-mode-after-body-hook #'my/pr-review-prepare-editor-services))

(provide 'setup-pr-review)
;;; setup-pr-review.el ends here
