;;; setup-pr-review.el --- Review Bitbucket pull requests in Magit -*- lexical-binding: t; -*-

;;; Commentary:

;; Loads the pr-review package from `packages/pr-review/' on first use.
;; The package lives in its own directory so it can move to its own
;; repository later; nothing in that directory loads at startup.

;;; Code:

(declare-function pr-review-git-review-worktree-root "pr-review-git" (directory))
(declare-function pr-review-source-maybe-enable "pr-review" ())

(defun my/pr-review-source-maybe-enable ()
  "Load pr-review when the visited file is in a review worktree.
Then turn on its read-only source mode.  The check reads files only, so
pr-review and Magit load only for a review file.  Once pr-review is
loaded its own `find-file-hook' entry takes over."
  (unless (featurep 'pr-review)
    (require 'pr-review-git)
    (when (and buffer-file-name
               (pr-review-git-review-worktree-root (file-name-directory buffer-file-name)))
      (require 'pr-review)
      (pr-review-source-maybe-enable))))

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
  (add-hook 'find-file-hook #'my/pr-review-source-maybe-enable -50))

(provide 'setup-pr-review)
;;; setup-pr-review.el ends here
