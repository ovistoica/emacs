;;; setup-pr-review.el --- Review Bitbucket pull requests in Magit -*- lexical-binding: t; -*-

;;; Commentary:

;; Loads the pr-review package from `packages/pr-review/' on first use.
;; The package lives in its own directory so it can move to its own
;; repository later; nothing in that directory loads at startup.

;;; Code:

(use-package pr-review
  :ensure nil ; local package; `use-package-always-ensure' would try ELPA
  :load-path "packages/pr-review"
  :commands (pr-review-open)
  :bind ("C-x v p" . pr-review-open))

(provide 'setup-pr-review)
;;; setup-pr-review.el ends here
