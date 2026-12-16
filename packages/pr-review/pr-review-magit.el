;;; pr-review-magit.el --- Magit side of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; The review status sections, the `s' wrapper, the `C-j' change for deleted
;; files, the difftastic glue, the line mapping to the implementing worktree,
;; the ECA chat listing, and the list of internals with its check.
;;
;; Every internal of Magit, `magit-difftastic' and ECA is called from this
;; file only.  For now it only opens the stock Magit status buffer; the
;; review sections come with later tickets.

;;; Code:

(require 'magit)

(defun pr-review-magit-show (worktree)
  "Show the Magit status buffer of the review worktree WORKTREE."
  (magit-status-setup-buffer (file-name-as-directory worktree)))

(provide 'pr-review-magit)
;;; pr-review-magit.el ends here
