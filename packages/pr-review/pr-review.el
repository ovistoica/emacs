;;; pr-review.el --- Review Bitbucket pull requests in Magit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ovi Stoica

;; Author: Ovi Stoica <ovidiu.stoica1094@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0.0") (transient "0.7.0"))
;; Keywords: vc, tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Review a Bitbucket pull request in Magit.  `pr-review-open' reads the link
;; of a pull request, fetches it into private refs of the local clone, and
;; opens a review worktree next to the clone in which every change of the
;; pull request is unstaged.  The reviewer stages hunks to mark them as
;; reviewed.  No branch and no remote-tracking ref of the clone moves.

;;; Code:

(provide 'pr-review)
;;; pr-review.el ends here
