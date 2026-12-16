;;; pr-review.el --- Review Bitbucket pull requests in Magit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ovi Stoica

;; Author: Ovi Stoica <ovidiu.stoica1094@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0.0") (transient "0.7.0"))
;; Keywords: vc, tools
;; URL: https://github.com/ovistoica/emacs/tree/main/packages/pr-review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Review a Bitbucket pull request in Magit.  `pr-review-open' reads the link
;; of a pull request, fetches it into private refs of the local clone, and
;; opens a review worktree next to the clone in which every change of the
;; pull request is unstaged.  The reviewer stages hunks to mark them as
;; reviewed.  No branch and no remote-tracking ref of the clone moves.

;;; Code:

(require 'transient)
(require 'pr-review-git)
(require 'pr-review-bitbucket)
(require 'pr-review-notes)
(require 'pr-review-magit)

(defvar projectile-known-projects)

(defcustom pr-review-clone-directories nil
  "Alist from \"<workspace>/<repo>\" to the directory of its main clone.
An entry here wins over the search among Projectile's known projects."
  :type '(alist :key-type (string :tag "Workspace/repo")
                :value-type (directory :tag "Clone"))
  :group 'pr-review)

;;;; Finding the clone

(defun pr-review--fetch-time-key (clone)
  "Return the last fetch time of CLONE as a float, 0 when it never fetched."
  (if-let* ((time (pr-review-git-fetch-time clone)))
      (float-time time)
    0))

(defun pr-review-find-clone (workspace repo)
  "Return the directory of the main clone of WORKSPACE/REPO.
Use `pr-review-clone-directories' when it names the repository.  Else
look among Projectile's known projects for main clones whose
`remote.origin.url' names WORKSPACE/REPO.  When several match, ask with
`completing-read', the clone fetched most recently first.  Signal a
`user-error' when none matches."
  (let* ((projects (and (boundp 'projectile-known-projects)
                        (mapcar #'expand-file-name projectile-known-projects)))
         (candidates
          (unless (assoc (concat workspace "/" repo) pr-review-clone-directories)
            (mapcar (lambda (project) (cons project (pr-review-git-origin-url project)))
                    (seq-filter #'pr-review-git-main-clone-p projects))))
         (clones (seq-sort-by #'pr-review--fetch-time-key #'>
                              (pr-review-bitbucket-choose-clones
                               candidates workspace repo pr-review-clone-directories))))
    (pcase clones
      ('() (user-error "No local clone of %s/%s among Projectile projects" workspace repo))
      (`(,clone) (file-name-as-directory (expand-file-name clone)))
      (_ (let ((choices (mapcar #'abbreviate-file-name clones)))
           (file-name-as-directory
            (expand-file-name
             (completing-read (format "Clone of %s/%s: " workspace repo)
                              (lambda (string predicate action)
                                (if (eq action 'metadata)
                                    '(metadata (display-sort-function . identity)
                                               (cycle-sort-function . identity))
                                  (complete-with-action action choices string predicate)))
                              nil t nil nil (car choices)))))))))

;;;; Open

(defun pr-review--git-step-name (args)
  "Return the name of the git step that ran with ARGS, for an error text."
  (if (equal (car args) "fetch")
      "fetch"
    (concat "git " (car args))))

(defun pr-review--read-pull-request (workspace repo id)
  "Return the facts of pull request ID of WORKSPACE/REPO from Bitbucket.
See `pr-review-bitbucket-pull-request-facts'.  A failed request becomes
a `user-error' that names its kind."
  (condition-case err
      (pr-review-bitbucket-pull-request-facts
       (pr-review-bitbucket--api
        (format "/repositories/%s/%s/pullrequests/%s" workspace repo id)))
    (pr-review-bitbucket-error
     (user-error "%s" (pr-review-bitbucket-error-message
                       id "Bitbucket request" (plist-get (cdr err) :err))))))

;;;###autoload
(defun pr-review-open (link)
  "Open a review of the Bitbucket pull request at LINK.
Fetch the pull request into private refs of the local clone and open a
review worktree next to the clone, with every change of the pull request
unstaged, in a Magit status buffer.  No branch and no remote-tracking
ref of the clone moves."
  (interactive (list (read-string "Pull request link: ")))
  (let* ((parsed (or (pr-review-bitbucket-parse-link link)
                     (user-error "Not a Bitbucket pull request link: %s" (string-trim link))))
         (workspace (plist-get parsed :workspace))
         (repo (plist-get parsed :repo))
         (id (plist-get parsed :id)))
    (pr-review-git-check-version)
    (pr-review-magit-check-internals)
    (let* ((clone (pr-review-find-clone workspace repo))
           (facts (pr-review--read-pull-request workspace repo id))
           (full-name (concat workspace "/" repo))
           (source-repository (plist-get facts :source-repository)))
      ;; These texts end with a period, so they go through "%s".
      (when (and source-repository (not (string= source-repository full-name)))
        (user-error "%s" (format "#%s comes from the fork %s. %s"
                                 id source-repository
                                 (format "pr-review reviews only branches of %s." full-name))))
      ;; Merged and declined pull requests come with a later version.
      (unless (equal (plist-get facts :state) "OPEN")
        (user-error "%s" (format "#%s is %s. pr-review reviews only open pull requests."
                                 id (plist-get facts :state))))
      (let* ((state (list :link (string-trim link)
                          :workspace workspace :repo repo :id id :clone clone
                          :source (plist-get facts :source)
                          :destination (plist-get facts :destination)
                          :title (plist-get facts :title)
                          :author (plist-get facts :author)
                          :description (plist-get facts :description)
                          :state (plist-get facts :state)))
             (worktree
              (condition-case err
                  (pr-review-git-open state)
                (pr-review-git-error
                 (user-error "%s" (pr-review-bitbucket-error-message
                                   id (pr-review--git-step-name (plist-get (cdr err) :args))
                                   (plist-get (cdr err) :err)))))))
        (pr-review-magit-show worktree)
        (message "#%s: review opened in %s" id (abbreviate-file-name worktree))))))

;;;; Menu

;;;###autoload (autoload 'pr-review-menu "pr-review" nil t)
(transient-define-prefix pr-review-menu ()
  "Act on the review of the current review worktree.
`C-c r' opens it in the review status buffer.  Each command adds its
suffix to the Notes or the Review group."
  [["Notes"]
   ["Review"
    ("o" "Open a review" pr-review-open)]])

(provide 'pr-review)
;;; pr-review.el ends here
