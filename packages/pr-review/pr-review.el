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

;;;; Existing reviews

(defun pr-review-candidate-text (review)
  "Return the text that names REVIEW in the prompt of `pr-review-open'.
REVIEW is a plist with :id, :title, :repo, :notes (the number of unsent
notes) and :missing (non-nil when the worktree directory is gone), as
`pr-review-list-reviews' returns.  The text reads
`#14593 · title · kapital · 3 notes', followed by `· worktree missing'
when the worktree is gone."
  (let ((notes (or (plist-get review :notes) 0)))
    (concat (format "#%s · %s · %s · %d %s"
                    (plist-get review :id) (plist-get review :title)
                    (plist-get review :repo) notes (if (= notes 1) "note" "notes"))
            (when (plist-get review :missing) " · worktree missing"))))

(defun pr-review-main-clones ()
  "Return the main clones that may hold reviews, as directory names.
They are the directories of `pr-review-clone-directories' and the main
clones among Projectile's known projects, each once."
  (seq-uniq
   (mapcar (lambda (directory) (file-name-as-directory (expand-file-name directory)))
           (seq-filter #'pr-review-git-main-clone-p
                       (append (mapcar #'cdr pr-review-clone-directories)
                               (and (boundp 'projectile-known-projects)
                                    projectile-known-projects))))))

(defun pr-review-list-reviews ()
  "Return the existing reviews of every main clone, as a list of plists.
Each plist has :id, :title, :workspace, :repo and :link from the review's
`pr-review.eld', and :clone, :worktree, :git-dir, :missing (non-nil when
the worktree directory is gone) and :notes (the number of unsent notes).
Nothing is cached: every call reads the files."
  (mapcan
   (lambda (clone)
     (mapcar (lambda (found)
               (let ((state (plist-get found :state))
                     (git-dir (plist-get found :git-dir)))
                 (list :id (plist-get state :id)
                       :title (plist-get state :title)
                       :workspace (plist-get state :workspace)
                       :repo (plist-get state :repo)
                       :link (plist-get state :link)
                       :clone clone
                       :worktree (plist-get found :worktree)
                       :git-dir git-dir
                       :missing (plist-get found :missing)
                       :notes (pr-review-notes-unsent-count git-dir))))
             (pr-review-git-reviews clone)))
   (pr-review-main-clones)))

(defun pr-review--find-review (workspace repo id)
  "Return the existing review of pull request ID of WORKSPACE/REPO, or nil."
  (seq-find (lambda (review)
              (and (equal (plist-get review :workspace) workspace)
                   (equal (plist-get review :repo) repo)
                   (equal (plist-get review :id) id)))
            (pr-review-list-reviews)))

(defun pr-review--open-existing (review)
  "Show the status buffer of the existing REVIEW as it is.
REVIEW is a plist of `pr-review-list-reviews'.  Nothing is fetched or
refreshed.  Signal a `user-error' when its worktree directory is gone."
  (let ((id (plist-get review :id))
        (worktree (plist-get review :worktree)))
    ;; Ticket 26 offers Restore and Finish here.
    (when (plist-get review :missing)
      (user-error "#%s: the review worktree %s is missing"
                  id (abbreviate-file-name (or worktree (plist-get review :git-dir)))))
    (pr-review-magit-show worktree)
    (message "#%s: the review exists. R in its status buffer refreshes it." id)))

;;;; The prompt

(defvar pr-review-open-history nil
  "History of the `pr-review-open' prompt.")

(defconst pr-review--link-regexp
  (rx "https://bitbucket.org/"
      (+ (not (in "/?#" space))) "/" (+ (not (in "/?#" space)))
      "/pull-requests/" (+ digit)
      (? (in "/?#") (* (not (in space "\"'<>()[]{}`")))))
  "Regexp that matches a pull request link inside a text.")

(declare-function markdown-link-url "markdown-mode" ())

(defun pr-review--link-at-point ()
  "Return the pull request link at point, or nil.
Look at the URL at point, then, in Markdown buffers such as ECA chats,
at the URL of the Markdown link at point."
  (seq-find (lambda (url) (and (stringp url) (pr-review-bitbucket-parse-link url)))
            (list (thing-at-point 'url t)
                  (and (derived-mode-p 'markdown-mode)
                       (fboundp 'markdown-link-url)
                       (ignore-errors (markdown-link-url)))
                  (get-text-property (point) 'shr-url))))

(defun pr-review--link-in-kill-ring ()
  "Return the newest pull request link in the kill ring, or nil."
  (seq-some (lambda (text)
              (let ((text (substring-no-properties text)))
                (when (string-match pr-review--link-regexp text)
                  (match-string 0 text))))
            kill-ring))

(defun pr-review--read-review ()
  "Ask for an existing review or a pull request link.
Return the review plist of `pr-review-list-reviews' when one is chosen,
else the text typed.  The default is the pull request link at point, else
the newest one in the kill ring."
  (let* ((choices (mapcar (lambda (review) (cons (pr-review-candidate-text review) review))
                          (pr-review-list-reviews)))
         (texts (mapcar #'car choices))
         (default (or (pr-review--link-at-point) (pr-review--link-in-kill-ring)))
         (answer (completing-read
                  (format-prompt "Review or pull request link" default)
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action texts string predicate)))
                  nil nil nil 'pr-review-open-history default)))
    (or (cdr (assoc answer choices)) answer)))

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
  "Open a new review of the Bitbucket pull request at LINK, or return to one.
LINK is a link, or a review plist of `pr-review-list-reviews'.
Interactively, choose among the existing reviews of every clone, or type
or paste a link; the default is the link at point, else the newest link
in the kill ring.

A review that exists opens its status buffer as it is, with no fetch.
For a new one, fetch the pull request into private refs of the local
clone and open a review worktree next to the clone, with every change of
the pull request unstaged, in a Magit status buffer.  No branch and no
remote-tracking ref of the clone moves."
  (interactive (list (pr-review--read-review)))
  (if (consp link)
      (pr-review--open-existing link)
    (pr-review--open-link link)))

(defun pr-review--open-link (link)
  "Open the review of the pull request at LINK, new or existing."
  (let* ((parsed (or (pr-review-bitbucket-parse-link link)
                     (user-error "Not a Bitbucket pull request link: %s" (string-trim link))))
         (workspace (plist-get parsed :workspace))
         (repo (plist-get parsed :repo))
         (id (plist-get parsed :id)))
    (if-let* ((review (pr-review--find-review workspace repo id)))
        (pr-review--open-existing review)
      (pr-review--open-new link workspace repo id))))

(defun pr-review--open-new (link workspace repo id)
  "Open a new review of pull request ID of WORKSPACE/REPO, read from LINK."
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
      (message "#%s: review opened in %s" id (abbreviate-file-name worktree)))))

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
