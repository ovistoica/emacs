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

(defun pr-review--check-not-fork (workspace repo id facts)
  "Signal a `user-error' when pull request ID of WORKSPACE/REPO is from a fork.
FACTS are its facts, see `pr-review-bitbucket-pull-request-facts'."
  (let ((full-name (concat workspace "/" repo))
        (source-repository (plist-get facts :source-repository)))
    ;; These texts end with a period, so they go through "%s".
    (when (and source-repository (not (string= source-repository full-name)))
      (user-error "%s" (format "#%s comes from the fork %s. %s"
                               id source-repository
                               (format "pr-review reviews only branches of %s." full-name))))))

;;;; Merged and declined pull requests

;; An open pull request is fetched by its branch names.  A merged or
;; declined one is fetched by the full SHAs of the two commits Bitbucket
;; kept: its source branch may be deleted (`close_source_branch') or may
;; have moved on, and Bitbucket serves any commit by its full SHA.
;;
;; Open check 4, `SUPERSEDED': the fourth state of the API, a pull request
;; closed because a newer one replaced it; kapital has none.  It is
;; closed like a declined one and its object has the same
;; `.source.commit.hash' and `.destination.commit.hash', and Bitbucket
;; serves any commit by full SHA (facts.md), so this SHA fetch would
;; serve it with no extra code.  Not tried on Bitbucket (no such pull
;; request to try); the spec refuses it anyway, in `pr-review--check-state'.

(defconst pr-review--closed-states '("MERGED" "DECLINED")
  "States of a pull request that is fetched by full SHA.")

(defun pr-review--fetch-facts (workspace repo id facts)
  "Return FACTS of pull request ID of WORKSPACE/REPO, ready for the fetch.
For a merged or declined pull request, add :fetch-source and
:fetch-destination, the full SHAs of :source-hash and :destination-hash
\(see `pr-review-bitbucket-full-sha').  Other FACTS are returned as they
are.  A failed expansion is a `user-error' that names the hash."
  (if (not (member (plist-get facts :state) pr-review--closed-states))
      facts
    (let ((expand
           (lambda (hash)
             (condition-case err
                 (pr-review-bitbucket-full-sha workspace repo hash)
               (pr-review-bitbucket-error
                (user-error "#%s: cannot expand commit %s to a full SHA: %s"
                            id hash (or (car (split-string (or (plist-get (cdr err) :err) "")
                                                           "\n" t "[ \t]+"))
                                        "no error output")))))))
      (append (list :fetch-source (funcall expand (plist-get facts :source-hash))
                    :fetch-destination (funcall expand (plist-get facts :destination-hash)))
              facts))))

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
         (facts (pr-review--read-pull-request workspace repo id)))
    (pr-review--check-not-fork workspace repo id facts)
    (pr-review--check-state id facts)
    (setq facts (pr-review--fetch-facts workspace repo id facts))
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
                (pr-review-git-open state (plist-get facts :fetch-source)
                                    (plist-get facts :fetch-destination))
              (pr-review-git-error
               (user-error "%s" (pr-review-bitbucket-error-message
                                 id (pr-review--git-step-name (plist-get (cdr err) :args))
                                 (plist-get (cdr err) :err)))))))
      (pr-review-magit-show worktree)
      (message "#%s: review opened in %s" id (abbreviate-file-name worktree))
      ;; After the message above, so that its text stays in the echo area.
      (pr-review-check-implementing-worktree worktree))))

;;;; Refresh

(defvar pr-review-after-refresh-functions nil
  "Functions called after each refresh that did not fail.
Each is called with the review worktree and the result plist of
`pr-review-git-refresh' (:report, and :up-to-date or :changed and
:removed), before the report is shown.  The check of the implementing
worktree belongs here.")

(defun pr-review--current-worktree ()
  "Return the review worktree of `default-directory'.
Signal a `user-error' when it is not in one."
  (let ((top (ignore-errors
               (pr-review-git-string default-directory "rev-parse" "--show-toplevel"))))
    (if (and top (file-exists-p (pr-review-git-state-file top)))
        top
      (user-error "Not in a review worktree"))))

(defun pr-review--unsaved-buffers (worktree)
  "Return the buffers visiting a file of WORKTREE that have unsaved changes."
  (seq-filter (lambda (buffer)
                (let ((file (buffer-file-name buffer)))
                  (and file
                       (buffer-modified-p buffer)
                       (file-in-directory-p file worktree))))
              (buffer-list)))

(defun pr-review--check-state (id facts)
  "Signal a `user-error' when pull request ID is in no state pr-review knows.
FACTS are its facts."
  (let ((state (plist-get facts :state)))
    (unless (member state '("OPEN" "MERGED" "DECLINED"))
      (user-error "%s" (format "#%s is %s. pr-review knows only open, merged and declined %s"
                               id state "pull requests.")))))

(defun pr-review--refresh-or-discard (worktree id facts)
  "Run the git steps of the refresh of WORKTREE with FACTS, for pull request ID.
On local edits, ask whether to discard them; on yes, discard and refresh,
else signal a `user-error' that names the files.  Return the result of
`pr-review-git-refresh'.  Missing refs of the review signal
`pr-review-git-refresh-failed'."
  (when-let* ((missing (pr-review-git-missing-refs worktree)))
    (signal 'pr-review-git-refresh-failed
            (list :error (format "the refs of the review are gone (%s)"
                                 (string-join missing ", ")))))
  (condition-case err
      (pr-review-git-refresh worktree facts)
    (pr-review-git-local-edits
     (let ((files (string-join (plist-get (cdr err) :files) ", ")))
       (unless (yes-or-no-p (format "#%s: local edits in %s. Discard them and refresh? "
                                    id files))
         (user-error "#%s: refresh refused: local edits in %s" id files))
       (pr-review-git-discard-local-edits worktree)
       (pr-review-git-refresh worktree facts)))))

(defun pr-review--update-buffers (worktree result)
  "Revert the unmodified buffers of the files that the refresh changed.
Kill the unmodified buffers of the files it removed.  WORKTREE is the
review worktree; RESULT the plist of `pr-review-git-refresh'."
  (let ((removed (plist-get result :removed)))
    (dolist (path (plist-get result :changed))
      (when-let* ((buffer (find-buffer-visiting (expand-file-name path worktree))))
        (unless (buffer-modified-p buffer)
          (if (member path removed)
              (kill-buffer buffer)
            (with-current-buffer buffer
              (revert-buffer t t t))))))))

;;;###autoload
(defun pr-review-refresh ()
  "Move the review of the current review worktree to the newest version.
Reviewed hunks stay staged and only new changes are unstaged; changes
that came from the destination branch after a rebase appear in neither
list.  A reviewed hunk that the agent changed stays staged, with the new
edit unstaged.  The pull request is read again from Bitbucket, and a
changed destination branch is followed.

Refuse while a buffer of the review worktree has unsaved changes.  On
local edits, offer to discard them.  When the refresh cannot keep the
reviewed hunks, offer a restart.  One message says what changed."
  (interactive)
  (let* ((worktree (pr-review--current-worktree))
         (_ (pr-review-check-interrupted worktree))
         (state (pr-review-git-read-state (pr-review-git-state-file worktree)))
         (id (plist-get state :id)))
    (when-let* ((buffers (pr-review--unsaved-buffers worktree)))
      (user-error "%s" (format "#%s: %s %s unsaved changes. Save or revert %s before a refresh."
                               id (mapconcat #'buffer-name buffers ", ")
                               (if (cdr buffers) "have" "has")
                               (if (cdr buffers) "them" "it"))))
    (pr-review-git-check-version)
    (let* ((facts (pr-review--read-pull-request (plist-get state :workspace)
                                                (plist-get state :repo) id))
           (_ (progn (pr-review--check-not-fork (plist-get state :workspace)
                                                (plist-get state :repo) id facts)
                     (pr-review--check-state id facts)))
           (facts (pr-review--fetch-facts (plist-get state :workspace)
                                          (plist-get state :repo) id facts))
           (result
            (condition-case err
                (pr-review--refresh-or-discard worktree id facts)
              (pr-review-git-error
               (user-error "%s" (pr-review-bitbucket-error-message
                                 id (pr-review--git-step-name (plist-get (cdr err) :args))
                                 (plist-get (cdr err) :err))))
              (pr-review-git-refresh-failed
               (pr-review--offer-restart worktree id facts (plist-get (cdr err) :error)))))
           (mismatch (plist-get result :mismatch)))
      (pr-review--update-buffers worktree result)
      (when mismatch
        (setq result (pr-review--offer-restart worktree id facts
                                               (pr-review--mismatch-error mismatch)))
        (pr-review--update-buffers worktree result))
      (run-hook-with-args 'pr-review-after-refresh-functions worktree result)
      (let ((default-directory (file-name-as-directory worktree)))
        (magit-refresh-all))
      (message "%s" (plist-get result :report)))))

;;;; Review notes

(defun pr-review--current-review ()
  "Return the review of `default-directory' as (:worktree DIR :git-dir DIR).
Signal a `user-error' outside a review worktree."
  (unless (pr-review-magit-review-worktree-p)
    (user-error "Not in a review worktree"))
  (list :worktree (file-name-as-directory (magit-toplevel))
        :git-dir (file-name-as-directory (magit-gitdir))))

(defun pr-review--reviewed-commit (review)
  "Return the reviewed commit of REVIEW, a plist of `pr-review--current-review'.
It is `refs/pr-review/<id>/tip'.  Return nil when it cannot be read."
  (let* ((git-dir (plist-get review :git-dir))
         (state (pr-review-git-read-state
                 (expand-file-name pr-review-git-state-file-name git-dir)))
         (result (pr-review-git-run (plist-get review :worktree) "rev-parse" "--verify"
                                    (concat (pr-review-git-ref (plist-get state :id) "tip")
                                            "^{commit}"))))
    (when (eql 0 (plist-get result :exit))
      (string-trim (plist-get result :out)))))

(defun pr-review--note-source ()
  "Return (ORIGIN . DATA) for a note on point or region in this buffer.
See `pr-review-notes-location'."
  (if (derived-mode-p 'magit-mode)
      (pr-review-magit-note-source)
    (user-error "Write a note from the review status buffer")))

(defun pr-review--note-label (note)
  "Return NOTE as `<id>  <place>  <first line of the instruction>'."
  (format "%d  %s  %s" (plist-get note :id) (pr-review-notes-place note)
          (car (split-string (plist-get note :instruction) "\n"))))

(defun pr-review--choose-note (review)
  "Return the unsent note at point in REVIEW, or ask for one.
REVIEW is a plist of `pr-review--current-review'.  The note at point is
the note section at point in the status buffer.  Signal a `user-error'
when the review has no unsent note."
  (let* ((git-dir (plist-get review :git-dir))
         (id (and (derived-mode-p 'magit-mode) (pr-review-magit-note-at-point))))
    (or (and id (pr-review-notes-get git-dir id))
        (let ((choices (mapcar (lambda (note) (cons (pr-review--note-label note) note))
                               (pr-review-notes-unsent (pr-review-notes-read git-dir)))))
          (unless choices
            (user-error "This review has no notes"))
          (cdr (assoc (completing-read "Note: " choices nil t) choices))))))

;;;###autoload
(defun pr-review-note-new ()
  "Write a review note on the hunk, the file heading or the region at point.
The note points at the hunk's new-side lines, the selected lines, or the
whole file.  A selection of only removed lines, and a deleted file, give
a note on the old side.  Type the instruction for the agent in the
compose buffer that opens."
  (interactive)
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (worktree (plist-get review :worktree))
         (git-dir (plist-get review :git-dir))
         (source (pr-review--note-source))
         (location (pr-review-notes-location (car source) (cdr source)))
         (code (pr-review-notes-code worktree location))
         (commit (pr-review--reviewed-commit review)))
    (deactivate-mark)
    (pr-review-notes-compose
     (pr-review-notes-place location) code nil
     (lambda (instruction)
       (let ((note (pr-review-notes-add
                    git-dir
                    (append (seq-take location 12)
                            (list :code code
                                  :diff (plist-get location :diff)
                                  :instruction instruction
                                  :commit commit
                                  :created (format-time-string "%FT%T%:z"))))))
         (pr-review-magit-refresh-status worktree)
         (message "Note %d on %s saved" (plist-get note :id) (pr-review-notes-place note)))))))

(defun pr-review-note-edit ()
  "Edit the instruction of the review note at point, or of a chosen note."
  (interactive)
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (note (pr-review--choose-note review))
         (id (plist-get note :id)))
    (pr-review-notes-compose
     (pr-review-notes-place note) (plist-get note :code) (plist-get note :instruction)
     (lambda (instruction)
       (let ((stored (or (pr-review-notes-get (plist-get review :git-dir) id)
                         (user-error "Note %d was deleted meanwhile" id))))
         (pr-review-notes-replace (plist-get review :git-dir)
                                  (plist-put (copy-sequence stored) :instruction instruction))
         (pr-review-magit-refresh-status (plist-get review :worktree))
         (message "Note %d edited" id))))))

(defun pr-review-note-delete ()
  "Delete the review note at point, or a chosen note, after confirmation."
  (interactive)
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (note (pr-review--choose-note review)))
    (when (y-or-n-p (format "Delete note %d on %s? "
                            (plist-get note :id) (pr-review-notes-place note)))
      (pr-review-notes-delete (plist-get review :git-dir) (plist-get note :id))
      (pr-review-magit-refresh-status (plist-get review :worktree))
      (message "Note %d deleted" (plist-get note :id)))))

(defun pr-review-note-visit ()
  "Visit the code of the review note at point, or of a chosen note.
A note on the new side visits the file of the review worktree.  A note
on the old side visits the file in `HEAD', the merge-base, read-only."
  (interactive)
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (note (pr-review--choose-note review))
         (lines (plist-get note :lines))
         (default-directory (plist-get review :worktree)))
    (if (eq (plist-get note :side) 'old)
        (magit-find-file "HEAD" (plist-get note :file))
      (find-file (expand-file-name (plist-get note :file))))
    (when lines
      (goto-char (point-min))
      (forward-line (1- (car lines))))))

;;;; Undo, interrupted refresh and restart

(defun pr-review--refuse-unsaved (worktree id action)
  "Signal a `user-error' when a buffer of WORKTREE has unsaved changes.
ID is the pull request; ACTION names what is refused, as `an undo'."
  (when-let* ((buffers (pr-review--unsaved-buffers worktree)))
    (user-error "%s" (format "#%s: %s %s unsaved changes. Save or revert %s before %s."
                             id (mapconcat #'buffer-name buffers ", ")
                             (if (cdr buffers) "have" "has")
                             (if (cdr buffers) "them" "it")
                             action))))

(defun pr-review--redraw (worktree)
  "Redraw the Magit buffers of WORKTREE."
  (let ((default-directory (file-name-as-directory worktree)))
    (magit-refresh-all)))

(defun pr-review--mismatch-error (files)
  "Return the error text of a final check of a refresh that found FILES."
  (format "the files differ from the new tip (%s), a bug; see %s"
          (string-join files ", ") pr-review-git-log-buffer))

(defun pr-review--offer-restart (worktree id facts error)
  "Offer the restart of the review in WORKTREE after its refresh failed.
ID is the pull request, FACTS its facts read again (or nil), ERROR the
text that says what failed.  On yes, restart (see `pr-review-git-restart')
and return its result; on no, signal a `user-error' with ERROR."
  (unless (yes-or-no-p (format (concat "Refresh of #%s failed: %s. Restart the review? "
                                       "All hunks become unstaged; review notes are kept. ")
                               id error))
    (user-error "Refresh of #%s failed: %s" id error))
  (condition-case err
      (pr-review-git-restart worktree facts)
    (pr-review-git-error
     (user-error "%s" (pr-review-bitbucket-error-message
                       id (pr-review--git-step-name (plist-get (cdr err) :args))
                       (plist-get (cdr err) :err))))))

(defun pr-review--complete-interrupted (worktree id)
  "Complete the interrupted refresh of WORKTREE, for pull request ID.
Steps 5 to 8 run again from the marker.  When the final check finds a
mismatch, offer the restart.  Return the result plist."
  (let ((result (pr-review-git-refresh-apply worktree)))
    (pr-review--update-buffers worktree result)
    (when-let* ((mismatch (plist-get result :mismatch)))
      (setq result (pr-review--offer-restart worktree id nil
                                             (pr-review--mismatch-error mismatch)))
      (pr-review--update-buffers worktree result))
    result))

(defun pr-review-check-interrupted (worktree &optional no-redraw)
  "Offer to complete or undo the interrupted refresh of WORKTREE, if any.
A refresh is interrupted when `pr-review.eld' still has
`:refresh-in-progress'.  Every `C-c r' command calls this first, and so
does the creation of the review status buffer.  \"Complete it\", the
default, runs steps 5 to 8 again from the recorded values; \"Undo it\"
restores the state before the refresh, as `pr-review-undo-refresh'.
Unless NO-REDRAW, the Magit buffers of WORKTREE are redrawn after.
Return non-nil when there was an interrupted refresh."
  (let* ((state (pr-review-git-read-state (pr-review-git-state-file worktree)))
         (id (plist-get state :id)))
    (when (plist-get state :refresh-in-progress)
      (let ((choice (completing-read
                     (concat (format "The last refresh of #%s was interrupted. " id)
                             (format-prompt "Complete it or undo it" "Complete it"))
                     '("Complete it" "Undo it") nil t nil nil "Complete it")))
        (pr-review--refuse-unsaved worktree id "the interrupted refresh goes on")
        (if (equal choice "Undo it")
            (progn
              (pr-review--update-buffers worktree (pr-review-git-undo-refresh worktree))
              (message "#%s: the interrupted refresh is undone" id))
          (message "%s" (plist-get (pr-review--complete-interrupted worktree id) :report)))
        (unless no-redraw
          (pr-review--redraw worktree))
        t))))

(defun pr-review--status-check-interrupted ()
  "Offer to complete or undo an interrupted refresh in a new review status buffer.
On `magit-status-mode-hook', after `pr-review-status-maybe-enable'.  An
error or a quit is shown as a message, so the buffer still opens; the
offer comes again next time."
  (when (bound-and-true-p pr-review-status-mode)
    (condition-case err
        (pr-review-check-interrupted (magit-toplevel) t)
      ((error quit) (message "%s" (error-message-string err))))))

(add-hook 'magit-status-mode-hook #'pr-review--status-check-interrupted 90)

;;;###autoload
(defun pr-review-undo-refresh ()
  "Put the review of the current review worktree back to before its last refresh.
The files, the index (the reviewed hunks), the reviewed commit, the
merge-base and the destination branch go back.  One level only.  Review
notes are not touched.  Ask first; refuse on unsaved buffers and local
edits of the review worktree."
  (interactive)
  (let* ((worktree (pr-review--current-worktree))
         (state (pr-review-git-read-state (pr-review-git-state-file worktree)))
         (id (plist-get state :id)))
    (unless (pr-review-check-interrupted worktree)
      (unless (pr-review-git-undo-point-p worktree)
        (user-error "#%s: there is no refresh to undo" id))
      (pr-review--refuse-unsaved worktree id "an undo")
      (when (yes-or-no-p (format "#%s: undo the last refresh? " id))
        (let ((result (condition-case err
                          (pr-review-git-undo-refresh worktree)
                        (pr-review-git-local-edits
                         (user-error "#%s: undo refused: local edits in %s"
                                     id (string-join (plist-get (cdr err) :files) ", "))))))
          (pr-review--update-buffers worktree result)
          (pr-review--redraw worktree)
          (message "#%s: the last refresh is undone" id))))))

;;;; Submit

(defun pr-review--review-ref (review state name)
  "Return the commit of the private ref NAME of REVIEW, or nil.
REVIEW is a plist of `pr-review--current-review', STATE its
`pr-review.eld'."
  (let ((result (pr-review-git-run (plist-get review :worktree) "rev-parse" "--verify"
                                   (concat (pr-review-git-ref (plist-get state :id) name)
                                           "^{commit}"))))
    (when (eql 0 (plist-get result :exit))
      (string-trim (plist-get result :out)))))

(defun pr-review--batch (review)
  "Return the batch of the unsent notes of REVIEW, as (:text TEXT :ids IDS).
REVIEW is a plist of `pr-review--current-review'.  TEXT is the batch
text of `pr-review-notes-batch-text'; IDS are the note ids in batch
order, for `pr-review-notes-mark-sent'.  Signal a `user-error' when
there is no unsent note."
  (let* ((git-dir (plist-get review :git-dir))
         (notes (pr-review-notes-batch-sort
                 (pr-review-notes-unsent (pr-review-notes-read git-dir)))))
    (unless notes
      (user-error "No unsent review notes"))
    (let ((state (pr-review-git-read-state
                  (expand-file-name pr-review-git-state-file-name git-dir))))
      (list :text (pr-review-notes-batch-text
                   (list :id (plist-get state :id)
                         :title (plist-get state :title)
                         :link (plist-get state :link)
                         :source (plist-get state :source)
                         :commit (pr-review--review-ref review state "tip")
                         :merge-base (pr-review--review-ref review state "base"))
                   notes)
            :ids (mapcar (lambda (note) (plist-get note :id)) notes)))))

(defun pr-review--copy-batch (review batch)
  "Put the text of BATCH in the kill ring and mark its notes as sent.
BATCH is a plist of `pr-review--batch' for REVIEW.  The notes get the
target `copied'.  Return the batch number."
  (kill-new (plist-get batch :text))
  (let ((number (pr-review-notes-mark-sent (plist-get review :git-dir)
                                           (plist-get batch :ids) 'copied "copied")))
    (pr-review-magit-refresh-status (plist-get review :worktree))
    (message "Batch %d copied as Markdown: %d %s" number (length (plist-get batch :ids))
             (if (cdr (plist-get batch :ids)) "notes" "note"))
    number))

;;;###autoload
(defun pr-review-submit ()
  "Send the unsent review notes of this review as one batch to the target chat.
The batch opens in ECA's compose buffer of the target chat, after the
chat's draft; `eca-chat-compose-send' there sends it and its notes
become sent notes, `eca-chat-compose-cancel' gives the draft back and
leaves them unsent.  The
first time, or when the target chat is closed, choose the chat from a
list of every ECA chat; `Copy as Markdown', its last entry, puts the
batch in the kill ring instead.  Without a running ECA session, or an
ECA that cannot tell when the batch went out, the batch is copied at
once.  The next batch holds only notes written or reopened after it."
  (interactive)
  (let ((review (pr-review--current-review)))
    (pr-review-check-interrupted (plist-get review :worktree))
    (let* ((batch (pr-review--batch review))
           (records (and (pr-review-magit-eca-available-p t)
                         (pr-review--chat-records review)))
           (target (plist-get (pr-review--chat-state review) :target-chat))
           (record (or (and target
                            (seq-find (lambda (record) (equal (plist-get record :id) target))
                                      records))
                       (and records (pr-review--choose-chat review records t)))))
      (if (or (null record) (eq record 'copy))
          (pr-review--copy-batch review batch)
        (pr-review--attach review record)
        (pr-review--send-to-chat review batch record)))))

;;;; Target chat

;; A chat record is a plist (:id :title :text :status :session :time
;; :owner :buffer).  :session names the ECA session, :time orders the
;; chats (larger is newer), :owner is non-nil for the chats of the
;; session that owns the clone.  `pr-review-magit-eca-chats' collects
;; them; the functions here never read ECA.

(defun pr-review-chat-match-p (record key link)
  "Return non-nil when the chat RECORD belongs to the pull request.
That is when its title contains the Jira KEY of the source branch and
its text contains the pull request LINK.  A nil KEY never matches."
  (and key link
       (string-search key (plist-get record :title))
       (string-search link (plist-get record :text))
       t))

(defun pr-review-chat-order (records target key link)
  "Return the chat RECORDS in the order of the chat list.
First the chat whose id is TARGET, then the chats that match KEY and
LINK (see `pr-review-chat-match-p'), then the other chats of the
session that owns the clone, then the rest.  The newest chat comes
first within a group."
  (let ((groups (make-vector 4 nil)))
    (dolist (record records)
      (let ((group (cond ((and target (equal (plist-get record :id) target)) 0)
                         ((pr-review-chat-match-p record key link) 1)
                         ((plist-get record :owner) 2)
                         (t 3))))
        (push record (aref groups group))))
    (seq-mapcat (lambda (group)
                  (sort (nreverse group)
                        (lambda (a b) (> (plist-get a :time) (plist-get b :time)))))
                groups)))

(defconst pr-review-chat-copy-entry "Copy as Markdown"
  "The entry of the chat list that copies the batch instead.")

(defun pr-review-chat-choices (records target key link copy)
  "Return the chat list as an alist of (TEXT . RECORD).
RECORDS are ordered by `pr-review-chat-order' with TARGET, KEY and
LINK.  TEXT reads `title · session · status'; a text that repeats gets
` · <chat id>'.  When COPY is non-nil, the last entry is
\(\"Copy as Markdown\" . copy)."
  (let (seen choices)
    (dolist (record (pr-review-chat-order records target key link))
      (let ((text (format "%s · %s · %s" (plist-get record :title)
                          (plist-get record :session) (plist-get record :status))))
        (when (member text seen)
          (setq text (format "%s · %s" text (plist-get record :id))))
        (push text seen)
        (push (cons text record) choices)))
    (nreverse (if copy (cons (cons pr-review-chat-copy-entry 'copy) choices) choices))))

(defun pr-review--chat-state (review)
  "Return `pr-review.eld' of REVIEW, a plist of `pr-review--current-review'."
  (pr-review-git-read-state
   (expand-file-name pr-review-git-state-file-name (plist-get review :git-dir))))

(defun pr-review--chat-records (review)
  "Return the records of the open ECA chats for REVIEW.
See `pr-review-magit-eca-chats'; the session that owns the review's
clone is marked."
  (pr-review-magit-eca-chats (plist-get (pr-review--chat-state review) :clone)))

(defun pr-review--choose-chat (review records copy)
  "Ask for the target chat of REVIEW among the chat RECORDS.
The list is ordered by `pr-review-chat-order', its first entry is the
default.  With COPY the last entry is `Copy as Markdown'.  Return the
chosen record, or `copy'."
  (let* ((state (pr-review--chat-state review))
         (source (plist-get state :source))
         (choices (pr-review-chat-choices records (plist-get state :target-chat)
                                          (and source (pr-review-git-jira-key source))
                                          (plist-get state :link) copy))
         (default (caar choices))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action choices string predicate))))
         (answer (completing-read
                  (format-prompt (if copy "Send the notes of #%s to" "Attach #%s to the chat")
                                 default (plist-get state :id))
                  table nil t nil nil default)))
    (cdr (assoc answer choices))))

(defun pr-review--attach (review record)
  "Make the chat of RECORD the target chat of REVIEW.
Write its id and title as :target-chat and :target-chat-title in
`pr-review.eld'."
  (let ((file (expand-file-name pr-review-git-state-file-name (plist-get review :git-dir))))
    (pr-review-git-write-state
     file (thread-first (copy-sequence (pr-review-git-read-state file))
                        (plist-put :target-chat (plist-get record :id))
                        (plist-put :target-chat-title (plist-get record :title))))))

(defun pr-review--send-to-chat (review batch record)
  "Open ECA's compose buffer of the chat of RECORD with BATCH of REVIEW.
When the compose buffer sends, exactly the notes of BATCH, by id, are
marked sent with the chat as target.  A cancel marks nothing, and edits
in the compose buffer never change the stored notes."
  (let ((git-dir (plist-get review :git-dir))
        (worktree (plist-get review :worktree))
        (ids (plist-get batch :ids)))
    (pr-review-magit-eca-compose
     (plist-get record :buffer) (plist-get batch :text)
     (lambda (id title)
       (let ((number (pr-review-notes-mark-sent git-dir ids id title)))
         (pr-review-magit-refresh-status worktree)
         (message "Batch %d sent to %s: %d %s" number title (length ids)
                  (if (cdr ids) "notes" "note")))))))

;;;###autoload
(defun pr-review-attach-chat ()
  "Attach this review to an ECA chat, which becomes its target chat.
Choose the chat from the same list as `pr-review-submit'.  Nothing is
sent; the next submit goes to that chat while it is open."
  (interactive)
  (let ((review (pr-review--current-review)))
    (pr-review-check-interrupted (plist-get review :worktree))
    (let ((records (pr-review--chat-records review)))
      (unless records
        (user-error "No ECA chat is open"))
      (let ((record (pr-review--choose-chat review records nil)))
        (pr-review--attach review record)
        (message "#%s is attached to the chat %s"
                 (plist-get (pr-review--chat-state review) :id)
                 (plist-get record :title))))))

;;;; Menu

;;;###autoload (autoload 'pr-review-menu "pr-review" nil t)
(transient-define-prefix pr-review-menu ()
  "Act on the review of the current review worktree.
`C-c r' opens it in the review status buffer.  Each command adds its
suffix to the Notes or the Review group."
  [["Notes"
    ("n" "New note" pr-review-note-new)
    ("e" "Edit note" pr-review-note-edit)
    ("k" "Delete note" pr-review-note-delete)
    ("v" "Visit note's code" pr-review-note-visit)]
   ["Review"
    ("o" "Open a review" pr-review-open)
    ("g" "Refresh" pr-review-refresh)
    ("u" "Undo the last refresh" pr-review-undo-refresh)]])

(transient-append-suffix 'pr-review-menu "g" '("s" "Submit notes" pr-review-submit))

(transient-insert-suffix 'pr-review-menu "s" '("a" "Attach to a chat" pr-review-attach-chat))

;;;; Source buffers and the implementing worktree

(defun pr-review--implementing-candidates (worktree)
  "Return the implementing worktrees of the review WORKTREE, as directories.
See `pr-review-git-implementing-worktrees'."
  (pr-review-git-implementing-worktrees
   (pr-review-git-string worktree "worktree" "list" "--porcelain")
   (plist-get (pr-review-git-read-state (pr-review-git-state-file worktree)) :source)))

(defun pr-review--implementing-worktree (worktree)
  "Return the implementing worktree of the review WORKTREE, as a directory.
When several worktrees match by Jira key, ask which.  Signal a
`user-error' when there is none."
  (let ((candidates (pr-review--implementing-candidates worktree)))
    (file-name-as-directory
     (pcase candidates
       ('() (user-error "No implementing worktree for %s"
                        (plist-get (pr-review-git-read-state
                                    (pr-review-git-state-file worktree))
                                   :source)))
       (`(,only) only)
       (_ (completing-read "Implementing worktree: "
                           (mapcar #'abbreviate-file-name candidates) nil t))))))

(defun pr-review--implementing-place (worktree)
  "Return (FILE . LINE) at point in the review WORKTREE.
In a source buffer FILE is its path in WORKTREE and LINE the line at
point; in the status buffer see `pr-review-magit-file-at-point'.  Signal
a `user-error' elsewhere."
  (cond
   ((derived-mode-p 'magit-mode)
    (or (pr-review-magit-file-at-point)
        (user-error "Put point on a file or a hunk")))
   (buffer-file-name
    (cons (file-relative-name buffer-file-name worktree) (line-number-at-pos)))
   (t (user-error "Visit a file of the review worktree, or a hunk of its status buffer"))))

(defun pr-review-visit-implementing-file ()
  "Visit the same code in the implementing worktree.
From a source buffer of the review worktree, a hunk or a file section of
the review status buffer, visit the same file in the worktree that has
the source branch checked out, at the line that matches after the
agent's commits and uncommitted edits there.  A line that was removed
there maps to the nearest line.  It only visits."
  (interactive)
  (let* ((worktree (file-name-as-directory (pr-review--current-worktree)))
         (_ (pr-review-check-interrupted worktree))
         (place (pr-review--implementing-place worktree))
         (file (car place))
         (implementing (pr-review--implementing-worktree worktree))
         (target (expand-file-name file implementing)))
    (unless (file-exists-p target)
      (user-error "%s is not in the implementing worktree %s"
                  file (abbreviate-file-name implementing)))
    (let ((line (and (cdr place)
                     (pr-review-magit-implementing-line
                      implementing file (cdr place)
                      (or (pr-review--reviewed-commit
                           (list :worktree worktree :git-dir (pr-review-git-dir worktree)))
                          (user-error "The reviewed commit of this review is missing"))))))
      (find-file target)
      (when line
        (goto-char (point-min))
        (forward-line (1- line))))))

(transient-append-suffix 'pr-review-menu "g"
  '("i" "Visit in the implementing worktree" pr-review-visit-implementing-file))

(defun pr-review-implementing-text (ahead dirty)
  "Return what to tell about the implementing worktree, or nil.
AHEAD is the number of its commits after the reviewed commit; DIRTY is
non-nil when it has uncommitted changes to tracked files."
  (let ((parts (delq nil
                     (list (and (> ahead 0)
                                (format (concat "The implementing worktree is %d %s ahead "
                                                "of Bitbucket. This review shows Bitbucket.")
                                        ahead (if (= ahead 1) "commit" "commits")))
                           (and dirty "The implementing worktree has uncommitted changes.")))))
    (and parts (string-join parts " "))))

(defun pr-review-check-implementing-worktree (worktree &rest _)
  "Tell when the implementing worktree of the review WORKTREE is ahead or dirty.
Only for an open pull request, and only when exactly one implementing
worktree matches: the check never asks.  Nothing is fetched.  The text
of `pr-review-implementing-text' goes to the echo area; it is information
only.  The rest of the arguments are ignored, so this function can be on
`pr-review-after-refresh-functions'."
  (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
    (when (equal (plist-get state :state) "OPEN")
      (pcase (pr-review--implementing-candidates worktree)
        (`(,implementing)
         (when-let* ((commit (pr-review--reviewed-commit
                              (list :worktree worktree :git-dir (pr-review-git-dir worktree))))
                     (found (pr-review-git-implementing-state implementing commit))
                     (text (pr-review-implementing-text (plist-get found :ahead)
                                                        (plist-get found :dirty))))
           (message "%s" text)))))))

(add-hook 'pr-review-after-refresh-functions #'pr-review-check-implementing-worktree)

(defun pr-review-source-self-insert (n &optional char)
  "Tell where to edit instead of inserting into a read-only review buffer.
When the buffer is writable, insert CHAR N times as `self-insert-command'
does.  Otherwise signal a `user-error' that points to `C-c r i', or to a
review note when the pull request has no implementing worktree."
  (interactive (list (prefix-numeric-value current-prefix-arg) last-command-event))
  (if (not buffer-read-only)
      (progn
        (setq this-command #'self-insert-command)
        (self-insert-command n char))
    (user-error "%s" (if (pr-review--implementing-candidates (pr-review--current-worktree))
                         "Read-only. Type C-c r i to visit the implementing worktree"
                       "Read-only: review worktree. Write a review note instead."))))

(defvar-keymap pr-review-source-mode-map
  :doc "Keys of a source buffer of a review worktree."
  "<remap> <self-insert-command>" #'pr-review-source-self-insert
  "C-c r" #'pr-review-menu)

(defun pr-review--source-read-only ()
  "Make the current buffer read-only with `read-only-mode', never `view-mode'."
  (let ((view-read-only nil))
    (read-only-mode 1)))

(define-minor-mode pr-review-source-mode
  "Source buffer of a review worktree: read-only, so the review cannot change.
Typing a character points to `C-c r i', which visits the same code in
the implementing worktree.  Other edit commands keep the plain \"Buffer
is read-only\".  A revert keeps the buffer read-only.

Editor services of review buffers go on `pr-review-source-mode-hook'.

\\{pr-review-source-mode-map}"
  :lighter " Review"
  (if pr-review-source-mode
      (progn
        (pr-review--source-read-only)
        ;; A revert that keeps the modes, as a refresh and `auto-revert-mode'
        ;; do, makes a writable file's buffer writable again.
        (add-hook 'after-revert-hook #'pr-review--source-read-only nil t))
    (remove-hook 'after-revert-hook #'pr-review--source-read-only t)
    (let ((view-read-only nil))
      (read-only-mode -1))))

;;;###autoload
(defun pr-review-source-maybe-enable ()
  "Turn on `pr-review-source-mode' when this file is in a review worktree.
This is on `find-file-hook' at depth -50, so it runs before entries at
the default depth, such as clj-refactor's `cljr--add-ns-if-blank-clj-file',
which would otherwise insert an `ns' form into an empty new `.clj' file."
  (when (and buffer-file-name
             (pr-review-git-review-worktree-root (file-name-directory buffer-file-name)))
    (pr-review-source-mode 1)))

(add-hook 'find-file-hook #'pr-review-source-maybe-enable -50)

(provide 'pr-review)
;;; pr-review.el ends here
