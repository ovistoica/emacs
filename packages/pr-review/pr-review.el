;;; pr-review.el --- Review pull requests of a code host in Magit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ovi Stoica

;; Author: Ovi Stoica <ovidiu.stoica1094@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0.0") (transient "0.7.0"))
;; Keywords: vc, tools
;; URL: https://github.com/ovistoica/emacs/tree/main/packages/pr-review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Review a pull request of a code host in Magit.  `pr-review-open' reads the link
;; of a pull request, fetches it into private refs of the local clone, and
;; opens a review worktree next to the clone in which every change of the
;; pull request is unstaged.  The reviewer stages hunks to mark them as
;; reviewed.  No branch and no remote-tracking ref of the clone moves.

;;; Code:

(require 'transient)
(require 'pr-review-git)
(require 'pr-review-host)
;; The Bitbucket and GitHub adapters: their methods of the generics of
;; `pr-review-host'.
(require 'pr-review-bitbucket)
(require 'pr-review-github)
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

(defun pr-review-find-clone (workspace repo &optional host)
  "Return the directory of the main clone of WORKSPACE/REPO on HOST.
HOST is a code host symbol, `bitbucket' when nil.  Use
`pr-review-clone-directories' when it names the repository.  Else look
among Projectile's known projects for main clones with a remote, any
remote, whose URL names WORKSPACE/REPO.  When several match, ask with
`completing-read', the clone fetched most recently first.  Signal a
`user-error' when none matches."
  (let* ((projects (and (boundp 'projectile-known-projects)
                        (mapcar #'expand-file-name projectile-known-projects)))
         (candidates
          (unless (assoc (concat workspace "/" repo) pr-review-clone-directories)
            (mapcar (lambda (project) (cons project (pr-review-git-remotes project)))
                    (seq-filter #'pr-review-git-main-clone-p projects))))
         (clones (seq-sort-by #'pr-review--fetch-time-key #'>
                              (pr-review-host-choose-clones
                               (or host pr-review-host-default)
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
refreshed.  When its worktree directory is gone, offer to restore it
or to finish the review; see `pr-review--open-missing'."
  (if (plist-get review :missing)
      (pr-review--open-missing review)
    (pr-review-magit-show (plist-get review :worktree))
    (message "#%s: the review exists. R in its status buffer refreshes it."
             (plist-get review :id))))

;;;; The prompt

(defvar pr-review-open-history nil
  "History of the `pr-review-open' prompt.")

(declare-function markdown-link-url "markdown-mode" ())

(defun pr-review--link-at-point ()
  "Return the pull request link at point, or nil.
Look at the URL at point, then, in Markdown buffers such as ECA chats,
at the URL of the Markdown link at point.  A link is one that a host of
`pr-review-hosts' parses."
  (seq-find (lambda (url) (and (stringp url) (pr-review-host-read-link url)))
            (list (thing-at-point 'url t)
                  (and (derived-mode-p 'markdown-mode)
                       (fboundp 'markdown-link-url)
                       (ignore-errors (markdown-link-url)))
                  (get-text-property (point) 'shr-url))))

(defun pr-review--link-in-kill-ring ()
  "Return the newest pull request link in the kill ring, or nil.
See `pr-review-host-find-link'."
  (seq-some (lambda (text) (pr-review-host-find-link (substring-no-properties text)))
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

(defun pr-review--host-error (host id what text)
  "Signal the `user-error' of HOST for pull request ID when WHAT failed with TEXT.
See `pr-review-host-error-message'."
  (user-error "%s" (pr-review-host-error-message host id what text)))

(defun pr-review--read-pull-request (host workspace repo id)
  "Return the facts of pull request ID of WORKSPACE/REPO from the code HOST.
See `pr-review-host-pull-request'.  A failed request becomes a
`user-error' that names its kind."
  (condition-case err
      (pr-review-host-pull-request host workspace repo id)
    (pr-review-host-error
     (pr-review--host-error host id (concat (pr-review-host-name host) " request")
                            (plist-get (cdr err) :err)))))

;; Pull requests in a state that is not open, such as merged or closed,
;; are read and fetched too; how is the host's, in
;; `pr-review-host-fetch-refspecs'.
(defun pr-review--fetch-facts (host workspace repo id facts)
  "Return FACTS of pull request ID of WORKSPACE/REPO, ready for the fetch.
Add the :fetch-source and :fetch-destination of the code HOST, if any;
see `pr-review-host-fetch-refspecs'."
  (append (pr-review-host-fetch-refspecs host workspace repo id facts) facts))

;;;###autoload
(defun pr-review-open (link &optional flip)
  "Open a new review of the pull request at LINK, or return to one.
LINK is a link, or a review plist of `pr-review-list-reviews'.
Interactively, choose among the existing reviews of every clone, or type
or paste a link; the default is the link at point, else the newest link
in the kill ring.

A review that exists opens its status buffer as it is, with no fetch.
For a new one, fetch the pull request into private refs of the local
clone and open a review worktree next to the clone, with every change of
the pull request unstaged, in a Magit status buffer.  No branch and no
remote-tracking ref of the clone moves.

A new review is a peer review when someone else than the current user
of the code host wrote the pull request, else an agent review.  For the
current user's own pull request from a fork, ask which kind, Agent
review first.  With a prefix argument FLIP, it is the other kind, with
no question.  FLIP does nothing on a
review that exists; `pr-review-toggle-kind' changes its kind."
  (interactive (list (pr-review--read-review) current-prefix-arg))
  (if (consp link)
      (pr-review--open-existing link)
    (pr-review--open-link link flip)))

(defun pr-review--open-link (link &optional flip)
  "Open the review of the pull request at LINK, new or existing.
The host of `pr-review-hosts' that parses LINK owns it.  FLIP is the
prefix argument of `pr-review-open'."
  (let* ((parsed (or (pr-review-host-read-link link)
                     (user-error "Not a %s pull request link: %s"
                                 (mapconcat #'pr-review-host-name pr-review-hosts " or ")
                                 (string-trim link))))
         (host (plist-get parsed :host))
         (workspace (plist-get parsed :workspace))
         (repo (plist-get parsed :repo))
         (id (plist-get parsed :id)))
    (if-let* ((review (pr-review--find-review workspace repo id)))
        (pr-review--open-existing review)
      (pr-review--open-new host workspace repo id flip))))

(defun pr-review--detect-kind (host facts)
  "Return the kind of a new review of the pull request with FACTS on HOST.
It is `peer' when the :author-id of FACTS is not the current user of
HOST (see `pr-review-host-current-user'), else `agent'.  When the
current user cannot be read, or it or the author is nil or empty,
return `unknown': the caller opens an agent review and says how to
toggle it.  An id is a string (Bitbucket's uuid) or a number (GitHub's
user id)."
  (let ((user (condition-case nil
                  (pr-review-host-current-user host)
                (pr-review-host-error nil)))
        (author (plist-get facts :author-id)))
    (cond ((or (member user '(nil "")) (member author '(nil ""))) 'unknown)
          ((equal user author) 'agent)
          (t 'peer))))

(defun pr-review--read-kind (id)
  "Ask the kind of a new review of pull request ID; return `agent' or `peer'.
Agent review is the default, so that `RET' takes it."
  (if (equal (completing-read (format "Kind of review #%s: " id)
                              '("Agent review" "Peer review") nil t nil nil "Agent review")
             "Peer review")
      'peer
    'agent))

(defun pr-review--open-new (host workspace repo id &optional flip)
  "Open a new review of pull request ID of WORKSPACE/REPO on the code HOST.
The review stores HOST as :host, and the canonical link of the pull
request (see `pr-review-host-link'), whatever path, query or fragment
the link typed by the user had.  It stores the kind of
`pr-review--detect-kind' as :kind, or the other kind when FLIP is
non-nil, and the remote that names the repository as :remote (see
`pr-review-host-review-remote'); the review fetches from it.  The
current user's own pull request from a fork (:from-fork of its facts)
may be either kind: without FLIP, ask which, see `pr-review--read-kind'."
  (pr-review-git-check-version)
  (pr-review-magit-check-internals)
  (let* ((clone (pr-review-find-clone workspace repo host))
         (facts (pr-review--read-pull-request host workspace repo id)))
    (pr-review-host-check host workspace repo id facts)
    (setq facts (pr-review--fetch-facts host workspace repo id facts))
    (let* ((detected (pr-review--detect-kind host facts))
           (kind (let ((kind (if (eq detected 'unknown) 'agent detected)))
                   (cond (flip (pr-review-git-other-kind kind))
                         ((and (eq detected 'agent) (plist-get facts :from-fork))
                          (pr-review--read-kind id))
                         (t kind))))
           (hint (and (eq detected 'unknown) (not flip)))
           (state (list :link (pr-review-host-link host workspace repo id)
                        :host host :kind kind
                        :workspace workspace :repo repo :id id :clone clone
                        :remote (pr-review-host-review-remote
                                 host (pr-review-git-remotes clone) workspace repo)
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
               (pr-review--host-error host id
                                      (pr-review--git-step-name (plist-get (cdr err) :args))
                                      (plist-get (cdr err) :err))))))
      (pr-review-magit-show worktree)
      (message "#%s: review opened in %s%s" id (abbreviate-file-name worktree)
               (if hint ". Type C-c r t if this is a peer review" ""))
      ;; After the message above, so that its text stays in the echo area.
      (pr-review-check-implementing-worktree worktree))))

;;;; Refresh

(defvar pr-review-after-refresh-functions nil
  "Functions called after each refresh that did not fail.
Each is called with the review worktree and the result plist of
`pr-review-git-refresh' (:report, and :up-to-date or :changed and
:removed), before the report is shown.  A function that returns a
string adds it as a line under the report, in the same echo-area
message.  The check of the implementing worktree is here.")

(defun pr-review--current-review ()
  "Return the review of `default-directory' as (:worktree DIR :git-dir DIR).
See `pr-review-git-review-worktree'.  Signal a `user-error' outside a
review worktree."
  (or (pr-review-git-review-worktree)
      (user-error "Not in a review worktree")))

(defun pr-review--current-worktree ()
  "Return the top directory of the review worktree of `default-directory'.
It is a file name, without a final slash.  Signal a `user-error' when
`default-directory' is not in a review worktree."
  (directory-file-name (plist-get (pr-review--current-review) :worktree)))

(defun pr-review--unsaved-buffers (worktree)
  "Return the buffers visiting a file of WORKTREE that have unsaved changes."
  (seq-filter (lambda (buffer)
                (let ((file (buffer-file-name buffer)))
                  (and file
                       (buffer-modified-p buffer)
                       (file-in-directory-p file worktree))))
              (buffer-list)))

(defun pr-review--discard-local-edits-or-refuse (worktree id)
  "Ask whether to discard the local edits of WORKTREE, review of pull request ID.
On yes, discard them; on no, signal a `user-error' that names the files.
Nothing is asked when there is no local edit.  Step 0 of the refresh,
before the pull request is read again.  When refs of the review are gone,
nothing is checked here: `pr-review--refresh-or-discard' handles that."
  (unless (pr-review-git-missing-refs worktree)
    (when-let* ((edits (pr-review-git-local-edits worktree)))
      (let ((files (string-join edits ", ")))
        (unless (yes-or-no-p (format "#%s: local edits in %s. Discard them and refresh? "
                                     id files))
          (user-error "#%s: refresh refused: local edits in %s" id files))
        (pr-review-git-discard-local-edits worktree)))))

(defun pr-review--refresh-or-discard (worktree id facts)
  "Run the git steps of the refresh of WORKTREE with FACTS, for pull request ID.
Local edits are normally asked about before, by
`pr-review--discard-local-edits-or-refuse'; edits made since are asked
about here the same way.  Return the result of `pr-review-git-refresh'.
Missing refs of the review signal `pr-review-git-refresh-failed'."
  (when-let* ((missing (pr-review-git-missing-refs worktree)))
    (signal 'pr-review-git-refresh-failed
            (list :error (format "the refs of the review are gone (%s)"
                                 (string-join missing ", ")))))
  (condition-case nil
      (pr-review-git-refresh worktree facts)
    (pr-review-git-local-edits
     (pr-review--discard-local-edits-or-refuse worktree id)
     (pr-review-git-refresh worktree facts))))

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
edit unstaged.  The pull request is read again from its code host, and
a changed destination branch is followed.

Refuse while a buffer of the review worktree has unsaved changes.  On
local edits, offer to discard them.  When the refresh cannot keep the
reviewed hunks, offer a restart.  One message says what changed."
  (interactive)
  (let* ((worktree (pr-review--current-worktree))
         (_ (pr-review-check-interrupted worktree))
         (state (pr-review-git-read-state (pr-review-git-state-file worktree)))
         (host (pr-review-host-of state))
         (id (plist-get state :id)))
    (when-let* ((buffers (pr-review--unsaved-buffers worktree)))
      (user-error "%s" (format "#%s: %s %s unsaved changes. Save or revert %s before a refresh."
                               id (mapconcat #'buffer-name buffers ", ")
                               (if (cdr buffers) "have" "has")
                               (if (cdr buffers) "them" "it"))))
    (pr-review-git-check-version)
    ;; Step 0 of the spec: both guards come before the code host is asked.
    (pr-review--discard-local-edits-or-refuse worktree id)
    (let* ((facts (pr-review--read-pull-request host (plist-get state :workspace)
                                                (plist-get state :repo) id))
           (_ (pr-review-host-check host (plist-get state :workspace)
                                    (plist-get state :repo) id facts))
           (facts (pr-review--fetch-facts host (plist-get state :workspace)
                                          (plist-get state :repo) id facts))
           (result
            (condition-case err
                (pr-review--refresh-or-discard worktree id facts)
              (pr-review-git-error
               (pr-review--host-error host id
                                      (pr-review--git-step-name (plist-get (cdr err) :args))
                                      (plist-get (cdr err) :err)))
              (pr-review-git-refresh-failed
               (pr-review--offer-restart worktree id facts (plist-get (cdr err) :error)))))
           (mismatch (plist-get result :mismatch)))
      (pr-review--update-buffers worktree result)
      (when mismatch
        (setq result (pr-review--offer-restart worktree id facts
                                               (pr-review--mismatch-error mismatch)))
        (pr-review--update-buffers worktree result))
      (let ((lines nil))
        (run-hook-wrapped 'pr-review-after-refresh-functions
                          (lambda (function)
                            (let ((line (funcall function worktree result)))
                              (when (stringp line) (push line lines)))
                            nil))
        (let ((default-directory (file-name-as-directory worktree)))
          (magit-refresh-all))
        ;; One message, so the lines of the hook do not hide the report.
        (message "%s" (string-join (cons (plist-get result :report) (nreverse lines))
                                   "\n"))))))

;;;; Review notes

(defun pr-review--reviewed-commit (review)
  "Return the reviewed commit of REVIEW, a plist of `pr-review--current-review'.
It is `refs/pr-review/<id>/tip'.  Return nil when it cannot be read."
  (pr-review--review-ref review
                         (pr-review-git-read-state
                          (pr-review-git-state-file-in (plist-get review :git-dir)))
                         "tip"))

(defun pr-review--note-source ()
  "Return (ORIGIN . DATA) for a note on point or region in this buffer.
See `pr-review-notes-location'."
  (if (derived-mode-p 'magit-mode)
      (pr-review-magit-note-source)
    (pr-review--source-note-source (plist-get (pr-review--current-review) :worktree))))

(defun pr-review--note-label (note)
  "Return NOTE as `<id>  <place>  <first line of the instruction>'."
  (format "%d  %s  %s" (plist-get note :id) (pr-review-notes-place note)
          (car (split-string (plist-get note :instruction) "\n"))))

(defun pr-review--choose-note (review)
  "Return the note at point in REVIEW, or ask for one among the unsent notes.
REVIEW is a plist of `pr-review--current-review'.  The note at point is
the note section at point in the status buffer, sent or not, or the
unsent note shown under the code at point in a source file (see
`pr-review--source-note-at-point').  Signal a `user-error' when nothing
is at point and the review has no unsent note."
  (let* ((git-dir (plist-get review :git-dir))
         (id (if (derived-mode-p 'magit-mode)
                 (pr-review-magit-note-at-point)
               (pr-review--source-note-at-point git-dir))))
    (or (and id (pr-review-notes-get git-dir id))
        (let ((choices (mapcar (lambda (note) (cons (pr-review--note-label note) note))
                               (pr-review-notes-unsent (pr-review-notes-read git-dir)))))
          (unless choices
            (user-error "This review has no notes"))
          (cdr (assoc (completing-read "Note: " choices nil t) choices))))))

(defun pr-review--note-shown-text (note)
  "Return what the compose buffer of NOTE shows under its place, or nil.
It is the code of a note on lines, or the quote of a Description note.
NOTE may be a location of `pr-review-notes-location' with its :code."
  (or (plist-get note :code) (pr-review-notes-quote note)))

;;;###autoload
(defun pr-review-note-new (&optional general)
  "Write a review note on the hunk, the file heading or the region at point.
The note points at the hunk's new-side lines, the selected lines, or the
whole file.  In a source file of the review worktree it points at the
lines of the region, or at the current line.  A selection of only
removed lines, and a deleted file, give a note on the old side.

In the review status buffer, on the description it is a Description
note, which quotes the selected Markdown, or the lines around point;
anywhere else without a file or a hunk it is a General note, about the
pull request as a whole.  With GENERAL (\\[universal-argument]), it is a General
note anywhere, and an active region stays as it is.

Type the instruction for the agent in the compose buffer that opens."
  (interactive "P")
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (worktree (plist-get review :worktree))
         (git-dir (plist-get review :git-dir))
         (source (if general (list 'general) (pr-review--note-source)))
         (location (pr-review-notes-location (car source) (cdr source)))
         (code (pr-review-notes-code worktree location))
         (commit (pr-review--reviewed-commit review)))
    (unless general
      (deactivate-mark))
    (pr-review-notes-compose
     (pr-review-notes-place location)
     (pr-review--note-shown-text (append (list :code code) location))
     nil
     (lambda (instruction)
       (let ((note (pr-review-notes-add
                    git-dir
                    (append (pr-review-git-plist-remove location :diff)
                            (list :code code
                                  :diff (plist-get location :diff)
                                  :instruction instruction
                                  :commit commit
                                  :created (format-time-string "%FT%T%:z"))))))
         (pr-review-magit-refresh-status worktree)
         (message "Note %d on %s saved" (plist-get note :id) (pr-review-notes-place note)))))))

(defun pr-review-note-new-general ()
  "Write a General note: a review note about the pull request as a whole.
It has no place, such as a note on the title.  It works from the
review status buffer and from a source file of the review worktree."
  (interactive)
  (pr-review-note-new t))

(defun pr-review--location-at-point ()
  "Return the place on a file at point for a note, or nil.
It is the location of `pr-review-notes-location' for a hunk, a region,
a file heading or a source line at point.  Nil where a note would be a
General or Description note, or cannot be written."
  (when-let* ((location (condition-case nil
                            (let ((source (pr-review--note-source)))
                              (pr-review-notes-location (car source) (cdr source)))
                          (user-error nil))))
    (and (pr-review-notes-on-file-p location) location)))

(defun pr-review--refuse-posted (note)
  "Signal a `user-error' when NOTE was posted to a code host.
A posted comment is edited on the code host; reopening it would post it
twice."
  (when (pr-review-notes-posted-p note)
    (user-error "Posted to %s: edit it there"
                (pr-review-host-name (plist-get (plist-get note :sent) :target)))))

(defun pr-review-note-edit ()
  "Edit the instruction of the review note at point, or of a chosen note.
Saving the edit of a sent note reopens it: the next batch holds it
again, carried to the reviewed commit.  Cancelling leaves it sent.  A
note posted to the code host is refused: edit it there.

For an Outdated note, chosen with point on a hunk, a file heading or a
source line, offer to place it again there, as a new note would be
placed.  Saving then clears its outdated state; without that, it stays
outdated."
  (interactive)
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (note (pr-review--choose-note review))
         (_ (pr-review--refuse-posted note))
         (id (plist-get note :id))
         (location (and (plist-get note :outdated)
                        (pr-review--location-at-point)))
         (placed (and location
                      (y-or-n-p "Place note again at point? ")
                      (pr-review-notes-placed-again
                       note location
                       (pr-review-notes-code (plist-get review :worktree) location)
                       (pr-review--reviewed-commit review)))))
    (when placed
      (deactivate-mark))
    (pr-review-notes-compose
     (pr-review-notes-place (or placed note)) (pr-review--note-shown-text (or placed note))
     (plist-get note :instruction)
     (lambda (instruction)
       (let ((stored (or (pr-review-notes-get (plist-get review :git-dir) id)
                         (user-error "Note %d was deleted meanwhile" id))))
         (pr-review-notes-replace (plist-get review :git-dir)
                                  (let ((edited (pr-review-notes-reopened
                                                 (plist-put (if placed
                                                                (pr-review-notes-placed-again
                                                                 stored placed
                                                                 (plist-get placed :code)
                                                                 (plist-get placed :commit))
                                                              (copy-sequence stored))
                                                            :instruction instruction))))
                                    (if (plist-get stored :sent)
                                        (pr-review-notes-carry-reopened
                                         (plist-get review :git-dir) edited)
                                      edited)))
         (pr-review-magit-refresh-status (plist-get review :worktree))
         (message (if (plist-get stored :sent) "Note %d edited and reopened" "Note %d edited")
                  id))))))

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
  "Visit the place of the review note at point, or of a chosen note.
A note on the new side visits the file of the review worktree.  A note
on the old side visits the file in `HEAD', the merge-base, read-only.
A General note visits the header of the review status buffer, a
Description note its quote in the description there.  A note posted to
the code host opens its comment with `browse-url'."
  (interactive)
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (note (pr-review--choose-note review))
         (lines (plist-get note :lines))
         (worktree (plist-get review :worktree))
         (default-directory worktree)
         (link (plist-get (plist-get note :sent) :comment-link)))
    (pcase (pr-review-notes-kind note)
      ((guard link) (browse-url link))
      ('general (pr-review-magit-visit-header worktree))
      ('description (pr-review-magit-visit-description worktree (plist-get note :quote)))
      (_
       (if (eq (plist-get note :side) 'old)
           (magit-find-file "HEAD" (plist-get note :file))
         (find-file (expand-file-name (plist-get note :file))))
       (when lines
         (goto-char (point-min))
         (forward-line (1- (car lines))))))))

;;;; Reopening sent notes

(defun pr-review--choose-sent-note (review)
  "Return the sent note at point in REVIEW, or ask for one among the sent notes.
REVIEW is a plist of `pr-review--current-review'.  Signal a `user-error'
when the note at point is not sent, or when no note was sent."
  (let* ((git-dir (plist-get review :git-dir))
         (id (and (derived-mode-p 'magit-mode) (pr-review-magit-note-at-point)))
         (note (and id (pr-review-notes-get git-dir id))))
    (cond
     ((and note (plist-get note :sent)) note)
     (note (user-error "Note %d is not sent" id))
     (t (let ((choices (mapcan (lambda (batch)
                                 (mapcar (lambda (note)
                                           (cons (pr-review--note-label note) note))
                                         (plist-get batch :notes)))
                               (pr-review-notes-sent-batches
                                (pr-review-notes-read git-dir)))))
          (unless choices
            (user-error "This review has no sent notes"))
          (cdr (assoc (completing-read "Reopen note: " choices nil t) choices)))))))

(defun pr-review-note-reopen ()
  "Reopen the sent review note at point, or a chosen sent note, unedited.
The note loses its sent mark, so the next batch holds it again, and is
carried to the reviewed commit, so it may become outdated.  A note
posted to the code host is refused: edit it there."
  (interactive)
  (let* ((review (pr-review--current-review))
         (_ (pr-review-check-interrupted (plist-get review :worktree)))
         (note (pr-review--choose-sent-note review))
         (_ (pr-review--refuse-posted note))
         (id (plist-get note :id)))
    (pr-review-notes-reopen (plist-get review :git-dir) id)
    (pr-review-magit-refresh-status (plist-get review :worktree))
    (message "Note %d reopened" id)))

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
     (pr-review--host-error (pr-review-host-of (pr-review-git-read-state
                                                (pr-review-git-state-file worktree)))
                            id (pr-review--git-step-name (plist-get (cdr err) :args))
                            (plist-get (cdr err) :err)))))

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
On `pr-review-status-mode-hook', so it runs when
`pr-review-status-maybe-enable' turns the mode on, before the first
redraw.  An error or a quit is shown as a message, so the buffer still
opens; the offer comes again next time."
  (when (bound-and-true-p pr-review-status-mode)
    (condition-case err
        (pr-review-check-interrupted (plist-get (pr-review--current-review) :worktree) t)
      ((error quit) (message "%s" (error-message-string err))))))

;; Not on `magit-status-mode-hook': the config loads pr-review from that
;; hook for the first status buffer of a session, and a function added to
;; a hook while it runs is not called in that run.  The mode hook runs
;; after the load, from `pr-review-status-maybe-enable'.
(add-hook 'pr-review-status-mode-hook #'pr-review--status-check-interrupted)

;;;; Background check

(defcustom pr-review-background-check t
  "Whether to ask the code host about the pull request of a new review buffer.
When non-nil, each time a review status buffer is created the pull
request is read in the background, and one echo-area line says when it
has new commits or was merged or closed."
  :type 'boolean
  :group 'pr-review)

(defun pr-review-background-check-text (id reviewed facts error &optional host)
  "Return the echo-area line of the background check, or nil.
ID is the pull request, REVIEWED the full SHA of the reviewed commit.
FACTS and ERROR are what `pr-review-host-pull-request' passes its
callback: the facts of the pull request and nil, or nil and an error
plist.  HOST is the code host, `bitbucket' when nil.  Nil means there
is nothing to say: the pull request is open and its source commit is
the reviewed commit."
  (let ((host (or host pr-review-host-default)))
    (if error
        (format "#%s: could not reach %s" id (pr-review-host-name host))
      (let* ((state (plist-get facts :state))
             (hash (plist-get facts :source-hash))
             (newer (not (and (stringp hash) (stringp reviewed)
                              (string-prefix-p hash reviewed))))
             (name (plist-get facts :closed-by)))
        (if (memq state pr-review-host-closed-states)
            (concat (format "#%s was %s" id (pr-review-host-state-name host state))
                    (when name (format " by %s" name))
                    "."
                    (when newer " Type R for its final version, C-c r f to finish."))
          (when newer
            (format "#%s has new commits. Type R to refresh." id)))))))

(defun pr-review--background-check (worktree)
  "Ask the code host in the background about the pull request of WORKTREE.
When the answer comes, show the line of
`pr-review-background-check-text', if any.  Nothing is refreshed or
finished.  Return the process, or nil when nothing was asked."
  (let* ((state (pr-review-git-read-state (pr-review-git-state-file worktree)))
         (host (pr-review-host-of state))
         (id (plist-get state :id))
         (reviewed (pr-review--review-ref (list :worktree worktree) state "tip"))
         (report (lambda (facts error)
                   (when-let* ((text (pr-review-background-check-text
                                      id reviewed facts error host)))
                     (message "%s" text)))))
    (when reviewed
      (condition-case err
          (pr-review-host-pull-request host (plist-get state :workspace)
                                       (plist-get state :repo) id report)
        (error (funcall report nil (list :kind 'other :err (error-message-string err)))
               nil)))))

(defun pr-review--status-background-check ()
  "Run the background check when a review status buffer is created.
On `magit-post-create-buffer-hook', which runs once per new buffer,
after its first redraw, and not on `g'.  An error is shown as a message,
so the buffer still opens."
  (when (and pr-review-background-check
             (derived-mode-p 'magit-status-mode)
             (bound-and-true-p pr-review-status-mode))
    (condition-case err
        (pr-review--background-check (plist-get (pr-review--current-review) :worktree))
      (error (message "%s" (error-message-string err))))))

;; A hook that runs after `magit-status-mode-hook', so pr-review is loaded
;; by then even for the first status buffer of a session.
(add-hook 'magit-post-create-buffer-hook #'pr-review--status-background-check)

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
  (pr-review-git-string-or-nil (plist-get review :worktree) "rev-parse" "--verify"
                               (concat (pr-review-git-ref (plist-get state :id) name)
                                       "^{commit}")))

(defun pr-review--unsent-batch (review)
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
                  (pr-review-git-state-file-in git-dir))))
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
BATCH is a plist of `pr-review--unsent-batch' for REVIEW.  The notes get the
target `copied'.  Return the batch number."
  (kill-new (plist-get batch :text))
  (let ((number (pr-review-notes-mark-sent (plist-get review :git-dir)
                                           (plist-get batch :ids) 'copied "copied")))
    (pr-review-magit-refresh-status (plist-get review :worktree))
    (message "Batch %d copied as Markdown: %d %s" number (length (plist-get batch :ids))
             (if (cdr (plist-get batch :ids)) "notes" "note"))
    number))

;;;; Posting

;; In a peer review, the unsent notes are posted to the code host, one
;; comment per note.  `pr-review-post-batch' is the whole flow: the
;; guards, the choice and the posting.

(defconst pr-review-post-choices
  '(("Post as drafts" . drafts)
    ("Post and publish now" . published)
    ("Copy as Markdown" . copy))
  "The choices of a submit in a peer review, with their :post-mode.")

(defun pr-review-post-default (state)
  "Return the default choice of a submit in the review whose state is STATE.
STATE is `pr-review.eld'.  It is the choice of its :post-mode, the last
choice made in the review, else `Post as drafts'."
  (or (car (rassq (plist-get state :post-mode) pr-review-post-choices))
      (caar pr-review-post-choices)))

(defun pr-review--post-check-current (review state)
  "Signal a `user-error' when the pull request of REVIEW has newer commits.
STATE is its `pr-review.eld'.  The pull request is read through the
code host; its source commit must be the reviewed commit."
  (let* ((host (pr-review-host-of state))
         (id (plist-get state :id))
         (facts (pr-review--read-pull-request host (plist-get state :workspace)
                                              (plist-get state :repo) id))
         (hash (plist-get facts :source-hash))
         (reviewed (pr-review--review-ref review state "tip")))
    (unless (and (stringp hash) (stringp reviewed) (string-prefix-p hash reviewed))
      ;; The text ends with a period, so it goes through "%s".
      (user-error "%s" (format "#%s has new commits on %s. Type R to refresh, then submit."
                               id (pr-review-host-name host))))))

(defun pr-review--post-check-no-drafts (review state)
  "Signal a `user-error' when draft comments wait and block publishing.
REVIEW is a plist of `pr-review--current-review', STATE its
`pr-review.eld'.  Only a host with :drafts-block-publishing (see
`pr-review-host-capabilities') refuses a published comment while the
reviewer's drafts wait; publishing them with the verdict `Comment' is
the way out."
  (let ((host (pr-review-host-of state)))
    (when (plist-get (pr-review-host-capabilities host) :drafts-block-publishing)
      (let ((waiting (pr-review--waiting-drafts
                      host state
                      (plist-get (pr-review-notes-read (plist-get review :git-dir)) :notes))))
        (when (> waiting 0)
          ;; The text ends with a period, so it goes through "%s".
          (user-error "%s" (format (concat "#%s has %s waiting on %s. Post as drafts,"
                                           " or publish them with C-c r V, Comment.")
                                   (plist-get state :id) (pr-review--drafts-text waiting)
                                   (pr-review-host-name host))))))))

(defun pr-review--post-choose (review state)
  "Ask how to submit the notes of REVIEW, and store the answer as :post-mode.
STATE is its `pr-review.eld'.  Return `drafts', `published' or `copy'."
  (let* ((default (pr-review-post-default state))
         (answer (completing-read
                  (format-prompt "Post the notes of #%s" default (plist-get state :id))
                  (mapcar #'car pr-review-post-choices) nil t nil nil default))
         (mode (cdr (assoc answer pr-review-post-choices)))
         (file (pr-review-git-state-file-in (plist-get review :git-dir))))
    (pr-review-git-write-state file (plist-put (pr-review-git-read-state file)
                                               :post-mode mode))
    mode))

(defun pr-review--post-error-text (err)
  "Return the first line of the error ERR of a failed post."
  (or (and (memq 'pr-review-host-error (get (car err) 'error-conditions))
           (car (split-string (or (plist-get (cdr err) :err) "") "\n" t "[ \t]+")))
      (error-message-string err)))

(defun pr-review--post-file-changed-p (review state note)
  "Return non-nil when the pull request of REVIEW still changes NOTE's file.
STATE is its `pr-review.eld'.  Only an Outdated note asks git; another
note gives t.  See `pr-review-notes-file-changed-p'."
  (or (not (plist-get note :outdated))
      (let ((base (pr-review--review-ref review state "base"))
            (tip (pr-review--review-ref review state "tip")))
        (and base tip
             (pr-review-notes-file-changed-p (plist-get review :worktree) base tip
                                             (plist-get note :file))))))

(defun pr-review--post-hunks (review state note)
  "Return the hunks of the pull request of REVIEW in NOTE's file.
STATE is its `pr-review.eld'.  Only a note on lines that is not
outdated asks git; another note gives nil.  See
`pr-review-notes-diff-hunks'."
  (when (and (pr-review-notes-on-file-p note)
             (plist-get note :lines)
             (not (plist-get note :outdated)))
    (let ((base (pr-review--review-ref review state "base"))
          (tip (pr-review--review-ref review state "tip")))
      (and base tip
           (pr-review-notes-diff-hunks (plist-get review :worktree) base tip note)))))

(defun pr-review--post-notes (review state notes drafts)
  "Post NOTES of REVIEW as comments on its code host, one at a time.
STATE is its `pr-review.eld'.  NOTES are in batch order.  DRAFTS non-nil
asks for draft comments.  Each note is marked sent as soon as its
comment lands; all share one new batch number.  On the first failure,
stop and signal a `user-error' that names the note; the rest stay
unsent.  When drafts were asked for and the host published some
comments at once, show a warning that names them.  Return the batch
number."
  (let* ((git-dir (plist-get review :git-dir))
         (host (pr-review-host-of state))
         (name (pr-review-host-name host))
         (id (plist-get state :id))
         (mode-text (if drafts "drafts" "published"))
         (title (format "%s (%s)" name mode-text))
         (stamp (format-time-string "%FT%T%:z"))
         (commit (pr-review--review-ref review state "tip"))
         (total (length notes))
         (number 0)
         batch published failure)
    (while (and notes (not failure))
      (let* ((note (pop notes))
             (comment (pr-review-notes-comment
                       note (pr-review--post-file-changed-p review state note)
                       (pr-review--post-hunks review state note))))
        (cl-incf number)
        (condition-case err
            (let ((answer (pr-review-host-post-comment
                           host (plist-get state :workspace) (plist-get state :repo) id
                           commit (plist-get comment :place) (plist-get comment :body)
                           drafts)))
              (unless batch
                (setq batch (pr-review-notes-next-batch git-dir)))
              (pr-review-notes-mark-one-sent
               git-dir (plist-get note :id)
               (list :batch batch :number number :time stamp :target host
                     :target-title title :comment-id (plist-get answer :id)
                     :comment-link (plist-get answer :link)
                     :pending (plist-get answer :pending)))
              (when (and drafts (not (plist-get answer :pending)))
                (push (format "note %d (%s)" number (pr-review-notes-place note))
                      published)))
          (error (setq failure (list number note err))))))
    (pr-review-magit-refresh-status (plist-get review :worktree))
    (when published
      (display-warning
       'pr-review
       (format "#%s: %s published %d %s at once, though drafts were asked for: %s. %s"
               id name (length published) (if (cdr published) "comments" "comment")
               (string-join (nreverse published) ", ") "The author sees them.")
       :warning))
    (when failure
      (pcase-let ((`(,position ,note ,err) failure))
        (user-error "%s" (format "#%s: note %d (%s) not posted: %s. %d of %d posted."
                                 id position (pr-review-notes-place note)
                                 (pr-review--post-error-text err) (1- position) total))))
    (message "Batch %d posted to %s as %s: %d %s" batch name mode-text total
             (if (= total 1) "comment" "comments"))
    batch))

(defun pr-review-post-batch (review)
  "Post the unsent notes of the peer REVIEW to its code host.
REVIEW is a plist of `pr-review--current-review'.  Refuse when no note
is unsent, and when the pull request has commits newer than the
reviewed commit.  Then ask: post as drafts, post and publish now, or
copy as Markdown; the default is the last choice of the review.  Post
one comment per note, in batch order (see `pr-review--post-notes').

Return (:mode MODE :batch N): MODE is `drafts', `published' or `copy',
N the batch number.  A refusal and a failed post signal a `user-error',
so a caller such as the finish stops there."
  (let* ((git-dir (plist-get review :git-dir))
         (state (pr-review-git-read-state (pr-review-git-state-file-in git-dir)))
         (notes (pr-review-notes-batch-sort
                 (pr-review-notes-unsent (pr-review-notes-read git-dir)))))
    (unless notes
      (user-error "No unsent review notes"))
    (pr-review--post-check-current review state)
    (let ((mode (pr-review--post-choose review state)))
      (when (eq mode 'published)
        (pr-review--post-check-no-drafts review state))
      (list :mode mode
            :batch (if (eq mode 'copy)
                       (pr-review--copy-batch review (pr-review--unsent-batch review))
                     (pr-review--post-notes review state notes (eq mode 'drafts)))))))

;;;###autoload
(defun pr-review-submit ()
  "Send the unsent review notes of this review as one batch.
In a peer review, post them to the code host, one comment per note;
see `pr-review-post-batch'.

In an agent review, send them to the target chat.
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
    (if (pr-review--peer-review-p review)
        (pr-review-post-batch review)
      (pr-review--submit-to-chat review))))

(defun pr-review--submit-to-chat (review)
  "Send the unsent notes of the agent REVIEW as one batch to its target chat.
See `pr-review-submit'."
  (let* ((batch (pr-review--unsent-batch review))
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
      (pr-review--send-to-chat review batch record))))

;;;; Target chat

;; A chat record is a plist (:id :title :text :status :session :time
;; :owner :buffer).  :session names the ECA session, :time orders the
;; chats (larger is newer), :owner is non-nil for the chats of the
;; session that owns the clone.  `pr-review-magit-eca-chats' collects
;; them; the functions here never read ECA.

(defun pr-review-chat-match-p (record key link &optional host)
  "Return non-nil when the chat RECORD belongs to the pull request.
That is when its title contains the Jira KEY of the source branch and
its text contains the pull request LINK.  A nil KEY never matches.
LINK and the links in the text are compared by their canonical part on
the code HOST of the review (see `pr-review-host-link'), such as
`https://bitbucket.org/<ws>/<repo>/pull-requests/<id>': a path, a query
or a fragment after the id does not matter, another id does.  HOST is
`bitbucket' when nil."
  (when-let* ((key key)
              (link link)
              (host (or host pr-review-host-default))
              (parsed (pr-review-host-parse-link host link))
              (canonical (pr-review-host-link host
                                              (plist-get parsed :workspace)
                                              (plist-get parsed :repo)
                                              (plist-get parsed :id))))
    (and (string-search key (plist-get record :title))
         (string-match-p (concat (regexp-quote canonical) "\\(?:[^0-9]\\|\\'\\)")
                         (plist-get record :text))
         t)))

(defun pr-review-chat-order (records target key link &optional host)
  "Return the chat RECORDS in the order of the chat list.
First the chat whose id is TARGET, then the chats that match KEY and
LINK on HOST (see `pr-review-chat-match-p'), then the other chats of the
session that owns the clone, then the rest.  The newest chat comes
first within a group."
  (let ((groups (make-vector 4 nil)))
    (dolist (record records)
      (let ((group (cond ((and target (equal (plist-get record :id) target)) 0)
                         ((pr-review-chat-match-p record key link host) 1)
                         ((plist-get record :owner) 2)
                         (t 3))))
        (push record (aref groups group))))
    (seq-mapcat (lambda (group)
                  (sort (nreverse group)
                        (lambda (a b) (> (plist-get a :time) (plist-get b :time)))))
                groups)))

(defconst pr-review-chat-copy-entry "Copy as Markdown"
  "The entry of the chat list that copies the batch instead.")

(defun pr-review-chat-choices (records target key link copy &optional host)
  "Return the chat list as an alist of (TEXT . RECORD).
RECORDS are ordered by `pr-review-chat-order' with TARGET, KEY, LINK
and HOST.  TEXT reads `title · session · status'; a text that repeats gets
` · <chat id>'.  When COPY is non-nil, the last entry is
\(\"Copy as Markdown\" . copy)."
  (let (seen choices)
    (dolist (record (pr-review-chat-order records target key link host))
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
   (pr-review-git-state-file-in (plist-get review :git-dir))))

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
                                          (plist-get state :link) copy
                                          (pr-review-host-of state)))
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
  (let ((file (pr-review-git-state-file-in (plist-get review :git-dir))))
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
sent; the next submit goes to that chat while it is open.  A peer
review has no chat: it refuses."
  (interactive)
  (let ((review (pr-review--current-review)))
    (pr-review--refuse-in-peer-review review)
    (pr-review-check-interrupted (plist-get review :worktree))
    (let ((records (pr-review--chat-records review)))
      (unless records
        (user-error "No ECA chat is open"))
      (let ((record (pr-review--choose-chat review records nil)))
        (pr-review--attach review record)
        (message "#%s is attached to the chat %s"
                 (plist-get (pr-review--chat-state review) :id)
                 (plist-get record :title))))))

;;;; The kind of a review

(defun pr-review--peer-review-p (review)
  "Return non-nil when REVIEW is a peer review.
REVIEW is a plist of `pr-review--current-review'.  See
`pr-review-git-peer-review-p'."
  (pr-review-git-peer-review-p (pr-review--chat-state review)))

(defun pr-review--refuse-in-peer-review (review)
  "Signal a `user-error' when REVIEW is a peer review.
REVIEW is a plist of `pr-review--current-review'.  The commands about
agents, such as `pr-review-attach-chat', call it first."
  (when (pr-review--peer-review-p review)
    (user-error "Not in a peer review")))

(defun pr-review-agent-review-p ()
  "Return non-nil when `default-directory' is not in a peer review.
That is in an agent review, or outside a review worktree.  It is the
`:if' of the agent-only suffixes of `pr-review-menu'."
  (not (pr-review-peer-review-p)))

(defun pr-review-peer-review-p ()
  "Return non-nil when `default-directory' is in a peer review.
It is the `:if' of the peer-only suffixes of `pr-review-menu'."
  (when-let* ((review (pr-review-git-review-worktree)))
    (pr-review--peer-review-p review)))

;;;###autoload
(defun pr-review-toggle-kind ()
  "Toggle this review between an agent review and a peer review.
It writes :kind in `pr-review.eld' and redraws the status buffer.
Nothing else changes: unsent notes stay unsent, sent notes keep their
marks and the target chat stays stored, so toggling back loses nothing."
  (interactive)
  (let* ((review (pr-review--current-review))
         (file (pr-review-git-state-file-in (plist-get review :git-dir)))
         (state (pr-review-git-read-state file))
         (kind (pr-review-git-other-kind (pr-review-git-kind state))))
    (pr-review-git-write-state file (plist-put state :kind kind))
    (pr-review-magit-refresh-status (plist-get review :worktree))
    (message "#%s: kind is now %s" (plist-get state :id) (pr-review-git-kind-name kind))))

;;;; Menu

;;;###autoload (autoload 'pr-review-menu "pr-review" nil t)
(transient-define-prefix pr-review-menu ()
  "Act on the review of the current review worktree.
`C-c r' opens it in the review status buffer.  Each command adds its
suffix to the Notes or the Review group."
  [["Notes"
    ("n" "New note" pr-review-note-new)
    ("N" "New general note" pr-review-note-new-general)
    ("e" "Edit note" pr-review-note-edit)
    ("k" "Delete note" pr-review-note-delete)
    ("v" "Visit note" pr-review-note-visit)]
   ["Review"
    ("g" "Refresh" pr-review-refresh)
    ("u" "Undo the last refresh" pr-review-undo-refresh)
    ("o" "Open a review" pr-review-open)]])

;; The Review group ends as g u t i a s V o f, the order of the spec.
(transient-append-suffix 'pr-review-menu "u" '("s" "Submit notes" pr-review-submit))

(transient-insert-suffix 'pr-review-menu "s"
  '("a" "Attach to a chat" pr-review-attach-chat :if pr-review-agent-review-p))

(transient-append-suffix 'pr-review-menu "u"
  '("t" "Toggle agent or peer review" pr-review-toggle-kind))

(transient-append-suffix 'pr-review-menu "v" '("r" "Reopen sent note" pr-review-note-reopen))

;;;; Verdict

;; In a peer review, the reviewer gives one of the code host's verdicts
;; (`pr-review-host-verdicts') from Emacs, such as approve, request
;; changes, comment or close.  `pr-review-verdict-flow' is the flow
;; from the waiting drafts on, which the finish of a peer review reuses;
;; `pr-review-verdict' adds the refusals.

(defun pr-review-verdict-choices (verdicts)
  "Return the choices of a verdict among VERDICTS, as (LABEL . SYMBOL).
VERDICTS is the list of `pr-review-host-verdicts'; `No verdict', with
the symbol `none', comes last.  This function is pure."
  (append (mapcar (lambda (verdict)
                    (cons (plist-get verdict :label) (plist-get verdict :verdict)))
                  verdicts)
          '(("No verdict" . none))))

(defun pr-review-verdict--find (verdicts verdict)
  "Return the plist of VERDICT among VERDICTS of `pr-review-host-verdicts'."
  (seq-find (lambda (plist) (eq (plist-get plist :verdict) verdict)) verdicts))

(defun pr-review-verdict-report (verdicts verdict)
  "Return the report of VERDICT among VERDICTS, the text after `#N '.
VERDICTS is the list of `pr-review-host-verdicts'.  This function is
pure."
  (plist-get (pr-review-verdict--find verdicts verdict) :report))

(defconst pr-review-verdict-draft-choices
  '(("Open the pull request in the browser" . browser)
    ("Give the verdict from Emacs anyway" . emacs)
    ("No verdict" . none))
  "The choices when draft comments wait, the first is the default.")

(defun pr-review-verdict-default (notes)
  "Return the default choice of a verdict on a review with NOTES.
NOTES is a list of notes.  It is `Request changes' when one of them
was posted to the code host (see `pr-review-notes-posted-p'), else
`Approve'.  This function is pure."
  (if (seq-some #'pr-review-notes-posted-p notes) "Request changes" "Approve"))

(defun pr-review-verdict-waiting-drafts (notes &optional host-count)
  "Return the number of draft comments of the review that still wait.
HOST-COUNT is the count of `pr-review-host-waiting-drafts'; when it is
non-nil, it is the number.  Otherwise count the NOTES posted as draft
comments that still wait: a list of notes, where a waiting draft has
:pending in its :sent mark.  This function is pure."
  (or host-count
      (seq-count (lambda (note) (plist-get (plist-get note :sent) :pending)) notes)))

(defun pr-review--waiting-drafts (host state notes)
  "Return the number of draft comments that wait on HOST.
STATE is the review's `pr-review.eld', NOTES its notes.  Ask HOST
first; see `pr-review-verdict-waiting-drafts'.  A failed request is a
`user-error' with the host's message; see `pr-review-host-error-message'."
  (let ((id (plist-get state :id)))
    (pr-review-verdict-waiting-drafts
     notes (condition-case err
               (pr-review-host-waiting-drafts host (plist-get state :workspace)
                                              (plist-get state :repo) id)
             (pr-review-host-error
              (pr-review--host-error host id (concat (pr-review-host-name host) " request")
                                     (plist-get (cdr err) :err)))))))

(defun pr-review--drafts-text (count)
  "Return \"COUNT draft comments\", singular for one."
  (format "%d draft %s" count (if (= count 1) "comment" "comments")))

(defun pr-review--verdict-drafts-choice (host count)
  "Ask what to do about COUNT draft comments that wait on HOST.
Return `browser', `emacs' or `none'."
  (let* ((default (caar pr-review-verdict-draft-choices))
         (text (format "%d draft %s waiting. %s publishes them only with %s"
                       count (if (= count 1) "comment is" "comments are")
                       (pr-review-host-name host) "Finish review in the browser."))
         (answer (completing-read
                  (concat text " " (format-prompt "What now" default))
                  (mapcar #'car pr-review-verdict-draft-choices) nil t nil nil default)))
    (cdr (assoc answer pr-review-verdict-draft-choices))))

(defun pr-review--verdict-give (host state commit verdict)
  "Give VERDICT on the pull request of the review whose state is STATE.
HOST is its code host, COMMIT the reviewed commit.  A failed call is a
`user-error' with the host's message; see
`pr-review-host-error-message'."
  (let ((id (plist-get state :id)))
    (condition-case err
        (pr-review-host-verdict host (plist-get state :workspace) (plist-get state :repo)
                                id commit verdict)
      (pr-review-host-error
       (pr-review--host-error host id "verdict" (plist-get (cdr err) :err))))
    (message "#%s %s" id (pr-review-verdict-report (pr-review-host-verdicts host) verdict))))

(defun pr-review-verdict-flow (review)
  "Ask for the verdict on the pull request of REVIEW and give it.
REVIEW is a plist with :git-dir, as `pr-review--current-review' gives;
its worktree may be gone.  The caller has checked that it is a peer
review of an open pull request.

The draft comments that wait are counted by the code host when it can
tell, else from the notes' sent marks; see
`pr-review-verdict-waiting-drafts'.  When some wait and the host does
not publish them with a verdict (see `pr-review-host-capabilities'),
first offer the browser, where the reviewer publishes them and gives
the verdict, the verdict from Emacs anyway, or no verdict.  Then ask
for one of the host's verdicts (see `pr-review-host-verdicts') or no
verdict; see `pr-review-verdict-default'.  A verdict with a :confirm
question asks a second time.  `Comment' with no waiting draft is a
`user-error'.  After a verdict other than `close' on a host that
publishes drafts with it, the notes' drafts are marked published.  No
verdict while drafts wait says that they stay visible only to the
reviewer.

Return the outcome: the verdict symbol when that verdict was given,
`browser' when the browser was opened instead, or `none' when no
verdict was given.  A failed call to the code host signals a
`user-error', so a caller such as the finish stops there."
  (let* ((git-dir (plist-get review :git-dir))
         (state (pr-review-git-read-state (pr-review-git-state-file-in git-dir)))
         (host (pr-review-host-of state))
         (notes (plist-get (pr-review-notes-read git-dir) :notes))
         (waiting (pr-review--waiting-drafts host state notes))
         (publishes (plist-get (pr-review-host-capabilities host) :publish-drafts))
         (step (if (and (> waiting 0) (not publishes))
                   (pr-review--verdict-drafts-choice host waiting)
                 'emacs))
         (outcome (pr-review--verdict-choose host state notes waiting step
                                             (lambda ()
                                               ;; The refs are shared, so the clone
                                               ;; reads them when the worktree is gone.
                                               (pr-review--reviewed-commit
                                                (if (file-directory-p
                                                     (or (plist-get review :worktree) ""))
                                                    review
                                                  (list :git-dir git-dir
                                                        :worktree (plist-get state :clone))))))))
    (when (and publishes (not (memq outcome '(none browser close))))
      (pr-review-notes-mark-drafts-published git-dir))
    (when (and (eq outcome 'none) (> waiting 0))
      (message "%s %s visible only to you" (pr-review--drafts-text waiting)
               (if (= waiting 1) "stays" "stay")))
    outcome))

(defun pr-review--verdict-choose (host state notes waiting step commit-fn)
  "Go on with the verdict on the pull request of STATE after the drafts STEP.
HOST is its code host, NOTES the review's notes, WAITING the number of
waiting draft comments.  STEP is `browser', `none' or `emacs', the
answer of `pr-review--verdict-drafts-choice'.  COMMIT-FN is a thunk, a
function of no argument that returns the reviewed commit; it is called
only when a verdict is given.  Return the outcome of
`pr-review-verdict-flow'."
  (let ((id (plist-get state :id)))
    (pcase step
      ('browser
       (browse-url (pr-review-host-link host (plist-get state :workspace)
                                        (plist-get state :repo) id))
       (message "#%s: give the verdict with Finish review in the browser" id)
       'browser)
      ('none
       (message "#%s: no verdict" id)
       'none)
      (_
       (let* ((verdicts (pr-review-host-verdicts host))
              (choices (pr-review-verdict-choices verdicts))
              (default (pr-review-verdict-default notes))
              (answer (completing-read (format-prompt "Verdict on #%s" default id)
                                       (mapcar #'car choices) nil t nil nil default))
              (verdict (cdr (assoc answer choices)))
              (confirm (plist-get (pr-review-verdict--find verdicts verdict) :confirm)))
         (when (and (eq verdict 'comment) (zerop waiting))
           (user-error "No draft comments to publish"))
         (cond ((or (eq verdict 'none)
                    (and confirm (not (yes-or-no-p (format confirm id)))))
                (message "#%s: no verdict" id)
                'none)
               (t
                (pr-review--verdict-give host state (funcall commit-fn) verdict)
                verdict)))))))

;;;###autoload
(defun pr-review-verdict ()
  "Give one of the code host's verdicts on the pull request of this review.
Such as approve, request changes, comment or close.  Only in a peer
review, and only for an open pull request: a merged or closed one has
no verdict.  On a code host that publishes draft comments with a
verdict, such as GitHub, the verdict publishes them; on one that does
not, such as Bitbucket, offer the browser first when they wait.  See
`pr-review-verdict-flow'."
  (interactive)
  (let* ((review (pr-review--current-review))
         (state (pr-review--chat-state review)))
    (unless (pr-review-git-peer-review-p state)
      (user-error "Verdicts are for peer reviews"))
    (when (memq (plist-get state :state) pr-review-host-closed-states)
      (user-error "#%s is %s: no verdict" (plist-get state :id)
                  (pr-review-host-state-name (pr-review-host-of state)
                                             (plist-get state :state))))
    (pr-review-check-interrupted (plist-get review :worktree))
    (pr-review-verdict-flow review)))

(transient-append-suffix 'pr-review-menu "s"
  '("V" "Give the verdict" pr-review-verdict :if pr-review-peer-review-p))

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
there maps to the nearest line.  It only visits.  A peer review has no
implementing worktree: it refuses."
  (interactive)
  (let* ((worktree (file-name-as-directory (pr-review--current-worktree)))
         (_ (pr-review--refuse-in-peer-review (pr-review--current-review)))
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

(transient-insert-suffix 'pr-review-menu "a"
  '("i" "Visit in the implementing worktree" pr-review-visit-implementing-file
    :if pr-review-agent-review-p))

(defun pr-review-implementing-text (host ahead dirty)
  "Return what to tell about the implementing worktree, or nil.
HOST is the code host of the review, named with `pr-review-host-name'.
AHEAD is the number of its commits after the reviewed commit; DIRTY is
non-nil when it has uncommitted changes to tracked files."
  (let* ((name (pr-review-host-name host))
         (parts (delq nil
                      (list (and (> ahead 0)
                                 (format (concat "The implementing worktree is %d %s ahead "
                                                 "of %s. This review shows %s.")
                                         ahead (if (= ahead 1) "commit" "commits") name name))
                            (and dirty "The implementing worktree has uncommitted changes.")))))
    (and parts (string-join parts " "))))

(defun pr-review-implementing-check-text (worktree &rest _)
  "Return what to tell about the implementing worktree of the review WORKTREE.
The text of `pr-review-implementing-text', or nil.  Only for an open
pull request of an agent review, and only when exactly one implementing
worktree matches: the check never asks.  A peer review has no
implementing worktree.  Nothing is fetched.  The rest of the arguments
are ignored, so this function is on `pr-review-after-refresh-functions',
which shows the text under the refresh report."
  (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
    (when (and (eq (plist-get state :state) 'open)
               (not (pr-review-git-peer-review-p state)))
      (pcase (pr-review--implementing-candidates worktree)
        (`(,implementing)
         (when-let* ((commit (pr-review--reviewed-commit
                              (list :worktree worktree :git-dir (pr-review-git-dir worktree))))
                     (found (pr-review-git-implementing-state implementing commit)))
           (pr-review-implementing-text (pr-review-host-of state)
                                        (plist-get found :ahead)
                                        (plist-get found :dirty))))))))

(defun pr-review-check-implementing-worktree (worktree)
  "Tell when the implementing worktree of the review WORKTREE is ahead or dirty.
The text of `pr-review-implementing-check-text' goes to the echo area;
it is information only."
  (when-let* ((text (pr-review-implementing-check-text worktree)))
    (message "%s" text)))

(add-hook 'pr-review-after-refresh-functions #'pr-review-implementing-check-text)

(defun pr-review-source-self-insert (n &optional char)
  "Tell where to edit instead of inserting into a read-only review buffer.
When the buffer is writable, insert CHAR N times as `self-insert-command'
does.  Otherwise signal a `user-error' that points to `C-c r i', or to a
review note in a peer review or when the pull request has no
implementing worktree."
  (interactive (list (prefix-numeric-value current-prefix-arg) last-command-event))
  (if (not buffer-read-only)
      (progn
        (setq this-command #'self-insert-command)
        (self-insert-command n char))
    (user-error "%s" (if (and (not (pr-review-peer-review-p))
                              (pr-review--implementing-candidates
                               (pr-review--current-worktree)))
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

;;;; Editor services in a review worktree

;; LSP, CIDER and ECA are optional: each call into them is behind a
;; `featurep' check.  Setting their variables needs none.
(defvar cider-mode)
(defvar eca-find-root-for-buffer-function)
(declare-function cider-mode "cider-mode" (&optional arg))
(declare-function lsp-session "lsp-mode" ())
(declare-function lsp-session-folders "lsp-mode" (session))
(declare-function lsp-f-canonical "lsp-mode" (file-name))
(declare-function lsp-workspace-folders-add "lsp-mode" (project-root))
(declare-function lsp-workspace-folders-remove "lsp-mode" (project-root))

;; LSP root (open check 6).  lsp-mode asks "not part of any project" for a
;; file outside the folders of its session (`lsp-auto-guess-root' is nil
;; in the config).  The package adds the review worktree to the session
;; with the public `lsp-workspace-folders-add' before `lsp' runs, so
;; `lsp-find-session-folder' finds it and nothing asks.  It touches no
;; other folder.  "Before" needs an early hook: the config starts `lsp'
;; from a major-mode hook or from `hack-local-variables-hook', both before
;; `find-file-hook' (where `pr-review-source-mode' turns on).  So the root
;; is added from `change-major-mode-after-body-hook', which runs before
;; the mode hooks.  When lsp-mode is not loaded yet, the root waits on
;; `after-load-functions' until it is: `lsp' loads lsp-mode before it asks
;; for the root.  A buffer-local `lsp-auto-guess-root' was not used: it
;; guesses through Projectile or project.el, which could pick another
;; directory, and it is set too late from `find-file-hook' anyway.
;; `lsp-workspace-folders-add' writes the session to `lsp-session-file';
;; finish removes the folder with `lsp-workspace-folders-remove', which
;; writes it again without it.

(defvar pr-review--lsp-pending-roots nil
  "Review worktrees visited before lsp-mode was loaded.
They go into the LSP session when it loads (`pr-review--lsp-after-load').")

(defun pr-review--lsp-add-root (root)
  "Add the review worktree ROOT to the LSP session, unless it is there.
lsp-mode must be loaded."
  (let ((folder (lsp-f-canonical root)))
    (unless (member folder (lsp-session-folders (lsp-session)))
      (lsp-workspace-folders-add folder))))

(defun pr-review--lsp-after-load (_file)
  "Add the pending review worktrees to the LSP session once lsp-mode is loaded.
On `after-load-functions' while roots wait; it removes itself then.
A review finished in the meantime is skipped."
  (when (featurep 'lsp-mode)
    (remove-hook 'after-load-functions #'pr-review--lsp-after-load)
    (let ((roots pr-review--lsp-pending-roots))
      (setq pr-review--lsp-pending-roots nil)
      (dolist (root roots)
        (when (pr-review-git-review-worktree-root root)
          (pr-review--lsp-add-root root))))))

;;;###autoload
(defun pr-review-prepare-editor-services ()
  "Prepare editor services for this file when it is in a review worktree.
Add the review worktree to the LSP session, so `lsp' starts with it as
root and does not ask.  This is on `change-major-mode-after-body-hook',
which runs before the major-mode hooks that start `lsp'.  When lsp-mode
is not loaded yet, the review worktree goes into the session when it
loads.  Other buffers are left alone."
  (when-let* ((file buffer-file-name)
              (root (pr-review-git-review-worktree-root (file-name-directory file))))
    (if (featurep 'lsp-mode)
        (pr-review--lsp-add-root root)
      (unless (member root pr-review--lsp-pending-roots)
        (push root pr-review--lsp-pending-roots))
      (add-hook 'after-load-functions #'pr-review--lsp-after-load))))

(add-hook 'change-major-mode-after-body-hook #'pr-review-prepare-editor-services)

(defun pr-review--lsp-remove-root (worktree)
  "Remove WORKTREE, and every folder in it, from the LSP session.
lsp-mode then writes `lsp-session-file' without them.  On
`pr-review-finish-functions'.  When lsp-mode is installed but not loaded,
it is loaded: the session file of an earlier Emacs session may hold the
folder.  WORKTREE may be gone, so names are compared."
  (when (or (featurep 'lsp-mode) (require 'lsp-mode nil t))
    (let ((prefix (file-name-as-directory (file-truename worktree))))
      (dolist (folder (lsp-session-folders (lsp-session)))
        (when (string-prefix-p prefix (file-name-as-directory (file-truename folder)))
          (lsp-workspace-folders-remove folder))))))

(add-hook 'pr-review-finish-functions #'pr-review--lsp-remove-root)

;; ECA root (open check 7), read in eca-emacs (`elpa/eca', 7b1eda8).
;; Every folder that a session gains goes through
;; `eca--session-add-workspace-folder' (the only place that grows
;; `eca--session-workspace-folders' after `eca-create-session').  Its
;; callers: `eca-session''s `merged' worktree fallback, which runs only
;; when no session has the root of `eca-find-root-for-buffer-function' as
;; a folder; `eca-chat-add-workspace-root' (the user picks a folder); and
;; `eca--session-sync-workspace-folders' at `eca-restart' (folders the
;; session had).  Completion (`eca-completion.el'), contexts
;; (`eca-chat-context.el': a review file becomes a file context, with an
;; absolute path, not a folder) and `eca-chat-compose' (it calls
;; `eca-session' in the current buffer, then uses the target chat's
;; session) all reach sessions through `eca-session' only.  `eca' with no
;; session creates one for the root function's answer: the main clone.
;; So the buffer-local root function below keeps the review worktree out,
;; with no internal.  A remaining way in is a session whose folders hold
;; no folder equal to the main clone: the `merged' fallback then adds the
;; main clone, still not the review worktree.  Finish removes the review
;; worktree from any session anyway (`pr-review-magit-eca-remove-folder').

(defvar-local pr-review--eca-root nil
  "The main clone of the review of this buffer: the root ECA gets for it.")

(defun pr-review-eca-root ()
  "Return the root ECA uses for this review buffer: the main clone.
It is the buffer-local `eca-find-root-for-buffer-function' of review
buffers, so `eca-session' finds the session that owns the main clone and
never adds the review worktree as a workspace folder."
  (or pr-review--eca-root default-directory))

(defun pr-review--eca-use-clone (git-dir)
  "Make ECA see the main clone of the review GIT-DIR as this buffer's root."
  (when-let* ((clone (plist-get (pr-review-git-read-state
                                 (pr-review-git-state-file-in git-dir))
                                :clone)))
    (setq-local pr-review--eca-root clone)
    (setq-local eca-find-root-for-buffer-function #'pr-review-eca-root)))

(defun pr-review--cider-off ()
  "Turn `cider-mode' off in a source buffer of a review worktree.
Also on the buffer-local `cider-mode-hook' there: connecting a REPL turns
`cider-mode' on in every Clojure buffer.  No REPL is linked to a review
worktree; the REPL is in the implementing worktree."
  (when (and (featurep 'cider-mode)
             (bound-and-true-p cider-mode)
             (bound-and-true-p pr-review-source-mode))
    (cider-mode -1)))

(defun pr-review--editor-services-setup ()
  "Set up CIDER and ECA for a source buffer of a review worktree.
Turn `cider-mode' off and keep it off, and make ECA see the main clone
as root (`pr-review-eca-root').  Undo both when `pr-review-source-mode'
turns off.  On `pr-review-source-mode-hook'.  LSP is prepared earlier,
by `pr-review-prepare-editor-services'.  `diff-hl', `envrc' and `mise'
need nothing."
  (if pr-review-source-mode
      (progn
        (pr-review--cider-off)
        (add-hook 'cider-mode-hook #'pr-review--cider-off nil t)
        (when-let* ((git-dir (pr-review--source-buffer-git-dir)))
          (pr-review--eca-use-clone git-dir)))
    (remove-hook 'cider-mode-hook #'pr-review--cider-off t)
    (kill-local-variable 'eca-find-root-for-buffer-function)
    (kill-local-variable 'pr-review--eca-root)))

(add-hook 'pr-review-source-mode-hook #'pr-review--editor-services-setup)

(defun pr-review--status-eca-root ()
  "Make ECA see the main clone as root in the review status buffer.
On `pr-review-status-mode-hook', which runs on every setup of the buffer."
  (when-let* (((bound-and-true-p pr-review-status-mode))
              (git-dir (plist-get (pr-review-git-review-worktree) :git-dir)))
    (pr-review--eca-use-clone git-dir)))

(add-hook 'pr-review-status-mode-hook #'pr-review--status-eca-root)

(add-hook 'pr-review-finish-functions #'pr-review-magit-eca-remove-folder)

;;;; Finish

(defvar pr-review-finish-functions nil
  "Functions called when a review is finished, to clean up editor sessions.
Each is called with the review worktree directory, after git removed it
and before the buffers of it are killed.  The removal of the folder from
the LSP session and from an ECA session belongs here.  An error in one
of them is shown as a message and does not stop the finish.")

(defconst pr-review--finish-choices
  '("Submit first" "Copy as Markdown, then finish" "Discard and finish" "Cancel")
  "What the finish offers when unsent review notes remain.")

(defun pr-review--worktree-buffers (worktree)
  "Return the buffers that visit a file of WORKTREE or have it as directory.
Magit buffers of WORKTREE are among them.  WORKTREE may be gone already,
so names are compared, not files (`file-in-directory-p' needs both)."
  (let ((prefix (file-name-as-directory (file-truename worktree))))
    (seq-filter (lambda (buffer)
                  (with-current-buffer buffer
                    (seq-some (lambda (file)
                                (and file (string-prefix-p prefix (file-truename file))))
                              (list buffer-file-name
                                    (file-name-as-directory default-directory)))))
                (buffer-list))))

(defun pr-review--kill-worktree-buffers (worktree)
  "Kill every buffer of WORKTREE, without a question.
Its files are gone, so unsaved changes and processes go with them."
  (let ((kill-buffer-query-functions nil))
    (dolist (buffer (pr-review--worktree-buffers worktree))
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun pr-review--run-finish-function (function worktree)
  "Call FUNCTION of `pr-review-finish-functions' with WORKTREE.
An error is shown as a message, so the next functions still run.
Return nil, so that `run-hook-wrapped' goes on."
  (condition-case err
      (funcall function worktree)
    (error (message "pr-review-finish-functions: %s" (error-message-string err))))
  nil)

(defun pr-review--finish-unsent-choice (id count missing peer)
  "Ask what to do with the COUNT unsent notes of review ID before a finish.
MISSING is non-nil when the worktree directory is gone: submit then
needs the worktree, so it is not offered, and the default is Cancel.
PEER is non-nil in a peer review: its first entry is `Post first'
instead of `Submit first'.  Return the chosen entry."
  (let* ((all (if peer
                  (cons "Post first" (cdr pr-review--finish-choices))
                pr-review--finish-choices))
         (choices (if missing (cdr all) all))
         (default (if missing "Cancel" (car choices))))
    (completing-read (concat (format "#%s has %d unsent review %s. " id count
                                     (if (= count 1) "note" "notes"))
                             (format-prompt "What first" default))
                     choices nil t nil nil default)))

(defun pr-review-finish-review (review)
  "Finish REVIEW: remove its worktree, its private refs and its buffers.
REVIEW is a plist with :git-dir, the admin directory of the review
worktree, and :worktree, as `pr-review--current-review' or a review
candidate of `pr-review-list-reviews' gives.  The worktree directory may
be gone.  Ask first.  When unsent notes remain, offer to submit them
first (which cancels the finish), copy them as Markdown and finish,
discard them and finish, or cancel.  Sent notes go without a question.
Then call `pr-review-finish-functions' and kill the buffers.

In a peer review, the first offer is to post the notes, with the
choice of `pr-review-post-batch', and then to go on with the finish.
For an open pull request, the verdict comes next, as
`pr-review-verdict-flow'.  A failed post or verdict signals a
`user-error' and removes nothing, so the reviewer can retry.  The
finish never merges.  Return the removed worktree, or nil when the
finish did not happen."
  (let* ((git-dir (file-name-as-directory (plist-get review :git-dir)))
         (worktree (file-name-as-directory (plist-get review :worktree)))
         (state (pr-review-git-read-state
                 (pr-review-git-state-file-in git-dir)))
         (id (plist-get state :id))
         (peer (pr-review-git-peer-review-p state))
         (missing (not (file-directory-p worktree)))
         (unsent (pr-review-notes-unsent-count git-dir)))
    (when (yes-or-no-p (format "Finish review #%s and remove its worktree? " id))
      (pcase (if (zerop unsent)
                 "Discard and finish"
               (pr-review--finish-unsent-choice id unsent missing peer))
        ("Submit first"
         (let ((default-directory worktree))
           (call-interactively #'pr-review-submit))
         nil)
        ("Cancel"
         (message "#%s: the review is not finished" id)
         nil)
        (choice
         (pcase choice
           ("Post first"
            (pr-review-post-batch (list :git-dir git-dir :worktree worktree)))
           ("Copy as Markdown, then finish"
            ;; The refs are shared, so the clone reads them when the
            ;; worktree is gone.
            (let ((review (list :git-dir git-dir
                                :worktree (if missing (plist-get state :clone) worktree))))
              (pr-review--copy-batch review (pr-review--unsent-batch review)))))
         (when (and peer
                    (not (memq (plist-get state :state) pr-review-host-closed-states)))
           (pr-review-verdict-flow (list :git-dir git-dir :worktree worktree)))
         (condition-case err
             (pr-review-git-finish git-dir)
           (pr-review-git-error
            (user-error "#%s: cannot finish the review: git %s: %s"
                        id (string-join (plist-get (cdr err) :args) " ")
                        (string-trim (plist-get (cdr err) :err)))))
         (run-hook-wrapped 'pr-review-finish-functions
                           #'pr-review--run-finish-function worktree)
         (pr-review--kill-worktree-buffers worktree)
         (message "#%s: the review is finished and its worktree %s is removed"
                  id (directory-file-name worktree))
         worktree)))))

;;;###autoload
(defun pr-review-finish ()
  "Finish the review of the current review worktree.
Remove the review worktree, its private refs and its buffers, so nothing
is left behind.  Unsent review notes are never lost by accident: submit
\(post, in a peer review), copy or discard them first.  A peer review
of an open pull request asks for the verdict before the worktree goes.
See `pr-review-finish-review'."
  (interactive)
  (let ((review (pr-review--current-review)))
    (pr-review-check-interrupted (plist-get review :worktree))
    (pr-review-finish-review review)))

(transient-append-suffix 'pr-review-menu "o" '("f" "Finish the review" pr-review-finish))

;;;; Worktree gone

;; A moved worktree never gets here: `pr-review-git-reviews' repairs it
;; while it lists the reviews.

(defun pr-review--open-missing (review)
  "Offer to restore the deleted worktree of REVIEW, or to finish REVIEW.
REVIEW is a review candidate of `pr-review-list-reviews' whose worktree
directory is gone.  Restore brings the directory back with its reviewed
hunks and notes (`pr-review-git-restore') and shows its status buffer.
Finish is `pr-review-finish-review', with its offer for unsent notes.
When git lost the worktree's place, it is where the open step puts it,
as for the restore, so the finish functions get that directory."
  (let* ((id (plist-get review :id))
         (worktree (file-name-as-directory
                    (or (plist-get review :worktree)
                        (pr-review-git-worktree-directory (plist-get review :clone) id))))
         (review (plist-put (copy-sequence review) :worktree worktree))
         (choice (completing-read
                  (format "#%s: the review worktree %s is missing. %s"
                          id (abbreviate-file-name worktree)
                          (format-prompt "Restore it or finish the review" "Restore"))
                  '("Restore" "Finish") nil t nil nil "Restore")))
    (if (equal choice "Finish")
        (pr-review-finish-review review)
      (let ((restored (condition-case err
                          (pr-review-git-restore (plist-get review :git-dir))
                        (pr-review-git-error
                         (user-error "#%s: cannot restore the review worktree: git %s: %s"
                                     id (string-join (plist-get (cdr err) :args) " ")
                                     (string-trim (plist-get (cdr err) :err)))))))
        (pr-review-magit-show restored)
        (message "#%s: the review worktree %s is restored, with its reviewed hunks and notes"
                 id (abbreviate-file-name (directory-file-name restored)))))))

;;;; Notes from source files and under the code

(defun pr-review--source-note-source (worktree)
  "Return (ORIGIN . DATA) for a note on this source file of WORKTREE.
With an active region the origin is `source-region', else
`source-line'.  See those methods of `pr-review-notes-location'."
  (unless (and buffer-file-name (file-in-directory-p buffer-file-name worktree))
    (user-error "Write a note from the review status buffer or a file of the review worktree"))
  (let* ((file (file-relative-name buffer-file-name worktree))
         (status (pr-review-git-file-status worktree file))
         (region (use-region-p))
         (start (if region (region-beginning) (point)))
         (end (if region (region-end) (point))))
    (cons (if region 'source-region 'source-line)
          (list :file file
                :old-file (cdr status)
                :status (car status)
                :first-line (line-number-at-pos start t)
                :last-line (line-number-at-pos end t)
                :end-bol (and region (save-excursion (goto-char end) (bolp)))))))

(defun pr-review--source-note-at-point (git-dir)
  "Return the id of the unsent note shown under the code at point, or nil.
GIT-DIR is the git directory of the review.  Notes show under the code
only when `pr-review-show-notes-under-code' is non-nil.  When several
notes are shown on the line at point, ask which."
  (let ((ids (pr-review-notes-ids-at-line)))
    (if (cdr ids)
        (let ((choices (mapcar (lambda (id)
                                 (let ((note (pr-review-notes-get git-dir id)))
                                   (cons (pr-review--note-label note) id)))
                               ids)))
          (cdr (assoc (completing-read "Note: " choices nil t) choices)))
      (car ids))))

(defvar-local pr-review--source-git-dir nil
  "Git directory of the review worktree of this source buffer, once known.")

(defun pr-review--source-buffer-git-dir ()
  "Return the git directory of the review worktree of this source buffer, or nil."
  (or pr-review--source-git-dir
      (setq pr-review--source-git-dir
            (plist-get (pr-review-git-review-worktree) :git-dir))))

(defun pr-review--draw-source-notes ()
  "Show the new-side notes of this source file under their lines.
They are the notes of `pr-review-notes-under-code'.
Do it only when `pr-review-show-notes-under-code' is non-nil; else
remove what was shown."
  (pr-review-notes-clear-overlays)
  (when-let* ((_ pr-review-show-notes-under-code)
              (_ pr-review-source-mode)
              (_ buffer-file-name)
              (git-dir (pr-review--source-buffer-git-dir))
              (root (pr-review-git-review-worktree-root default-directory))
              (file (file-relative-name buffer-file-name root)))
    (save-excursion
      (save-restriction
        (widen)
        (let ((count (count-lines (point-min) (point-max))))
          (dolist (note (pr-review-notes-under-code (pr-review-notes-read git-dir)))
            (let ((lines (plist-get note :lines)))
              (when (and lines
                         (eq (plist-get note :side) 'new)
                         (equal (plist-get note :file) file)
                         (<= (car lines) (max count 1)))
                (goto-char (point-min))
                (forward-line (1- (car lines)))
                (let ((start (point)))
                  (forward-line (- (min (cdr lines) count) (car lines)))
                  (pr-review-notes-add-overlays start (line-end-position) note))))))))))

(defun pr-review--source-notes-setup ()
  "Show the notes under the code when `pr-review-source-mode' turns on.
Remove them when it turns off.  On `pr-review-source-mode-hook'."
  (if pr-review-source-mode
      (progn
        ;; A revert replaces the text, so the notes are drawn again after it.
        (add-hook 'after-revert-hook #'pr-review--draw-source-notes nil t)
        (pr-review--draw-source-notes))
    (remove-hook 'after-revert-hook #'pr-review--draw-source-notes t)
    (pr-review-notes-clear-overlays)))

(add-hook 'pr-review-source-mode-hook #'pr-review--source-notes-setup)

(defun pr-review-redraw-notes-under-code (&optional git-dir)
  "Redraw the notes under the code of the review GIT-DIR, or of every review.
It redraws the source buffers of the review worktree and its review
status buffer, with or without `pr-review-show-notes-under-code'.  It is
on `pr-review-notes-change-functions', so every change of a notes file
calls it: a new, edited, deleted, sent or reopened note."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond
       ((bound-and-true-p pr-review-source-mode)
        (when (or (not git-dir)
                  (when-let* ((own (pr-review--source-buffer-git-dir)))
                    (file-equal-p own git-dir)))
          (pr-review--draw-source-notes)))
       ((and (bound-and-true-p pr-review-status-mode)
             (derived-mode-p 'magit-status-mode))
        (when (or (not git-dir)
                  (when-let* ((own (plist-get (pr-review-git-review-worktree) :git-dir)))
                    (file-equal-p own git-dir)))
          (pr-review-magit-draw-notes)))))))

(add-hook 'pr-review-notes-change-functions #'pr-review-redraw-notes-under-code)

(provide 'pr-review)
;;; pr-review.el ends here
