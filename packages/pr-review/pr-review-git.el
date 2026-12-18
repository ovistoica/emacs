;;; pr-review-git.el --- Git side of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; The review worktree, its private refs, the fetch, the open step and the
;; state files.  Plain git only, through `pr-review-git-run'; this module
;; never calls `magit-git-*' and loads without Magit.  Its only buffer is
;; the log, `*pr-review-log*'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'pr-review-host)

(defgroup pr-review nil
  "Review pull requests of a code host in Magit."
  :group 'tools
  :prefix "pr-review-")

(defconst pr-review-git-minimum-version "2.43"
  "The oldest git that pr-review works with.
`git merge-tree' learned `-X' in git 2.43; the refresh needs it.")

(defconst pr-review-git-log-buffer "*pr-review-log*"
  "Name of the buffer that logs every git call and every call to the code host.")

(define-error 'pr-review-git-error "Git failed")

;;;; Log

(defun pr-review-git-log (directory command exit stderr)
  "Log the call of COMMAND in DIRECTORY to `pr-review-git-log-buffer'.
COMMAND is the list of the program and its arguments.  EXIT is the exit
code, or a string that says why the call ended.  STDERR is its error
output."
  (with-current-buffer (get-buffer-create pr-review-git-log-buffer)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (format-time-string "%F %T") " " (abbreviate-file-name directory) "\n"
                "$ " (mapconcat #'shell-quote-argument command " ") "\n")
        (unless (string-empty-p stderr)
          (insert stderr)
          (unless (string-suffix-p "\n" stderr) (insert "\n")))
        (insert (format "[exit %s]\n\n" exit))))))

;;;; Running git

(defun pr-review-git--call (directory in-file args)
  "Run git with ARGS in DIRECTORY, reading IN-FILE (or nothing) as its input.
Return (:exit N :out STRING :err STRING) and log the call."
  (let* ((args (flatten-tree args))
         (default-directory (file-name-as-directory directory))
         (err-file (make-temp-file "pr-review-git-err-"))
         (process-environment (cons "GIT_TERMINAL_PROMPT=0" process-environment)))
    (unwind-protect
        (with-temp-buffer
          (let* ((exit (apply #'process-file "git" in-file (list t err-file) nil args))
                 (err (with-temp-buffer
                        (insert-file-contents err-file)
                        (buffer-string))))
            (pr-review-git-log directory (cons "git" args) exit err)
            (list :exit exit :out (buffer-string) :err err)))
      (delete-file err-file))))

(defun pr-review-git-run (directory &rest args)
  "Run git with ARGS in DIRECTORY and return (:exit N :out STRING :err STRING).
ARGS are flattened, so lists of arguments may be passed.  The command line
and the error output go to the log."
  (pr-review-git--call directory nil args))

(defun pr-review-git-run-with-input (directory input &rest args)
  "Run git with ARGS in DIRECTORY with the string INPUT as its standard input.
Return and log as `pr-review-git-run' does.  INPUT is written as is, with
no coding conversion."
  (let ((in-file (make-temp-file "pr-review-git-in-")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region input nil in-file nil 'silent))
          (pr-review-git--call directory in-file args))
      (delete-file in-file))))

(defun pr-review-git-string (directory &rest args)
  "Run git with ARGS in DIRECTORY and return its output, trimmed.
Signal `pr-review-git-error' when git fails.  Its data is the plist
\(:args ARGS :exit N :err STDERR)."
  (let ((result (apply #'pr-review-git-run directory args)))
    (unless (pr-review-git-result-ok-p result)
      (signal 'pr-review-git-error
              (list :args (flatten-tree args)
                    :exit (plist-get result :exit)
                    :err (plist-get result :err))))
    (string-trim (plist-get result :out))))

(defun pr-review-git-result-ok-p (result)
  "Return non-nil when RESULT, a plist of `pr-review-git-run', exited with 0."
  (eql 0 (plist-get result :exit)))

(defun pr-review-git-success-p (directory &rest args)
  "Run git with ARGS in DIRECTORY and return non-nil when it exits with 0."
  (pr-review-git-result-ok-p (apply #'pr-review-git-run directory args)))

(defun pr-review-git-string-or-nil (directory &rest args)
  "Run git with ARGS in DIRECTORY and return its output, trimmed, or nil.
Nil when git fails; the failure is in the log."
  (let ((result (apply #'pr-review-git-run directory args)))
    (when (pr-review-git-result-ok-p result)
      (string-trim (plist-get result :out)))))

;;;; Version

(defun pr-review-git-version-ok-p (output)
  "Return non-nil when OUTPUT of `git version' names git 2.43 or newer."
  (and (string-match "\\([0-9]+\\(?:\\.[0-9]+\\)+\\)" output)
       (version<= pr-review-git-minimum-version (match-string 1 output))))

(defun pr-review-git-check-version ()
  "Signal a `user-error' when the installed git is older than 2.43."
  (let ((output (condition-case nil
                    (string-trim
                     (plist-get (pr-review-git-run (expand-file-name "~/") "version") :out))
                  (file-missing ""))))
    (unless (pr-review-git-version-ok-p output)
      (user-error "Git %s or newer is needed for pr-review; found %s"
                  pr-review-git-minimum-version
                  (if (string-empty-p output) "no git" output)))))

;;;; State file

(defconst pr-review-git-state-file-name "pr-review.eld"
  "Name of the state file in the git directory of a review worktree.")

(defun pr-review-git-write-state (file state)
  "Write STATE, a plist, to FILE so that `pr-review-git-read-state' reads it."
  (let ((print-length nil)
        (print-level nil)
        (print-circle nil)
        (print-escape-newlines nil)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert ";; -*- mode: lisp-data; coding: utf-8-unix -*-\n")
      (prin1 state (current-buffer))
      (insert "\n"))))

(defconst pr-review-git--old-states '(("OPEN" . open) ("MERGED" . merged) ("DECLINED" . closed))
  "Alist from the string :state of an old `pr-review.eld' to its symbol.
A state file written before states were symbols stores Bitbucket's
strings.")

(defun pr-review-git-read-state (file)
  "Return the plist that FILE holds.
A string :state of an old `pr-review.eld' reads as its symbol; see
`pr-review-git--old-states'."
  (let ((plist (with-temp-buffer
                 (let ((coding-system-for-read 'utf-8-unix))
                   (insert-file-contents file))
                 (read (current-buffer)))))
    (if-let* ((old (and (keywordp (car-safe plist))
                        (assoc (plist-get plist :state) pr-review-git--old-states))))
        (plist-put plist :state (cdr old))
      plist)))

(defun pr-review-git-kind (state)
  "Return the kind of the review whose `pr-review.eld' is STATE.
It is `agent' or `peer', the :kind of STATE.  A review without :kind,
such as one opened before reviews had a kind, is an agent review."
  (if (eq (plist-get state :kind) 'peer) 'peer 'agent))

(defun pr-review-git-peer-review-p (state)
  "Return non-nil when the review whose `pr-review.eld' is STATE is a peer review.
See `pr-review-git-kind'."
  (eq (pr-review-git-kind state) 'peer))

(defun pr-review-git-other-kind (kind)
  "Return the kind that is not KIND: `peer' for `agent', else `agent'."
  (if (eq kind 'peer) 'agent 'peer))

(defun pr-review-git-kind-name (kind)
  "Return the name of KIND for a user: \"Peer review\" or \"Agent review\"."
  (if (eq kind 'peer) "Peer review" "Agent review"))

(defun pr-review-git-dir (worktree)
  "Return the absolute git directory of WORKTREE."
  (file-name-as-directory
   (pr-review-git-string worktree "rev-parse" "--absolute-git-dir")))

(defun pr-review-git-state-file-in (git-dir)
  "Return the name of the state file in the git directory GIT-DIR.
GIT-DIR is the git directory of a review worktree, its admin directory
`<clone>/.git/worktrees/<name>/'."
  (expand-file-name pr-review-git-state-file-name git-dir))

(defun pr-review-git-state-file (worktree)
  "Return the name of the state file of the review worktree WORKTREE."
  (pr-review-git-state-file-in (pr-review-git-dir worktree)))

;;;; Which review worktree is this

(defun pr-review-git--dot-git-dir (directory)
  "Return the git directory that the `.git' file of DIRECTORY names, or nil.
A linked worktree has a `.git' file `gitdir: <path>'; a relative path is
taken from DIRECTORY, as git does.  Nil when `.git' is no such file."
  (let ((file (expand-file-name ".git" directory)))
    (when (and (file-regular-p file) (file-readable-p file))
      (let ((text (with-temp-buffer
                    (insert-file-contents file nil 0 4096)
                    (buffer-string))))
        (when (string-match "\\`gitdir: *\\([^\n]+\\)" text)
          (file-name-as-directory
           (expand-file-name (string-trim (match-string 1 text)) directory)))))))

(defun pr-review-git-review-worktree (&optional directory)
  "Return the review worktree that DIRECTORY is in, or nil.
DIRECTORY defaults to `default-directory'.  The value is the plist
\(:worktree TOP :git-dir GIT-DIR), both directory names: TOP is the top
directory of the worktree, GIT-DIR its git directory, which holds
`pr-review.eld' in a review worktree.  It reads files only and runs no
git, so it is cheap enough for `find-file-hook' and needs no Magit.
Remote directories give nil."
  (let ((directory (or directory default-directory)))
    (unless (file-remote-p directory)
      (when-let* ((root (locate-dominating-file directory ".git"))
                  (git-dir (pr-review-git--dot-git-dir root))
                  ((file-exists-p (pr-review-git-state-file-in git-dir))))
        (list :worktree (file-name-as-directory (expand-file-name root))
              :git-dir git-dir)))))

;;;; Clones

(defun pr-review-git-main-clone-p (directory)
  "Return non-nil when DIRECTORY is a main clone: its `.git' is a directory."
  (file-directory-p (expand-file-name ".git" directory)))

(defun pr-review-git-remotes (clone)
  "Return the remotes of CLONE, an alist from a remote name to its URL.
The order is that of `git remote', sorted by name.  A clone without
remotes gives nil."
  (let ((remotes nil))
    (dolist (line (split-string (or (pr-review-git-string-or-nil
                                     clone "config" "--get-regexp" "^remote\\..*\\.url$")
                                    "")
                                "\n" t))
      (when (string-match "\\`remote\\.\\(.+\\)\\.url \\(.*\\)\\'" line)
        (push (cons (match-string 1 line) (match-string 2 line)) remotes)))
    (sort (nreverse remotes) (lambda (a b) (string< (car a) (car b))))))

(defun pr-review-git-remote-of (state)
  "Return the remote that the review whose `pr-review.eld' is STATE fetches from.
It is its :remote; a review without it, written before it was stored,
fetches from `origin'."
  (or (plist-get state :remote) "origin"))

(defun pr-review-git-fetch-time (clone)
  "Return the time CLONE last fetched (its `FETCH_HEAD'), or nil."
  (file-attribute-modification-time
   (file-attributes (expand-file-name ".git/FETCH_HEAD" clone))))

(defun pr-review-git--admin-worktree (git-dir)
  "Return the worktree directory that the admin directory GIT-DIR records.
Git keeps it in the `gitdir' file as the path of the worktree's `.git'
file.  Return nil when that file is missing."
  (let ((file (expand-file-name "gitdir" git-dir)))
    (when (file-readable-p file)
      (file-name-directory
       (string-trim (with-temp-buffer (insert-file-contents file) (buffer-string)))))))

(defun pr-review-git-reviews (clone)
  "Return the reviews of the main clone CLONE, as a list of plists.
A review is a worktree of CLONE whose git directory
`<CLONE>/.git/worktrees/<name>/' holds `pr-review.eld'.  Each plist has
:state (the plist of `pr-review.eld'), :git-dir, :worktree and :missing,
non-nil when the worktree directory is gone.  A worktree that was moved
where `pr-review-git-repair-moved' finds it is repaired first, so it is
listed at its new place.  The list is sorted by the name of the git
directory."
  (let ((admin (expand-file-name ".git/worktrees" clone)))
    (when (file-directory-p admin)
      (delq nil
            (mapcar
             (lambda (git-dir)
               (let ((git-dir (file-name-as-directory git-dir)))
                 (when (file-exists-p (pr-review-git-state-file-in git-dir))
                   (let ((worktree (pr-review-git--admin-worktree git-dir)))
                     (unless (and worktree (file-directory-p worktree))
                       (setq worktree (or (pr-review-git-repair-moved clone git-dir) worktree)))
                     (list :state (pr-review-git-read-state
                                   (pr-review-git-state-file-in git-dir))
                           :git-dir git-dir
                           :worktree worktree
                           :missing (not (and worktree (file-directory-p worktree))))))))
             (directory-files admin t directory-files-no-dot-files-regexp))))))

(defun pr-review-git-worktree-directory (clone id)
  "Return the review worktree directory of pull request ID in CLONE.
It is `<parent of CLONE>/<CLONE name>-worktrees/review-<ID>'."
  (let ((clone (directory-file-name (expand-file-name clone))))
    (expand-file-name (format "%s-worktrees/review-%s" (file-name-nondirectory clone) id)
                      (file-name-directory clone))))

;;;; Private refs

(defun pr-review-git-ref (id name)
  "Return the private ref NAME of pull request ID, as `refs/pr-review/ID/NAME'."
  (format "refs/pr-review/%s/%s" id name))

(defun pr-review-git--delete-refs (clone id names)
  "Delete the private refs NAMES of pull request ID in CLONE, where they exist."
  (dolist (name names)
    (pr-review-git-run clone "update-ref" "-d" (pr-review-git-ref id name))))

(defun pr-review-git--remove-worktree (clone worktree)
  "Remove the review worktree WORKTREE of CLONE, locked or not, and its files."
  (pr-review-git-run clone "worktree" "unlock" worktree)
  (pr-review-git-run clone "worktree" "remove" "--force" worktree)
  (when (file-exists-p worktree)
    (delete-directory worktree t))
  (pr-review-git-run clone "worktree" "prune"))

;;;; Fetch

(defun pr-review-git--remote-ref (name)
  "Return what to fetch for NAME.
A full commit SHA and a full ref (one that starts with `refs/') are
fetched as they are; any other NAME is a branch, `refs/heads/NAME'."
  (if (or (string-match-p "\\`[0-9a-f]\\{40\\}\\'" name)
          (string-prefix-p "refs/" name))
      name
    (concat "refs/heads/" name)))

(defun pr-review-git-fetch (clone id source destination &optional remote)
  "Fetch SOURCE and DESTINATION of pull request ID into private refs of CLONE.
They land in `refs/pr-review/ID/new-tip' and `new-dest'.  They are
fetched from REMOTE, `origin' when nil.  Each of SOURCE and DESTINATION
is a branch name on REMOTE, a full ref such as `refs/pull/7/head', or a
full commit SHA (for a merged or closed pull request, whose branch may
be gone).  No branch and no remote-tracking ref moves.  A failure
signals `pr-review-git-error' and, as git does, updates neither ref."
  (pr-review-git-string
   clone "fetch" "--quiet" "--no-tags" "--refmap=" (or remote "origin")
   (format "+%s:%s" (pr-review-git--remote-ref source) (pr-review-git-ref id "new-tip"))
   (format "+%s:%s" (pr-review-git--remote-ref destination)
           (pr-review-git-ref id "new-dest"))))

;;;; Open

(defun pr-review-git--new-submodules (worktree base tip)
  "Return the paths of the submodules that TIP adds over BASE, in WORKTREE."
  (let ((added (split-string
                (pr-review-git-string worktree "diff" "--name-only" "-z" "--no-renames"
                                      "--diff-filter=A" base tip)
                "\0" t)))
    (when added
      (delq nil
            (mapcar (lambda (line)
                      (when (string-match "\\`160000 commit [0-9a-f]+\t\\(.*\\)\\'" line)
                        (match-string 1 line)))
                    (split-string
                     (pr-review-git-string worktree "ls-tree" "-r" tip "--" added)
                     "\n" t))))))

(defun pr-review-git-open (state &optional fetch-source fetch-destination)
  "Open the review worktree of the pull request that STATE describes.
STATE is the plist written to `pr-review.eld'.  The step reads its :clone,
:id, :remote (see `pr-review-git-remote-of'), :source and :destination
\(branch names on that remote).  It fetches the two branches into private
refs, without moving a branch or a remote-tracking ref, adds a locked
worktree detached at the merge-base, with the files of the tip and every
change unstaged, and writes STATE.  Return the worktree directory.

FETCH-SOURCE and FETCH-DESTINATION, full SHAs or full refs, replace the
branches in the fetch when given: a merged or closed pull request is
fetched by SHA, since its source branch may be gone or may have moved on.

A failing git call signals `pr-review-git-error'.  Before `worktree add' no
ref of the review moved; after it, the worktree and its refs are removed."
  (let* ((clone (plist-get state :clone))
         (id (plist-get state :id))
         (destination (plist-get state :destination))
         (worktree (pr-review-git-worktree-directory clone id))
         (new-tip (pr-review-git-ref id "new-tip"))
         (new-dest (pr-review-git-ref id "new-dest"))
         tip base worktree-added done)
    (when (file-exists-p worktree)
      (user-error "#%s: the review worktree %s already exists" id worktree))
    (unwind-protect
        (progn
          (pr-review-git-fetch clone id (or fetch-source (plist-get state :source))
                               (or fetch-destination destination)
                               (pr-review-git-remote-of state))
          (setq tip (pr-review-git-string clone "rev-parse" "--verify"
                                          (concat new-tip "^{commit}")))
          (setq base (or (pr-review-git-string-or-nil clone "merge-base" new-dest tip)
                         (user-error "#%s: %s shares no history with the pull request"
                                     id destination)))
          (setq worktree-added t)
          (pr-review-git-string clone "worktree" "add" "--quiet" "--detach" worktree tip)
          (pr-review-git-string clone "worktree" "lock" "--reason"
                                (format "pr-review #%s" id) worktree)
          (pr-review-git-string worktree "reset" "--quiet" "-N" base)
          (when-let* ((submodules (pr-review-git--new-submodules worktree base tip)))
            (pr-review-git-string worktree "update-index" "--force-remove" "--" submodules))
          (pr-review-git-string clone "update-ref" (pr-review-git-ref id "tip") tip)
          (pr-review-git-string clone "update-ref" (pr-review-git-ref id "dest")
                                (pr-review-git-string clone "rev-parse" "--verify" new-dest))
          (pr-review-git-string clone "update-ref" (pr-review-git-ref id "base") base)
          (pr-review-git-write-state (pr-review-git-state-file worktree) state)
          (setq done t)
          worktree)
      (pr-review-git--delete-refs clone id '("new-tip" "new-dest"))
      (when (and worktree-added (not done))
        (pr-review-git--remove-worktree clone worktree)
        (pr-review-git--delete-refs clone id '("tip" "dest" "base"))))))

;;;; Refresh

;; The refresh of the spec, steps 0 to 8.  `pr-review-git-refresh' runs the
;; guard of local edits and steps 1 to 4; none of them changes a file, an
;; index entry or the refs `tip', `dest' and `base'.  Step 4 writes the
;; marker `:refresh-in-progress' to `pr-review.eld', and
;; `pr-review-git-refresh-apply' runs steps 5 to 8 from it alone, so an
;; interrupted refresh can be completed by calling it again.

(define-error 'pr-review-git-local-edits "The review worktree has local edits")

(define-error 'pr-review-git-refresh-failed "The refresh cannot keep the reviewed hunks")

;; The review notes are carried by `pr-review-notes', which requires this
;; module.  It plugs its functions into the three variables below when it
;; loads; without it, a refresh carries no notes.

(defvar pr-review-git-note-places-function #'ignore
  "Function that returns the places of the notes that a carry changes.
It is called with the git directory of a review worktree and the new
reviewed commit, before the refresh moves anything.  The value is
stored as `:previous-note-places', for undo.  `pr-review-notes' sets
it to `pr-review-notes-places'.")

(defvar pr-review-git-carry-notes-function #'ignore
  "Function that carries the unsent notes of a review to a new reviewed commit.
It is called with the git directory of the review worktree, the
worktree, the new reviewed commit, and the old and the new merge-base.
It returns the part of the refresh report about the notes, such as
`; 2 notes outdated', or nil.  `pr-review-notes' sets it to
`pr-review-notes-carry-report'.")

(defvar pr-review-git-restore-note-places-function #'ignore
  "Function that puts the notes of a review back to their stored places.
It is called with the git directory of the review worktree and the
places of `pr-review-git-note-places-function'.  `pr-review-notes' sets
it to `pr-review-notes-restore-places'.")

(defun pr-review-git--note-places (worktree tip)
  "Return the places of the notes of WORKTREE that a carry to TIP changes.
See `pr-review-git-note-places-function'."
  (funcall pr-review-git-note-places-function (pr-review-git-dir worktree) tip))

(defun pr-review-git--carry-notes (worktree tip base1 base2)
  "Carry the unsent notes of WORKTREE to the reviewed commit TIP.
BASE1 and BASE2 are the old and the new merge-base.  See
`pr-review-git-carry-notes-function'.  Return the part of the report
about the notes, or the empty string."
  (or (funcall pr-review-git-carry-notes-function
               (pr-review-git-dir worktree) worktree tip base1 base2)
      ""))

(defun pr-review-git--restore-note-places (worktree places)
  "Put the notes of WORKTREE back to PLACES.
See `pr-review-git-restore-note-places-function'."
  (funcall pr-review-git-restore-note-places-function (pr-review-git-dir worktree) places))

(defconst pr-review-git-fact-keys
  '(:title :author :description :state :source :destination)
  "Keys of the facts of a pull request that `pr-review.eld' stores.")

(defun pr-review-git--plist-put (plist &rest pairs)
  "Return a copy of PLIST with the keys and values of PAIRS set."
  (let ((result (copy-sequence plist)))
    (while pairs
      (setq result (plist-put result (pop pairs) (pop pairs))))
    result))

(defun pr-review-git-plist-remove (plist &rest keys)
  "Return a copy of PLIST without KEYS.  PLIST does not change."
  (let (result)
    (while plist
      (unless (memq (car plist) keys)
        (setq result (cons (cadr plist) (cons (car plist) result))))
      (setq plist (cddr plist)))
    (nreverse result)))

(defun pr-review-git--facts (facts)
  "Return the part of FACTS that `pr-review.eld' stores, as a list of pairs.
See `pr-review-git-fact-keys'."
  (mapcan (lambda (key)
            (when (plist-member facts key)
              (list key (plist-get facts key))))
          pr-review-git-fact-keys))

(defun pr-review-git--paths (directory &rest args)
  "Run git with ARGS in DIRECTORY and return its NUL-separated output as a list."
  (split-string (apply #'pr-review-git-string directory args) "\0" t))

(defun pr-review-git--commit (clone id name)
  "Return the commit of the private ref NAME of pull request ID in CLONE."
  (pr-review-git-string clone "rev-parse" "--verify"
                        (concat (pr-review-git-ref id name) "^{commit}")))

(defun pr-review-git--tip (worktree)
  "Return the reviewed commit of the review worktree WORKTREE."
  (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
    (pr-review-git--commit worktree (plist-get state :id) "tip")))

(defun pr-review-git--restore (directory source paths)
  "In DIRECTORY, make the files of PATHS those of the commit SOURCE.
A path that SOURCE lacks is removed.  The index does not change."
  (while paths
    (pr-review-git-string directory "--literal-pathspecs" "restore"
                          (concat "--source=" source) "--worktree" "--no-overlay" "--"
                          (seq-take paths 500))
    (setq paths (nthcdr 500 paths))))

(defun pr-review-git-add-untracked (worktree)
  "Mark every untracked file of WORKTREE as intent-to-add."
  (when-let* ((files (pr-review-git--paths worktree "ls-files" "-z" "--others"
                                           "--exclude-standard")))
    (pr-review-git-string worktree "--literal-pathspecs" "add" "-N" "--" files)))

(defun pr-review-git-local-edits (worktree)
  "Return the files of WORKTREE that differ from its reviewed commit, or nil.
Untracked files are marked intent-to-add first, so a stray new file
counts.  Submodules are ignored."
  (let ((tip (pr-review-git--tip worktree)))
    (pr-review-git-add-untracked worktree)
    (unless (pr-review-git-success-p worktree "diff" "--quiet" "--ignore-submodules" tip "--")
      (pr-review-git--paths worktree "diff" "--name-only" "-z" "--ignore-submodules"
                            tip "--"))))

(defun pr-review-git-discard-local-edits (worktree)
  "Put the files of WORKTREE back to its reviewed commit.
Changed and deleted files are restored, and stray new files removed.
The index does not change, so reviewed hunks stay."
  (let ((tip (pr-review-git--tip worktree)))
    (pr-review-git-add-untracked worktree)
    (pr-review-git--restore worktree tip
                            (pr-review-git--paths worktree "diff" "--name-only" "-z"
                                                  "--ignore-submodules" tip "--"))))

(defun pr-review-git--merge-tree (directory ours-p b1 b2 tree)
  "Merge TREE onto B2 from the merge-base B1 in DIRECTORY, without touching it.
With OURS-P, settle content conflicts with the lines of B2 (`-X ours').
Return (:exit N :tree TREE :paths CONFLICTED-PATHS)."
  (let* ((result (pr-review-git-run directory "merge-tree" "--write-tree" "--name-only"
                                    "--no-messages" "-z" (and ours-p '("-X" "ours"))
                                    (concat "--merge-base=" b1) b2 tree))
         (out (split-string (plist-get result :out) "\0" t)))
    (list :exit (plist-get result :exit)
          :err (plist-get result :err)
          :tree (car out)
          :paths (sort (delete-dups (cdr out)) #'string<))))

(defun pr-review-git--take-entries (directory tree source paths)
  "Return TREE with the entries of PATHS taken from SOURCE, in DIRECTORY.
A path that SOURCE lacks gets no entry.  A temporary index is used."
  (let ((index (make-temp-name (expand-file-name "pr-review-index-"
                                                 temporary-file-directory))))
    (unwind-protect
        (let ((process-environment (cons (concat "GIT_INDEX_FILE=" index)
                                         process-environment)))
          (pr-review-git-string directory "read-tree" tree)
          (pr-review-git-string directory "--literal-pathspecs" "reset" "-q" "--no-refresh"
                                source "--" paths)
          (pr-review-git-string directory "write-tree"))
      (when (file-exists-p index)
        (delete-file index)))))

(defun pr-review-git-carry-reviewed (directory b1 b2 i1)
  "Carry the reviewed tree I1 from the merge-base B1 to B2, in DIRECTORY.
I1 is B1 plus the reviewed hunks.  A reviewed hunk whose lines the
destination branch changed takes the lines of B2, and a path that the
merge cannot settle (a modify/delete, a rename on both sides, a binary
or mode conflict) takes its entry of B2, or none.  Those changes are
unreviewed again.  Return (:new TREE :sent-back PATHS): the new index
tree, and the paths whose reviewed hunks collide with the destination
branch.  Signal `pr-review-git-error' when the merge fails."
  (let* ((merge (pr-review-git--merge-tree directory t b1 b2 i1))
         (exit (plist-get merge :exit)))
    (unless (memq exit '(0 1))
      (signal 'pr-review-git-error
              (list :args (list "merge-tree" b1 b2 i1) :exit exit :err (plist-get merge :err))))
    (list :new (if (eql exit 1)
                   (pr-review-git--take-entries directory (plist-get merge :tree) b2
                                                (plist-get merge :paths))
                 (plist-get merge :tree))
          :sent-back (let ((plain (pr-review-git--merge-tree directory nil b1 b2 i1)))
                       (when (eql (plist-get plain :exit) 1)
                         (pr-review-git--existing-paths directory (list b1 b2 i1)
                                                        (plist-get plain :paths)))))))

(defun pr-review-git--existing-paths (directory trees paths)
  "Return the PATHS that one of TREES has, in DIRECTORY, sorted.
A type conflict makes the tree merge list a made-up `PATH~SIDE' too."
  (when paths
    (let ((found (mapcan (lambda (tree)
                           (pr-review-git--paths directory "--literal-pathspecs" "ls-tree"
                                                 "-r" "-z" "--name-only" tree "--" paths))
                         trees)))
      (sort (seq-filter (lambda (path) (member path found)) paths) #'string<))))

(defun pr-review-git--patch-ids (directory range)
  "Return the patch ids of the commits of RANGE in DIRECTORY, one per commit.
Merges are left out.  Renames are detected, so a rebased commit that
renames a file the destination branch changed keeps its patch id."
  (let ((check (lambda (result args)
                 (unless (pr-review-git-result-ok-p result)
                   (signal 'pr-review-git-error (list :args args
                                                      :exit (plist-get result :exit)
                                                      :err (plist-get result :err))))
                 (plist-get result :out))))
    (let* ((log (funcall check (pr-review-git-run directory "log" "-p" "-M" "--no-merges"
                                                  "--no-color" "--format=commit %H" range)
                         (list "log" range)))
           ;; `patch-id' hashes the similarity of a rename, which the
           ;; destination branch changes when it changed the renamed file.
           (patches (replace-regexp-in-string "^\\(?:dis\\)?similarity index [0-9]+%\n" ""
                                              log t t))
           (ids (funcall check (pr-review-git-run-with-input directory patches
                                                             "patch-id" "--stable")
                         '("patch-id" "--stable"))))
      (mapcar (lambda (line) (car (split-string line " ")))
              (split-string ids "\n" t)))))

(defun pr-review-git--counts (directory t1 b1 t2 b2)
  "Return (:commits N :files M) of a refresh from T1, B1 to T2, B2, in DIRECTORY.
N counts the commits of B2..T2 whose change no commit of B1..T1 has (by
patch id), so a rebase or the commits of the destination branch add
nothing.  M counts the files of the interdiff: T1 carried to B2, against
T2."
  (let* ((carried (pr-review-git--merge-tree directory nil b1 b2 t1))
         (from (if (memq (plist-get carried :exit) '(0 1)) (plist-get carried :tree) t1))
         (old (pr-review-git--patch-ids directory (concat b1 ".." t1))))
    (list :commits (seq-count (lambda (id) (not (member id old)))
                              (pr-review-git--patch-ids directory (concat b2 ".." t2)))
          :files (length (pr-review-git--paths directory "diff" "--name-only" "-z" "-M"
                                               from t2)))))

(defun pr-review-git-refresh-report (inputs)
  "Return the one-line report of a refresh from INPUTS, a plist.
For an up-to-date pull request INPUTS has :id, :up-to-date t, :state
and :host, the code host that names the state (see
`pr-review-host-state-name'), `bitbucket' when nil.  Else it has :id,
:commits and :files (the counts), :sent-back (the files whose reviewed
hunks went back to unstaged because of the destination branch),
:destination and :old-destination (branch names).  Parts with nothing
to say are left out."
  (let ((id (plist-get inputs :id)))
    (if (plist-get inputs :up-to-date)
        (let ((state (plist-get inputs :state)))
          (if (memq state '(nil open))
              (format "#%s is up to date" id)
            (format "#%s is %s and up to date" id
                    (pr-review-host-state-name (pr-review-host-of inputs) state))))
      (let* ((commits (or (plist-get inputs :commits) 0))
             (files (or (plist-get inputs :files) 0))
             (sent-back (plist-get inputs :sent-back))
             (destination (plist-get inputs :destination))
             (old (plist-get inputs :old-destination))
             (parts
              (delq nil
                    (list
                     (when (> commits 0)
                       (format "%d new commit%s" commits (if (= commits 1) "" "s")))
                     (when (> files 0)
                       (format "%d file%s changed" files (if (= files 1) "" "s")))
                     (when sent-back
                       (format "reviewed hunks back to unstaged because of %s: %s"
                               destination (string-join sent-back ", ")))
                     (when (and old (not (equal old destination)))
                       (format "destination changed: %s → %s" old destination))))))
        (format "#%s refreshed: %s" id
                (if parts (string-join parts "; ") "no new changes"))))))

(defun pr-review-git--last-refresh (report)
  "Return the value of `:last-refresh' for REPORT, made now."
  (list :time (format-time-string "%FT%T%z") :report report))

(defun pr-review-git-refresh (worktree facts)
  "Refresh the review worktree WORKTREE to the newest version of its pull request.
FACTS is the facts plist of the pull request read again from its code
host (see `pr-review-host-pull-request').  Its :source and :destination
are fetched from the :remote of the review (see
`pr-review-git-remote-of'); :fetch-source and :fetch-destination, full
SHAs or full refs, replace them in the fetch when present.  The keys
of `pr-review-git-fact-keys' are stored in `pr-review.eld'.

Reviewed hunks stay staged, only new changes are unstaged, and changes
of the destination branch after a rebase appear in neither list.  Return
a plist with :report, the report text, and either :up-to-date t, or
:changed and :removed (the paths whose files changed or went) and
:mismatch (see `pr-review-git-refresh-check').

Local edits signal `pr-review-git-local-edits' with (:files FILES).  A
failed fetch signals `pr-review-git-error'.  A failed `merge-base' or
tree merge signals `pr-review-git-refresh-failed' with (:error TEXT):
the reviewed hunks cannot be kept, and only a restart goes on.  None of
them changes a file, an index entry or a ref of the review."
  (let* ((state (pr-review-git-read-state (pr-review-git-state-file worktree)))
         (clone (plist-get state :clone))
         (id (plist-get state :id))
         (destination1 (plist-get state :destination))
         (destination2 (or (plist-get facts :destination) destination1))
         (source (or (plist-get facts :source) (plist-get state :source)))
         (t1 (pr-review-git--commit clone id "tip"))
         (b1 (pr-review-git--commit clone id "base"))
         (dest1 (pr-review-git--commit clone id "dest"))
         done)
    (when (plist-get state :refresh-in-progress)
      (user-error "#%s: the last refresh was interrupted" id))
    ;; Step 0: the files must be those of T1.
    (when-let* ((files (pr-review-git-local-edits worktree)))
      (signal 'pr-review-git-local-edits (list :files files)))
    (unwind-protect
        (progn
          ;; Step 1: fetch.
          (pr-review-git-fetch clone id
                               (or (plist-get facts :fetch-source) source)
                               (or (plist-get facts :fetch-destination) destination2)
                               (pr-review-git-remote-of state))
          (let* ((t2 (pr-review-git--commit clone id "new-tip"))
                 (dest2 (pr-review-git--commit clone id "new-dest"))
                 (b2 (or (pr-review-git-string-or-nil clone "merge-base" dest2 t2)
                         (signal 'pr-review-git-refresh-failed
                                 (list :error (format "%s shares no history with the pull request"
                                                      destination2))))))
            (if (and (equal t1 t2) (equal b1 b2))
                (let ((report (pr-review-git-refresh-report
                               (list :id id :up-to-date t
                                     :state (or (plist-get facts :state)
                                                (plist-get state :state))
                                     :host (pr-review-host-of state)))))
                  (pr-review-git-write-state
                   (pr-review-git-state-file worktree)
                   (apply #'pr-review-git--plist-put state
                          :last-refresh (pr-review-git--last-refresh report)
                          (pr-review-git--facts facts)))
                  (list :report report :up-to-date t))
              ;; Step 2: the tree merge.
              (let* ((i1 (pr-review-git-string worktree "write-tree"))
                     (carried
                      (if (equal b1 b2)
                          (list :new i1)
                        (condition-case err
                            (pr-review-git-carry-reviewed worktree b1 b2 i1)
                          (pr-review-git-error
                           (signal 'pr-review-git-refresh-failed
                                   (list :error
                                         (format "the tree merge failed: %s"
                                                 (string-trim
                                                  (or (plist-get (cdr err) :err) "")))))))))
                     (counts (pr-review-git--counts clone t1 b1 t2 b2))
                     (report (pr-review-git-refresh-report
                              (list :id id
                                    :commits (plist-get counts :commits)
                                    :files (plist-get counts :files)
                                    :sent-back (plist-get carried :sent-back)
                                    :destination destination2
                                    :old-destination destination1))))
                ;; Step 3: record the reviewed state, the undo point.
                (pr-review-git-string
                 clone "update-ref" (pr-review-git-ref id "reviewed")
                 (pr-review-git-string
                  clone "-c" "user.name=pr-review" "-c" "user.email=pr-review@localhost"
                  "commit-tree" i1 "-p" b1 "-p" t1
                  "-m" (format "pr-review %s: reviewed state before a refresh" id)))
                ;; Step 4: the marker.
                (pr-review-git-write-state
                 (pr-review-git-state-file worktree)
                 (pr-review-git--plist-put
                  state :refresh-in-progress
                  (list :t1 t1 :b1 b1 :dest1 dest1 :destination1 destination1
                        :t2 t2 :b2 b2 :dest2 dest2 :destination2 destination2
                        :new (plist-get carried :new)
                        :facts (pr-review-git--facts facts)
                        :report report)
                  :previous-note-places (pr-review-git--note-places worktree t2)))
                (setq done t)
                (pr-review-git-refresh-apply worktree)))))
      (unless done
        (pr-review-git--delete-refs clone id '("new-tip" "new-dest"))))))

(defun pr-review-git-refresh-apply (worktree)
  "Run steps 5 to 8 of the refresh of WORKTREE from its `:refresh-in-progress'.
Every value comes from the marker in `pr-review.eld', so this completes
an interrupted refresh too.  It never rewrites `refs/pr-review/<id>/reviewed'.
The files move from T1 to T2 (only the paths that differ), `HEAD' to B2,
the index to NEW, new files become intent-to-add again, the refs move,
the transient refs go, the unsent notes are carried to T2 (see
`pr-review-notes-carry'; a note already at T2 stays, and the report
gains `; 2 notes outdated' when notes became outdated), and the marker
is replaced by the facts,
`:previous-destination' and `:last-refresh'.  It runs with `inhibit-quit'.
Return (:report TEXT :changed PATHS :removed PATHS :mismatch PATHS)."
  (let* ((inhibit-quit t)
         (state-file (pr-review-git-state-file worktree))
         (state (pr-review-git-read-state state-file))
         (marker (or (plist-get state :refresh-in-progress)
                     (error "No refresh of %s is in progress" worktree)))
         (clone (plist-get state :clone))
         (id (plist-get state :id))
         (t1 (plist-get marker :t1))
         (t2 (plist-get marker :t2))
         (b2 (plist-get marker :b2))
         (report (plist-get marker :report))
         (changed (pr-review-git--paths worktree "diff" "--no-renames" "--ignore-submodules"
                                        "--name-only" "-z" t1 t2))
         (removed (pr-review-git--paths worktree "diff" "--no-renames" "--ignore-submodules"
                                        "--name-only" "-z" "--diff-filter=D" t1 t2)))
    ;; Step 5: the files.
    (pr-review-git--restore worktree t2 changed)
    ;; Step 6: HEAD and the index.
    (pr-review-git-string worktree "reset" "-q" "--soft" b2)
    (pr-review-git-string worktree "read-tree" "-m" "-i" (plist-get marker :new))
    ;; Step 7: new files intent-to-add again.
    (pr-review-git-add-untracked worktree)
    ;; Step 8: refs and marker.
    (pr-review-git-string clone "update-ref" (pr-review-git-ref id "tip") t2)
    (pr-review-git-string clone "update-ref" (pr-review-git-ref id "dest")
                          (plist-get marker :dest2))
    (pr-review-git-string clone "update-ref" (pr-review-git-ref id "base") b2)
    (pr-review-git--delete-refs clone id '("new-tip" "new-dest"))
    (setq report (concat report
                         (pr-review-git--carry-notes worktree t2 (plist-get marker :b1) b2)))
    (pr-review-git-write-state
     state-file
     (apply #'pr-review-git--plist-put
            (pr-review-git-plist-remove state :refresh-in-progress)
            :previous-destination (list :branch (plist-get marker :destination1)
                                        :commit (plist-get marker :dest1))
            :destination (plist-get marker :destination2)
            :last-refresh (pr-review-git--last-refresh report)
            (plist-get marker :facts)))
    (list :report report :changed changed :removed removed
          :mismatch (pr-review-git-refresh-check worktree))))

(defun pr-review-git-refresh-check (worktree)
  "Return the files of WORKTREE that differ from its reviewed commit, or nil.
After a refresh the files must equal the new tip; submodules are
ignored.  A difference is a bug: it is written to the log with `BUG'."
  (let ((tip (pr-review-git--tip worktree)))
    (unless (pr-review-git-success-p worktree "diff" "--quiet" "--ignore-submodules" tip "--")
      (let ((files (pr-review-git--paths worktree "diff" "--name-only" "-z"
                                         "--ignore-submodules" tip "--")))
        (pr-review-git-log
         worktree '("pr-review" "final check") "BUG"
         (format "BUG: the files differ from the tip %s: %s\n%s"
                 tip (string-join files ", ")
                 (pr-review-git-string worktree "diff" "--stat" "--ignore-submodules"
                                       tip "--")))
        files))))

;;;; Undo and restart

;; Undo puts the review back to `refs/pr-review/<id>/reviewed', the undo
;; point that step 3 of a refresh writes (tree: the old index; parents: the
;; old merge-base and the old tip).  It also undoes a refresh that was cut
;; off after step 4, from its marker.  A restart puts the review on the
;; newest version of its pull request with every change unstaged.

(defun pr-review-git--move-files (worktree source)
  "Make the files of WORKTREE those of the commit SOURCE, submodules aside.
Untracked files are marked intent-to-add first, so a stray new file is
removed.  The index does not change.  Return (:changed PATHS :removed
PATHS): the paths written or removed, and those of them that SOURCE lacks."
  (pr-review-git-add-untracked worktree)
  (let ((paths (pr-review-git--paths worktree "diff" "--no-renames" "--ignore-submodules"
                                     "--name-only" "-z" source "--")))
    (pr-review-git--restore worktree source paths)
    (list :changed paths
          :removed (seq-remove (lambda (path) (file-exists-p (expand-file-name path worktree)))
                               paths))))

(defun pr-review-git-undo-point-p (worktree)
  "Return non-nil when the review of WORKTREE has a refresh to undo.
That is when `refs/pr-review/<id>/reviewed' exists."
  (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
    (pr-review-git-success-p (plist-get state :clone) "rev-parse" "--verify" "--quiet"
                             (concat (pr-review-git-ref (plist-get state :id) "reviewed")
                                     "^{commit}"))))

(defun pr-review-git-undo-refresh (worktree)
  "Put the review of WORKTREE back to the state before its last refresh.
The state comes from `refs/pr-review/<id>/reviewed': the files go back to
the old tip, `HEAD' to the old merge-base, the index to the reviewed
tree, new files become intent-to-add again, and `tip', `base' and `dest'
and the destination branch go back.  The undo point is deleted: one
level only.  The notes that the refresh carried go back to the places
in `:previous-note-places'; notes written since stay as they are.

When `:refresh-in-progress' is present, the refresh was cut off; the old
destination comes from that marker, and local edits are not checked.
Else local edits signal `pr-review-git-local-edits' with (:files FILES)
and change nothing.  Signal a `user-error' when there is no refresh to
undo.  Return (:changed PATHS :removed PATHS), see
`pr-review-git--move-files'."
  (let* ((state-file (pr-review-git-state-file worktree))
         (state (pr-review-git-read-state state-file))
         (marker (plist-get state :refresh-in-progress))
         (clone (plist-get state :clone))
         (id (plist-get state :id))
         (reviewed (pr-review-git-ref id "reviewed"))
         (previous (if marker
                       (list :branch (plist-get marker :destination1)
                             :commit (plist-get marker :dest1))
                     (plist-get state :previous-destination))))
    (unless (pr-review-git-undo-point-p worktree)
      (user-error "#%s: there is no refresh to undo" id))
    (unless marker
      (when-let* ((files (pr-review-git-local-edits worktree)))
        (signal 'pr-review-git-local-edits (list :files files))))
    (let* ((inhibit-quit t)
           (b1 (pr-review-git-string clone "rev-parse" (concat reviewed "^1")))
           (t1 (pr-review-git-string clone "rev-parse" (concat reviewed "^2")))
           (i1 (pr-review-git-string clone "rev-parse" (concat reviewed "^{tree}")))
           (moved (pr-review-git--move-files worktree t1)))
      (pr-review-git-string worktree "reset" "-q" "--soft" b1)
      (pr-review-git-string worktree "read-tree" "-m" "-i" i1)
      (pr-review-git-add-untracked worktree)
      (pr-review-git-string clone "update-ref" (pr-review-git-ref id "tip") t1)
      (pr-review-git-string clone "update-ref" (pr-review-git-ref id "base") b1)
      (when-let* ((dest (plist-get previous :commit)))
        (pr-review-git-string clone "update-ref" (pr-review-git-ref id "dest") dest))
      (pr-review-git--delete-refs clone id '("new-tip" "new-dest" "reviewed"))
      (pr-review-git--restore-note-places worktree (plist-get state :previous-note-places))
      (pr-review-git-write-state
       state-file
       (apply #'pr-review-git--plist-put
              (pr-review-git-plist-remove state :refresh-in-progress :previous-destination
                                          :previous-note-places)
              (when-let* ((branch (plist-get previous :branch)))
                (list :destination branch))))
      moved)))

(defun pr-review-git-missing-refs (worktree)
  "Return the names among `tip', `base' and `dest' whose ref the review lacks.
WORKTREE is the review worktree.  A refresh is not safe without them."
  (let* ((state (pr-review-git-read-state (pr-review-git-state-file worktree)))
         (clone (plist-get state :clone))
         (id (plist-get state :id)))
    (seq-remove (lambda (name)
                  (pr-review-git-success-p clone "rev-parse" "--verify" "--quiet"
                                           (concat (pr-review-git-ref id name) "^{commit}")))
                '("tip" "base" "dest"))))

(defun pr-review-git-restart (worktree &optional facts)
  "Restart the review of WORKTREE on the newest version of its pull request.
Fetch it again, as a refresh does, with FACTS (see `pr-review-git-refresh';
without FACTS, the source and destination of `pr-review.eld').  The files
move to the new tip, `HEAD' to the new merge-base with every change
unstaged, the entries of new submodules are removed, and `tip', `base'
and `dest' move.  A stray new file is removed.  `:refresh-in-progress'
goes; FACTS are stored.  Review notes are kept and carried to the new
tip (see `pr-review-notes-carry'); the undo point is kept.

A failed fetch signals `pr-review-git-error'; a destination that shares
no history with the pull request, a `user-error'.  Return (:report TEXT
:changed PATHS :removed PATHS), see `pr-review-git--move-files'."
  (let* ((state-file (pr-review-git-state-file worktree))
         (state (pr-review-git-read-state state-file))
         (clone (plist-get state :clone))
         (id (plist-get state :id))
         (destination (or (plist-get facts :destination) (plist-get state :destination)))
         (source (or (plist-get facts :source) (plist-get state :source)))
         (b1 (pr-review-git-string-or-nil clone "rev-parse" "--verify" "--quiet"
                                          (concat (pr-review-git-ref id "base") "^{commit}"))))
    (unwind-protect
        (progn
          (pr-review-git-fetch clone id
                               (or (plist-get facts :fetch-source) source)
                               (or (plist-get facts :fetch-destination) destination)
                               (pr-review-git-remote-of state))
          (let* ((t2 (pr-review-git--commit clone id "new-tip"))
                 (dest2 (pr-review-git--commit clone id "new-dest"))
                 (b2 (or (pr-review-git-string-or-nil clone "merge-base" dest2 t2)
                         (user-error "#%s: %s shares no history with the pull request"
                                     id destination)))
                 (inhibit-quit t)
                 (moved (pr-review-git--move-files worktree t2))
                 (report (format "#%s restarted: all hunks are unstaged; review notes are kept"
                                 id)))
            (pr-review-git-string worktree "read-tree" t2)
            (pr-review-git-string worktree "reset" "-q" "-N" b2)
            (when-let* ((submodules (pr-review-git--new-submodules worktree b2 t2)))
              (pr-review-git-string worktree "update-index" "--force-remove" "--" submodules))
            (pr-review-git-string clone "update-ref" (pr-review-git-ref id "tip") t2)
            (pr-review-git-string clone "update-ref" (pr-review-git-ref id "dest") dest2)
            (pr-review-git-string clone "update-ref" (pr-review-git-ref id "base") b2)
            (setq report (concat report (pr-review-git--carry-notes worktree t2 b1 b2)))
            (pr-review-git-write-state
             state-file
             (apply #'pr-review-git--plist-put
                    (pr-review-git-plist-remove state :refresh-in-progress)
                    :destination destination
                    :last-refresh (pr-review-git--last-refresh report)
                    (pr-review-git--facts facts)))
            (append (list :report report) moved)))
      (pr-review-git--delete-refs clone id '("new-tip" "new-dest")))))

;;;; Source buffers and the implementing worktree

(defun pr-review-git-review-worktree-root (directory)
  "Return the top directory of the review worktree that DIRECTORY is in, or nil.
See `pr-review-git-review-worktree'; it runs no git."
  (plist-get (pr-review-git-review-worktree directory) :worktree))

(defun pr-review-git-jira-key (branch)
  "Return the Jira key that BRANCH starts with, such as `CHM-513', or nil."
  (when (string-match "\\`\\([A-Z][A-Z0-9]*-[0-9]+\\)\\(?:[^0-9]\\|\\'\\)" branch)
    (match-string 1 branch)))

(defun pr-review-git-implementing-worktrees (porcelain branch)
  "Return the implementing worktrees of the source BRANCH, as directories.
PORCELAIN is the output of `git worktree list --porcelain'.  Return the
worktrees whose branch is exactly BRANCH.  When there is none, return
the worktrees whose branch starts with the Jira key of BRANCH (`CHM-513'
of `CHM-513-change-report-part-currencies'), in the order git lists
them.  Return nil when none matches."
  (let ((entries
         (mapcar (lambda (record)
                   (let (worktree name)
                     (dolist (line (split-string record "\n" t))
                       (cond ((string-prefix-p "worktree " line)
                              (setq worktree (substring line 9)))
                             ((string-prefix-p "branch refs/heads/" line)
                              (setq name (substring line 18)))))
                     (cons worktree name)))
                 (split-string porcelain "\n\n" t)))
        (key (pr-review-git-jira-key branch)))
    (mapcar #'car
            (or (seq-filter (lambda (entry) (equal (cdr entry) branch)) entries)
                (and key
                     (seq-filter (lambda (entry)
                                   (and (cdr entry)
                                        (equal (pr-review-git-jira-key (cdr entry)) key)))
                                 entries))))))

(defun pr-review-git-implementing-state (implementing commit)
  "Return how the worktree IMPLEMENTING differs from the reviewed COMMIT.
The plist has :ahead, the number of commits of `HEAD' after COMMIT when
`HEAD' contains COMMIT (else 0), and :dirty, non-nil when tracked files
have uncommitted changes.  Untracked files, also inside submodules, do
not count.  Nothing is fetched and `@{u}' is not used."
  (list :ahead (if (pr-review-git-success-p implementing "merge-base" "--is-ancestor"
                                            commit "HEAD")
                   (string-to-number
                    (pr-review-git-string implementing "rev-list" "--count"
                                          (concat commit "..HEAD")))
                 0)
        :dirty (not (string-empty-p
                     (pr-review-git-string implementing "status" "--porcelain"
                                           "--untracked-files=no"
                                           "--ignore-submodules=untracked")))))

;;;; Finish

(defun pr-review-git-finish (git-dir)
  "Remove the review whose git directory is GIT-DIR, and return its worktree.
GIT-DIR is the admin directory `<clone>/.git/worktrees/<name>/', which
holds `pr-review.eld'.  The worktree is removed with `git worktree remove
-f -f' (its index is dirty by design and it is locked), which also
removes GIT-DIR, its notes included; then every `refs/pr-review/<id>/*'
is deleted.  This works also when the worktree directory is gone.
Nothing happens on the code host.  A failing git call signals
`pr-review-git-error'."
  (let* ((git-dir (file-name-as-directory git-dir))
         (state (pr-review-git-read-state
                 (pr-review-git-state-file-in git-dir)))
         (clone (plist-get state :clone))
         (id (plist-get state :id))
         (worktree (pr-review-git--admin-worktree git-dir)))
    (when worktree
      ;; Git finds a missing worktree only by its name without a final slash.
      (pr-review-git-string clone "worktree" "remove" "-f" "-f"
                            (directory-file-name worktree)))
    ;; Without a `gitdir' file git does not know the worktree; its admin
    ;; directory would stay, so remove it here.
    (when (file-exists-p git-dir)
      (delete-directory git-dir t)
      (pr-review-git-run clone "worktree" "prune"))
    (dolist (ref (split-string
                  (pr-review-git-string clone "for-each-ref" "--format=%(refname)"
                                        (format "refs/pr-review/%s/" id))
                  "\n" t))
      (pr-review-git-string clone "update-ref" "-d" ref))
    worktree))

;;;; Status of a file in the pull request

(defun pr-review-git-file-status (worktree file)
  "Return the status of FILE in the diff of the review WORKTREE.
FILE is repository-relative, its path in the worktree.  The diff is
`git diff -M HEAD', from the merge-base to the files, reviewed or not.
The value is (STATUS . OLD-FILE): STATUS is `new', `deleted', `renamed'
or `modified', OLD-FILE the old path of a renamed file, else nil.  A
file that the pull request does not change counts as `modified'."
  (let ((items (split-string (pr-review-git-string worktree "diff" "-M" "--name-status"
                                                   "-z" "HEAD")
                             "\0" t))
        found)
    ;; Each entry is a status, then one path, or two for a rename or copy.
    (while (and items (not found))
      (let ((status (pop items)))
        (if (string-match-p "\\`[RC]" status)
            (let ((old (pop items))
                  (new (pop items)))
              (when (equal new file)
                (setq found (if (string-prefix-p "R" status)
                                (cons 'renamed old)
                              (cons 'new nil)))))
          (when (equal (pop items) file)
            (setq found (cons (pcase (aref status 0) (?A 'new) (?D 'deleted) (_ 'modified))
                              nil))))))
    (or found (cons 'modified nil))))

;;;; Worktree gone or moved

;; After `rm -rf' of a review worktree, its admin directory
;; `<clone>/.git/worktrees/<name>/' survives with the index (the reviewed
;; hunks), `pr-review.eld' and the notes: the lock of the open step keeps
;; `prune' and `gc' from deleting it.  `pr-review-git-restore' brings the
;; directory back from it.  A worktree that was moved is found by
;; `pr-review-git-find-moved-worktree' and repaired.
;;
;; Open check 9 of the spec, where to look for a moved worktree: in
;; `<parent>/<clone name>-worktrees/' (where the open step puts every
;; review worktree) and in `<parent>/' (its siblings), one level deep, for
;; a directory whose `.git' file points at the admin directory.  A deeper
;; search could walk a whole workspace; a worktree moved farther is
;; treated as gone, and Restore or Finish is offered for it.

(defun pr-review-git--points-at-p (directory git-dir)
  "Return non-nil when the `.git' file of DIRECTORY points at GIT-DIR.
GIT-DIR is the admin directory of a worktree.  A relative path in the
`.git' file is taken from DIRECTORY, as git does."
  (when-let* ((named (pr-review-git--dot-git-dir directory)))
    (equal (file-truename named)
           (file-truename (file-name-as-directory git-dir)))))

(defun pr-review-git--subdirectories (directory)
  "Return the directories inside DIRECTORY, or nil when it cannot be read."
  (when (file-accessible-directory-p directory)
    (seq-filter #'file-directory-p
                (directory-files directory t directory-files-no-dot-files-regexp))))

(defun pr-review-git-find-moved-worktree (clone git-dir)
  "Return the directory where the worktree of GIT-DIR was moved, or nil.
CLONE is the main clone and GIT-DIR the admin directory of the review
worktree.  The directories inside `<parent>/<clone name>-worktrees/'
and inside `<parent>/' are looked at, for one whose `.git' file points
at GIT-DIR."
  (let* ((clone (directory-file-name (expand-file-name clone)))
         (parent (file-name-directory clone))
         (worktrees (expand-file-name (concat (file-name-nondirectory clone) "-worktrees")
                                      parent)))
    (when-let* ((found (seq-find (lambda (directory)
                                   (pr-review-git--points-at-p directory git-dir))
                                 (append (pr-review-git--subdirectories worktrees)
                                         (pr-review-git--subdirectories parent)))))
      (file-name-as-directory found))))

(defun pr-review-git-repair-moved (clone git-dir)
  "Repair the worktree of GIT-DIR in CLONE when it was moved, and return it.
The new place is found by `pr-review-git-find-moved-worktree'; then
`git worktree repair <new path>' points the admin directory at it.
Return nil when no new place is found or the repair fails (the failure
is in `*pr-review-log*'): the review is then treated as gone."
  (when-let* ((moved (pr-review-git-find-moved-worktree clone git-dir)))
    (when (pr-review-git-success-p clone "worktree" "repair" (directory-file-name moved))
      moved)))

(defun pr-review-git-restore (git-dir)
  "Restore the deleted worktree of the review whose admin directory is GIT-DIR.
Recreate the worktree directory and its `.git' file pointing at GIT-DIR,
then write the files of the reviewed commit, `refs/pr-review/<id>/tip',
to the working tree only.  The index, so the reviewed hunks, HEAD, the
lock, `pr-review.eld' and the notes are kept.  Return the worktree.

The worktree goes where the admin directory says it was, or, when git
lost that, where the open step puts it.  A gone reviewed commit is a
`user-error', and nothing is created.  A failing git call signals
`pr-review-git-error' and removes the directory again."
  (let* ((git-dir (file-name-as-directory git-dir))
         (state (pr-review-git-read-state
                 (pr-review-git-state-file-in git-dir)))
         (clone (plist-get state :clone))
         (id (plist-get state :id))
         (worktree (file-name-as-directory
                    (or (pr-review-git--admin-worktree git-dir)
                        (pr-review-git-worktree-directory clone id))))
         (tip (pr-review-git-ref id "tip"))
         done)
    (unless (pr-review-git-success-p clone "rev-parse" "--verify" "--quiet"
                                     (concat tip "^{commit}"))
      (user-error "#%s: cannot restore the review worktree: its reviewed commit is gone" id))
    (when (file-exists-p worktree)
      (user-error "#%s: cannot restore the review worktree: %s exists" id worktree))
    (unwind-protect
        (progn
          (make-directory worktree t)
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file (expand-file-name ".git" worktree)
              (insert "gitdir: " (directory-file-name git-dir) "\n")))
          ;; Writes the admin directory's `gitdir' file when git lost it.
          (pr-review-git-string clone "worktree" "repair" (directory-file-name worktree))
          (pr-review-git-string worktree "restore" (concat "--source=" tip) "--worktree"
                                "--" ".")
          (setq done t)
          worktree)
      (unless done
        (delete-directory worktree t)))))

(provide 'pr-review-git)
;;; pr-review-git.el ends here
