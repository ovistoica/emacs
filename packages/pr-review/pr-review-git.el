;;; pr-review-git.el --- Git side of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; The review worktree, its private refs, the fetch, the open step and the
;; state files.  Plain git only, through `pr-review-git-run'; this module
;; never calls `magit-git-*' and loads without Magit.  Its only buffer is
;; the log, `*pr-review-log*'.

;;; Code:

(require 'seq)
(require 'subr-x)

(defgroup pr-review nil
  "Review Bitbucket pull requests in Magit."
  :group 'tools
  :prefix "pr-review-")

(defconst pr-review-git-minimum-version "2.43"
  "The oldest git that pr-review works with.
`git merge-tree' learned `-X' in git 2.43; the refresh needs it.")

(defconst pr-review-git-log-buffer "*pr-review-log*"
  "Name of the buffer that logs every git and `bkt' call.")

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

(defun pr-review-git-run (directory &rest args)
  "Run git with ARGS in DIRECTORY and return (:exit N :out STRING :err STRING).
ARGS are flattened, so lists of arguments may be passed.  The command line
and the error output go to the log."
  (let* ((args (flatten-tree args))
         (default-directory (file-name-as-directory directory))
         (err-file (make-temp-file "pr-review-git-err-"))
         (process-environment (cons "GIT_TERMINAL_PROMPT=0" process-environment)))
    (unwind-protect
        (with-temp-buffer
          (let* ((exit (apply #'process-file "git" nil (list t err-file) nil args))
                 (err (with-temp-buffer
                        (insert-file-contents err-file)
                        (buffer-string))))
            (pr-review-git-log directory (cons "git" args) exit err)
            (list :exit exit :out (buffer-string) :err err)))
      (delete-file err-file))))

(defun pr-review-git-string (directory &rest args)
  "Run git with ARGS in DIRECTORY and return its output, trimmed.
Signal `pr-review-git-error' when git fails.  Its data is the plist
\(:args ARGS :exit N :err STDERR)."
  (let ((result (apply #'pr-review-git-run directory args)))
    (unless (eql (plist-get result :exit) 0)
      (signal 'pr-review-git-error
              (list :args (flatten-tree args)
                    :exit (plist-get result :exit)
                    :err (plist-get result :err))))
    (string-trim (plist-get result :out))))

(defun pr-review-git-success-p (directory &rest args)
  "Run git with ARGS in DIRECTORY and return non-nil when it exits with 0."
  (eql 0 (plist-get (apply #'pr-review-git-run directory args) :exit)))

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

(defun pr-review-git-read-state (file)
  "Return the plist that FILE holds."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (read (current-buffer))))

(defun pr-review-git-dir (worktree)
  "Return the absolute git directory of WORKTREE."
  (file-name-as-directory
   (pr-review-git-string worktree "rev-parse" "--absolute-git-dir")))

(defun pr-review-git-state-file (worktree)
  "Return the name of the state file of the review worktree WORKTREE."
  (expand-file-name pr-review-git-state-file-name (pr-review-git-dir worktree)))

;;;; Clones

(defun pr-review-git-main-clone-p (directory)
  "Return non-nil when DIRECTORY is a main clone: its `.git' is a directory."
  (file-directory-p (expand-file-name ".git" directory)))

(defun pr-review-git-origin-url (clone)
  "Return `remote.origin.url' of CLONE, or nil."
  (let ((result (pr-review-git-run clone "config" "--get" "remote.origin.url")))
    (when (eql 0 (plist-get result :exit))
      (string-trim (plist-get result :out)))))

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
non-nil when the worktree directory is gone.  The list is sorted by the
name of the git directory."
  (let ((admin (expand-file-name ".git/worktrees" clone)))
    (when (file-directory-p admin)
      (delq nil
            (mapcar
             (lambda (git-dir)
               (let ((git-dir (file-name-as-directory git-dir)))
                 (when (file-exists-p (expand-file-name pr-review-git-state-file-name git-dir))
                   (let ((worktree (pr-review-git--admin-worktree git-dir)))
                     (list :state (pr-review-git-read-state
                                   (expand-file-name pr-review-git-state-file-name git-dir))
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

(defun pr-review-git-open (state)
  "Open the review worktree of the pull request that STATE describes.
STATE is the plist written to `pr-review.eld'.  The step reads its :clone,
:id, :source and :destination (branch names on `origin').  It fetches the
two branches into private refs, without moving a branch or a remote-tracking
ref, adds a locked worktree detached at the merge-base, with the files of
the tip and every change unstaged, and writes STATE.  Return the worktree
directory.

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
          (pr-review-git-string
           clone "fetch" "--quiet" "--no-tags" "--refmap=" "origin"
           (format "+refs/heads/%s:%s" (plist-get state :source) new-tip)
           (format "+refs/heads/%s:%s" destination new-dest))
          (setq tip (pr-review-git-string clone "rev-parse" "--verify"
                                          (concat new-tip "^{commit}")))
          (let ((merge-base (pr-review-git-run clone "merge-base" new-dest tip)))
            (unless (eql 0 (plist-get merge-base :exit))
              (user-error "#%s: %s shares no history with the pull request" id destination))
            (setq base (string-trim (plist-get merge-base :out))))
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

(provide 'pr-review-git)
;;; pr-review-git.el ends here
