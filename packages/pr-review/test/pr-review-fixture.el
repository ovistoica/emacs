;;; pr-review-fixture.el --- Git fixture for pr-review tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Builds, in a temp directory, the repositories of a pull request as
;; `prototypes/03-refresh/setup-case.sh' does, with local file remotes only:
;;
;;   origin.git   bare; plays Bitbucket
;;   agent/       the agent's clone; it pushes `main' and `feature/the-pr'
;;   repo/        the reviewer's clone, cloned after the push
;;
;; Base files on `main': edited.txt (60 lines), other.txt (45), deleted.txt
;; (20), renamed-old.txt (30), main-touch.txt (10).  The pull request has two
;; commits.  Commit 1 changes lines 5 and 30 of edited.txt, adds new-file.txt,
;; deletes deleted.txt, and renames renamed-old.txt to renamed-new.txt with
;; line 15 changed.  Commit 2 changes line 50 of edited.txt, lines 10 and 20
;; of other.txt, and adds new-unreviewed.txt.
;;
;; Git runs with `pr-review-fixture-environment', so the user's git
;; configuration and hooks never apply.  Wrap test bodies in
;; `pr-review-fixture-with-environment'.

;;; Code:

(require 'subr-x)

(defvar pr-review-background-check)

;; Tests never ask Bitbucket: a new review status buffer would start
;; `bkt' in the background.  The tests of that check turn it on.
(setq pr-review-background-check nil)

(defvar lsp-session-file)

;; Tests never write the user's `.lsp-session-v1': visiting a review file
;; and finishing a review change the LSP session when lsp-mode is loaded.
;; Set before lsp-mode loads, so its `defcustom' keeps this value.
(setq lsp-session-file
      (expand-file-name "lsp-session-v1" (make-temp-file "pr-review-lsp-" t)))

(defconst pr-review-fixture-environment
  '("GIT_CONFIG_GLOBAL=/dev/null"
    "GIT_CONFIG_NOSYSTEM=1"
    "GIT_AUTHOR_NAME=agent"
    "GIT_AUTHOR_EMAIL=agent@example.com"
    "GIT_COMMITTER_NAME=agent"
    "GIT_COMMITTER_EMAIL=agent@example.com"
    "GIT_TERMINAL_PROMPT=0")
  "Environment entries that isolate fixture git calls from the user's config.")

(defmacro pr-review-fixture-with-environment (&rest body)
  "Run BODY with `pr-review-fixture-environment' in `process-environment'."
  (declare (indent 0) (debug t))
  `(let ((process-environment (append pr-review-fixture-environment
                                      process-environment)))
     ,@body))

(defconst pr-review-fixture-source "feature/the-pr"
  "Source branch of the fixture pull request.")

(defconst pr-review-fixture-id 1
  "Id of the fixture pull request.")

(defun pr-review-fixture-git (directory &rest args)
  "Run git with ARGS in DIRECTORY and return its output, trimmed.
Signal an error with the output when git fails."
  (pr-review-fixture-with-environment
    (with-temp-buffer
      (let* ((default-directory (file-name-as-directory directory))
             (exit (apply #'process-file "git" nil t nil (flatten-tree args))))
        (unless (eql exit 0)
          (error "Fixture: git %s failed in %s: %s"
                 (string-join (flatten-tree args) " ") directory (buffer-string)))
        (string-trim (buffer-string))))))

(defun pr-review-fixture-git-ok-p ()
  "Return non-nil when the installed git is 2.43 or newer."
  (let ((output (with-temp-buffer
                  (process-file "git" nil t nil "version")
                  (buffer-string))))
    (and (string-match "\\([0-9]+\\(?:\\.[0-9]+\\)+\\)" output)
         (version<= "2.43" (match-string 1 output)))))

(defun pr-review-fixture-write-lines (file count prefix)
  "Write COUNT lines `PREFIX line N' to FILE."
  (with-temp-file file
    (dotimes (i count)
      (insert (format "%s line %d\n" prefix (1+ i))))))

(defun pr-review-fixture-change-line (file prefix number suffix)
  "In FILE, make the line `PREFIX line NUMBER ...' read `PREFIX line NUMBER SUFFIX'."
  (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
    (with-temp-file file
      (insert (replace-regexp-in-string
               (format "^%s line %d\\( .*\\)?$" (regexp-quote prefix) number)
               (format "%s line %d %s" prefix number suffix)
               text t t)))))

(defun pr-review-fixture-replace-line (file old new)
  "In FILE, replace the whole line OLD with NEW."
  (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
    (with-temp-file file
      (insert (replace-regexp-in-string (concat "^" (regexp-quote old) "$") new text t t)))))

(defun pr-review-fixture-create ()
  "Build the fixture repositories and return a plist that describes them.
The plist has :root, :origin, :agent and :clone (directories), :source
and :destination (branch names) and :id."
  (let* ((root (file-name-as-directory (make-temp-file "pr-review-fixture-" t)))
         (origin (expand-file-name "origin.git" root))
         (agent (expand-file-name "agent" root))
         (clone (expand-file-name "repo" root))
         (file (lambda (name) (expand-file-name name agent)))
         (git (lambda (&rest args) (apply #'pr-review-fixture-git agent args))))
    (pr-review-fixture-git root "init" "-q" "--bare" "-b" "main" origin)
    (pr-review-fixture-git root "clone" "-q" origin agent)
    (funcall git "checkout" "-q" "-B" "main")
    ;; main: the base
    (pr-review-fixture-write-lines (funcall file "edited.txt") 60 "edited")
    (pr-review-fixture-write-lines (funcall file "other.txt") 45 "other")
    (pr-review-fixture-write-lines (funcall file "deleted.txt") 20 "deleted")
    (pr-review-fixture-write-lines (funcall file "renamed-old.txt") 30 "renamed")
    (pr-review-fixture-write-lines (funcall file "main-touch.txt") 10 "main")
    (funcall git "add" "-A")
    (funcall git "commit" "-q" "-m" "main: base")
    (funcall git "push" "-q" "origin" "main")
    ;; the pull request, commit 1
    (funcall git "checkout" "-q" "-b" pr-review-fixture-source)
    (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 5 "CHANGED BY PR")
    (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 30 "CHANGED BY PR")
    (pr-review-fixture-write-lines (funcall file "new-file.txt") 12 "new")
    (funcall git "rm" "-q" "deleted.txt")
    (funcall git "mv" "renamed-old.txt" "renamed-new.txt")
    (pr-review-fixture-change-line (funcall file "renamed-new.txt") "renamed" 15
                                   "CHANGED BY PR")
    (funcall git "add" "-A")
    (funcall git "commit" "-q" "-m" "pr: the part that gets reviewed")
    ;; the pull request, commit 2
    (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 50 "CHANGED BY PR")
    (pr-review-fixture-change-line (funcall file "other.txt") "other" 10 "CHANGED BY PR")
    (pr-review-fixture-change-line (funcall file "other.txt") "other" 20 "CHANGED BY PR")
    (pr-review-fixture-write-lines (funcall file "new-unreviewed.txt") 8 "unreviewed")
    (funcall git "add" "-A")
    (funcall git "commit" "-q" "-m" "pr: the part that stays unreviewed")
    (funcall git "push" "-q" "origin" pr-review-fixture-source)
    ;; the reviewer's clone
    (pr-review-fixture-git root "clone" "-q" origin clone)
    (list :root root :origin origin :agent agent :clone clone
          :source pr-review-fixture-source :destination "main"
          :id pr-review-fixture-id)))

(defun pr-review-fixture-state (fixture &rest fields)
  "Return the state plist that opens FIXTURE's review, with FIELDS replaced."
  (let ((state (list :link (pr-review-fixture-link fixture)
                     :workspace "fixture" :repo "repo" :id (plist-get fixture :id)
                     :clone (plist-get fixture :clone)
                     :source (plist-get fixture :source)
                     :destination (plist-get fixture :destination)
                     :title "The fixture pull request" :author "Agent"
                     :description "Changes." :state "OPEN")))
    (while fields
      (setq state (plist-put state (pop fields) (pop fields))))
    state))

(declare-function pr-review-git-open "pr-review-git" (state))

(defun pr-review-fixture-open-reviewed (fixture)
  "Open FIXTURE's review with the real open step, then review part of it.
Reviewed (staged): the hunks of lines 5 and 30 of edited.txt, the new
file new-file.txt, the deletion of deleted.txt and the rename of
renamed-old.txt with its edit, which is all of the pull request's first
commit.  Not reviewed: line 50 of edited.txt, other.txt and
new-unreviewed.txt.  Return the review worktree."
  (require 'pr-review-git)
  (let* ((worktree (pr-review-git-open (pr-review-fixture-state fixture)))
         (git (lambda (&rest args) (apply #'pr-review-fixture-git worktree args))))
    (funcall git "read-tree" (concat (pr-review-fixture-git
                                      (plist-get fixture :clone) "rev-parse"
                                      (format "refs/pr-review/%s/tip"
                                              (plist-get fixture :id)))
                                     "~1"))
    (ignore-errors (funcall git "update-index" "-q" "--refresh"))
    (funcall git "add" "-N" "new-unreviewed.txt")
    worktree))

(defconst pr-review-fixture-cases
  '(commit-on-top squash-amend rebase-clean rebase-conflict reviewed-hunk-changed
    reviewed-file-deleted rebase-and-fix local-edit)
  "The refresh cases of `prototypes/03-refresh/setup-case.sh'.")

(defun pr-review-fixture--main-moves-clean (agent)
  "In AGENT, move `main' on in five files, one the file the pull request renames."
  (let ((file (lambda (name) (expand-file-name name agent)))
        (git (lambda (&rest args) (apply #'pr-review-fixture-git agent args))))
    (funcall git "checkout" "-q" "main")
    (pr-review-fixture-change-line (funcall file "main-touch.txt") "main" 3 "CHANGED ON MAIN")
    (pr-review-fixture-write-lines (funcall file "main-only.txt") 4 "main-only")
    (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 40 "CHANGED ON MAIN")
    (pr-review-fixture-change-line (funcall file "other.txt") "other" 35 "CHANGED ON MAIN")
    (pr-review-fixture-change-line (funcall file "renamed-old.txt") "renamed" 25
                                   "CHANGED ON MAIN")
    (funcall git "add" "-A")
    (funcall git "commit" "-q" "-m" "main: moves on")
    (funcall git "push" "-q" "origin" "main")
    (funcall git "checkout" "-q" pr-review-fixture-source)))

(defun pr-review-fixture--v2-changes (agent)
  "In AGENT, make the extra changes of version 2: two new hunks and a new file."
  (let ((file (lambda (name) (expand-file-name name agent))))
    (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 15 "ADDED IN V2")
    (pr-review-fixture-change-line (funcall file "other.txt") "other" 30 "ADDED IN V2")
    (pr-review-fixture-write-lines (funcall file "added-later.txt") 6 "later")))

(defun pr-review-fixture-agent-push (fixture case)
  "Let the agent of FIXTURE push version 2 of the pull request, as in CASE.
CASE is a symbol of `pr-review-fixture-cases'.  `local-edit' pushes as
`commit-on-top'; the test types the reviewer's line itself."
  (let* ((agent (plist-get fixture :agent))
         (file (lambda (name) (expand-file-name name agent)))
         (git (lambda (&rest args) (apply #'pr-review-fixture-git agent args)))
         (source pr-review-fixture-source))
    (pcase case
      ((or 'commit-on-top 'local-edit)
       (pr-review-fixture--v2-changes agent)
       (funcall git "add" "-A")
       (funcall git "commit" "-q" "-m" "pr: v2, a commit on top")
       (funcall git "push" "-q" "origin" source))
      ('squash-amend
       (funcall git "reset" "-q" "--soft" (funcall git "merge-base" "main" "HEAD"))
       (pr-review-fixture--v2-changes agent)
       (funcall git "add" "-A")
       (funcall git "commit" "-q" "-m" "pr: v2, squashed into one commit")
       (funcall git "push" "-q" "--force" "origin" source))
      ('rebase-clean
       (pr-review-fixture--main-moves-clean agent)
       (funcall git "rebase" "-q" "main")
       (funcall git "push" "-q" "--force" "origin" source))
      ('rebase-conflict
       (funcall git "checkout" "-q" "main")
       (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 5 "CHANGED ON MAIN")
       (pr-review-fixture-change-line (funcall file "deleted.txt") "deleted" 10
                                      "CHANGED ON MAIN")
       (pr-review-fixture-write-lines (funcall file "main-only.txt") 4 "main-only")
       (funcall git "add" "-A")
       (funcall git "commit" "-q" "-m" "main: touches reviewed work")
       (funcall git "push" "-q" "origin" "main")
       (funcall git "checkout" "-q" source)
       (unless (ignore-errors (funcall git "rebase" "-q" "main") t)
         (with-temp-file (funcall file "edited.txt")
           (insert (funcall git "show" "main:edited.txt") "\n"))
         (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 5
                                        "CHANGED ON MAIN AND BY PR")
         (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 30 "CHANGED BY PR")
         (funcall git "add" "edited.txt")
         (funcall git "rm" "-q" "-f" "--ignore-unmatch" "deleted.txt")
         (funcall git "-c" "core.editor=true" "rebase" "--continue"))
       (funcall git "push" "-q" "--force" "origin" source))
      ('reviewed-hunk-changed
       (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 5
                                      "CHANGED BY PR, THEN CHANGED AGAIN")
       (pr-review-fixture-replace-line (funcall file "edited.txt")
                                       "edited line 30 CHANGED BY PR" "edited line 30")
       (pr-review-fixture-change-line (funcall file "new-file.txt") "new" 3 "CHANGED IN V2")
       (funcall git "add" "-A")
       (funcall git "commit" "-q" "-m" "pr: v2, changes reviewed hunks")
       (funcall git "push" "-q" "origin" source))
      ('reviewed-file-deleted
       (funcall git "rm" "-q" "new-file.txt" "edited.txt")
       (funcall git "commit" "-q" "-m" "pr: v2, deletes reviewed files")
       (funcall git "push" "-q" "origin" source))
      ('rebase-and-fix
       (pr-review-fixture--main-moves-clean agent)
       (funcall git "rebase" "-q" "main")
       (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 5
                                      "CHANGED BY PR, THEN CHANGED AGAIN")
       (pr-review-fixture-change-line (funcall file "edited.txt") "edited" 15 "ADDED IN V2")
       (funcall git "add" "-A")
       (funcall git "commit" "-q" "--amend" "--no-edit")
       (funcall git "push" "-q" "--force" "origin" source))
      (_ (error "Fixture: unknown case %s" case)))))

(defun pr-review-fixture-delete (fixture)
  "Delete the directory of FIXTURE."
  (delete-directory (plist-get fixture :root) t))

(defun pr-review-fixture-pull-request (fixture &rest fields)
  "Return the API object of FIXTURE's pull request, as `bkt' would.
FIELDS is a plist that replaces :state, :full-name (of the source
repository), :source and :destination.  The source hash is always the
first 12 characters of the fixture's source tip; the destination hash is
a dummy.  The open step uses neither."
  (let ((source (or (plist-get fields :source) (plist-get fixture :source)))
        (destination (or (plist-get fields :destination) (plist-get fixture :destination)))
        (full-name (or (plist-get fields :full-name) "fixture/repo")))
    `((id . ,(plist-get fixture :id))
      (title . "The fixture pull request")
      (description . "Changes for the fixture.\n\nSecond paragraph.")
      (state . ,(or (plist-get fields :state) "OPEN"))
      (author (display_name . "Agent"))
      (source (branch (name . ,source))
              (commit (hash . ,(substring (pr-review-fixture-git
                                           (plist-get fixture :agent) "rev-parse"
                                           (plist-get fixture :source))
                                          0 12)))
              (repository (full_name . ,full-name)))
      (destination (branch (name . ,destination))
                   (commit (hash . "000000000000"))
                   (repository (full_name . "fixture/repo"))))))

(defun pr-review-fixture-link (fixture)
  "Return the link of FIXTURE's pull request, in workspace `fixture', repo `repo'."
  (format "https://bitbucket.org/fixture/repo/pull-requests/%d" (plist-get fixture :id)))

(provide 'pr-review-fixture)
;;; pr-review-fixture.el ends here
