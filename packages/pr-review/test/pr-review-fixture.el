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
