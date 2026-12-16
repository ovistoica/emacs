;;; pr-review-bitbucket.el --- Bitbucket side of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; Parsing a pull request link, choosing the clone, every `bkt' call and the
;; sorting of `bkt' and fetch errors into kinds.  `bkt' runs only through
;; `pr-review-bitbucket--api'.

;;; Code:

(require 'seq)
(require 'subr-x)

(defun pr-review-bitbucket-parse-link (text)
  "Parse TEXT as the link of a Bitbucket pull request.
TEXT is `https://bitbucket.org/<ws>/<repo>/pull-requests/<id>', optionally
followed by a path, a query or a fragment.  Surrounding whitespace is
ignored.  Return the plist (:workspace WS :repo REPO :id ID), with ID a
number, or nil when TEXT is not such a link."
  (let ((text (string-trim text)))
    (when (string-match (rx bos "https://bitbucket.org/"
                            (group (+ (not (any "/?#" space)))) "/"
                            (group (+ (not (any "/?#" space))))
                            "/pull-requests/" (group (+ digit))
                            (or eos (and (any "/?#") (* nonl))))
                        text)
      (list :workspace (match-string 1 text)
            :repo (match-string 2 text)
            :id (string-to-number (match-string 3 text))))))

(defun pr-review-bitbucket-origin-names-p (url workspace repo)
  "Return non-nil when the remote URL names WORKSPACE/REPO.
URL may be in SSH form (`git@host:ws/repo.git', `ssh://git@host/ws/repo')
or in HTTPS form (`https://user@host/ws/repo.git').  The host is not
checked.  The comparison ignores case."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p (rx-to-string
                          `(seq (any ":/") ,workspace "/" ,repo
                                (? ".git") (? "/") eos))
                         (string-trim url)))))

(defun pr-review-bitbucket-choose-clones (candidates workspace repo &optional overrides)
  "Return the clones among CANDIDATES that belong to WORKSPACE/REPO.
CANDIDATES is a list of (DIRECTORY . ORIGIN-URL); ORIGIN-URL may be nil.
OVERRIDES is an alist from \"<ws>/<repo>\" to a clone directory, as
`pr-review-clone-directories'.  When it names WORKSPACE/REPO, return a
list of that one directory.  Otherwise return the directories whose
ORIGIN-URL names WORKSPACE/REPO, in the order of CANDIDATES."
  (if-let* ((override (assoc (concat workspace "/" repo) overrides)))
      (list (cdr override))
    (mapcar #'car
            (seq-filter (lambda (candidate)
                          (pr-review-bitbucket-origin-names-p
                           (cdr candidate) workspace repo))
                        candidates))))

;;;; Error kinds

;; The texts below are those of git and of the Bitbucket API as `bkt' prints
;; them.  Network is checked before timeout, because ssh says "Connection
;; timed out" when the network is down.
(defconst pr-review-bitbucket--error-patterns
  `((source-branch-gone . ,(rx "couldn't find remote ref refs/heads/"))
    (network . ,(rx (or (seq bol "ssh:")
                        "Could not read from remote repository"
                        "Could not resolve host"
                        "no such host"
                        "dial tcp"
                        "Connection refused"
                        "Network is unreachable")))
    (timeout . ,(rx (or "timed out" "timeout" "deadline exceeded")))
    (no-access . ,(rx (or (seq "Repository " (+ (not space)) " not found")
                          (seq bow (or "401" "403") eow)
                          "Forbidden" "Unauthorized" "Access denied")))
    (not-found . ,(rx (or (seq bow "404" eow) "Not Found" "not found"))))
  "Alist from an error kind to a regexp of its stderr, in the order tried.")

(defun pr-review-bitbucket-error-kind (stderr)
  "Sort STDERR of a `bkt' call or of a fetch into an error kind.
Return one of the symbols `not-found' (the pull request does not exist),
`no-access' (the repository is missing or not readable), `timeout',
`source-branch-gone', `network' and `other'."
  (let ((case-fold-search nil))
    (or (car (seq-find (lambda (entry) (string-match-p (cdr entry) stderr))
                       pr-review-bitbucket--error-patterns))
        'other)))

(defun pr-review-bitbucket--first-line (stderr)
  "Return the first non-blank line of STDERR, or nil."
  (seq-find (lambda (line) (not (string-blank-p line)))
            (split-string stderr "\n")))

(defun pr-review-bitbucket-error-message (id what stderr)
  "Return the error text for pull request ID when WHAT failed with STDERR.
WHAT names the step, such as \"fetch\" or \"Bitbucket request\".  The text
depends on the kind of the error (see `pr-review-bitbucket-error-kind')
and quotes the first line of STDERR."
  (let ((line (or (pr-review-bitbucket--first-line stderr) "no error output")))
    (pcase (pr-review-bitbucket-error-kind stderr)
      ('source-branch-gone
       (string-match "couldn't find remote ref refs/heads/\\([^ \n]+\\)" stderr)
       (format "#%s: source branch %s is gone from Bitbucket" id (match-string 1 stderr)))
      ('not-found (format "#%s: pull request not found on Bitbucket: %s" id line))
      ('no-access (format "#%s: no access to the repository on Bitbucket: %s" id line))
      ('timeout (format "#%s: %s timed out: %s" id what line))
      (_ (format "#%s: %s failed: %s" id what line)))))

;;;; Pull request facts

(defun pr-review-bitbucket--get (json &rest keys)
  "Return the value at the path KEYS in JSON, an alist with symbol keys."
  (let ((value json))
    (dolist (key keys value)
      (setq value (alist-get key value)))))

(defun pr-review-bitbucket-pull-request-facts (json)
  "Return the facts of a pull request from JSON, its API object.
JSON is the alist that `pr-review-bitbucket--api' returns for
`/repositories/<ws>/<repo>/pullrequests/<id>'.  The result is a plist
with :title, :author, :description, :state, :source and :destination
\(branch names), :source-hash, :destination-hash (short hashes) and
:source-repository (the full name of the source repository)."
  (let ((get (apply-partially #'pr-review-bitbucket--get json)))
    (list :title (funcall get 'title)
          :author (funcall get 'author 'display_name)
          :description (funcall get 'description)
          :state (funcall get 'state)
          :source (funcall get 'source 'branch 'name)
          :destination (funcall get 'destination 'branch 'name)
          :source-hash (funcall get 'source 'commit 'hash)
          :destination-hash (funcall get 'destination 'commit 'hash)
          :source-repository (funcall get 'source 'repository 'full_name))))

(provide 'pr-review-bitbucket)
;;; pr-review-bitbucket.el ends here
