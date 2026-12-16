;;; pr-review-bitbucket.el --- Bitbucket side of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; Parsing a pull request link, choosing the clone, every `bkt' call and the
;; sorting of `bkt' and fetch errors into kinds.  `bkt' runs only through
;; `pr-review-bitbucket--api'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'pr-review-git)

(defun pr-review-bitbucket-parse-link (text)
  "Parse TEXT as the link of a Bitbucket pull request.
TEXT is `https://bitbucket.org/<ws>/<repo>/pull-requests/<id>', optionally
followed by a path, a query or a fragment.  Surrounding whitespace is
ignored.  Return the plist (:workspace WS :repo REPO :id ID), with ID a
number, or nil when TEXT is not such a link."
  (let ((text (string-trim text)))
    (when (string-match (rx bos "https://bitbucket.org/"
                            (group (+ (not (in "/?#" space)))) "/"
                            (group (+ (not (in "/?#" space))))
                            "/pull-requests/" (group (+ digit))
                            (or eos (and (in "/?#") (* nonl))))
                        text)
      (list :workspace (match-string 1 text)
            :repo (match-string 2 text)
            :id (string-to-number (match-string 3 text))))))

(defun pr-review-bitbucket-link (workspace repo id)
  "Return the canonical link of pull request ID of WORKSPACE/REPO.
It is `https://bitbucket.org/<ws>/<repo>/pull-requests/<id>', with no
path, query or fragment after the id."
  (format "https://bitbucket.org/%s/%s/pull-requests/%s" workspace repo id))

(defun pr-review-bitbucket-origin-names-p (url workspace repo)
  "Return non-nil when the remote URL names WORKSPACE/REPO.
URL may be in SSH form (`git@host:ws/repo.git', `ssh://git@host/ws/repo')
or in HTTPS form (`https://user@host/ws/repo.git').  The host is not
checked.  The comparison ignores case."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p (rx-to-string
                          `(seq (in ":/") ,workspace "/" ,repo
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

;;;; bkt

(defcustom pr-review-bitbucket-program "bkt"
  "The `bkt' program that reads the Bitbucket API."
  :type 'string
  :group 'pr-review)

(defcustom pr-review-bitbucket-timeout 15
  "Seconds after which a `bkt' call is stopped and counts as timed out."
  :type 'number
  :group 'pr-review)

(define-error 'pr-review-bitbucket-error "Bitbucket request failed")

(defun pr-review-bitbucket--parse-json (text)
  "Parse TEXT as JSON into alists and lists, with null and false as nil."
  (if (string-blank-p text)
      nil
    (json-parse-string text :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun pr-review-bitbucket--finish (path out err exit callback)
  "Log the `bkt' call of PATH and pass its result to CALLBACK.
OUT and ERR are its output and error output, EXIT its exit code or a
string that says why it ended.  CALLBACK gets the parsed JSON and nil, or
nil and the error plist (:kind KIND :err ERR :path PATH)."
  (pr-review-git-log default-directory (list pr-review-bitbucket-program "api" path) exit err)
  (let (result error)
    (if (eql exit 0)
        (condition-case parse-error
            (setq result (pr-review-bitbucket--parse-json out))
          (error (setq error (list :kind 'other
                                   :err (format "bkt returned no JSON: %s"
                                                (error-message-string parse-error))
                                   :path path))))
      (setq error (list :kind (pr-review-bitbucket-error-kind err) :err err :path path)))
    (funcall callback result error)))

(defun pr-review-bitbucket--start (path callback)
  "Start `bkt api PATH' and return its process.
CALLBACK is called as in `pr-review-bitbucket--finish' when the process
ends or after `pr-review-bitbucket-timeout' seconds."
  (let* ((default-directory (expand-file-name "~/"))
         (program (or (executable-find pr-review-bitbucket-program)
                      (user-error "Cannot find `%s' on `exec-path'"
                                  pr-review-bitbucket-program)))
         (err-file (make-temp-file "pr-review-bkt-err-"))
         (out-buffer (generate-new-buffer " *pr-review-bkt*" t))
         (timed-out nil)
         (timer nil)
         (process
          (make-process
           :name "pr-review-bkt"
           :buffer out-buffer
           :connection-type 'pipe
           :noquery t
           ;; The error output goes to a file, so that all of it is there
           ;; when the sentinel runs.
           :command (list "sh" "-c" "exec \"$0\" api \"$1\" 2>\"$2\""
                          program path err-file)
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (when timer (cancel-timer timer))
               (let ((out (with-current-buffer out-buffer (buffer-string)))
                     (err (with-temp-buffer
                            (insert-file-contents err-file)
                            (buffer-string))))
                 (kill-buffer out-buffer)
                 (delete-file err-file)
                 (if timed-out
                     (pr-review-bitbucket--finish
                      path "" (format "bkt timed out after %s s\n%s"
                                      pr-review-bitbucket-timeout err)
                      "timeout" callback)
                   (pr-review-bitbucket--finish
                    path out err (process-exit-status process) callback))))))))
    (setq timer (run-at-time pr-review-bitbucket-timeout nil
                             (lambda ()
                               (when (process-live-p process)
                                 (setq timed-out t)
                                 (delete-process process)))))
    process))

(defun pr-review-bitbucket--api (path &optional callback)
  "Run `bkt api PATH' and return its parsed JSON.
PATH is an API path such as `/repositories/<ws>/<repo>/pullrequests/<id>'.
Objects become alists with symbol keys, arrays lists, null and false nil.
A call that fails or runs longer than `pr-review-bitbucket-timeout'
seconds signals `pr-review-bitbucket-error' with the data
\(:kind KIND :err STDERR :path PATH); KIND is as in
`pr-review-bitbucket-error-kind'.

With CALLBACK, run asynchronously and return the process.  CALLBACK is
called with two arguments: the parsed JSON and nil, or nil and the error
plist.

This is the only function that runs `bkt'.  The command line and the
error output go to `*pr-review-log*'."
  (if callback
      (pr-review-bitbucket--start path callback)
    (let* ((outcome nil)
           (process (pr-review-bitbucket--start
                     path (lambda (result error) (setq outcome (list result error))))))
      (unwind-protect
          (while (not outcome)
            (accept-process-output process 0.05))
        (when (process-live-p process)
          (delete-process process)))
      (when (cadr outcome)
        (signal 'pr-review-bitbucket-error (cadr outcome)))
      (car outcome))))

;;;; Pull request

(defun pr-review-bitbucket-pull-request (workspace repo id &optional callback)
  "Read pull request ID of WORKSPACE/REPO from the Bitbucket API.
Return its API object, the JSON of
`/repositories/<ws>/<repo>/pullrequests/<id>'; see
`pr-review-bitbucket-pull-request-facts' for its facts.  With CALLBACK,
run asynchronously and return the process.  Errors and CALLBACK are as
in `pr-review-bitbucket--api'."
  (let ((path (format "/repositories/%s/%s/pullrequests/%s" workspace repo id)))
    (if callback
        (pr-review-bitbucket--api path callback)
      (pr-review-bitbucket--api path))))

;;;; Full SHA

(defun pr-review-bitbucket-full-sha (workspace repo hash)
  "Return the full SHA of the commit HASH in WORKSPACE/REPO.
The API gives 12-character hashes, and git fetches a commit only by its
full SHA.  Ask `/repositories/<ws>/<repo>/commit/<hash>', whose `.hash'
is the full SHA.  A HASH of 40 hex digits is returned as it is, with no
request.  A failed request, or an answer with no full SHA, signals
`pr-review-bitbucket-error'."
  (if (string-match-p "\\`[0-9a-f]\\{40\\}\\'" hash)
      hash
    (let* ((path (format "/repositories/%s/%s/commit/%s" workspace repo hash))
           (full (alist-get 'hash (pr-review-bitbucket--api path))))
      (unless (and (stringp full) (string-match-p "\\`[0-9a-f]\\{40\\}\\'" full))
        (signal 'pr-review-bitbucket-error
                (list :kind 'other :err (format "no full SHA for %s in the answer\n" hash)
                      :path path)))
      full)))

(provide 'pr-review-bitbucket)
;;; pr-review-bitbucket.el ends here
