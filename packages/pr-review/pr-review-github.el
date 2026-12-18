;;; pr-review-github.el --- The GitHub adapter of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; The GitHub adapter: the `(eql github)' methods of the code host seam
;; `pr-review-host', for github.com.  Parsing a pull request link,
;; choosing the clone, every `gh' call, the facts of a pull request, the
;; fork and state checks, what to fetch, and the sorting of `gh' and
;; fetch errors into kinds.  `gh' runs only through
;; `pr-review-github--api'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'pr-review-git)
(require 'pr-review-host)

;;;; Links

(cl-defmethod pr-review-host-parse-link ((_host (eql github)) text)
  "Parse TEXT as the link of a GitHub pull request.
TEXT is `https://github.com/<owner>/<repo>/pull/<n>', optionally
followed by a path such as `/files', a query or a fragment.
Surrounding whitespace is ignored.  Return the plist (:workspace OWNER
:repo REPO :id N), with N a number, or nil when TEXT is not such a
link."
  (let ((text (string-trim text)))
    (when (string-match (rx bos "https://github.com/"
                            (group (+ (not (in "/?#" space)))) "/"
                            (group (+ (not (in "/?#" space))))
                            "/pull/" (group (+ digit))
                            (or eos (and (in "/?#") (* nonl))))
                        text)
      (list :workspace (match-string 1 text)
            :repo (match-string 2 text)
            :id (string-to-number (match-string 3 text))))))

(cl-defmethod pr-review-host-link ((_host (eql github)) workspace repo id)
  "Return the canonical link of pull request ID of WORKSPACE/REPO.
It is `https://github.com/<owner>/<repo>/pull/<n>', with no path, query
or fragment after the number."
  (format "https://github.com/%s/%s/pull/%s" workspace repo id))

(cl-defmethod pr-review-host-remote-names-p ((_host (eql github)) url workspace repo)
  "Return non-nil when the remote URL names WORKSPACE/REPO.
URL may be in SSH form (`git@github.com:owner/repo.git',
`ssh://git@github.com/owner/repo') or in HTTPS form
\(`https://github.com/owner/repo.git').  The host is not checked.  The
comparison ignores case."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p (rx-to-string
                          `(seq (in ":/") ,workspace "/" ,repo
                                (? ".git") (? "/") eos))
                         (string-trim url)))))

;;;; Error kinds

;; `gh api' prints `gh: <message> (HTTP <code>)' on standard error and the
;; JSON error body on standard output; a GraphQL error comes as
;; {"errors": [...]} on standard output, with its message on standard
;; error too.  An entry of `errors' is an object or a plain string
;; (facts.md, live checks 4, 5 and 8).

(defun pr-review-github--parse-json (text)
  "Parse TEXT as JSON into alists and lists, with null and false as nil."
  (if (string-blank-p text)
      nil
    (json-parse-string text :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun pr-review-github--first-line (text)
  "Return the first non-blank line of TEXT, trimmed, or nil."
  (when-let* ((line (seq-find (lambda (line) (not (string-blank-p line)))
                              (split-string text "\n"))))
    (string-trim line)))

(defun pr-review-github--error-entry (entry)
  "Return the text of ENTRY of the `errors' of a GitHub error body, or nil.
An object gives its `message', after its `field' and a colon when it has
one; a string is used as it is.  An empty text is nil."
  (let ((text (if (stringp entry)
                  entry
                (let ((message (alist-get 'message entry))
                      (field (alist-get 'field entry)))
                  (if (and field message) (format "%s: %s" field message) message)))))
    (and (stringp text) (not (string-blank-p text)) (string-trim text))))

(defun pr-review-github-error-text (stderr out)
  "Return the error text of a failed `gh api' call, one line.
STDERR is its standard error, OUT its standard output, the JSON error
body when there is one.  The text is the first line of STDERR, then
the body's `message' unless STDERR says it already, then the entries of
the body's `errors' (see `pr-review-github--error-entry'), joined with
\"; \".  This function is pure."
  (let* ((body (ignore-errors (pr-review-github--parse-json out)))
         (body (and (consp body) (consp (car body)) body))
         (message (alist-get 'message body))
         (text (or (pr-review-github--first-line stderr) ""))
         (separator ": "))
    (when (stringp message)
      (setq text (pr-review-github--join text message separator)))
    (dolist (entry (alist-get 'errors body) text)
      (when-let* ((piece (pr-review-github--error-entry entry))
                  ((not (string-search piece text))))
        (setq text (pr-review-github--join text piece separator)
              separator "; ")))))

(defun pr-review-github--join (text piece separator)
  "Return TEXT with PIECE after SEPARATOR, or TEXT when it has PIECE already."
  (cond ((string-search piece text) text)
        ((string-empty-p text) piece)
        (t (concat text separator piece))))

;; Network is checked before timeout, because ssh says "Connection timed
;; out" when the network is down.
(defconst pr-review-github--error-patterns
  `((source-branch-gone . ,(rx "couldn't find remote ref refs/pull/"))
    (network . ,(rx (or "error connecting to"
                        (seq bol "ssh:")
                        "Could not read from remote repository"
                        "Could not resolve host"
                        "Connection refused"
                        "Network is unreachable")))
    (timeout . ,(rx (or "timed out" "timeout")))
    (no-access . ,(rx "(HTTP " (or "401" "403") ")"))
    (not-found . ,(rx (or "(HTTP 404)" "Could not resolve to a"))))
  "Alist from an error kind to a regexp of its error text, in the order tried.")

(defun pr-review-github-error-kind (text)
  "Sort TEXT, the error text of a `gh' call or of a fetch, into a kind.
TEXT is as `pr-review-github-error-text' gives it, or the error output
of git.  Return one of the symbols `not-found', `no-access', `timeout',
`network', `source-branch-gone' and `other'."
  (let ((case-fold-search nil))
    (or (car (seq-find (lambda (entry) (string-match-p (cdr entry) text))
                       pr-review-github--error-patterns))
        'other)))

(cl-defmethod pr-review-host-error-message ((_host (eql github)) id what text)
  "Return the error text for pull request ID when WHAT failed with TEXT.
WHAT names the step, such as \"fetch\" or \"GitHub request\".  The text
depends on the kind of the error (see `pr-review-github-error-kind')
and quotes the first line of TEXT."
  (let ((line (or (pr-review-github--first-line text) "no error output")))
    (pcase (pr-review-github-error-kind text)
      ('source-branch-gone
       (string-match "couldn't find remote ref \\(refs/pull/[^ \n]+\\)" text)
       (format "#%s: %s is gone from GitHub" id (match-string 1 text)))
      ('not-found (format "#%s: pull request not found on GitHub: %s" id line))
      ('no-access (format "#%s: no access to the repository on GitHub: %s" id line))
      ('timeout (format "#%s: %s timed out: %s" id what line))
      (_ (format "#%s: %s failed: %s" id what line)))))

;;;; gh

(defcustom pr-review-github-program "gh"
  "The `gh' program that calls the GitHub API."
  :type 'string
  :group 'pr-review)

(defcustom pr-review-github-timeout 15
  "Seconds after which a `gh' call is stopped and counts as timed out."
  :type 'number
  :group 'pr-review)

(define-error 'pr-review-github-error "GitHub request failed" 'pr-review-host-error)

(defun pr-review-github--arguments (path method body)
  "Return the arguments of `gh' for `gh api PATH'.
METHOD adds `--method METHOD'; BODY non-nil adds `--input -', which
reads the body on standard input."
  (append (list "api" path)
          (when method (list "--method" method))
          (when body (list "--input" "-"))))

(defun pr-review-github--finish (arguments out err exit callback)
  "Log the `gh' call with ARGUMENTS and pass its result to CALLBACK.
ARGUMENTS are those of `pr-review-github--arguments'; the second is the
API path.  OUT and ERR are its output and error output, EXIT its exit
code, or `timeout' when it was stopped.  CALLBACK gets the parsed JSON
and nil, or nil and the error plist (:kind KIND :err TEXT :path PATH),
TEXT as `pr-review-github-error-text' gives it."
  (pr-review-git-log default-directory (cons pr-review-github-program arguments) exit err)
  (let ((path (cadr arguments))
        result error)
    (cond ((eq exit 'timeout)
           (setq error (list :kind 'timeout
                             :err (format "gh timed out after %s s" pr-review-github-timeout)
                             :path path)))
          ((eql exit 0)
           (condition-case parse-error
               (setq result (pr-review-github--parse-json out))
             (error (setq error (list :kind 'other
                                      :err (format "gh returned no JSON: %s"
                                                   (error-message-string parse-error))
                                      :path path)))))
          (t
           (let ((text (pr-review-github-error-text err out)))
             (setq error (list :kind (pr-review-github-error-kind text) :err text
                               :path path)))))
    (funcall callback result error)))

(defun pr-review-github--start (arguments body callback)
  "Start `gh' with ARGUMENTS, send it BODY, and return its process.
ARGUMENTS are those of `pr-review-github--arguments'; BODY, a string or
nil, goes to its standard input.  CALLBACK is called as in
`pr-review-github--finish' when the process ends or after
`pr-review-github-timeout' seconds."
  (let* ((default-directory (expand-file-name "~/"))
         (program (or (executable-find pr-review-github-program)
                      (user-error "Cannot find `%s' on `exec-path'"
                                  pr-review-github-program)))
         (err-file (make-temp-file "pr-review-gh-err-"))
         (out-buffer (generate-new-buffer " *pr-review-gh*" t))
         (timed-out nil)
         (timer nil)
         (process
          (make-process
           :name "pr-review-gh"
           :buffer out-buffer
           :connection-type 'pipe
           :noquery t
           ;; The error output goes to a file, so that all of it is there
           ;; when the sentinel runs.
           :command (append (list "sh" "-c" "e=$1; shift; exec \"$@\" 2>\"$e\""
                                  "sh" err-file program)
                            arguments)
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
                 (pr-review-github--finish
                  arguments out err (if timed-out 'timeout (process-exit-status process))
                  callback)))))))
    (setq timer (run-at-time pr-review-github-timeout nil
                             (lambda ()
                               (when (process-live-p process)
                                 (setq timed-out t)
                                 (delete-process process)))))
    (when body
      (process-send-string process body))
    (process-send-eof process)
    process))

(defun pr-review-github--api (path &optional callback method body)
  "Run `gh api PATH' and return its parsed JSON.
PATH is a REST path such as `/repos/<owner>/<repo>/pulls/<n>', or
`graphql' (see `pr-review-github--graphql').  METHOD, such as \"POST\",
is sent with `--method'; BODY, a JSON string, on standard input with
`--input -'.  Without them the call is a GET.  Objects become alists
with symbol keys, arrays lists, null and false nil.  A call that fails
or runs longer than `pr-review-github-timeout' seconds signals
`pr-review-github-error' with the data (:kind KIND :err TEXT :path
PATH); TEXT is as `pr-review-github-error-text' gives it, KIND as
`pr-review-github-error-kind'.

With CALLBACK, run asynchronously and return the process.  CALLBACK is
called with two arguments: the parsed JSON and nil, or nil and the error
plist.

This is the only function that runs `gh'.  The command line and the
error output go to `*pr-review-log*'."
  (let ((arguments (pr-review-github--arguments path method body)))
    (if callback
        (pr-review-github--start arguments body callback)
      (let* ((outcome nil)
             (process (pr-review-github--start
                       arguments body
                       (lambda (result error) (setq outcome (list result error))))))
        (unwind-protect
            (while (not outcome)
              (accept-process-output process 0.05))
          (when (process-live-p process)
            (delete-process process)))
        (when (cadr outcome)
          (signal 'pr-review-github-error (cadr outcome)))
        (car outcome)))))

(defun pr-review-github--graphql (query variables &optional callback)
  "Run the GraphQL QUERY with VARIABLES through `pr-review-github--api'.
VARIABLES is an alist for `json-serialize', or nil.  The query and its
variables go in the JSON body of `gh api graphql'.  CALLBACK is as in
`pr-review-github--api'."
  (pr-review-github--api "graphql" callback "POST"
                         (json-serialize
                          (list (cons 'query query)
                                (cons 'variables (or variables :null))))))

;;;; Pull request facts

(defun pr-review-github--get (json &rest keys)
  "Return the value at the path KEYS in JSON, an alist with symbol keys."
  (let ((value json))
    (dolist (key keys value)
      (setq value (alist-get key value)))))

(defun pr-review-github--state (json)
  "Return the facts' :state of the pull request JSON.
It is `merged' when `.merged' is true, else `open' or `closed' from
`.state'; a draft pull request is `open'.  Another `.state' stays the
string, which `pr-review-host-check' refuses."
  (if (pr-review-github--get json 'merged)
      'merged
    (pcase (pr-review-github--get json 'state)
      ("open" 'open)
      ("closed" 'closed)
      (state state))))

(defun pr-review-github-pull-request-facts (workspace repo json &optional issue)
  "Return the facts of pull request JSON of WORKSPACE/REPO.
JSON is the alist that `pr-review-github--api' returns for
`/repos/<owner>/<repo>/pulls/<n>', ISSUE the one of
`/repos/<owner>/<repo>/issues/<n>', read only for a closed pull
request.  The result is a plist with :title, :author (the login),
:author-id (the user's id, a number), :description, :state (see
`pr-review-github--state'), :source and :destination (branch names),
:source-hash and :destination-hash (full SHAs), :source-repository
\(the full name of the head repository, nil when the fork was deleted),
:from-fork (non-nil when it is not WORKSPACE/REPO) and :closed-by (the
login of who merged it, or of who closed it, from ISSUE)."
  (let* ((get (apply-partially #'pr-review-github--get json))
         (state (pr-review-github--state json))
         (source-repository (funcall get 'head 'repo 'full_name)))
    (list :title (funcall get 'title)
          :author (funcall get 'user 'login)
          :author-id (funcall get 'user 'id)
          :description (funcall get 'body)
          :state state
          :source (funcall get 'head 'ref)
          :destination (funcall get 'base 'ref)
          :source-hash (funcall get 'head 'sha)
          :destination-hash (funcall get 'base 'sha)
          :source-repository source-repository
          :from-fork (not (and source-repository
                               (string= (downcase source-repository)
                                        (downcase (concat workspace "/" repo)))))
          :closed-by (pcase state
                       ('merged (funcall get 'merged_by 'login))
                       ('closed (pr-review-github--get issue 'closed_by 'login))))))

;;;; Checks

(defun pr-review-github--check-not-fork (workspace repo id facts)
  "Signal a `user-error' when pull request ID of WORKSPACE/REPO is from a fork.
FACTS are its facts, see `pr-review-github-pull-request-facts'.  A
pull request whose fork was deleted is from a fork too."
  (when (plist-get facts :from-fork)
    (let ((source-repository (plist-get facts :source-repository)))
      ;; These texts end with a period, so they go through "%s".
      (user-error "%s" (format "#%s comes from %s. pr-review reviews only branches of %s/%s."
                               id
                               (if source-repository
                                   (concat "the fork " source-repository)
                                 "a fork that was deleted")
                               workspace repo)))))

(defun pr-review-github--check-state (id facts)
  "Signal a `user-error' when pull request ID is in no state pr-review knows.
FACTS are its facts."
  (let ((state (plist-get facts :state)))
    (unless (memq state (cons 'open pr-review-host-closed-states))
      (user-error "%s" (format "#%s is %s. pr-review knows only open, merged and closed %s"
                               id state "pull requests.")))))

;;;; Fetch

;; GitHub keeps `refs/pull/<n>/head' in the base repository for open,
;; closed and merged pull requests, and for forks, deleted ones
;; included; the source branch may be gone.  A merged or closed pull
;; request's destination is fetched by `.base.sha', which GitHub serves
;; by full SHA (facts.md, live check 6).
(cl-defmethod pr-review-host-fetch-refspecs ((_host (eql github)) _workspace _repo id facts)
  "Return what to fetch for pull request ID, with FACTS its facts.
The value is (:fetch-source S :fetch-destination D).  S is always
`refs/pull/<id>/head'.  D is nil (the :destination branch of FACTS) for
an open pull request, its :destination-hash for a merged or closed
one."
  (list :fetch-source (format "refs/pull/%s/head" id)
        :fetch-destination (when (memq (plist-get facts :state) pr-review-host-closed-states)
                             (plist-get facts :destination-hash))))

;;;; Not yet on GitHub

(defun pr-review-github--not-yet (what)
  "Signal a `user-error' that WHAT is not supported on GitHub yet."
  (user-error "%s is not supported on GitHub yet" what))

(cl-defmethod pr-review-host-post-comment ((_host (eql github)) _workspace _repo _id
                                           _commit _place _body _drafts)
  "Refuse to post a comment: posting on GitHub is not supported yet."
  (pr-review-github--not-yet "Posting comments"))

(cl-defmethod pr-review-host-verdict ((_host (eql github)) _workspace _repo _id _verdict)
  "Refuse to give a verdict: verdicts on GitHub are not supported yet."
  (pr-review-github--not-yet "Giving a verdict"))

(cl-defmethod pr-review-host-waiting-drafts ((_host (eql github)) _workspace _repo _id)
  "Refuse to count draft comments: drafts on GitHub are not supported yet."
  (pr-review-github--not-yet "Counting draft comments"))

;;;; The adapter

(cl-defmethod pr-review-host-name ((_host (eql github)))
  "Return the name of GitHub."
  "GitHub")

(cl-defmethod pr-review-host-state-name ((_host (eql github)) state)
  "Return GitHub's word for STATE: \"open\", \"merged\" or \"closed\".
Another STATE, a string of the API, is returned in lower case."
  (downcase (format "%s" state)))

(cl-defmethod pr-review-host-pull-request ((_host (eql github)) workspace repo id
                                           &optional callback)
  "Return the facts of pull request ID of WORKSPACE/REPO, read with `gh'.
They come from `GET /repos/<owner>/<repo>/pulls/<n>', and for a closed
pull request, which no one merged, from `GET .../issues/<n>' too (see
`pr-review-github-pull-request-facts').  With CALLBACK, read
asynchronously; see `pr-review-host-pull-request'."
  (let ((path (format "/repos/%s/%s/pulls/%s" workspace repo id))
        (issue-path (format "/repos/%s/%s/issues/%s" workspace repo id))
        (closed-p (lambda (json) (eq (pr-review-github--state json) 'closed))))
    (if callback
        (pr-review-github--api
         path
         (lambda (json error)
           (cond (error (funcall callback nil error))
                 ((funcall closed-p json)
                  (pr-review-github--api
                   issue-path
                   (lambda (issue error)
                     (funcall callback
                              (and (not error) (pr-review-github-pull-request-facts
                                                workspace repo json issue))
                              error))))
                 (t (funcall callback
                             (pr-review-github-pull-request-facts workspace repo json)
                             nil)))))
      (let ((json (pr-review-github--api path)))
        (pr-review-github-pull-request-facts
         workspace repo json
         (and (funcall closed-p json) (pr-review-github--api issue-path)))))))

(cl-defmethod pr-review-host-current-user ((_host (eql github)))
  "Return the id of the GitHub user, `.id' of `GET /user', a number."
  (alist-get 'id (pr-review-github--api "/user")))

(cl-defmethod pr-review-host-check ((_host (eql github)) workspace repo id facts)
  "Refuse pull request ID of WORKSPACE/REPO from a fork or in an unknown state.
FACTS are its facts.  Pull requests from forks are refused for now."
  (pr-review-github--check-not-fork workspace repo id facts)
  (pr-review-github--check-state id facts))

(cl-defmethod pr-review-host-capabilities ((_host (eql github)))
  "Return the capabilities of GitHub.
A verdict publishes the reviewer's draft comments with it, and waiting
drafts block a published comment."
  (list :publish-drafts t :drafts-block-publishing t))

;; Close can be undone on GitHub, unlike Bitbucket's Decline.
(cl-defmethod pr-review-host-verdicts ((_host (eql github)))
  "Return the verdicts of GitHub: Approve, Request changes, Comment, Close."
  '((:verdict approve :label "Approve" :report "approved")
    (:verdict request-changes :label "Request changes" :report "changes requested")
    (:verdict comment :label "Comment" :report "commented")
    (:verdict close :label "Close" :report "closed"
              :confirm "Close #%s? It can be reopened on GitHub. ")))

(provide 'pr-review-github)
;;; pr-review-github.el ends here
