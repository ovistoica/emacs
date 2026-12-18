;;; pr-review-github.el --- The GitHub adapter of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; The GitHub adapter: the `(eql github)' methods of the code host seam
;; `pr-review-host', for github.com.  Parsing a pull request link,
;; choosing the clone, every `gh' call, the facts of a pull request, the
;; fork and state checks, what to fetch, posting comments (drafts go into
;; the reviewer's pending review), the verdict (which submits the pending
;; review), and the sorting of `gh' and fetch errors into kinds.  `gh' runs only through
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

;;;; The pending review

;; A reviewer has at most one pending review per pull request, and
;; GitHub lists only the viewer's own (facts.md, live check 2).  Draft
;; comments are its threads; General and Description notes go into its
;; body, so they go out with the verdict.

(defconst pr-review-github--pending-review-query
  "query($owner: String!, $repo: String!, $number: Int!) {
  repository(owner: $owner, name: $repo) {
    pullRequest(number: $number) {
      id
      reviews(states: PENDING, first: 1) {
        nodes { id fullDatabaseId body comments { totalCount } }
      }
    }
  }
}"
  "The GraphQL query of a pull request's node id and the viewer's pending review.")

(defconst pr-review-github--add-review-mutation
  "mutation($pullRequestId: ID!, $commitOID: GitObjectID) {
  addPullRequestReview(input: {pullRequestId: $pullRequestId, commitOID: $commitOID}) {
    pullRequestReview { id fullDatabaseId body comments { totalCount } }
  }
}"
  "The GraphQL mutation that starts a pending review, with no event.")

(defconst pr-review-github--add-thread-mutation
  "mutation($input: AddPullRequestReviewThreadInput!) {
  addPullRequestReviewThread(input: $input) {
    thread { comments(first: 1) { nodes { fullDatabaseId url } } }
  }
}"
  "The GraphQL mutation that adds a draft thread to a pending review.")

(defconst pr-review-github--update-review-mutation
  "mutation($id: ID!, $body: String!) {
  updatePullRequestReview(input: {pullRequestReviewId: $id, body: $body}) {
    pullRequestReview { id }
  }
}"
  "The GraphQL mutation that changes the body of a pending review.")

(defun pr-review-github--pull-request-node (workspace repo id)
  "Return the pull request ID of WORKSPACE/REPO with its pending review.
The value is the `pullRequest' object of
`pr-review-github--pending-review-query': `id' (the node id, the
`.node_id' of REST) and `reviews.nodes', a list of the viewer's pending
review or empty."
  (pr-review-github--get
   (pr-review-github--graphql pr-review-github--pending-review-query
                              (list (cons 'owner workspace) (cons 'repo repo)
                                    (cons 'number id)))
   'data 'repository 'pullRequest))

(defun pr-review-github-pending-review (workspace repo id)
  "Return the reviewer's pending review of pull request ID of WORKSPACE/REPO.
The value is an alist with `id' (the node id), `fullDatabaseId' (a
string), `body' and `comments.totalCount', or nil when there is none."
  (car (pr-review-github--get (pr-review-github--pull-request-node workspace repo id)
                              'reviews 'nodes)))

(defun pr-review-github--ensure-pending-review (workspace repo id commit)
  "Return the reviewer's pending review of pull request ID of WORKSPACE/REPO.
Start one at COMMIT, the reviewed commit, when there is none.  The
value is as `pr-review-github-pending-review' gives it."
  (let ((node (pr-review-github--pull-request-node workspace repo id)))
    (or (car (pr-review-github--get node 'reviews 'nodes))
        (pr-review-github--get
         (pr-review-github--graphql
          pr-review-github--add-review-mutation
          (append (list (cons 'pullRequestId (pr-review-github--get node 'id)))
                  (when commit (list (cons 'commitOID commit)))))
         'data 'addPullRequestReview 'pullRequestReview))))

(defun pr-review-github-review-body (old body)
  "Return the body of a pending review whose body was OLD, with BODY added.
It is OLD, a blank line, a line `---', a blank line and BODY; only BODY
when OLD is nil or blank.  This function is pure."
  (if (or (null old) (string-blank-p old))
      body
    (concat old "\n\n---\n\n" body)))

(cl-defmethod pr-review-host-waiting-drafts ((_host (eql github)) workspace repo id)
  "Return how many draft comments of the reviewer wait on pull request ID.
ID is of WORKSPACE/REPO.  The count is the comments of the pending
review, plus one when its body is not blank; 0 when there is none."
  (if-let* ((review (pr-review-github-pending-review workspace repo id)))
      (+ (or (pr-review-github--get review 'comments 'totalCount) 0)
         (if (string-blank-p (or (pr-review-github--get review 'body) "")) 0 1))
    0))

;;;; Comments

(defun pr-review-github--place-fields (place names)
  "Return the fields that put a comment at PLACE, an alist.
PLACE is a neutral place on a file of `pr-review-host-post-comment'.
NAMES is the list of the field names for the line, the side, the
first line, the first side and a comment on the whole file, and the
value of the last.  Lines N to M give the line M on the side `RIGHT'
\(new) or `LEFT' (old), plus the first line N on the same side when N <
M; a whole file gives its field alone."
  (pcase-let* ((`(,line ,side ,start-line ,start-side ,subject ,file-value) names)
               (first (plist-get place :first))
               (last (plist-get place :last))
               (side-value (if (eq (plist-get place :side) 'old) "LEFT" "RIGHT")))
    (if last
        (append (list (cons line last) (cons side side-value))
                (when (and first (< first last))
                  (list (cons start-line first) (cons start-side side-value))))
      (list (cons subject file-value)))))

(defun pr-review-github-comment-request (commit place body)
  "Return the JSON object that publishes a comment with BODY at PLACE.
PLACE is a neutral place on a file of `pr-review-host-post-comment';
COMMIT the reviewed commit.  The object, an alist for `json-serialize',
is the body of `POST /repos/<owner>/<repo>/pulls/<n>/comments':
`body', `commit_id', `path', and `line', `side', `start_line',
`start_side', or `subject_type' \"file\".  This function is pure."
  (append (list (cons 'body body))
          (when commit (list (cons 'commit_id commit)))
          (list (cons 'path (plist-get place :file)))
          (pr-review-github--place-fields
           place '(line side start_line start_side subject_type "file"))))

(defun pr-review-github-thread-input (review place body)
  "Return the input of `addPullRequestReviewThread' for BODY at PLACE.
REVIEW is the node id of the pending review; PLACE a neutral place on a
file of `pr-review-host-post-comment'.  The input, an alist for
`json-serialize', has `pullRequestReviewId', `body', `path', and
`line', `side', `startLine', `startSide', or `subjectType' \"FILE\".
This function is pure."
  (append (list (cons 'pullRequestReviewId review) (cons 'body body)
                (cons 'path (plist-get place :file)))
          (pr-review-github--place-fields
           place '(line side startLine startSide subjectType "FILE"))))

(defun pr-review-github--post-draft (workspace repo id commit place body)
  "Add a draft with BODY at PLACE to the pending review of pull request ID.
ID is of WORKSPACE/REPO; COMMIT is the reviewed commit, where a new
pending review starts.  A note on a file is a thread; a note with
PLACE nil goes into the review's body.  Return the value of
`pr-review-host-post-comment'."
  (let ((review (pr-review-github--ensure-pending-review workspace repo id commit)))
    (if (null place)
        (progn
          (pr-review-github--graphql
           pr-review-github--update-review-mutation
           (list (cons 'id (pr-review-github--get review 'id))
                 (cons 'body (pr-review-github-review-body
                              (pr-review-github--get review 'body) body))))
          (list :id (pr-review-github--get review 'fullDatabaseId)
                :link (pr-review-host-link 'github workspace repo id)
                :pending t))
      (let* ((answer (pr-review-github--graphql
                      pr-review-github--add-thread-mutation
                      (list (cons 'input (pr-review-github-thread-input
                                          (pr-review-github--get review 'id) place body)))))
             (thread (pr-review-github--get answer 'data 'addPullRequestReviewThread 'thread))
             (comment (car (pr-review-github--get thread 'comments 'nodes))))
        ;; GitHub answers a null thread, with no error, for lines outside
        ;; the diff (facts.md, live check 2).
        (unless comment
          (signal 'pr-review-github-error
                  (list :kind 'other
                        :err (format (concat "GitHub did not add the comment on %s:"
                                             " the lines are not part of the diff")
                                     (plist-get place :file))
                        :path "graphql")))
        (list :id (pr-review-github--get comment 'fullDatabaseId)
              :link (pr-review-github--get comment 'url)
              :pending t)))))

(defun pr-review-github--post-published (workspace repo id commit place body)
  "Publish a comment with BODY at PLACE on pull request ID of WORKSPACE/REPO.
COMMIT is the reviewed commit.  A note on a file is a pull request
comment; a note with PLACE nil a comment on the conversation.  Return
the value of `pr-review-host-post-comment'."
  (let ((json (if place
                  (pr-review-github--api
                   (format "/repos/%s/%s/pulls/%s/comments" workspace repo id) nil "POST"
                   (json-serialize (pr-review-github-comment-request commit place body)))
                (pr-review-github--api
                 (format "/repos/%s/%s/issues/%s/comments" workspace repo id) nil "POST"
                 (json-serialize (list (cons 'body body)))))))
    (list :id (pr-review-github--get json 'id)
          :link (pr-review-github--get json 'html_url)
          :pending nil)))

(cl-defmethod pr-review-host-post-comment ((_host (eql github)) workspace repo id
                                           commit place body drafts)
  "Post a comment with BODY at PLACE on pull request ID of WORKSPACE/REPO.
See `pr-review-host-post-comment' for COMMIT, PLACE, DRAFTS and the
value.  A draft joins the reviewer's pending review, which starts at
COMMIT when there is none: a thread for a note on a file, the review's
body for a note with PLACE nil.  A published comment is a pull request
comment at COMMIT, or a comment on the conversation for PLACE nil.
The calls are synchronous.  A failure, and a thread GitHub did not
add, signal `pr-review-github-error'."
  (if drafts
      (pr-review-github--post-draft workspace repo id commit place body)
    (pr-review-github--post-published workspace repo id commit place body)))

;;;; Verdict

;; A verdict submits the reviewer's pending review, which publishes its
;; drafts.  No body is sent: the pending review keeps the body its
;; General notes gave it, and GitHub accepts `COMMENT' with comments and
;; an empty body (facts.md, live check 4).

(defconst pr-review-github--verdict-events
  '((approve . "APPROVE") (request-changes . "REQUEST_CHANGES") (comment . "COMMENT"))
  "The review event of each verdict that submits a review.")

(defun pr-review-github-verdict-request (workspace repo id commit verdict review)
  "Return the call that gives VERDICT on pull request ID of WORKSPACE/REPO.
VERDICT is `approve', `request-changes', `comment' or `close'.  REVIEW
is the `fullDatabaseId' of the reviewer's pending review, or nil when
there is none; COMMIT is the reviewed commit, or nil.  The value is the
plist (:method METHOD :path PATH :body BODY), BODY an alist for
`json-serialize'.  With REVIEW, the pending review is submitted with
the verdict's event; without, a review is made at COMMIT with it.
`close' sets the pull request's state to closed.  This function is
pure."
  (let ((pull (format "/repos/%s/%s/pulls/%s" workspace repo id)))
    (if (eq verdict 'close)
        (list :method "PATCH" :path pull :body '((state . "closed")))
      (let ((event (or (alist-get verdict pr-review-github--verdict-events)
                       (error "GitHub has no verdict %S" verdict))))
        (if review
            (list :method "POST" :path (format "%s/reviews/%s/events" pull review)
                  :body (list (cons 'event event)))
          (list :method "POST" :path (concat pull "/reviews")
                :body (append (when commit (list (cons 'commit_id commit)))
                              (list (cons 'event event)))))))))

(cl-defmethod pr-review-host-verdict ((_host (eql github)) workspace repo id commit verdict)
  "Give VERDICT on pull request ID of WORKSPACE/REPO.
VERDICT is `approve', `request-changes', `comment' or `close'; COMMIT
the reviewed commit.  A verdict other than `close' submits the
reviewer's pending review, which publishes its drafts, or makes a
review at COMMIT when none is pending.  `close' closes the pull
request and leaves the drafts pending.  See
`pr-review-github-verdict-request'.  The calls are synchronous.  A
failure, such as GitHub's refusal of an approval of one's own pull
request, signals `pr-review-github-error' with GitHub's text."
  (let* ((review (unless (eq verdict 'close)
                   (pr-review-github--get (pr-review-github-pending-review workspace repo id)
                                          'fullDatabaseId)))
         (request (pr-review-github-verdict-request workspace repo id commit verdict review)))
    (pr-review-github--api (plist-get request :path) nil (plist-get request :method)
                           (json-serialize (plist-get request :body)))))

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

(cl-defmethod pr-review-host-check ((_host (eql github)) _workspace _repo id facts)
  "Refuse pull request ID in a state pr-review does not know.
FACTS are its facts.  A pull request from a fork, even a deleted one,
is accepted: its source is fetched from `refs/pull/<id>/head' of the
base repository."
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
