;;; pr-review-bitbucket.el --- The Bitbucket adapter of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; The Bitbucket adapter: the `(eql bitbucket)' methods of the code host
;; seam `pr-review-host'.  Parsing a pull request link, choosing the clone,
;; every `bkt' call, the facts of a pull request, the fork and state checks,
;; and the sorting of `bkt' and fetch errors into kinds.  `bkt' runs only
;; through `pr-review-bitbucket--api'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'pr-review-git)
(require 'pr-review-host)

(cl-defmethod pr-review-host-parse-link ((_host (eql bitbucket)) text)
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

(cl-defmethod pr-review-host-link ((_host (eql bitbucket)) workspace repo id)
  "Return the canonical link of pull request ID of WORKSPACE/REPO.
It is `https://bitbucket.org/<ws>/<repo>/pull-requests/<id>', with no
path, query or fragment after the id."
  (format "https://bitbucket.org/%s/%s/pull-requests/%s" workspace repo id))

(cl-defmethod pr-review-host-remote-names-p ((_host (eql bitbucket)) url workspace repo)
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

(cl-defmethod pr-review-host-error-message ((_host (eql bitbucket)) id what stderr)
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
with :title, :author, :author-id (the account uuid of the author),
:description, :state (see `pr-review-bitbucket--state'), :source and
:destination (branch names), :source-hash, :destination-hash (short
hashes), :source-repository (the full name of the source repository),
:from-fork (non-nil when it is not the destination repository, the pull
request's) and :closed-by (the name of who merged or declined it)."
  (let* ((get (apply-partially #'pr-review-bitbucket--get json))
         (source-repository (funcall get 'source 'repository 'full_name))
         (repository (funcall get 'destination 'repository 'full_name)))
    (list :title (funcall get 'title)
          :author (funcall get 'author 'display_name)
          :author-id (funcall get 'author 'uuid)
          :description (funcall get 'description)
          :state (pr-review-bitbucket--state (funcall get 'state))
          :source (funcall get 'source 'branch 'name)
          :destination (funcall get 'destination 'branch 'name)
          :source-hash (funcall get 'source 'commit 'hash)
          :destination-hash (funcall get 'destination 'commit 'hash)
          :source-repository source-repository
          :from-fork (not (equal (and source-repository (downcase source-repository))
                                 (and repository (downcase repository))))
          :closed-by (funcall get 'closed_by 'display_name))))

(defun pr-review-bitbucket--state (state)
  "Return the facts' :state for STATE, the `state' of the API.
`OPEN', `MERGED' and `DECLINED' are `open', `merged' and `closed'.
Another, such as `SUPERSEDED', stays the string, which
`pr-review-bitbucket--check-state' refuses."
  (pcase state
    ("OPEN" 'open)
    ("MERGED" 'merged)
    ("DECLINED" 'closed)
    (_ state)))

;;;; bkt

(defcustom pr-review-bitbucket-program "bkt"
  "The `bkt' program that reads the Bitbucket API."
  :type 'string
  :group 'pr-review)

(defcustom pr-review-bitbucket-timeout 15
  "Seconds after which a `bkt' call is stopped and counts as timed out."
  :type 'number
  :group 'pr-review)

(define-error 'pr-review-bitbucket-error "Bitbucket request failed" 'pr-review-host-error)

(defun pr-review-bitbucket--parse-json (text)
  "Parse TEXT as JSON into alists and lists, with null and false as nil."
  (if (string-blank-p text)
      nil
    (json-parse-string text :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun pr-review-bitbucket--arguments (path method body)
  "Return the arguments of `bkt' for `bkt api PATH'.
METHOD and BODY, when non-nil, add `-X METHOD --input BODY'."
  (append (list "api" path)
          (when method (list "-X" method))
          (when body (list "--input" body))))

(defun pr-review-bitbucket--finish (arguments out err exit callback)
  "Log the `bkt' call with ARGUMENTS and pass its result to CALLBACK.
ARGUMENTS are those of `pr-review-bitbucket--arguments'; the second is
the API path.  OUT and ERR are its output and error output, EXIT its
exit code or a string that says why it ended.  CALLBACK gets the parsed
JSON and nil, or nil and the error plist (:kind KIND :err ERR :path
PATH)."
  (pr-review-git-log default-directory (cons pr-review-bitbucket-program arguments) exit err)
  (let ((path (cadr arguments))
        result error)
    (if (eql exit 0)
        (condition-case parse-error
            (setq result (pr-review-bitbucket--parse-json out))
          (error (setq error (list :kind 'other
                                   :err (format "bkt returned no JSON: %s"
                                                (error-message-string parse-error))
                                   :path path))))
      (setq error (list :kind (pr-review-bitbucket-error-kind err) :err err :path path)))
    (funcall callback result error)))

(defun pr-review-bitbucket--start (arguments callback)
  "Start `bkt' with ARGUMENTS and return its process.
ARGUMENTS are those of `pr-review-bitbucket--arguments'.  CALLBACK is
called as in `pr-review-bitbucket--finish' when the process ends or
after `pr-review-bitbucket-timeout' seconds."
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
                 (if timed-out
                     (pr-review-bitbucket--finish
                      arguments "" (format "bkt timed out after %s s\n%s"
                                           pr-review-bitbucket-timeout err)
                      "timeout" callback)
                   (pr-review-bitbucket--finish
                    arguments out err (process-exit-status process) callback))))))))
    (setq timer (run-at-time pr-review-bitbucket-timeout nil
                             (lambda ()
                               (when (process-live-p process)
                                 (setq timed-out t)
                                 (delete-process process)))))
    process))

(defun pr-review-bitbucket--api (path &optional callback method body)
  "Run `bkt api PATH' and return its parsed JSON.
PATH is an API path such as `/repositories/<ws>/<repo>/pullrequests/<id>'.
METHOD, such as \"POST\", and BODY, a JSON string, are sent with
`-X METHOD --input BODY'; without them the call is a GET.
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
      (pr-review-bitbucket--start (pr-review-bitbucket--arguments path method body) callback)
    (let* ((outcome nil)
           (process (pr-review-bitbucket--start
                     (pr-review-bitbucket--arguments path method body)
                     (lambda (result error) (setq outcome (list result error))))))
      (unwind-protect
          (while (not outcome)
            (accept-process-output process 0.05))
        (when (process-live-p process)
          (delete-process process)))
      (when (cadr outcome)
        (signal 'pr-review-bitbucket-error (cadr outcome)))
      (car outcome))))

;;;; Pull request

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

;;;; Checks

(defun pr-review-bitbucket--check-not-fork (workspace repo id facts)
  "Signal a `user-error' when pull request ID of WORKSPACE/REPO is from a fork.
FACTS are its facts, see `pr-review-bitbucket-pull-request-facts'."
  (let ((full-name (concat workspace "/" repo))
        (source-repository (plist-get facts :source-repository)))
    ;; These texts end with a period, so they go through "%s".
    (when (and source-repository (not (string= source-repository full-name)))
      (user-error "%s" (format "#%s comes from the fork %s. %s"
                               id source-repository
                               (format "pr-review reviews only branches of %s." full-name))))))

(defun pr-review-bitbucket--check-state (id facts)
  "Signal a `user-error' when pull request ID is in no state pr-review knows.
FACTS are its facts."
  (let ((state (plist-get facts :state)))
    (unless (memq state (cons 'open pr-review-host-closed-states))
      (user-error "%s" (format "#%s is %s. pr-review knows only open, merged and declined %s"
                               id state "pull requests.")))))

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
;; request to try); the spec refuses it anyway, in
;; `pr-review-bitbucket--check-state'.

(cl-defmethod pr-review-host-fetch-refspecs ((_host (eql bitbucket)) workspace repo id facts)
  "Return what to fetch for pull request ID of WORKSPACE/REPO, or nil.
For a merged or declined pull request, return (:fetch-source S
:fetch-destination D), the full SHAs of :source-hash and
:destination-hash of FACTS (see `pr-review-bitbucket-full-sha').  For
another, return nil: its branches are fetched.  A failed expansion is a
`user-error' that names the hash."
  (when (memq (plist-get facts :state) pr-review-host-closed-states)
    (let ((expand
           (lambda (hash)
             (condition-case err
                 (pr-review-bitbucket-full-sha workspace repo hash)
               (pr-review-bitbucket-error
                (user-error "#%s: cannot expand commit %s to a full SHA: %s"
                            id hash (or (car (split-string (or (plist-get (cdr err) :err) "")
                                                           "\n" t "[ \t]+"))
                                        "no error output")))))))
      (list :fetch-source (funcall expand (plist-get facts :source-hash))
            :fetch-destination (funcall expand (plist-get facts :destination-hash))))))

;;;; Comments

;; Not `bkt pr comment': on Cloud it has no range and no comment on a
;; whole file.

(defun pr-review-bitbucket-comment-request (place body drafts)
  "Return the JSON object that posts a comment with BODY at PLACE.
PLACE is a neutral place of `pr-review-host-post-comment'.  The object
is an alist for `json-serialize': `content.raw' is BODY; PLACE nil
gives no `inline', (:file F) `inline.path' alone, lines N to M on the
new side `inline.to' M (and `start_to' N when N < M), on the old side
`inline.from' M (and `start_from' N).  DRAFTS adds `\"pending\": true'.
This function is pure."
  (let* ((file (plist-get place :file))
         (first (plist-get place :first))
         (last (plist-get place :last))
         (old (eq (plist-get place :side) 'old))
         (inline (when file
                   (append (list (cons 'path file))
                           (when last
                             (list (cons (if old 'from 'to) last)))
                           (when (and first last (< first last))
                             (list (cons (if old 'start_from 'start_to) first)))))))
    (append (list (list 'content (cons 'raw body)))
            (when inline (list (cons 'inline inline)))
            (when drafts (list (cons 'pending t))))))

(cl-defmethod pr-review-host-post-comment ((_host (eql bitbucket)) workspace repo id
                                           _commit place body drafts)
  "Post a comment with BODY at PLACE on pull request ID of WORKSPACE/REPO.
See `pr-review-host-post-comment' for PLACE, DRAFTS and the value; the
reviewed commit is not needed.  The
call is `POST /repositories/<ws>/<repo>/pullrequests/<id>/comments',
synchronous.  A failure signals `pr-review-bitbucket-error'."
  (let ((json (pr-review-bitbucket--api
               (format "/repositories/%s/%s/pullrequests/%s/comments" workspace repo id)
               nil "POST"
               (json-serialize (pr-review-bitbucket-comment-request place body drafts)))))
    (list :id (pr-review-bitbucket--get json 'id)
          :link (pr-review-bitbucket--get json 'links 'html 'href)
          :pending (and (pr-review-bitbucket--get json 'pending) t))))

;;;; Verdict

;; Bitbucket Cloud has no way to reopen a declined pull request, so
;; Decline asks first.
(cl-defmethod pr-review-host-verdicts ((_host (eql bitbucket)))
  "Return the verdicts of Bitbucket: Approve, Request changes, Decline."
  '((:verdict approve :label "Approve" :report "approved")
    (:verdict request-changes :label "Request changes" :report "changes requested")
    (:verdict close :label "Decline" :report "declined"
              :confirm "Decline #%s? Bitbucket cannot reopen a declined pull request. ")))

(defconst pr-review-bitbucket--verdict-calls
  '((approve . "approve") (request-changes . "request-changes") (close . "decline"))
  "The last part of the API path of each verdict Bitbucket has.")

(cl-defmethod pr-review-host-verdict ((_host (eql bitbucket)) workspace repo id _commit
                                      verdict)
  "Give VERDICT on pull request ID of WORKSPACE/REPO.
VERDICT is `approve', `request-changes' or `close'; the reviewed commit
is not used.  The call is
`POST /repositories/<ws>/<repo>/pullrequests/<id>/<call>', with CALL
`approve', `request-changes' or `decline', synchronous, with no body.
Bitbucket has no verdict `comment'.  A failure signals
`pr-review-bitbucket-error'."
  (let ((call (alist-get verdict pr-review-bitbucket--verdict-calls)))
    (unless call
      (error "Bitbucket has no verdict %S" verdict))
    (pr-review-bitbucket--api
     (format "/repositories/%s/%s/pullrequests/%s/%s" workspace repo id call)
     nil "POST")))

;;;; The adapter

(cl-defmethod pr-review-host-name ((_host (eql bitbucket)))
  "Return the name of Bitbucket."
  "Bitbucket")

(cl-defmethod pr-review-host-state-name ((_host (eql bitbucket)) state)
  "Return Bitbucket's word for STATE: \"open\", \"merged\" or \"declined\".
Another STATE, a string of the API, is returned in lower case."
  (pcase state
    ('open "open")
    ('merged "merged")
    ('closed "declined")
    (_ (downcase (format "%s" state)))))

(cl-defmethod pr-review-host-pull-request ((_host (eql bitbucket)) workspace repo id
                                           &optional callback)
  "Return the facts of pull request ID of WORKSPACE/REPO, read with `bkt'.
The API object is the JSON of `/repositories/<ws>/<repo>/pullrequests/<id>';
see `pr-review-bitbucket-pull-request-facts' for its facts.  With
CALLBACK, read asynchronously; see `pr-review-host-pull-request'."
  (let ((path (format "/repositories/%s/%s/pullrequests/%s" workspace repo id)))
    (if callback
        (pr-review-bitbucket--api
         path
         (lambda (json error)
           (funcall callback (and (not error) (pr-review-bitbucket-pull-request-facts json))
                    error)))
      (pr-review-bitbucket-pull-request-facts (pr-review-bitbucket--api path)))))

(cl-defmethod pr-review-host-current-user ((_host (eql bitbucket)))
  "Return the account uuid of the Bitbucket user, `.uuid' of `/user'."
  (alist-get 'uuid (pr-review-bitbucket--api "/user")))

(cl-defmethod pr-review-host-check ((_host (eql bitbucket)) workspace repo id facts)
  "Refuse pull request ID of WORKSPACE/REPO from a fork or in an unknown state.
FACTS are its facts."
  (pr-review-bitbucket--check-not-fork workspace repo id facts)
  (pr-review-bitbucket--check-state id facts))

;; Open check 2 of the peer review spec: the public API has no call that
;; publishes draft comments; "Finish review" in the browser does.
(cl-defmethod pr-review-host-capabilities ((_host (eql bitbucket)))
  "Return the capabilities of Bitbucket.
A verdict does not publish drafts, and waiting drafts do not block a
published comment."
  (list :publish-drafts nil :drafts-block-publishing nil))

;; A pending comment is visible only to its author, and the API has no
;; list of them.
(cl-defmethod pr-review-host-waiting-drafts ((_host (eql bitbucket)) _workspace _repo _id)
  "Return nil: Bitbucket cannot tell how many draft comments wait."
  nil)

(provide 'pr-review-bitbucket)
;;; pr-review-bitbucket.el ends here
