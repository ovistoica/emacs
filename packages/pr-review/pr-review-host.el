;;; pr-review-host.el --- The code host seam of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; Every operation of pr-review on a code host, such as Bitbucket, goes
;; through the generic functions here.  Each takes the host symbol first,
;; and each host is an adapter of `(eql HOST)' methods:
;; `pr-review-bitbucket' is the Bitbucket adapter, `pr-review-github' the
;; GitHub adapter.  This module holds the generics and the host registry;
;; it calls no host and runs neither `bkt' nor `gh'.
;;
;; The facts plist of a pull request is what shared code reads of it,
;; never the host's JSON: :title, :author, :author-id (a string or a
;; number, compared with `equal' to `pr-review-host-current-user'),
;; :description, :state (the symbol `open', `merged' or `closed', or the
;; host's string for a state pr-review refuses, which the host's check
;; refuses before shared code sees it), :source and :destination (branch
;; names), :source-hash and :destination-hash (short or full hashes,
;; compared as prefixes of full SHAs), :source-repository, :from-fork
;; (non-nil when the source repository is not the pull request's
;; repository) and :closed-by (the name of who merged or closed it).
;; `pr-review-host-state-name' gives the host's word for a state.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defcustom pr-review-hosts '(bitbucket github)
  "The code hosts whose pull request links pr-review reads, in order.
Parsing a link tries each host in turn; the first that parses it owns
the link.  Each host is a symbol with methods of the generics of
`pr-review-host'."
  :type '(repeat symbol)
  :group 'pr-review)

(define-error 'pr-review-host-error "Code host request failed")

(defconst pr-review-host-closed-states '(merged closed)
  "The :state values of the facts of a pull request that is closed.
Compare with `memq': a state is a symbol.")

(defconst pr-review-host-bitbucket-states
  '(("OPEN" . open) ("MERGED" . merged) ("DECLINED" . closed))
  "Alist from a `state' string of the Bitbucket API to its :state symbol.
The Bitbucket adapter reads the API's states with it.  A `pr-review.eld'
written before states were symbols stores these strings, so
`pr-review-git-read-state' reads old state files with it too.")

(defconst pr-review-host-default 'bitbucket
  "The code host of a review that names none: Bitbucket.
A `pr-review.eld' written before GitHub was a code host has no :host,
and callers from that time pass no host; both mean Bitbucket.")

(defun pr-review-host-of (state)
  "Return the code host of the review whose `pr-review.eld' is STATE.
It is the symbol of :host; a review without it is a review on
`pr-review-host-default'."
  (or (plist-get state :host) pr-review-host-default))

;;;; The generics

(cl-defgeneric pr-review-host-name (host)
  "Return the name of HOST for a user, such as \"Bitbucket\".")

(cl-defgeneric pr-review-host-state-name (host state)
  "Return the word of HOST for STATE, for a user.
STATE is the :state of the facts of a pull request: `open', `merged' or
`closed'.  Bitbucket says \"declined\" for `closed'.")

(cl-defgeneric pr-review-host-parse-link (host text)
  "Parse TEXT as the link of a pull request of HOST.
Return (:workspace WS :repo REPO :id ID), with ID a number, or nil.")

(cl-defgeneric pr-review-host-link (host workspace repo id)
  "Return the canonical link of pull request ID of WORKSPACE/REPO on HOST.")

(cl-defgeneric pr-review-host-remote-names-p (host url workspace repo)
  "Return non-nil when the remote URL names WORKSPACE/REPO of HOST.
It chooses the local clone of a pull request, and the remote of a
review that it fetches from.")

(cl-defgeneric pr-review-host-pull-request (host workspace repo id &optional callback)
  "Read pull request ID of WORKSPACE/REPO from HOST and return its facts.
The facts are a plist; see the Commentary of `pr-review-host'.  A failed
read signals a `pr-review-host-error' with the data
\(:kind KIND :err TEXT :path WHAT).  With CALLBACK, read asynchronously
and return the process or nil; CALLBACK gets the facts and nil, or nil
and the error data.")

(cl-defgeneric pr-review-host-current-user (host)
  "Return the id of the user authenticated on HOST.
It compares with the :author-id of the facts.  A failed read signals a
`pr-review-host-error'.")

(cl-defgeneric pr-review-host-check (host workspace repo id facts)
  "Signal a `user-error' when pull request ID of WORKSPACE/REPO is not reviewable.
FACTS are its facts from HOST.  It runs before open and refresh: a pull
request in a state pr-review does not know is refused, and on a host
that cannot fetch it (Bitbucket), a pull request from a fork.")

(cl-defgeneric pr-review-host-fetch-refspecs (host workspace repo id facts)
  "Return what to fetch for pull request ID of WORKSPACE/REPO on HOST.
FACTS are its facts.  Return nil to fetch the branches :source and
:destination of FACTS, else (:fetch-source S :fetch-destination D), what
to fetch in their place.  Each of S and D is a branch name, a full ref
such as `refs/pull/7/head', or a full commit SHA.  A failure is a
`user-error'.")

(cl-defgeneric pr-review-host-post-comment (host workspace repo id commit place body drafts)
  "Post one comment with BODY on pull request ID of WORKSPACE/REPO on HOST.
COMMIT is the full SHA of the reviewed commit, the commit the comment
is about; a host may ignore it.
PLACE is a neutral place: nil for the pull request, (:file F) for a
whole file, or (:file F :side SIDE :first N :last M) for lines N to M
of F on SIDE, `new' or `old'; see `pr-review-notes-comment-place'.
With DRAFTS non-nil, ask for a draft comment, which only its author
sees until it is published on the host.  Return (:id ID :link LINK
:pending PENDING): the comment's id, its link in the browser and
whether it is still a draft.  A failure signals a
`pr-review-host-error' with the data (:kind KIND :err TEXT :path WHAT).")

(cl-defgeneric pr-review-host-verdicts (host)
  "Return the verdicts HOST offers, in the order a user sees them.
Each is a plist (:verdict SYMBOL :label LABEL :report TEXT :confirm
QUESTION): SYMBOL is a verdict of `pr-review-host-verdict', LABEL its
choice, TEXT the report after `#N ', such as \"approved\".  :confirm,
when present, is a `yes-or-no-p' question asked before the verdict,
with %s for the id of the pull request.")

(cl-defgeneric pr-review-host-verdict (host workspace repo id commit verdict)
  "Give VERDICT on pull request ID of WORKSPACE/REPO on HOST.
VERDICT is `approve', `request-changes', `comment' (publish the draft
comments with no decision) or `close' (close it unmerged); a host
offers those of `pr-review-host-verdicts'.  COMMIT is the full SHA of
the reviewed commit, the one the verdict is about, or nil when it is
unknown; a host may ignore it.  The value is not used.  A
failure signals a `pr-review-host-error' with the data
\(:kind KIND :err TEXT :path WHAT).")

(cl-defgeneric pr-review-host-waiting-drafts (host workspace repo id)
  "Return how many draft comments of the reviewer wait on HOST.
They wait on pull request ID of WORKSPACE/REPO.  Return nil when HOST
cannot tell; shared code then counts the notes posted as drafts.")

(cl-defgeneric pr-review-host-capabilities (host)
  "Return the capabilities of HOST, a plist of flags.
:publish-drafts non-nil means that a verdict publishes the reviewer's
draft comments; without it, drafts wait for the host's browser.
:drafts-block-publishing non-nil means that HOST refuses a published
comment while draft comments of the reviewer wait.")

(cl-defgeneric pr-review-host-error-message (host id what text)
  "Return the `user-error' text for pull request ID when WHAT failed on HOST.
WHAT names the step, such as \"fetch\" or \"Bitbucket request\".  TEXT is
the error output of the step: the :err of a `pr-review-host-error', or
the error output of git.")

;;;; Shared checks

(defun pr-review-host-check-state (host id facts)
  "Signal a `user-error' when pull request ID is in no state pr-review knows.
FACTS are its facts from HOST.  The text names the known states in
HOST's words; see `pr-review-host-state-name'."
  (let ((state (plist-get facts :state)))
    (unless (memq state '(open merged closed))
      (let ((name (lambda (known) (pr-review-host-state-name host known))))
        ;; The text ends with a period, so it goes through "%s".
        (user-error "%s" (format "#%s is %s. pr-review knows only %s, %s and %s pull requests."
                                 id state (funcall name 'open) (funcall name 'merged)
                                 (funcall name 'closed)))))))

(defun pr-review-host-from-fork-p (source-repository repository)
  "Return non-nil when SOURCE-REPOSITORY is not REPOSITORY.
Both are full names, such as \"owner/repo\", compared ignoring case.  A
nil SOURCE-REPOSITORY, such as a deleted fork's, is a fork."
  (not (and source-repository repository
            (string= (downcase source-repository) (downcase repository)))))

;;;; Waiting for a call

;; Emacs runs the sentinel of a finished process only when no other
;; input is waiting.  While another process keeps sending output, as an
;; ECA chat or a language server does, the sentinel may wait for a long
;; time, or for ever.  A synchronous call to a code host therefore does
;; not wait for the sentinel: once its process has ended, it finishes
;; the call itself.

(defun pr-review-host-finish-once (finish)
  "Return a function of a process that calls FINISH with it only once.
The adapters run the end of a call to their code host through it, from
the sentinel or from `pr-review-host-wait', whichever comes first."
  (let ((finished nil))
    (lambda (process)
      (unless finished
        (setq finished t)
        (funcall finish process)))))

(defun pr-review-host-wait (process finish done-p)
  "Wait until DONE-P returns non-nil, for the call to a code host in PROCESS.
FINISH is the function of `pr-review-host-finish-once' that ends the
call; its sentinel calls it too.  Once PROCESS has ended, read the rest
of its output and call FINISH, without waiting for the sentinel.  On a
quit or an error, delete PROCESS when it still runs."
  (unwind-protect
      (while (not (funcall done-p))
        (if (process-live-p process)
            (accept-process-output process 0.05)
          (while (accept-process-output process 0 nil t))
          (funcall finish process)))
    (when (process-live-p process)
      (delete-process process))))

;;;; The registry

(defun pr-review-host-read-link (text)
  "Parse TEXT as a pull request link of a host of `pr-review-hosts'.
Try each host in order; the first that parses TEXT owns it.  Return
\(:host HOST :workspace WS :repo REPO :id ID), or nil."
  (seq-some (lambda (host)
              (when-let* ((parsed (pr-review-host-parse-link host text)))
                (cons :host (cons host parsed))))
            pr-review-hosts))

(defun pr-review-host--naming-remotes (host remotes workspace repo)
  "Return the entries of REMOTES whose URL names WORKSPACE/REPO of HOST.
REMOTES is an alist from a remote name to its URL.  See
`pr-review-host-remote-names-p'."
  (seq-filter (lambda (remote)
                (pr-review-host-remote-names-p host (cdr remote) workspace repo))
              remotes))

(defun pr-review-host-choose-clones (host candidates workspace repo &optional overrides)
  "Return the clones among CANDIDATES that belong to WORKSPACE/REPO of HOST.
CANDIDATES is a list of (DIRECTORY . REMOTES), where REMOTES is an alist
from a remote name to its URL, as `pr-review-git-remotes' returns.
OVERRIDES is an alist from \"<ws>/<repo>\" to a clone directory, as
`pr-review-clone-directories'.  When it names WORKSPACE/REPO, return a
list of that one directory.  Otherwise return the directories with a
remote, any remote, whose URL names WORKSPACE/REPO (see
`pr-review-host-remote-names-p'), in the order of CANDIDATES."
  (if-let* ((override (assoc (concat workspace "/" repo) overrides)))
      (list (cdr override))
    (mapcar #'car
            (seq-filter (lambda (candidate)
                          (pr-review-host--naming-remotes
                           host (cdr candidate) workspace repo))
                        candidates))))

(defun pr-review-host-review-remote (host remotes workspace repo)
  "Return the name of the remote that a review of WORKSPACE/REPO fetches from.
REMOTES is an alist from a remote name to its URL, in `git remote'
order.  The remote is the one whose URL names WORKSPACE/REPO of HOST
\(see `pr-review-host-remote-names-p'); `origin' when several do, else
the first of them.  When none does, as for a clone of
`pr-review-clone-directories', it is `origin', else the first remote,
else nil."
  (let ((names (mapcar #'car (or (pr-review-host--naming-remotes host remotes workspace repo)
                                 remotes))))
    (if (member "origin" names) "origin" (car names))))

(defconst pr-review-host--word-separators "[][[:space:]\"'<>(){}`]+"
  "Regexp of the characters around a link inside a text.")

(defun pr-review-host-find-link (text)
  "Return the first pull request link inside TEXT, or nil.
TEXT is cut at whitespace, quotes and brackets; the first piece that
`pr-review-host-read-link' parses, as it is or without the punctuation
that ends a sentence, is the link."
  (seq-some (lambda (piece)
              (seq-find #'pr-review-host-read-link
                        (list piece (string-trim-right piece "[.,;:!?]+"))))
            (split-string text pr-review-host--word-separators t)))

(provide 'pr-review-host)
;;; pr-review-host.el ends here
