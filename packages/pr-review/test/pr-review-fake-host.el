;;; pr-review-fake-host.el --- A fake code host for pr-review tests -*- lexical-binding: t; -*-

;;; Commentary:

;; The code host `fake': `(eql fake)' methods of the generics of
;; `pr-review-host' over the in-memory plist `pr-review-fake-host'.  Its
;; links read `fake:<ws>/<repo>/<id>'.  Its pull request points at the git
;; fixture's `origin', so tests of shared code open, refresh and check a
;; review without `bkt'.  Add `fake' to `pr-review-hosts' to use it.

;;; Code:

(require 'pr-review-host)
(require 'pr-review-fixture
         (expand-file-name "pr-review-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar pr-review-fake-host nil
  "The state of the fake code host, a plist.
:origin is the remote URL that names the fake repository, :facts the
facts plist of its pull request, :user the id of the current user and
:fail a list of the operations that fail: `pull-request',
`current-user', `verdict' and `waiting-drafts'.

A verdict is recorded in :verdicts, oldest first, as the symbol
`approve', `request-changes', `comment' or `close'; a failed one
records nothing; :verdict-commits gets the reviewed commit of each
verdict.  :offered-verdicts is the list of
`pr-review-host-verdicts'; by default Approve, Request changes and
Decline (`close', with a question), as Bitbucket's.  :capabilities is
the plist of `pr-review-host-capabilities', such as (:publish-drafts t
:drafts-block-publishing t); nil (drafts are not published by a
verdict) by default.  :waiting-drafts is the count of
`pr-review-host-waiting-drafts', nil (the host cannot tell) by
default.

Posting a comment counts :comment-calls up and records the comment in
:comments, oldest first, as (:id ID :place PLACE :body BODY :drafts
DRAFTS :commit COMMIT), COMMIT the reviewed commit it was given.
:fail-comment N makes the Nth call fail, counted over all calls; a
failed call records nothing.  :publishes-drafts non-nil
answers each comment as published, even when drafts were asked for.")

(define-error 'pr-review-fake-host-error "Fake code host request failed"
              'pr-review-host-error)

(defun pr-review-fake-host-setup (fixture &rest fields)
  "Make the fake host serve FIXTURE's pull request, and return its state.
FIELDS is a plist that replaces keys of the state; see
`pr-review-fake-host'.  The facts are those of FIXTURE's pull request,
opened by the user `{agent}'; the current user is `{agent}' too."
  (setq pr-review-fake-host
        (list :origin (plist-get fixture :origin)
              :facts (list :title "The fixture pull request"
                           :author "Agent"
                           :author-id "{agent}"
                           :description "Changes for the fixture."
                           :state 'open
                           :source (plist-get fixture :source)
                           :destination (plist-get fixture :destination)
                           :source-hash (substring (pr-review-fixture-git
                                                    (plist-get fixture :agent) "rev-parse"
                                                    (plist-get fixture :source))
                                                   0 12)
                           :destination-hash "000000000000")
              :user "{agent}"
              :fail nil))
  (while fields
    (setq pr-review-fake-host
          (plist-put pr-review-fake-host (pop fields) (pop fields))))
  pr-review-fake-host)

(defun pr-review-fake-host-link (fixture)
  "Return the fake link of FIXTURE's pull request, in workspace `fixture'."
  (format "fake:fixture/repo/%d" (plist-get fixture :id)))

(defun pr-review-fake-host--error (operation)
  "Return the error data of a failed OPERATION of the fake host."
  (list :kind 'other :err (format "fake %s failed\n" operation) :path (symbol-name operation)))

(defun pr-review-fake-host--fails-p (operation)
  "Return non-nil when OPERATION of the fake host is switched to fail."
  (memq operation (plist-get pr-review-fake-host :fail)))

(cl-defmethod pr-review-host-name ((_host (eql fake)))
  "Return the name of the fake host."
  "Fake")

(cl-defmethod pr-review-host-state-name ((_host (eql fake)) state)
  "Return the fake host's word for STATE, its symbol's name: \"closed\"."
  (format "%s" state))

(cl-defmethod pr-review-host-parse-link ((_host (eql fake)) text)
  "Parse TEXT as a fake link `fake:<ws>/<repo>/<id>'."
  (let ((text (string-trim text)))
    (when (string-match (rx bos "fake:" (group (+ (not (in "/" space)))) "/"
                            (group (+ (not (in "/" space)))) "/" (group (+ digit)) eos)
                        text)
      (list :workspace (match-string 1 text) :repo (match-string 2 text)
            :id (string-to-number (match-string 3 text))))))

(cl-defmethod pr-review-host-link ((_host (eql fake)) workspace repo id)
  "Return the fake link of pull request ID of WORKSPACE/REPO."
  (format "fake:%s/%s/%s" workspace repo id))

(cl-defmethod pr-review-host-remote-names-p ((_host (eql fake)) url _workspace _repo)
  "Return non-nil when URL is the :origin of `pr-review-fake-host'."
  (and (stringp url)
       (equal (directory-file-name (expand-file-name url))
              (directory-file-name (expand-file-name
                                    (plist-get pr-review-fake-host :origin))))))

(cl-defmethod pr-review-host-pull-request ((_host (eql fake)) _workspace _repo _id
                                           &optional callback)
  "Return the facts of `pr-review-fake-host', or pass them to CALLBACK."
  (let ((error (and (pr-review-fake-host--fails-p 'pull-request)
                    (pr-review-fake-host--error 'pull-request)))
        (facts (copy-sequence (plist-get pr-review-fake-host :facts))))
    (cond (callback (if error (funcall callback nil error) (funcall callback facts nil)) nil)
          (error (signal 'pr-review-fake-host-error error))
          (t facts))))

(cl-defmethod pr-review-host-current-user ((_host (eql fake)))
  "Return the :user of `pr-review-fake-host'."
  (when (pr-review-fake-host--fails-p 'current-user)
    (signal 'pr-review-fake-host-error (pr-review-fake-host--error 'current-user)))
  (plist-get pr-review-fake-host :user))

(cl-defmethod pr-review-host-post-comment ((_host (eql fake)) workspace repo id
                                           commit place body drafts)
  "Record a comment with BODY at PLACE on pull request ID of WORKSPACE/REPO.
COMMIT is the reviewed commit, recorded only; DRAFTS asks for a draft.
See `pr-review-fake-host' for the switches."
  (let ((call (1+ (or (plist-get pr-review-fake-host :comment-calls) 0))))
    (setq pr-review-fake-host (plist-put pr-review-fake-host :comment-calls call))
    (when (eql call (plist-get pr-review-fake-host :fail-comment))
      (signal 'pr-review-fake-host-error (pr-review-fake-host--error 'post-comment)))
    (let ((comment-id (+ 100 call)))
      (setq pr-review-fake-host
            (plist-put pr-review-fake-host :comments
                       (append (plist-get pr-review-fake-host :comments)
                               (list (list :id comment-id :place place :body body
                                           :drafts drafts :commit commit)))))
      (list :id comment-id
            :link (format "fake:%s/%s/%s/comments/%s" workspace repo id comment-id)
            :pending (and drafts (not (plist-get pr-review-fake-host :publishes-drafts)))))))

(defconst pr-review-fake-host-default-verdicts
  '((:verdict approve :label "Approve" :report "approved")
    (:verdict request-changes :label "Request changes" :report "changes requested")
    (:verdict close :label "Decline" :report "declined"
              :confirm "Decline #%s? Fake cannot reopen a declined pull request. "))
  "The verdicts of the fake host when :offered-verdicts is nil.")

(cl-defmethod pr-review-host-verdicts ((_host (eql fake)))
  "Return the :offered-verdicts of `pr-review-fake-host', or the default."
  (or (plist-get pr-review-fake-host :offered-verdicts)
      pr-review-fake-host-default-verdicts))

(cl-defmethod pr-review-host-waiting-drafts ((_host (eql fake)) _workspace _repo _id)
  "Return the :waiting-drafts of `pr-review-fake-host'.
Fail when `waiting-drafts' is in :fail."
  (when (pr-review-fake-host--fails-p 'waiting-drafts)
    (signal 'pr-review-fake-host-error (pr-review-fake-host--error 'waiting-drafts)))
  (plist-get pr-review-fake-host :waiting-drafts))

(cl-defmethod pr-review-host-verdict ((_host (eql fake)) _workspace _repo _id commit verdict)
  "Record VERDICT in :verdicts, or fail when `verdict' is in :fail.
COMMIT, the reviewed commit, is recorded in :verdict-commits."
  (when (pr-review-fake-host--fails-p 'verdict)
    (signal 'pr-review-fake-host-error (pr-review-fake-host--error 'verdict)))
  (setq pr-review-fake-host
        (plist-put pr-review-fake-host :verdicts
                   (append (plist-get pr-review-fake-host :verdicts) (list verdict))))
  (setq pr-review-fake-host
        (plist-put pr-review-fake-host :verdict-commits
                   (append (plist-get pr-review-fake-host :verdict-commits)
                           (list commit)))))

(cl-defmethod pr-review-host-capabilities ((_host (eql fake)))
  "Return the :capabilities of `pr-review-fake-host'."
  (plist-get pr-review-fake-host :capabilities))

(cl-defmethod pr-review-host-check ((_host (eql fake)) _workspace _repo _id _facts)
  "Accept every pull request of the fake host."
  nil)

(cl-defmethod pr-review-host-fetch-refspecs ((_host (eql fake)) _workspace _repo _id _facts)
  "Fetch the fake pull request by its branch names."
  nil)

(cl-defmethod pr-review-host-error-message ((_host (eql fake)) id what stderr)
  "Return the error text for pull request ID when WHAT failed with STDERR."
  (format "#%s: %s failed on the fake host: %s" id what
          (or (car (split-string stderr "\n" t)) "no error output")))

(provide 'pr-review-fake-host)
;;; pr-review-fake-host.el ends here
