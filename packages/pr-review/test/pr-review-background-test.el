;;; pr-review-background-test.el --- Tests of the background check -*- lexical-binding: t; -*-

;;; Commentary:

;; The background check that runs when a review status buffer is created:
;; the pure choice of its message, the asynchronous call through a spy on
;; `pr-review-bitbucket--api', and the first status buffer of an Emacs
;; session, in a child Emacs that loads pr-review the way the config does.

;;; Code:

(require 'buttercup)
(require 'pr-review)
(require 'pr-review-fixture
         (expand-file-name "pr-review-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defconst pr-review-background-test--reviewed "a1b2c3d4e5f60718293a4b5c6d7e8f9012345678"
  "A reviewed commit.")

(defun pr-review-background-test--object (state hash &optional closed-by)
  "Return the facts of a pull request in STATE with source HASH.
CLOSED-BY is the display name of who merged or declined it."
  (list :state state :source-hash hash :closed-by closed-by))

(describe "pr-review-background-check-text"
  (it "says nothing for an open pull request at the reviewed commit"
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             (pr-review-background-test--object 'open "a1b2c3d4e5f6") nil)
            :to-be nil))

  (it "says that an open pull request has new commits"
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             (pr-review-background-test--object 'open "ffffffffffff") nil)
            :to-equal "#14593 has new commits. Type R to refresh."))

  (it "says who merged a pull request with a newer source commit, and what to type"
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             (pr-review-background-test--object 'merged "ffffffffffff" "Ann Lee") nil)
            :to-equal
            "#14593 was merged by Ann Lee. Type R for its final version, C-c r f to finish."))

  (it "says who declined a pull request with a newer source commit, and what to type"
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             (pr-review-background-test--object 'closed "ffffffffffff" "Ann Lee") nil)
            :to-equal
            "#14593 was declined by Ann Lee. Type R for its final version, C-c r f to finish."))

  (it "says only who merged a pull request with nothing new"
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             (pr-review-background-test--object 'merged "a1b2c3d4e5f6" "Ann Lee") nil)
            :to-equal "#14593 was merged by Ann Lee."))

  (it "says only who declined a pull request with nothing new"
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             (pr-review-background-test--object 'closed "a1b2c3d4e5f6" "Ann Lee") nil)
            :to-equal "#14593 was declined by Ann Lee."))

  (it "names the state with the word of the review's host"
    (cl-defmethod pr-review-host-state-name ((_host (eql background-test)) _state) "shut")
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             (pr-review-background-test--object 'closed "a1b2c3d4e5f6" "Ann Lee") nil
             'background-test)
            :to-equal "#14593 was shut by Ann Lee."))

  (it "says that Bitbucket could not be reached when the request failed"
    (expect (pr-review-background-check-text
             14593 pr-review-background-test--reviewed
             nil '(:kind timeout :err "bkt timed out after 15 s\n" :path "/x"))
            :to-equal "#14593: could not reach Bitbucket")))

(describe "The background check of a review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (pr-review-fixture-agent-push fixture 'commit-on-top))
    (spy-on 'pr-review-bitbucket--api
            :and-call-fake (lambda (_path &optional callback)
                             (funcall callback (pr-review-fixture-pull-request fixture) nil)))
    (spy-on 'message))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "asks Bitbucket once, asynchronously, when the buffer is created, and not on g"
    (pr-review-fixture-with-environment
      (let ((pr-review-background-check t))
        (pr-review-status-fixture-show worktree)
        (expect (spy-calls-count 'pr-review-bitbucket--api) :to-equal 1)
        (expect (spy-calls-args-for 'pr-review-bitbucket--api 0)
                :to-equal (list "/repositories/fixture/repo/pullrequests/1"
                                (cadr (spy-calls-args-for 'pr-review-bitbucket--api 0))))
        (expect (functionp (cadr (spy-calls-args-for 'pr-review-bitbucket--api 0)))
                :to-be-truthy)
        (expect 'message :to-have-been-called-with
                "%s" "#1 has new commits. Type R to refresh.")
        (pr-review-status-fixture-press "g")
        (expect (spy-calls-count 'pr-review-bitbucket--api) :to-equal 1))))

  (it "does not ask again when the status buffer that exists is shown again"
    (pr-review-fixture-with-environment
      (let ((pr-review-background-check t))
        (pr-review-status-fixture-show worktree)
        (pr-review-status-fixture-show worktree)
        (expect (spy-calls-count 'pr-review-bitbucket--api) :to-equal 1))))

  (it "is not run for the status buffer of a repository that is not a review"
    (pr-review-fixture-with-environment
      (let ((pr-review-background-check t))
        (pr-review-status-fixture-show (plist-get fixture :clone))
        (expect 'pr-review-bitbucket--api :not :to-have-been-called))))

  (it "reports a failed request in the echo area"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-call-fake (lambda (path &optional callback)
                               (funcall callback nil (list :kind 'other :err "boom\n"
                                                           :path path))))
      (let ((pr-review-background-check t))
        (pr-review-status-fixture-show worktree))
      (expect 'message :to-have-been-called-with
              "%s" "#1: could not reach Bitbucket")))

  (it "reports a request that cannot start, and the buffer still opens"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-call-fake (lambda (&rest _) (user-error "Cannot find `bkt' on `exec-path'")))
      (let ((pr-review-background-check t))
        (expect (bufferp (pr-review-status-fixture-show worktree)) :to-be-truthy))
      (expect 'message :to-have-been-called-with
              "%s" "#1: could not reach Bitbucket"))))

(defun pr-review-background-test--child-emacs (worktree)
  "Show the status buffer of WORKTREE in a child Emacs that loads pr-review on use.
The child loads pr-review as `setup-pr-review.el' does, from
`magit-status-mode-hook' when the first status buffer is set up, with
`pr-review-bitbucket--api' replaced by a fake.  Return its output: one
line per call of the API and of the interrupted-refresh check."
  (let* ((program
          `(progn
             (setq load-path ',load-path)
             (autoload 'pr-review-status-maybe-enable "pr-review" nil t)
             (add-hook 'magit-status-mode-hook #'pr-review-status-maybe-enable)
             (with-eval-after-load 'pr-review
               (advice-add 'pr-review-check-interrupted :before
                           (lambda (&rest _) (princ "interrupted-check\n")))
               (advice-add 'pr-review-bitbucket--api :override
                           (lambda (path &optional callback)
                             (princ (format "api %s %s\n" path (functionp callback))))))
             (require 'magit)
             (magit-status-setup-buffer ,(file-name-as-directory worktree)))))
    (with-temp-buffer
      (let ((exit (call-process (expand-file-name invocation-name invocation-directory)
                                nil t nil "-Q" "--batch" "--eval" (prin1-to-string program))))
        (unless (eql exit 0)
          (error "Child Emacs failed: %s" (buffer-string)))
        (buffer-string)))))

(describe "The first review status buffer of an Emacs session"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "gets the background check and the interrupted-refresh check"
    (pr-review-fixture-with-environment
      (let ((output (pr-review-background-test--child-emacs worktree)))
        (expect output :to-match "^interrupted-check$")
        (expect output :to-match "^api /repositories/fixture/repo/pullrequests/1 t$")))))

;;; pr-review-background-test.el ends here
