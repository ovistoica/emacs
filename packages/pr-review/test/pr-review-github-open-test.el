;;; pr-review-github-open-test.el --- GitHub reviews on the fixture -*- lexical-binding: t; -*-

;;; Commentary:

;; `pr-review-open' on a GitHub link, with the real GitHub adapter and
;; the git fixture; `pr-review-github--api' answers from memory.  The
;; fixture's `origin' plays GitHub: it holds `refs/pull/1/head', and the
;; reviewer's clone reaches it by a URL that ends in `fixture/repo.git'.

;;; Code:

(require 'buttercup)
(require 'pr-review)
(require 'pr-review-fixture
         (expand-file-name "pr-review-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(defconst pr-review-github-open-test--link "https://github.com/fixture/repo/pull/1/files"
  "A link of the fixture's pull request on GitHub, with a path after the number.")

(defun pr-review-github-open-test--pull (fixture &rest fields)
  "Return the JSON of `GET /repos/fixture/repo/pulls/1' for FIXTURE.
Its head is the agent's tip of the source branch, its author the user
id 1.  FIELDS is an alist of top-level keys that replace those."
  (let ((json (list (cons 'title "The fixture pull request")
                    (cons 'body "Changes for the fixture.")
                    (cons 'state "open")
                    (cons 'merged nil)
                    (list 'user (cons 'login "agent") (cons 'id 1))
                    (list 'head (cons 'ref (plist-get fixture :source))
                          (cons 'sha (pr-review-fixture-git (plist-get fixture :agent)
                                                            "rev-parse"
                                                            (plist-get fixture :source)))
                          (list 'repo (cons 'full_name "fixture/repo")))
                    (list 'base (cons 'ref "main")
                          (cons 'sha (pr-review-fixture-git (plist-get fixture :agent)
                                                            "rev-parse" "main"))
                          (list 'repo (cons 'full_name "fixture/repo"))))))
    (dolist (field fields json)
      (setf (alist-get (car field) json) (cdr field)))))

(defun pr-review-github-open-test--serve (pull user)
  "Make `pr-review-github--api' answer the fixture's pull request with PULL.
`GET /user' answers USER as the id; `GET .../issues/1' a closing by
`ann'.  A call with a callback gets its answer through it."
  (spy-on 'pr-review-github--api
          :and-call-fake
          (lambda (path &optional callback &rest _)
            (let ((json (pcase path
                          ("/repos/fixture/repo/pulls/1" (funcall pull))
                          ("/repos/fixture/repo/issues/1" '((closed_by (login . "ann"))))
                          ("/user" `((id . ,user)))
                          (_ (error "Unexpected path %s" path)))))
              (if callback (progn (funcall callback json nil) nil) json)))))

(defun pr-review-github-open-test--push-pull-ref (fixture)
  "Let FIXTURE's agent push its source branch to `refs/pull/1/head' of origin."
  (pr-review-fixture-git (plist-get fixture :agent) "push" "-q" "-f" "origin"
                         (concat (plist-get fixture :source) ":refs/pull/1/head")))

(defconst pr-review-github-open-test--pending
  '((id . "PRR_new") (fullDatabaseId . "3591230000") (body . "") (comments (totalCount . 1)))
  "The pending review the posting test adds.")

(defconst pr-review-github-open-test--thread-link
  "https://github.com/fixture/repo/pull/1#discussion_r4974647936"
  "The link of the draft thread the posting test adds.")

(defun pr-review-github-open-test--answer-graphql (query variables record pending)
  "Return GitHub's answer to the GraphQL QUERY with VARIABLES.
A mutation calls RECORD with VARIABLES.  The pending review query
answers `pr-review-github-open-test--pending' when PENDING is
non-nil, else no pending review."
  (let ((case-fold-search nil))
    (cond
     ((string-match-p "addPullRequestReviewThread" query)
      (funcall record variables)
      `((data (addPullRequestReviewThread
               (thread (comments (nodes ((fullDatabaseId . "4974647936")
                                         (url . ,pr-review-github-open-test--thread-link)))))))))
     ((string-match-p "addPullRequestReview" query)
      (funcall record variables)
      `((data (addPullRequestReview (pullRequestReview ,@pr-review-github-open-test--pending)))))
     ((string-match-p "updatePullRequestReview" query)
      (funcall record variables)
      '((data (updatePullRequestReview (pullRequestReview (id . "PRR_new"))))))
     (t
      (let ((nodes (when pending (list pr-review-github-open-test--pending))))
        `((data (repository (pullRequest (id . "PR_node") (reviews (nodes ,@nodes)))))))))))

(defun pr-review-github-open-test--add-draft (git-dir)
  "Add a note to the review of GIT-DIR, posted as a draft that waits on GitHub."
  (let ((note (pr-review-notes-add git-dir '(:origin general :instruction "Overall fine."))))
    (pr-review-notes-mark-one-sent
     git-dir (plist-get note :id) (list :batch 1 :number 1 :time "2026-12-18T10:00:00+02:00"
                      :target 'github :target-title "GitHub (drafts)"
                      :comment-id "3591230000"
                      :comment-link "https://github.com/fixture/repo/pull/1" :pending t))))

(defun pr-review-github-open-test--spy-api (pull pending rest)
  "Make `pr-review-github--api' answer a verdict's calls.
`GET .../pulls/1' answers PULL; the pending review query answers
`pr-review-github-open-test--pending' when PENDING is non-nil, else
none.  Another REST call is passed to REST as (PATH METHOD BODY), and
REST's value is the answer; a mutation is an error."
  (spy-on 'pr-review-github--api
          :and-call-fake
          (lambda (path &optional _callback method body)
            (cond ((equal path "graphql")
                   (let ((json (json-parse-string body :object-type 'alist)))
                     (pr-review-github-open-test--answer-graphql
                      (alist-get 'query json) (alist-get 'variables json)
                      (lambda (variables) (error "Unexpected mutation %S" variables))
                      pending)))
                  ((and (equal path "/repos/fixture/repo/pulls/1") (null method)) pull)
                  (t (funcall rest (list path method body)))))))

(describe "A GitHub pull request"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone))
          worktree (pr-review-git-worktree-directory clone 1))
    (pr-review-fixture-with-environment
     ;; GitHub keeps refs/pull/1/head; the source branch is gone.
     (pr-review-github-open-test--push-pull-ref fixture)
     (pr-review-fixture-git (plist-get fixture :agent) "push" "-q" "origin" "--delete"
                            (plist-get fixture :source))
     (let ((github (expand-file-name "fixture/repo.git" (plist-get fixture :root))))
       (make-directory (file-name-directory github))
       (make-symbolic-link (plist-get fixture :origin) github)
       (pr-review-fixture-git clone "remote" "set-url" "origin" github)))
    (spy-on 'pr-review-magit-show)
    (spy-on 'pr-review-bitbucket--api)
    (spy-on 'message))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "is read by default"
    (expect pr-review-hosts :to-equal '(bitbucket github)))

  (it "opens as a peer review, fetched from refs/pull/1/head, then refreshes and undoes"
    (pr-review-fixture-with-environment
     (let* ((pr-review-clone-directories nil)
            (projectile-known-projects (list clone))
            (agent (plist-get fixture :agent))
            (first-tip (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source)))
       (pr-review-github-open-test--serve
        (lambda () (pr-review-github-open-test--pull fixture)) 2)
       (pr-review-open pr-review-github-open-test--link)
       (expect 'pr-review-magit-show :to-have-been-called-with worktree)
       (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
         (expect (plist-get state :host) :to-be 'github)
         (expect (plist-get state :link) :to-equal "https://github.com/fixture/repo/pull/1")
         (expect (plist-get state :kind) :to-be 'peer)
         (expect (plist-get state :remote) :to-equal "origin")
         (expect (plist-get state :state) :to-be 'open))
       (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
               :to-equal first-tip)
       (expect 'pr-review-bitbucket--api :not :to-have-been-called)
       ;; The agent pushes again; GitHub moves refs/pull/1/head.
       (pr-review-fixture-agent-push fixture 'commit-on-top)
       (pr-review-github-open-test--push-pull-ref fixture)
       (let ((default-directory worktree))
         (pr-review-refresh))
       (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
               :to-equal (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
       (expect (pr-review-fixture-git worktree "diff" "--name-only")
               :to-match "added-later.txt")
       (spy-on 'yes-or-no-p :and-return-value t)
       (let ((default-directory worktree))
         (pr-review-undo-refresh))
       (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
               :to-equal first-tip))))

  (it "opens the reviewer's own pull request as an agent review"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone)))
       (pr-review-github-open-test--serve
        (lambda () (pr-review-github-open-test--pull fixture)) 1)
       (pr-review-open pr-review-github-open-test--link)
       (expect (plist-get (pr-review-git-read-state (pr-review-git-state-file worktree))
                          :kind)
               :to-be 'agent))))

  (it "opens someone else's pull request from a fork as a peer review, and refreshes it"
    (pr-review-fixture-with-environment
     (let* ((pr-review-clone-directories nil)
            (projectile-known-projects (list clone))
            (agent (plist-get fixture :agent))
            (head (lambda ()
                    `(head (ref . "fix")
                           (sha . ,(pr-review-fixture-git agent "rev-parse"
                                                          pr-review-fixture-source))
                           (repo (full_name . "someone/repo"))))))
       (pr-review-github-open-test--serve
        (lambda () (pr-review-github-open-test--pull fixture (funcall head))) 2)
       (spy-on 'completing-read)
       (pr-review-open pr-review-github-open-test--link)
       (expect 'completing-read :not :to-have-been-called)
       (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
         (expect (plist-get state :kind) :to-be 'peer)
         (expect (plist-get state :source) :to-equal "fix"))
       (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
               :to-equal (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
       (pr-review-fixture-agent-push fixture 'commit-on-top)
       (pr-review-github-open-test--push-pull-ref fixture)
       (let ((default-directory worktree))
         (pr-review-refresh))
       (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
               :to-equal (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source)))))

  (it "asks the kind of the reviewer's own pull request from a deleted fork"
    (pr-review-fixture-with-environment
     (let* ((pr-review-clone-directories nil)
            (projectile-known-projects (list clone))
            (agent (plist-get fixture :agent))
            (head `(head (ref . ,pr-review-fixture-source)
                         (sha . ,(pr-review-fixture-git agent "rev-parse"
                                                        pr-review-fixture-source))
                         (repo))))
       (pr-review-github-open-test--serve
        (lambda () (pr-review-github-open-test--pull fixture head)) 1)
       ;; RET takes the default.
       (spy-on 'completing-read :and-call-fake
               (lambda (_prompt _collection &optional _pred _require _initial _hist default)
                 default))
       (pr-review-open pr-review-github-open-test--link)
       (expect (car (spy-calls-args-for 'completing-read 0)) :to-equal "Kind of review #1: ")
       (expect (plist-get (pr-review-git-read-state (pr-review-git-state-file worktree))
                          :kind)
               :to-be 'agent)
       (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
               :to-equal (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
       ;; The implementing worktree is a worktree of the clone on the
       ;; source branch, as for any pull request.
       (expect (pr-review--implementing-worktree worktree)
               :to-throw 'user-error
               (list (format "No implementing worktree for %s" pr-review-fixture-source)))
       (let ((implementing (expand-file-name "implementing" (plist-get fixture :root))))
         (pr-review-fixture-git clone "worktree" "add" "-q" "-b" pr-review-fixture-source
                                implementing "refs/pr-review/1/tip")
         (with-temp-file (expand-file-name "edited.txt" implementing)
           (insert "changed\n"))
         (expect (pr-review--implementing-worktree worktree)
                 :to-equal (file-name-as-directory implementing))
         (expect (pr-review-implementing-check-text worktree)
                 :to-equal "The implementing worktree has uncommitted changes.")))))

  (it "says in the background when the pull request has new commits"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (pr-review-github-open-test--pull fixture)))
       (pr-review-github-open-test--serve (lambda () pull) 2)
       (pr-review-open pr-review-github-open-test--link)
       (setq pull (pr-review-github-open-test--pull
                   fixture '(head (ref . "feature/the-pr")
                                  (sha . "0123456789abcdef0123456789abcdef01234567")
                                  (repo (full_name . "fixture/repo")))))
       (pr-review--background-check worktree)
       (expect 'message :to-have-been-called-with
               "%s" "#1 has new commits. Type R to refresh."))))

  (it "posts a batch as drafts into a new pending review at the reviewed commit"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (pr-review-github-open-test--pull fixture))
           (mutations nil))
       (pr-review-github-open-test--serve (lambda () pull) 2)
       (pr-review-open pr-review-github-open-test--link)
       (let* ((git-dir (pr-review-git-dir worktree))
              (tip (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")))
         (pr-review-notes-add git-dir `(:origin stock-hunk :side new :file "edited.txt"
                                                :status modified :lines (5 . 5)
                                                :code "edited line 5 CHANGED BY PR\n"
                                                :instruction "Fix five." :commit ,tip))
         (pr-review-notes-add git-dir '(:origin general :instruction "Overall fine."))
         (spy-on 'completing-read :and-return-value "Post as drafts")
         (spy-on 'pr-review-github--api
                 :and-call-fake
                 (lambda (path &optional _callback _method body)
                   (if (equal path "graphql")
                       (let ((json (json-parse-string body :object-type 'alist)))
                         (pr-review-github-open-test--answer-graphql
                          (alist-get 'query json) (alist-get 'variables json)
                          (lambda (variables) (push variables mutations))
                          mutations))
                     pull)))
         (let ((default-directory worktree))
           (expect (pr-review-post-batch (pr-review--current-review))
                   :to-equal '(:mode drafts :batch 1)))
         (expect (reverse mutations)
                 :to-equal `(((pullRequestId . "PR_node") (commitOID . ,tip))
                             ((id . "PRR_new") (body . "Overall fine."))
                             ((input (pullRequestReviewId . "PRR_new") (body . "Fix five.")
                                     (path . "edited.txt") (line . 5) (side . "RIGHT")))))
         (expect (mapcar (lambda (note)
                           (let ((sent (plist-get note :sent)))
                             (list (plist-get sent :target) (plist-get sent :target-title)
                                   (plist-get sent :comment-id) (plist-get sent :comment-link)
                                   (plist-get sent :pending))))
                         (seq-sort-by (lambda (note) (plist-get note :id)) #'<
                                      (plist-get (pr-review-notes-read git-dir) :notes)))
                 :to-equal
                 '((github "GitHub (drafts)" "4974647936"
                           "https://github.com/fixture/repo/pull/1#discussion_r4974647936" t)
                   (github "GitHub (drafts)" "3591230000"
                           "https://github.com/fixture/repo/pull/1" t)))))))

  (it "refuses to publish now while drafts wait in the pending review"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (pr-review-github-open-test--pull fixture))
           (mutations nil))
       (pr-review-github-open-test--serve (lambda () pull) 2)
       (pr-review-open pr-review-github-open-test--link)
       (pr-review-notes-add (pr-review-git-dir worktree)
                            '(:origin general :instruction "Overall fine."))
       (spy-on 'completing-read :and-return-value "Post and publish now")
       (spy-on 'pr-review-github--api
               :and-call-fake
               (lambda (path &optional _callback _method body)
                 (if (equal path "graphql")
                     (let ((json (json-parse-string body :object-type 'alist)))
                       (pr-review-github-open-test--answer-graphql
                        (alist-get 'query json) (alist-get 'variables json)
                        (lambda (variables) (push variables mutations))
                        t))
                   (if (equal path "/repos/fixture/repo/pulls/1")
                       pull
                     (error "Unexpected path %s" path)))))
       (let ((default-directory worktree))
         (expect (pr-review-post-batch (pr-review--current-review))
                 :to-throw 'user-error
                 (list (concat "#1 has 1 draft comment waiting on GitHub. Post as drafts,"
                               " or publish them with C-c r V, Comment."))))
       (expect mutations :to-be nil))))

  (it "publishes the waiting drafts with Comment at finish, then removes the worktree"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (pr-review-github-open-test--pull fixture)))
       (pr-review-github-open-test--serve (lambda () pull) 2)
       (pr-review-open pr-review-github-open-test--link)
       (let ((git-dir (pr-review-git-dir worktree))
             (rest nil))
         (pr-review-github-open-test--add-draft git-dir)
         (spy-on 'yes-or-no-p :and-return-value t)
         (spy-on 'completing-read :and-return-value "Comment")
         (spy-on 'display-warning)
         (pr-review-github-open-test--spy-api pull t (lambda (call) (push call rest)))
         (expect (pr-review-finish-review (list :git-dir git-dir :worktree worktree))
                 :to-equal (file-name-as-directory worktree))
         (expect rest :to-equal
                 '(("/repos/fixture/repo/pulls/1/reviews/3591230000/events" "POST"
                    "{\"event\":\"COMMENT\"}")))
         (expect (file-directory-p worktree) :to-be nil)
         (expect 'message :to-have-been-called-with "#%s %s" 1 "commented")))))

  (it "keeps the worktree when GitHub refuses the verdict at finish"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (pr-review-github-open-test--pull fixture)))
       (pr-review-github-open-test--serve (lambda () pull) 2)
       (pr-review-open pr-review-github-open-test--link)
       (let ((git-dir (pr-review-git-dir worktree)))
         (pr-review-github-open-test--add-draft git-dir)
         (spy-on 'yes-or-no-p :and-return-value t)
         (spy-on 'completing-read :and-return-value "Approve")
         (pr-review-github-open-test--spy-api
          pull t (lambda (call)
                   (signal 'pr-review-github-error
                           (list :kind 'other
                                 :err (concat "gh: Unprocessable Entity (HTTP 422): Could not"
                                              " approve for pull request review. Can not"
                                              " approve your own pull request")
                                 :path (car call)))))
         (expect (pr-review-finish-review (list :git-dir git-dir :worktree worktree))
                 :to-throw 'user-error
                 (list (concat "#1: verdict failed: gh: Unprocessable Entity (HTTP 422):"
                               " Could not approve for pull request review. Can not approve"
                               " your own pull request")))
         (expect (file-directory-p worktree) :to-be-truthy)
         (expect (plist-get (plist-get (car (plist-get (pr-review-notes-read git-dir) :notes))
                                       :sent)
                            :pending)
                 :to-be t)))))

  (it "publishes the waiting drafts with C-c r V, Comment, and marks them published"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (pr-review-github-open-test--pull fixture))
           (rest nil))
       (pr-review-github-open-test--serve (lambda () pull) 2)
       (pr-review-open pr-review-github-open-test--link)
       (let ((git-dir (pr-review-git-dir worktree)))
         (pr-review-github-open-test--add-draft git-dir)
         (spy-on 'completing-read :and-return-value "Comment")
         (pr-review-github-open-test--spy-api pull t (lambda (call) (push call rest)))
         (let ((default-directory worktree))
           (expect (pr-review-verdict) :to-be 'comment))
         (expect rest :to-equal
                 '(("/repos/fixture/repo/pulls/1/reviews/3591230000/events" "POST"
                    "{\"event\":\"COMMENT\"}")))
         (let ((sent (plist-get (car (plist-get (pr-review-notes-read git-dir) :notes))
                                :sent)))
           (expect (plist-get sent :comment-id) :to-equal "3591230000")
           (expect (plist-get sent :pending) :to-be nil))))))

  (it "approves at the reviewed commit with C-c r V when no review is pending"
    (pr-review-fixture-with-environment
     (let ((pr-review-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (pr-review-github-open-test--pull fixture))
           (rest nil))
       (pr-review-github-open-test--serve (lambda () pull) 2)
       (pr-review-open pr-review-github-open-test--link)
       (spy-on 'completing-read :and-return-value "Approve")
       (pr-review-github-open-test--spy-api pull nil (lambda (call) (push call rest)))
       (let ((default-directory worktree))
         (pr-review-verdict))
       (expect rest :to-equal
               `(("/repos/fixture/repo/pulls/1/reviews" "POST"
                  ,(format "{\"commit_id\":\"%s\",\"event\":\"APPROVE\"}"
                           (pr-review-fixture-git clone "rev-parse"
                                                  "refs/pr-review/1/tip"))))))))

  (it "opens a closed pull request as GitHub last showed it"
    (pr-review-fixture-with-environment
     (let* ((pr-review-clone-directories nil)
            (projectile-known-projects (list clone))
            ;; The destination branch is gone too: only its SHA is fetched.
            (base `(base (ref . "gone-base")
                         (sha . ,(pr-review-fixture-git (plist-get fixture :agent)
                                                        "rev-parse" "main"))
                         (repo (full_name . "fixture/repo")))))
       (pr-review-github-open-test--serve
        (lambda () (pr-review-github-open-test--pull fixture '(state . "closed") base)) 2)
       (pr-review-open pr-review-github-open-test--link)
       (expect (plist-get (pr-review-git-read-state (pr-review-git-state-file worktree))
                          :state)
               :to-be 'closed)
       (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/dest")
               :to-equal (pr-review-fixture-git (plist-get fixture :agent)
                                                "rev-parse" "main"))
       (pr-review--background-check worktree)
       (expect 'message :to-have-been-called-with "%s" "#1 was closed by ann.")))))

(provide 'pr-review-github-open-test)
;;; pr-review-github-open-test.el ends here
