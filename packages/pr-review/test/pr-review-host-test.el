;;; pr-review-host-test.el --- Tests of the code host seam -*- lexical-binding: t; -*-

;;; Commentary:

;; The host of a review, the host registry, and shared code driven through
;; the fake code host of `pr-review-fake-host', with no `bkt'.

;;; Code:

(require 'buttercup)
(require 'pr-review)
(require 'pr-review-fake-host
         (expand-file-name "pr-review-fake-host"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(describe "pr-review-host-of"
  (it "reads a state file without :host as a Bitbucket review"
    (let ((file (make-temp-file "pr-review-state-" nil ".eld")))
      (unwind-protect
          (progn
            (pr-review-git-write-state
             file '(:link "https://bitbucket.org/ws/repo/pull-requests/1"
                    :workspace "ws" :repo "repo" :id 1))
            (expect (pr-review-host-of (pr-review-git-read-state file))
                    :to-be 'bitbucket))
        (delete-file file))))

  (it "reads the :host of a state file"
    (expect (pr-review-host-of '(:host fake :id 1)) :to-be 'fake)))

(describe "pr-review-host-state-name"
  (it "gives each host's own word for a state"
    (expect (pr-review-host-state-name 'fake 'closed) :to-equal "closed")
    (expect (pr-review-host-state-name 'bitbucket 'closed) :to-equal "declined")))

(describe "pr-review-host-read-link"
  (it "gives the link to the first host of pr-review-hosts that parses it"
    (let ((pr-review-hosts '(fake bitbucket)))
      (expect (pr-review-host-read-link "fake:ws/repo/7")
              :to-equal '(:host fake :workspace "ws" :repo "repo" :id 7))
      (expect (pr-review-host-read-link "https://bitbucket.org/ws/repo/pull-requests/7/diff")
              :to-equal '(:host bitbucket :workspace "ws" :repo "repo" :id 7))))

  (it "parses no link of a host that is not in pr-review-hosts"
    (let ((pr-review-hosts '(bitbucket)))
      (expect (pr-review-host-read-link "fake:ws/repo/7") :to-be nil))))

(describe "pr-review-host-find-link"
  (it "finds the first link of a host inside a text"
    (let ((pr-review-hosts '(bitbucket fake)))
      (expect (pr-review-host-find-link "see (fake:ws/repo/7) please")
              :to-equal "fake:ws/repo/7")
      (expect (pr-review-host-find-link
               "[PR](https://bitbucket.org/ws/repo/pull-requests/2/diff) and fake:ws/repo/7")
              :to-equal "https://bitbucket.org/ws/repo/pull-requests/2/diff")
      (expect (pr-review-host-find-link "see https://bitbucket.org/ws/repo/pull-requests/2, ok")
              :to-equal "https://bitbucket.org/ws/repo/pull-requests/2")
      (expect (pr-review-host-find-link "no link here") :to-be nil))))

(describe "The open prompt on the fake host"
  :var (fixture clone)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone)))
    (pr-review-fake-host-setup fixture)
    (spy-on 'pr-review-magit-show)
    (spy-on 'pr-review-bitbucket--api))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "parses a fake link from the kill ring and opens a review of the git fixture"
    (pr-review-fixture-with-environment
      (let ((pr-review-hosts '(fake))
            (pr-review-clone-directories nil)
            (projectile-known-projects (list clone))
            (kill-ring (list (format "open %s please" (pr-review-fake-host-link fixture))))
            (worktree (pr-review-git-worktree-directory clone 1)))
        (spy-on 'completing-read
                :and-call-fake (lambda (_prompt _collection _predicate _require-match
                                                _initial _history default &rest _)
                                 default))
        (with-temp-buffer
          (call-interactively #'pr-review-open))
        (expect 'pr-review-magit-show :to-have-been-called-with worktree)
        (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
          (expect (plist-get state :host) :to-be 'fake)
          (expect (plist-get state :link) :to-equal "fake:fixture/repo/1")
          (expect (plist-get state :title) :to-equal "The fixture pull request"))
        (expect (pr-review-fixture-git worktree "diff" "--name-only")
                :to-match "new-unreviewed.txt")
        (expect 'pr-review-bitbucket--api :not :to-have-been-called))))

  (it "turns a failed request of the host into its error text"
    (pr-review-fixture-with-environment
      (setq pr-review-fake-host (plist-put pr-review-fake-host :fail '(pull-request)))
      (let ((pr-review-hosts '(fake))
            (pr-review-clone-directories nil)
            (projectile-known-projects (list clone)))
        (expect (pr-review-open (pr-review-fake-host-link fixture))
                :to-throw 'user-error
                '("#1: Fake request failed on the fake host: fake pull-request failed")))))

  (it "finds a clone whose upstream, not origin, names the repository, and fetches from it"
    (pr-review-fixture-with-environment
      ;; The reviewer's clone: origin is the reviewer's fork, which lacks the
      ;; pull request; upstream is the repository of the pull request.
      (let ((fork (expand-file-name "fork.git" (plist-get fixture :root))))
        (pr-review-fixture-git (plist-get fixture :root) "init" "-q" "--bare" fork)
        (pr-review-fixture-git clone "remote" "rename" "origin" "upstream")
        (pr-review-fixture-git clone "remote" "add" "origin" fork))
      (spy-on 'message)
      (let ((pr-review-hosts '(fake))
            (pr-review-clone-directories nil)
            (projectile-known-projects (list clone))
            (worktree (pr-review-git-worktree-directory clone 1))
            (agent (plist-get fixture :agent)))
        (pr-review-open (pr-review-fake-host-link fixture))
        (expect (plist-get (pr-review-git-read-state (pr-review-git-state-file worktree))
                           :remote)
                :to-equal "upstream")
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
                :to-equal (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
        (pr-review-fixture-agent-push fixture 'commit-on-top)
        (let ((default-directory worktree))
          (pr-review-refresh))
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
                :to-equal (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
        (expect (pr-review-fixture-git worktree "diff" "--name-only")
                :to-match "added-later.txt")))))

(describe "pr-review-chat-match-p through the review's host"
  (it "compares fake links by their canonical part"
    (let ((pr-review-hosts '(bitbucket fake)))
      (expect (pr-review-chat-match-p '(:title "CHM-1 chat" :text "see fake:ws/repo/7")
                                      "CHM-1" "fake:ws/repo/7" 'fake)
              :to-be-truthy)
      (expect (pr-review-chat-match-p '(:title "CHM-1 chat" :text "see fake:ws/repo/71")
                                      "CHM-1" "fake:ws/repo/7" 'fake)
              :not :to-be-truthy))))

(provide 'pr-review-host-test)
;;; pr-review-host-test.el ends here
