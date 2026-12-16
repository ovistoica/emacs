;;; pr-review-test.el --- Tests of the pr-review commands -*- lexical-binding: t; -*-

;;; Commentary:

;; `pr-review-open' against the git fixture, with `bkt' replaced by a spy on
;; `pr-review-bitbucket--api' and the Magit buffer by a spy on
;; `pr-review-magit-show'.  Skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'pr-review)
(require 'pr-review-fixture
         (expand-file-name "pr-review-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(describe "pr-review-candidate-text"
  (it "names the id, the title, the repository and the unsent notes"
    (expect (pr-review-candidate-text
             '(:id 14593 :title "Change report part currencies" :repo "kapital" :notes 3))
            :to-equal "#14593 · Change report part currencies · kapital · 3 notes"))

  (it "counts one note in the singular and no notes as 0"
    (expect (pr-review-candidate-text '(:id 7 :title "T" :repo "r" :notes 1))
            :to-equal "#7 · T · r · 1 note")
    (expect (pr-review-candidate-text '(:id 7 :title "T" :repo "r" :notes 0))
            :to-equal "#7 · T · r · 0 notes"))

  (it "says when the worktree is missing"
    (expect (pr-review-candidate-text
             '(:id 7 :title "T" :repo "r" :notes 2 :missing t))
            :to-equal "#7 · T · r · 2 notes · worktree missing")))

(describe "pr-review-open"
  :var (fixture clone)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone)))
    (spy-on 'pr-review-magit-show))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "opens a new review from a link"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request fixture))
      (let ((pr-review-clone-directories `(("fixture/repo" . ,clone)))
            (worktree (pr-review-git-worktree-directory clone 1)))
        (pr-review-open (concat (pr-review-fixture-link fixture) "/diff"))
        (expect 'pr-review-bitbucket--api
                :to-have-been-called-with "/repositories/fixture/repo/pullrequests/1")
        (expect 'pr-review-magit-show :to-have-been-called-with worktree)
        (expect (pr-review-git-read-state (pr-review-git-state-file worktree))
                :to-equal
                `(:link ,(concat (pr-review-fixture-link fixture) "/diff")
                  :workspace "fixture" :repo "repo" :id 1 :clone ,clone
                  :source "feature/the-pr" :destination "main"
                  :title "The fixture pull request" :author "Agent"
                  :description "Changes for the fixture.\n\nSecond paragraph."
                  :state "OPEN"))
        (expect (pr-review-fixture-git worktree "diff" "--name-only")
                :to-match "new-unreviewed.txt"))))

  (it "opens no review when a Magit internal is missing or changed"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request fixture))
      (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
        (cl-letf (((symbol-function 'magit--git-wash) (lambda (washer) washer)))
          (expect (pr-review-open (pr-review-fixture-link fixture))
                  :to-throw 'user-error
                  (list (concat "Magit internals that pr-review needs are missing or changed: "
                                "magit--git-wash"))))
        (expect 'pr-review-bitbucket--api :not :to-have-been-called)
        (expect (file-exists-p (pr-review-git-worktree-directory clone 1))
                :not :to-be-truthy))))

  (it "refuses text that is not a pull request link"
    (spy-on 'pr-review-bitbucket--api)
    (expect (pr-review-open "https://bitbucket.org/fixture/repo")
            :to-throw 'user-error
            '("Not a Bitbucket pull request link: https://bitbucket.org/fixture/repo"))
    (expect 'pr-review-bitbucket--api :not :to-have-been-called))

  (it "refuses a pull request from a fork"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request
                                 fixture :full-name "someone/repo"))
      (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
        (expect (pr-review-open (pr-review-fixture-link fixture))
                :to-throw 'user-error
                (list (concat "#1 comes from the fork someone/repo. "
                              "pr-review reviews only branches of fixture/repo.")))
        (expect (file-exists-p (pr-review-git-worktree-directory clone 1))
                :not :to-be-truthy))))

  (it "refuses a pull request that is not open, naming its state"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request fixture :state "MERGED"))
      (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
        (expect (pr-review-open (pr-review-fixture-link fixture))
                :to-throw 'user-error
                '("#1 is MERGED. pr-review reviews only open pull requests.")))))

  (it "turns a failed fetch into an error that names its kind"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request fixture :source "gone"))
      (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
        (expect (pr-review-open (pr-review-fixture-link fixture))
                :to-throw 'user-error
                '("#1: source branch gone is gone from Bitbucket")))))

  (it "turns a failed Bitbucket request into an error that names its kind"
    (spy-on 'pr-review-bitbucket--api
            :and-call-fake (lambda (&rest _)
                             (signal 'pr-review-bitbucket-error
                                     '(:kind timeout :err "bkt timed out after 15 s\n"
                                       :path "/x"))))
    (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
      (expect (pr-review-open (pr-review-fixture-link fixture))
              :to-throw 'user-error
              '("#1: Bitbucket request timed out: bkt timed out after 15 s"))))

  (it "refuses a repository without a local clone"
    (spy-on 'pr-review-bitbucket--api)
    (let ((pr-review-clone-directories nil)
          (projectile-known-projects (list clone)))
      (expect (pr-review-open (pr-review-fixture-link fixture))
              :to-throw 'user-error
              '("No local clone of fixture/repo among Projectile projects"))
      (expect 'pr-review-bitbucket--api :not :to-have-been-called))))

(describe "pr-review-open on a review that exists"
  :var (fixture clone worktree link)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone))
          worktree (pr-review-git-worktree-directory clone 1)
          link (pr-review-fixture-link fixture))
    (spy-on 'pr-review-magit-show))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "opens a second time without a fetch, leaving the index as it is"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request fixture))
      (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
        (pr-review-open link)
        ;; The reviewer marks a file reviewed; the agent pushes again.
        (pr-review-fixture-git worktree "add" "new-file.txt")
        (let ((agent (plist-get fixture :agent)))
          (pr-review-fixture-change-line (expand-file-name "other.txt" agent)
                                         "other" 40 "PUSHED LATER")
          (pr-review-fixture-git agent "commit" "-q" "-am" "pr: later")
          (pr-review-fixture-git agent "push" "-q" "origin" "feature/the-pr"))
        (let ((index (pr-review-fixture-git worktree "ls-files" "--stage"))
              (refs (pr-review-fixture-git clone "for-each-ref" "refs/pr-review")))
          (spy-calls-reset 'pr-review-bitbucket--api)
          (spy-calls-reset 'pr-review-magit-show)
          (spy-on 'message)
          (pr-review-open (concat link "/overview"))
          (expect 'pr-review-bitbucket--api :not :to-have-been-called)
          (expect 'pr-review-magit-show :to-have-been-called-with
                  (file-name-as-directory worktree))
          (expect (apply #'format (spy-calls-args-for 'message 0))
                  :to-equal "#1: the review exists. R in its status buffer refreshes it.")
          (expect (pr-review-fixture-git worktree "ls-files" "--stage") :to-equal index)
          (expect (pr-review-fixture-git worktree "diff" "--cached" "--name-only")
                  :to-equal "new-file.txt")
          (expect (pr-review-fixture-git clone "for-each-ref" "refs/pr-review")
                  :to-equal refs)))))

  (it "lists the reviews of every clone in one prompt, and returns to the chosen one"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request fixture))
      (let ((pr-review-clone-directories nil)
            (projectile-known-projects (list clone (plist-get fixture :agent)))
            (kill-ring nil)
            offered)
        (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
          (pr-review-open link))
        (spy-calls-reset 'pr-review-bitbucket--api)
        (spy-on 'completing-read
                :and-call-fake (lambda (_prompt collection &rest _)
                                 (setq offered (all-completions "" collection))
                                 (car offered)))
        (with-temp-buffer
          (call-interactively #'pr-review-open))
        (expect offered :to-equal '("#1 · The fixture pull request · repo · 0 notes"))
        (expect 'pr-review-bitbucket--api :not :to-have-been-called)
        (expect 'pr-review-magit-show :to-have-been-called-with
                (file-name-as-directory worktree)))))

  (it "refuses a review whose worktree is missing"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api
              :and-return-value (pr-review-fixture-pull-request fixture))
      (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
        (pr-review-open link)
        (delete-directory worktree t)
        (spy-calls-reset 'pr-review-magit-show)
        (expect (pr-review-open link)
                :to-throw 'user-error
                (list (format "#1: the review worktree %s is missing"
                              (abbreviate-file-name (file-name-as-directory worktree)))))
        (expect 'pr-review-magit-show :not :to-have-been-called)))))

(describe "The default of the pr-review-open prompt"
  :var (default)
  (before-each
    (setq default 'unset)
    (spy-on 'completing-read
            :and-call-fake (lambda (_prompt _collection _predicate _require-match
                                            _initial _history def &rest _)
                             (setq default def)
                             "not a link"))
    (spy-on 'pr-review-list-reviews :and-return-value nil))

  (it "is the pull request link at point"
    (let ((kill-ring '("https://bitbucket.org/ws/repo/pull-requests/2")))
      (with-temp-buffer
        (insert "See https://bitbucket.org/ws/repo/pull-requests/14593/diff for it.")
        (goto-char 20)
        (expect (call-interactively #'pr-review-open) :to-throw 'user-error))
      (expect default :to-equal "https://bitbucket.org/ws/repo/pull-requests/14593/diff")))

  (it "is else the newest pull request link in the kill ring"
    (let ((kill-ring '("some text"
                       "open https://bitbucket.org/ws/repo/pull-requests/2 please"
                       "https://bitbucket.org/ws/repo/pull-requests/1")))
      (with-temp-buffer
        (insert "https://bitbucket.org/ws/repo")
        (goto-char 5)
        (expect (call-interactively #'pr-review-open) :to-throw 'user-error))
      (expect default :to-equal "https://bitbucket.org/ws/repo/pull-requests/2")))

  (it "is nil when there is no link"
    (let ((kill-ring '("some text")))
      (with-temp-buffer
        (expect (call-interactively #'pr-review-open) :to-throw 'user-error))
      (expect default :to-equal nil))))

(describe "Finding the clone among Projectile projects"
  :var (root)
  (before-each
    (setq root (file-name-as-directory (make-temp-file "pr-review-clones-" t))))
  (after-each (delete-directory root t))

  (it "offers the main clones of the repository, the newest fetch first"
    (pr-review-fixture-with-environment
      (let ((make-clone
             (lambda (name url fetch-time)
               (let ((dir (file-name-as-directory (expand-file-name name root))))
                 (pr-review-fixture-git root "init" "-q" dir)
                 (pr-review-fixture-git dir "remote" "add" "origin" url)
                 (when fetch-time
                   (let ((fetch-head (expand-file-name ".git/FETCH_HEAD" dir)))
                     (with-temp-file fetch-head)
                     (set-file-times fetch-head fetch-time)))
                 dir))))
        (let* ((old (funcall make-clone "old" "git@bitbucket.org:fixture/repo.git" 1000000))
               (new (funcall make-clone "new" "https://bitbucket.org/fixture/repo" 2000000))
               (never (funcall make-clone "never" "git@bitbucket.org:fixture/repo.git" nil))
               (other (funcall make-clone "other" "git@bitbucket.org:fixture/other.git" nil))
               (linked (expand-file-name "linked/" root))
               (projectile-known-projects (list old other new never linked))
               (pr-review-clone-directories nil)
               offered)
          (make-directory linked)
          (with-temp-file (expand-file-name ".git" linked) (insert "gitdir: " old ".git\n"))
          (spy-on 'completing-read
                  :and-call-fake (lambda (_prompt collection &rest _)
                                   (setq offered (all-completions "" collection))
                                   (car offered)))
          (expect (pr-review-find-clone "fixture" "repo") :to-equal new)
          (expect (mapcar #'expand-file-name offered) :to-equal (list new old never)))))))

(provide 'pr-review-test)
;;; pr-review-test.el ends here
