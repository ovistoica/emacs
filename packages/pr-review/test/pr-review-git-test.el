;;; pr-review-git-test.el --- Tests of the git module -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of the state file and the git version, and git tests of the
;; open step against the fixture of `pr-review-fixture'.  Git tests are
;; skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'seq)
(require 'pr-review-git)
(require 'pr-review-fixture
         (expand-file-name "pr-review-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(describe "pr-review-git-version-ok-p"
  (it "accepts git 2.43 and newer"
    (expect (pr-review-git-version-ok-p "git version 2.43.0") :to-be-truthy)
    (expect (pr-review-git-version-ok-p "git version 2.56.1\n") :to-be-truthy)
    (expect (pr-review-git-version-ok-p "git version 3.0.0") :to-be-truthy)
    (expect (pr-review-git-version-ok-p "git version 2.50.1 (Apple Git-155)") :to-be-truthy))

  (it "refuses older or unreadable versions"
    (expect (pr-review-git-version-ok-p "git version 2.42.2") :not :to-be-truthy)
    (expect (pr-review-git-version-ok-p "git version 2.39.3 (Apple Git-146)")
            :not :to-be-truthy)
    (expect (pr-review-git-version-ok-p "") :not :to-be-truthy)))

(describe "pr-review.eld"
  :var (file)
  (before-each (setq file (make-temp-file "pr-review-state-" nil ".eld")))
  (after-each (delete-file file))

  (it "reads back what was written"
    (let ((state '(:link "https://bitbucket.org/ohanainc/kapital/pull-requests/14593"
                   :workspace "ohanainc" :repo "kapital" :id 14593
                   :clone "/home/me/workspace/kapital/"
                   :source "CHM-881-currencies" :destination "main"
                   :title "Change “report” part currencies ✓"
                   :author "Ovi Stoica"
                   :description "Line one\n\n- \"quoted\" \\ back\nLast line"
                   :state "OPEN")))
      (pr-review-git-write-state file state)
      (expect (pr-review-git-read-state file) :to-equal state)))

  (it "writes the whole plist, however long"
    (let ((state (list :description (make-string 5000 ?x) :id 1)))
      (let ((print-length 2) (print-level 1))
        (pr-review-git-write-state file state))
      (expect (pr-review-git-read-state file) :to-equal state))))

(defun pr-review-git-test--state (fixture &rest fields)
  "Return the state plist that opens FIXTURE's review, with FIELDS replaced."
  (let ((state (list :link "https://bitbucket.org/fixture/repo/pull-requests/1"
                     :workspace "fixture" :repo "repo" :id (plist-get fixture :id)
                     :clone (plist-get fixture :clone)
                     :source (plist-get fixture :source)
                     :destination (plist-get fixture :destination)
                     :title "The fixture pull request" :author "Agent"
                     :description "Changes." :state "OPEN")))
    (while fields
      (setq state (plist-put state (pop fields) (pop fields))))
    state))

(defun pr-review-git-test--lines (text)
  "Return the non-empty lines of TEXT."
  (split-string text "\n" t))

(defun pr-review-git-test--refs (directory &rest patterns)
  "Return `git for-each-ref' of PATTERNS in DIRECTORY as a list of lines."
  (pr-review-git-test--lines
   (pr-review-fixture-git directory "for-each-ref" "--format=%(refname) %(objectname)"
                          patterns)))

(describe "The open step"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone)
          worktree (pr-review-git-worktree-directory clone 1)))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "opens a review worktree with every change of the pull request unstaged"
    (pr-review-fixture-with-environment
      ;; main moves on Bitbucket after the reviewer's last fetch.
      (let ((agent (plist-get fixture :agent)))
        (pr-review-fixture-git agent "checkout" "-q" "main")
        (pr-review-fixture-change-line (expand-file-name "main-touch.txt" agent)
                                       "main" 3 "CHANGED ON MAIN")
        (pr-review-fixture-git agent "commit" "-q" "-am" "main: moves on")
        (pr-review-fixture-git agent "push" "-q" "origin" "main"))
      (let* ((agent (plist-get fixture :agent))
             (tip (pr-review-fixture-git agent "rev-parse" "feature/the-pr"))
             (dest (pr-review-fixture-git agent "rev-parse" "main"))
             (base (pr-review-fixture-git agent "merge-base" tip dest))
             (refs-before (pr-review-git-test--refs clone "refs/heads" "refs/remotes"))
             (state (pr-review-git-test--state fixture)))
        (expect (pr-review-git-open state) :to-equal worktree)
        (expect (file-name-nondirectory (directory-file-name worktree)) :to-equal "review-1")
        (expect (file-name-nondirectory (directory-file-name (file-name-directory worktree)))
                :to-equal "repo-worktrees")
        ;; Every change of the pull request is unstaged, and only those.
        (expect (pr-review-git-test--lines
                 (pr-review-fixture-git worktree "diff" "--no-renames" "--name-status"))
                :to-equal '("D\tdeleted.txt" "M\tedited.txt" "A\tnew-file.txt"
                            "A\tnew-unreviewed.txt" "M\tother.txt" "A\trenamed-new.txt"
                            "D\trenamed-old.txt"))
        (expect (pr-review-fixture-git worktree "diff" "--no-renames")
                :to-equal (pr-review-fixture-git clone "diff" "--no-renames" base tip))
        (expect (pr-review-fixture-git worktree "diff" "--cached" "--name-only")
                :to-equal "")
        (expect (pr-review-fixture-git worktree "ls-files" "--others" "--exclude-standard")
                :to-equal "")
        (expect (pr-review-fixture-git worktree "rev-parse" "HEAD") :to-equal base)
        ;; No branch and no remote-tracking ref moved.
        (expect (pr-review-git-test--refs clone "refs/heads" "refs/remotes")
                :to-equal refs-before)
        ;; The private refs.
        (expect (pr-review-git-test--refs clone "refs/pr-review")
                :to-equal (list (concat "refs/pr-review/1/base " base)
                                (concat "refs/pr-review/1/dest " dest)
                                (concat "refs/pr-review/1/tip " tip)))
        ;; The worktree is locked.
        (expect (pr-review-fixture-git clone "worktree" "list" "--porcelain")
                :to-match "^locked pr-review #1$")
        ;; The state file.
        (expect (pr-review-git-read-state (pr-review-git-state-file worktree))
                :to-equal state))))

  (it "changes nothing when the fetch fails"
    (pr-review-fixture-with-environment
      (expect (pr-review-git-open
               (pr-review-git-test--state fixture :source "no-such-branch"))
              :to-throw 'pr-review-git-error)
      (expect (pr-review-git-test--refs clone "refs/pr-review") :to-equal nil)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "refuses a destination that shares no history with the pull request"
    (pr-review-fixture-with-environment
      (let ((agent (plist-get fixture :agent)))
        (pr-review-fixture-git agent "checkout" "-q" "--orphan" "unrelated")
        (pr-review-fixture-git agent "commit" "-q" "-m" "unrelated root")
        (pr-review-fixture-git agent "push" "-q" "origin" "unrelated"))
      (expect (pr-review-git-open
               (pr-review-git-test--state fixture :destination "unrelated"))
              :to-throw 'user-error
              '("#1: unrelated shares no history with the pull request"))
      (expect (pr-review-git-test--refs clone "refs/pr-review") :to-equal nil)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "removes the worktree and its refs when a step after `worktree add' fails"
    (pr-review-fixture-with-environment
      (let ((hook (expand-file-name ".git/hooks/post-checkout" clone)))
        (make-directory (file-name-directory hook) t)
        (with-temp-file hook (insert "#!/bin/sh\necho hook failed >&2\nexit 1\n"))
        (set-file-modes hook #o755))
      (expect (pr-review-git-open (pr-review-git-test--state fixture))
              :to-throw 'pr-review-git-error)
      (expect (file-exists-p worktree) :not :to-be-truthy)
      (expect (pr-review-git-test--refs clone "refs/pr-review") :to-equal nil)
      (expect (pr-review-git-test--lines
               (pr-review-fixture-git clone "worktree" "list" "--porcelain"))
              :not :to-contain "locked pr-review #1")
      (expect (length (seq-filter (lambda (line) (string-prefix-p "worktree " line))
                                  (pr-review-git-test--lines
                                   (pr-review-fixture-git clone "worktree" "list"
                                                          "--porcelain"))))
              :to-equal 1))))

(describe "pr-review-git-reviews"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone)
          worktree (pr-review-git-worktree-directory clone 1)))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "lists the review worktrees of a clone, skipping other worktrees"
    (pr-review-fixture-with-environment
      (let ((state (pr-review-git-test--state fixture)))
        (pr-review-git-open state)
        (pr-review-fixture-git clone "worktree" "add" "-q" "--detach"
                               (expand-file-name "plain" (plist-get fixture :root)))
        (expect (pr-review-git-reviews clone)
                :to-equal
                (list (list :state state
                            :git-dir (pr-review-git-dir worktree)
                            :worktree (file-name-as-directory worktree)
                            :missing nil))))))

  (it "marks a review whose worktree directory is gone"
    (pr-review-fixture-with-environment
      (let ((git-dir (progn (pr-review-git-open (pr-review-git-test--state fixture))
                            (pr-review-git-dir worktree))))
        (delete-directory worktree t)
        (expect (mapcar (lambda (review) (plist-get review :missing))
                        (pr-review-git-reviews clone))
                :to-equal '(t))
        (expect (plist-get (car (pr-review-git-reviews clone)) :git-dir)
                :to-equal git-dir))))

  (it "lists nothing for a clone without reviews or without a git directory"
    (expect (pr-review-git-reviews clone) :to-equal nil)
    (expect (pr-review-git-reviews (plist-get fixture :root)) :to-equal nil)))

(provide 'pr-review-git-test)
;;; pr-review-git-test.el ends here
