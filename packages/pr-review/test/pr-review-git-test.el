;;; pr-review-git-test.el --- Tests of the git module -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of the state file and the git version, and git tests of the
;; open step against the fixture of `pr-review-fixture'.  Git tests are
;; skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'seq)
(require 'pr-review-git)
;; The refresh report names a state with the word of the review's host.
(require 'pr-review-bitbucket)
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
                   :state open)))
      (pr-review-git-write-state file state)
      (expect (pr-review-git-read-state file) :to-equal state)))

  (it "reads the string state of a file written before states were symbols"
    (expect (mapcar (lambda (old)
                      (pr-review-git-write-state file (list :id 1 :state old))
                      (pr-review-git-read-state file))
                    '("OPEN" "MERGED" "DECLINED"))
            :to-equal '((:id 1 :state open) (:id 1 :state merged) (:id 1 :state closed))))

  (it "writes the whole plist, however long"
    (let ((state (list :description (make-string 5000 ?x) :id 1)))
      (let ((print-length 2) (print-level 1))
        (pr-review-git-write-state file state))
      (expect (pr-review-git-read-state file) :to-equal state)))

  (it "reads a review without :remote, written before it, as fetching from origin"
    (pr-review-git-write-state
     file '(:link "https://bitbucket.org/ws/repo/pull-requests/1"
            :workspace "ws" :repo "repo" :id 1 :clone "/c/"))
    (expect (pr-review-git-remote-of (pr-review-git-read-state file)) :to-equal "origin")
    (expect (pr-review-git-remote-of '(:id 1 :remote "upstream")) :to-equal "upstream")))

(describe "pr-review-git-remotes"
  :var (root)
  (before-each (setq root (file-name-as-directory (make-temp-file "pr-review-remotes-" t))))
  (after-each (delete-directory root t))

  (it "returns every remote and its URL, in `git remote' order"
    (pr-review-fixture-git root "init" "-q")
    (pr-review-fixture-git root "remote" "add" "zed" "/z.git")
    (pr-review-fixture-git root "remote" "add" "origin" "git@host:fork/repo.git")
    (pr-review-fixture-git root "remote" "add" "my.upstream" "git@host:ws/repo.git")
    (expect (pr-review-git-remotes root)
            :to-equal '(("my.upstream" . "git@host:ws/repo.git")
                        ("origin" . "git@host:fork/repo.git")
                        ("zed" . "/z.git"))))

  (it "returns nil for a clone without remotes"
    (pr-review-fixture-git root "init" "-q")
    (expect (pr-review-git-remotes root) :to-be nil)))

(defun pr-review-git-test--state (fixture &rest fields)
  "Return the state plist that opens FIXTURE's review, with FIELDS replaced."
  (let ((state (list :link "https://bitbucket.org/fixture/repo/pull-requests/1"
                     :workspace "fixture" :repo "repo" :id (plist-get fixture :id)
                     :clone (plist-get fixture :clone)
                     :source (plist-get fixture :source)
                     :destination (plist-get fixture :destination)
                     :title "The fixture pull request" :author "Agent"
                     :description "Changes." :state 'open)))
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

  (it "fetches a source that is a full ref, as GitHub's refs/pull/N/head"
    (pr-review-fixture-with-environment
      (let ((agent (plist-get fixture :agent)))
        (pr-review-fixture-git agent "push" "-q" "origin"
                               (concat pr-review-fixture-source ":refs/pull/1/head"))
        (pr-review-git-open (pr-review-git-test--state fixture :source "gone")
                            "refs/pull/1/head" "main")
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
                :to-equal (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
        (expect (pr-review-fixture-git worktree "diff" "--name-only")
                :to-match "new-unreviewed.txt"))))

  (it "fetches from the :remote of the review"
    (pr-review-fixture-with-environment
      (let ((fork (expand-file-name "fork.git" (plist-get fixture :root))))
        (pr-review-fixture-git (plist-get fixture :root) "init" "-q" "--bare" fork)
        (pr-review-fixture-git clone "remote" "rename" "origin" "upstream")
        (pr-review-fixture-git clone "remote" "add" "origin" fork)
        (pr-review-git-open (pr-review-git-test--state fixture :remote "upstream"))
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
                :to-equal (pr-review-fixture-git (plist-get fixture :agent) "rev-parse"
                                                 pr-review-fixture-source)))))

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

;;;; Refresh

(describe "pr-review-git-refresh-report"
  (it "names new commits, changed files, sent-back files and a changed destination"
    (expect (pr-review-git-refresh-report
             '(:id 14593 :commits 2 :files 3 :sent-back ("GLOSSARY.md" "README.md")
               :destination "main" :old-destination "OH-25424-2"))
            :to-equal
            (concat "#14593 refreshed: 2 new commits; 3 files changed; "
                    "reviewed hunks back to unstaged because of main: GLOSSARY.md, README.md; "
                    "destination changed: OH-25424-2 → main")))

  (it "counts one commit and one file in the singular"
    (expect (pr-review-git-refresh-report
             '(:id 7 :commits 1 :files 1 :destination "main" :old-destination "main"))
            :to-equal "#7 refreshed: 1 new commit; 1 file changed"))

  (it "leaves out each part with nothing to say"
    (expect (pr-review-git-refresh-report
             '(:id 7 :commits 0 :files 2 :destination "main" :old-destination "main"))
            :to-equal "#7 refreshed: 2 files changed")
    (expect (pr-review-git-refresh-report
             '(:id 7 :commits 3 :files 0 :destination "main" :old-destination "main"))
            :to-equal "#7 refreshed: 3 new commits")
    (expect (pr-review-git-refresh-report
             '(:id 7 :commits 0 :files 0 :sent-back ("a.txt") :destination "main"
               :old-destination "main"))
            :to-equal "#7 refreshed: reviewed hunks back to unstaged because of main: a.txt")
    (expect (pr-review-git-refresh-report
             '(:id 7 :commits 0 :files 0 :destination "next" :old-destination "main"))
            :to-equal "#7 refreshed: destination changed: main → next"))

  (it "says when nothing new came"
    (expect (pr-review-git-refresh-report
             '(:id 7 :commits 0 :files 0 :destination "main" :old-destination "main"))
            :to-equal "#7 refreshed: no new changes"))

  (it "says when the pull request is up to date"
    (expect (pr-review-git-refresh-report '(:id 7 :up-to-date t :state open))
            :to-equal "#7 is up to date")
    (expect (pr-review-git-refresh-report '(:id 7 :up-to-date t :state merged))
            :to-equal "#7 is merged and up to date")
    (expect (pr-review-git-refresh-report '(:id 7 :up-to-date t :state closed))
            :to-equal "#7 is declined and up to date"))

  (it "names the state with the word of the review's host"
    (cl-defmethod pr-review-host-state-name ((_host (eql git-test)) _state) "shut")
    (expect (pr-review-git-refresh-report '(:id 7 :up-to-date t :state closed :host git-test))
            :to-equal "#7 is shut and up to date")))

(defun pr-review-git-test--staged (worktree)
  "Return the reviewed files of WORKTREE as `git diff --cached --name-status' lines."
  (pr-review-git-test--lines
   (pr-review-fixture-git worktree "diff" "--cached" "--no-renames" "--name-status")))

(defun pr-review-git-test--unstaged (worktree)
  "Return the files to review of WORKTREE as `git diff --name-status' lines."
  (pr-review-git-test--lines
   (pr-review-fixture-git worktree "diff" "--no-renames" "--name-status")))

(defun pr-review-git-test--changed-lines (worktree cached file)
  "Return the removed and added lines of FILE in WORKTREE's diff.
With CACHED, of the reviewed diff, else of the diff to review."
  (seq-filter (lambda (line)
                (and (string-match-p "\\`[-+]" line)
                     (not (string-match-p "\\`\\(---\\|\\+\\+\\+\\) " line))))
              (split-string (pr-review-fixture-git worktree "diff" (and cached "--cached")
                                                   "--no-renames" "--" file)
                            "\n" t)))

(defun pr-review-git-test--facts (fixture &rest fields)
  "Return the pull request facts of FIXTURE that a refresh stores, FIELDS replaced."
  (let ((facts (list :title "The fixture pull request" :author "Agent"
                     :description "Changes." :state 'open
                     :source (plist-get fixture :source)
                     :destination (plist-get fixture :destination))))
    (while fields
      (setq facts (plist-put facts (pop fields) (pop fields))))
    facts))

(defun pr-review-git-test--snapshot (fixture worktree)
  "Return what a refresh that changes nothing must leave as it was.
That is the refs of the review, the index, HEAD, the status of the files
and the state file of FIXTURE's review WORKTREE."
  (list (pr-review-git-test--refs (plist-get fixture :clone) "refs/pr-review")
        (pr-review-fixture-git worktree "ls-files" "-s")
        (pr-review-fixture-git worktree "rev-parse" "HEAD")
        (pr-review-fixture-git worktree "status" "--porcelain" "--untracked-files=all")
        (pr-review-fixture-git worktree "diff")
        (pr-review-git-read-state (pr-review-git-state-file worktree))))

(defconst pr-review-git-test--reviewed
  '("D\tdeleted.txt" "M\tedited.txt" "A\tnew-file.txt" "A\trenamed-new.txt"
    "D\trenamed-old.txt")
  "The reviewed files of the fixture review, as `--name-status' lines.")

(defconst pr-review-git-test--reviewed-edited
  '("-edited line 5" "+edited line 5 CHANGED BY PR"
    "-edited line 30" "+edited line 30 CHANGED BY PR")
  "The reviewed lines of edited.txt in the fixture review.")

;; The report of each case records open check 2.  New commits: the
;; commits of B2..T2 whose patch id (with rename detection, and without
;; the `similarity index' line) no commit of B1..T1 has.
;; `rev-list --cherry-pick T1...T2 ^B2' counted 1 after the clean rebase
;; and 2 after the rebase with a fix: the rebased rename of a file that
;; main changed gets a new patch id.  Changed files: `diff -M' from T1 carried to B2 by
;; `merge-tree' to T2, as the spec proposed; it gave the expected count in
;; every case.
(describe "The refresh"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-fixture-open-reviewed fixture))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "starts from the common reviewed state"
    (pr-review-fixture-with-environment
      (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("M\tedited.txt" "A\tnew-unreviewed.txt" "M\tother.txt"))
      (expect (pr-review-git-test--changed-lines worktree t "edited.txt")
              :to-equal pr-review-git-test--reviewed-edited)
      (expect (pr-review-git-test--changed-lines worktree nil "edited.txt")
              :to-equal '("-edited line 50" "+edited line 50 CHANGED BY PR"))))

  (it "keeps reviewed hunks after a commit on top"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'commit-on-top)
      (let* ((t1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip"))
             (b1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/base"))
             (dest1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/dest"))
             (i1 (pr-review-fixture-git worktree "write-tree"))
             (result (pr-review-git-refresh worktree (pr-review-git-test--facts fixture)))
             (t2 (pr-review-fixture-git (plist-get fixture :agent) "rev-parse" "HEAD"))
             (state (pr-review-git-read-state (pr-review-git-state-file worktree))))
        (expect (plist-get result :report)
                :to-equal "#1 refreshed: 1 new commit; 3 files changed")
        (expect (plist-get result :changed)
                :to-equal '("added-later.txt" "edited.txt" "other.txt"))
        (expect (plist-get result :removed) :to-equal nil)
        (expect (plist-get result :mismatch) :to-equal nil)
        (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
        (expect (pr-review-git-test--changed-lines worktree t "edited.txt")
                :to-equal pr-review-git-test--reviewed-edited)
        (expect (pr-review-git-test--unstaged worktree)
                :to-equal '("A\tadded-later.txt" "M\tedited.txt" "A\tnew-unreviewed.txt"
                            "M\tother.txt"))
        (expect (pr-review-git-test--changed-lines worktree nil "edited.txt")
                :to-equal '("-edited line 15" "+edited line 15 ADDED IN V2"
                            "-edited line 50" "+edited line 50 CHANGED BY PR"))
        ;; The record: refs moved, transient refs gone, the reviewed state kept.
        (expect (pr-review-git-test--refs clone "refs/pr-review")
                :to-equal (list (concat "refs/pr-review/1/base " b1)
                                (concat "refs/pr-review/1/dest " dest1)
                                (concat "refs/pr-review/1/reviewed "
                                        (pr-review-fixture-git clone "rev-parse"
                                                               "refs/pr-review/1/reviewed"))
                                (concat "refs/pr-review/1/tip " t2)))
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/reviewed^{tree}")
                :to-equal i1)
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/reviewed^1")
                :to-equal b1)
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/reviewed^2")
                :to-equal t1)
        (expect (pr-review-fixture-git worktree "rev-parse" "HEAD") :to-equal b1)
        (expect (plist-member state :refresh-in-progress) :not :to-be-truthy)
        (expect (plist-get state :previous-destination)
                :to-equal (list :branch "main" :commit dest1))
        (expect (plist-get (plist-get state :last-refresh) :report)
                :to-equal "#1 refreshed: 1 new commit; 3 files changed")
        (expect (plist-get (plist-get state :last-refresh) :time) :to-be-truthy))))

  (it "logs its git calls, the patch ids of the counts included"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'commit-on-top)
      (when (get-buffer pr-review-git-log-buffer)
        (kill-buffer pr-review-git-log-buffer))
      (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
      (expect (with-current-buffer pr-review-git-log-buffer (buffer-string))
              :to-match "^\\$ git patch-id --stable\n\\[exit 0\\]")))

  (it "gives the same result after a squash, an amend and a force-push"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'squash-amend)
      (expect (plist-get (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                         :report)
              :to-equal "#1 refreshed: 1 new commit; 3 files changed")
      (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
      (expect (pr-review-git-test--changed-lines worktree t "edited.txt")
              :to-equal pr-review-git-test--reviewed-edited)
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("A\tadded-later.txt" "M\tedited.txt" "A\tnew-unreviewed.txt"
                          "M\tother.txt"))))

  (it "keeps both lists as they were after a clean rebase"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-clean)
      (expect (plist-get (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                         :report)
              :to-equal "#1 refreshed: no new changes")
      (expect (pr-review-fixture-git worktree "rev-parse" "HEAD")
              :to-equal (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/base"))
      (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/base")
              :to-equal (pr-review-fixture-git (plist-get fixture :agent) "rev-parse" "main"))
      (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
      (expect (pr-review-git-test--changed-lines worktree t "edited.txt")
              :to-equal pr-review-git-test--reviewed-edited)
      ;; The reviewed rename keeps its edit; main's line 25 is in neither list.
      (expect (seq-filter (lambda (line) (string-match-p "\\`[-+]renamed line" line))
                          (split-string (pr-review-fixture-git
                                         worktree "diff" "--cached" "-M" "--"
                                         "renamed-old.txt" "renamed-new.txt")
                                        "\n"))
              :to-equal '("-renamed line 15" "+renamed line 15 CHANGED BY PR"))
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("M\tedited.txt" "A\tnew-unreviewed.txt" "M\tother.txt"))
      (expect (pr-review-git-test--changed-lines worktree nil "other.txt")
              :to-equal '("-other line 10" "+other line 10 CHANGED BY PR"
                          "-other line 20" "+other line 20 CHANGED BY PR"))))

  (it "sends back a reviewed hunk and a reviewed deletion that main changed"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-conflict)
      (expect (plist-get (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                         :report)
              :to-equal
              (concat "#1 refreshed: 1 new commit; 2 files changed; reviewed hunks back to "
                      "unstaged because of main: deleted.txt, edited.txt"))
      (expect (pr-review-git-test--staged worktree)
              :to-equal '("M\tedited.txt" "A\tnew-file.txt" "A\trenamed-new.txt"
                          "D\trenamed-old.txt"))
      (expect (pr-review-git-test--changed-lines worktree t "edited.txt")
              :to-equal '("-edited line 30" "+edited line 30 CHANGED BY PR"))
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("D\tdeleted.txt" "M\tedited.txt" "A\tnew-unreviewed.txt"
                          "M\tother.txt"))
      (expect (pr-review-git-test--changed-lines worktree nil "edited.txt")
              :to-equal '("-edited line 5 CHANGED ON MAIN"
                          "+edited line 5 CHANGED ON MAIN AND BY PR"
                          "-edited line 50" "+edited line 50 CHANGED BY PR"))))

  (it "shows the agent's new edits against reviewed hunks"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'reviewed-hunk-changed)
      (expect (plist-get (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                         :report)
              :to-equal "#1 refreshed: 1 new commit; 2 files changed")
      (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
      (expect (pr-review-git-test--changed-lines worktree t "edited.txt")
              :to-equal pr-review-git-test--reviewed-edited)
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("M\tedited.txt" "M\tnew-file.txt" "A\tnew-unreviewed.txt"
                          "M\tother.txt"))
      (expect (pr-review-git-test--changed-lines worktree nil "edited.txt")
              :to-equal '("-edited line 5 CHANGED BY PR"
                          "+edited line 5 CHANGED BY PR, THEN CHANGED AGAIN"
                          "-edited line 30 CHANGED BY PR" "+edited line 30"
                          "-edited line 50" "+edited line 50 CHANGED BY PR"))
      (expect (pr-review-git-test--changed-lines worktree nil "new-file.txt")
              :to-equal '("-new line 3" "+new line 3 CHANGED IN V2"))))

  (it "keeps reviewed files that the agent removed, and shows them as deleted"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'reviewed-file-deleted)
      (let ((result (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))))
        (expect (plist-get result :report)
                :to-equal "#1 refreshed: 1 new commit; 2 files changed")
        (expect (plist-get result :removed) :to-equal '("edited.txt" "new-file.txt")))
      (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("D\tedited.txt" "D\tnew-file.txt" "A\tnew-unreviewed.txt"
                          "M\tother.txt"))
      (expect (file-exists-p (expand-file-name "edited.txt" worktree)) :not :to-be-truthy)))

  (it "keeps reviewed hunks across a rebase with a fix, showing only the new work"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-and-fix)
      (expect (plist-get (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                         :report)
              :to-equal "#1 refreshed: 1 new commit; 1 file changed")
      (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
      (expect (pr-review-git-test--changed-lines worktree t "edited.txt")
              :to-equal pr-review-git-test--reviewed-edited)
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("M\tedited.txt" "A\tnew-unreviewed.txt" "M\tother.txt"))
      (expect (pr-review-git-test--changed-lines worktree nil "edited.txt")
              :to-equal '("-edited line 5 CHANGED BY PR"
                          "+edited line 5 CHANGED BY PR, THEN CHANGED AGAIN"
                          "-edited line 15" "+edited line 15 ADDED IN V2"
                          "-edited line 50" "+edited line 50 CHANGED BY PR"))))

  (it "refuses local edits, names the files and changes nothing"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'local-edit)
      (with-temp-buffer
        (insert "typed by the reviewer\n")
        (append-to-file (point-min) (point-max) (expand-file-name "other.txt" worktree)))
      (let ((before (pr-review-git-test--snapshot fixture worktree)))
        (expect (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                :to-throw 'pr-review-git-local-edits '(:files ("other.txt")))
        (expect (pr-review-git-test--snapshot fixture worktree) :to-equal before))))

  (it "refreshes after the local edits are discarded"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'local-edit)
      (with-temp-buffer
        (insert "typed by the reviewer\n")
        (append-to-file (point-min) (point-max) (expand-file-name "other.txt" worktree)))
      (delete-file (expand-file-name "new-file.txt" worktree))
      (pr-review-fixture-write-lines (expand-file-name "stray.txt" worktree) 2 "stray")
      (expect (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
              :to-throw 'pr-review-git-local-edits
              '(:files ("new-file.txt" "other.txt" "stray.txt")))
      (pr-review-git-discard-local-edits worktree)
      (expect (file-exists-p (expand-file-name "stray.txt" worktree)) :not :to-be-truthy)
      (expect (plist-get (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                         :report)
              :to-equal "#1 refreshed: 1 new commit; 3 files changed")
      (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("A\tadded-later.txt" "M\tedited.txt" "A\tnew-unreviewed.txt"
                          "M\tother.txt"))))

  (it "changes nothing when the fetch fails"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'commit-on-top)
      (let ((before (pr-review-git-test--snapshot fixture worktree)))
        (expect (pr-review-git-refresh
                 worktree (pr-review-git-test--facts fixture :source "gone-branch"))
                :to-throw 'pr-review-git-error)
        (expect (pr-review-git-test--snapshot fixture worktree) :to-equal before))))

  (it "leaves the reviewed state as it was when the pull request is up to date"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'commit-on-top)
      (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
      (let ((before (pr-review-git-test--snapshot fixture worktree))
            (result (pr-review-git-refresh
                     worktree (pr-review-git-test--facts fixture :title "A new title"))))
        (expect (plist-get result :report) :to-equal "#1 is up to date")
        (expect (plist-get result :up-to-date) :to-be-truthy)
        (expect (butlast (pr-review-git-test--snapshot fixture worktree))
                :to-equal (butlast before))
        (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
          (expect (plist-get state :title) :to-equal "A new title")
          (expect (plist-get (plist-get state :last-refresh) :report)
                  :to-equal "#1 is up to date")))))

  (it "follows a retargeted destination like a normal refresh"
    (pr-review-fixture-with-environment
      (let* ((agent (plist-get fixture :agent))
             (dest1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/dest")))
        (pr-review-fixture-git agent "checkout" "-q" "-b" "next" "main")
        (pr-review-fixture-change-line (expand-file-name "main-touch.txt" agent)
                                       "main" 3 "CHANGED ON NEXT")
        (pr-review-fixture-git agent "commit" "-q" "-am" "next: moves on")
        (pr-review-fixture-git agent "push" "-q" "origin" "next")
        (pr-review-fixture-git agent "checkout" "-q" pr-review-fixture-source)
        (pr-review-fixture-git agent "rebase" "-q" "next")
        (pr-review-fixture-git agent "push" "-q" "--force" "origin" pr-review-fixture-source)
        (expect (plist-get (pr-review-git-refresh
                            worktree (pr-review-git-test--facts fixture :destination "next"))
                           :report)
                :to-equal "#1 refreshed: destination changed: main → next")
        (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree)))
              (next (pr-review-fixture-git agent "rev-parse" "next")))
          (expect (plist-get state :destination) :to-equal "next")
          (expect (plist-get state :previous-destination)
                  :to-equal (list :branch "main" :commit dest1))
          (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/dest")
                  :to-equal next)
          (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/base")
                  :to-equal next))
        (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
        (expect (pr-review-git-test--unstaged worktree)
                :to-equal '("M\tedited.txt" "A\tnew-unreviewed.txt" "M\tother.txt")))))

  (it "records the values of an interrupted refresh, and completes from them"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-and-fix)
      (let* ((t1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip"))
             (b1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/base"))
             (dest1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/dest"))
             (agent (plist-get fixture :agent))
             (t2 (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
             (dest2 (pr-review-fixture-git agent "rev-parse" "main"))
             (hook (expand-file-name ".git/hooks/post-checkout" clone)))
        ;; git restore runs post-checkout; a failing hook stops step 5.
        (make-directory (file-name-directory hook) t)
        (with-temp-file hook (insert "#!/bin/sh\nexit 1\n"))
        (set-file-modes hook #o755)
        (expect (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                :to-throw 'pr-review-git-error)
        (let ((marker (plist-get (pr-review-git-read-state (pr-review-git-state-file worktree))
                                 :refresh-in-progress)))
          (expect (list (plist-get marker :t1) (plist-get marker :b1)
                        (plist-get marker :dest1) (plist-get marker :destination1)
                        (plist-get marker :t2) (plist-get marker :b2)
                        (plist-get marker :dest2) (plist-get marker :destination2))
                  :to-equal (list t1 b1 dest1 "main" t2 dest2 dest2 "main"))
          (expect (plist-get marker :new) :to-match "\\`[0-9a-f]\\{40\\}\\'")
          (expect (plist-get marker :report)
                  :to-equal "#1 refreshed: 1 new commit; 1 file changed"))
        (delete-file hook)
        (let ((reviewed (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/reviewed"))
              (result (pr-review-git-refresh-apply worktree)))
          (expect (plist-get result :report)
                  :to-equal "#1 refreshed: 1 new commit; 1 file changed")
          (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/reviewed")
                  :to-equal reviewed))
        (expect (plist-member (pr-review-git-read-state (pr-review-git-state-file worktree))
                              :refresh-in-progress)
                :not :to-be-truthy)
        (expect (pr-review-git-test--refs clone "refs/pr-review/1/new-*") :to-equal nil)
        (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
        (expect (pr-review-git-test--unstaged worktree)
                :to-equal '("M\tedited.txt" "A\tnew-unreviewed.txt" "M\tother.txt"))))))

(describe "pr-review-git-refresh-check"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-fixture-open-reviewed fixture))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "finds nothing when the files equal the tip"
    (pr-review-fixture-with-environment
      (expect (pr-review-git-refresh-check worktree) :to-equal nil)))

  (it "names the files that differ from the tip, and logs a BUG"
    (pr-review-fixture-with-environment
      (pr-review-fixture-change-line (expand-file-name "other.txt" worktree) "other" 1 "X")
      (expect (pr-review-git-refresh-check worktree) :to-equal '("other.txt"))
      (expect (with-current-buffer pr-review-git-log-buffer (buffer-string))
              :to-match "BUG: .*other\\.txt"))))

;;;; The tree merge, open check 3

(defun pr-review-git-test--repo ()
  "Return a new empty repository in a temp directory."
  (let ((dir (make-temp-file "pr-review-merge-" t)))
    (pr-review-fixture-git dir "init" "-q" "-b" "main")
    dir))

(defun pr-review-git-test--commit (dir message setup &optional parent)
  "In DIR, from PARENT (or the empty tree), run SETUP and commit it as MESSAGE.
SETUP is called with no argument in DIR, on the files of PARENT.  Return
the commit."
  (if parent
      (pr-review-fixture-git dir "checkout" "-q" "--detach" "-f" parent)
    (pr-review-fixture-git dir "checkout" "-q" "--orphan" (format "o%s" (random 100000)))
    (pr-review-fixture-git dir "rm" "-q" "-rf" "--ignore-unmatch" "."))
  (let ((default-directory (file-name-as-directory dir)))
    (funcall setup))
  (pr-review-fixture-git dir "add" "-A")
  (pr-review-fixture-git dir "commit" "-q" "--allow-empty" "-m" message)
  (pr-review-fixture-git dir "rev-parse" "HEAD"))

(defun pr-review-git-test--write (file text &optional mode)
  "Write TEXT to FILE, with the file MODE when given."
  (let ((coding-system-for-write 'no-conversion))
    (with-temp-file file (insert text)))
  (when mode (set-file-modes file mode)))

(defun pr-review-git-test--entry (dir tree path)
  "Return the `ls-tree' entry of PATH in TREE of DIR, without the path, or nil."
  (let ((line (pr-review-fixture-git dir "ls-tree" tree "--" path)))
    (unless (string-empty-p line)
      (car (split-string line "\t")))))

(describe "pr-review-git-carry-reviewed"
  :var (dir)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq dir (pr-review-git-test--repo)))
  (after-each
    (when dir (delete-directory dir t)))

  (it "gives a binary file that both sides changed its entry of the new base"
    (pr-review-fixture-with-environment
      (let* ((b1 (pr-review-git-test--commit
                  dir "base" (lambda () (pr-review-git-test--write "bin.dat" "\0\1\2\0"))))
             (i1 (pr-review-git-test--commit
                  dir "reviewed" (lambda () (pr-review-git-test--write "bin.dat" "\0\1\3\0"))
                  b1))
             (b2 (pr-review-git-test--commit
                  dir "main" (lambda () (pr-review-git-test--write "bin.dat" "\0\1\4\0"))
                  b1))
             (result (pr-review-git-carry-reviewed dir b1 b2 (concat i1 "^{tree}"))))
        (expect (pr-review-git-test--entry dir (plist-get result :new) "bin.dat")
                :to-equal (pr-review-git-test--entry dir b2 "bin.dat"))
        (expect (plist-get result :sent-back) :to-equal '("bin.dat")))))

  (it "gives a file whose mode both sides changed its entry of the new base"
    (pr-review-fixture-with-environment
      (let* ((b1 (pr-review-git-test--commit
                  dir "base" (lambda () (pr-review-git-test--write "run.sh" "echo hi\n" #o644))))
             (i1 (pr-review-git-test--commit
                  dir "reviewed" (lambda () (set-file-modes "run.sh" #o755)) b1))
             (b2 (pr-review-git-test--commit
                  dir "main" (lambda ()
                               (delete-file "run.sh")
                               (make-symbolic-link "target" "run.sh"))
                  b1))
             (result (pr-review-git-carry-reviewed dir b1 b2 (concat i1 "^{tree}"))))
        (expect (pr-review-git-test--entry dir (plist-get result :new) "run.sh")
                :to-equal (pr-review-git-test--entry dir b2 "run.sh"))
        ;; The merge also lists a made-up run.sh~<side>; it is in neither.
        (expect (pr-review-fixture-git dir "ls-tree" "--name-only" (plist-get result :new))
                :to-equal "run.sh")
        (expect (plist-get result :sent-back) :to-equal '("run.sh")))))

  (it "gives a file that both sides renamed the entries of the new base"
    (pr-review-fixture-with-environment
      (let* ((b1 (pr-review-git-test--commit
                  dir "base" (lambda () (pr-review-fixture-write-lines "a.txt" 20 "a"))))
             (i1 (pr-review-git-test--commit
                  dir "reviewed" (lambda () (rename-file "a.txt" "b.txt")) b1))
             (b2 (pr-review-git-test--commit
                  dir "main" (lambda () (rename-file "a.txt" "c.txt")) b1))
             (result (pr-review-git-carry-reviewed dir b1 b2 (concat i1 "^{tree}")))
             (new (plist-get result :new)))
        (expect (pr-review-git-test--entry dir new "a.txt") :to-equal nil)
        (expect (pr-review-git-test--entry dir new "b.txt") :to-equal nil)
        (expect (pr-review-git-test--entry dir new "c.txt")
                :to-equal (pr-review-git-test--entry dir b2 "c.txt"))
        (expect (plist-get result :sent-back) :to-equal '("a.txt" "b.txt" "c.txt")))))

  (it "keeps a reviewed change that the new base did not touch"
    (pr-review-fixture-with-environment
      (let* ((b1 (pr-review-git-test--commit
                  dir "base" (lambda ()
                               (pr-review-fixture-write-lines "a.txt" 20 "a")
                               (pr-review-fixture-write-lines "m.txt" 5 "m"))))
             (i1 (pr-review-git-test--commit
                  dir "reviewed" (lambda () (pr-review-fixture-change-line "a.txt" "a" 3 "R"))
                  b1))
             (b2 (pr-review-git-test--commit
                  dir "main" (lambda () (pr-review-fixture-change-line "m.txt" "m" 1 "M")) b1))
             (result (pr-review-git-carry-reviewed dir b1 b2 (concat i1 "^{tree}"))))
        (expect (pr-review-git-test--entry dir (plist-get result :new) "a.txt")
                :to-equal (pr-review-git-test--entry dir i1 "a.txt"))
        (expect (pr-review-git-test--entry dir (plist-get result :new) "m.txt")
                :to-equal (pr-review-git-test--entry dir b2 "m.txt"))
        (expect (plist-get result :sent-back) :to-equal nil)))))

;;;; Undo, interrupted refresh and restart

(defun pr-review-git-test--write-notes (worktree)
  "Write two review notes to the review of WORKTREE; return the file's text."
  (let ((file (expand-file-name "pr-review-notes.eld" (pr-review-git-dir worktree))))
    (pr-review-git-write-state
     file '(:next-id 3 :notes ((:id 1 :file "edited.txt" :instruction "Rename this.")
                               (:id 2 :file "other.txt" :instruction "Why?" :sent t))))
    (with-temp-buffer (insert-file-contents file) (buffer-string))))

(defun pr-review-git-test--notes (worktree)
  "Return the text of the review notes file of WORKTREE."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "pr-review-notes.eld"
                                            (pr-review-git-dir worktree)))
    (buffer-string)))

(defun pr-review-git-test--interrupt (fixture worktree)
  "Refresh WORKTREE of FIXTURE and stop it after the file step (step 5).
A failing `post-checkout' hook of the clone stops `git restore'."
  (let ((hook (expand-file-name ".git/hooks/post-checkout" (plist-get fixture :clone))))
    (make-directory (file-name-directory hook) t)
    (with-temp-file hook (insert "#!/bin/sh\nexit 1\n"))
    (set-file-modes hook #o755)
    (condition-case nil
        (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
      (pr-review-git-error nil))
    (delete-file hook)))

(describe "pr-review-git-undo-refresh"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-fixture-open-reviewed fixture))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "puts back the files, the index, tip, base and dest, and leaves the notes"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-and-fix)
      (let ((notes (pr-review-git-test--write-notes worktree))
            (before (pr-review-git-test--snapshot fixture worktree)))
        (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
        ;; main moved: the refresh moved tip, base and dest.
        (expect (pr-review-git-test--refs clone "refs/pr-review/1/base"
                                          "refs/pr-review/1/dest" "refs/pr-review/1/tip")
                :not :to-equal (car before))
        (let ((result (pr-review-git-undo-refresh worktree)))
          (expect (plist-get result :changed) :to-equal '("edited.txt" "main-only.txt"
                                                          "main-touch.txt" "other.txt"
                                                          "renamed-new.txt"))
          (expect (plist-get result :removed) :to-equal '("main-only.txt")))
        ;; The refs (no `reviewed' left: one level only), index, HEAD and files.
        (expect (butlast (pr-review-git-test--snapshot fixture worktree))
                :to-equal (butlast before))
        (expect (pr-review-git-test--notes worktree) :to-equal notes)
        (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
          (expect (plist-get state :destination) :to-equal "main")
          (expect (plist-member state :previous-destination) :not :to-be-truthy)))))

  (it "puts the destination branch back after a retargeted refresh"
    (pr-review-fixture-with-environment
      (let ((agent (plist-get fixture :agent))
            (dest1 (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/dest")))
        (pr-review-fixture-git agent "checkout" "-q" "-b" "next" "main")
        (pr-review-fixture-change-line (expand-file-name "main-touch.txt" agent)
                                       "main" 3 "CHANGED ON NEXT")
        (pr-review-fixture-git agent "commit" "-q" "-am" "next: moves on")
        (pr-review-fixture-git agent "push" "-q" "origin" "next")
        (pr-review-fixture-git agent "checkout" "-q" pr-review-fixture-source)
        (pr-review-fixture-git agent "rebase" "-q" "next")
        (pr-review-fixture-git agent "push" "-q" "--force" "origin" pr-review-fixture-source)
        (pr-review-git-refresh worktree (pr-review-git-test--facts fixture :destination "next"))
        (pr-review-git-undo-refresh worktree)
        (expect (plist-get (pr-review-git-read-state (pr-review-git-state-file worktree))
                           :destination)
                :to-equal "main")
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/dest")
                :to-equal dest1)
        (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed))))

  (it "refuses when there is no refresh to undo, and undoes one level only"
    (pr-review-fixture-with-environment
      (expect (pr-review-git-undo-refresh worktree)
              :to-throw 'user-error '("#1: there is no refresh to undo"))
      (pr-review-fixture-agent-push fixture 'commit-on-top)
      (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
      (pr-review-git-undo-refresh worktree)
      (expect (pr-review-git-undo-refresh worktree)
              :to-throw 'user-error '("#1: there is no refresh to undo"))))

  (it "undoes a refresh that was cut off after the file step, from its marker"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-and-fix)
      (let ((notes (pr-review-git-test--write-notes worktree))
            (before (pr-review-git-test--snapshot fixture worktree)))
        (pr-review-git-test--interrupt fixture worktree)
        (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
          (expect (plist-get state :refresh-in-progress) :to-be-truthy))
        ;; The file step moved files: a plain guard would see local edits.
        (expect (pr-review-git-local-edits worktree) :to-be-truthy)
        (pr-review-git-undo-refresh worktree)
        (expect (butlast (pr-review-git-test--snapshot fixture worktree))
                :to-equal (butlast before))
        (expect (pr-review-git-test--staged worktree) :to-equal pr-review-git-test--reviewed)
        (expect (pr-review-git-test--notes worktree) :to-equal notes)
        (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
          (expect (plist-member state :refresh-in-progress) :not :to-be-truthy)
          (expect (plist-get state :destination) :to-equal "main")))))

  (it "refuses local edits, naming the files and changing nothing"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'commit-on-top)
      (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
      (pr-review-fixture-change-line (expand-file-name "other.txt" worktree) "other" 1 "TYPED")
      (let ((before (pr-review-git-test--snapshot fixture worktree)))
        (expect (pr-review-git-undo-refresh worktree)
                :to-throw 'pr-review-git-local-edits '(:files ("other.txt")))
        (expect (pr-review-git-test--snapshot fixture worktree) :to-equal before)))))

(describe "A refresh that cannot keep the reviewed hunks, and the restart"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-fixture-open-reviewed fixture))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "fails, changing nothing, when the tree merge exits above 1"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-clean)
      (spy-on 'pr-review-git-carry-reviewed
              :and-call-fake (lambda (&rest _)
                               (signal 'pr-review-git-error
                                       '(:args ("merge-tree") :exit 128
                                         :err "fatal: bad tree\n"))))
      (let ((before (pr-review-git-test--snapshot fixture worktree)))
        (expect (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                :to-throw 'pr-review-git-refresh-failed
                '(:error "the tree merge failed: fatal: bad tree"))
        (expect (pr-review-git-test--snapshot fixture worktree) :to-equal before))))

  (it "fails, changing nothing, when merge-base fails"
    (pr-review-fixture-with-environment
      (let ((agent (plist-get fixture :agent)))
        (pr-review-fixture-git agent "checkout" "-q" "--orphan" "unrelated")
        (pr-review-fixture-git agent "commit" "-q" "-m" "unrelated root")
        (pr-review-fixture-git agent "push" "-q" "origin" "unrelated"))
      (let ((before (pr-review-git-test--snapshot fixture worktree)))
        (expect (pr-review-git-refresh
                 worktree (pr-review-git-test--facts fixture :destination "unrelated"))
                :to-throw 'pr-review-git-refresh-failed
                '(:error "unrelated shares no history with the pull request"))
        (expect (pr-review-git-test--snapshot fixture worktree) :to-equal before))))

  (it "restarts on the newest tip with every change unstaged, keeping the notes"
    (pr-review-fixture-with-environment
      (pr-review-fixture-agent-push fixture 'rebase-and-fix)
      (let* ((notes (pr-review-git-test--write-notes worktree))
             (agent (plist-get fixture :agent))
             (t2 (pr-review-fixture-git agent "rev-parse" pr-review-fixture-source))
             (b2 (pr-review-fixture-git agent "rev-parse" "main")))
        (spy-on 'pr-review-git-carry-reviewed
                :and-call-fake (lambda (&rest _)
                                 (signal 'pr-review-git-error
                                         '(:args ("merge-tree") :exit 128 :err "bad"))))
        (expect (pr-review-git-refresh worktree (pr-review-git-test--facts fixture))
                :to-throw 'pr-review-git-refresh-failed)
        (let ((result (pr-review-git-restart
                       worktree (pr-review-git-test--facts fixture :title "Retitled"))))
          (expect (plist-get result :report)
                  :to-equal "#1 restarted: all hunks are unstaged; review notes are kept")
          (expect (plist-get result :changed) :to-equal
                  '("edited.txt" "main-only.txt" "main-touch.txt" "other.txt"
                    "renamed-new.txt"))
          (expect (plist-get result :removed) :to-equal nil))
        (expect (pr-review-git-test--staged worktree) :to-equal nil)
        (expect (pr-review-git-test--unstaged worktree)
                :to-equal '("D\tdeleted.txt" "M\tedited.txt" "A\tnew-file.txt"
                            "A\tnew-unreviewed.txt" "M\tother.txt" "A\trenamed-new.txt"
                            "D\trenamed-old.txt"))
        (expect (pr-review-fixture-git worktree "diff" "--quiet" t2 "--") :to-equal "")
        (expect (pr-review-fixture-git worktree "rev-parse" "HEAD") :to-equal b2)
        (expect (pr-review-git-test--refs clone "refs/pr-review/1/base"
                                          "refs/pr-review/1/dest" "refs/pr-review/1/tip"
                                          "refs/pr-review/1/new-*")
                :to-equal (list (concat "refs/pr-review/1/base " b2)
                                (concat "refs/pr-review/1/dest " b2)
                                (concat "refs/pr-review/1/tip " t2)))
        (expect (pr-review-git-test--notes worktree) :to-equal notes)
        (let ((state (pr-review-git-read-state (pr-review-git-state-file worktree))))
          (expect (plist-get state :title) :to-equal "Retitled")
          (expect (plist-member state :refresh-in-progress) :not :to-be-truthy)))))

  (it "restarts from the :remote of the review"
    (pr-review-fixture-with-environment
      (let ((fork (expand-file-name "fork.git" (plist-get fixture :root)))
            (state-file (pr-review-git-state-file worktree)))
        (pr-review-fixture-git (plist-get fixture :root) "init" "-q" "--bare" fork)
        (pr-review-fixture-git clone "remote" "rename" "origin" "upstream")
        (pr-review-fixture-git clone "remote" "add" "origin" fork)
        (pr-review-git-write-state
         state-file (plist-put (pr-review-git-read-state state-file) :remote "upstream"))
        (pr-review-fixture-agent-push fixture 'commit-on-top)
        (pr-review-git-restart worktree (pr-review-git-test--facts fixture))
        (expect (pr-review-fixture-git clone "rev-parse" "refs/pr-review/1/tip")
                :to-equal (pr-review-fixture-git (plist-get fixture :agent) "rev-parse"
                                                 pr-review-fixture-source)))))

  (it "restarts a review whose refs are gone, and removes a stray new file"
    (pr-review-fixture-with-environment
      (pr-review-fixture-write-lines (expand-file-name "stray.txt" worktree) 2 "stray")
      (dolist (name '("tip" "base" "dest"))
        (pr-review-fixture-git clone "update-ref" "-d" (concat "refs/pr-review/1/" name)))
      (expect (pr-review-git-missing-refs worktree) :to-equal '("tip" "base" "dest"))
      (let ((result (pr-review-git-restart worktree (pr-review-git-test--facts fixture))))
        (expect (plist-get result :removed) :to-equal '("stray.txt")))
      (expect (pr-review-git-missing-refs worktree) :to-equal nil)
      (expect (file-exists-p (expand-file-name "stray.txt" worktree)) :not :to-be-truthy)
      (expect (pr-review-git-test--staged worktree) :to-equal nil)
      (expect (pr-review-git-test--unstaged worktree)
              :to-equal '("D\tdeleted.txt" "M\tedited.txt" "A\tnew-file.txt"
                          "A\tnew-unreviewed.txt" "M\tother.txt" "A\trenamed-new.txt"
                          "D\trenamed-old.txt")))))

;;;; Finish

(describe "pr-review-git-finish"
  :var (fixture clone worktree git-dir)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-fixture-open-reviewed fixture)
            git-dir (pr-review-git-dir worktree))
      ;; A ref of the review that the open step does not make, as a refresh
      ;; leaves `reviewed', and a ref of another review.
      (pr-review-fixture-git clone "update-ref" "refs/pr-review/1/reviewed" "HEAD")
      (pr-review-fixture-git clone "update-ref" "refs/pr-review/12/tip" "HEAD")))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "removes the worktree, its admin directory and every ref of the review"
    (pr-review-fixture-with-environment
      (expect (pr-review-git-finish git-dir) :to-equal (file-name-as-directory worktree))
      (expect (file-exists-p worktree) :not :to-be-truthy)
      (expect (file-exists-p git-dir) :not :to-be-truthy)
      (expect (pr-review-git-test--refs clone "refs/pr-review")
              :to-equal (pr-review-git-test--refs clone "refs/pr-review/12"))
      (expect (length (pr-review-git-test--refs clone "refs/pr-review/12")) :to-equal 1)
      (expect (pr-review-git-reviews clone) :to-equal nil)
      (expect (seq-filter (lambda (line) (string-prefix-p "worktree " line))
                          (pr-review-git-test--lines
                           (pr-review-fixture-git clone "worktree" "list" "--porcelain")))
              :to-equal (list (concat "worktree " (directory-file-name clone))))))

  (it "finishes a review whose worktree directory is gone"
    (pr-review-fixture-with-environment
      (delete-directory worktree t)
      (expect (pr-review-git-finish git-dir) :to-equal (file-name-as-directory worktree))
      (expect (file-exists-p git-dir) :not :to-be-truthy)
      (expect (pr-review-git-test--refs clone "refs/pr-review/1") :to-equal nil)
      (expect (pr-review-git-reviews clone) :to-equal nil))))

;;;; Worktree gone or moved

(defun pr-review-git-test--review-snapshot (worktree)
  "Return what a restore must keep or bring back in the review WORKTREE.
That is the reviewed hunks (`git diff --cached'), the hunks to review
\(`git diff'), the status, HEAD and the notes file."
  (list (pr-review-fixture-git worktree "diff" "--cached")
        (pr-review-fixture-git worktree "diff")
        (pr-review-fixture-git worktree "status" "--porcelain")
        (pr-review-fixture-git worktree "rev-parse" "HEAD")
        (with-temp-buffer
          (insert-file-contents (expand-file-name "pr-review-notes.eld"
                                                  (pr-review-git-dir worktree)))
          (buffer-string))))

(describe "A review worktree that is gone or moved"
  :var (fixture clone worktree git-dir root)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone)
          root (plist-get fixture :root))
    (pr-review-fixture-with-environment
      (setq worktree (file-name-as-directory (pr-review-fixture-open-reviewed fixture))
            git-dir (pr-review-git-dir worktree))
      (with-temp-file (expand-file-name "pr-review-notes.eld" git-dir)
        (insert "(:next-id 2 :notes ((:id 1 :file \"edited.txt\" :instruction \"Fix.\")))\n"))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "restores a deleted worktree with its reviewed hunks and notes"
    (pr-review-fixture-with-environment
      (let ((before (pr-review-git-test--review-snapshot worktree)))
        (expect (car before) :not :to-equal "")
        (delete-directory worktree t)
        (expect (pr-review-git-restore git-dir) :to-equal worktree)
        (expect (with-temp-buffer
                  (insert-file-contents (expand-file-name ".git" worktree))
                  (buffer-string))
                :to-equal (format "gitdir: %s\n" (directory-file-name git-dir)))
        (expect (pr-review-git-test--review-snapshot worktree) :to-equal before)
        ;; The files are those of the reviewed commit.
        (expect (pr-review-fixture-git worktree "diff" "refs/pr-review/1/tip" "--stat")
                :to-equal "")
        (expect (plist-get (car (pr-review-git-reviews clone)) :missing) :to-equal nil)
        (expect (pr-review-fixture-git clone "worktree" "list" "--porcelain")
                :to-match "^locked pr-review #1$"))))

  (it "refuses to restore when the reviewed commit is gone, and creates nothing"
    (pr-review-fixture-with-environment
      (delete-directory worktree t)
      (pr-review-fixture-git clone "update-ref" "-d" "refs/pr-review/1/tip")
      (expect (pr-review-git-restore git-dir)
              :to-throw 'user-error
              '("#1: cannot restore the review worktree: its reviewed commit is gone"))
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "repairs a worktree moved inside the worktrees directory of the clone"
    (pr-review-fixture-with-environment
      (let ((moved (expand-file-name "repo-worktrees/renamed-review/" root))
            (before (pr-review-git-test--review-snapshot worktree)))
        (rename-file (directory-file-name worktree) (directory-file-name moved))
        (let ((review (car (pr-review-git-reviews clone))))
          (expect (plist-get review :missing) :to-equal nil)
          (expect (plist-get review :worktree) :to-equal moved))
        (expect (pr-review-git-test--review-snapshot moved) :to-equal before)
        (expect (pr-review-fixture-git clone "worktree" "list" "--porcelain")
                :to-match (concat "^worktree " (regexp-quote (directory-file-name moved)) "$")))))

  (it "repairs a worktree moved next to the worktrees directory of the clone"
    (pr-review-fixture-with-environment
      (let ((moved (expand-file-name "moved-review/" root)))
        ;; A worktree of another admin directory is not taken for it.
        (pr-review-fixture-git clone "worktree" "add" "-q" "--detach"
                               (expand-file-name "plain" root))
        (rename-file (directory-file-name worktree) (directory-file-name moved))
        (expect (plist-get (car (pr-review-git-reviews clone)) :worktree) :to-equal moved)
        (expect (pr-review-git-dir moved) :to-equal git-dir))))

  (it "treats a worktree moved elsewhere as gone"
    (pr-review-fixture-with-environment
      (let ((moved (expand-file-name "deeper/down/review/" root)))
        (make-directory (expand-file-name "deeper/down" root) t)
        (rename-file (directory-file-name worktree) (directory-file-name moved))
        (let ((review (car (pr-review-git-reviews clone))))
          (expect (plist-get review :missing) :to-equal t)
          (expect (plist-get review :worktree) :to-equal worktree))))))

(describe "pr-review-git-review-worktree"
  :var (fixture)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "finds the top directory and git directory from inside a review worktree"
    (pr-review-fixture-with-environment
      (let* ((worktree (file-name-as-directory (pr-review-fixture-open-reviewed fixture)))
             (inside (expand-file-name "sub/dir/" worktree)))
        (make-directory inside t)
        (expect (pr-review-git-review-worktree inside)
                :to-equal (list :worktree worktree
                                :git-dir (pr-review-git-dir worktree)))
        (expect (pr-review-git-review-worktree-root inside) :to-equal worktree))))

  (it "returns nil in the main clone and in a worktree that is not a review"
    (pr-review-fixture-with-environment
      (let ((clone (plist-get fixture :clone))
            (other (expand-file-name "other-worktree" (plist-get fixture :root))))
        (pr-review-fixture-git clone "worktree" "add" "-q" "--detach" other)
        (expect (pr-review-git-review-worktree clone) :to-be nil)
        (expect (pr-review-git-review-worktree other) :to-be nil)))))

(provide 'pr-review-git-test)
;;; pr-review-git-test.el ends here
