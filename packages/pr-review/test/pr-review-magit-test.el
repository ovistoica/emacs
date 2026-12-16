;;; pr-review-magit-test.el --- Magit smoke tests of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; Smoke tests on a fixture review in the real Magit status buffer, and the
;; test of the list of internals.  Run them after each upgrade of Magit.
;; The git tests are skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'pr-review-magit)
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(describe "The progress line"
  (it "counts a file as reviewed when its changes are only staged"
    (expect (pr-review-magit-progress-text '("a.txt" "b.txt") '("c.txt"))
            :to-equal "1 of 3 files reviewed"))

  (it "adds the files that are partly reviewed"
    (expect (pr-review-magit-progress-text '("a.txt" "b.txt") '("b.txt" "c.txt" "d.txt"))
            :to-equal "2 of 4 files reviewed, 1 partly"))

  (it "reads 0 of 0 when nothing is changed"
    (expect (pr-review-magit-progress-text nil nil) :to-equal "0 of 0 files reviewed")))

(describe "The header lines"
  :var (facts)
  (before-each
    (setq facts (list :id 14593 :title "Change report part currencies"
                      :author "Agent Smith" :source "feature/currencies" :destination "main"
                      :tip "a1b2c3d" :subject "Convert report parts to EUR"
                      :link "https://bitbucket.org/ws/kapital/pull-requests/14593"
                      :progress "2 of 5 files reviewed, 1 partly"
                      :state "OPEN")))

  (it "has one fact per line and no State line for an open pull request"
    (expect (pr-review-magit-header-lines facts)
            :to-equal
            '("Review:    #14593 Change report part currencies"
              "Author:    Agent Smith"
              "Branch:    feature/currencies → main"
              "Tip:       a1b2c3d Convert report parts to EUR"
              "Link:      https://bitbucket.org/ws/kapital/pull-requests/14593"
              "Progress:  2 of 5 files reviewed, 1 partly")))

  (it "adds a State line for a merged or a declined pull request"
    (expect (car (last (pr-review-magit-header-lines (plist-put facts :state "MERGED"))))
            :to-equal "State:     MERGED")
    (expect (car (last (pr-review-magit-header-lines (plist-put facts :state "DECLINED"))))
            :to-equal "State:     DECLINED"))

  (it "adds one Submodule line per changed submodule, after the State line"
    (expect (last (pr-review-magit-header-lines
                   (thread-first facts
                                 (plist-put :state "MERGED")
                                 (plist-put :submodules '(("sql/pg_bitemporal" "a1b2c3d" "e4f5a6b")
                                                          ("vendor/lib" "0000000" "1234567")))))
                  3)
            :to-equal
            '("State:     MERGED"
              "Submodule: sql/pg_bitemporal a1b2c3d → e4f5a6b (not reviewed here)"
              "Submodule: vendor/lib 0000000 → 1234567 (not reviewed here)"))))

(describe "The review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "lists the files to review and the reviewed files, and nothing else"
    (pr-review-fixture-with-environment
      (pr-review-fixture-git worktree "add" "-A" "--" "deleted.txt" "other.txt")
      (pr-review-status-fixture-show worktree)
      (expect pr-review-status-mode :to-be-truthy)
      (expect (mapcar (lambda (section) (oref section type))
                      (oref magit-root-section children))
              :to-equal '(pr-review-header pr-review-description pr-review-commits
                                           unstaged staged))
      (expect (pr-review-status-fixture-heading 'unstaged) :to-equal "To review (4)")
      (expect (pr-review-status-fixture-files 'unstaged)
              :to-equal '("edited.txt" "new-file.txt" "new-unreviewed.txt"
                          "renamed-old.txt -> renamed-new.txt"))
      (expect (pr-review-status-fixture-heading 'staged) :to-equal "Reviewed (2)")
      (expect (pr-review-status-fixture-files 'staged)
              :to-equal '("deleted.txt" "other.txt"))
      (expect (oref (pr-review-status-fixture-section 'staged) hidden) :not :to-be-truthy)))

  (it "shows the header of the review, one fact per line"
    (pr-review-fixture-with-environment
      (pr-review-fixture-git worktree "add" "-A" "--" "deleted.txt")
      (pr-review-status-fixture-show worktree)
      (let ((section (pr-review-status-fixture-section 'pr-review-header))
            (tip (pr-review-fixture-git worktree "rev-parse" "--short" "refs/pr-review/1/tip")))
        (expect (split-string (buffer-substring-no-properties (oref section start)
                                                              (oref section end))
                              "\n" t)
                :to-equal
                (list "Review:    #1 The fixture pull request"
                      "Author:    Agent"
                      "Branch:    feature/the-pr → main"
                      (concat "Tip:       " tip " pr: the part that stays unreviewed")
                      (concat "Link:      " (pr-review-fixture-link fixture))
                      "Progress:  1 of 6 files reviewed")))))

  (it "opens the link of the pull request with RET on the header"
    (pr-review-fixture-with-environment
      (spy-on 'browse-url)
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto (pr-review-status-fixture-section 'pr-review-header))
      (pr-review-status-fixture-press "RET")
      (expect 'browse-url :to-have-been-called-with (pr-review-fixture-link fixture))))

  (it "shows the description as indented raw Markdown, collapsed at start"
    (pr-review-fixture-with-environment
      (let* ((file (pr-review-git-state-file worktree))
             (state (pr-review-git-read-state file)))
        (pr-review-git-write-state
         file (plist-put state :description "Changes **two** things.\r\n\r\n- one\r\n- two")))
      (pr-review-status-fixture-show worktree)
      (let ((section (pr-review-status-fixture-section 'pr-review-description)))
        (expect (oref section hidden) :to-be-truthy)
        (expect (pr-review-status-fixture-heading 'pr-review-description)
                :to-equal "Description")
        (expect (buffer-substring-no-properties (oref section content) (oref section end))
                :to-equal "  Changes **two** things.\n\n  - one\n  - two\n\n"))))

  (it "leaves the description out when it is empty"
    (pr-review-fixture-with-environment
      (let* ((file (pr-review-git-state-file worktree))
             (state (pr-review-git-read-state file)))
        (pr-review-git-write-state file (plist-put state :description " \n")))
      (pr-review-status-fixture-show worktree)
      (expect (pr-review-status-fixture-section 'pr-review-description) :not :to-be-truthy)))

  (it "lists the commits of the pull request oldest first, with their full messages"
    (pr-review-fixture-with-environment
      (let ((agent (plist-get fixture :agent)))
        (pr-review-fixture-git agent "commit" "-q" "--allow-empty" "-m" "pr: a third commit"
                               "-m" "Why it is needed.\n\nWhat it leaves out.")
        (pr-review-fixture-git agent "push" "-q" "origin" (plist-get fixture :source)))
      ;; As a refresh would, move the reviewed commit to the new tip.
      (pr-review-fixture-git (plist-get fixture :clone) "fetch" "-q" "origin"
                             (format "+refs/heads/%s:refs/pr-review/1/tip"
                                     (plist-get fixture :source)))
      (pr-review-status-fixture-show worktree)
      (let* ((section (pr-review-status-fixture-section 'pr-review-commits))
             (commits (oref section children))
             (short (lambda (rev) (pr-review-fixture-git worktree "rev-parse" "--short" rev))))
        (expect (pr-review-status-fixture-heading 'pr-review-commits)
                :to-equal "Commits of the pull request (3)")
        (expect (mapcar (lambda (commit) (oref commit type)) commits)
                :to-equal '(commit commit commit))
        (expect (mapcar (lambda (commit)
                          (buffer-substring-no-properties (oref commit start)
                                                          (1- (oref commit content))))
                        commits)
                :to-equal
                (list (concat (funcall short "refs/pr-review/1/tip~2")
                              " pr: the part that gets reviewed")
                      (concat (funcall short "refs/pr-review/1/tip~1")
                              " pr: the part that stays unreviewed")
                      (concat (funcall short "refs/pr-review/1/tip") " pr: a third commit")))
        (expect (oref (car (last commits)) value)
                :to-equal (pr-review-fixture-git worktree "rev-parse" "refs/pr-review/1/tip"))
        (expect (oref (car (last commits)) hidden) :not :to-be-truthy)
        (expect (buffer-substring-no-properties (oref (car (last commits)) content)
                                                (oref (car (last commits)) end))
                :to-equal "    Why it is needed.\n\n    What it leaves out.\n"))))

  (it "shows a commit with RET"
    (pr-review-fixture-with-environment
      (spy-on 'magit-show-commit)
      (pr-review-status-fixture-show worktree)
      (let ((commit (car (oref (pr-review-status-fixture-section 'pr-review-commits)
                               children))))
        (pr-review-status-fixture-goto commit)
        (pr-review-status-fixture-press "RET")
        (expect 'magit-show-commit :to-have-been-called)
        (expect (pr-review-fixture-git worktree "rev-parse"
                                       (car (spy-calls-args-for 'magit-show-commit 0)))
                :to-equal (oref commit value)))))

  (it "turns on by every path that opens Magit in the review worktree"
    (pr-review-fixture-with-environment
      (let ((default-directory (file-name-as-directory worktree)))
        (magit-status)
        (expect pr-review-status-mode :to-be-truthy)
        ;; A second `magit-status' runs the major mode again.
        (magit-status)
        (expect pr-review-status-mode :to-be-truthy)
        (magit-refresh)
        (expect (pr-review-status-fixture-heading 'unstaged) :to-equal "To review (6)"))))

  (it "leaves the status buffer of other repositories alone"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show (plist-get fixture :clone))
      (expect pr-review-status-mode :not :to-be-truthy)
      (expect (local-variable-p 'magit-status-sections-hook) :not :to-be-truthy)))

  (it "shows a new file, a deleted file and a renamed file once"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (expect (pr-review-status-fixture-files 'unstaged)
              :to-equal '("deleted.txt" "edited.txt" "new-file.txt" "new-unreviewed.txt"
                          "other.txt" "renamed-old.txt -> renamed-new.txt"))
      (expect (pr-review-status-fixture-section 'staged) :not :to-be-truthy)
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (expect text :to-match "^new file +new-file\\.txt$")
        (expect text :to-match "^deleted +deleted\\.txt$")
        (expect text :to-match "^renamed +renamed-old\\.txt -> renamed-new\\.txt$"))
      (expect (length (pr-review-status-fixture-hunks 'unstaged "deleted.txt")) :to-equal 1)
      ;; Only the edited hunk of the renamed file, after the rename line.
      (expect (mapcar (lambda (hunk) (oref hunk value))
                      (pr-review-status-fixture-hunks 'unstaged "renamed-new.txt"))
              :to-equal '((rename) (nil (12 7) (12 7))))))

  (it "moves a hunk from \"To review\" to \"Reviewed\" with s, and back with u"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (expect (length (pr-review-status-fixture-hunks 'unstaged "edited.txt")) :to-equal 3)
      (pr-review-status-fixture-goto
       (car (pr-review-status-fixture-hunks 'unstaged "edited.txt")))
      (pr-review-status-fixture-press "s")
      (expect (length (pr-review-status-fixture-hunks 'unstaged "edited.txt")) :to-equal 2)
      (expect (length (pr-review-status-fixture-hunks 'staged "edited.txt")) :to-equal 1)
      (expect (pr-review-fixture-git worktree "diff" "--cached" "--name-only")
              :to-equal "edited.txt")
      (pr-review-status-fixture-goto
       (car (pr-review-status-fixture-hunks 'staged "edited.txt")))
      (pr-review-status-fixture-press "u")
      (expect (length (pr-review-status-fixture-hunks 'unstaged "edited.txt")) :to-equal 3)
      (expect (pr-review-status-fixture-section 'staged) :not :to-be-truthy)))

  (it "stages a hunk of a renamed file, and the rename shows once"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (cadr (pr-review-status-fixture-hunks 'unstaged "renamed-new.txt")))
      (pr-review-status-fixture-press "s")
      (expect (pr-review-status-fixture-files 'staged)
              :to-equal '("renamed-old.txt -> renamed-new.txt"))
      (expect (seq-filter (lambda (file) (string-match-p "renamed" file))
                          (pr-review-status-fixture-files 'unstaged))
              :to-equal nil)
      (expect (pr-review-fixture-git worktree "diff" "--name-status" "-M")
              :not :to-match "renamed")))

  (it "stages a renamed file with both of its paths from its heading"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (pr-review-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (pr-review-status-fixture-press "s")
      (expect (pr-review-status-fixture-files 'staged)
              :to-equal '("renamed-old.txt -> renamed-new.txt"))
      (expect (pr-review-fixture-git worktree "diff" "--cached" "--name-status" "-M")
              :to-match "^R[0-9]+\trenamed-old\\.txt\trenamed-new\\.txt$")))

  (it "keeps a new file a new file with hunks after s and u"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (pr-review-status-fixture-file-section 'unstaged "new-file.txt"))
      (pr-review-status-fixture-press "s")
      (expect (pr-review-status-fixture-files 'staged) :to-equal '("new-file.txt"))
      (expect (member "new-file.txt" (pr-review-status-fixture-files 'unstaged))
              :not :to-be-truthy)
      (pr-review-status-fixture-goto
       (pr-review-status-fixture-file-section 'staged "new-file.txt"))
      (pr-review-status-fixture-press "u")
      (expect (pr-review-status-fixture-section 'staged) :not :to-be-truthy)
      (expect (length (pr-review-status-fixture-hunks 'unstaged "new-file.txt")) :to-equal 1)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "^new file +new-file\\.txt$")))

  (it "stages a binary file as a whole"
    (pr-review-fixture-with-environment
      (let ((coding-system-for-write 'binary))
        (with-temp-file (expand-file-name "image.bin" worktree)
          (set-buffer-multibyte nil)
          (insert (unibyte-string 0 1 2 0 255 0 7))))
      (pr-review-status-fixture-show worktree)
      (let ((file (pr-review-status-fixture-file-section 'unstaged "image.bin")))
        (expect (buffer-substring-no-properties (oref file start) (oref file content))
                :to-match "(binary)")
        (pr-review-status-fixture-goto file))
      (pr-review-status-fixture-press "s")
      (expect (pr-review-status-fixture-files 'staged) :to-equal '("image.bin"))
      (expect (member "image.bin" (pr-review-status-fixture-files 'unstaged))
              :not :to-be-truthy)))

  (it "visits the merge-base blob of a deleted file with C-j"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (let ((status (current-buffer)))
        (pr-review-status-fixture-goto
         (car (pr-review-status-fixture-hunks 'unstaged "deleted.txt")))
        (pr-review-status-fixture-press "C-j")
        (expect (current-buffer) :not :to-be status)
        (expect magit-blob-mode :to-be-truthy)
        (expect buffer-read-only :to-be-truthy)
        (expect (buffer-substring-no-properties (point-min) (line-end-position))
                :to-equal "deleted line 1")
        (kill-buffer)))))

(describe "The review menu"
  (it "opens from C-c r in the review status buffer and offers pr-review-open"
    (require 'pr-review)
    (with-temp-buffer
      (pr-review-status-mode 1)
      (expect (key-binding (kbd "C-c r")) :to-be 'pr-review-menu))
    (expect (plist-get (cdr (transient-get-suffix 'pr-review-menu "o")) :command)
            :to-be 'pr-review-open)))

(describe "The list of internals"
  (it "has every internal bound with the expected arity"
    (dolist (entry pr-review-magit-internals)
      (expect (cons (nth 1 entry) (pr-review-magit-internal-ok-p entry))
              :to-equal (cons (nth 1 entry) t))))

  (it "names a changed Magit internal in a user-error"
    (cl-letf (((symbol-function 'magit--git-wash) (lambda (washer) washer)))
      (expect (pr-review-magit-check-internals)
              :to-throw 'user-error
              '("Magit internals that pr-review needs are missing or changed: magit--git-wash")))))

(provide 'pr-review-magit-test)
;;; pr-review-magit-test.el ends here
