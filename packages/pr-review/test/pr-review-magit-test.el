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
              :to-equal '(unstaged staged))
      (expect (pr-review-status-fixture-heading 'unstaged) :to-equal "To review (4)")
      (expect (pr-review-status-fixture-files 'unstaged)
              :to-equal '("edited.txt" "new-file.txt" "new-unreviewed.txt"
                          "renamed-old.txt -> renamed-new.txt"))
      (expect (pr-review-status-fixture-heading 'staged) :to-equal "Reviewed (2)")
      (expect (pr-review-status-fixture-files 'staged)
              :to-equal '("deleted.txt" "other.txt"))
      (expect (oref (pr-review-status-fixture-section 'staged) hidden) :not :to-be-truthy)))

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
