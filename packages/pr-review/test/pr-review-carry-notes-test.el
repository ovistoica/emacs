;;; pr-review-carry-notes-test.el --- Tests of notes carried across a refresh -*- lexical-binding: t; -*-

;;; Commentary:

;; Git tests of the review notes that a refresh, a completed interrupted
;; refresh and a restart carry to the new reviewed commit, and that undo
;; puts back.  They run against the fixture of `pr-review-fixture' and are
;; skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'seq)
(require 'pr-review-git)
(require 'pr-review-notes)
(require 'pr-review-fixture
         (expand-file-name "pr-review-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun pr-review-carry-notes-test--facts (fixture)
  "Return the pull request facts of FIXTURE that a refresh reads."
  (list :title "The fixture pull request" :author "Agent" :description "Changes."
        :state "OPEN" :source (plist-get fixture :source)
        :destination (plist-get fixture :destination)))

(defun pr-review-carry-notes-test--add (worktree &rest fields)
  "Add a note with FIELDS to the review of WORKTREE and return its id.
The note is an unsent stock-hunk note on the new side, written at the
reviewed commit, unless FIELDS say otherwise."
  (let ((note (list :origin 'stock-hunk :side 'new :status 'modified
                    :instruction "Look." :code "code" :created "2026-12-17T10:00:00+0000"
                    :commit (pr-review-fixture-git worktree "rev-parse" "refs/pr-review/1/tip"))))
    (while fields
      (setq note (plist-put note (pop fields) (pop fields))))
    (plist-get (pr-review-notes-add (pr-review-git-dir worktree) note) :id)))

(defun pr-review-carry-notes-test--note (worktree id)
  "Return the note ID of the review of WORKTREE."
  (pr-review-notes-get (pr-review-git-dir worktree) id))

(defun pr-review-carry-notes-test--place (worktree id)
  "Return (FILE LINES COMMIT) of the note ID of the review of WORKTREE."
  (let ((note (pr-review-carry-notes-test--note worktree id)))
    (list (plist-get note :file) (plist-get note :lines) (plist-get note :commit))))

(defun pr-review-carry-notes-test--commit (fixture message change)
  "Let the agent of FIXTURE commit CHANGE on the pull request and push it.
CHANGE is called with the agent's directory.  Return the new tip."
  (let ((agent (plist-get fixture :agent)))
    (funcall change agent)
    (pr-review-fixture-git agent "add" "-A")
    (pr-review-fixture-git agent "commit" "-q" "-m" message)
    (pr-review-fixture-git agent "push" "-q" "origin" pr-review-fixture-source)
    (pr-review-fixture-git agent "rev-parse" "HEAD")))

(defun pr-review-carry-notes-test--insert-lines (file after count)
  "Insert COUNT new lines into FILE after its line AFTER."
  (let ((lines (split-string (with-temp-buffer (insert-file-contents file) (buffer-string))
                             "\n")))
    (with-temp-file file
      (insert (string-join (append (seq-take lines after)
                                   (mapcar (lambda (i) (format "inserted %d" i))
                                           (number-sequence 1 count))
                                   (nthcdr after lines))
                           "\n")))))

(defun pr-review-carry-notes-test--push-added-hunk (fixture)
  "Push 3 lines added after line 10 of edited.txt to FIXTURE's pull request.
Return the new tip."
  (pr-review-carry-notes-test--commit
   fixture "pr: adds three lines"
   (lambda (agent)
     (pr-review-carry-notes-test--insert-lines (expand-file-name "edited.txt" agent) 10 3))))

(describe "Notes carried across a refresh"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-fixture-open-reviewed fixture))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "moves an unsent note below an added hunk down by the hunk's size"
    (pr-review-fixture-with-environment
      (let ((above (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(5 . 5)))
            (below (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(20 . 22)))
            (t2 (pr-review-carry-notes-test--push-added-hunk fixture)))
        (pr-review-git-refresh worktree (pr-review-carry-notes-test--facts fixture))
        (expect (pr-review-carry-notes-test--place worktree above)
                :to-equal (list "edited.txt" '(5 . 5) t2))
        (expect (pr-review-carry-notes-test--place worktree below)
                :to-equal (list "edited.txt" '(23 . 25) t2)))))

  (it "moves an old-side note when the merge-base moved"
    (pr-review-fixture-with-environment
      (let* ((note (pr-review-carry-notes-test--add worktree :side 'old :file "other.txt"
                                                    :lines '(30 . 31)))
             (agent (plist-get fixture :agent)))
        (pr-review-fixture-git agent "checkout" "-q" "main")
        (pr-review-carry-notes-test--insert-lines (expand-file-name "other.txt" agent) 5 2)
        (pr-review-fixture-git agent "commit" "-q" "-am" "main: two lines more")
        (pr-review-fixture-git agent "push" "-q" "origin" "main")
        (pr-review-fixture-git agent "checkout" "-q" pr-review-fixture-source)
        (pr-review-fixture-git agent "rebase" "-q" "main")
        (pr-review-fixture-git agent "push" "-q" "--force" "origin" pr-review-fixture-source)
        (pr-review-git-refresh worktree (pr-review-carry-notes-test--facts fixture))
        (expect (pr-review-carry-notes-test--place worktree note)
                :to-equal (list "other.txt" '(32 . 33)
                                (pr-review-fixture-git agent "rev-parse" "HEAD"))))))

  (it "keeps the lines of an old-side note when the merge-base did not move"
    (pr-review-fixture-with-environment
      (let ((note (pr-review-carry-notes-test--add worktree :side 'old :file "edited.txt"
                                                   :lines '(20 . 22)))
            (t2 (pr-review-carry-notes-test--push-added-hunk fixture)))
        (pr-review-git-refresh worktree (pr-review-carry-notes-test--facts fixture))
        (expect (pr-review-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(20 . 22) t2)))))

  (it "follows a rename, and moves only the path of a whole-file note"
    (pr-review-fixture-with-environment
      (let* ((lines (pr-review-carry-notes-test--add worktree :file "other.txt"
                                                     :lines '(25 . 26)))
             (whole (pr-review-carry-notes-test--add worktree :origin 'file :status 'new
                                                     :file "new-file.txt" :lines nil))
             (t2 (pr-review-carry-notes-test--commit
                  fixture "pr: renames two files"
                  (lambda (agent)
                    (pr-review-fixture-git agent "mv" "other.txt" "other-renamed.txt")
                    (pr-review-fixture-git agent "mv" "new-file.txt" "brand-new.txt")))))
        (pr-review-git-refresh worktree (pr-review-carry-notes-test--facts fixture))
        (expect (pr-review-carry-notes-test--place worktree lines)
                :to-equal (list "other-renamed.txt" '(25 . 26) t2))
        (expect (pr-review-carry-notes-test--place worktree whole)
                :to-equal (list "brand-new.txt" nil t2)))))

  (it "leaves sent notes, General notes and Description notes alone"
    (pr-review-fixture-with-environment
      (let* ((git-dir (pr-review-git-dir worktree))
             (ids (list (pr-review-carry-notes-test--add
                         worktree :file "edited.txt" :lines '(20 . 22)
                         :sent '(:batch 1 :target copied :time "2026-12-17T10:00:00+0000"))
                        (pr-review-carry-notes-test--add
                         worktree :origin 'general :side nil :status nil)
                        (pr-review-carry-notes-test--add
                         worktree :origin 'description :side nil :status nil
                         :quote "Changes.")))
             (before (mapcar (lambda (id) (pr-review-notes-get git-dir id)) ids)))
        (pr-review-carry-notes-test--push-added-hunk fixture)
        (pr-review-git-refresh worktree (pr-review-carry-notes-test--facts fixture))
        (expect (mapcar (lambda (id) (pr-review-notes-get git-dir id)) ids)
                :to-equal before))))

  (it "is undone with the refresh, leaving notes written after it"
    (pr-review-fixture-with-environment
      (let* ((git-dir (pr-review-git-dir worktree))
             (t1 (pr-review-fixture-git worktree "rev-parse" "refs/pr-review/1/tip"))
             (moved (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                     :lines '(20 . 22)))
             (gone (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(40 . 40)))
             (t2 (pr-review-carry-notes-test--push-added-hunk fixture)))
        (pr-review-git-refresh worktree (pr-review-carry-notes-test--facts fixture))
        (expect (pr-review-carry-notes-test--place worktree moved)
                :to-equal (list "edited.txt" '(23 . 25) t2))
        ;; Ticket 39 marks a note outdated; undo takes that back too.
        (pr-review-notes-replace git-dir (plist-put (pr-review-notes-get git-dir moved)
                                                    :outdated t))
        (pr-review-notes-delete git-dir gone)
        (let* ((later (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                       :lines '(30 . 30)))
               (written (pr-review-notes-get git-dir later)))
          (pr-review-git-undo-refresh worktree)
          (expect (pr-review-carry-notes-test--place worktree moved)
                  :to-equal (list "edited.txt" '(20 . 22) t1))
          (expect (plist-member (pr-review-notes-get git-dir moved) :outdated)
                  :not :to-be-truthy)
          (expect (pr-review-notes-get git-dir gone) :to-equal nil)
          (expect (pr-review-notes-get git-dir later) :to-equal written))
        (expect (plist-member (pr-review-git-read-state (pr-review-git-state-file worktree))
                              :previous-note-places)
                :not :to-be-truthy))))

  (it "moves notes once when an interrupted refresh is completed, and undoes it"
    (pr-review-fixture-with-environment
      (let* ((t1 (pr-review-fixture-git worktree "rev-parse" "refs/pr-review/1/tip"))
             (note (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(20 . 22)))
             (t2 (pr-review-carry-notes-test--push-added-hunk fixture))
             ;; A note already carried before the refresh was cut off.
             (carried (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                       :lines '(23 . 25) :commit t2))
             (hook (expand-file-name ".git/hooks/post-checkout" clone)))
        ;; git restore runs post-checkout; a failing hook stops step 5.
        (make-directory (file-name-directory hook) t)
        (with-temp-file hook (insert "#!/bin/sh\nexit 1\n"))
        (set-file-modes hook #o755)
        (expect (pr-review-git-refresh worktree (pr-review-carry-notes-test--facts fixture))
                :to-throw 'pr-review-git-error)
        (delete-file hook)
        (expect (pr-review-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(20 . 22) t1))
        (pr-review-git-refresh-apply worktree)
        (expect (pr-review-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(23 . 25) t2))
        (expect (pr-review-carry-notes-test--place worktree carried)
                :to-equal (list "edited.txt" '(23 . 25) t2))
        (pr-review-git-undo-refresh worktree)
        (expect (pr-review-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(20 . 22) t1)))))

  (it "carries notes at a restart"
    (pr-review-fixture-with-environment
      (let ((note (pr-review-carry-notes-test--add worktree :file "edited.txt"
                                                   :lines '(20 . 22)))
            (t2 (pr-review-carry-notes-test--push-added-hunk fixture)))
        (pr-review-git-restart worktree (pr-review-carry-notes-test--facts fixture))
        (expect (pr-review-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(23 . 25) t2))))))

(provide 'pr-review-carry-notes-test)
;;; pr-review-carry-notes-test.el ends here
