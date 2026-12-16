;;; pr-review-finish-test.el --- Tests of finishing a review -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of `pr-review-finish' and `pr-review-finish-review' on the
;; fixture review: the question, the offer for unsent notes, what is
;; removed, and a review whose worktree directory is gone.  The git step
;; itself is tested in `pr-review-git-test'.

;;; Code:

(require 'buttercup)
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun pr-review-finish-test--refs (clone id)
  "Return the names of the private refs of review ID in CLONE."
  (split-string (pr-review-fixture-git clone "for-each-ref" "--format=%(refname)"
                                       (format "refs/pr-review/%s/" id))
                "\n" t))

(defun pr-review-finish-test--worktree-buffers (worktree)
  "Return the names of the live buffers whose directory or file is in WORKTREE.
Names are compared, so this works also when WORKTREE is gone."
  (let ((prefix (file-name-as-directory (expand-file-name worktree))))
    (mapcar #'buffer-name
            (seq-filter (lambda (buffer)
                          (with-current-buffer buffer
                            (or (and buffer-file-name
                                     (string-prefix-p prefix
                                                      (expand-file-name buffer-file-name)))
                                (string-prefix-p prefix
                                                 (expand-file-name default-directory)))))
                        (buffer-list)))))

(defun pr-review-finish-test--add-note (worktree instruction)
  "Add an unsent whole-file note with INSTRUCTION to the review WORKTREE.
Return its id."
  (plist-get (pr-review-notes-add (pr-review-git-dir worktree)
                                  (list :origin 'file :side 'new :file "edited.txt"
                                        :old-file nil :status 'modified :lines nil
                                        :code nil :diff nil :instruction instruction
                                        :commit (pr-review-fixture-git
                                                 worktree "rev-parse" "refs/pr-review/1/tip")))
             :id))

(describe "pr-review-finish"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (require 'pr-review)
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (file-name-as-directory (pr-review-status-fixture-open fixture)))))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "asks, then removes the worktree, its refs and every buffer of it"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (find-file-noselect (expand-file-name "edited.txt" worktree))
      (let ((other (find-file-noselect (expand-file-name "edited.txt" clone))))
        (pr-review-status-fixture-show worktree)
        (expect (pr-review-finish-test--worktree-buffers worktree) :to-be-truthy)
        (call-interactively #'pr-review-finish)
        (expect 'yes-or-no-p :to-have-been-called-with
                "Finish review #1 and remove its worktree? ")
        (expect (file-exists-p worktree) :not :to-be-truthy)
        (expect (pr-review-finish-test--refs clone 1) :to-equal nil)
        (expect (pr-review-git-reviews clone) :to-equal nil)
        (expect (pr-review-finish-test--worktree-buffers worktree) :to-equal nil)
        (expect (buffer-live-p other) :to-be-truthy)
        (kill-buffer other))))

  (it "changes nothing on no"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value nil)
      (spy-on 'completing-read)
      (pr-review-finish-test--add-note worktree "Fix it.")
      (pr-review-status-fixture-show worktree)
      (expect (call-interactively #'pr-review-finish) :to-equal nil)
      (expect 'completing-read :not :to-have-been-called)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (length (pr-review-finish-test--refs clone 1)) :to-equal 3)
      (expect (pr-review-finish-test--worktree-buffers worktree) :to-be-truthy)))

  (it "removes sent notes without a question"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read)
      (let ((id (pr-review-finish-test--add-note worktree "Fix it.")))
        (pr-review-notes-mark-sent (pr-review-git-dir worktree) (list id) 'copied "copied"))
      (pr-review-status-fixture-show worktree)
      (call-interactively #'pr-review-finish)
      (expect 'completing-read :not :to-have-been-called)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "offers submit first by default when unsent notes remain, which cancels the finish"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt _choices &rest args) (nth 4 args)))
      (spy-on 'pr-review-submit)
      (pr-review-finish-test--add-note worktree "Fix it.")
      (pr-review-finish-test--add-note worktree "And this.")
      (pr-review-status-fixture-show worktree)
      (expect (call-interactively #'pr-review-finish) :to-equal nil)
      (expect (spy-calls-args-for 'completing-read 0)
              :to-equal (list "#1 has 2 unsent review notes. What first (default Submit first): "
                              '("Submit first" "Copy as Markdown, then finish"
                                "Discard and finish" "Cancel")
                              nil t nil nil "Submit first"))
      (expect 'pr-review-submit :to-have-been-called)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (length (pr-review-finish-test--refs clone 1)) :to-equal 3)))

  (it "copies the unsent notes as Markdown, marking them sent, then finishes"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Copy as Markdown, then finish")
      (pr-review-finish-test--add-note worktree "Fix it.")
      (let ((git-dir (pr-review-git-dir worktree)))
        (spy-on 'pr-review-notes-mark-sent :and-call-through)
        (pr-review-status-fixture-show worktree)
        (call-interactively #'pr-review-finish)
        (expect 'pr-review-notes-mark-sent :to-have-been-called-with
                git-dir '(1) 'copied "copied"))
      (expect (current-kill 0) :to-match "\\`## Review of PR #1: The fixture pull request\n")
      (expect (current-kill 0) :to-match "\n### 1\\. `edited\\.txt` (whole file)\n\nFix it\\.")
      (expect (file-exists-p worktree) :not :to-be-truthy)
      (expect (pr-review-finish-test--refs clone 1) :to-equal nil)))

  (it "discards the unsent notes and finishes"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Discard and finish")
      (spy-on 'kill-new)
      (pr-review-finish-test--add-note worktree "Fix it.")
      (pr-review-status-fixture-show worktree)
      (call-interactively #'pr-review-finish)
      (expect 'kill-new :not :to-have-been-called)
      (expect (file-exists-p worktree) :not :to-be-truthy)
      (expect (pr-review-git-reviews clone) :to-equal nil)))

  (it "keeps everything on Cancel"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Cancel")
      (pr-review-finish-test--add-note worktree "Fix it.")
      (pr-review-status-fixture-show worktree)
      (expect (call-interactively #'pr-review-finish) :to-equal nil)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (pr-review-notes-unsent-count (pr-review-git-dir worktree)) :to-equal 1)
      (expect (length (pr-review-finish-test--refs clone 1)) :to-equal 3)))

  (it "calls the finish functions with the worktree before the buffers go"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (let* ((buffers-then 'unset)
             (pr-review-finish-functions
              (list (lambda (_dir) (error "LSP is not running"))
                    (lambda (dir)
                      (setq buffers-then (list dir (file-exists-p dir)
                                               (and (pr-review-finish-test--worktree-buffers
                                                     dir)
                                                    t)))))))
        (pr-review-status-fixture-show worktree)
        (call-interactively #'pr-review-finish)
        (expect buffers-then :to-equal (list worktree nil t))
        (expect (pr-review-finish-test--worktree-buffers worktree) :to-equal nil))))

  (it "first offers to complete or undo an interrupted refresh"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-check-interrupted)
      (spy-on 'yes-or-no-p :and-return-value nil)
      (pr-review-status-fixture-show worktree)
      (call-interactively #'pr-review-finish)
      (expect 'pr-review-check-interrupted :to-have-been-called-with worktree)))

  (it "does nothing on Bitbucket"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review-bitbucket--api)
      (spy-on 'yes-or-no-p :and-return-value t)
      (pr-review-status-fixture-show worktree)
      (call-interactively #'pr-review-finish)
      (expect 'pr-review-bitbucket--api :not :to-have-been-called)))

  (it "refuses outside a review worktree"
    (let ((default-directory clone))
      (expect (call-interactively #'pr-review-finish)
              :to-throw 'user-error '("Not in a review worktree"))))

  (it "is f in the Review group of the menu"
    (expect (plist-get (cdr (transient-get-suffix 'pr-review-menu "f")) :command)
            :to-be 'pr-review-finish)))

(describe "pr-review-finish-review on a review whose worktree is gone"
  :var (fixture clone worktree review)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (require 'pr-review)
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (file-name-as-directory (pr-review-status-fixture-open fixture)))
      (pr-review-finish-test--add-note worktree "Fix it.")
      (delete-directory worktree t)
      (let ((listed (car (pr-review-git-reviews clone))))
        (setq review (list :git-dir (plist-get listed :git-dir)
                           :worktree (plist-get listed :worktree))))))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "does not offer submit, and cancels by default"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt _choices &rest args) (nth 4 args)))
      (expect (pr-review-finish-review review) :to-equal nil)
      (expect (spy-calls-args-for 'completing-read 0)
              :to-equal (list "#1 has 1 unsent review note. What first (default Cancel): "
                              '("Copy as Markdown, then finish" "Discard and finish" "Cancel")
                              nil t nil nil "Cancel"))
      (expect (pr-review-git-reviews clone) :to-be-truthy)))

  (it "copies the notes and removes the admin directory and the refs"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Copy as Markdown, then finish")
      (expect (pr-review-finish-review review) :to-equal worktree)
      (expect (current-kill 0) :to-match "\n### 1\\. `edited\\.txt` (whole file)\n\nFix it\\.")
      (expect (file-exists-p (plist-get review :git-dir)) :not :to-be-truthy)
      (expect (pr-review-git-reviews clone) :to-equal nil)
      (expect (pr-review-finish-test--refs clone 1) :to-equal nil))))

(provide 'pr-review-finish-test)
;;; pr-review-finish-test.el ends here
