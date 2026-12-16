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

(defun pr-review-magit-test-compose (instruction)
  "Type INSTRUCTION in the note compose buffer and save it with C-c C-c."
  (with-current-buffer pr-review-notes-compose-buffer-name
    (goto-char (point-max))
    (insert instruction)
    (pr-review-status-fixture-press "C-c C-c")))

(defun pr-review-magit-test-compose-header ()
  "Return the header text of the note compose buffer."
  (with-current-buffer pr-review-notes-compose-buffer-name
    (buffer-substring-no-properties (point-min) pr-review-notes--compose-start)))

(defun pr-review-magit-test-notes (worktree)
  "Return the stored notes of the review WORKTREE."
  (plist-get (pr-review-notes-read (pr-review-git-dir worktree)) :notes))

(defun pr-review-magit-test-select-line (hunk regexp)
  "Select the line of HUNK that matches REGEXP, from its start to its end."
  (transient-mark-mode 1)
  (goto-char (oref hunk content))
  (re-search-forward regexp (oref hunk end))
  (set-mark (line-beginning-position))
  (goto-char (line-end-position))
  (activate-mark)
  (magit-section-update-highlight))

(defun pr-review-magit-test-note-sections ()
  "Return the note sections of the \"Review notes\" section."
  (oref (pr-review-status-fixture-section 'pr-review-notes) children))

(describe "Review notes in the review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (require 'pr-review)
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))))
  (after-each
    (when (get-buffer pr-review-notes-compose-buffer-name)
      (kill-buffer pr-review-notes-compose-buffer-name))
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "starts a note at the right file and line with . on a hunk"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (cadr (pr-review-status-fixture-hunks 'unstaged "edited.txt")))
      (pr-review-status-fixture-press ".")
      (expect (pr-review-magit-test-compose-header)
              :to-match "\\`Note on edited\\.txt:27-33\n.*edited line 27\n")
      (pr-review-magit-test-compose "Use a constant.\n\nIt repeats.")
      (let ((note (car (pr-review-magit-test-notes worktree))))
        (expect (length (pr-review-magit-test-notes worktree)) :to-equal 1)
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-hunk :side new :file "edited.txt"
                                :old-file nil :status modified :lines (27 . 33)))
        (expect (plist-get note :code)
                :to-equal (mapconcat (lambda (n)
                                       (format "edited line %d%s\n" n
                                               (if (= n 30) " CHANGED BY PR" "")))
                                     (number-sequence 27 33) ""))
        (expect (plist-get note :diff) :to-match "^-edited line 30\n\\+edited line 30 CHANGED")
        (expect (plist-get note :instruction) :to-equal "Use a constant.\n\nIt repeats.")
        (expect (plist-get note :commit)
                :to-equal (pr-review-fixture-git (plist-get fixture :agent) "rev-parse"
                                                 (plist-get fixture :source)))
        (expect (plist-get note :created)
                :to-match "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]T[0-9:]\\{8\\}[-+][0-9:]+\\'"))
      ;; The section sits before "To review", one child per note.
      (with-current-buffer (pr-review-status-fixture-show worktree)
        (expect (mapcar (lambda (section) (oref section type))
                        (oref magit-root-section children))
                :to-equal '(pr-review-notes unstaged))
        (expect (pr-review-status-fixture-heading 'pr-review-notes)
                :to-equal "Review notes (1)")
        (let ((note (car (pr-review-magit-test-note-sections))))
          (expect (oref note value) :to-equal 1)
          (expect (string-trim (buffer-substring-no-properties (oref note start)
                                                               (oref note content)))
                  :to-equal "edited.txt:27-33  Use a constant.")
          (expect (oref note hidden) :to-be-truthy)
          (pr-review-status-fixture-goto note)
          (pr-review-status-fixture-press "TAB")
          (expect (oref note hidden) :not :to-be-truthy)
          (expect (buffer-substring-no-properties (oref note content) (oref note end))
                  :to-match "It repeats\\.\n\\(.*\n\\)*.*edited line 30 CHANGED BY PR")))))

  (it "puts a selection of only removed lines on the old side, with the code of HEAD"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-magit-test-select-line
       (cadr (pr-review-status-fixture-hunks 'unstaged "edited.txt")) "^-edited line 30$")
      (pr-review-status-fixture-press ".")
      (expect (pr-review-magit-test-compose-header)
              :to-match "\\`Note on edited\\.txt:old 30\n")
      (pr-review-magit-test-compose "Why was this removed?")
      (let ((note (car (pr-review-magit-test-notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-region :side old :file "edited.txt"
                                :old-file nil :status modified :lines (30 . 30)))
        (expect (plist-get note :code) :to-equal "edited line 30\n")
        (expect (plist-get note :diff) :to-equal "-edited line 30\n"))))

  (it "reads old-side lines of a file whose rename is reviewed from its old path"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (car (pr-review-status-fixture-hunks 'unstaged "renamed-new.txt")))
      (pr-review-status-fixture-press "s")
      (pr-review-magit-test-select-line
       (car (pr-review-status-fixture-hunks 'unstaged "renamed-new.txt"))
       "^-renamed line 15$")
      (pr-review-status-fixture-press ".")
      (pr-review-magit-test-compose "Why?")
      (let ((note (car (pr-review-magit-test-notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-region :side old :file "renamed-old.txt"
                                :old-file "renamed-old.txt" :status renamed :lines (15 . 15)))
        (expect (plist-get note :code) :to-equal "renamed line 15\n"))))

  (it "puts a hunk of a deleted file on the old side"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (car (pr-review-status-fixture-hunks 'unstaged "deleted.txt")))
      (pr-review-status-fixture-press ".")
      (pr-review-magit-test-compose "Keep it.")
      (let ((note (car (pr-review-magit-test-notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-hunk :side old :file "deleted.txt"
                                :old-file nil :status deleted :lines (1 . 20)))
        (expect (plist-get note :code) :to-match "\\`deleted line 1\n"))))

  (it "puts a note on the whole file from a file heading and from the rename lines"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (pr-review-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (pr-review-status-fixture-press ".")
      (expect (pr-review-magit-test-compose-header)
              :to-match "\\`Note on renamed-new\\.txt (whole file)\n")
      (pr-review-magit-test-compose "Why the new name?")
      (pr-review-status-fixture-goto
       (car (pr-review-status-fixture-hunks 'unstaged "renamed-new.txt")))
      (pr-review-status-fixture-press ".")
      (pr-review-magit-test-compose "Again.")
      (dolist (note (pr-review-magit-test-notes worktree))
        (expect (seq-subseq note 2 16)
                :to-equal '(:origin file :side new :file "renamed-new.txt"
                                    :old-file "renamed-old.txt" :status renamed
                                    :lines nil :code nil)))))

  (it "visits, edits and deletes the note at point"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-status-fixture-goto
       (cadr (pr-review-status-fixture-hunks 'unstaged "edited.txt")))
      (pr-review-status-fixture-press ".")
      (pr-review-magit-test-compose "First.")
      (pr-review-status-fixture-goto
       (car (pr-review-status-fixture-hunks 'unstaged "deleted.txt")))
      (pr-review-status-fixture-press ".")
      (pr-review-magit-test-compose "Second.")
      (let ((status (pr-review-status-fixture-show worktree)))
        ;; RET visits the code of a new-side note in the worktree.
        (pr-review-status-fixture-goto (car (pr-review-magit-test-note-sections)))
        (pr-review-status-fixture-press "RET")
        (expect buffer-file-name :to-equal (expand-file-name "edited.txt" worktree))
        (expect (line-number-at-pos) :to-equal 27)
        ;; RET opens the old version of an old-side note, read-only.
        (set-buffer status)
        (pr-review-status-fixture-goto (cadr (pr-review-magit-test-note-sections)))
        (pr-review-status-fixture-press "RET")
        (expect magit-buffer-revision :to-be-truthy)
        (expect buffer-read-only :to-be-truthy)
        (expect (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                :to-equal "deleted line 1")
        ;; e edits the instruction in place.
        (set-buffer status)
        (pr-review-status-fixture-goto (car (pr-review-magit-test-note-sections)))
        (pr-review-status-fixture-press "e")
        (with-current-buffer pr-review-notes-compose-buffer-name
          (expect (buffer-substring-no-properties pr-review-notes--compose-start (point-max))
                  :to-equal "First.")
          (delete-region pr-review-notes--compose-start (point-max)))
        (pr-review-magit-test-compose "First, edited.")
        (expect (mapcar (lambda (note) (plist-get note :instruction))
                        (pr-review-magit-test-notes worktree))
                :to-equal '("First, edited." "Second."))
        ;; k deletes after confirmation.
        (set-buffer status)
        (spy-on 'y-or-n-p :and-return-value nil)
        (pr-review-status-fixture-goto (car (pr-review-magit-test-note-sections)))
        (pr-review-status-fixture-press "k")
        (expect (length (pr-review-magit-test-notes worktree)) :to-equal 2)
        (spy-on 'y-or-n-p :and-return-value t)
        (pr-review-status-fixture-press "k")
        (expect (mapcar (lambda (note) (plist-get note :id))
                        (pr-review-magit-test-notes worktree))
                :to-equal '(2))
        (expect (pr-review-status-fixture-heading 'pr-review-notes)
                :to-equal "Review notes (1)"))))

  (it "lists only the unsent notes, and none without notes"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (expect (pr-review-status-fixture-section 'pr-review-notes) :not :to-be-truthy)
      (pr-review-notes-write (pr-review-git-dir worktree)
                             '(:next-id 3 :notes ((:id 1 :file "a" :side new :lines nil
                                                   :instruction "Sent." :sent (:batch 1))
                                                  (:id 2 :file "b" :side new :lines nil
                                                   :instruction "Unsent."))))
      (magit-refresh)
      (expect (pr-review-status-fixture-heading 'pr-review-notes)
              :to-equal "Review notes (1)")
      (expect (mapcar (lambda (section) (oref section value))
                      (pr-review-magit-test-note-sections))
              :to-equal '(2)))))

(describe "The review menu"
  (it "opens from C-c r in the review status buffer and offers pr-review-open"
    (require 'pr-review)
    (with-temp-buffer
      (pr-review-status-mode 1)
      (expect (key-binding (kbd "C-c r")) :to-be 'pr-review-menu))
    (expect (plist-get (cdr (transient-get-suffix 'pr-review-menu "o")) :command)
            :to-be 'pr-review-open))

  (it "offers the note commands in its Notes group"
    (require 'pr-review)
    (dolist (entry '(("n" . pr-review-note-new) ("e" . pr-review-note-edit)
                     ("k" . pr-review-note-delete) ("v" . pr-review-note-visit)))
      (expect (plist-get (cdr (transient-get-suffix 'pr-review-menu (car entry))) :command)
              :to-be (cdr entry)))))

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
