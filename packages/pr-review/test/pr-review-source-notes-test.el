;;; pr-review-source-notes-test.el --- Tests of notes from source files and under the code -*- lexical-binding: t; -*-

;;; Commentary:

;; Ticket 29: `C-c r n' in a source buffer of a review worktree, and the
;; option `pr-review-show-notes-under-code', which highlights the lines of
;; each unsent note and shows its instruction under them, in source files
;; and in stock hunks of the review status buffer.  The pure parts are in
;; `pr-review-notes-test.el'.  These run against the git fixture and are
;; skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'pr-review)
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun pr-review-source-notes-test--visit (worktree file &optional line)
  "Visit FILE of WORKTREE, make its buffer current, and go to LINE."
  (set-buffer (find-file-noselect (expand-file-name file worktree)))
  (goto-char (point-min))
  (when line
    (forward-line (1- line))))

(defun pr-review-source-notes-test--compose (instruction)
  "Type INSTRUCTION in the note compose buffer and save it with C-c C-c."
  (with-current-buffer pr-review-notes-compose-buffer-name
    (goto-char (point-max))
    (insert instruction)
    (pr-review-status-fixture-press "C-c C-c")))

(defun pr-review-source-notes-test--compose-header ()
  "Return the header text of the note compose buffer."
  (with-current-buffer pr-review-notes-compose-buffer-name
    (buffer-substring-no-properties (point-min) pr-review-notes--compose-start)))

(defun pr-review-source-notes-test--notes (worktree)
  "Return the stored notes of the review WORKTREE."
  (plist-get (pr-review-notes-read (pr-review-git-dir worktree)) :notes))

(defun pr-review-source-notes-test--highlights (&optional start end)
  "Return the note highlights of the current buffer between START and END.
Each is (ID FIRST-TEXT LAST-TEXT INSTRUCTION): the note id, the text of
the first and of the last highlighted line, and the text shown under
them, without properties.  Sorted by id."
  (let (found)
    (dolist (overlay (overlays-in (or start (point-min)) (or end (point-max))))
      (when (and (overlay-get overlay 'pr-review-note)
                 (eq (overlay-get overlay 'face) 'pr-review-note-lines))
        (let ((text (seq-find (lambda (other)
                                (and (eql (overlay-get other 'pr-review-note)
                                          (overlay-get overlay 'pr-review-note))
                                     (overlay-get other 'after-string)))
                              (overlays-in (overlay-end overlay) (overlay-end overlay)))))
          (push (list (overlay-get overlay 'pr-review-note)
                      (save-excursion
                        (goto-char (overlay-start overlay))
                        (buffer-substring-no-properties (line-beginning-position)
                                                        (line-end-position)))
                      (save-excursion
                        (goto-char (overlay-end overlay))
                        (buffer-substring-no-properties (line-beginning-position)
                                                        (line-end-position)))
                      (and text (substring-no-properties (overlay-get text 'after-string))))
                found))))
    (seq-sort-by #'car #'< found)))

(defun pr-review-source-notes-test--note (id file lines &rest fields)
  "Return an unsent note ID on LINES of FILE, with FIELDS added."
  (let ((note (list :id id :origin 'source-line :side 'new :file file :old-file nil
                    :status 'modified :lines lines :code "x\n" :diff nil
                    :instruction (format "Note %d." id))))
    (while fields
      (setq note (plist-put note (pop fields) (pop fields))))
    note))

(describe "Review notes from a source file"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))))
  (after-each
    (when (get-buffer pr-review-notes-compose-buffer-name)
      (kill-buffer pr-review-notes-compose-buffer-name))
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "writes a note on the current line, with the file's status in the diff"
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "renamed-new.txt" 15)
      (call-interactively #'pr-review-note-new)
      (expect (pr-review-source-notes-test--compose-header)
              :to-match "\\`Note on renamed-new\\.txt:15\n.*renamed line 15 CHANGED BY PR\n")
      (pr-review-source-notes-test--compose "Why this change?")
      (let ((note (car (pr-review-source-notes-test--notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin source-line :side new :file "renamed-new.txt"
                                :old-file "renamed-old.txt" :status renamed
                                :lines (15 . 15)))
        (expect (plist-get note :code) :to-equal "renamed line 15 CHANGED BY PR\n")
        (expect (plist-get note :diff) :to-be nil)
        (expect (plist-get note :commit)
                :to-equal (pr-review-fixture-git (plist-get fixture :agent) "rev-parse"
                                                 (plist-get fixture :source))))))

  (it "writes a note on the lines of the region"
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "new-file.txt" 2)
      (transient-mark-mode 1)
      (set-mark (point))
      (forward-line 2)
      (activate-mark)
      (call-interactively #'pr-review-note-new)
      (expect mark-active :not :to-be-truthy)
      (pr-review-source-notes-test--compose "Two lines.")
      (let ((note (car (pr-review-source-notes-test--notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin source-region :side new :file "new-file.txt"
                                :old-file nil :status new :lines (2 . 3)))
        (expect (plist-get note :code) :to-equal "new line 2\nnew line 3\n"))))

  (it "gives a file that the pull request leaves alone the status modified"
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "main-touch.txt" 3)
      (call-interactively #'pr-review-note-new)
      (pr-review-source-notes-test--compose "Unchanged.")
      (expect (seq-take (car (pr-review-source-notes-test--notes worktree)) 14)
              :to-equal '(:id 1 :origin source-line :side new :file "main-touch.txt"
                              :old-file nil :status modified :lines (3 . 3)))))

  (it "writes a General note with the menu's N, which RET then visits in the status buffer"
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "edited.txt" 3)
      (transient-mark-mode 1)
      (set-mark (point))
      (forward-line 2)
      (activate-mark)
      (let ((source (current-buffer)))
        (call-interactively (plist-get (cdr (transient-get-suffix 'pr-review-menu "N"))
                                       :command))
        (expect (buffer-local-value 'mark-active source) :to-be-truthy))
      (expect (pr-review-source-notes-test--compose-header)
              :to-equal "Note on Pull request\n\nInstruction for the agent:\n")
      (pr-review-source-notes-test--compose "Rename the title.")
      (expect (seq-take (car (pr-review-source-notes-test--notes worktree)) 8)
              :to-equal '(:id 1 :origin general :code nil :diff nil))
      ;; From the source file, visiting the note shows the review status buffer.
      (pr-review-source-notes-test--visit worktree "edited.txt" 3)
      (spy-on 'completing-read :and-return-value "1  Pull request  Rename the title.")
      (call-interactively #'pr-review-note-visit)
      (expect (derived-mode-p 'magit-status-mode) :to-be-truthy)
      (expect (point) :to-equal (point-min)))))

(describe "Review notes under the code"
  :var (fixture worktree git-dir)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (setq git-dir (pr-review-git-dir worktree))
      (pr-review-notes-write
       git-dir
       (list :next-id 5
             :notes (list (pr-review-source-notes-test--note 1 "edited.txt" '(5 . 6))
                          (pr-review-source-notes-test--note 2 "edited.txt" '(10 . 10)
                                                             :sent '(:batch 1 :number 1))
                          (pr-review-source-notes-test--note 3 "edited.txt" '(20 . 20)
                                                             :side 'old)
                          (pr-review-source-notes-test--note 4 "other.txt" '(1 . 1)))))))
  (after-each
    (customize-set-variable 'pr-review-show-notes-under-code nil)
    (when (get-buffer pr-review-notes-compose-buffer-name)
      (kill-buffer pr-review-notes-compose-buffer-name))
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "is off by default"
    (expect (default-value 'pr-review-show-notes-under-code) :to-be nil)
    (expect (custom-variable-p 'pr-review-show-notes-under-code) :to-be-truthy)
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "edited.txt")
      (expect (pr-review-source-notes-test--highlights) :to-equal nil)))

  (it "highlights the lines of each unsent new-side note of a source file"
    (pr-review-fixture-with-environment
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (pr-review-source-notes-test--visit worktree "edited.txt")
      (expect (pr-review-source-notes-test--highlights)
              :to-equal '((1 "edited line 5 CHANGED BY PR" "edited line 6" "\n  ✎ Note 1.")))))

  (it "turns the highlights on and off in open buffers with the option"
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "edited.txt")
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1))
      (customize-set-variable 'pr-review-show-notes-under-code nil)
      (expect (pr-review-source-notes-test--highlights) :to-equal nil)))

  (it "follows a new, edited, deleted, sent or reopened note"
    (pr-review-fixture-with-environment
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (pr-review-source-notes-test--visit worktree "edited.txt" 30)
      ;; New.
      (call-interactively #'pr-review-note-new)
      (pr-review-source-notes-test--compose "Line 30.")
      (pr-review-source-notes-test--visit worktree "edited.txt")
      (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1 5))
      ;; Edited, from the note under point.
      (pr-review-source-notes-test--visit worktree "edited.txt" 30)
      (call-interactively #'pr-review-note-edit)
      (with-current-buffer pr-review-notes-compose-buffer-name
        (delete-region pr-review-notes--compose-start (point-max)))
      (pr-review-source-notes-test--compose "Line 30, edited.\nSecond line.")
      (pr-review-source-notes-test--visit worktree "edited.txt")
      (expect (nth 3 (cadr (pr-review-source-notes-test--highlights)))
              :to-equal "\n  ✎ Line 30, edited.\n    Second line.")
      ;; Sent, then reopened.
      (pr-review-notes-mark-sent git-dir '(5) 'copied "copied")
      (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1))
      (pr-review-notes-update
       git-dir
       (lambda (notes)
         (plist-put (copy-sequence notes) :notes
                    (mapcar (lambda (note)
                              (let ((reopened (copy-sequence note)))
                                (cl-remf reopened :sent)
                                reopened))
                            (plist-get notes :notes)))))
      (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1 2 5))
      ;; Deleted, from the note under point.
      (spy-on 'y-or-n-p :and-return-value t)
      (pr-review-source-notes-test--visit worktree "edited.txt" 6)
      (call-interactively #'pr-review-note-delete)
      (expect (mapcar (lambda (note) (plist-get note :id))
                      (pr-review-source-notes-test--notes worktree))
              :to-equal '(2 3 4 5))
      (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(2 5))))

  (it "shows no sent note, and shows it again once reopened or edited"
    (pr-review-fixture-with-environment
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (let ((source (progn (pr-review-source-notes-test--visit worktree "edited.txt")
                           (current-buffer))))
        ;; Note 2 is sent.
        (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1))
        ;; C-c r r from the source file, choosing the sent note.
        (spy-on 'completing-read :and-call-fake
                (lambda (_prompt choices &rest _)
                  (seq-find (lambda (choice) (string-prefix-p "2 " choice))
                            (mapcar #'car choices))))
        (call-interactively #'pr-review-note-reopen)
        (expect (plist-get (pr-review-notes-get git-dir 2) :sent) :not :to-be-truthy)
        (with-current-buffer source
          (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1 2)))
        ;; Sent again: its highlight goes.
        (pr-review-notes-mark-sent git-dir '(2) 'copied "copied")
        (with-current-buffer source
          (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1)))
        ;; e on the sent note in the status buffer reopens it with the new text.
        (with-current-buffer (pr-review-status-fixture-show worktree)
          (pr-review-status-fixture-goto
           (car (oref (car (oref (pr-review-status-fixture-section 'pr-review-sent-notes)
                                 children))
                      children)))
          (pr-review-status-fixture-press "e"))
        (with-current-buffer pr-review-notes-compose-buffer-name
          (delete-region pr-review-notes--compose-start (point-max)))
        (pr-review-source-notes-test--compose "Still not fixed.")
        (with-current-buffer source
          (expect (cadr (pr-review-source-notes-test--highlights))
                  :to-equal '(2 "edited line 10" "edited line 10"
                                "\n  ✎ Still not fixed."))))))

  (it "asks which note when several are under point"
    (pr-review-fixture-with-environment
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (pr-review-notes-add git-dir (seq-drop (pr-review-source-notes-test--note
                                              0 "edited.txt" '(6 . 7))
                                             2))
      (pr-review-source-notes-test--visit worktree "edited.txt" 6)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt choices &rest _)
                (seq-find (lambda (choice) (string-prefix-p "5 " choice))
                          (mapcar #'car choices))))
      (spy-on 'y-or-n-p :and-return-value t)
      (call-interactively #'pr-review-note-delete)
      (expect 'completing-read :to-have-been-called)
      (expect (mapcar (lambda (note) (plist-get note :id))
                      (pr-review-source-notes-test--notes worktree))
              :to-equal '(1 2 3 4))))

  (it "keeps the highlights after a revert"
    (pr-review-fixture-with-environment
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (pr-review-source-notes-test--visit worktree "edited.txt")
      (revert-buffer t t t)
      (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(1))))

  (it "highlights unsent notes in stock hunks of the status buffer, in both sections"
    (pr-review-fixture-with-environment
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (pr-review-status-fixture-show worktree)
      (let ((hunk (car (pr-review-status-fixture-hunks 'unstaged "edited.txt"))))
        (expect (pr-review-source-notes-test--highlights (oref hunk start) (oref hunk end))
                :to-equal '((1 "+edited line 5 CHANGED BY PR" " edited line 6"
                               "\n  ✎ Note 1."))))
      (let ((hunk (cadr (pr-review-status-fixture-hunks 'unstaged "edited.txt"))))
        ;; The old-side note 3 is on line 20 of HEAD, outside this hunk.
        (expect (pr-review-source-notes-test--highlights (oref hunk start) (oref hunk end))
                :to-equal nil))
      (pr-review-status-fixture-goto
       (car (pr-review-status-fixture-hunks 'unstaged "edited.txt")))
      (pr-review-status-fixture-press "s")
      (let ((hunk (car (pr-review-status-fixture-hunks 'staged "edited.txt"))))
        (expect (pr-review-source-notes-test--highlights (oref hunk start) (oref hunk end))
                :to-equal '((1 "+edited line 5 CHANGED BY PR" " edited line 6"
                               "\n  ✎ Note 1."))))
      ;; A sent mark, from another buffer, takes the highlight away.
      (with-temp-buffer
        (pr-review-notes-mark-sent git-dir '(1) 'copied "copied"))
      (expect (pr-review-source-notes-test--highlights) :to-equal nil))))

(describe "Outdated notes"
  :var (fixture worktree git-dir)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (setq git-dir (pr-review-git-dir worktree))
      (pr-review-notes-write
       git-dir
       (list :next-id 3
             :notes (list (pr-review-source-notes-test--note 1 "edited.txt" '(5 . 6)
                                                             :outdated t :commit "0ld")
                          (pr-review-source-notes-test--note 2 "edited.txt" '(10 . 10)))))))
  (after-each
    (customize-set-variable 'pr-review-show-notes-under-code nil)
    (when (get-buffer pr-review-notes-compose-buffer-name)
      (kill-buffer pr-review-notes-compose-buffer-name))
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "are marked in Review notes and have no highlight under the code"
    (pr-review-fixture-with-environment
      (customize-set-variable 'pr-review-show-notes-under-code t)
      (with-current-buffer (pr-review-status-fixture-show worktree)
        (expect (mapcar (lambda (section)
                          (string-trim (buffer-substring-no-properties (oref section start)
                                                                       (oref section content))))
                        (oref (pr-review-status-fixture-section 'pr-review-notes) children))
                :to-equal '("edited.txt:5-6 (outdated)  Note 1."
                            "edited.txt:10  Note 2."))
        (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal nil))
      (pr-review-source-notes-test--visit worktree "edited.txt")
      (expect (mapcar #'car (pr-review-source-notes-test--highlights)) :to-equal '(2))))

  (it "is placed again at point when e is answered yes from a source line"
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "edited.txt" 30)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt choices &rest _)
                (seq-find (lambda (choice) (string-prefix-p "1 " choice))
                          (mapcar #'car choices))))
      (spy-on 'y-or-n-p :and-return-value t)
      (call-interactively #'pr-review-note-edit)
      (expect 'y-or-n-p :to-have-been-called-with "Place note again at point? ")
      (expect (pr-review-source-notes-test--compose-header)
              :to-match "\\`Note on edited\\.txt:30\n.*edited line 30 CHANGED BY PR\n")
      (pr-review-source-notes-test--compose " Again.")
      (let ((note (pr-review-notes-get git-dir 1)))
        (expect (plist-member note :outdated) :not :to-be-truthy)
        (expect (list (plist-get note :origin) (plist-get note :file) (plist-get note :lines)
                      (plist-get note :code) (plist-get note :instruction))
                :to-equal '(source-line "edited.txt" (30 . 30)
                                        "edited line 30 CHANGED BY PR\n" "Note 1. Again."))
        (expect (plist-get note :commit)
                :to-equal (pr-review-fixture-git worktree "rev-parse" "refs/pr-review/1/tip")))))

  (it "stays outdated when e is answered no, or has no place at point"
    (pr-review-fixture-with-environment
      (pr-review-source-notes-test--visit worktree "edited.txt" 30)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt choices &rest _)
                (seq-find (lambda (choice) (string-prefix-p "1 " choice))
                          (mapcar #'car choices))))
      (spy-on 'y-or-n-p :and-return-value nil)
      (call-interactively #'pr-review-note-edit)
      (expect (pr-review-source-notes-test--compose-header)
              :to-match "\\`Note on edited\\.txt:5-6\n")
      (pr-review-source-notes-test--compose " Edited.")
      (expect (pr-review-notes-get git-dir 1)
              :to-equal (pr-review-source-notes-test--note
                         1 "edited.txt" '(5 . 6) :outdated t :commit "0ld"
                         :instruction "Note 1. Edited."))
      ;; From the note's own section in the status buffer: no question.
      (spy-calls-reset 'y-or-n-p)
      (with-current-buffer (pr-review-status-fixture-show worktree)
        (pr-review-status-fixture-goto
         (car (oref (pr-review-status-fixture-section 'pr-review-notes) children)))
        (pr-review-status-fixture-press "e"))
      (expect 'y-or-n-p :not :to-have-been-called)
      (pr-review-source-notes-test--compose " Twice.")
      (expect (plist-get (pr-review-notes-get git-dir 1) :outdated) :to-be t))))

(provide 'pr-review-source-notes-test)
;;; pr-review-source-notes-test.el ends here
