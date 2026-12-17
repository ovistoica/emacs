;;; pr-review-notes-test.el --- Tests of the notes module -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of the notes module: the notes file as a round trip through
;; a temp directory, the range and location of a note for each origin and
;; side, and the compose buffer.

;;; Code:

(require 'buttercup)
(require 'pr-review-notes)

(describe "pr-review-notes-unsent-count"
  :var (git-dir)
  (before-each (setq git-dir (file-name-as-directory (make-temp-file "pr-review-git-dir-" t))))
  (after-each (delete-directory git-dir t))

  (it "is 0 while no notes file exists"
    (expect (pr-review-notes-unsent-count git-dir) :to-equal 0))

  (it "counts the notes that have no :sent mark"
    (with-temp-file (expand-file-name "pr-review-notes.eld" git-dir)
      (prin1 '(:next-id 5
               :notes ((:id 1 :file "a.clj" :sent (:batch 1 :number 1))
                       (:id 2 :file "b.clj")
                       (:id 4 :file "c.clj")))
             (current-buffer)))
    (expect (pr-review-notes-unsent-count git-dir) :to-equal 2)))

(describe "The notes file"
  :var (git-dir)
  (before-each (setq git-dir (file-name-as-directory (make-temp-file "pr-review-git-dir-" t))))
  (after-each (delete-directory git-dir t))

  (it "is empty, with id 1 next, while no file exists"
    (expect (pr-review-notes-read git-dir) :to-equal '(:next-id 1 :notes nil)))

  (it "stores notes in pr-review-notes.eld as (:next-id N :notes (...))"
    (pr-review-notes-add git-dir '(:origin file :file "a.clj" :instruction "Fix ä\n\"this\""))
    (pr-review-notes-add git-dir '(:origin file :file "b.clj" :instruction "Two"))
    (let ((stored (with-temp-buffer
                    (insert-file-contents (expand-file-name "pr-review-notes.eld" git-dir))
                    (read (current-buffer)))))
      (expect stored :to-equal
              '(:next-id 3
                :notes ((:id 1 :origin file :file "a.clj" :instruction "Fix ä\n\"this\"")
                        (:id 2 :origin file :file "b.clj" :instruction "Two"))))
      (expect (pr-review-notes-read git-dir) :to-equal stored)))

  (it "returns the added note with its id"
    (expect (pr-review-notes-add git-dir '(:file "a.clj" :instruction "One"))
            :to-equal '(:id 1 :file "a.clj" :instruction "One")))

  (it "never reuses an id after a delete"
    (pr-review-notes-add git-dir '(:file "a.clj" :instruction "One"))
    (pr-review-notes-add git-dir '(:file "b.clj" :instruction "Two"))
    (pr-review-notes-delete git-dir 2)
    (expect (mapcar (lambda (note) (plist-get note :id))
                    (plist-get (pr-review-notes-read git-dir) :notes))
            :to-equal '(1))
    (expect (plist-get (pr-review-notes-add git-dir '(:file "c.clj" :instruction "Three")) :id)
            :to-equal 3)
    (expect (plist-get (pr-review-notes-read git-dir) :next-id) :to-equal 4))

  (it "replaces a note by its id, in place"
    (pr-review-notes-add git-dir '(:file "a.clj" :instruction "One"))
    (pr-review-notes-add git-dir '(:file "b.clj" :instruction "Two"))
    (pr-review-notes-replace git-dir '(:id 1 :file "a.clj" :instruction "Changed"))
    (expect (plist-get (pr-review-notes-read git-dir) :notes)
            :to-equal '((:id 1 :file "a.clj" :instruction "Changed")
                        (:id 2 :file "b.clj" :instruction "Two")))
    (expect (pr-review-notes-get git-dir 1)
            :to-equal '(:id 1 :file "a.clj" :instruction "Changed")))

  (it "keeps other keys of the file and of the notes"
    (pr-review-notes-write git-dir '(:next-id 4 :notes ((:id 3 :sent (:batch 1 :number 1)))
                                     :later t))
    (pr-review-notes-add git-dir '(:file "a.clj"))
    (expect (pr-review-notes-read git-dir)
            :to-equal '(:next-id 5 :notes ((:id 3 :sent (:batch 1 :number 1))
                                          (:id 4 :file "a.clj"))
                        :later t)))

  (it "lists the unsent notes"
    (pr-review-notes-write git-dir '(:next-id 4 :notes ((:id 1 :sent (:batch 1)) (:id 3))))
    (expect (pr-review-notes-unsent (pr-review-notes-read git-dir)) :to-equal '((:id 3)))))

(defconst pr-review-notes-test-hunk
  '(" line 4" "-line 5" "-line 6" "+line 5 CHANGED" " line 7"
    "+line 7a added" " line 8")
  "Body of a hunk `@@ -4,5 +4,5 @@': lines 4-8 on both sides.")

(defun pr-review-notes-test-stock (&rest fields)
  "Return the section data of a stock hunk of a modified file, with FIELDS over it."
  (let ((data (list :file "src/a.clj" :old-file nil :status 'modified :section 'unstaged
                    :from-start 4 :to-start 4 :body pr-review-notes-test-hunk)))
    (while fields
      (setq data (plist-put data (pop fields) (pop fields))))
    data))

(describe "pr-review-notes-location"
  (it "puts a stock hunk at the hunk's new-side range"
    (expect (pr-review-notes-location 'stock-hunk (pr-review-notes-test-stock))
            :to-equal
            (list :origin 'stock-hunk :side 'new :file "src/a.clj" :old-file nil
                  :status 'modified :lines '(4 . 8)
                  :diff (concat (string-join pr-review-notes-test-hunk "\n") "\n"))))

  (it "puts a stock region at the selected new-side lines"
    (expect (pr-review-notes-location
             'stock-region (pr-review-notes-test-stock :selected '(3 . 5)))
            :to-equal
            '(:origin stock-region :side new :file "src/a.clj" :old-file nil
              :status modified :lines (5 . 7)
              :diff "+line 5 CHANGED\n line 7\n+line 7a added\n")))

  (it "puts a region of only removed lines on the old side, at old line numbers"
    (expect (pr-review-notes-location
             'stock-region (pr-review-notes-test-stock :selected '(1 . 2)))
            :to-equal
            '(:origin stock-region :side old :file "src/a.clj" :old-file nil
              :status modified :lines (5 . 6) :diff "-line 5\n-line 6\n")))

  (it "puts a region of one context line on the new side"
    (expect (plist-get (pr-review-notes-location
                        'stock-region (pr-review-notes-test-stock :selected '(6 . 6)))
                       :lines)
            :to-equal '(8 . 8)))

  (it "puts a hunk of a deleted file on the old side"
    (expect (pr-review-notes-location
             'stock-hunk
             (pr-review-notes-test-stock :file "gone.clj" :status 'deleted
                                         :from-start 1 :to-start 0
                                         :body '("-one" "-two" "-three")))
            :to-equal
            '(:origin stock-hunk :side old :file "gone.clj" :old-file nil
              :status deleted :lines (1 . 3) :diff "-one\n-two\n-three\n")))

  (it "uses the old path for old-side lines of a renamed file"
    (let ((location (pr-review-notes-location
                     'stock-region
                     (pr-review-notes-test-stock :file "new.clj" :old-file "old.clj"
                                                 :status 'renamed :selected '(1 . 1)))))
      (expect (plist-get location :side) :to-be 'old)
      (expect (plist-get location :file) :to-equal "old.clj")
      (expect (plist-get location :old-file) :to-equal "old.clj"))
    (let ((location (pr-review-notes-location
                     'stock-hunk
                     (pr-review-notes-test-stock :file "new.clj" :old-file "old.clj"
                                                 :status 'renamed))))
      (expect (plist-get location :side) :to-be 'new)
      (expect (plist-get location :file) :to-equal "new.clj")
      (expect (plist-get location :old-file) :to-equal "old.clj")))

  (it "skips the no-newline marker when counting lines"
    (expect (plist-get (pr-review-notes-location
                        'stock-hunk
                        (pr-review-notes-test-stock
                         :from-start 1 :to-start 1
                         :body '("-a" "\\ No newline at end of file" "+a" "+b")))
                       :lines)
            :to-equal '(1 . 2)))

  (it "maps old-side lines of \"To review\" from the index to HEAD"
    ;; Reviewed: 3 lines added at HEAD line 1, so index line 5 is HEAD line 2.
    (expect (plist-get (pr-review-notes-location
                        'stock-region
                        (pr-review-notes-test-stock :selected '(1 . 2)
                                                    :staged-hunks '((1 0 2 3))))
                       :lines)
            :to-equal '(2 . 3)))

  (it "maps new-side lines of \"Reviewed\" from the index to the worktree"
    ;; To review: 2 lines removed at index lines 1-2, so index line 5 is worktree line 3.
    (expect (plist-get (pr-review-notes-location
                        'stock-region
                        (pr-review-notes-test-stock :section 'staged :selected '(3 . 3)
                                                    :unstaged-hunks '((1 2 0 0))))
                       :lines)
            :to-equal '(3 . 3)))

  (it "keeps the lines that need no mapping"
    (expect (plist-get (pr-review-notes-location
                        'stock-hunk
                        (pr-review-notes-test-stock :staged-hunks '((1 0 2 3))
                                                    :unstaged-hunks '((1 2 0 0))))
                       :lines)
            :to-equal '(4 . 8))
    (expect (plist-get (pr-review-notes-location
                        'stock-region
                        (pr-review-notes-test-stock :section 'staged :selected '(1 . 2)
                                                    :staged-hunks '((1 0 2 3))))
                       :lines)
            :to-equal '(5 . 6)))

  (it "puts a file heading on the whole file"
    (expect (pr-review-notes-location 'file '(:file "src/a.clj" :old-file nil
                                              :status modified))
            :to-equal '(:origin file :side new :file "src/a.clj" :old-file nil
                        :status modified :lines nil :diff nil)))

  (it "puts the heading of a renamed file on its new path"
    (expect (pr-review-notes-location 'file '(:file "new.clj" :old-file "old.clj"
                                              :status renamed))
            :to-equal '(:origin file :side new :file "new.clj" :old-file "old.clj"
                        :status renamed :lines nil :diff nil)))

  (it "puts the heading of a deleted file on the old side"
    (expect (pr-review-notes-location 'file '(:file "gone.clj" :old-file nil :status deleted))
            :to-equal '(:origin file :side old :file "gone.clj" :old-file nil
                        :status deleted :lines nil :diff nil)))

  (it "gives a General note no place and a Description note its quote, no file"
    (expect (pr-review-notes-location 'general nil) :to-equal '(:origin general))
    (expect (pr-review-notes-location 'description '(:quote "Keep **this**."))
            :to-equal '(:origin description :quote "Keep **this**.")))

  (it "refuses an origin it does not know"
    (expect (pr-review-notes-location 'unknown-origin '(:file "a")) :to-throw)))

(defun pr-review-notes-test-difftastic (&rest fields)
  "Return the data of a difftastic chunk of src/a.clj, with FIELDS replaced.
The chunk shows old lines 4 to 7 and new lines 4 to 8."
  (let ((data (list :file "src/a.clj" :old-file nil :status 'modified :section 'unstaged
                    :old-lines '(4 5 6 7) :new-lines '(4 5 6 7 8))))
    (while fields
      (setq data (plist-put data (pop fields) (pop fields))))
    data))

(describe "pr-review-notes-location of a difftastic chunk or region"
  (it "puts a chunk at its new-side lines, without a diff"
    (expect (pr-review-notes-location 'difftastic-chunk (pr-review-notes-test-difftastic))
            :to-equal
            '(:origin difftastic-chunk :side new :file "src/a.clj" :old-file nil
              :status modified :lines (4 . 8) :diff nil)))

  (it "puts a region at its selected new-side lines"
    (expect (pr-review-notes-location
             'difftastic-region
             (pr-review-notes-test-difftastic :old-lines '(6) :new-lines '(7 6)))
            :to-equal
            '(:origin difftastic-region :side new :file "src/a.clj" :old-file nil
              :status modified :lines (6 . 7) :diff nil)))

  (it "puts a region of only removed lines on the old side, at the old path"
    (expect (pr-review-notes-location
             'difftastic-region
             (pr-review-notes-test-difftastic :file "new.clj" :old-file "old.clj"
                                              :status 'renamed
                                              :old-lines '(5 6) :new-lines nil))
            :to-equal
            '(:origin difftastic-region :side old :file "old.clj" :old-file "old.clj"
              :status renamed :lines (5 . 6) :diff nil)))

  (it "puts a chunk of a deleted file on the old side"
    (expect (pr-review-notes-location
             'difftastic-chunk
             (pr-review-notes-test-difftastic :file "gone.clj" :status 'deleted
                                              :old-lines '(1 2 3) :new-lines nil))
            :to-equal
            '(:origin difftastic-chunk :side old :file "gone.clj" :old-file nil
              :status deleted :lines (1 . 3) :diff nil)))

  (it "maps old-side lines of \"To review\" and new-side lines of \"Reviewed\""
    ;; Reviewed: 3 lines added at HEAD line 1, so index line 5 is HEAD line 2.
    (expect (plist-get (pr-review-notes-location
                        'difftastic-region
                        (pr-review-notes-test-difftastic :old-lines '(5 6) :new-lines nil
                                                         :staged-hunks '((1 0 2 3))))
                       :lines)
            :to-equal '(2 . 3))
    ;; To review: 2 lines removed at index lines 1-2, so index line 5 is worktree line 3.
    (expect (plist-get (pr-review-notes-location
                        'difftastic-region
                        (pr-review-notes-test-difftastic :section 'staged
                                                         :old-lines nil :new-lines '(5)
                                                         :unstaged-hunks '((1 2 0 0))))
                       :lines)
            :to-equal '(3 . 3)))

  (it "refuses a chunk that shows no line"
    (expect (pr-review-notes-location
             'difftastic-chunk (pr-review-notes-test-difftastic :old-lines nil :new-lines nil))
            :to-throw 'user-error)))

(describe "pr-review-notes-parse-hunks"
  (it "reads the ranges of the hunk headers of a -U0 diff"
    (expect (pr-review-notes-parse-hunks
             (concat "diff --git a b\n--- a\n+++ b\n"
                     "@@ -1,0 +2,3 @@\n+x\n+y\n+z\n"
                     "@@ -10 +13 @@ fn\n-a\n+b\n"
                     "@@ -20,2 +22,0 @@\n-c\n-d\n"))
            :to-equal '((1 0 2 3) (10 1 13 1) (20 2 22 0)))))

(describe "pr-review-notes-place"
  (it "names a range, one line, an old-side range and a whole file"
    (expect (pr-review-notes-place '(:file "a.clj" :side new :lines (3 . 7)))
            :to-equal "a.clj:3-7")
    (expect (pr-review-notes-place '(:file "a.clj" :side new :lines (3 . 3)))
            :to-equal "a.clj:3")
    (expect (pr-review-notes-place '(:file "a.clj" :side old :lines (3 . 4)))
            :to-equal "a.clj:old 3-4")
    (expect (pr-review-notes-place '(:file "a.clj" :side new :lines nil))
            :to-equal "a.clj (whole file)"))

  (it "names a General note and a Description note by their kind"
    (expect (pr-review-notes-place '(:origin general)) :to-equal "Pull request")
    (expect (pr-review-notes-place '(:origin description :quote "x"))
            :to-equal "Description")))

(defun pr-review-notes-test-source (&rest fields)
  "Return the data of a note from src/a.clj, a source file, with FIELDS over it."
  (let ((data (list :file "src/a.clj" :old-file nil :status 'modified)))
    (while fields
      (setq data (plist-put data (pop fields) (pop fields))))
    data))

(describe "pr-review-notes-location of a source file"
  (it "puts a note from point at the current line, on the new side"
    (expect (pr-review-notes-location
             'source-line (pr-review-notes-test-source :first-line 7 :last-line 7))
            :to-equal '(:origin source-line :side new :file "src/a.clj" :old-file nil
                        :status modified :lines (7 . 7) :diff nil)))

  (it "puts a note from a region at the region's lines"
    (expect (pr-review-notes-location
             'source-region (pr-review-notes-test-source :first-line 3 :last-line 5))
            :to-equal '(:origin source-region :side new :file "src/a.clj" :old-file nil
                        :status modified :lines (3 . 5) :diff nil)))

  (it "leaves out the line where a region ends at its start"
    (expect (plist-get (pr-review-notes-location
                        'source-region
                        (pr-review-notes-test-source :first-line 3 :last-line 6 :end-bol t))
                       :lines)
            :to-equal '(3 . 5))
    (expect (plist-get (pr-review-notes-location
                        'source-region
                        (pr-review-notes-test-source :first-line 3 :last-line 3 :end-bol t))
                       :lines)
            :to-equal '(3 . 3)))

  (it "keeps the status and the old path of the file in the diff"
    (expect (pr-review-notes-location
             'source-line
             (pr-review-notes-test-source :file "new.clj" :old-file "old.clj"
                                          :status 'renamed :first-line 2 :last-line 2))
            :to-equal '(:origin source-line :side new :file "new.clj" :old-file "old.clj"
                        :status renamed :lines (2 . 2) :diff nil))))

(describe "pr-review-notes-hunk-lines"
  (it "finds the body lines of a hunk that a new-side note points at"
    (expect (pr-review-notes-hunk-lines
             '((:id 1 :side new :file "src/a.clj" :lines (5 . 6)))
             (pr-review-notes-test-stock))
            :to-equal '((1 3 4))))

  (it "finds the body lines of a hunk that an old-side note points at"
    (expect (pr-review-notes-hunk-lines
             '((:id 2 :side old :file "src/a.clj" :lines (5 . 6)))
             (pr-review-notes-test-stock))
            :to-equal '((2 1 2))))

  (it "keeps the part of a note inside the hunk"
    (expect (pr-review-notes-hunk-lines
             '((:id 3 :side new :file "src/a.clj" :lines (1 . 4))
               (:id 4 :side new :file "src/a.clj" :lines (8 . 20)))
             (pr-review-notes-test-stock))
            :to-equal '((3 0 0) (4 6 6))))

  (it "skips notes on other files, other lines, and whole files"
    (expect (pr-review-notes-hunk-lines
             '((:id 1 :side new :file "src/b.clj" :lines (5 . 6))
               (:id 2 :side new :file "src/a.clj" :lines (20 . 30))
               (:id 3 :side new :file "src/a.clj" :lines nil))
             (pr-review-notes-test-stock))
            :to-equal nil))

  (it "maps index lines of \"Reviewed\" to the worktree lines of a note"
    ;; To review: 2 lines removed at index lines 1-2, so index line 5 is worktree line 3.
    (expect (pr-review-notes-hunk-lines
             '((:id 1 :side new :file "src/a.clj" :lines (3 . 3)))
             (pr-review-notes-test-stock :section 'staged :unstaged-hunks '((1 2 0 0))))
            :to-equal '((1 3 3))))

  (it "maps index lines of \"To review\" to the HEAD lines of an old-side note"
    ;; Reviewed: 3 lines added at HEAD line 1, so index line 5 is HEAD line 2.
    (expect (pr-review-notes-hunk-lines
             '((:id 1 :side old :file "src/a.clj" :lines (2 . 2)))
             (pr-review-notes-test-stock :staged-hunks '((1 0 2 3))))
            :to-equal '((1 1 1))))

  (it "matches an old-side note of a renamed file by its old path"
    (expect (pr-review-notes-hunk-lines
             '((:id 1 :side old :file "old.clj" :lines (5 . 5))
               (:id 2 :side new :file "old.clj" :lines (5 . 5)))
             (pr-review-notes-test-stock :file "new.clj" :old-file "old.clj"
                                         :status 'renamed))
            :to-equal '((1 1 1)))))

(defun pr-review-notes-test-press (key)
  "Run the command that KEY runs in the current buffer."
  (call-interactively (key-binding (kbd key))))

(describe "The compose buffer"
  :var (saved buffer)
  (before-each
    (setq saved nil)
    (setq buffer (pr-review-notes-compose "a.clj:3-4" "(defn f []\n  1)\n" nil
                                          (lambda (text) (setq saved text)))))
  (after-each
    (when (buffer-live-p buffer) (kill-buffer buffer)))

  (it "opens in markdown-mode with a header that shows the place and the code"
    (with-current-buffer buffer
      (expect major-mode :to-be 'markdown-mode)
      (expect (buffer-substring-no-properties (point-min) pr-review-notes--compose-start)
              :to-match "Note on a\\.clj:3-4\n.*(defn f \\[\\]\n.* 1)\n")
      (expect (point) :to-equal (marker-position pr-review-notes--compose-start))))

  (it "takes typed text right after the header, after fontification, and refuses edits in it"
    (with-current-buffer buffer
      (font-lock-ensure)
      (goto-char pr-review-notes--compose-start)
      (insert "Rename")
      (goto-char (1- pr-review-notes--compose-start))
      (insert "x")
      (expect (buffer-substring-no-properties (- pr-review-notes--compose-start 2) (point-max))
              :to-equal "x\nRename")
      (goto-char (point-min))
      (expect (insert "y") :to-throw 'text-read-only)
      (goto-char 5)
      (expect (delete-char 1) :to-throw 'text-read-only)))

  (it "saves the trimmed instruction with C-c C-c and closes"
    (with-current-buffer buffer
      (insert "  Rename f to g.\n\nWhy: clearer.  \n")
      (pr-review-notes-test-press "C-c C-c"))
    (expect saved :to-equal "Rename f to g.\n\nWhy: clearer.")
    (expect (buffer-live-p buffer) :not :to-be-truthy))

  (it "refuses an empty instruction"
    (with-current-buffer buffer
      (insert "  \n")
      (expect (pr-review-notes-test-press "C-c C-c") :to-throw 'user-error))
    (expect saved :to-be nil))

  (it "cancels with C-c C-k"
    (with-current-buffer buffer
      (insert "Something")
      (pr-review-notes-test-press "C-c C-k"))
    (expect saved :to-be nil)
    (expect (buffer-live-p buffer) :not :to-be-truthy))

  (it "starts with the instruction of the note that is edited"
    (kill-buffer buffer)
    (setq buffer (pr-review-notes-compose "a.clj (whole file)" nil "Old text" #'ignore))
    (with-current-buffer buffer
      (expect (buffer-substring-no-properties pr-review-notes--compose-start (point-max))
              :to-equal "Old text"))))

(provide 'pr-review-notes-test)
;;; pr-review-notes-test.el ends here
