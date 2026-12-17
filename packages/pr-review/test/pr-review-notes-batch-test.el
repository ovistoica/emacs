;;; pr-review-notes-batch-test.el --- Tests of batch text, sent marks -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of the text of a batch of review notes, and of the sent
;; marks with their batch numbers, as a round trip through a temp git
;; directory.

;;; Code:

(require 'buttercup)
(require 'pr-review-notes)

(defconst pr-review-notes-batch-test-tip "a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e7f8a9b0"
  "Full hash of the reviewed commit of the spec's example.")

(defconst pr-review-notes-batch-test-facts
  (list :id "14593"
        :title "Change report part currencies"
        :link "https://bitbucket.org/ohanainc/kapital/pull-requests/14593"
        :source "CHM-513-change-report-part-currencies"
        :commit pr-review-notes-batch-test-tip
        :merge-base "0f9e8d7c6b5a4f3e2d1c0b9a8f7e6d5c4b3a2f1e")
  "Review facts of the spec's example.")

(defun pr-review-notes-batch-test-note (&rest fields)
  "Return a note on a.clj written on the example's tip, with FIELDS over it."
  (let ((note (list :id 1 :origin 'stock-region :side 'new :file "a.clj" :old-file nil
                    :status 'modified :lines '(1 . 1) :code "(a)\n" :diff nil
                    :instruction "Fix." :commit pr-review-notes-batch-test-tip)))
    (while fields
      (setq note (plist-put note (pop fields) (pop fields))))
    note))

(defun pr-review-notes-batch-test-headings (notes &optional facts)
  "Return the note headings of the batch text of NOTES with FACTS."
  (let ((text (pr-review-notes-batch-text (or facts pr-review-notes-batch-test-facts) notes))
        (start 0) headings)
    (while (string-match "^### .*$" text start)
      (push (match-string 0 text) headings)
      (setq start (match-end 0)))
    (nreverse headings)))

(describe "pr-review-notes-batch-text"
  (it "gives the spec's example for its inputs"
    (expect
     (pr-review-notes-batch-text
      pr-review-notes-batch-test-facts
      (list (list :id 7 :origin 'file :side 'old :file "src/kapital/report/legacy.clj"
                  :old-file nil :status 'deleted :lines nil :code nil :diff nil
                  :instruction "Check that nothing still requires this namespace."
                  :commit pr-review-notes-batch-test-tip)
            (list :id 3 :origin 'stock-hunk :side 'new
                  :file "src/kapital/report/currency.clj" :old-file nil :status 'modified
                  :lines '(42 . 47)
                  :code (concat "(defn part-currency [part report]\n"
                                "  (or (:currency part) (:currency report)))\n")
                  :diff (concat "-(defn part-currency [part]\n"
                                "-  (:currency part))\n"
                                "+(defn part-currency [part report]\n"
                                "+  (or (:currency part) (:currency report)))\n")
                  :instruction "Use the company default, not the report's currency."
                  :commit pr-review-notes-batch-test-tip)))
     :to-equal
     "## Review of PR #14593: Change report part currencies

https://bitbucket.org/ohanainc/kapital/pull-requests/14593
Branch: `CHM-513-change-report-part-currencies`
Reviewed commit: `a1b2c3d4e5f6` (merge-base `0f9e8d7c6b5a`)

Fix each note below in the worktree that has branch `CHM-513-change-report-part-currencies`
checked out. Line numbers are those of the reviewed commit. If the file changed since, find
the code by its text; `git diff a1b2c3d4e5f6 -- <file>` shows what moved. If you disagree
with a note, say why instead of changing the code. Commit the fixes the way this branch
does it, push, and reply with one line per note.

### 1. `src/kapital/report/currency.clj` L42-47

```diff
-(defn part-currency [part]
-  (:currency part))
+(defn part-currency [part report]
+  (or (:currency part) (:currency report)))
```

Use the company default, not the report's currency.

### 2. `src/kapital/report/legacy.clj` (whole file, deleted)

Check that nothing still requires this namespace.
"))

  (it "orders notes by file in git's path order, then by line, whole file first"
    (expect
     (pr-review-notes-batch-test-headings
      (list (pr-review-notes-batch-test-note :id 1 :file "src/b.clj" :lines '(30 . 31))
            (pr-review-notes-batch-test-note :id 2 :file "src/b.clj" :lines '(4 . 4))
            (pr-review-notes-batch-test-note :id 3 :file "src/b.clj" :lines nil :origin 'file)
            (pr-review-notes-batch-test-note :id 4 :file "src/a/z.clj" :lines '(9 . 9))
            (pr-review-notes-batch-test-note :id 5 :file "src/a-b.clj" :lines '(2 . 2))
            (pr-review-notes-batch-test-note :id 6 :file "README.md" :lines '(1 . 1))))
     :to-equal
     '("### 1. `README.md` L1"
       "### 2. `src/a-b.clj` L2"
       "### 3. `src/a/z.clj` L9"
       "### 4. `src/b.clj` (whole file)"
       "### 5. `src/b.clj` L4"
       "### 6. `src/b.clj` L30-31")))

  (it "gives each kind of note its heading suffix"
    (expect
     (pr-review-notes-batch-test-headings
      (list (pr-review-notes-batch-test-note :file "a.clj" :lines '(42 . 47))
            (pr-review-notes-batch-test-note :file "b.clj" :side 'old :lines '(7 . 7))
            (pr-review-notes-batch-test-note :file "c.clj" :lines nil :origin 'file)
            (pr-review-notes-batch-test-note :file "d.clj" :lines nil :origin 'file
                                             :side 'old :status 'deleted)
            (pr-review-notes-batch-test-note :file "e.clj" :lines nil :origin 'file
                                             :status 'renamed :old-file "old/e.clj")
            (pr-review-notes-batch-test-note :file "f.clj" :lines nil :origin 'file
                                             :status 'new)))
     :to-equal
     '("### 1. `a.clj` L42-47"
       "### 2. `b.clj` L7 (old side, removed lines)"
       "### 3. `c.clj` (whole file)"
       "### 4. `d.clj` (whole file, deleted)"
       "### 5. `e.clj` (whole file, renamed from old/e.clj)"
       "### 6. `f.clj` (whole file)")))

  (it "shows the diff lines when the note has them, else the code in its language"
    (let ((text (pr-review-notes-batch-text
                 pr-review-notes-batch-test-facts
                 (list (pr-review-notes-batch-test-note
                        :id 1 :file "a.clj" :code "(a)\n" :diff "-(a)\n+(b)\n"
                        :instruction "Diff.")
                       (pr-review-notes-batch-test-note
                        :id 2 :file "b.py" :origin 'difftastic-chunk :code "x = 1\n"
                        :instruction "Python.")
                       (pr-review-notes-batch-test-note
                        :id 3 :file "d.clj" :origin 'file :lines nil :code nil
                        :instruction "Whole.")
                       (pr-review-notes-batch-test-note
                        :id 4 :file "tools/Makefile" :origin 'source-line :code "all:\n"
                        :instruction "No extension.")))))
      (expect text :to-match
              (regexp-quote "L1\n\n```diff\n-(a)\n+(b)\n```\n\nDiff.\n\n### 2."))
      (expect text :to-match
              (regexp-quote "L1\n\n```python\nx = 1\n```\n\nPython.\n\n### 3."))
      (expect text :to-match
              (regexp-quote "(whole file)\n\nWhole.\n\n### 4."))
      (expect text :to-match
              (concat (regexp-quote "L1\n\n```\nall:\n```\n\nNo extension.\n") "\\'"))))

  (it "fences code that holds a fence with a longer fence"
    (let ((text (pr-review-notes-batch-text
                 pr-review-notes-batch-test-facts
                 (list (pr-review-notes-batch-test-note
                        :file "README.md" :code "Run:\n````sh\nmake\n````\n")))))
      (expect text :to-match
              (regexp-quote "\n`````markdown\nRun:\n````sh\nmake\n````\n`````\n"))))

  (it "keeps the instruction verbatim, Markdown and all"
    (expect (pr-review-notes-batch-text
             pr-review-notes-batch-test-facts
             (list (pr-review-notes-batch-test-note
                    :instruction "Use `foo`:\n\n- one\n- two  \n")))
            :to-match (concat (regexp-quote "```\n\nUse `foo`:\n\n- one\n- two  \n") "\\'")))

  (it "names the commit only on the heading of an outdated note"
    (let* ((old "0123456789abcdef0123456789abcdef01234567")
           (same (pr-review-notes-batch-text
                  pr-review-notes-batch-test-facts
                  (list (pr-review-notes-batch-test-note :id 1 :file "a.clj")
                        (pr-review-notes-batch-test-note :id 2 :file "b.clj"))))
           (mixed (pr-review-notes-batch-text
                   pr-review-notes-batch-test-facts
                   (list (pr-review-notes-batch-test-note :id 1 :file "a.clj" :commit old
                                                          :outdated t)
                         (pr-review-notes-batch-test-note :id 2 :file "b.clj")))))
      (expect same :not :to-match "@")
      (expect (pr-review-notes-batch-test-headings
               (list (pr-review-notes-batch-test-note :id 1 :file "a.clj" :commit old
                                                      :outdated t)
                     (pr-review-notes-batch-test-note :id 2 :file "b.clj")
                     (pr-review-notes-batch-test-note :id 3 :file "c.clj" :commit old)))
              :to-equal '("### 1. `a.clj` L1 @ `0123456789ab`"
                          "### 2. `b.clj` L1"
                          "### 3. `c.clj` L1"))
      (expect mixed :to-match
              (regexp-quote (concat "Reviewed commit: `a1b2c3d4e5f6` (merge-base `0f9e8d7c6b5a`)\n"
                                    "Line numbers belong to the commit that each note names "
                                    "after \"@\".\n\n")))
      (expect mixed :to-match
              (regexp-quote (concat "checked out. Line numbers are those of the commit named on "
                                    "each note. If the file changed\nsince, find the code by its "
                                    "text; `git diff <commit> -- <file>` shows what moved.")))))

  (it "says nothing of \"@\" when no note is outdated, whatever their commits"
    (let ((text (pr-review-notes-batch-text
                 pr-review-notes-batch-test-facts
                 (list (pr-review-notes-batch-test-note
                        :id 1 :file "a.clj" :commit "0123456789abcdef0123456789abcdef01234567")
                       (pr-review-notes-batch-test-note :id 2 :file "b.clj")))))
      (expect text :not :to-match "@")
      (expect text :not :to-match "Line numbers belong")
      (expect text :not :to-match "the commit named on each note")))

  (it "names no worktree path, only repository-relative paths"
    (let ((text (pr-review-notes-batch-text
                 pr-review-notes-batch-test-facts
                 (list (pr-review-notes-batch-test-note :file "src/a.clj")
                       (pr-review-notes-batch-test-note :file "src/b.clj" :lines nil)))))
      (expect text :not :to-match "worktrees")
      (expect text :not :to-match "/home/")
      (expect text :not :to-match "review-14593")
      (expect text :to-match "^### 1\\. `src/a\\.clj` L1$")))

  (it "puts General notes first, then Description notes, then notes on files"
    (let ((text (pr-review-notes-batch-text
                 pr-review-notes-batch-test-facts
                 (list (pr-review-notes-batch-test-note
                        :id 1 :file "a.clj" :code "(a)\n" :instruction "Rename a.")
                       (list :id 2 :origin 'description
                             :quote "We keep the report currency for\n\n**legacy** reports only."
                             :code nil :diff nil
                             :instruction "Use the company default everywhere."
                             :commit pr-review-notes-batch-test-tip)
                       (list :id 3 :origin 'general :code nil :diff nil
                             :instruction "Rename the title to say \"company currency\".\n"
                             :commit pr-review-notes-batch-test-tip)))))
      (expect text :to-match
              (concat
               (regexp-quote "### 1. Pull request

Rename the title to say \"company currency\".

### 2. Description

> We keep the report currency for
>
> **legacy** reports only.

Use the company default everywhere.

### 3. `a.clj` L1

```clojure
(a)
```

Rename a.
")
               "\\'"))))

  (it "keeps General and Description notes in the order they were written"
    (expect
     (pr-review-notes-batch-test-headings
      (list (list :id 5 :origin 'description :quote "b" :instruction "B.")
            (pr-review-notes-batch-test-note :id 1 :file "a.clj")
            (list :id 4 :origin 'general :instruction "Second.")
            (list :id 2 :origin 'description :quote "a" :instruction "A.")
            (list :id 3 :origin 'general :instruction "First.")))
     :to-equal
     '("### 1. Pull request"
       "### 2. Pull request"
       "### 3. Description"
       "### 4. Description"
       "### 5. `a.clj` L1")))

  (it "names no commit on General and Description notes written on an older commit"
    (let* ((old "0123456789abcdef0123456789abcdef01234567")
           (notes (list (list :id 1 :origin 'general :instruction "Title." :commit old)
                        (list :id 2 :origin 'description :quote "x" :instruction "X."
                              :commit old)
                        (pr-review-notes-batch-test-note :id 3 :file "a.clj"))))
      (expect (pr-review-notes-batch-test-headings notes)
              :to-equal '("### 1. Pull request" "### 2. Description" "### 3. `a.clj` L1"))
      (expect (pr-review-notes-batch-text pr-review-notes-batch-test-facts notes)
              :not :to-match "@")))

  (it "tells the agent what a note on the pull request asks, only when the batch has one"
    (let ((sentence (concat "A note headed \"Pull request\" or \"Description\" is about the "
                            "pull request itself, not a file: when it asks for a new title "
                            "or description, give the new text after your line for that "
                            "note.")))
      (expect (replace-regexp-in-string
               "\n" " " (pr-review-notes-batch-text
                         pr-review-notes-batch-test-facts
                         (list (list :id 1 :origin 'general :instruction "Title."))))
              :to-match (regexp-quote sentence))
      (expect (replace-regexp-in-string
               "\n" " " (pr-review-notes-batch-text
                         pr-review-notes-batch-test-facts
                         (list (pr-review-notes-batch-test-note :id 1 :file "a.clj"))))
              :not :to-match "note headed"))))

(describe "pr-review-notes-mark-sent"
  :var (git-dir)
  (before-each
    (setq git-dir (file-name-as-directory (make-temp-file "pr-review-git-dir-" t)))
    (pr-review-git-write-state (expand-file-name "pr-review.eld" git-dir)
                               '(:id "14593" :title "T"))
    (dolist (file '("a.clj" "b.clj" "c.clj"))
      (pr-review-notes-add git-dir (list :file file :instruction "Fix."))))
  (after-each (delete-directory git-dir t))

  (it "marks exactly the notes of the batch, numbered in batch order"
    (let* ((time (encode-time '(0 32 14 16 12 2026 nil nil 3600)))
           (stamp (format-time-string "%FT%T%:z" time)))
      (expect (pr-review-notes-mark-sent git-dir '(3 1) 'copied "copied" time)
              :to-equal 1)
      (expect (mapcar (lambda (note) (plist-get note :sent))
                      (plist-get (pr-review-notes-read git-dir) :notes))
              :to-equal
              `((:batch 1 :number 2 :time ,stamp :target copied :target-title "copied")
                nil
                (:batch 1 :number 1 :time ,stamp :target copied :target-title "copied")))))

  (it "names a target chat by its id and title"
    (pr-review-notes-mark-sent git-dir '(2) "chat-7" "CHM-513 currencies")
    (let ((sent (plist-get (pr-review-notes-get git-dir 2) :sent)))
      (expect (plist-get sent :target) :to-equal "chat-7")
      (expect (plist-get sent :target-title) :to-equal "CHM-513 currencies")
      (expect (plist-get sent :time)
              :to-match "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]T[0-9:]\\{8\\}[-+][0-9:]+\\'")))

  (it "takes the batch number from pr-review.eld and never reuses one"
    (expect (pr-review-notes-mark-sent git-dir '(1) 'copied "copied") :to-equal 1)
    (pr-review-notes-delete git-dir 1)
    (expect (pr-review-notes-mark-sent git-dir '(2) 'copied "copied") :to-equal 2)
    (pr-review-notes-delete git-dir 2)
    (pr-review-notes-add git-dir '(:file "d.clj" :instruction "New."))
    (expect (pr-review-notes-mark-sent git-dir '(4) 'copied "copied") :to-equal 3)
    (expect (plist-get (pr-review-notes-get git-dir 4) :sent) :to-be-truthy)
    (expect (pr-review-git-read-state (expand-file-name "pr-review.eld" git-dir))
            :to-equal '(:id "14593" :title "T" :batch-counter 3)))

  (it "skips a note deleted since the batch was made, keeping the others' numbers"
    (pr-review-notes-delete git-dir 2)
    (pr-review-notes-mark-sent git-dir '(1 2 3) 'copied "copied")
    (expect (mapcar (lambda (note) (plist-get (plist-get note :sent) :number))
                    (plist-get (pr-review-notes-read git-dir) :notes))
            :to-equal '(1 3)))

  (it "leaves sent notes out of the unsent notes, so out of the next batch"
    (pr-review-notes-mark-sent git-dir '(1 3) 'copied "copied")
    (expect (mapcar (lambda (note) (plist-get note :id))
                    (pr-review-notes-unsent (pr-review-notes-read git-dir)))
            :to-equal '(2))
    (expect (pr-review-notes-unsent-count git-dir) :to-equal 1)))

(provide 'pr-review-notes-batch-test)
;;; pr-review-notes-batch-test.el ends here
