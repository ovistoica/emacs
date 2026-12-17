;;; pr-review-outdated-notes-test.el --- Tests of outdated notes -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of the outdated test of a review note against the `-U0'
;; diff of its file, of reading notes without `:outdated', and of the
;; `@ <hash>' of an outdated note in the text of a batch.

;;; Code:

(require 'buttercup)
(require 'pr-review-notes)

(defconst pr-review-outdated-notes-test--modified
  "diff --git a/a.txt b/a.txt
index 1111111..2222222 100644
--- a/a.txt
+++ b/a.txt
"
  "The header of the `-U0' diff of a modified file a.txt.")

(defun pr-review-outdated-notes-test--diff (&rest hunks)
  "Return the `-U0' diff of a.txt with the hunk headers HUNKS."
  (concat pr-review-outdated-notes-test--modified
          (mapconcat (lambda (hunk) (concat hunk "\n-old\n+new\n")) hunks "")))

(describe "pr-review-notes-outdated-p"
  (it "is outdated when a changed range overlaps the note's lines"
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -21 +21 @@") t)
            :to-be-truthy)
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -18,3 +18,1 @@") t)
            :to-be-truthy)
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -22,4 +22,0 @@") t)
            :to-be-truthy))

  (it "is outdated when lines are added between the note's lines"
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -20,0 +21,2 @@") t)
            :to-be-truthy))

  (it "is not outdated by a change before the note's lines"
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -10,0 +11,3 @@"
                                                            "@@ -19 +22 @@")
             t)
            :not :to-be-truthy)
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -19,0 +20,3 @@") t)
            :not :to-be-truthy))

  (it "is not outdated by a change after the note's lines"
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -23 +23 @@") t)
            :not :to-be-truthy)
    (expect (pr-review-notes-outdated-p
             '(20 . 22) (pr-review-outdated-notes-test--diff "@@ -22,0 +23,5 @@") t)
            :not :to-be-truthy))

  (it "is outdated when the file was deleted, also for a note on the whole file"
    (let ((diff "diff --git a/a.txt b/a.txt
deleted file mode 100644
index 1111111..0000000
--- a/a.txt
+++ /dev/null
@@ -1,60 +0,0 @@
-line
"))
      (expect (pr-review-notes-outdated-p '(20 . 22) diff t) :to-be-truthy)
      (expect (pr-review-notes-outdated-p nil diff t) :to-be-truthy)))

  (it "is outdated when the pull request no longer changes the file"
    (expect (pr-review-notes-outdated-p '(20 . 22) "" nil) :to-be-truthy)
    (expect (pr-review-notes-outdated-p nil "" nil) :to-be-truthy))

  (it "is not outdated by a rename without changes"
    (let ((diff "diff --git a/a.txt b/b.txt
similarity index 100%
rename from a.txt
rename to b.txt
"))
      (expect (pr-review-notes-outdated-p '(20 . 22) diff t) :not :to-be-truthy)
      (expect (pr-review-notes-outdated-p nil diff t) :not :to-be-truthy)))

  (it "is not outdated when nothing changed, on lines or on the whole file"
    (expect (pr-review-notes-outdated-p '(20 . 22) "" t) :not :to-be-truthy)
    (expect (pr-review-notes-outdated-p
             nil (pr-review-outdated-notes-test--diff "@@ -21 +21 @@") t)
            :not :to-be-truthy)))

(describe "A notes file without :outdated"
  (it "reads its notes as not outdated, shown under the code"
    (let ((git-dir (file-name-as-directory (make-temp-file "pr-review-git-dir-" t))))
      (unwind-protect
          (progn
            (pr-review-notes-write
             git-dir (list :next-id 2 :notes (list (list :id 1 :origin 'source-line
                                                         :side 'new :file "a.txt"
                                                         :lines '(1 . 1)
                                                         :instruction "Fix."))))
            (expect (mapcar (lambda (note) (plist-get note :id))
                            (pr-review-notes-under-code (pr-review-notes-read git-dir)))
                    :to-equal '(1)))
        (delete-directory git-dir t)))))

(provide 'pr-review-outdated-notes-test)
;;; pr-review-outdated-notes-test.el ends here
