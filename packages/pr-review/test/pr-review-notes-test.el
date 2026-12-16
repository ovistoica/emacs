;;; pr-review-notes-test.el --- Tests of the notes module -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of reading `pr-review-notes.eld'.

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

(provide 'pr-review-notes-test)
;;; pr-review-notes-test.el ends here
