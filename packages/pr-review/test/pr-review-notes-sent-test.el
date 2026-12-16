;;; pr-review-notes-sent-test.el --- Tests of sent notes and reopen -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of grouping sent notes into batches, and of reopening a
;; sent note, as a round trip through a temp git directory.

;;; Code:

(require 'buttercup)
(require 'pr-review-notes)

(defun pr-review-notes-sent-test-note (id &optional batch number target-title)
  "Return note ID, sent as NUMBER of BATCH to TARGET-TITLE when BATCH is non-nil."
  (append (list :id id :file "a.clj" :instruction "Fix." :commit "c1")
          (when batch
            (list :sent (list :batch batch :number number
                              :time (format "2026-12-16T14:3%d:00+01:00" batch)
                              :target 'copied :target-title target-title)))))

(describe "pr-review-notes-sent-batches"
  (it "groups the sent notes by batch, newest batch first, notes in batch order"
    (let ((notes (list :next-id 7
                       :notes (list (pr-review-notes-sent-test-note 1 1 2 "copied")
                                    (pr-review-notes-sent-test-note 2)
                                    (pr-review-notes-sent-test-note 3 2 1 "CHM-513 chat")
                                    (pr-review-notes-sent-test-note 4 1 1 "copied")
                                    (pr-review-notes-sent-test-note 5 1 3 "copied")
                                    (pr-review-notes-sent-test-note 6)))))
      (expect (mapcar (lambda (batch)
                        (list (plist-get batch :batch) (plist-get batch :time)
                              (plist-get batch :target-title)
                              (mapcar (lambda (note) (plist-get note :id))
                                      (plist-get batch :notes))))
                      (pr-review-notes-sent-batches notes))
              :to-equal '((2 "2026-12-16T14:32:00+01:00" "CHM-513 chat" (3))
                          (1 "2026-12-16T14:31:00+01:00" "copied" (4 1 5))))))

  (it "is empty while no note was sent"
    (expect (pr-review-notes-sent-batches
             (list :next-id 3 :notes (list (pr-review-notes-sent-test-note 1)
                                           (pr-review-notes-sent-test-note 2))))
            :to-equal nil)))

(describe "pr-review-notes-reopen"
  :var (git-dir)
  (before-each
    (setq git-dir (file-name-as-directory (make-temp-file "pr-review-git-dir-" t)))
    (pr-review-notes-write git-dir
                           (list :next-id 3
                                 :notes (list (pr-review-notes-sent-test-note 1 1 1 "copied")
                                              (pr-review-notes-sent-test-note 2 1 2 "copied")))))
  (after-each (delete-directory git-dir t))

  (it "drops the :sent mark and keeps the :commit, so the note is unsent again"
    (pr-review-notes-reopen git-dir 2)
    (expect (pr-review-notes-get git-dir 2)
            :to-equal '(:id 2 :file "a.clj" :instruction "Fix." :commit "c1"))
    (expect (mapcar (lambda (note) (plist-get note :id))
                    (pr-review-notes-unsent (pr-review-notes-read git-dir)))
            :to-equal '(2))
    (expect (plist-get (pr-review-notes-get git-dir 1) :sent) :to-be-truthy)))

(provide 'pr-review-notes-sent-test)
;;; pr-review-notes-sent-test.el ends here
