;;; pr-review-notes.el --- Review notes of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; Storing review notes, the note compose buffer, the batch text, sent marks
;; and reopen.  This module calls no internals of other packages.
;;
;; For now it only counts the unsent notes of a review; writing notes comes
;; with later tickets.

;;; Code:

(require 'seq)

(defconst pr-review-notes-file-name "pr-review-notes.eld"
  "Name of the notes file in the git directory of a review worktree.")

(defun pr-review-notes-unsent-count (git-dir)
  "Return the number of unsent notes in the review whose git directory is GIT-DIR.
The notes are in `pr-review-notes.eld' there, a plist whose :notes is a
list of note plists; a note is unsent while it has no :sent mark.
Return 0 when the file does not exist."
  (let ((file (expand-file-name pr-review-notes-file-name git-dir)))
    (if (not (file-exists-p file))
        0
      (let ((notes (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8-unix))
                       (insert-file-contents file))
                     (plist-get (read (current-buffer)) :notes))))
        (seq-count (lambda (note) (not (plist-get note :sent))) notes)))))

(provide 'pr-review-notes)
;;; pr-review-notes.el ends here
