;;; pr-review-notes.el --- Review notes of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; Storing review notes, the note compose buffer, the batch text, sent marks
;; and reopen.  This module calls no internals of other packages.
;;
;; The notes of a review are in `pr-review-notes.eld' in the git directory
;; of its review worktree, a plist (:next-id N :notes (NOTE ...)).  Nothing
;; is cached: every command reads the file.  A note is a plist with
;; :id :origin :side :file :old-file :status :lines :code :diff
;; :instruction :commit :created, and :sent once its batch went out.
;;
;; `pr-review-notes-location' computes where a note points from the data
;; of the section it starts on.  It is a generic function on the origin;
;; each origin is a method.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'pr-review-git)

(declare-function markdown-mode "markdown-mode" ())

;;;; The notes file

(defconst pr-review-notes-file-name "pr-review-notes.eld"
  "Name of the notes file in the git directory of a review worktree.")

(defun pr-review-notes-file (git-dir)
  "Return the notes file of the review whose git directory is GIT-DIR."
  (expand-file-name pr-review-notes-file-name git-dir))

(defun pr-review-notes-read (git-dir)
  "Return the notes of the review whose git directory is GIT-DIR.
The value is the plist (:next-id N :notes (NOTE ...)) of the notes file,
with any other keys it holds, or (:next-id 1 :notes nil) when the file
does not exist."
  (let ((file (pr-review-notes-file git-dir)))
    (if (file-exists-p file)
        (pr-review-git-read-state file)
      (list :next-id 1 :notes nil))))

(defun pr-review-notes-write (git-dir notes)
  "Write NOTES, a plist as `pr-review-notes-read' returns, for GIT-DIR."
  (pr-review-git-write-state (pr-review-notes-file git-dir) notes))

(defun pr-review-notes-update (git-dir function)
  "Replace the notes of GIT-DIR by what FUNCTION returns for them.
FUNCTION gets the plist of `pr-review-notes-read' and returns the new
plist.  Return the new plist."
  (let ((notes (funcall function (pr-review-notes-read git-dir))))
    (pr-review-notes-write git-dir notes)
    notes))

(defun pr-review-notes--put (notes key value)
  "Return a copy of the plist NOTES with KEY set to VALUE."
  (plist-put (copy-sequence notes) key value))

(defun pr-review-notes-add (git-dir note)
  "Store NOTE, a note plist without :id, in the notes of GIT-DIR.
The note gets the id :next-id, which then counts up, so that an id is
never used twice.  Return the stored note."
  (let (stored)
    (pr-review-notes-update
     git-dir
     (lambda (notes)
       (let ((id (plist-get notes :next-id)))
         (setq stored (cons :id (cons id note)))
         (pr-review-notes--put
          (pr-review-notes--put notes :next-id (1+ id))
          :notes (append (plist-get notes :notes) (list stored))))))
    stored))

(defun pr-review-notes-get (git-dir id)
  "Return the note with ID among the notes of GIT-DIR, or nil."
  (seq-find (lambda (note) (eql (plist-get note :id) id))
            (plist-get (pr-review-notes-read git-dir) :notes)))

(defun pr-review-notes-replace (git-dir note)
  "Put NOTE in place of the stored note of GIT-DIR that has its id."
  (pr-review-notes-update
   git-dir
   (lambda (notes)
     (pr-review-notes--put
      notes :notes (mapcar (lambda (old)
                             (if (eql (plist-get old :id) (plist-get note :id)) note old))
                           (plist-get notes :notes))))))

(defun pr-review-notes-delete (git-dir id)
  "Delete the note with ID from the notes of GIT-DIR.  Its id stays used."
  (pr-review-notes-update
   git-dir
   (lambda (notes)
     (pr-review-notes--put
      notes :notes (seq-remove (lambda (note) (eql (plist-get note :id) id))
                               (plist-get notes :notes))))))

(defun pr-review-notes-unsent (notes)
  "Return the unsent notes of NOTES, the plist of `pr-review-notes-read'.
A note is unsent while it has no :sent mark."
  (seq-remove (lambda (note) (plist-get note :sent)) (plist-get notes :notes)))

(defun pr-review-notes-unsent-count (git-dir)
  "Return the number of unsent notes in the review whose git directory is GIT-DIR.
Return 0 when the notes file does not exist."
  (length (pr-review-notes-unsent (pr-review-notes-read git-dir))))

;;;; Where a note points

(defun pr-review-notes-parse-hunks (diff)
  "Return the ranges of the hunks of DIFF, the output of `git diff -U0'.
Each is (OLD-START OLD-COUNT NEW-START NEW-COUNT)."
  (let ((start 0) hunks)
    (while (string-match
            "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
            diff start)
      (push (list (string-to-number (match-string 1 diff))
                  (if (match-beginning 2) (string-to-number (match-string 2 diff)) 1)
                  (string-to-number (match-string 3 diff))
                  (if (match-beginning 4) (string-to-number (match-string 4 diff)) 1))
            hunks)
      (setq start (match-end 0)))
    (nreverse hunks)))

(defun pr-review-notes--map-line (hunks line &optional reverse)
  "Return the line on the new side of HUNKS that LINE on their old side is.
HUNKS are ranges as `pr-review-notes-parse-hunks' returns.  With
REVERSE, map from the new side to the old side.  A line inside a
changed range maps to the start of its replacement."
  (let ((delta 0) result)
    (dolist (hunk hunks)
      (pcase-let ((`(,start ,count ,to-start ,to-count)
                   (if reverse (append (last hunk 2) (butlast hunk 2)) hunk)))
        (unless result
          (cond ((zerop count)
                 (when (> line start) (cl-incf delta to-count)))
                ((>= line (+ start count))
                 (cl-incf delta (- to-count count)))
                ((>= line start)
                 (setq result (max 1 to-start)))))))
    (or result (+ line delta))))

(defun pr-review-notes--map-range (range hunks reverse)
  "Return RANGE, (FIRST . LAST), mapped through HUNKS.
See `pr-review-notes--map-line'.  REVERSE maps from the new side to the
old side."
  (cons (pr-review-notes--map-line hunks (car range) reverse)
        (pr-review-notes--map-line hunks (cdr range) reverse)))

(cl-defgeneric pr-review-notes-location (origin data)
  "Return where a note of ORIGIN points, computed from section DATA.
The value is a plist (:origin :side :file :old-file :status :lines
:diff), the place part of a note.  :side is `new' or `old', :file the
repository-relative path on that side, :old-file the old path of a
renamed file, :lines (FIRST . LAST) or nil for a whole file, and :diff
the selected diff lines (stock origins only).

DATA always has :file (the new path), :old-file (the old path of a
renamed file, else nil) and :status (`modified', `new', `deleted' or
`renamed').  The other keys depend on ORIGIN.  To add an origin, add a
method with an (eql ORIGIN) specializer.  This function is pure.")

(cl-defmethod pr-review-notes-location ((_origin (eql file)) data)
  "Return the place of a note on the whole file of DATA.
A deleted file gives the old side."
  (list :origin 'file
        :side (if (eq (plist-get data :status) 'deleted) 'old 'new)
        :file (plist-get data :file)
        :old-file (plist-get data :old-file)
        :status (plist-get data :status)
        :lines nil
        :diff nil))

(defun pr-review-notes--stock-location (origin data)
  "Return the place of a note of ORIGIN on the stock hunk of DATA.
DATA has, besides the common keys of `pr-review-notes-location':

- :section, `unstaged' (\"To review\") or `staged' (\"Reviewed\");
- :from-start and :to-start, the first old and new line of the hunk;
- :body, the diff lines of the hunk, each without its newline;
- :selected, (FIRST . LAST), 0-based indexes in :body of the selected
  lines, or nil for every line;
- :staged-hunks, the ranges of `git diff --cached -U0' of the file
  (HEAD to index), and :unstaged-hunks, those of `git diff -U0' (index
  to worktree), as `pr-review-notes-parse-hunks' returns.

The lines are those of the new side, unless only removed lines are
selected or the file is deleted.  New-side lines are numbered as in the
worktree, old-side lines as in `HEAD', the merge-base: the hunk's own
numbers count index lines where its section diffs against the index,
so they are mapped through the other section's hunks."
  (let* ((body (plist-get data :body))
         (selected (or (plist-get data :selected) (cons 0 (1- (length body)))))
         (old (plist-get data :from-start))
         (new (plist-get data :to-start))
         old-lines new-lines diff (index 0))
    (dolist (line body)
      (let ((mark (and (> (length line) 0) (aref line 0)))
            (in (<= (car selected) index (cdr selected))))
        (when in (push line diff))
        (when (memq mark '(?\s ?-))
          (when in (push old old-lines))
          (cl-incf old))
        (when (memq mark '(?\s ?+))
          (when in (push new new-lines))
          (cl-incf new)))
      (cl-incf index))
    (let* ((old-side (or (eq (plist-get data :status) 'deleted)
                         (and old-lines
                              (not (seq-some (lambda (line) (memq (aref line 0) '(?\s ?+)))
                                             (seq-filter (lambda (line) (> (length line) 0))
                                                         diff))))))
           (lines (if old-side old-lines new-lines))
           (range (and lines (cons (apply #'min lines) (apply #'max lines))))
           (staged (eq (plist-get data :section) 'staged)))
      (unless range
        (user-error "No line of the file is selected"))
      (list :origin origin
            :side (if old-side 'old 'new)
            :file (if old-side
                      (or (plist-get data :old-file) (plist-get data :file))
                    (plist-get data :file))
            :old-file (plist-get data :old-file)
            :status (plist-get data :status)
            :lines (cond ((and old-side (not staged))
                          (pr-review-notes--map-range
                           range (plist-get data :staged-hunks) t))
                         ((and (not old-side) staged)
                          (pr-review-notes--map-range
                           range (plist-get data :unstaged-hunks) nil))
                         (t range))
            :diff (concat (string-join (nreverse diff) "\n") "\n")))))

(cl-defmethod pr-review-notes-location ((_origin (eql stock-hunk)) data)
  "Return the place of a note on every line of the stock hunk of DATA.
See `pr-review-notes--stock-location'."
  (pr-review-notes--stock-location 'stock-hunk (plist-put (copy-sequence data) :selected nil)))

(cl-defmethod pr-review-notes-location ((_origin (eql stock-region)) data)
  "Return the place of a note on the selected lines of the stock hunk of DATA.
See `pr-review-notes--stock-location'."
  (pr-review-notes--stock-location 'stock-region data))

(defun pr-review-notes--difftastic-location (origin data)
  "Return the place of a note of ORIGIN on the difftastic chunk of DATA.
DATA has, besides the common keys of `pr-review-notes-location':

- :section, `unstaged' (\"To review\") or `staged' (\"Reviewed\");
- :old-lines and :new-lines, the old-side and new-side line numbers of
  the rows of the chunk, or of the rows in the region, as difftastic
  shows them in its gutters;
- :staged-hunks and :unstaged-hunks, as for a stock hunk (see
  `pr-review-notes--stock-location').

The lines are those of the new side, unless the rows have no new-side
line (only removed lines) or the file is deleted.  They are mapped to
the worktree (new side) or `HEAD' (old side) as for a stock hunk."
  (let* ((old-lines (plist-get data :old-lines))
         (new-lines (plist-get data :new-lines))
         (old-side (or (eq (plist-get data :status) 'deleted) (null new-lines)))
         (lines (if old-side old-lines new-lines))
         (range (and lines (cons (apply #'min lines) (apply #'max lines))))
         (staged (eq (plist-get data :section) 'staged)))
    (unless range
      (user-error "No line of the file is selected"))
    (list :origin origin
          :side (if old-side 'old 'new)
          :file (if old-side
                    (or (plist-get data :old-file) (plist-get data :file))
                  (plist-get data :file))
          :old-file (plist-get data :old-file)
          :status (plist-get data :status)
          :lines (cond ((and old-side (not staged))
                        (pr-review-notes--map-range
                         range (plist-get data :staged-hunks) t))
                       ((and (not old-side) staged)
                        (pr-review-notes--map-range
                         range (plist-get data :unstaged-hunks) nil))
                       (t range))
          :diff nil)))

(cl-defmethod pr-review-notes-location ((_origin (eql difftastic-chunk)) data)
  "Return the place of a note on the rows of the difftastic chunk of DATA.
See `pr-review-notes--difftastic-location'."
  (pr-review-notes--difftastic-location 'difftastic-chunk data))

(cl-defmethod pr-review-notes-location ((_origin (eql difftastic-region)) data)
  "Return the place of a note on the selected rows of the difftastic chunk of DATA.
See `pr-review-notes--difftastic-location'."
  (pr-review-notes--difftastic-location 'difftastic-region data))

(defun pr-review-notes-place (note)
  "Return a short label of the place NOTE points at, as `a.clj:3-7'."
  (let ((lines (plist-get note :lines)))
    (if (not lines)
        (format "%s (whole file)" (plist-get note :file))
      (format "%s:%s%s"
              (plist-get note :file)
              (if (eq (plist-get note :side) 'old) "old " "")
              (if (= (car lines) (cdr lines))
                  (car lines)
                (format "%d-%d" (car lines) (cdr lines)))))))

;;;; The code of a note

(defun pr-review-notes--lines-of (text range)
  "Return the lines RANGE, (FIRST . LAST), of TEXT, each ending in a newline."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (forward-line (1- (car range)))
    (let ((start (point)))
      (forward-line (1+ (- (cdr range) (car range))))
      (let ((code (buffer-substring-no-properties start (point))))
        (if (string-suffix-p "\n" code) code (concat code "\n"))))))

(defun pr-review-notes-code (worktree location)
  "Return the code that LOCATION points at in the review worktree WORKTREE.
LOCATION is a plist as `pr-review-notes-location' returns.  New-side
lines come from the file in WORKTREE, old-side lines from `HEAD', the
merge-base.  Return nil for a whole-file note."
  (when-let* ((range (plist-get location :lines)))
    (let ((file (plist-get location :file)))
      (pr-review-notes--lines-of
       (if (eq (plist-get location :side) 'old)
           (let ((result (pr-review-git-run worktree "show" (concat "HEAD:" file))))
             (unless (eql 0 (plist-get result :exit))
               (user-error "Cannot read %s from HEAD: %s" file
                           (string-trim (plist-get result :err))))
             (plist-get result :out))
         (with-temp-buffer
           (let ((coding-system-for-read 'utf-8-unix))
             (insert-file-contents (expand-file-name file worktree)))
           (buffer-string)))
       range))))

;;;; The compose buffer

(defconst pr-review-notes-compose-buffer-name "*pr-review note*"
  "Name of the buffer in which the instruction of a note is typed.")

(defvar-local pr-review-notes--compose-start nil
  "Marker at the start of the instruction in the compose buffer.")

(defvar-local pr-review-notes--compose-on-save nil
  "Function called with the instruction when the compose buffer is saved.")

(defvar-keymap pr-review-notes-compose-mode-map
  :doc "Keys of the compose buffer of a review note."
  "C-c C-c" #'pr-review-notes-compose-save
  "C-c C-k" #'pr-review-notes-compose-cancel)

(define-minor-mode pr-review-notes-compose-mode
  "Compose buffer of a review note.
Type the instruction for the agent below the header.

\\{pr-review-notes-compose-mode-map}"
  :lighter " Note")

(defun pr-review-notes--compose-header (place code)
  "Return the read-only header of a compose buffer for PLACE and CODE."
  (concat
   (propertize (format "Note on %s\n" place) 'font-lock-face 'bold 'face 'bold)
   (when code
     (propertize (mapconcat (lambda (line) (concat "  │ " line))
                            (split-string (string-trim-right code "\n+") "\n")
                            "\n")
                 'font-lock-face 'shadow 'face 'shadow))
   (when code "\n")
   (propertize "\nInstruction for the agent:" 'font-lock-face 'shadow 'face 'shadow)))

(defun pr-review-notes-compose (place code instruction on-save)
  "Open the compose buffer of a note on PLACE that shows CODE.
INSTRUCTION is the text to start with, or nil.  When the buffer is
saved with \\<pr-review-notes-compose-mode-map>\\[pr-review-notes-compose-save], \
ON-SAVE is called with the instruction, trimmed.
The buffer opens at the bottom of the frame, in `markdown-mode', or in
`text-mode' without it.  Return the buffer."
  (let ((buffer (get-buffer-create pr-review-notes-compose-buffer-name))
        (directory default-directory))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (if (require 'markdown-mode nil t)
          (markdown-mode)
        (text-mode))
      (pr-review-notes-compose-mode 1)
      (setq default-directory directory)
      ;; `markdown-mode' lets font-lock manage `rear-nonsticky', so the first
      ;; fontification would remove it from the header, and text typed right
      ;; after the header would inherit `read-only'.  Keep the property
      ;; here, and put a writable newline after the header as well.
      (font-lock-set-defaults)
      (setq-local font-lock-extra-managed-props
                  (remq 'rear-nonsticky font-lock-extra-managed-props))
      (let ((inhibit-read-only t))
        (insert (propertize (pr-review-notes--compose-header place code)
                            'read-only t 'front-sticky '(read-only)
                            'rear-nonsticky '(read-only)))
        (insert "\n"))
      (setq pr-review-notes--compose-start (point-marker))
      (insert (or instruction ""))
      (set-buffer-modified-p nil)
      (setq pr-review-notes--compose-on-save on-save)
      (setq header-line-format
            (substitute-command-keys
             (concat "Review note · \\<pr-review-notes-compose-mode-map>"
                     "\\[pr-review-notes-compose-save] save · "
                     "\\[pr-review-notes-compose-cancel] cancel"))))
    (pop-to-buffer buffer '((display-buffer-at-bottom) (window-height . 0.3)))
    buffer))

(defun pr-review-notes-compose-save ()
  "Save the note of this compose buffer and close the buffer."
  (interactive)
  (let ((instruction (string-trim (buffer-substring-no-properties
                                   pr-review-notes--compose-start (point-max))))
        (on-save pr-review-notes--compose-on-save))
    (when (string-empty-p instruction)
      (user-error "The instruction is empty"))
    (quit-window t)
    (funcall on-save instruction)))

(defun pr-review-notes-compose-cancel ()
  "Close this compose buffer without saving the note."
  (interactive)
  (quit-window t)
  (message "Note not saved"))

(provide 'pr-review-notes)
;;; pr-review-notes.el ends here
