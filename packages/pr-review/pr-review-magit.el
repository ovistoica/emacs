;;; pr-review-magit.el --- Magit side of pr-review -*- lexical-binding: t; -*-

;;; Commentary:

;; The review status sections, the `s' wrapper, the `C-j' change for deleted
;; files, the difftastic glue, the line mapping to the implementing worktree,
;; the ECA chat listing, and the list of internals with its check.
;;
;; Every internal of Magit, `magit-difftastic' and ECA is called from this
;; file only, and each one is in `pr-review-magit-internals'.
;;
;; A worktree whose git directory holds `pr-review.eld' is a review
;; worktree.  Its Magit status buffer, however it is opened, turns on
;; `pr-review-status-mode', which gives the buffer the section inserters of
;; `pr-review-magit-status-sections' and the review keys.

;;; Code:

(require 'magit)
(require 'pr-review-git)
(require 'pr-review-notes)

(declare-function pr-review-menu "pr-review" ())
(declare-function pr-review-note-new "pr-review" ())
(declare-function pr-review-note-edit "pr-review" ())
(declare-function pr-review-note-delete "pr-review" ())
(declare-function pr-review-note-visit "pr-review" ())

;;;; Internals

(defconst pr-review-magit-internals
  '((magit magit--git-wash (2 . many)))
  "Internals of other packages that pr-review calls, with what they must be.
Each entry is (OWNER SYMBOL EXPECTED).  OWNER is `magit',
`magit-difftastic' or `eca'.  EXPECTED is the `func-arity' that the
function SYMBOL must have, or `variable' when SYMBOL must be bound as a
variable.  Add an entry before calling a new internal.")

(defun pr-review-magit-internal-ok-p (entry)
  "Return non-nil when the internal of ENTRY exists as expected.
ENTRY is an element of `pr-review-magit-internals'."
  (pcase-let ((`(,_owner ,symbol ,expected) entry))
    (if (eq expected 'variable)
        (boundp symbol)
      (and (fboundp symbol)
           (equal (func-arity symbol) expected)))))

(defun pr-review-magit-failed-internals (owner)
  "Return the entries of `pr-review-magit-internals' of OWNER that fail.
See `pr-review-magit-internal-ok-p'."
  (seq-remove #'pr-review-magit-internal-ok-p
              (seq-filter (lambda (entry) (eq (car entry) owner))
                          pr-review-magit-internals)))

(defun pr-review-magit-check-internals ()
  "Signal a `user-error' that names each Magit internal that is missing or changed."
  (when-let* ((failed (pr-review-magit-failed-internals 'magit)))
    (user-error "Magit internals that pr-review needs are missing or changed: %s"
                (mapconcat (lambda (entry) (symbol-name (nth 1 entry))) failed ", "))))

;;;; Review worktrees

(defun pr-review-magit-review-worktree-p (&optional directory)
  "Return non-nil when DIRECTORY is in a review worktree.
DIRECTORY defaults to `default-directory'.  A review worktree is a
worktree whose git directory holds `pr-review.eld'."
  (let ((default-directory (or directory default-directory)))
    (when-let* ((gitdir (magit-gitdir)))
      (file-exists-p (expand-file-name pr-review-git-state-file-name gitdir)))))

;;;; Diff sections

(defun pr-review-magit--insert-diff (&rest args)
  "Insert `git diff -M ARGS', washed with Magit's diff washer.
Unlike `magit--insert-diff' this leaves out `--ita-visible-in-index', so
a new file shows once and a renamed file shows as a rename."
  (let ((magit-git-global-arguments
         (remove "--literal-pathspecs" magit-git-global-arguments)))
    (magit--git-wash #'magit-diff-wash-diffs t "diff" "-M" args)))

(defun pr-review-magit-add-untracked ()
  "Mark every untracked file of the review worktree as intent-to-add.
Unstaging a new file removes it from the index; this keeps it a new file
with hunks.  A review worktree has no other untracked files.  As an entry
of `pr-review-magit-status-sections' it runs before each redraw and
inserts nothing."
  (when-let* ((files (magit-git-items "ls-files" "-z" "--others" "--exclude-standard")))
    (magit-call-git "add" "--intent-to-add" "--" files)))

(defun pr-review-magit-insert-to-review ()
  "Insert the \"To review\" section: the hunks that are not reviewed yet."
  (magit-insert-section (unstaged)
    (magit-insert-heading t "To review")
    (pr-review-magit--insert-diff
     magit-buffer-diff-args "--no-prefix" "--" magit-buffer-diff-files)))

(defun pr-review-magit-insert-reviewed ()
  "Insert the \"Reviewed\" section: the reviewed hunks.  It starts open."
  (magit-insert-section (staged nil nil)
    (magit-insert-heading t "Reviewed")
    (pr-review-magit--insert-diff
     "--cached" magit-buffer-diff-args "--no-prefix" "--" magit-buffer-diff-files)))

(defvar pr-review-magit-status-sections
  '(pr-review-magit-add-untracked
    magit-insert-error-header
    pr-review-magit-insert-notes
    pr-review-magit-insert-to-review
    pr-review-magit-insert-reviewed)
  "Section inserters of the status buffer of a review worktree, in order.
`pr-review-status-mode' makes a copy of it the buffer-local value of
`magit-status-sections-hook'.  To add a section, put its inserter here
at its place.")

;;;; The `s' wrapper

(defun pr-review-magit--renamed-file (section)
  "Return the file section of SECTION when it is a renamed file to review.
SECTION is a file section or a hunk section.  Return nil when it is in
\"Reviewed\", when the file is not renamed, or for other sections."
  (let ((file (cond ((magit-file-section-p section) section)
                    ((magit-hunk-section-p section) (oref section parent)))))
    (when (and file
               (eq (magit-diff-type section) 'unstaged)
               (oref file source)
               (not (equal (oref file source) (oref file value))))
      file)))

(defun pr-review-magit--stage-rename (old new)
  "Put the rename of OLD to NEW in the index, with the content of OLD.
Mode and blob come from `HEAD', which is the merge-base."
  (let ((entry (or (magit-git-string "ls-tree" "HEAD" "--" old)
                   (user-error "%s is not in HEAD" old))))
    (pcase-let ((`(,mode ,_type ,blob) (split-string entry "[ \t]+")))
      (magit-call-git "update-index" "--add" "--cacheinfo" (format "%s,%s,%s" mode blob new))
      (magit-call-git "update-index" "--force-remove" "--" old))))

(defun pr-review-magit-stage ()
  "Mark the change at point as reviewed, as `magit-stage' does.
On the heading of a renamed file, stage both of its paths.  On a hunk of
a renamed file, or a region in one, put the rename in the index first,
so that the hunk applies.  On the rename line itself, stage only the
rename."
  (interactive)
  (let* ((section (magit-current-section))
         (file (and (not (magit-region-sections))
                    (pr-review-magit--renamed-file section))))
    (cond
     ((and file (eq section file))
      (magit-with-toplevel
        (magit-run-git "add" "-A" "--" (oref file source) (oref file value))))
     ((and file (equal (oref section value) '(rename)))
      (magit-with-toplevel
        (pr-review-magit--stage-rename (oref file source) (oref file value)))
      (magit-refresh))
     (file
      (magit-with-toplevel
        (pr-review-magit--stage-rename (oref file source) (oref file value)))
      (let ((this-command 'magit-stage))
        (call-interactively #'magit-stage)))
     (t
      (let ((this-command 'magit-stage))
        (call-interactively #'magit-stage))))))

;;;; `C-j'

(defun pr-review-magit--deleted-file-p (section)
  "Return non-nil when SECTION is the file section or a hunk of a deleted file."
  (let ((file (cond ((magit-file-section-p section) section)
                    ((magit-hunk-section-p section) (oref section parent)))))
    (and file
         (stringp (oref file header))
         (string-match-p "^deleted file mode" (oref file header)))))

(defun pr-review-magit-visit-worktree-file (&optional other-window)
  "Visit the file at point, as `magit-diff-visit-worktree-file' does.
On a deleted file, visit its blob in `HEAD', the merge-base, read-only
in `magit-blob-mode', as `magit-diff-visit-file' does on a removed line,
instead of a new empty file.  With OTHER-WINDOW, visit it in another
window."
  (interactive "P")
  (let ((section (magit-current-section)))
    (if (not (pr-review-magit--deleted-file-p section))
        (magit-diff-visit-worktree-file other-window)
      (let ((line (and (magit-hunk-section-p section)
                       (> (point) (oref section content))
                       (magit-diff-hunk-line section t)))
            (file (oref (if (magit-hunk-section-p section) (oref section parent) section)
                        value)))
        (magit-with-toplevel
          (funcall (if other-window #'magit-find-file-other-window #'magit-find-file)
                   (magit-rev-abbrev "HEAD") file))
        (when line
          (goto-char (point-min))
          (forward-line (1- line)))))))

;;;; Review notes

(defun pr-review-magit--file-status (file-section)
  "Return the status of the file of FILE-SECTION in its diff.
It is `new', `deleted', `renamed' or `modified'."
  (let ((header (oref file-section header))
        (source (oref file-section source)))
    (cond ((and (stringp header) (string-match-p "^new file mode" header)) 'new)
          ((and (stringp header) (string-match-p "^deleted file mode" header)) 'deleted)
          ((and source (not (equal source (oref file-section value)))) 'renamed)
          (t 'modified))))

(defun pr-review-magit--head-path (path)
  "Return the path in `HEAD' of PATH in the index, when the index renamed it.
Return nil when the index has no rename to PATH."
  (let ((items (magit-git-items "diff" "--cached" "-M" "--name-status" "-z"))
        found)
    ;; Each entry is a status, then one path, or two for a rename or copy.
    (while (and items (not found))
      (let ((status (pop items)))
        (if (string-match-p "\\`[RC]" status)
            (let ((old (pop items))
                  (new (pop items)))
              (when (and (string-prefix-p "R" status) (equal new path))
                (setq found old)))
          (pop items))))
    found))

(defun pr-review-magit--hunks (cached &rest paths)
  "Return the ranges of `git diff -U0 -M -- PATHS', with `--cached' when CACHED.
See `pr-review-notes-parse-hunks'."
  (pr-review-notes-parse-hunks
   (or (magit-git-output "diff" (and cached "--cached") "-U0" "-M" "--no-ext-diff"
                         "--no-color" "--" (delete-dups (delq nil paths)))
       "")))

(defun pr-review-magit--file-data (file-section)
  "Return the note data common to every origin, for FILE-SECTION.
See `pr-review-notes-location'."
  (let* ((file (oref file-section value))
         (source (oref file-section source))
         (old-file (or (and source (not (equal source file)) source)
                       (and (eq (magit-diff-type file-section) 'unstaged)
                            (pr-review-magit--head-path file)))))
    (list :file file
          :old-file old-file
          :status (if old-file 'renamed (pr-review-magit--file-status file-section)))))

(defun pr-review-magit--hunk-data (hunk)
  "Return the note data of the stock HUNK, and of the region in it.
See `pr-review-notes--stock-location'."
  (let* ((data (pr-review-magit--file-data (oref hunk parent)))
         (file (plist-get data :file))
         (old-file (or (plist-get data :old-file) file))
         (body (split-string (buffer-substring-no-properties (oref hunk content) (oref hunk end))
                             "\n"))
         (body (if (equal (car (last body)) "") (butlast body) body))
         (line-index (lambda (position)
                       (min (1- (length body))
                            (count-lines (oref hunk content)
                                         (save-excursion (goto-char position)
                                                         (line-beginning-position)))))))
    (append data
            (list :section (magit-diff-type hunk)
                  :from-start (car (oref hunk from-range))
                  :to-start (car (oref hunk to-range))
                  :body body
                  :selected (and (magit-section-internal-region-p hunk)
                                 (cons (funcall line-index (region-beginning))
                                       (funcall line-index (region-end))))
                  :staged-hunks (pr-review-magit--hunks t old-file file)
                  :unstaged-hunks (pr-review-magit--hunks nil file)))))

(defun pr-review-magit-note-source ()
  "Return (ORIGIN . DATA) for a note on the diff section at point.
ORIGIN and DATA are the arguments of `pr-review-notes-location'.  A
stock hunk gives `stock-hunk', a region in one `stock-region', a file
heading, or the `rename from/to' lines of a hunk section without
ranges, `file'.  Signal a `user-error' elsewhere."
  (let ((section (magit-current-section)))
    (when (and (magit-hunk-section-p section) (not (oref section to-range)))
      (setq section (oref section parent)))
    (unless (memq (and section (magit-diff-type section)) '(unstaged staged))
      (user-error "Put point on a file or a hunk to review, or select lines in a hunk"))
    (cond
     ((magit-file-section-p section)
      (cons 'file (pr-review-magit--file-data section)))
     ((magit-hunk-section-p section)
      (let ((data (pr-review-magit--hunk-data section)))
        (cons (if (plist-get data :selected) 'stock-region 'stock-hunk) data)))
     (t (user-error "Put point on a file or a hunk to review, or select lines in a hunk")))))

(defvar-keymap pr-review-magit-note-section-map
  :doc "Keys on a review note in the review status buffer."
  "RET" #'pr-review-note-visit
  "<return>" #'pr-review-note-visit
  "e" #'pr-review-note-edit
  "k" #'pr-review-note-delete)

(defclass pr-review-magit-note-section (magit-section)
  ((keymap :initform 'pr-review-magit-note-section-map))
  "Section of one review note in the \"Review notes\" section.
Its value is the id of the note.")

(defun pr-review-magit-note-at-point ()
  "Return the id of the review note at point in the status buffer, or nil."
  (magit-section-value-if 'pr-review-magit-note-section))

(defun pr-review-magit--first-line (text)
  "Return the first line of TEXT."
  (car (split-string text "\n")))

(defun pr-review-magit-insert-notes ()
  "Insert the \"Review notes (N)\" section: the unsent notes of the review.
Each note is a collapsed child: its place and the first line of its
instruction; the body holds the full instruction and the code.  Insert
nothing when the review has no unsent note."
  (when-let* ((notes (pr-review-notes-unsent (pr-review-notes-read (magit-gitdir)))))
    (magit-insert-section (pr-review-notes)
      (magit-insert-heading
        (propertize (format "Review notes (%d)" (length notes))
                    'font-lock-face 'magit-section-heading))
      (dolist (note notes)
        (magit-insert-section (pr-review-magit-note-section (plist-get note :id) t)
          (magit-insert-heading
            (concat (propertize (pr-review-notes-place note) 'font-lock-face 'magit-filename)
                    "  "
                    (pr-review-magit--first-line (plist-get note :instruction))))
          (insert (mapconcat (lambda (line) (concat "    " line))
                             (split-string (plist-get note :instruction) "\n")
                             "\n")
                  "\n")
          (when-let* ((code (plist-get note :code)))
            (insert (propertize (mapconcat (lambda (line) (concat "    │ " line))
                                           (split-string (string-trim-right code "\n+") "\n")
                                           "\n")
                                'font-lock-face 'shadow)
                    "\n"))))
      (insert "\n"))))

(defun pr-review-magit-refresh-status (worktree)
  "Redraw the Magit status buffer of WORKTREE, when there is one."
  (let ((default-directory (file-name-as-directory worktree)))
    (when-let* ((buffer (magit-get-mode-buffer 'magit-status-mode)))
      (with-current-buffer buffer
        (magit-refresh-buffer)))))

;;;; The mode

(defvar-keymap pr-review-status-mode-map
  :doc "Keys of the status buffer of a review worktree.
`s' is bound directly: Magit binds it to `magit-stage-files', which the
section keymaps remap to `magit-stage', and a remap does not chain."
  "s" #'pr-review-magit-stage
  "<remap> <magit-stage>" #'pr-review-magit-stage
  "<remap> <magit-diff-visit-worktree-file>" #'pr-review-magit-visit-worktree-file
  "." #'pr-review-note-new
  "C-c r" #'pr-review-menu)

(define-minor-mode pr-review-status-mode
  "Status buffer of a review worktree.
The buffer shows only the hunks to review and the reviewed hunks.  `s'
marks a hunk as reviewed, also in renamed and new files; `u' sends it
back.

\\{pr-review-status-mode-map}"
  :lighter " Review"
  (if pr-review-status-mode
      (setq-local magit-status-sections-hook (copy-sequence pr-review-magit-status-sections))
    (kill-local-variable 'magit-status-sections-hook)))

;;;###autoload
(defun pr-review-status-maybe-enable ()
  "Turn on `pr-review-status-mode' when this status buffer is of a review worktree.
This is on `magit-status-mode-hook', which runs before the first redraw
each time a status buffer is set up, by any command."
  (when (pr-review-magit-review-worktree-p)
    (pr-review-status-mode 1)))

(add-hook 'magit-status-mode-hook #'pr-review-status-maybe-enable)

;;;; Showing a review

(defun pr-review-magit-show (worktree)
  "Show the Magit status buffer of the review worktree WORKTREE."
  (magit-status-setup-buffer (file-name-as-directory worktree)))

(provide 'pr-review-magit)
;;; pr-review-magit.el ends here
