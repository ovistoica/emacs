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

(declare-function pr-review-menu "pr-review" ())
(declare-function pr-review-refresh "pr-review" ())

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

;;;; The mode

(defvar-keymap pr-review-status-mode-map
  :doc "Keys of the status buffer of a review worktree.
`s' is bound directly: Magit binds it to `magit-stage-files', which the
section keymaps remap to `magit-stage', and a remap does not chain."
  "s" #'pr-review-magit-stage
  "<remap> <magit-stage>" #'pr-review-magit-stage
  "<remap> <magit-diff-visit-worktree-file>" #'pr-review-magit-visit-worktree-file
  "R" #'pr-review-refresh
  ;; On a file section `R' is `magit-file-rename'; a review has no use for it.
  "<remap> <magit-file-rename>" #'pr-review-refresh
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
