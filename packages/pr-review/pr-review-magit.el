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

;;;; Header

(defun pr-review-magit-progress-text (to-review reviewed)
  "Return the progress line for the files TO-REVIEW and REVIEWED.
TO-REVIEW and REVIEWED are the file names that `git diff -M --name-only'
lists without and with `--cached'.  A file is reviewed when it is only
in REVIEWED, and partly reviewed when it is in both.  The text reads
`N of M files reviewed', followed by `, K partly' when K is not 0."
  (let ((partly (length (seq-intersection to-review reviewed))))
    (concat (format "%d of %d files reviewed"
                    (length (seq-difference reviewed to-review))
                    (length (seq-union to-review reviewed)))
            (if (> partly 0) (format ", %d partly" partly) ""))))

(defun pr-review-magit--header-line (label &rest values)
  "Return the header line of LABEL, padded, followed by VALUES."
  (apply #'concat (propertize (format "%-11s" label) 'font-lock-face 'magit-section-heading)
         values))

(defun pr-review-magit-header-lines (facts)
  "Return the lines of the header of a review status buffer, top to bottom.
FACTS is a plist with :id, :title, :author, :source and :destination
\(branch names), :tip and :subject (short hash and subject of the
reviewed commit), :link, :progress (see `pr-review-magit-progress-text'),
:state (`OPEN', `MERGED' or `DECLINED') and :submodules, a list of
\(PATH OLD NEW) with the short hashes of each changed submodule.

The lines are `Review:', `Author:', `Branch:', `Tip:', `Link:' and
`Progress:', then `State:' only when the pull request is merged or
declined, then one `Submodule:' line per changed submodule."
  (let ((hash (lambda (text) (propertize text 'font-lock-face 'magit-hash)))
        (branch (lambda (text) (propertize text 'font-lock-face 'magit-branch-remote))))
    (append
     (list (pr-review-magit--header-line
            "Review:" (funcall hash (format "#%s" (plist-get facts :id))) " "
            (propertize (or (plist-get facts :title) "") 'font-lock-face 'bold))
           (pr-review-magit--header-line "Author:" (or (plist-get facts :author) ""))
           (pr-review-magit--header-line
            "Branch:" (funcall branch (plist-get facts :source)) " → "
            (funcall branch (plist-get facts :destination)))
           (pr-review-magit--header-line
            "Tip:" (funcall hash (plist-get facts :tip)) " " (plist-get facts :subject))
           (pr-review-magit--header-line
            "Link:" (propertize (plist-get facts :link) 'font-lock-face 'link))
           (pr-review-magit--header-line
            "Progress:" (propertize (plist-get facts :progress) 'font-lock-face 'success)))
     (when (member (plist-get facts :state) '("MERGED" "DECLINED"))
       (list (pr-review-magit--header-line
              "State:" (propertize (plist-get facts :state) 'font-lock-face 'warning))))
     (mapcar (pcase-lambda (`(,path ,old ,new))
               (pr-review-magit--header-line
                "Submodule:" path " " (funcall hash old) " → " (funcall hash new)
                (propertize " (not reviewed here)" 'font-lock-face 'shadow)))
             (plist-get facts :submodules)))))

(defun pr-review-magit--state ()
  "Return the plist of `pr-review.eld' of the current review worktree, or nil."
  (when-let* ((gitdir (magit-gitdir))
              (file (expand-file-name pr-review-git-state-file-name gitdir))
              ((file-exists-p file)))
    (pr-review-git-read-state file)))

(defun pr-review-magit--changed-submodules (base tip)
  "Return the submodules that change from BASE to TIP, as (PATH OLD NEW).
OLD and NEW are short hashes; an added or deleted submodule has zeros."
  (let ((fields (split-string (or (magit-git-output "diff" "--raw" "--no-renames" "-z"
                                                    base tip)
                                  "")
                              "\0"))
        submodules)
    (while (cdr fields)
      (let ((meta (pop fields))
            (path (pop fields)))
        (when (string-match "\\`:\\([0-7]+\\) \\([0-7]+\\) \\([0-9a-f]+\\) \\([0-9a-f]+\\) "
                            meta)
          (when (member "160000" (list (match-string 1 meta) (match-string 2 meta)))
            (push (list path (match-string 3 meta) (match-string 4 meta)) submodules)))))
    (nreverse submodules)))

(defun pr-review-magit--name-only (&rest args)
  "Return the files that `git diff -M --name-only ARGS' lists."
  (magit-git-items "diff" "-M" "--name-only" "-z" args))

(defvar-keymap pr-review-magit-header-section-map
  :doc "Keys on the header of a review status buffer."
  "RET" #'pr-review-magit-browse-link)

(defun pr-review-magit-browse-link ()
  "Open the pull request of the current review with `browse-url'."
  (interactive)
  (if-let* ((link (plist-get (pr-review-magit--state) :link)))
      (browse-url link)
    (user-error "Not in a review worktree")))

(defun pr-review-magit-insert-header ()
  "Insert the header of the review status buffer.
See `pr-review-magit-header-lines'.  The reviewed commit is the private
ref `tip' of the review; the submodules are those that change from its
`base' to it."
  (when-let* ((state (pr-review-magit--state)))
    (let* ((id (plist-get state :id))
           (tip (magit-rev-verify (pr-review-git-ref id "tip")))
           (base (magit-rev-verify (pr-review-git-ref id "base")))
           (lines (pr-review-magit-header-lines
                   (append
                    (list :tip (or (and tip (magit-rev-abbrev tip)) "?")
                          :subject (or (and tip (magit-rev-format "%s" tip)) "")
                          :progress (pr-review-magit-progress-text
                                     (pr-review-magit--name-only)
                                     (pr-review-magit--name-only "--cached"))
                          :submodules (and tip base
                                           (pr-review-magit--changed-submodules base tip)))
                    state))))
      (magit-insert-section section (pr-review-header)
        (oset section keymap 'pr-review-magit-header-section-map)
        (magit-insert-heading (car lines))
        (dolist (line (cdr lines))
          (insert line "\n"))
        (insert "\n")))))

;;;; Description and commits

(defun pr-review-magit--indent (text indent)
  "Return TEXT with each line that is not empty prefixed with INDENT.
Line ends `\\r\\n' become `\\n', and blank lines at the end go."
  (mapconcat (lambda (line) (if (string-empty-p line) line (concat indent line)))
             (split-string (string-trim-right text) "\r?\n")
             "\n"))

(defun pr-review-magit-insert-description ()
  "Insert the description of the pull request, as raw Markdown, indented.
It starts collapsed.  Nothing is inserted when the description is empty."
  (when-let* ((text (plist-get (pr-review-magit--state) :description))
              ((not (string-blank-p text))))
    (magit-insert-section (pr-review-description nil t)
      (magit-insert-heading "Description")
      (insert (pr-review-magit--indent text "  ") "\n\n"))))

(defun pr-review-magit--commits (range)
  "Return the commits of RANGE, oldest first, as (HASH SHORT SUBJECT BODY)."
  (mapcar (lambda (record) (split-string record "\0"))
          (split-string (or (magit-git-output "log" "--reverse" "--no-show-signature"
                                              "--format=%H%x00%h%x00%s%x00%b%x1e" range)
                            "")
                        "\x1e\n?" t)))

(defun pr-review-magit-insert-commits ()
  "Insert the commits of the pull request, from its `base' to its `tip'.
One `commit' section per commit, oldest first.  The heading is the short
hash and the subject; the body, open at start, is the rest of the
message.  `RET' on a commit shows it."
  (when-let* ((id (plist-get (pr-review-magit--state) :id))
              (commits (pr-review-magit--commits
                        (format "%s..%s" (pr-review-git-ref id "base")
                                (pr-review-git-ref id "tip")))))
    (magit-insert-section (pr-review-commits)
      (magit-insert-heading (format "Commits of the pull request (%d)" (length commits)))
      (pcase-dolist (`(,hash ,short ,subject ,body) commits)
        (magit-insert-section (commit hash)
          (magit-insert-heading (propertize short 'font-lock-face 'magit-hash) " " subject)
          (unless (string-blank-p (or body ""))
            (insert (propertize (pr-review-magit--indent body "    ")
                                'font-lock-face 'magit-diff-context)
                    "\n"))))
      (insert "\n"))))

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
    pr-review-magit-insert-header
    magit-insert-error-header
    pr-review-magit-insert-description
    pr-review-magit-insert-commits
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
