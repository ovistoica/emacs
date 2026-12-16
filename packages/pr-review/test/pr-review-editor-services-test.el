;;; pr-review-editor-services-test.el --- Tests of LSP, CIDER and ECA in a review -*- lexical-binding: t; -*-

;;; Commentary:

;; Editor services in buffers of a review worktree, on the fixture review:
;; the LSP root is known before `lsp' runs, CIDER is off, ECA resolves the
;; main clone's session and adds no folder, and finish leaves nothing in
;; the LSP or ECA sessions.
;;
;; lsp-mode and eca are real (development dependencies); no server starts.
;; `lsp-session-file' is a temp file (set in `pr-review-fixture').  The
;; `.txt' files of the fixture open in `text-mode'; a `text-mode-hook'
;; entry plays the part of `lsp' and of CIDER's `clojure-mode-hook' entry.
;; CIDER is not installed: a stand-in `cider-mode' is defined here.

;;; Code:

(require 'buttercup)
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'lsp-mode)
(require 'eca-chat)

(unless (featurep 'cider-mode)
  (define-minor-mode cider-mode
    "Stand-in for CIDER's minor mode: the tests do not install CIDER."
    :lighter " cider")
  (provide 'cider-mode))

(defun pr-review-editor-services-test--visit (directory file)
  "Visit FILE of DIRECTORY and return its buffer."
  (find-file-noselect (expand-file-name file directory)))

(defun pr-review-editor-services-test--session-file ()
  "Return the text of `lsp-session-file', or \"\" when it is absent."
  (if (file-exists-p lsp-session-file)
      (with-temp-buffer
        (insert-file-contents lsp-session-file)
        (buffer-string))
    ""))

(defun pr-review-editor-services-test--canonical (directory)
  "Return DIRECTORY as lsp-mode names a session folder."
  (lsp-f-canonical (file-truename directory)))

(defun pr-review-editor-services-test--reset-lsp ()
  "Start from an empty LSP session, in memory and on disk."
  (setq lsp--session nil)
  (when (file-exists-p lsp-session-file)
    (delete-file lsp-session-file)))

(defvar pr-review-editor-services-test--root nil
  "The root that `lsp' would compute for the last visited file.")

(defun pr-review-editor-services-test--record-root ()
  "Record the root that `lsp' would compute for this buffer, as a mode hook."
  (setq pr-review-editor-services-test--root
        (lsp--calculate-root (lsp-session) buffer-file-name)))

(describe "LSP in a review worktree"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (require 'pr-review)
    (pr-review-editor-services-test--reset-lsp)
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone)
          pr-review-editor-services-test--root nil)
    (pr-review-fixture-with-environment
      (setq worktree (file-name-as-directory (pr-review-status-fixture-open fixture))))
    ;; What `lsp' asks first: the root of the file, from the session.
    (spy-on 'lsp--find-root-interactively)
    (add-hook 'text-mode-hook #'pr-review-editor-services-test--record-root))
  (after-each
    (remove-hook 'text-mode-hook #'pr-review-editor-services-test--record-root)
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture))
    (pr-review-editor-services-test--reset-lsp))

  (it "knows the review worktree as root before lsp runs, so it never asks"
    (pr-review-fixture-with-environment
      (pr-review-editor-services-test--visit worktree "edited.txt"))
    (expect pr-review-editor-services-test--root :to-equal (pr-review-editor-services-test--canonical worktree))
    (expect 'lsp--find-root-interactively :not :to-have-been-called)
    (expect (pr-review-editor-services-test--session-file)
            :to-match (regexp-quote (pr-review-editor-services-test--canonical worktree))))

  (it "leaves the roots of other projects alone"
    (pr-review-fixture-with-environment
      (pr-review-editor-services-test--visit clone "edited.txt"))
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect 'lsp--find-root-interactively :to-have-been-called))

  (it "is removed from the session and its file at finish"
    (pr-review-fixture-with-environment
      (pr-review-editor-services-test--visit worktree "edited.txt")
      (spy-on 'yes-or-no-p :and-return-value t)
      (expect (pr-review-finish-review (list :worktree worktree
                                             :git-dir (pr-review-git-dir worktree)))
              :to-be-truthy))
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect (pr-review-editor-services-test--session-file)
            :not :to-match (regexp-quote "review-1"))))

(describe "The first review file of an Emacs session, before lsp-mode loads"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create))
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "gets the review worktree as LSP root when lsp loads lsp-mode"
    (let* ((session-file (expand-file-name "lsp-session-v1"
                                           (make-temp-file "pr-review-lsp-" t)))
           (program
            `(progn
               (setq load-path ',load-path)
               (setq lsp-session-file ,session-file)
               ;; As `setup-pr-review.el': load pr-review for a review file
               ;; when its major mode is set up.
               (require 'pr-review-git)
               (defun test-load-pr-review ()
                 (unless (featurep 'pr-review)
                   (when (and buffer-file-name
                              (pr-review-git-review-worktree-root
                               (file-name-directory buffer-file-name)))
                     (require 'pr-review)
                     (pr-review-prepare-editor-services))))
               (add-hook 'change-major-mode-after-body-hook #'test-load-pr-review)
               ;; As `lsp' from a mode hook: it loads lsp-mode, then asks the root.
               (add-hook 'text-mode-hook
                         (lambda ()
                           (require 'lsp-mode)
                           (advice-add 'lsp--find-root-interactively :override
                                       (lambda (&rest _) (princ "prompt\n") nil))
                           (princ (format "root %s\n"
                                          (lsp--calculate-root (lsp-session)
                                                               buffer-file-name)))))
               (find-file-noselect ,(expand-file-name "edited.txt" worktree)))))
      (with-temp-buffer
        (let ((exit (call-process (expand-file-name invocation-name invocation-directory)
                                  nil t nil "-Q" "--batch"
                                  "--eval" (prin1-to-string program))))
          (expect exit :to-equal 0)
          (expect (buffer-string) :not :to-match "^prompt$")
          (expect (buffer-string)
                  :to-match (concat "^root "
                                    (regexp-quote
                                     (pr-review-editor-services-test--canonical worktree))
                                    "$")))))))

(describe "CIDER in a review worktree"
  :var (fixture clone worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (require 'pr-review)
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (file-name-as-directory (pr-review-status-fixture-open fixture))))
    ;; As CIDER's `clojure-mode-hook' entry.
    (add-hook 'text-mode-hook #'cider-mode))
  (after-each
    (remove-hook 'text-mode-hook #'cider-mode)
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "is off in source buffers, and stays off when a REPL turns it on everywhere"
    (pr-review-fixture-with-environment
      (with-current-buffer (pr-review-editor-services-test--visit worktree "edited.txt")
        (expect cider-mode :not :to-be-truthy)
        (cider-mode 1)
        (expect cider-mode :not :to-be-truthy))))

  (it "stays on in buffers of other projects"
    (pr-review-fixture-with-environment
      (with-current-buffer (pr-review-editor-services-test--visit clone "edited.txt")
        (expect cider-mode :to-be-truthy)))))

(describe "ECA in a review worktree"
  :var (fixture clone worktree session)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (require 'pr-review)
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (file-name-as-directory (pr-review-status-fixture-open fixture))))
    (setq eca--sessions nil
          session (make-eca--session :id 1 :status 'started
                                     :workspace-folders (list (directory-file-name clone))))
    (setq eca--sessions (list (cons 1 session)))
    (spy-on 'eca-api-notify))
  (after-each
    (setq eca--sessions nil)
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "resolves the main clone's session from a source buffer and adds no folder"
    (let ((eca-worktree-mode 'merged))
      (pr-review-fixture-with-environment
        (with-current-buffer (pr-review-editor-services-test--visit worktree "edited.txt")
          (expect (eca-session) :to-be session)))
      (expect (eca--session-workspace-folders session)
              :to-equal (list (directory-file-name clone)))
      (expect 'eca-api-notify :not :to-have-been-called)))

  (it "resolves the main clone's session from the review status buffer and adds no folder"
    (let ((eca-worktree-mode 'merged))
      (pr-review-fixture-with-environment
        (pr-review-status-fixture-show worktree)
        (expect (eca-session) :to-be session))
      (expect (eca--session-workspace-folders session)
              :to-equal (list (directory-file-name clone)))))

  (it "removes the review worktree from a session at finish if it got in"
    (setf (eca--session-workspace-folders session)
          (list (directory-file-name clone) (directory-file-name worktree)))
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (expect (pr-review-finish-review (list :worktree worktree
                                             :git-dir (pr-review-git-dir worktree)))
              :to-be-truthy))
    (expect (eca--session-workspace-folders session)
            :to-equal (list (directory-file-name clone))))

  (it "finishes when the review worktree is the only folder of a session"
    (setf (eca--session-workspace-folders session) (list (directory-file-name worktree)))
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (expect (pr-review-finish-review (list :worktree worktree
                                             :git-dir (pr-review-git-dir worktree)))
              :to-be-truthy))
    (expect (file-exists-p worktree) :not :to-be-truthy)))

(describe "Finish of a review whose worktree is gone, from the Restore or Finish offer"
  :var (fixture clone worktree session)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (require 'pr-review)
    (pr-review-editor-services-test--reset-lsp)
    (setq fixture (pr-review-fixture-create)
          clone (plist-get fixture :clone))
    (pr-review-fixture-with-environment
      (setq worktree (file-name-as-directory (pr-review-status-fixture-open fixture)))
      ;; Puts the review worktree into the LSP session.
      (pr-review-editor-services-test--visit worktree "edited.txt"))
    (setq eca--sessions nil
          session (make-eca--session :id 1 :status 'started
                                     :workspace-folders
                                     (list (directory-file-name clone)
                                           (directory-file-name worktree))))
    (setq eca--sessions (list (cons 1 session)))
    (spy-on 'eca-api-notify)
    (spy-on 'yes-or-no-p :and-return-value t)
    (spy-on 'completing-read :and-return-value "Finish")
    (spy-on 'message :and-call-through))
  (after-each
    (setq eca--sessions nil)
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture))
    (pr-review-editor-services-test--reset-lsp))

  (defun pr-review-editor-services-test--finish-missing (clone)
    "Finish the only review of CLONE through the offer for a missing worktree."
    (let ((pr-review-clone-directories `(("fixture/repo" . ,clone))))
      (pr-review--open-missing (car (pr-review-list-reviews)))))

  (defun pr-review-editor-services-test--finish-errors ()
    "Return the messages of finish functions that failed."
    (seq-filter (lambda (args) (equal (car args) "pr-review-finish-functions: %s"))
                (spy-calls-all-args 'message)))

  (it "removes the review worktree from the LSP and ECA sessions"
    (delete-directory worktree t)
    (pr-review-fixture-with-environment
      (expect (pr-review-editor-services-test--finish-missing clone) :to-equal worktree))
    (expect (pr-review-editor-services-test--finish-errors) :to-equal nil)
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect (pr-review-editor-services-test--session-file)
            :not :to-match (regexp-quote "review-1"))
    (expect (eca--session-workspace-folders session)
            :to-equal (list (directory-file-name clone)))
    (expect (pr-review-git-reviews clone) :to-equal nil))

  (it "removes it also when git lost the worktree's place"
    (let ((git-dir (pr-review-git-dir worktree)))
      (delete-directory worktree t)
      (delete-file (expand-file-name "gitdir" git-dir)))
    (pr-review-fixture-with-environment
      (expect (pr-review-editor-services-test--finish-missing clone) :to-equal worktree))
    (expect (pr-review-editor-services-test--finish-errors) :to-equal nil)
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect (eca--session-workspace-folders session)
            :to-equal (list (directory-file-name clone)))
    (expect (pr-review-git-reviews clone) :to-equal nil)))

;;; pr-review-editor-services-test.el ends here
