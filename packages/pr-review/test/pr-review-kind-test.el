;;; pr-review-kind-test.el --- Tests of the kind of a review -*- lexical-binding: t; -*-

;;; Commentary:

;; Every review is an agent review or a peer review.  The kind is read
;; from `pr-review.eld', detected at open through the fake code host of
;; `pr-review-fake-host', shown in the header and toggled with `C-c r t'.

;;; Code:

(require 'buttercup)
(require 'pr-review)
(require 'map)
(require 'pr-review-fake-host
         (expand-file-name "pr-review-fake-host"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(describe "pr-review-git-kind"
  (it "reads a state file without :kind as an agent review"
    (let ((file (make-temp-file "pr-review-state-" nil ".eld")))
      (unwind-protect
          (progn
            (pr-review-git-write-state
             file '(:link "https://bitbucket.org/ws/repo/pull-requests/1"
                    :workspace "ws" :repo "repo" :id 1))
            (expect (pr-review-git-kind (pr-review-git-read-state file)) :to-be 'agent))
        (delete-file file))))

  (it "reads the :kind of a state file"
    (expect (pr-review-git-kind '(:id 1 :kind peer)) :to-be 'peer)
    (expect (pr-review-git-kind '(:id 1 :kind agent)) :to-be 'agent)))

(describe "The Kind line of the header"
  :var (facts)
  (before-each
    (setq facts (list :id 7 :title "T" :author "Ana" :source "s" :destination "main"
                      :tip "a1b2c3d" :subject "S" :link "fake:ws/repo/7"
                      :progress "0 of 1 files reviewed" :state 'open)))

  (it "comes after Author and reads Agent review for a review without :kind"
    (expect (seq-take (pr-review-magit-header-lines facts) 3)
            :to-equal '("Review:    #7 T" "Author:    Ana" "Kind:      Agent review")))

  (it "reads Peer review for a peer review"
    (expect (nth 2 (pr-review-magit-header-lines (plist-put facts :kind 'peer)))
            :to-equal "Kind:      Peer review")))

(defun pr-review-kind-test--open (fixture flip &rest fields)
  "Open FIXTURE's review on the fake host and return its kind.
FIELDS go to `pr-review-fake-host-setup'.  FLIP is the prefix argument
of `pr-review-open'."
  (let ((clone (file-name-as-directory (plist-get fixture :clone))))
    (apply #'pr-review-fake-host-setup fixture fields)
    (let ((pr-review-hosts '(fake))
          (pr-review-clone-directories nil)
          (projectile-known-projects (list clone)))
      (pr-review-open (pr-review-fake-host-link fixture) flip))
    (pr-review-git-kind (pr-review-git-read-state
                         (pr-review-git-state-file
                          (pr-review-git-worktree-directory clone 1))))))

(describe "The kind at open, on the fake host"
  :var (fixture messages)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          messages nil)
    (spy-on 'pr-review-magit-show)
    (spy-on 'message :and-call-fake
            (lambda (format &rest args)
              (when format (push (apply #'format-message format args) messages)))))
  (after-each
    (when fixture (pr-review-fixture-delete fixture)))

  (it "is agent when the author is the current user"
    (pr-review-fixture-with-environment
      (expect (pr-review-kind-test--open fixture nil :user "{agent}") :to-be 'agent)
      (expect (string-join messages "\n") :not :to-match "C-c r t")))

  (it "is peer when someone else wrote the pull request"
    (pr-review-fixture-with-environment
      (expect (pr-review-kind-test--open fixture nil :user "{reviewer}") :to-be 'peer)
      (expect (string-join messages "\n") :not :to-match "C-c r t")))

  (it "is agent with a hint when the current user cannot be read"
    (pr-review-fixture-with-environment
      (expect (pr-review-kind-test--open fixture nil :fail '(current-user)) :to-be 'agent)
      (expect (seq-find (lambda (text) (string-match-p "review opened in" text)) messages)
              :to-match "\\. Type C-c r t if this is a peer review\\'")))

  (it "is agent with a hint when the current user is unknown"
    (pr-review-fixture-with-environment
      (dolist (user '(nil ""))
        (pr-review-fixture-delete fixture)
        (setq fixture (pr-review-fixture-create)
              messages nil)
        (expect (pr-review-kind-test--open fixture nil :user user) :to-be 'agent)
        (expect (string-join messages "\n")
                :to-match "\\. Type C-c r t if this is a peer review"))))

  (it "is agent with a hint when the author is unknown"
    (pr-review-fixture-with-environment
      (dolist (author '(nil ""))
        (pr-review-fixture-delete fixture)
        (setq fixture (pr-review-fixture-create)
              messages nil)
        (let ((facts (plist-get (pr-review-fake-host-setup fixture) :facts)))
          (expect (pr-review-kind-test--open fixture nil :user "{reviewer}"
                                             :facts (plist-put (copy-sequence facts)
                                                               :author-id author))
                  :to-be 'agent))
        (expect (string-join messages "\n")
                :to-match "\\. Type C-c r t if this is a peer review"))))

  (it "is peer with C-u when the author is the current user"
    (pr-review-fixture-with-environment
      (expect (pr-review-kind-test--open fixture '(4) :user "{agent}") :to-be 'peer)))

  (it "is agent with C-u when someone else wrote the pull request"
    (pr-review-fixture-with-environment
      (expect (pr-review-kind-test--open fixture '(4) :user "{reviewer}") :to-be 'agent)))

  (it "is peer with C-u when the current user cannot be read, with no hint"
    (pr-review-fixture-with-environment
      (expect (pr-review-kind-test--open fixture '(4) :fail '(current-user)) :to-be 'peer)
      (expect (string-join messages "\n") :not :to-match "C-c r t")))

  (it "does nothing extra with C-u on a review that exists"
    (pr-review-fixture-with-environment
      (expect (pr-review-kind-test--open fixture nil :user "{reviewer}") :to-be 'peer)
      (expect (pr-review-kind-test--open fixture '(4) :user "{reviewer}") :to-be 'peer)))

  (it "asks the kind of the reviewer's own pull request from a fork, Agent review first"
    (pr-review-fixture-with-environment
      (let ((facts (plist-get (pr-review-fake-host-setup fixture) :facts))
            asked)
        (spy-on 'completing-read :and-call-fake
                (lambda (prompt collection &optional _pred _require _initial _hist default)
                  (push (list prompt (all-completions "" collection) default) asked)
                  default))
        (expect (pr-review-kind-test--open fixture nil :user "{agent}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'agent)
        (expect asked :to-equal '(("Kind of review #1: " ("Agent review" "Peer review")
                                   "Agent review"))))))

  (it "opens the reviewer's own pull request from a fork as a peer review when asked"
    (pr-review-fixture-with-environment
      (let ((facts (plist-get (pr-review-fake-host-setup fixture) :facts)))
        (spy-on 'completing-read :and-return-value "Peer review")
        (expect (pr-review-kind-test--open fixture nil :user "{agent}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'peer))))

  (it "opens the reviewer's own pull request from a fork as a peer review with C-u, unasked"
    (pr-review-fixture-with-environment
      (let ((facts (plist-get (pr-review-fake-host-setup fixture) :facts)))
        (spy-on 'completing-read)
        (expect (pr-review-kind-test--open fixture '(4) :user "{agent}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'peer)
        (expect 'completing-read :not :to-have-been-called))))

  (it "does not ask for the reviewer's own pull request from the same repository"
    (pr-review-fixture-with-environment
      (spy-on 'completing-read)
      (expect (pr-review-kind-test--open fixture nil :user "{agent}") :to-be 'agent)
      (expect 'completing-read :not :to-have-been-called)))

  (it "does not ask for someone else's pull request from a fork"
    (pr-review-fixture-with-environment
      (let ((facts (plist-get (pr-review-fake-host-setup fixture) :facts)))
        (spy-on 'completing-read)
        (expect (pr-review-kind-test--open fixture nil :user "{reviewer}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'peer)
        (expect 'completing-read :not :to-have-been-called))))

  (it "checks the implementing worktree in an agent review"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review--implementing-candidates :and-return-value nil)
      (pr-review-kind-test--open fixture nil :user "{agent}")
      (expect 'pr-review--implementing-candidates :to-have-been-called)))

  (it "skips the implementing-worktree check in a peer review"
    (pr-review-fixture-with-environment
      (spy-on 'pr-review--implementing-candidates :and-return-value nil)
      (pr-review-kind-test--open fixture nil :user "{reviewer}")
      (expect 'pr-review--implementing-candidates :not :to-have-been-called))))

(defun pr-review-kind-test--add-note (worktree instruction)
  "Store a whole-file note on edited.txt of WORKTREE with INSTRUCTION."
  (pr-review-notes-add (pr-review-git-dir worktree)
                       (list :origin 'file :side 'new :file "edited.txt" :old-file nil
                             :status 'modified :lines nil :code nil :diff nil
                             :instruction instruction :commit nil)))

(defun pr-review-kind-test--kind (worktree)
  "Return the kind of the review of WORKTREE, from its `pr-review.eld'."
  (pr-review-git-kind (pr-review-git-read-state (pr-review-git-state-file worktree))))

(defun pr-review-kind-test--set-kind (worktree kind)
  "Write KIND as the :kind of the review of WORKTREE."
  (let ((file (pr-review-git-state-file worktree)))
    (pr-review-git-write-state file (plist-put (pr-review-git-read-state file) :kind kind))))

(describe "pr-review-toggle-kind"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "toggles the kind, redraws the header and keeps notes, sent marks and the target chat"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (let ((git-dir (pr-review-git-dir worktree))
            (file (pr-review-git-state-file worktree)))
        (pr-review-kind-test--add-note worktree "Sent one.")
        (pr-review-kind-test--add-note worktree "Unsent one.")
        (pr-review-notes-mark-sent git-dir '(1) "c-impl" "CHM-513 build it")
        (pr-review-git-write-state
         file (thread-first (pr-review-git-read-state file)
                            (plist-put :target-chat "c-impl")
                            (plist-put :target-chat-title "CHM-513 build it")))
        (let ((notes (pr-review-notes-read git-dir))
              (state (pr-review-git-read-state file)))
          (pr-review-status-fixture-show worktree)
          (call-interactively #'pr-review-toggle-kind)
          (expect (pr-review-kind-test--kind worktree) :to-be 'peer)
          (expect (pr-review-status-fixture-heading 'pr-review-header) :to-match "#1")
          (expect (buffer-string) :to-match "^Kind: +Peer review$")
          (expect (pr-review-notes-read git-dir) :to-equal notes)
          (expect (map-delete (pr-review-git-read-state file) :kind)
                  :to-equal (map-delete (copy-sequence state) :kind))
          (call-interactively #'pr-review-toggle-kind)
          (expect (pr-review-kind-test--kind worktree) :to-be 'agent)
          (expect (buffer-string) :to-match "^Kind: +Agent review$")
          (expect (pr-review-notes-read git-dir) :to-equal notes)
          (expect (plist-get (pr-review-git-read-state file) :target-chat)
                  :to-equal "c-impl")))))

  (it "is t in the Review group of the menu"
    (expect (plist-get (cdr (transient-get-suffix 'pr-review-menu "t")) :command)
            :to-be 'pr-review-toggle-kind)))

(describe "A peer review"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "shows t always, and a and i only in an agent review"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (let ((default-directory (file-name-as-directory worktree)))
        (expect (pr-review-kind-test--menu-keys) :to-contain "t")
        (expect (pr-review-kind-test--menu-keys) :to-contain "a")
        (expect (pr-review-kind-test--menu-keys) :to-contain "i")
        (pr-review-kind-test--set-kind worktree 'peer)
        (expect (pr-review-kind-test--menu-keys) :to-contain "t")
        (expect (pr-review-kind-test--menu-keys) :not :to-contain "a")
        (expect (pr-review-kind-test--menu-keys) :not :to-contain "i"))))

  (it "refuses attach and visit implementing file when called directly"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (pr-review-kind-test--set-kind worktree 'peer)
      (pr-review-status-fixture-show worktree)
      (spy-on 'pr-review--chat-records)
      (spy-on 'pr-review--implementing-candidates)
      (expect (call-interactively #'pr-review-attach-chat)
              :to-throw 'user-error '("Not in a peer review"))
      (expect (call-interactively #'pr-review-visit-implementing-file)
              :to-throw 'user-error '("Not in a peer review"))
      (expect 'pr-review--chat-records :not :to-have-been-called)
      (expect 'pr-review--implementing-candidates :not :to-have-been-called)))

  (it "points to a review note when typing in a read-only source buffer"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (pr-review-kind-test--set-kind worktree 'peer)
      (spy-on 'pr-review--implementing-candidates :and-return-value '("/tmp/impl"))
      (find-file (expand-file-name "edited.txt" worktree))
      (expect (pr-review-status-fixture-press "a")
              :to-throw 'user-error
              '("Read-only: review worktree. Write a review note instead."))))

  (it "has no implementing-worktree line under the refresh report"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (pr-review-kind-test--set-kind worktree 'peer)
      (spy-on 'pr-review--implementing-candidates :and-return-value '("/tmp/impl"))
      (expect (pr-review-implementing-check-text worktree) :to-be nil)
      (expect 'pr-review--implementing-candidates :not :to-have-been-called))))

(defun pr-review-kind-test--menu-keys ()
  "Return the keys of the suffixes of `pr-review-menu' that show here.
They are the suffixes that Transient makes active in `default-directory',
with the `:if' predicates evaluated as when `C-c r' sets the menu up."
  (let ((transient--prefix (transient--init-prefix 'pr-review-menu)))
    (mapcar (lambda (suffix) (oref suffix key))
            (seq-remove (lambda (suffix) (oref suffix inactive))
                        (transient--flatten-suffixes
                         (transient--init-suffixes 'pr-review-menu))))))

(provide 'pr-review-kind-test)
;;; pr-review-kind-test.el ends here
