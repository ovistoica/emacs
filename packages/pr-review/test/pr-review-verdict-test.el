;;; pr-review-verdict-test.el --- Tests of the verdict of a peer review -*- lexical-binding: t; -*-

;;; Commentary:

;; In a peer review, `C-c r V' approves, requests changes or declines the
;; pull request on the code host.  Pure tests of the default verdict and
;; of the waiting drafts; fake-host tests of the command; one Bitbucket
;; test with `spy-on' on the `bkt api' function.

;;; Code:

(require 'buttercup)
(require 'pr-review)
(require 'pr-review-fake-host
         (expand-file-name "pr-review-fake-host"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defconst pr-review-verdict-test--posted
  '(:id 1 :origin general :instruction "One."
    :sent (:batch 1 :number 1 :target fake :target-title "Fake (published)"
           :comment-id 101 :comment-link "L" :pending nil))
  "A note posted to the fake host and published.")

(defconst pr-review-verdict-test--draft
  '(:id 2 :origin general :instruction "Two."
    :sent (:batch 1 :number 2 :target fake :target-title "Fake (drafts)"
           :comment-id 102 :comment-link "L" :pending t))
  "A note posted to the fake host as a draft that waits.")

(defconst pr-review-verdict-test--copied
  '(:id 3 :origin general :instruction "Three."
    :sent (:batch 2 :number 1 :target copied :target-title "copied"))
  "A note copied as Markdown.")

(describe "pr-review-verdict-default"
  (it "is Approve when no note of the review was posted"
    (expect (pr-review-verdict-default nil) :to-equal "Approve")
    (expect (pr-review-verdict-default
             (list '(:id 4 :origin general :instruction "Unsent.")
                   pr-review-verdict-test--copied))
            :to-equal "Approve"))

  (it "is Request changes when a note of the review was posted, a draft or not"
    (expect (pr-review-verdict-default (list pr-review-verdict-test--posted))
            :to-equal "Request changes")
    (expect (pr-review-verdict-default (list pr-review-verdict-test--draft))
            :to-equal "Request changes")))

(defconst pr-review-verdict-test--github-like
  '((:verdict approve :label "Approve" :report "approved")
    (:verdict comment :label "Comment" :report "commented")
    (:verdict close :label "Close" :report "closed" :confirm "Close #%s? "))
  "Verdicts of a host that offers Comment.")

(describe "pr-review-verdict-choices"
  (it "lists the host's verdicts in its order, then No verdict"
    (expect (pr-review-verdict-choices pr-review-verdict-test--github-like)
            :to-equal '(("Approve" . approve) ("Comment" . comment) ("Close" . close)
                        ("No verdict" . none))))

  (it "lists Bitbucket's verdicts, with Decline as close"
    (expect (pr-review-verdict-choices (pr-review-host-verdicts 'bitbucket))
            :to-equal '(("Approve" . approve) ("Request changes" . request-changes)
                        ("Decline" . close) ("No verdict" . none)))))

(describe "pr-review-verdict-report"
  (it "is the host's report of the verdict"
    (expect (pr-review-verdict-report pr-review-verdict-test--github-like 'comment)
            :to-equal "commented")
    (expect (mapcar (lambda (verdict)
                      (pr-review-verdict-report (pr-review-host-verdicts 'bitbucket) verdict))
                    '(approve request-changes close))
            :to-equal '("approved" "changes requested" "declined"))))

(describe "The Bitbucket verdicts"
  (it "ask before Decline, which Bitbucket cannot undo"
    (expect (plist-get (nth 2 (pr-review-host-verdicts 'bitbucket)) :confirm)
            :to-equal "Decline #%s? Bitbucket cannot reopen a declined pull request. ")
    (expect (length (seq-filter (lambda (verdict) (plist-get verdict :confirm))
                                (pr-review-host-verdicts 'bitbucket)))
            :to-equal 1)))

(describe "pr-review-verdict-waiting-drafts"
  (it "counts the posted notes whose comment is still a draft"
    (expect (pr-review-verdict-waiting-drafts
             (list pr-review-verdict-test--posted pr-review-verdict-test--draft
                   pr-review-verdict-test--copied
                   (plist-put (copy-sequence pr-review-verdict-test--draft) :id 5)))
            :to-equal 2)
    (expect (pr-review-verdict-waiting-drafts (list pr-review-verdict-test--posted))
            :to-equal 0))

  (it "is the host's count when the host can tell, whatever the sent marks say"
    (expect (pr-review-verdict-waiting-drafts (list pr-review-verdict-test--draft) 0)
            :to-equal 0)
    (expect (pr-review-verdict-waiting-drafts (list pr-review-verdict-test--posted) 4)
            :to-equal 4)
    (expect (pr-review-verdict-waiting-drafts (list pr-review-verdict-test--draft) nil)
            :to-equal 1)))

(defun pr-review-verdict-test--open (fixture &rest fields)
  "Open FIXTURE's review as a peer review on the fake host; return its worktree.
FIELDS go to `pr-review-fake-host-setup'."
  (apply #'pr-review-fake-host-setup fixture fields)
  (let* ((worktree (pr-review-status-fixture-open fixture))
         (file (pr-review-git-state-file worktree)))
    (pr-review-git-write-state file (thread-first (pr-review-git-read-state file)
                                                  (plist-put :host 'fake)
                                                  (plist-put :kind 'peer)))
    worktree))

(defun pr-review-verdict-test--set-state (worktree key value)
  "Set KEY of `pr-review.eld' of WORKTREE to VALUE."
  (let ((file (pr-review-git-state-file worktree)))
    (pr-review-git-write-state file (plist-put (pr-review-git-read-state file) key value))))

(defun pr-review-verdict-test--add (worktree note)
  "Store NOTE in WORKTREE's review, with its :sent mark if it has one."
  (let ((git-dir (pr-review-git-dir worktree)))
    (pr-review-notes-add git-dir (map-delete (copy-sequence note) :sent))
    (when-let* ((sent (plist-get note :sent)))
      (pr-review-notes-mark-one-sent
       git-dir (plist-get (car (last (plist-get (pr-review-notes-read git-dir) :notes))) :id)
       sent))))

(defun pr-review-verdict-test--notes (worktree)
  "Return the notes of WORKTREE's review."
  (plist-get (pr-review-notes-read (pr-review-git-dir worktree)) :notes))

(defun pr-review-verdict-test--pending (worktree)
  "Return (ID . PENDING) of each note of WORKTREE's review."
  (mapcar (lambda (note)
            (cons (plist-get note :id) (plist-get (plist-get note :sent) :pending)))
          (pr-review-verdict-test--notes worktree)))

(defun pr-review-verdict-test--run (worktree)
  "Run `pr-review-verdict' from the status buffer of WORKTREE."
  (pr-review-status-fixture-show worktree)
  (call-interactively #'pr-review-verdict))

(describe "The verdict of a peer review, on the fake host"
  :var (fixture worktree messages prompts answers confirm)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          messages nil
          prompts nil
          answers nil
          confirm t)
    (spy-on 'message :and-call-fake
            (lambda (format &rest args)
              (when format (push (apply #'format-message format args) messages))))
    (spy-on 'completing-read :and-call-fake
            (lambda (prompt collection &rest args)
              (push (list prompt collection (nth 4 args)) prompts)
              (or (pop answers) (nth 4 args))))
    (spy-on 'yes-or-no-p :and-call-fake (lambda (&rest _) confirm))
    (spy-on 'browse-url))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "offers the four choices, Approve by default when nothing was posted"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture))
      (pr-review-verdict-test--run worktree)
      (expect prompts
              :to-equal '(("Verdict on #1 (default Approve): "
                           ("Approve" "Request changes" "Decline" "No verdict")
                           "Approve")))
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(approve))
      (expect (car messages) :to-equal "#1 approved")))

  (it "requests changes by default when a note was posted"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture))
      (pr-review-verdict-test--add worktree pr-review-verdict-test--posted)
      (pr-review-verdict-test--run worktree)
      (expect (nth 2 (car prompts)) :to-equal "Request changes")
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(request-changes))
      (expect (car messages) :to-equal "#1 changes requested")))

  (it "declines after a yes to the question"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture)
            answers '("Decline"))
      (pr-review-verdict-test--run worktree)
      (expect 'yes-or-no-p :to-have-been-called-with
              "Decline #1? Fake cannot reopen a declined pull request. ")
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(close))
      (expect (car messages) :to-equal "#1 declined")))

  (it "does not decline after a no"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture)
            answers '("Decline")
            confirm nil)
      (pr-review-verdict-test--run worktree)
      (expect (plist-get pr-review-fake-host :verdicts) :to-be nil)))

  (it "calls nothing for No verdict"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture)
            answers '("No verdict"))
      (pr-review-verdict-test--run worktree)
      (expect (plist-get pr-review-fake-host :verdicts) :to-be nil)
      (expect 'yes-or-no-p :not :to-have-been-called)))

  (it "gives a user-error with the host's message when the verdict fails"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture :fail '(verdict)))
      (expect (pr-review-verdict-test--run worktree)
              :to-throw 'user-error
              '("#1: verdict failed on the fake host: fake verdict failed"))
      (expect (plist-get pr-review-fake-host :verdicts) :to-be nil)))

  (it "gives a user-error with the host's message when counting the drafts fails"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open
                      fixture :capabilities '(:publish-drafts t) :fail '(waiting-drafts)))
      (expect (pr-review-verdict-test--run worktree)
              :to-throw 'user-error
              '("#1: Fake request failed on the fake host: fake waiting-drafts failed"))
      (expect prompts :to-be nil)
      (expect (plist-get pr-review-fake-host :verdicts) :to-be nil)))

  (it "offers the browser first when drafts are waiting, and opens it by default"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture))
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (pr-review-verdict-test--run worktree)
      (expect prompts
              :to-equal
              `((,(concat "3 draft comments are waiting. Fake publishes them only with"
                          " Finish review in the browser."
                          " What now (default Open the pull request in the browser): ")
                 ("Open the pull request in the browser" "Give the verdict from Emacs anyway"
                  "No verdict")
                 "Open the pull request in the browser")))
      (expect 'browse-url :to-have-been-called-with "fake:fixture/repo/1")
      (expect (plist-get pr-review-fake-host :verdicts) :to-be nil)))

  (it "gives the verdict anyway when asked, and ends at No verdict"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture)
            answers '("Give the verdict from Emacs anyway"))
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (pr-review-verdict-test--run worktree)
      (expect (car (nth 1 prompts)) :to-match "\\`1 draft comment is waiting\\. ")
      (expect (nth 2 (car prompts)) :to-equal "Request changes")
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(request-changes))
      (setq prompts nil answers '("No verdict"))
      (pr-review-verdict-test--run worktree)
      (expect (length prompts) :to-equal 1)
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(request-changes))
      (expect 'browse-url :not :to-have-been-called)))

  (it "skips the drafts step for a host that publishes drafts with the verdict"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open
                      fixture :capabilities '(:publish-drafts t)))
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (pr-review-verdict-test--run worktree)
      (expect (length prompts) :to-equal 1)
      (expect (caar prompts) :to-match "\\`Verdict on #1")))

  (it "returns the outcome of the flow from the drafts step on, for the finish"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture))
      (let ((review (list :git-dir (pr-review-git-dir worktree) :worktree worktree)))
        (expect (pr-review-verdict-flow review) :to-be 'approve)
        (setq answers '("No verdict"))
        (expect (pr-review-verdict-flow review) :to-be 'none)
        (setq answers '("Decline") confirm nil)
        (expect (pr-review-verdict-flow review) :to-be 'none)
        (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
        (expect (pr-review-verdict-flow review) :to-be 'browser))))

  (it "offers Comment only on a host that lists it, and publishes the drafts with it"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open
                      fixture :capabilities '(:publish-drafts t :drafts-block-publishing t)
                      :offered-verdicts pr-review-verdict-test--github-like
                      :waiting-drafts 2)
            answers '("Comment"))
      (pr-review-verdict-test--run worktree)
      (expect (cadr (car prompts))
              :to-equal '("Approve" "Comment" "Close" "No verdict"))
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(comment))
      (expect (car messages) :to-equal "#1 commented")))

  (it "refuses Comment when no draft comment waits, and calls nothing"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open
                      fixture :capabilities '(:publish-drafts t :drafts-block-publishing t)
                      :offered-verdicts pr-review-verdict-test--github-like
                      :waiting-drafts 0)
            answers '("Comment"))
      ;; The notes say one draft waits; the host's count wins.
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (expect (pr-review-verdict-test--run worktree)
              :to-throw 'user-error '("No draft comments to publish"))
      (expect (plist-get pr-review-fake-host :verdicts) :to-be nil)))

  (it "marks the waiting drafts published after a verdict that publishes them"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open
                      fixture :capabilities '(:publish-drafts t)
                      :offered-verdicts pr-review-verdict-test--github-like)
            answers '("Approve"))
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (pr-review-verdict-test--add worktree pr-review-verdict-test--posted)
      (pr-review-verdict-test--run worktree)
      (expect (pr-review-verdict-test--pending worktree) :to-equal '((1 . nil) (2 . nil)))
      (expect (plist-get (plist-get (car (pr-review-verdict-test--notes worktree)) :sent)
                         :comment-id)
              :to-equal 102)))

  (it "keeps the drafts waiting after Close, and on a host that does not publish them"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open
                      fixture :capabilities '(:publish-drafts t)
                      :offered-verdicts pr-review-verdict-test--github-like)
            answers '("Close"))
      (pr-review-verdict-test--add worktree pr-review-verdict-test--draft)
      (pr-review-verdict-test--run worktree)
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(close))
      (expect (pr-review-verdict-test--pending worktree) :to-equal '((1 . t)))
      (setq pr-review-fake-host (plist-put pr-review-fake-host :capabilities nil)
            pr-review-fake-host (plist-put pr-review-fake-host :offered-verdicts nil)
            answers '("Give the verdict from Emacs anyway" "Approve"))
      (pr-review-verdict-test--run worktree)
      (expect (plist-get pr-review-fake-host :verdicts) :to-equal '(close approve))
      (expect (pr-review-verdict-test--pending worktree) :to-equal '((1 . t)))))

  (it "warns that the drafts stay hidden on No verdict, and goes on"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open
                      fixture :capabilities '(:publish-drafts t) :waiting-drafts 3)
            answers '("No verdict"))
      (expect (pr-review-verdict-test--run worktree) :to-be 'none)
      (expect (car messages) :to-equal "3 draft comments stay visible only to you")
      (setq pr-review-fake-host (plist-put pr-review-fake-host :waiting-drafts 1)
            answers '("No verdict"))
      (pr-review-verdict-test--run worktree)
      (expect (car messages) :to-equal "1 draft comment stays visible only to you")
      (setq pr-review-fake-host (plist-put pr-review-fake-host :waiting-drafts 0)
            answers '("No verdict"))
      (pr-review-verdict-test--run worktree)
      (expect (car messages) :to-equal "#1: no verdict")))

  (it "refuses in an agent review"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture))
      (pr-review-verdict-test--set-state worktree :kind 'agent)
      (expect (pr-review-verdict-test--run worktree)
              :to-throw 'user-error '("Verdicts are for peer reviews"))
      (expect prompts :to-be nil)))

  (it "refuses for a merged or closed pull request, in the host's words"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-verdict-test--open fixture))
      (pr-review-verdict-test--set-state worktree :state 'merged)
      (expect (pr-review-verdict-test--run worktree)
              :to-throw 'user-error '("#1 is merged: no verdict"))
      (pr-review-verdict-test--set-state worktree :state 'closed)
      (expect (pr-review-verdict-test--run worktree)
              :to-throw 'user-error '("#1 is closed: no verdict"))
      (pr-review-verdict-test--set-state worktree :host 'bitbucket)
      (expect (pr-review-verdict-test--run worktree)
              :to-throw 'user-error '("#1 is declined: no verdict"))
      (expect prompts :to-be nil)
      (expect (plist-get pr-review-fake-host :verdicts) :to-be nil))))

(describe "The V key of the menu"
  :var (fixture worktree)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)))
  (after-each
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "shows only in a peer review"
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (let ((default-directory (file-name-as-directory worktree)))
        (expect (pr-review-verdict-test--menu-keys) :not :to-contain "V")
        (pr-review-verdict-test--set-state worktree :kind 'peer)
        (expect (pr-review-verdict-test--menu-keys) :to-contain "V")
        (expect (plist-get (cdr (transient-get-suffix 'pr-review-menu "V")) :command)
                :to-be 'pr-review-verdict)))))

(defun pr-review-verdict-test--menu-keys ()
  "Return the keys of the suffixes of `pr-review-menu' that show here."
  (let ((transient--prefix (transient--init-prefix 'pr-review-menu)))
    (mapcar (lambda (suffix) (oref suffix key))
            (seq-remove (lambda (suffix) (oref suffix inactive))
                        (transient--flatten-suffixes
                         (transient--init-suffixes 'pr-review-menu))))))

(describe "The Bitbucket verdict"
  (it "posts to approve, request-changes or decline of the pull request, decline for close"
    (spy-on 'pr-review-bitbucket--api :and-return-value '((state . "OPEN")))
    (pr-review-host-verdict 'bitbucket "ws" "repo" 7 "f985999" 'approve)
    (pr-review-host-verdict 'bitbucket "ws" "repo" 7 "f985999" 'request-changes)
    (pr-review-host-verdict 'bitbucket "ws" "repo" 7 "f985999" 'close)
    (expect (spy-calls-all-args 'pr-review-bitbucket--api)
            :to-equal '(("/repositories/ws/repo/pullrequests/7/approve" nil "POST")
                        ("/repositories/ws/repo/pullrequests/7/request-changes" nil "POST")
                        ("/repositories/ws/repo/pullrequests/7/decline" nil "POST"))))

  (it "refuses the verdict comment, and calls nothing"
    (spy-on 'pr-review-bitbucket--api)
    (expect (pr-review-host-verdict 'bitbucket "ws" "repo" 7 "f985999" 'comment)
            :to-throw 'error '("Bitbucket has no verdict comment"))
    (expect 'pr-review-bitbucket--api :not :to-have-been-called))

  (it "cannot tell how many drafts wait"
    (spy-on 'pr-review-bitbucket--api)
    (expect (pr-review-host-waiting-drafts 'bitbucket "ws" "repo" 7) :to-be nil)
    (expect 'pr-review-bitbucket--api :not :to-have-been-called))

  (it "cannot publish drafts"
    (expect (pr-review-host-capabilities 'bitbucket)
            :to-equal '(:publish-drafts nil :drafts-block-publishing nil))))

(provide 'pr-review-verdict-test)
;;; pr-review-verdict-test.el ends here
