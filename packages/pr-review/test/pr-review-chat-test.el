;;; pr-review-chat-test.el --- Tests of the target chat -*- lexical-binding: t; -*-

;;; Commentary:

;; The chat list (pure), and sending a batch to the target chat through
;; ECA's compose buffer on a fixture review.  Eask installs MELPA eca, which
;; has no `eca-chat-compose-sent-functions' until the eca-emacs PR merges:
;; the specs bind it themselves for "hook bound", and leave it unbound for
;; the Copy as Markdown fallback.

;;; Code:

(require 'buttercup)
(require 'pr-review)

(defconst pr-review-chat-test--link "https://bitbucket.org/ws/kapital/pull-requests/14593"
  "The pull request link of the pure specs.")

(defun pr-review-chat-test--record (id &rest fields)
  "Return a chat record with ID and FIELDS over neutral defaults."
  (append (list :id id) fields
          (list :title "Other work" :text "" :status 'idle :session "kapital"
                :time 0 :owner nil)))

(defun pr-review-chat-test--ids (records)
  "Return the ids of RECORDS."
  (mapcar (lambda (record) (plist-get record :id)) records))

(describe "Matching a chat to the pull request"
  (it "matches when the title has the Jira key and the text has the link"
    (expect (pr-review-chat-match-p
             (pr-review-chat-test--record
              "a" :title "CHM-513 report currencies"
              :text (concat "Created " pr-review-chat-test--link " for you"))
             "CHM-513" pr-review-chat-test--link)
            :to-be-truthy))

  (it "does not match on the Jira key alone, nor on the link alone"
    (expect (pr-review-chat-match-p
             (pr-review-chat-test--record "a" :title "CHM-513 report currencies")
             "CHM-513" pr-review-chat-test--link)
            :not :to-be-truthy)
    (expect (pr-review-chat-match-p
             (pr-review-chat-test--record "a" :title "Handoff"
                                          :text pr-review-chat-test--link)
             "CHM-513" pr-review-chat-test--link)
            :not :to-be-truthy))

  (it "matches the link with a path, a query or a fragment after it, either side"
    (dolist (text (list (concat pr-review-chat-test--link "/diff")
                        (concat pr-review-chat-test--link "?tab=diff")
                        (concat "see " pr-review-chat-test--link "#comment-1 there")))
      (expect (pr-review-chat-match-p
               (pr-review-chat-test--record "a" :title "CHM-513 work" :text text)
               "CHM-513" pr-review-chat-test--link)
              :to-be-truthy))
    (expect (pr-review-chat-match-p
             (pr-review-chat-test--record "a" :title "CHM-513 work"
                                          :text pr-review-chat-test--link)
             "CHM-513" (concat pr-review-chat-test--link "/diff?x=1#y"))
            :to-be-truthy))

  (it "does not match the link of another pull request whose id starts the same"
    (expect (pr-review-chat-match-p
             (pr-review-chat-test--record
              "a" :title "CHM-513 work" :text (concat pr-review-chat-test--link "0"))
             "CHM-513" pr-review-chat-test--link)
            :not :to-be-truthy))

  (it "never matches when the source branch has no Jira key"
    (expect (pr-review-chat-match-p
             (pr-review-chat-test--record "a" :title "fix things"
                                          :text pr-review-chat-test--link)
             nil pr-review-chat-test--link)
            :not :to-be-truthy)))

(describe "The order of the chat list"
  (it "puts the target chat, then matches, then the clone's session, then the rest"
    (let ((records
           (list (pr-review-chat-test--record "other" :session "infra" :time 9)
                 (pr-review-chat-test--record "owner" :owner t :time 8)
                 (pr-review-chat-test--record
                  "match" :title "CHM-513 work" :text pr-review-chat-test--link :time 1)
                 (pr-review-chat-test--record "target" :owner t :time 0))))
      (expect (pr-review-chat-test--ids
               (pr-review-chat-order records "target" "CHM-513" pr-review-chat-test--link))
              :to-equal '("target" "match" "owner" "other"))))

  (it "puts the newest chat first within a group, so a fork's newer match leads"
    (let ((records
           (list (pr-review-chat-test--record
                  "old" :title "CHM-513 work" :text pr-review-chat-test--link :time 1)
                 (pr-review-chat-test--record
                  "fork" :title "CHM-513 work (fork)" :text pr-review-chat-test--link :time 5)
                 (pr-review-chat-test--record "o1" :owner t :time 2)
                 (pr-review-chat-test--record "o2" :owner t :time 3))))
      (expect (pr-review-chat-test--ids
               (pr-review-chat-order records nil "CHM-513" pr-review-chat-test--link))
              :to-equal '("fork" "old" "o2" "o1"))))

  (it "lists a matching target chat once, as the target"
    (let ((records (list (pr-review-chat-test--record
                          "t" :title "CHM-513" :text pr-review-chat-test--link))))
      (expect (pr-review-chat-test--ids
               (pr-review-chat-order records "t" "CHM-513" pr-review-chat-test--link))
              :to-equal '("t")))))

(describe "The entries of the chat list"
  (it "read title · session · status, with Copy as Markdown last"
    (let ((records (list (pr-review-chat-test--record
                          "a" :title "CHM-513 work" :session "kapital" :status 'running
                          :text pr-review-chat-test--link)
                         (pr-review-chat-test--record "b" :title "Infra" :session "infra"))))
      (expect (mapcar #'car (pr-review-chat-choices records nil "CHM-513"
                                                    pr-review-chat-test--link t))
              :to-equal '("CHM-513 work · kapital · running"
                          "Infra · infra · idle"
                          "Copy as Markdown"))
      (expect (cdar (last (pr-review-chat-choices records nil "CHM-513"
                                                  pr-review-chat-test--link t)))
              :to-be 'copy)))

  (it "leaves Copy as Markdown out when asked to"
    (expect (mapcar #'car (pr-review-chat-choices
                           (list (pr-review-chat-test--record "b" :title "Infra"))
                           nil nil pr-review-chat-test--link nil))
            :to-equal '("Infra · kapital · idle")))

  (it "tells apart two entries with the same text by the chat id"
    (expect (mapcar #'car (pr-review-chat-choices
                           (list (pr-review-chat-test--record "x" :time 2)
                                 (pr-review-chat-test--record "y" :time 1))
                           nil nil pr-review-chat-test--link nil))
            :to-equal '("Other work · kapital · idle"
                        "Other work · kapital · idle · y"))))

;;;; Sending to the target chat

(require 'eca)
(require 'pr-review-status-fixture
         (expand-file-name "pr-review-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar pr-review-chat-test--chats nil
  "The fake chat buffers of a spec.")

(defvar pr-review-chat-test--hook-saved nil
  "The value of `eca-chat-compose-sent-functions' before a spec, or `unbound'.")

(defun pr-review-chat-test--hook (bound)
  "Make `eca-chat-compose-sent-functions' BOUND or unbound for one spec."
  (setq pr-review-chat-test--hook-saved
        (if (boundp 'eca-chat-compose-sent-functions)
            (symbol-value 'eca-chat-compose-sent-functions)
          'unbound))
  (if bound
      (set-default 'eca-chat-compose-sent-functions nil)
    (makunbound 'eca-chat-compose-sent-functions)))

(defun pr-review-chat-test--restore-hook ()
  "Put back `eca-chat-compose-sent-functions' as before the spec."
  (if (eq pr-review-chat-test--hook-saved 'unbound)
      (makunbound 'eca-chat-compose-sent-functions)
    (set-default 'eca-chat-compose-sent-functions pr-review-chat-test--hook-saved)))

(defun pr-review-chat-test--chat (session-id id title &optional text)
  "Return a fake chat buffer of session SESSION-ID with chat ID and TITLE.
TEXT goes above its prompt."
  (let ((buffer (generate-new-buffer (format "*pr-review-test-chat %s*" id))))
    (with-current-buffer buffer
      (insert (or text "") "\n")
      (eca-chat--insert-prompt-string)
      (setq major-mode 'eca-chat-mode)
      (setq-local eca-chat--id id)
      (setq-local eca-chat--title title)
      (setq-local eca--session-id-cache session-id))
    (push buffer pr-review-chat-test--chats)
    buffer))

(defun pr-review-chat-test--session (id folder &rest chats)
  "Add the running fake session ID with FOLDER and CHATS, oldest chat first."
  (let ((session (make-eca--session
                  :id id :status 'started
                  :workspace-folders (list (directory-file-name folder))
                  :chats (reverse (mapcar (lambda (buffer)
                                            (cons (buffer-local-value 'eca-chat--id buffer)
                                                  buffer))
                                          chats)))))
    (setq eca--sessions (append eca--sessions (list (cons id session))))
    session))

(defun pr-review-chat-test--add-note (worktree instruction)
  "Store a whole-file note on edited.txt of WORKTREE with INSTRUCTION."
  (pr-review-notes-add (pr-review-git-dir worktree)
                       (list :origin 'file :side 'new :file "edited.txt" :old-file nil
                             :status 'modified :lines nil :code nil :diff nil
                             :instruction instruction :commit nil)))

(defun pr-review-chat-test--notes (worktree)
  "Return the stored notes of WORKTREE as (ID INSTRUCTION TARGET TITLE)."
  (mapcar (lambda (note)
            (let ((sent (plist-get note :sent)))
              (list (plist-get note :id) (plist-get note :instruction)
                    (plist-get sent :target) (plist-get sent :target-title))))
          (plist-get (pr-review-notes-read (pr-review-git-dir worktree)) :notes)))

(defun pr-review-chat-test--state (worktree)
  "Return `pr-review.eld' of WORKTREE."
  (pr-review-git-read-state (pr-review-git-state-file worktree)))

(defun pr-review-chat-test--compose-buffer ()
  "Return the live ECA compose buffer, or nil."
  (seq-find (lambda (buffer)
              (eq (buffer-local-value 'major-mode buffer) 'eca-chat-compose-mode))
            (buffer-list)))

(defun pr-review-chat-test--send ()
  "Send the compose buffer as the patched `eca-chat-compose-send' does.
It runs `eca-chat-compose-sent-functions' in the compose buffer with the
target chat and the text, then kills the buffer."
  (with-current-buffer (pr-review-chat-test--compose-buffer)
    (run-hook-with-args 'eca-chat-compose-sent-functions
                        eca-chat-compose--target-buffer (string-trim (buffer-string)))
    (setq eca-chat-compose--original-prompt nil)
    (kill-buffer)))

(describe "Sending a batch to the target chat"
  :var (fixture worktree implementing handoff other choice seen)
  (before-each
    (assume (pr-review-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (pr-review-fixture-create)
          eca--sessions nil
          pr-review-chat-test--chats nil
          choice nil
          seen nil)
    (pr-review-fixture-with-environment
      (setq worktree (pr-review-status-fixture-open fixture))
      (let ((file (pr-review-git-state-file worktree)))
        (pr-review-git-write-state
         file (plist-put (pr-review-git-read-state file) :source "CHM-513-the-pr"))))
    (let ((link (pr-review-fixture-link fixture)))
      (setq implementing (pr-review-chat-test--chat 1 "c-impl" "CHM-513 build it"
                                                    (concat "Created " link))
            handoff (pr-review-chat-test--chat 1 "c-handoff" "Handoff")
            other (pr-review-chat-test--chat 2 "c-other" "Infra work")))
    (pr-review-chat-test--session 1 (plist-get fixture :clone) implementing handoff)
    (pr-review-chat-test--session 2 (expand-file-name "infra" (plist-get fixture :root)) other)
    (with-current-buffer implementing
      (eca-chat--set-prompt "my draft"))
    (spy-on 'completing-read :and-call-fake
            (lambda (prompt collection &rest args)
              (setq seen (list :prompt prompt
                               :entries (all-completions "" collection)
                               :default (nth 4 args)))
              (or choice (nth 4 args))))
    (pr-review-chat-test--hook t))
  (after-each
    (when-let* ((compose (pr-review-chat-test--compose-buffer)))
      (kill-buffer compose))
    (mapc #'kill-buffer pr-review-chat-test--chats)
    (setq eca--sessions nil)
    (pr-review-chat-test--restore-hook)
    (pr-review-status-fixture-kill-buffers)
    (when fixture (pr-review-fixture-delete fixture)))

  (it "lists every chat, the implementing one first, and Copy as Markdown last"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      (call-interactively #'pr-review-submit)
      (expect (plist-get seen :entries)
              :to-equal '("CHM-513 build it · repo · idle"
                          "Handoff · repo · idle"
                          "Infra work · infra · idle"
                          "Copy as Markdown"))
      (expect (plist-get seen :default) :to-equal "CHM-513 build it · repo · idle")))

  (it "opens the compose buffer with the draft, then the batch, and marks on send"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      (pr-review-chat-test--add-note worktree "Second.")
      (call-interactively #'pr-review-submit)
      (let ((compose (pr-review-chat-test--compose-buffer)))
        (expect compose :to-be-truthy)
        (with-current-buffer compose
          (expect (buffer-string) :to-match "\\`my draft\n\n## Review of PR #1: ")
          (expect (buffer-string) :to-match "First\\.")
          ;; Edits in the compose buffer never reach the stored notes.
          (goto-char (point-min))
          (search-forward "First.")
          (replace-match "Edited."))
        (expect (plist-get (pr-review-chat-test--state worktree) :target-chat)
                :to-equal "c-impl")
        (expect (plist-get (pr-review-chat-test--state worktree) :target-chat-title)
                :to-equal "CHM-513 build it")
        (expect (pr-review-chat-test--notes worktree)
                :to-equal '((1 "First." nil nil) (2 "Second." nil nil)))
        ;; A note written while the compose buffer is open is not in the batch.
        (pr-review-chat-test--add-note worktree "Third.")
        (pr-review-chat-test--send)
        (expect (pr-review-chat-test--notes worktree)
                :to-equal '((1 "First." "c-impl" "CHM-513 build it")
                            (2 "Second." "c-impl" "CHM-513 build it")
                            (3 "Third." nil nil))))))

  (it "marks nothing and gives the draft back on C-c C-k"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      (call-interactively #'pr-review-submit)
      (with-current-buffer (pr-review-chat-test--compose-buffer)
        (eca-chat-compose-cancel))
      (expect (pr-review-chat-test--notes worktree) :to-equal '((1 "First." nil nil)))
      (expect (with-current-buffer implementing (eca-chat--prompt-content))
              :to-equal "my draft")))

  (it "goes straight to the compose buffer while the target chat is open"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      (setq choice "Handoff · repo · idle")
      (call-interactively #'pr-review-submit)
      (pr-review-chat-test--send)
      (setq seen nil)
      (pr-review-chat-test--add-note worktree "Second.")
      (call-interactively #'pr-review-submit)
      (expect seen :not :to-be-truthy)
      (expect (buffer-local-value 'eca-chat-compose--target-buffer
                                  (pr-review-chat-test--compose-buffer))
              :to-be handoff)))

  (it "shows the list again when the target chat is closed, the old target gone"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      (setq choice "Handoff · repo · idle")
      (call-interactively #'pr-review-submit)
      (pr-review-chat-test--send)
      (kill-buffer handoff)
      (setq seen nil choice nil)
      (pr-review-chat-test--add-note worktree "Second.")
      (call-interactively #'pr-review-submit)
      (expect (car (plist-get seen :entries)) :to-equal "CHM-513 build it · repo · idle")))

  (it "copies the batch for the Copy as Markdown entry"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      (setq choice "Copy as Markdown")
      (call-interactively #'pr-review-submit)
      (expect (pr-review-chat-test--compose-buffer) :not :to-be-truthy)
      (expect (current-kill 0) :to-match "First\\.")
      (expect (pr-review-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "copies at once, without a list, when no ECA session runs"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (setq eca--sessions nil)
      (pr-review-chat-test--add-note worktree "First.")
      (call-interactively #'pr-review-submit)
      (expect 'completing-read :not :to-have-been-called)
      (expect (pr-review-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "copies at once when ECA has no eca-chat-compose-sent-functions"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (makunbound 'eca-chat-compose-sent-functions)
      (pr-review-chat-test--add-note worktree "First.")
      (call-interactively #'pr-review-submit)
      (expect 'completing-read :not :to-have-been-called)
      (expect (pr-review-chat-test--compose-buffer) :not :to-be-truthy)
      (expect (pr-review-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "copies at once when an ECA internal changed"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      (cl-letf (((symbol-function 'eca--session-remove-workspace-folder) (lambda (_s) nil)))
        (call-interactively #'pr-review-submit))
      (expect 'completing-read :not :to-have-been-called)
      (expect (pr-review-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "attaches the review to a chosen chat without sending, the list without Copy"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      ;; Attach works before the eca-emacs PR lands.
      (makunbound 'eca-chat-compose-sent-functions)
      (setq choice "Handoff · repo · idle")
      (call-interactively #'pr-review-attach-chat)
      (expect (member "Copy as Markdown" (plist-get seen :entries)) :not :to-be-truthy)
      (expect (plist-get (pr-review-chat-test--state worktree) :target-chat)
              :to-equal "c-handoff")
      (expect (plist-get (pr-review-chat-test--state worktree) :target-chat-title)
              :to-equal "Handoff")
      (expect (pr-review-chat-test--compose-buffer) :not :to-be-truthy)
      (expect (pr-review-chat-test--notes worktree) :to-equal '((1 "First." nil nil)))))

  (it "attach first offers to complete or undo an interrupted refresh"
    (pr-review-fixture-with-environment
      (pr-review-status-fixture-show worktree)
      (spy-on 'pr-review-check-interrupted)
      (call-interactively #'pr-review-attach-chat)
      (expect 'pr-review-check-interrupted :to-have-been-called-with
              (file-name-as-directory worktree))))

  (it "leaves the review in place after finish's Submit first, the notes sent on send"
    (pr-review-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (pr-review-status-fixture-show worktree)
      (pr-review-chat-test--add-note worktree "First.")
      ;; completing-read takes the defaults: Submit first, then the
      ;; implementing chat.
      (expect (call-interactively #'pr-review-finish) :to-be nil)
      (expect (pr-review-chat-test--compose-buffer) :to-be-truthy)
      (expect (pr-review-chat-test--notes worktree) :to-equal '((1 "First." nil nil)))
      (expect (file-directory-p worktree) :to-be-truthy)
      (pr-review-chat-test--send)
      (expect (pr-review-chat-test--notes worktree)
              :to-equal '((1 "First." "c-impl" "CHM-513 build it")))
      (expect (file-directory-p worktree) :to-be-truthy)
      (expect (let ((default-directory worktree)) (magit-get-mode-buffer 'magit-status-mode))
              :to-be-truthy)))

  (it "is a in the Review group of the menu"
    (expect (plist-get (cdr (transient-get-suffix 'pr-review-menu "a")) :command)
            :to-be 'pr-review-attach-chat)))

(describe "The ECA internals"
  (it "are listed with what they must be"
    (expect (seq-filter (lambda (entry) (eq (car entry) 'eca)) pr-review-magit-internals)
            :to-equal '((eca eca-chat-compose-sent-functions variable)
                        (eca eca--sessions variable)
                        (eca eca-chat--id variable)
                        (eca eca--session-workspace-folders (1 . 1))
                        (eca eca--session-remove-workspace-folder (2 . 2)))))

  (it "are as expected in this ECA, the hook only once eca-emacs has it"
    (dolist (entry (seq-filter (lambda (entry) (eq (car entry) 'eca))
                               pr-review-magit-internals))
      (unless (eq (nth 1 entry) 'eca-chat-compose-sent-functions)
        (expect (cons (nth 1 entry) (pr-review-magit-internal-ok-p entry))
                :to-equal (cons (nth 1 entry) t))))))

(provide 'pr-review-chat-test)
;;; pr-review-chat-test.el ends here
