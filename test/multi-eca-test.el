;;; multi-eca-test.el --- Tests for multi-eca -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT tests for the pure pieces of `multi-eca': tool call labels,
;; elapsed-time labels, status styles, attention predicates, tool call
;; tracking and chat line rendering.

;;; Code:

(require 'ert)
(require 'multi-eca)

(defun multi-eca-test--second-line (entry)
  "Return the second line `multi-eca--render-chat' inserts for ENTRY."
  (with-temp-buffer
    (multi-eca--render-chat entry)
    (goto-char (point-min))
    (forward-line 1)
    (buffer-substring-no-properties (line-beginning-position) (line-end-position))))

;;;; Tool call labels

(ert-deftest multi-eca-test-tool-call-label-file-change ()
  "A file edit reads as the file name with its added and removed lines."
  (should (equal (multi-eca--tool-call-label
                  '(:name "edit_file"
                    :summary "Editing foo.clj"
                    :details (:type "fileChange" :path "/tmp/src/foo.clj"
                              :linesAdded 12 :linesRemoved 3)))
                 "foo.clj +12 -3")))

(ert-deftest multi-eca-test-tool-call-label-file-change-missing-counts ()
  "A file edit without line counts reads as +0 -0."
  (should (equal (multi-eca--tool-call-label
                  '(:name "write_file"
                    :details (:type "fileChange" :path "/tmp/src/foo.clj")))
                 "foo.clj +0 -0")))

(ert-deftest multi-eca-test-tool-call-label-summary ()
  "A summary is collapsed to a single line."
  (should (equal (multi-eca--tool-call-label
                  '(:name "read_file"
                    :summary "  Reading   eca-chat.el\n (6815-6861) "))
                 "Reading eca-chat.el (6815-6861)")))

(ert-deftest multi-eca-test-tool-call-label-name ()
  "Without a summary the tool name is used."
  (should (equal (multi-eca--tool-call-label '(:name "ctx_execute" :summary nil))
                 "ctx_execute")))

(ert-deftest multi-eca-test-tool-call-label-nothing ()
  "Without details, summary or name there is no label."
  (should-not (multi-eca--tool-call-label '(:id "1" :type "toolCallRun"))))

;;;; Elapsed labels

(ert-deftest multi-eca-test-elapsed-label-nil ()
  "A chat that never ran a prompt has no elapsed label."
  (should-not (multi-eca--elapsed-label 'running nil))
  (should-not (multi-eca--elapsed-label 'idle nil)))

(ert-deftest multi-eca-test-elapsed-label-in-progress ()
  "A chat in progress shows the time so far without the ellipsis."
  (should (equal (multi-eca--elapsed-label 'running "2m 14s…") "2m 14s"))
  (should (equal (multi-eca--elapsed-label 'approval "12s…") "12s")))

(ert-deftest multi-eca-test-elapsed-label-finished ()
  "A finished chat shows how long its last turn took."
  (should (equal (multi-eca--elapsed-label 'unread "3m") "took 3m"))
  (should (equal (multi-eca--elapsed-label 'idle "3m") "took 3m")))

;;;; Status styles

(ert-deftest multi-eca-test-status-style ()
  "Approval, question and unread chats get their own word and face."
  (should (equal (cdr (multi-eca--status-style 'approval))
                 '("needs approval" multi-eca-chat-attention)))
  (should (equal (cdr (multi-eca--status-style 'question))
                 '("has a question" multi-eca-chat-attention)))
  (should (equal (cdr (multi-eca--status-style 'unread))
                 '("unread" multi-eca-chat-unread))))

;;;; Attention lines

(ert-deftest multi-eca-test-attention-line-p ()
  "Chats waiting on the user or unread are attention lines."
  (dolist (status '(approval question unread))
    (should (multi-eca--attention-line-p (list :type 'chat :status status))))
  (dolist (status '(running idle))
    (should-not (multi-eca--attention-line-p (list :type 'chat :status status))))
  (dolist (status '(approval question unread))
    (should-not (multi-eca--attention-line-p (list :type 'group :status status)))))

;;;; Tool call tracking

(ert-deftest multi-eca-test-tool-call-tracking ()
  "Tool calls are tracked newest first and scoped to the current turn."
  (let ((multi-eca-buffer-name " *multi-eca-test-absent*"))
    (with-temp-buffer
      (setq-local eca-chat--prompt-start-time (current-time))
      (should-not (multi-eca--chat-activity (current-buffer)))
      (multi-eca--on-tool-call nil '(:type "toolCallRun" :id "a" :summary "Reading a"))
      (should (equal (multi-eca--chat-activity (current-buffer)) "Reading a"))
      (multi-eca--on-tool-call nil '(:type "toolCallRun" :id "b" :summary "Reading b"))
      (should (equal (multi-eca--chat-activity (current-buffer)) "Reading b"))
      ;; The same call starting to run is not recorded twice.
      (multi-eca--on-tool-call nil '(:type "toolCallRunning" :id "b" :summary "Reading b"))
      (should (equal (mapcar #'car multi-eca--tool-calls) '("b" "a")))
      (multi-eca--on-tool-call nil '(:type "toolCalled" :id "b" :summary "Reading b"))
      (should (equal (multi-eca--chat-activity (current-buffer)) "Reading a"))
      ;; A new turn hides the calls left over from the previous one...
      (setq-local eca-chat--prompt-start-time (current-time))
      (should-not (multi-eca--chat-activity (current-buffer)))
      (should (equal (mapcar #'car multi-eca--tool-calls) '("a")))
      ;; ...and its first call prunes them.
      (multi-eca--on-tool-call nil '(:type "toolCallRun" :id "c" :name "ctx_execute"))
      (should (equal (multi-eca--chat-activity (current-buffer)) "ctx_execute"))
      (should (equal (mapcar #'car multi-eca--tool-calls) '("c")))
      (multi-eca--on-tool-call nil '(:type "toolCallRejected" :id "c"))
      (should-not multi-eca--tool-calls))))

;;;; Rendering

(ert-deftest multi-eca-test-render-chat-in-progress ()
  "A running chat shows its elapsed time, tool call and detail."
  (should (equal (multi-eca-test--second-line
                  '(:type chat :title "T" :status running :elapsed "2m 14s…"
                    :activity "foo.clj +1 -0" :detail "model"))
                 "    working · 2m 14s · foo.clj +1 -0 · model")))

(ert-deftest multi-eca-test-render-chat-idle ()
  "An idle chat shows how long its last turn took, without tool call."
  (should (equal (multi-eca-test--second-line
                  '(:type chat :title "T" :status idle :elapsed "3m"
                    :activity "foo.clj +1 -0" :detail "model"))
                 "    idle · took 3m · model")))

(provide 'multi-eca-test)
;;; multi-eca-test.el ends here
