;;; multi-eca-test.el --- Tests for multi-eca -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT tests for `multi-eca': tool call labels, elapsed-time labels,
;; status styles, attention predicates, the manual unread mark, tool
;; call tracking, line layout, chat and group rendering, and the header
;; and mode line strings.

;;; Code:

(require 'ert)
(require 'multi-eca)

(defun multi-eca-test--lines (text)
  "Return the lines of TEXT without their text properties.
The newline ending the last line does not start another line."
  (split-string (string-remove-suffix "\n" (substring-no-properties text)) "\n"))

(defun multi-eca-test--faces (needle text)
  "Return the distinct `face' values over the first NEEDLE in TEXT."
  (let ((start (string-search needle text)))
    (seq-uniq (mapcar (lambda (index) (get-text-property index 'face text))
                      (number-sequence start (+ start (length needle) -1))))))

(defun multi-eca-test--newline-heights (text)
  "Return the `line-height' value of every newline in TEXT, in order."
  (mapcar (lambda (index) (get-text-property index 'line-height text))
          (seq-positions text ?\n)))

(defun multi-eca-test--chat-lines (entry)
  "Return the lines `multi-eca--render-chat' inserts for ENTRY, 64 wide.
The lines keep their text properties and come without their newlines.
Fail unless the chat takes exactly two lines."
  (with-temp-buffer
    (multi-eca--render-chat entry 64)
    (should (= 2 (count-lines (point-min) (point-max))))
    (should (eq (char-before (point-max)) ?\n))
    (split-string (buffer-substring (point-min) (1- (point-max))) "\n")))

(defun multi-eca-test--chat-line (entry)
  "Return the first line `multi-eca--render-chat' inserts for ENTRY.
See `multi-eca-test--chat-lines'."
  (car (multi-eca-test--chat-lines entry)))

(defun multi-eca-test--chat-activity-line (entry)
  "Return the second line `multi-eca--render-chat' inserts for ENTRY.
See `multi-eca-test--chat-lines'."
  (cadr (multi-eca-test--chat-lines entry)))

(defun multi-eca-test--render (entries &optional collapsed-key)
  "Return the text `multi-eca--render' inserts for ENTRIES, 64 wide.
The group with COLLAPSED-KEY, when given, is collapsed.  The fold
state is bound for the call only, so it is restored afterwards."
  (let ((multi-eca--collapsed (make-hash-table :test #'equal)))
    (when collapsed-key
      (puthash collapsed-key t multi-eca--collapsed))
    (with-temp-buffer
      (multi-eca--render entries 64)
      (buffer-string))))

(defconst multi-eca-test--two-groups
  '((:type group :name "kapital" :group-key "k" :status started)
    (:type chat :title "A" :status idle :group-key "k")
    (:type chat :title "B" :status idle :group-key "k")
    (:type group :name "emacs" :group-key "e" :status started)
    (:type chat :title "C" :status idle :group-key "e"))
  "Entries of two started groups with two chats and one chat.")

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
  (should-not (multi-eca--elapsed-label nil))
  (should-not (multi-eca--elapsed-label "")))

(ert-deftest multi-eca-test-elapsed-label ()
  "The elapsed label is the time without its trailing ellipsis."
  (should (equal (multi-eca--elapsed-label "2m 14s…") "2m 14s"))
  (should (equal (multi-eca--elapsed-label "3m") "3m")))

;;;; Status styles

(ert-deftest multi-eca-test-status-style ()
  "Every status has its glyph and face; waiting ones also a verb."
  (should (equal (multi-eca--status-style 'approval)
                 '("◉" multi-eca-chat-attention "approve")))
  (should (equal (multi-eca--status-style 'question)
                 '("◉" multi-eca-chat-attention "answer")))
  (should (equal (multi-eca--status-style 'running)
                 '("●" multi-eca-chat-running nil)))
  (should (equal (multi-eca--status-style 'unread)
                 '("●" multi-eca-chat-unread nil)))
  (should (equal (multi-eca--status-style 'idle)
                 '("○" multi-eca-chat-idle nil))))

;;;; Percentages

(ert-deftest multi-eca-test-percent ()
  "A part of a total reads as an integer percentage."
  (should (equal (multi-eca--percent 293845 1000000) 29)))

(ert-deftest multi-eca-test-percent-missing ()
  "Without a part or a usable total there is no percentage."
  (should-not (multi-eca--percent nil 1000000))
  (should-not (multi-eca--percent 293845 nil))
  (should-not (multi-eca--percent 293845 0)))

;;;; Line layout

(ert-deftest multi-eca-test-truncate-fits ()
  "A string that fits is returned unchanged."
  (should (equal (multi-eca--truncate "abc" 3) "abc"))
  (should (equal (multi-eca--truncate "abc" 64) "abc")))

(ert-deftest multi-eca-test-truncate-cut ()
  "A string too wide is cut to the width and ends in an ellipsis."
  (let ((cut (multi-eca--truncate "abcdefgh" 5)))
    (should (equal cut "abcd…"))
    (should (<= (string-width cut) 5))
    (should (string-suffix-p "…" cut)))
  ;; Double-width characters never overflow the width.
  (let ((cut (multi-eca--truncate "日本語日本語" 6)))
    (should (<= (string-width cut) 6))
    (should (string-suffix-p "…" cut))))

(ert-deftest multi-eca-test-truncate-ellipsis-face ()
  "The kept part keeps its faces; the ellipsis takes the last one."
  (let ((cut (multi-eca--truncate (concat (propertize "abc" 'face 'bold)
                                          (propertize "defgh" 'face 'italic))
                                  5)))
    (should (equal cut "abcd…"))
    (should (eq (get-text-property 0 'face cut) 'bold))
    (should (eq (get-text-property 3 'face cut) 'italic))
    (should (eq (get-text-property 4 'face cut) 'italic))))

(ert-deftest multi-eca-test-truncate-no-width ()
  "Nothing fits in a width of zero or less."
  (should (equal (multi-eca--truncate "abc" 0) ""))
  (should (equal (multi-eca--truncate "abc" -2) "")))

(ert-deftest multi-eca-test-line-without-right ()
  "Without right text the left text is cut to the width minus one."
  (should (equal (multi-eca--line "abc" nil 8) "abc"))
  (should (equal (multi-eca--line "abcdefghij" nil 8) "abcdef…"))
  (should (equal (multi-eca--line "abcdefghij" "" 8) "abcdef…")))

(ert-deftest multi-eca-test-line-with-right ()
  "The right text follows a space aligning it to the right edge."
  (let ((line (multi-eca--line "left" "12s" 20)))
    (should (equal (substring-no-properties line) "left 12s"))
    (should (equal (get-text-property 4 'display line)
                   '(space :align-to (- right 4))))))

(ert-deftest multi-eca-test-line-cuts-left ()
  "A long left text is cut to leave room for the right text."
  (let* ((right "2m 14s")
         (line (multi-eca--line (make-string 40 ?x) right 20))
         (left (substring-no-properties line 0 (- (length line) (length right) 1))))
    (should (string-suffix-p (concat " " right) line))
    (should (string-suffix-p "…" left))
    (should (<= (+ (string-width left) 2 (string-width right) 1) 20))
    (should (equal (get-text-property (length left) 'display line)
                   '(space :align-to (- right 7))))))

;;;; Attention lines

(ert-deftest multi-eca-test-attention-line-p ()
  "Chats waiting on the user or unread are attention lines."
  (dolist (status '(approval question unread))
    (should (multi-eca--attention-line-p (list :type 'chat :status status))))
  (dolist (status '(running idle))
    (should-not (multi-eca--attention-line-p (list :type 'chat :status status))))
  (dolist (status '(approval question unread))
    (should-not (multi-eca--attention-line-p (list :type 'group :status status)))))

;;;; Manual unread mark

(defmacro multi-eca-test--with-chat (&rest body)
  "Run BODY with `chat' bound to a chat buffer and point on its entry.
The current buffer stands in for the dashboard."
  (declare (indent 0) (debug t))
  `(let ((multi-eca-buffer-name " *multi-eca-test-absent*")
         (chat (generate-new-buffer " *multi-eca-test-chat*")))
     (unwind-protect
         (with-temp-buffer
           (multi-eca--render-chat
            (list :type 'chat :title "A" :status 'idle :buffer chat) 64)
           (goto-char (point-min))
           ,@body)
       (kill-buffer chat))))

(ert-deftest multi-eca-test-toggle-unread ()
  "The mark outlives eca clearing the unread state; toggling drops it."
  (multi-eca-test--with-chat
    (multi-eca-toggle-unread)
    (should (eq (multi-eca--chat-status chat) 'unread))
    (with-current-buffer chat (eca-chat--clear-unread))
    (should (eq (multi-eca--chat-status chat) 'unread))
    (multi-eca-toggle-unread)
    (should (eq (multi-eca--chat-status chat) 'idle))))

(ert-deftest multi-eca-test-toggle-unread-keeps-eca-unread ()
  "Marking a chat eca already holds unread keeps it unread."
  (multi-eca-test--with-chat
    (with-current-buffer chat (setq-local eca-chat--unread t))
    (multi-eca-toggle-unread)
    (with-current-buffer chat (eca-chat--clear-unread))
    (should (eq (multi-eca--chat-status chat) 'unread))))

(ert-deftest multi-eca-test-visit-drops-unread-mark ()
  "Visiting a chat marked unread makes it read."
  (multi-eca-test--with-chat
    (multi-eca-toggle-unread)
    (cl-letf (((symbol-function 'multi-eca--focus-chat) #'ignore))
      (multi-eca-visit))
    (should (eq (multi-eca--chat-status chat) 'idle))))

(ert-deftest multi-eca-test-new-turn-drops-unread-mark ()
  "Eca starting a turn in a chat marked unread drops the mark."
  (multi-eca-test--with-chat
    (multi-eca-toggle-unread)
    (with-current-buffer chat
      (cl-letf (((symbol-function 'eca-chat--refresh-transient-area) #'ignore))
        (unwind-protect
            (eca-chat--set-chat-loading (make-eca--session) t)
          (when (timerp eca-chat--modeline-timer)
            (cancel-timer eca-chat--modeline-timer))))
      (should-not multi-eca--marked-unread)
      (should-not eca-chat--unread))))

(ert-deftest multi-eca-test-toggle-unread-in-progress ()
  "A chat with a turn running or stopping cannot be marked unread."
  (dolist (loading '(t stopping))
    (multi-eca-test--with-chat
      (with-current-buffer chat (setq-local eca-chat--chat-loading loading))
      (should-error (multi-eca-toggle-unread) :type 'user-error)
      (with-current-buffer chat
        (should-not multi-eca--marked-unread)
        (should-not eca-chat--unread)))))

(ert-deftest multi-eca-test-clear-drops-unread-mark ()
  "Clearing a chat marked unread drops the mark."
  (multi-eca-test--with-chat
    (multi-eca-toggle-unread)
    (with-current-buffer chat
      ;; No prompt area is needed to exercise the state reset.
      (cl-letf (((symbol-function 'eca-chat--insert-prompt-string) #'ignore)
                ((symbol-function 'eca-chat--refresh-context) #'ignore))
        (eca-chat--clear))
      (should-not multi-eca--marked-unread)
      (should-not eca-chat--unread))))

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

(ert-deftest multi-eca-test-chat-activity-text ()
  "A chat mid-turn reads as its verb and tool call; others as nothing."
  (let ((text (lambda (status activity)
                (multi-eca--chat-activity-text
                 (list :type 'chat :status status :activity activity)))))
    (should (equal (funcall text 'approval "$ git push") "approve  $ git push"))
    (should (equal (funcall text 'approval nil) "approve"))
    (should (equal (funcall text 'approval "") "approve"))
    (should (equal (funcall text 'question "Keep it?") "answer  Keep it?"))
    (should (equal (funcall text 'running "foo.clj +1 -0") "foo.clj +1 -0"))
    (should-not (funcall text 'running nil))
    (should-not (funcall text 'running ""))
    (should-not (funcall text 'idle "foo.clj +1 -0"))
    (should-not (funcall text 'unread "foo.clj +1 -0"))))

(ert-deftest multi-eca-test-render-chat-running ()
  "A running chat shows its time on its first line, its tool call below."
  (pcase-let ((`(,line ,activity)
               (multi-eca-test--chat-lines
                '(:type chat :title "T" :status running :elapsed "2m 14s…"
                  :activity "foo.clj +1 -0"))))
    (should (string-prefix-p "  ● T" line))
    (should (string-suffix-p "2m 14s" line))
    (should-not (string-search "foo.clj" line))
    (should (equal (substring-no-properties activity) "    foo.clj +1 -0"))
    (should (equal (multi-eca-test--faces "foo.clj +1 -0" activity)
                   '(multi-eca-detail)))))

(ert-deftest multi-eca-test-render-chat-running-no-activity ()
  "A running chat without a tool call keeps its second line empty."
  (pcase-let ((`(,line ,activity)
               (multi-eca-test--chat-lines
                '(:type chat :title "T" :status running :elapsed "2m 14s…"))))
    (should (equal (substring-no-properties line) "  ● T 2m 14s"))
    (should (equal (substring-no-properties activity) "    "))))

(ert-deftest multi-eca-test-render-chat-approval ()
  "A chat needing approval shows the verb and the waiting tool call."
  (pcase-let ((`(,line ,activity)
               (multi-eca-test--chat-lines
                '(:type chat :title "T" :status approval :elapsed "12s…"
                  :activity "$ git push"))))
    (should (string-prefix-p "  ◉ T" line))
    (should-not (string-search "approve" line))
    (should (equal (substring-no-properties activity) "    approve  $ git push"))
    (should (equal (multi-eca-test--faces "approve" activity)
                   '(multi-eca-chat-attention)))
    (should (equal (multi-eca-test--faces "$ git push" activity) '(nil)))))

(ert-deftest multi-eca-test-render-chat-question ()
  "A chat with a question shows the verb even without a tool call."
  (let ((activity (multi-eca-test--chat-activity-line
                   '(:type chat :title "T" :status question :elapsed "12s…"))))
    (should (equal (substring-no-properties activity) "    answer"))
    (should (equal (multi-eca-test--faces "answer" activity)
                   '(multi-eca-chat-attention)))))

(ert-deftest multi-eca-test-render-chat-long-title ()
  "A long title has its line to itself; the tool call stays below."
  (let ((title (make-string 40 ?x)))
    (pcase-let ((`(,line ,activity)
                 (multi-eca-test--chat-lines
                  (list :type 'chat :title title :status 'running
                        :context-percent 41 :elapsed "2m 47s…"
                        :activity "implement: applying review fixes"))))
      (should-not (string-search "implement" line))
      (should (string-search title line))
      (should-not (string-search "…" line))
      (should (string-suffix-p "ctx 41%  2m 47s" line))
      (should (equal (substring-no-properties activity)
                     "    implement: applying review fixes")))))

(ert-deftest multi-eca-test-render-chat-activity-truncated ()
  "A tool call too long for its line is cut to fit it."
  (let ((activity (multi-eca-test--chat-activity-line
                   (list :type 'chat :title "T" :status 'running
                         :elapsed "2m 47s…"
                         :activity (concat "implement: " (make-string 80 ?x))))))
    (should (string-prefix-p "    implement: xxx" activity))
    (should (<= (string-width activity) 63))
    (should (string-suffix-p "…" activity))
    (should (equal (multi-eca-test--faces "…" activity) '(multi-eca-detail)))))

(ert-deftest multi-eca-test-render-chat-idle ()
  "An idle chat hides a leftover tool call and dims its turn time."
  (pcase-let ((`(,line ,activity)
               (multi-eca-test--chat-lines
                '(:type chat :title "T" :status idle :elapsed "3m"
                  :activity "foo.clj +1 -0"))))
    (should (string-prefix-p "  ○ T" line))
    (should-not (string-search "foo.clj" line))
    (should (string-suffix-p "3m" line))
    (should (equal (multi-eca-test--faces "3m" line) '(multi-eca-detail)))
    (should (equal (substring-no-properties activity) "    "))))

(ert-deftest multi-eca-test-render-chat-unread ()
  "An unread chat hides a leftover tool call."
  (pcase-let ((`(,line ,activity)
               (multi-eca-test--chat-lines
                '(:type chat :title "T" :status unread :elapsed "3m"
                  :activity "foo.clj +1 -0"))))
    (should (string-prefix-p "  ● T" line))
    (should-not (string-search "foo.clj" line))
    (should (equal (substring-no-properties activity) "    "))))

(ert-deftest multi-eca-test-render-chat-block ()
  "Both lines of a chat carry its entry; the second continues the first."
  (dolist (entry '((:type chat :title "T" :status running :activity "foo.clj +1 -0")
                   (:type chat :title "T" :status idle)))
    (pcase-let ((`(,line ,activity) (multi-eca-test--chat-lines entry)))
      (should (eq (get-text-property 0 'multi-eca-entry line) entry))
      (should (eq (get-text-property 0 'multi-eca-entry activity) entry))
      (should-not (get-text-property 0 'multi-eca-continuation line))
      (should (eq (get-text-property 0 'multi-eca-continuation activity) t)))
    (with-temp-buffer
      (multi-eca--render-chat entry 64)
      (goto-char (point-min))
      (forward-line 1)
      (should (eq (multi-eca--entry-at-point) entry))
      (should (multi-eca--continuation-line-p))
      (should (equal (multi-eca--entry-range) (cons (point-min) (point-max)))))))

(ert-deftest multi-eca-test-render-chat-padding ()
  "Row padding goes above and below a chat, not between its lines."
  (let ((entry '(:type chat :title "T" :status running :activity "foo.clj +1 -0")))
    (with-temp-buffer
      (let ((multi-eca-row-padding 0.3))
        (multi-eca--render-chat entry 64))
      (should (equal (multi-eca-test--newline-heights (buffer-string))
                     '(1.15 (1.0 1.15)))))
    (with-temp-buffer
      (let ((multi-eca-row-padding 0))
        (multi-eca--render-chat entry 64))
      (should (equal (multi-eca-test--newline-heights (buffer-string))
                     '(nil nil))))))

(ert-deftest multi-eca-test-render-chat-in-progress-elapsed-face ()
  "The elapsed time of a chat mid-turn is not dimmed."
  (should (equal (multi-eca-test--faces
                  "2m 14s"
                  (multi-eca-test--chat-line
                   '(:type chat :title "T" :status running :elapsed "2m 14s…")))
                 '(nil))))

(ert-deftest multi-eca-test-render-chat-context ()
  "A chat says how full its context window is before its time."
  (should (string-search
           "ctx 84%  3m"
           (multi-eca-test--chat-line
            '(:type chat :title "T" :status idle :elapsed "3m"
              :context-percent 84))))
  (should (string-search
           "ctx 50%  3m"
           (multi-eca-test--chat-line
            '(:type chat :title "T" :status idle :elapsed "3m"
              :context-percent 50))))
  (should-not (string-search
               "ctx"
               (multi-eca-test--chat-line
                '(:type chat :title "T" :status idle :elapsed "3m")))))

(ert-deftest multi-eca-test-render-chat-context-face ()
  "Context use is dim, a warning from the threshold, an error from 90%."
  (pcase-dolist (`(,percent ,face) '((50 multi-eca-detail) (84 warning) (92 error)))
    (should (equal (multi-eca-test--faces
                    (format "ctx %d%%" percent)
                    (multi-eca-test--chat-line
                     (list :type 'chat :title "T" :status 'idle :elapsed "3m"
                           :context-percent percent)))
                   (list face)))))

(ert-deftest multi-eca-test-render-chat-right-parts ()
  "Context use and elapsed time each show alone; without both, neither."
  (should (string-suffix-p
           " ctx 50%"
           (multi-eca-test--chat-line
            '(:type chat :title "T" :status idle :context-percent 50))))
  (should (string-suffix-p
           "T 3m"
           (multi-eca-test--chat-line
            '(:type chat :title "T" :status idle :elapsed "3m"))))
  (let ((line (multi-eca-test--chat-line '(:type chat :title "T" :status idle))))
    (should (equal (substring-no-properties line) "  ○ T"))
    (should-not (text-property-not-all 0 (length line) 'display nil line))))

(ert-deftest multi-eca-test-line-position ()
  "A line is the only one of its block, else its first, last or a middle one."
  (should (eq (multi-eca--line-position 0 1) 'only))
  (should (equal (mapcar (lambda (index) (multi-eca--line-position index 2)) '(0 1))
                 '(first last)))
  (should (equal (mapcar (lambda (index) (multi-eca--line-position index 4))
                         '(0 1 2 3))
                 '(first middle middle last))))

(ert-deftest multi-eca-test-line-height ()
  "Row padding goes above the first line of a block and below its last."
  (let ((multi-eca-row-padding 0.3))
    (should (equal (multi-eca--line-height 'only) '(1.15 1.3)))
    (should (equal (multi-eca--line-height 'first) 1.15))
    (should (equal (multi-eca--line-height 'last) '(1.0 1.15)))
    (should-not (multi-eca--line-height 'middle)))
  (let ((multi-eca-row-padding 0))
    (dolist (position '(only first last middle))
      (should-not (multi-eca--line-height position)))))

(ert-deftest multi-eca-test-insert-block-single-line ()
  "A padded line has its height on its newline and its entry on its text."
  (let ((multi-eca-row-padding 0.3)
        (entry '(:type chat :title "T")))
    (with-temp-buffer
      (multi-eca--insert-block '("abc") entry)
      (should (equal (buffer-string) "abc\n"))
      (should (equal (get-text-property 4 'line-height) '(1.15 1.3)))
      (should-not (text-property-not-all 1 4 'line-height nil))
      (should-not (text-property-not-all 1 4 'multi-eca-entry entry))
      (should-not (text-property-not-all 1 4 'multi-eca-continuation nil))
      (should-not (get-text-property 4 'multi-eca-entry))
      (goto-char (point-min))
      (should (equal (multi-eca--entry-range) '(1 . 5))))))

(ert-deftest multi-eca-test-insert-block-lines ()
  "A block is padded around, not within; its later lines continue it."
  (let ((multi-eca-row-padding 0.3)
        (entry '(:type chat :title "T")))
    (with-temp-buffer
      (multi-eca--insert-block '("abc" "def" "ghi") entry)
      (should (equal (substring-no-properties (buffer-string)) "abc\ndef\nghi\n"))
      (should (equal (multi-eca-test--newline-heights (buffer-string))
                     '(1.15 nil (1.0 1.15))))
      (dolist (range '((1 . 4) (5 . 8) (9 . 12)))
        (should-not (text-property-not-all (car range) (cdr range)
                                           'line-height nil))
        (should-not (text-property-not-all (car range) (cdr range)
                                           'multi-eca-entry entry)))
      (should-not (text-property-not-all 1 4 'multi-eca-continuation nil))
      (should-not (text-property-not-all 5 8 'multi-eca-continuation t))
      (should-not (text-property-not-all 9 12 'multi-eca-continuation t))
      (dolist (line '(1 2 3))
        (goto-char (point-min))
        (forward-line (1- line))
        (should (equal (multi-eca--entry-range) '(1 . 13)))))))

(ert-deftest multi-eca-test-insert-block-no-entry ()
  "Without an entry the lines of a block carry only their padding."
  (let ((multi-eca-row-padding 0.3))
    (with-temp-buffer
      (multi-eca--insert-block '("abc" "def") nil)
      (should (equal (substring-no-properties (buffer-string)) "abc\ndef\n"))
      (should (equal (multi-eca-test--newline-heights (buffer-string))
                     '(1.15 (1.0 1.15))))
      (should-not (text-property-not-all 1 9 'multi-eca-entry nil))
      (should-not (text-property-not-all 1 9 'multi-eca-continuation nil)))))

(ert-deftest multi-eca-test-insert-block-no-padding ()
  "Without row padding no newline of a block carries a height."
  (let ((multi-eca-row-padding 0))
    (with-temp-buffer
      (multi-eca--insert-block '("abc") '(:type chat :title "T"))
      (multi-eca--insert-block '("def" "ghi" "jkl") '(:type chat :title "U"))
      (should (equal (substring-no-properties (buffer-string))
                     "abc\ndef\nghi\njkl\n"))
      (should-not (text-property-not-all (point-min) (point-max)
                                         'line-height nil)))))

(ert-deftest multi-eca-test-render-groups ()
  "Groups are separated by one blank line, with none around them."
  (should (equal (multi-eca-test--lines
                  (multi-eca-test--render multi-eca-test--two-groups))
                 '("▼ kapital" "  ○ A" "    " "  ○ B" "    " ""
                   "▼ emacs" "  ○ C" "    "))))

(ert-deftest multi-eca-test-render-separator ()
  "The blank line between groups carries no entry and no padding."
  (let* ((multi-eca-row-padding 0.3)
         (text (multi-eca-test--render multi-eca-test--two-groups))
         (blank (string-search "\n\n" text)))
    (should (= 1 (seq-count #'string-empty-p (multi-eca-test--lines text))))
    (should-not (get-text-property (1+ blank) 'multi-eca-entry text))
    (should-not (get-text-property (1+ blank) 'line-height text))))

(ert-deftest multi-eca-test-render-padding ()
  "Row padding surrounds every group header and every chat."
  (let ((multi-eca-row-padding 0.3))
    (should (equal (multi-eca-test--newline-heights
                    (multi-eca-test--render multi-eca-test--two-groups))
                   '((1.15 1.3) 1.15 (1.0 1.15) 1.15 (1.0 1.15) nil
                     (1.15 1.3) 1.15 (1.0 1.15))))
    (should (equal (multi-eca-test--newline-heights
                    (multi-eca-test--render
                     '((:type group :name "kapital" :group-key "k"
                        :status started)
                       (:type chat :title "A" :status idle :group-key "k"))
                     "k"))
                   '((1.15 1.3)))))
  (let* ((multi-eca-row-padding 0)
         (text (multi-eca-test--render multi-eca-test--two-groups)))
    (should-not (text-property-not-all 0 (length text) 'line-height nil text))))

(ert-deftest multi-eca-test-render-collapsed-group ()
  "A collapsed group shows its chat count instead of its chats."
  (should (equal (multi-eca-test--lines
                  (multi-eca-test--render multi-eca-test--two-groups "k"))
                 '("▶ kapital 2 chats" "" "▼ emacs" "  ○ C" "    ")))
  (should (equal (multi-eca-test--lines
                  (multi-eca-test--render multi-eca-test--two-groups "e"))
                 '("▼ kapital" "  ○ A" "    " "  ○ B" "    " ""
                   "▶ emacs 1 chat"))))

(ert-deftest multi-eca-test-render-empty-group ()
  "An expanded group without chats is one block of two lines."
  (let ((multi-eca-row-padding 0.3)
        (multi-eca--collapsed (make-hash-table :test #'equal))
        (group '(:type group :name "kapital" :group-key "k" :status started)))
    (with-temp-buffer
      (multi-eca--render (list group) 64)
      (should (equal (multi-eca-test--lines (buffer-string))
                     '("▼ kapital" "  (no chats yet)")))
      (should (equal (multi-eca-test--newline-heights (buffer-string))
                     '(1.15 (1.0 1.15))))
      (should (equal (multi-eca-test--faces "  (no chats yet)" (buffer-string))
                     '(multi-eca-detail)))
      (goto-char (point-min))
      (should (eq (multi-eca--entry-at-point) group))
      (should-not (multi-eca--continuation-line-p))
      (forward-line 1)
      (should (eq (multi-eca--entry-at-point) group))
      (should (multi-eca--continuation-line-p))
      (should (equal (multi-eca--entry-range) (cons (point-min) (point-max)))))))

(ert-deftest multi-eca-test-find-line-skips-reserved-lines ()
  "Navigation lands on the first line of a block, never on a later one."
  (let ((multi-eca--collapsed (make-hash-table :test #'equal))
        (title (lambda (pos)
                 (and pos (plist-get (get-text-property pos 'multi-eca-entry)
                                     :title)))))
    (with-temp-buffer
      (multi-eca--render multi-eca-test--two-groups 64)
      ;; From the title line of chat A, then from its reserved line.
      (dolist (line '(2 3))
        (goto-char (point-min))
        (forward-line (1- line))
        (let ((next (multi-eca--find-line 1 #'multi-eca--chat-line-p)))
          (should (equal (funcall title next) "B"))
          (should (= 4 (line-number-at-pos next)))))
      ;; Backward a reserved line first reaches the title line above it.
      (pcase-dolist (`(,line ,expected-title ,expected-line)
                     '((4 "A" 2) (5 "B" 4) (8 "B" 4) (9 "C" 8)))
        (goto-char (point-min))
        (forward-line (1- line))
        (let ((previous (multi-eca--find-line -1 #'multi-eca--chat-line-p)))
          (should (equal (funcall title previous) expected-title))
          (should (= expected-line (line-number-at-pos previous)))))
      (goto-char (point-max))
      (forward-line -1)
      (should-not (multi-eca--find-line 1 #'multi-eca--chat-line-p)))))

(ert-deftest multi-eca-test-restore-point-keeps-block-offset ()
  "Point on a chat's reserved line stays there across a re-render."
  (with-temp-buffer
    (let* ((multi-eca--collapsed (make-hash-table :test #'equal))
           (entries `((:type group :name "kapital" :group-key "k")
                      (:type chat :title "A" :status idle :group-key "k"
                       :buffer ,(current-buffer))
                      (:type chat :title "B" :status idle :group-key "k"
                       :buffer other))))
      (multi-eca--render entries 64)
      ;; Lines: 1 header, 2-3 chat A, 4-5 chat B.
      (goto-char (point-min))
      (forward-line 2)
      (should (= 1 (multi-eca--block-offset)))
      (forward-line -1)
      (should (= 0 (multi-eca--block-offset)))
      (pcase-dolist (`(,offset ,expected-line) '((nil 2) (0 2) (1 3) (5 3)))
        (multi-eca--restore-point (current-buffer) 1 offset)
        (should (= expected-line (line-number-at-pos))))
      ;; An unknown key falls back to the line number.
      (multi-eca--restore-point 'gone 4 1)
      (should (= 4 (line-number-at-pos))))))

(ert-deftest multi-eca-test-render-group-status ()
  "A group shows its session status unless the session is started."
  (should (equal (multi-eca-test--lines
                  (multi-eca-test--render
                   '((:type group :name "kapital" :group-key "k"
                      :status starting))))
                 '("▼ kapital starting" "  (no chats yet)")))
  (should (equal (multi-eca-test--lines
                  (multi-eca-test--render
                   '((:type group :name "kapital" :group-key "k"
                      :status started))))
                 '("▼ kapital" "  (no chats yet)"))))

(ert-deftest multi-eca-test-render-no-groups ()
  "Without any group the dashboard holds a single dim hint."
  (let* ((multi-eca-row-padding 0.3)
         (text (multi-eca-test--render nil)))
    (should (equal (multi-eca-test--lines text)
                   '("No ECA sessions.  Start one with M-x eca.")))
    (should (equal (multi-eca-test--faces "No ECA sessions." text)
                   '(multi-eca-detail)))
    (should-not (get-text-property 0 'multi-eca-entry text))
    (should (equal (multi-eca-test--newline-heights text) '((1.15 1.3))))))

;;;; Header line

(ert-deftest multi-eca-test-count-labels ()
  "Chats are counted by status, each count in its status face."
  (let ((labels (multi-eca--count-labels
                 '((:type group :name "g" :status started)
                   (:type chat :status approval)
                   (:type chat :status question)
                   (:type chat :status running)
                   (:type chat :status unread)
                   (:type chat :status idle)
                   (:type chat :status idle)))))
    (should (equal (mapcar #'substring-no-properties labels)
                   '("2 need you" "1 working" "1 unread" "2 idle")))
    (should (equal (mapcar (lambda (label) (get-text-property 0 'face label))
                           labels)
                   '(multi-eca-chat-attention multi-eca-chat-running
                     multi-eca-chat-unread multi-eca-detail)))))

(ert-deftest multi-eca-test-count-labels-singular-and-zero ()
  "A single chat needing the user reads singular; zero counts are skipped."
  (should (equal (mapcar #'substring-no-properties
                         (multi-eca--count-labels '((:type chat :status approval))))
                 '("1 needs you")))
  (should (equal (mapcar #'substring-no-properties
                         (multi-eca--count-labels '((:type chat :status running)
                                                    (:type chat :status running)
                                                    (:type chat :status idle))))
                 '("2 working" "1 idle"))))

(ert-deftest multi-eca-test-count-labels-no-chats ()
  "Without any chat the only label says so."
  (should (equal (mapcar #'substring-no-properties (multi-eca--count-labels nil))
                 '("no chats")))
  (should (equal (mapcar #'substring-no-properties
                         (multi-eca--count-labels
                          '((:type group :name "g" :status started))))
                 '("no chats"))))

(ert-deftest multi-eca-test-mode-line-escape ()
  "Percent signs are doubled and keep their text properties."
  (let ((str (multi-eca--mode-line-escape
              (concat "7d " (propertize "5%" 'face 'error)))))
    (should (equal (substring-no-properties str) "7d 5%%"))
    (should-not (get-text-property 0 'face str))
    (should (eq (get-text-property 4 'face str) 'error))
    (should (eq (get-text-property 5 'face str) 'error))))

;;;; Mode line

(ert-deftest multi-eca-test-inspector-string-chat ()
  "A chat reads as its model, variant, usage and shortened folders."
  (let ((home (expand-file-name "~")))
    (should (equal (multi-eca--inspector-string
                    (list :type 'chat :model "claude-opus-5-5" :variant "high"
                          :usage "280.4K / 1M"
                          :folders (list (expand-file-name "x" home)
                                         (expand-file-name "y" home))))
                   "claude-opus-5-5 · high · 280.4K / 1M · ~/x +1"))))

(ert-deftest multi-eca-test-inspector-string-no-activity ()
  "A chat mid-turn leaves what it is doing to its second line."
  (should (equal (multi-eca--inspector-string
                  '(:type chat :status running :activity "foo.clj +1 -0"
                    :model "claude-opus-5-5" :usage "280.4K / 1M"))
                 "claude-opus-5-5 · 280.4K / 1M"))
  (should (equal (multi-eca--inspector-string
                  '(:type chat :status approval :activity "$ git push"
                    :model "claude-opus-5-5"))
                 "claude-opus-5-5"))
  (should (equal (multi-eca--inspector-string
                  '(:type chat :status idle :activity "foo.clj +1 -0"
                    :model "claude-opus-5-5"))
                 "claude-opus-5-5")))

(ert-deftest multi-eca-test-inspector-string-missing-parts ()
  "Missing chat details are skipped."
  (should (equal (multi-eca--inspector-string
                  (list :type 'chat :model "claude-opus-5-5"
                        :folders (list (expand-file-name "x" (expand-file-name "~")))))
                 "claude-opus-5-5 · ~/x"))
  (should (equal (multi-eca--inspector-string '(:type chat :usage "280.4K / 1M"))
                 "280.4K / 1M"))
  (should (equal (multi-eca--inspector-string '(:type chat)) "")))

(ert-deftest multi-eca-test-inspector-string-group ()
  "A group reads as its folders, else as its name."
  (should (equal (multi-eca--inspector-string
                  '(:type group :name "kapital" :subtitle "~/a, ~/b"))
                 "~/a, ~/b"))
  (should (equal (multi-eca--inspector-string
                  '(:type group :custom t :name "reviews"))
                 "reviews")))

(ert-deftest multi-eca-test-inspector-string-nothing ()
  "Without an entry there is nothing to show."
  (should (equal (multi-eca--inspector-string nil) "")))

(provide 'multi-eca-test)
;;; multi-eca-test.el ends here
