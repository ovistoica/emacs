;;; multi-eca.el --- Global ECA session dashboard -*- lexical-binding: t; -*-

;; Author: Ovidiu Stoica
;; Keywords: tools, convenience
;; Version: 0.1.0

;;; Commentary:

;; A global "AI IBuffer" dashboard for ECA sessions and chats.
;;
;; `M-x multi-eca' opens the `*multi-eca*' buffer listing every active
;; ECA session and every chat buffer across all projects, grouped by
;; session, with live per-chat status (idle / running / needs approval /
;; has a question / unread), elapsed time and current tool call,
;; cursor-follow preview in a side window, fold support, and management
;; commands (accept tool calls, new/close/rename chat, mark chat unread,
;; permanent server-side delete, stop/restart session).
;;
;; Every chat takes exactly two lines.  The second is reserved for the
;; tool call in flight, or for the approval or question the chat is
;; waiting on, and stays empty otherwise, so rows never move.  The mode
;; line details the chat at point (model, usage, folders).  The chat
;; counts and the subscription quota are pinned in the header line.
;;
;; The dashboard renders from normalized entry plists collected by the
;; functions in `multi-eca-backends', keeping a thin seam for future
;; non-ECA backends.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(require 'markdown-mode)
(require 'transient)

;; Soft-require: `eca' installs itself via `use-package's `:ensure t/:vc' in
;; setup-ai.el, which loads *after* this file in the packages-dir load loop
;; (init.el).  A hard `require' here would fail whenever eca hasn't been
;; installed yet (e.g. a fresh checkout).  `multi-eca' re-requires for real
;; below, by which point setup-ai.el has already installed/loaded eca.
(require 'eca-util nil t)
(require 'eca-chat nil t)
(require 'eca nil t)

;; Present in eca-chat.el but possibly missing from an older compiled
;; eca-chat.elc picked up at compile time.
(declare-function eca-chat--switch-to-buffer "eca-chat" (buffer session))
(declare-function eca-chat--clear-unread "eca-chat" (&optional session))
(declare-function eca-chat--force-tab-line-update "eca-chat" ())
(declare-function eca-chat--invalidate-tab-line-cache "eca-chat" (&optional session))
(declare-function eca-chat--notify-status-changed "eca-chat" (session))
(declare-function eca-chat-delete "eca-chat" ())
(declare-function eca-chat--switch-windows-to-sibling "eca-chat" (session buffer))
(declare-function eca-chat-send-prompt "eca-chat" (prompt))
(declare-function eca-api-request-sync "eca-api")
(declare-function eca-chat-media--extension-for-type "eca-chat-context" (type))
(declare-function eca-chat-completion-at-point "eca-chat-context")
(declare-function eca-chat--completion-type-at-point "eca-chat-context")
(declare-function eca--quota-short-str "eca-util" (quota))
(declare-function hl-line-highlight "hl-line" ())

(defvar yank-media--registered-handlers)

;;;; Customization

(defgroup multi-eca nil
  "Global dashboard for ECA sessions and chats."
  :prefix "multi-eca-"
  :group 'tools)

(defcustom multi-eca-buffer-name "*multi-eca*"
  "Name of the multi-eca dashboard buffer."
  :type 'string
  :group 'multi-eca)

(defcustom multi-eca-sidebar-width 0.25
  "Width of the dashboard sidebar window.
A float is a fraction of the frame width; an integer is a number
of columns."
  :type 'number
  :group 'multi-eca)

(defcustom multi-eca-list-display-action nil
  "Display action used by `pop-to-buffer' for the dashboard buffer.
When nil, the dashboard is shown in a left side window of
`multi-eca-sidebar-width', herdr style."
  :type '(choice (const :tag "Left sidebar" nil) sexp)
  :group 'multi-eca)

(defun multi-eca--list-display-action ()
  "Return the display action for the dashboard buffer.
This is `multi-eca-list-display-action' when non-nil, else a
regular (non-side) window split off the left edge of the frame,
`multi-eca-sidebar-width' wide.  Being a normal window, it is
deleted by `delete-other-windows' like any other."
  (or multi-eca-list-display-action
      `((display-buffer-reuse-window display-buffer-in-direction)
        (direction . leftmost)
        (window-width . ,multi-eca-sidebar-width)
        (preserve-size . (t . nil)))))

(defun multi-eca--main-windows (&optional frame)
  "Return the main-area windows of FRAME.
These are the live, non-minibuffer windows of FRAME (default: the
selected frame) that are neither side windows nor dedicated, and
do not show the dashboard buffer."
  (seq-remove
   (lambda (w)
     (or (window-parameter w 'window-side)
         (window-dedicated-p w)
         (equal (buffer-name (window-buffer w)) multi-eca-buffer-name)))
   (window-list frame 'no-minibuffer)))

(defun multi-eca--main-window (&optional frame)
  "Return the most recently used main-area window of FRAME, or nil.
See `multi-eca--main-windows'."
  (let ((candidates (multi-eca--main-windows frame)))
    (when candidates
      (seq-reduce (lambda (best w)
                    (if (> (window-use-time w) (window-use-time best)) w best))
                  (cdr candidates)
                  (car candidates)))))

(defun multi-eca--display-buffer-in-main-window (buffer alist)
  "Display action function: show BUFFER in `multi-eca--main-window'.
ALIST is the display action alist.  Return the window used, or
nil when the frame has no main-area window."
  (when-let* ((window (multi-eca--main-window)))
    (window--display-buffer buffer window 'reuse alist)))

(defun multi-eca--single-main-window ()
  "Delete every window of the selected frame but one main window.
Selects a non-side window first, then deletes all others including
side windows (e.g. eca chat windows marked
`no-delete-other-windows')."
  (let ((main (if (window-parameter (selected-window) 'window-side)
                  (seq-find (lambda (w) (not (window-parameter w 'window-side)))
                            (window-list nil 'no-minibuffer))
                (selected-window))))
    (when main
      (select-window main))
    (let ((ignore-window-parameters t))
      (delete-other-windows))
    (set-window-parameter nil 'window-side nil)
    (set-window-parameter nil 'window-slot nil)))

(defcustom multi-eca-display-action
  '((display-buffer-reuse-window multi-eca--display-buffer-in-main-window)
    (inhibit-same-window . t))
  "Display action used to show chat buffers from the dashboard.
The default reuses a window already showing the chat, else shows
it in the main area right of the dashboard sidebar (see
`multi-eca--display-buffer-in-main-window')."
  :type 'sexp
  :group 'multi-eca)

(defcustom multi-eca-preview-delay 0.15
  "Idle seconds before the chat under point is previewed."
  :type 'number
  :group 'multi-eca)

(defcustom multi-eca-fullscreen t
  "Whether opening the dashboard takes over the whole frame.
When non-nil, `multi-eca' saves the current window configuration
and leaves only the dashboard sidebar plus one main window in the
frame, magit-fullscreen style; quitting with
\\<multi-eca-list-mode-map>\\[multi-eca-quit] restores the saved
configuration."
  :type 'boolean
  :group 'multi-eca)

(defcustom multi-eca-context-warning-percent 80
  "Context usage, in percent, from which a chat line warns about it.
Every chat line shows how full its context window is as \"ctx NN%\"
next to its elapsed time: dim below this threshold, in the `warning'
face from it and in the `error' face from 90%."
  :type 'integer
  :group 'multi-eca)

(defcustom multi-eca-row-padding 0.3
  "Extra height of each dashboard entry, padding the rows apart.
A fraction of the default line height, split evenly above and below
each entry (a group header or a chat), never between the two lines
of a chat.  Zero disables the padding."
  :type 'number
  :group 'multi-eca)

;;;; Faces

(defface multi-eca-group-heading
  '((t :inherit bold))
  "Face for session group headings in the dashboard."
  :group 'multi-eca)

(defface multi-eca-detail
  '((t :inherit shadow))
  "Face for dim detail text (elapsed time, activity, context use, counts)."
  :group 'multi-eca)

(defface multi-eca-chat-idle
  '((t :inherit eca-tab-inactive-face))
  "Face for idle chat lines in the dashboard."
  :group 'multi-eca)

(defface multi-eca-chat-running
  '((t :inherit eca-chat-tab-active-face))
  "Face for running (loading) chat lines in the dashboard."
  :group 'multi-eca)

(defface multi-eca-chat-attention
  '((((background dark)) :foreground "#ff9e64")
    (((background light)) :foreground "#cc5500"))
  "Face for chat lines waiting on the user (pending approval or question)."
  :group 'multi-eca)

(defface multi-eca-chat-unread
  '((t :inherit eca-chat-tab-unread-face))
  "Face for unread chat lines.
These have a finished response not yet seen, or were marked unread by
hand with `multi-eca-toggle-unread'."
  :group 'multi-eca)

(defface multi-eca-chevron
  '((t :inherit success :weight bold))
  "Face for the chevron marking the currently visited chat."
  :group 'multi-eca)

;;;; State

(defvar multi-eca-backends (list #'multi-eca--eca-entries)
  "List of entry-collector functions rendered in the dashboard.
Each function takes no arguments and returns a list of entry
plists: group entries (:type group :name STR :status SYM
:subtitle STR :custom BOOL :session SESSION :group-key KEY)
followed by their chat entries (:type chat :title STR :status SYM
:elapsed STR :activity STR :model STR :variant STR :usage STR
:context-percent INT :folders LIST :buffer BUF :session SESSION
:group-key KEY).")

(defvar multi-eca--collapsed (make-hash-table :test #'equal)
  "Hash table of collapsed group fold state, keyed by session id.")

(defvar multi-eca--rendered-width nil
  "Width in columns the dashboard was last rendered for, or nil.")

(defvar multi-eca--refresh-timer nil
  "Pending idle timer for a debounced dashboard refresh, or nil.")

(defvar multi-eca--ticker-timer nil
  "Repeating 1s timer advancing elapsed times in the dashboard, or nil.")

(defvar multi-eca--preview-timer nil
  "Pending idle timer for a debounced chat preview, or nil.")

(defvar multi-eca--last-previewed nil
  "The last chat buffer displayed by the cursor-follow preview.")

(defvar multi-eca--previous-window-configuration nil
  "Window configuration saved before the dashboard went fullscreen.
A list of (WINDOW-CONFIGURATION POINT-MARKER), the same shape a
window-configuration register holds, restored by `multi-eca-quit'
via `register-val-jump-to'.")

(defvar-local multi-eca--follow t
  "Non-nil when moving point in the dashboard previews the chat at point.")

(defvar-local multi-eca--tool-calls nil
  "In-flight tool calls of this chat buffer, newest first.
Each element is a list (ID LABEL TURN), TURN being the value of
`eca-chat--prompt-start-time' when the call was recorded.")

(defvar-local multi-eca--marked-unread nil
  "Non-nil when this chat buffer was marked unread by hand.
See `multi-eca-toggle-unread'.")

;;;; Entry collection

(defun multi-eca--chat-status (buf)
  "Return the status symbol for chat BUF.
One of `approval', `question', `running', `unread' or `idle'."
  (pcase (and (fboundp 'eca-chat-status) (eca-chat-status buf))
    ('waiting-approval 'approval)
    ('waiting-answer 'question)
    ('running 'running)
    (_ (if (and (fboundp 'eca-chat-unread-p) (eca-chat-unread-p buf))
           'unread
         'idle))))

(defun multi-eca--attention-status-p (status)
  "Return non-nil when chat STATUS waits on the user.
That is `approval' or `question'."
  (memq status '(approval question)))

(defun multi-eca--in-progress-status-p (status)
  "Return non-nil when chat STATUS belongs to a turn in progress.
That is `approval', `question' or `running'."
  (memq status '(approval question running)))

(defun multi-eca--tool-call-label (content)
  "Return a short single-line label for tool call CONTENT, or nil.
File edits read as \"FILE +ADDED -REMOVED\"; other calls use their
`:summary', else the tool `:name'."
  (let* ((details (plist-get content :details))
         (path (multi-eca--non-empty (plist-get details :path)))
         (summary (plist-get content :summary)))
    (cond
     ((and path (equal (plist-get details :type) "fileChange"))
      (format "%s +%d -%d"
              (file-name-nondirectory path)
              (or (plist-get details :linesAdded) 0)
              (or (plist-get details :linesRemoved) 0)))
     ((multi-eca--non-empty (and (stringp summary) (string-clean-whitespace summary))))
     ((multi-eca--non-empty (plist-get content :name))))))

(defun multi-eca--on-tool-call (_session content)
  "Track tool call CONTENT of the current chat buffer and refresh.
Installed on `eca-chat-tool-call-functions'.  A requested or running
call becomes the newest element of `multi-eca--tool-calls', dropping
the calls left over from earlier turns; a finished or rejected call
is removed."
  (let ((id (plist-get content :id))
        (turn eca-chat--prompt-start-time))
    (pcase (plist-get content :type)
      ((or "toolCallRun" "toolCallRunning")
       (let ((label (multi-eca--tool-call-label content))
             (others (seq-filter (pcase-lambda (`(,other-id ,_ ,other-turn))
                                   (and (eq other-turn turn)
                                        (not (equal other-id id))))
                                 multi-eca--tool-calls)))
         (setq multi-eca--tool-calls
               (if label (cons (list id label turn) others) others))))
      ((or "toolCalled" "toolCallRejected")
       (setq multi-eca--tool-calls
             (seq-remove (lambda (call) (equal (car call) id))
                         multi-eca--tool-calls)))))
  (multi-eca--schedule-refresh))

(defun multi-eca--chat-activity (buf)
  "Return the label of the newest in-flight tool call of chat BUF, or nil.
Only the calls recorded during BUF's current turn count."
  (let ((turn (buffer-local-value 'eca-chat--prompt-start-time buf)))
    (cadr (seq-find (lambda (call) (eq (nth 2 call) turn))
                    (buffer-local-value 'multi-eca--tool-calls buf)))))

(defun multi-eca--chat-usage ()
  "Return the current chat buffer's per-chat usage string, or nil.
Wraps `eca-chat--usage-str' with the `:quota' segment removed from
`eca-chat-usage-string-format': the subscription quota is account
wide, so repeating it on every chat line is noise.  Subscription
chats carry no session cost, so this usually leaves tokens and
context.  The `%' characters, doubled for the mode line, are
collapsed back for plain buffer text."
  (when (fboundp 'eca-chat--usage-str)
    (ignore-errors
      (let ((eca-chat-usage-string-format
             (remq :quota eca-chat-usage-string-format)))
        (when-let* ((str (eca-chat--usage-str)))
          (string-replace "%%" "%" (substring-no-properties str)))))))

(defun multi-eca--model-name (model)
  "Return MODEL, a \"provider/model\" id, without its provider, or nil."
  (when (stringp model)
    (multi-eca--non-empty (car (last (split-string model "/"))))))

(defun multi-eca--percent (part total)
  "Return PART as a rounded integer percentage of TOTAL, or nil.
Nil when either is not a number or TOTAL is 0."
  (when (and (numberp part) (numberp total) (not (zerop total)))
    (round (* 100.0 part) total)))

(defun multi-eca--chat-entry (session buf)
  "Return a chat entry plist for chat BUF belonging to SESSION."
  (with-current-buffer buf
    (list :type 'chat
          :title (substring-no-properties (eca-chat-title))
          :status (multi-eca--chat-status buf)
          :elapsed (and (fboundp 'eca-chat-elapsed-str) (eca-chat-elapsed-str buf))
          :activity (multi-eca--chat-activity buf)
          :model (multi-eca--model-name (if (fboundp 'eca-chat--model)
                                            (eca-chat--model)
                                          eca-chat--selected-model))
          :variant (and (fboundp 'eca-chat--variant) (eca-chat--variant))
          :usage (multi-eca--chat-usage)
          :context-percent (multi-eca--percent eca-chat--session-tokens
                                               eca-chat--session-limit-context)
          :folders (eca--session-workspace-folders session)
          :buffer buf
          :session session)))

(defun multi-eca--group-entry (session)
  "Return a group entry plist for SESSION."
  (let ((folders (mapconcat #'abbreviate-file-name
                            (eca--session-workspace-folders session)
                            ", ")))
    (list :type 'group
          :name (eca--session-project-name session)
          :subtitle folders
          :status (eca--session-status session)
          :session session)))

(defun multi-eca--session-live-chats (session)
  "Return the live chat buffers of SESSION."
  (seq-filter #'buffer-live-p (eca-vals (eca--session-chats session))))

(defvar multi-eca--custom-groups nil
  "Alist of user-defined chat groups: (NAME . CHAT-IDS).
NAME is a string and CHAT-IDS a list of `eca-chat--id' values.  A
chat belongs to at most one custom group; member chats render
under their group instead of their project session.  Ids whose
chat buffer is not currently open are retained so membership
survives closing and resuming a chat.")

(defun multi-eca--chat-custom-group (chat-id)
  "Return the name of the custom group containing CHAT-ID, or nil."
  (car (seq-find (lambda (group) (member chat-id (cdr group)))
                 multi-eca--custom-groups)))

(defun multi-eca--buffer-chat-id (buf)
  "Return the eca chat id of chat buffer BUF."
  (buffer-local-value 'eca-chat--id buf))

(defun multi-eca--eca-entries ()
  "Collect group and chat entries from all ECA sessions.
Custom groups from `multi-eca--custom-groups' come first, each
followed by its member chats; the remaining chats render under
their project (session) group.  Every entry carries a `:group-key'
identifying its group for fold bookkeeping."
  (let ((pairs (seq-mapcat
                (lambda (session)
                  (mapcar (lambda (buf) (cons session buf))
                          (multi-eca--session-live-chats session)))
                (eca-vals eca--sessions)))
        (entries nil))
    ;; Custom groups first, in creation order.
    (dolist (group multi-eca--custom-groups)
      (let* ((name (car group))
             (members (seq-filter
                       (lambda (pair)
                         (member (multi-eca--buffer-chat-id (cdr pair))
                                 (cdr group)))
                       pairs)))
        (push (list :type 'group :custom t :name name :group-key name)
              entries)
        (dolist (pair members)
          (push (plist-put (multi-eca--chat-entry (car pair) (cdr pair))
                           :group-key name)
                entries))))
    ;; Project groups with the chats not claimed by a custom group.
    (dolist (session (eca-vals eca--sessions))
      (let ((key (eca--session-id session)))
        (push (plist-put (multi-eca--group-entry session) :group-key key)
              entries)
        (dolist (buf (multi-eca--session-live-chats session))
          (unless (multi-eca--chat-custom-group (multi-eca--buffer-chat-id buf))
            (push (plist-put (multi-eca--chat-entry session buf) :group-key key)
                  entries)))))
    (nreverse entries)))

(defun multi-eca--collect-entries ()
  "Return dashboard entries from all functions in `multi-eca-backends'."
  (seq-mapcat #'funcall multi-eca-backends))

;;;; Entry helpers

(defun multi-eca--entry-at-point ()
  "Return the entry plist attached to the current line, or nil."
  (get-text-property (line-beginning-position) 'multi-eca-entry))

(defun multi-eca--entry-key (entry)
  "Return a stable relocation key for ENTRY, or nil.
Chat entries use their buffer; group entries use their group key
\(the session id, or the custom group name)."
  (pcase (plist-get entry :type)
    ('chat (plist-get entry :buffer))
    ('group (plist-get entry :group-key))
    (_ nil)))

(defun multi-eca--chat-entry-at-point ()
  "Return the chat entry at point, signaling `user-error' when absent."
  (let ((entry (multi-eca--entry-at-point)))
    (unless (and entry
                 (eq (plist-get entry :type) 'chat)
                 (buffer-live-p (plist-get entry :buffer)))
      (user-error "No chat at point"))
    entry))

;;;; Rendering

(defun multi-eca--line-position (index count)
  "Return the position of line INDEX in an entry block of COUNT lines.
One of `only', `first', `last' and `middle'; INDEX counts from zero."
  (cond
   ((= count 1) 'only)
   ((zerop index) 'first)
   ((= index (1- count)) 'last)
   (t 'middle)))

(defun multi-eca--line-height (position)
  "Return the `line-height' of the line at POSITION in its entry block.
POSITION is one of `only', `first', `last' and `middle', see
`multi-eca--line-position'.  Half of `multi-eca-row-padding' goes
above the block and half below it, none between its lines: the only
line of a block takes both halves, its first line the half above and
its last line the half below.  Nil for a middle line and without
padding."
  (when (> multi-eca-row-padding 0)
    (let ((half (+ 1.0 (/ multi-eca-row-padding 2.0))))
      (pcase position
        ('only (list half (+ 1.0 multi-eca-row-padding)))
        ('first half)
        ('last (list 1.0 half))))))

(defun multi-eca--insert-block (lines entry)
  "Insert the strings LINES as the dashboard block of ENTRY.
Every line carries ENTRY as a text property and all but the first
are marked with the `multi-eca-continuation' property.  When ENTRY
is nil the lines carry neither.  The newline ending each line
carries its padding, see `multi-eca--line-height'."
  (let ((count (length lines)))
    (seq-do-indexed
     (lambda (text index)
       (insert (if entry
                   (propertize text
                               'multi-eca-entry entry
                               'multi-eca-continuation (> index 0))
                 text)
               (if-let* ((height (multi-eca--line-height
                                  (multi-eca--line-position index count))))
                   (propertize "\n" 'line-height height)
                 "\n")))
     lines)))

(defun multi-eca--continuation-line-p ()
  "Return non-nil when the current line continues an entry block."
  (get-text-property (line-beginning-position) 'multi-eca-continuation))

(defun multi-eca--entry-range ()
  "Return (START . END) spanning the entry block at point.
START is the beginning of the block's first line and END the
beginning of the line after the block.  Used as
`hl-line-range-function' so the whole block is highlighted."
  (save-excursion
    (while (and (multi-eca--continuation-line-p)
                (zerop (forward-line -1))))
    (let ((start (line-beginning-position)))
      (forward-line 1)
      (while (and (not (eobp)) (multi-eca--continuation-line-p))
        (forward-line 1))
      (cons start (point)))))

(defun multi-eca--window-width ()
  "Return the width in columns the dashboard lines must fit in.
That is the narrowest of the windows showing the dashboard buffer
on any frame.  While it is not displayed, fall back to
`multi-eca-sidebar-width'."
  (if-let* ((buf (get-buffer multi-eca-buffer-name))
            (windows (get-buffer-window-list buf nil t)))
      (apply #'min (mapcar #'window-max-chars-per-line windows))
    (if (floatp multi-eca-sidebar-width)
        (round (* multi-eca-sidebar-width (frame-width)))
      multi-eca-sidebar-width)))

(defun multi-eca--truncate (str width)
  "Return STR cut to at most WIDTH columns, ending in \"…\" when cut.
Text properties of the kept part are preserved and the ellipsis
carries the `face' of the last kept character."
  (cond
   ((<= width 0) "")
   ((<= (string-width str) width) str)
   (t (let* ((kept (truncate-string-to-width str (1- width)))
             (face (and (not (string-empty-p kept))
                        (get-text-property (1- (length kept)) 'face kept))))
        (concat kept (if face (propertize "…" 'face face) "…"))))))

(defun multi-eca--line (left right width)
  "Return a dashboard line of WIDTH columns with LEFT and RIGHT at its edges.
LEFT is truncated to leave RIGHT, flush right, one column of
padding at the right edge and at least two columns in between.
Without RIGHT the line is LEFT truncated to fit the padding."
  (if-let* ((right (multi-eca--non-empty right))
            (right-width (string-width right)))
      (concat (multi-eca--truncate left (- width 1 right-width 2))
              (propertize " " 'display
                          `(space :align-to (- right ,(1+ right-width))))
              right)
    (multi-eca--truncate left (1- width))))

(defun multi-eca--latest-quota (chats)
  "Return the most recently updated subscription quota among CHATS, or nil.
CHATS are chat entries.  Every chat buffer keeps its own copy of the
account-wide quota from its last usage update; the one with the
newest `:updatedAt' is the most accurate."
  (seq-reduce (lambda (best quota)
                (if (> (or (plist-get quota :updatedAt) 0)
                       (or (plist-get best :updatedAt) 0))
                    quota
                  best))
              (seq-keep (lambda (chat)
                          (let ((buf (plist-get chat :buffer)))
                            (and (buffer-live-p buf)
                                 (buffer-local-value 'eca-chat--quota buf))))
                        chats)
              nil))

(defun multi-eca--quota-string (chats)
  "Return the short quota summary of the newest quota among CHATS, or nil.
Keeps the usage-level faces set by `eca--quota-short-str'."
  (when-let* (((fboundp 'eca--quota-short-str))
              (quota (multi-eca--latest-quota chats))
              (str (ignore-errors (eca--quota-short-str quota))))
    (unless (string-empty-p str)
      str)))

(defun multi-eca--mode-line-escape (str)
  "Return STR with every `%' doubled, to show literally in the mode line.
Text properties of STR are kept."
  (replace-regexp-in-string "%" (lambda (m) (concat m m)) str t t))

(defun multi-eca--count-labels (entries)
  "Return the propertized chat count labels for ENTRIES.
In order: the chats needing the user (approval or question), working,
unread and idle, each in its status face; zero counts are skipped.
Without any chat the only label is \"no chats\"."
  (let* ((chats (seq-filter #'multi-eca--chat-line-p entries))
         (count (lambda (pred)
                  (seq-count (lambda (chat) (funcall pred (plist-get chat :status)))
                             chats)))
         (attention (funcall count #'multi-eca--attention-status-p))
         (working (funcall count (lambda (status) (eq status 'running))))
         (unread (funcall count (lambda (status) (eq status 'unread))))
         (idle (- (length chats) attention working unread)))
    (if (null chats)
        (list (propertize "no chats" 'face 'multi-eca-detail))
      (seq-keep (pcase-lambda (`(,n ,label ,face))
                  (unless (zerop n)
                    (propertize (format "%d %s" n label) 'face face)))
                `((,attention ,(if (= attention 1) "needs you" "need you")
                              multi-eca-chat-attention)
                  (,working "working" multi-eca-chat-running)
                  (,unread "unread" multi-eca-chat-unread)
                  (,idle "idle" multi-eca-detail))))))

(defun multi-eca--header-line (entries)
  "Return the summary of ENTRIES pinned in the dashboard header line.
Holds the chat counts from `multi-eca--count-labels', lined up with
the buffer text, and flush right the account-wide subscription quota
when a chat reported one, keeping its usage-level faces."
  (let ((quota (multi-eca--quota-string
                (seq-filter #'multi-eca--chat-line-p entries))))
    (multi-eca--mode-line-escape
     (concat (propertize " " 'display '(space :align-to 0))
             (string-join (multi-eca--count-labels entries) "   ")
             (and quota
                  (concat (propertize " " 'display
                                      `(space :align-to
                                              (- right ,(1+ (string-width quota)))))
                          quota))))))

(defun multi-eca--partition-groups (entries)
  "Partition flat ENTRIES into a list of (GROUP . CHATS) conses."
  (let (result current chats)
    (dolist (entry entries)
      (pcase (plist-get entry :type)
        ('group
         (when current
           (push (cons current (nreverse chats)) result))
         (setq current entry
               chats nil))
        ('chat (push entry chats))))
    (when current
      (push (cons current (nreverse chats)) result))
    (nreverse result)))

(defun multi-eca--status-style (status)
  "Return (GLYPH FACE VERB) describing chat STATUS.
VERB is what the chat waits for the user to do, or nil."
  (pcase status
    ('approval '("◉" multi-eca-chat-attention "approve"))
    ('question '("◉" multi-eca-chat-attention "answer"))
    ('running '("●" multi-eca-chat-running nil))
    ('unread '("●" multi-eca-chat-unread nil))
    (_ '("○" multi-eca-chat-idle nil))))

(defun multi-eca--non-empty (str)
  "Return STR when it is a non-empty string, else nil."
  (and (stringp str) (not (string-empty-p str)) str))

(defun multi-eca--elapsed-label (elapsed)
  "Return the elapsed-time label for ELAPSED, or nil when there is none.
ELAPSED is the string from `eca-chat-elapsed-str'; its trailing
ellipsis is dropped."
  (when-let* ((elapsed (multi-eca--non-empty elapsed)))
    (string-remove-suffix "…" elapsed)))

(defun multi-eca--context-face (percent)
  "Return the face for a context window PERCENT full.
Dim below `multi-eca-context-warning-percent', `warning' from it
and `error' from 90%."
  (cond
   ((>= percent 90) 'error)
   ((>= percent multi-eca-context-warning-percent) 'warning)
   (t 'multi-eca-detail)))

(defun multi-eca--chat-right (entry)
  "Return the right-aligned text of chat ENTRY's line, or nil.
That is how full its context window is, in its
`multi-eca--context-face', then its elapsed time, dim unless the
chat is mid-turn.  Either part may be missing."
  (let ((percent (plist-get entry :context-percent))
        (elapsed (multi-eca--elapsed-label (plist-get entry :elapsed))))
    (multi-eca--non-empty
     (string-join
      (delq nil
            (list (and percent
                       (propertize (format "ctx %d%%" percent)
                                   'face (multi-eca--context-face percent)))
                  (if (multi-eca--in-progress-status-p (plist-get entry :status))
                      elapsed
                    (and elapsed (propertize elapsed 'face 'multi-eca-detail)))))
      "  "))))

(defun multi-eca--chat-activity-text (entry)
  "Return what chat ENTRY does or waits for, with its faces, or nil.
A chat waiting on the user reads as what to do, in its status face,
then after two spaces the tool call waiting for it, without a face,
e.g. \"approve  $ git push\".  A running chat reads as its current
tool call, dim.  Any other chat has no text."
  (pcase-let* ((status (plist-get entry :status))
               (`(,_ ,face ,verb) (multi-eca--status-style status))
               (activity (multi-eca--non-empty (plist-get entry :activity))))
    (cond
     (verb (concat (propertize verb 'face face)
                   (and activity (concat "  " activity))))
     ((and activity (eq status 'running))
      (propertize activity 'face 'multi-eca-detail)))))

(defun multi-eca--chat-activity-line (entry width)
  "Return the second line of chat ENTRY, WIDTH columns wide.
That is four spaces, then `multi-eca--chat-activity-text' cut to
fit.  Without that text the line is the four spaces alone."
  (multi-eca--truncate (concat "    " (multi-eca--chat-activity-text entry))
                       (1- width)))

(defun multi-eca--render-chat (entry width)
  "Insert the two dashboard lines of chat ENTRY, WIDTH columns wide.
The first holds the visited chevron, status glyph and title, and
flush right `multi-eca--chat-right'.  The second is
`multi-eca--chat-activity-line': it is reserved for every chat, so
rows never shift when a tool call starts or ends."
  (pcase-let* ((`(,glyph ,face ,_) (multi-eca--status-style (plist-get entry :status)))
               (visited (when-let* ((buf (plist-get entry :buffer)))
                          (and (buffer-live-p buf) (get-buffer-window buf)))))
    (multi-eca--insert-block
     (list (multi-eca--line
            (concat (if visited (propertize "> " 'face 'multi-eca-chevron) "  ")
                    (propertize (concat glyph " " (plist-get entry :title)) 'face face))
            (multi-eca--chat-right entry)
            width)
           (multi-eca--chat-activity-line entry width))
     entry)))

(defun multi-eca--render-group (group chats width)
  "Insert the header line for GROUP, WIDTH columns wide, then its CHATS.
The header shows flush right the chat count of a collapsed group,
else the session status unless it is `started'.  Collapsed groups
render only the header line; an expanded group without chats says
so on a second line of its header block."
  (let* ((key (plist-get group :group-key))
         (collapsed (and key (gethash key multi-eca--collapsed)))
         (status (plist-get group :status))
         (right (cond
                 (collapsed (format "%d chat%s" (length chats)
                                    (if (= 1 (length chats)) "" "s")))
                 ((and status (not (eq status 'started))) (format "%s" status)))))
    (multi-eca--insert-block
     (cons (multi-eca--line
            (propertize (format "%s %s" (if collapsed "▶" "▼") (plist-get group :name))
                        'face 'multi-eca-group-heading)
            (and right (propertize right 'face 'multi-eca-detail))
            width)
           (unless (or collapsed chats)
             (list (propertize "  (no chats yet)" 'face 'multi-eca-detail))))
     group)
    (unless collapsed
      (dolist (chat chats)
        (multi-eca--render-chat chat width)))))

(defun multi-eca--render (entries width)
  "Render ENTRIES into the current (empty) dashboard buffer.
Lines are laid out for WIDTH columns and groups are separated by
one blank line."
  (if-let* ((groups (multi-eca--partition-groups entries)))
      (seq-do-indexed (pcase-lambda (`(,group . ,chats) index)
                        (unless (zerop index)
                          (insert "\n"))
                        (multi-eca--render-group group chats width))
                      groups)
    (multi-eca--insert-block
     (list (propertize "No ECA sessions.  Start one with M-x eca."
                       'face 'multi-eca-detail))
     nil)))

(defun multi-eca--folders-label (folders)
  "Return FOLDERS shortened to the first one and a count of the rest.
Nil without folders."
  (when folders
    (concat (abbreviate-file-name (car folders))
            (and (cdr folders) (format " +%d" (length (cdr folders)))))))

(defun multi-eca--inspector-string (entry)
  "Return the details of ENTRY shown in the dashboard mode line.
A chat shows its model, variant, usage and workspace folders; a
group its folders, else its name.  Empty without an entry."
  (pcase (plist-get entry :type)
    ('chat (string-join
            (seq-keep #'multi-eca--non-empty
                      (list (plist-get entry :model)
                            (plist-get entry :variant)
                            (plist-get entry :usage)
                            (multi-eca--folders-label (plist-get entry :folders))))
            " · "))
    ('group (or (multi-eca--non-empty (plist-get entry :subtitle))
                (plist-get entry :name)))
    (_ "")))

(defun multi-eca--mode-line ()
  "Return the mode line text detailing the entry at point.
It runs during redisplay, so an error yields an empty string."
  (condition-case nil
      (multi-eca--mode-line-escape
       (multi-eca--inspector-string (multi-eca--entry-at-point)))
    (error "")))

;;;; Refresh

(defun multi-eca--block-offset ()
  "Return how many lines point is below the first line of its entry block."
  (save-excursion
    (let ((offset 0))
      (while (and (multi-eca--continuation-line-p)
                  (zerop (forward-line -1)))
        (setq offset (1+ offset)))
      offset)))

(defun multi-eca--restore-point (key line &optional offset)
  "Move point to the line whose entry matches KEY, else to LINE.
With OFFSET, then move that many lines down inside the entry's
block, stopping at its last line, so point stays on the reserved
line of a chat across refreshes."
  (goto-char (point-min))
  (let ((found nil))
    (when key
      (while (and (not found) (not (eobp)))
        (if (equal key (multi-eca--entry-key (multi-eca--entry-at-point)))
            (setq found t)
          (forward-line 1))))
    (if found
        (dotimes (_ (or offset 0))
          (when (save-excursion
                  (and (zerop (forward-line 1))
                       (multi-eca--continuation-line-p)))
            (forward-line 1)))
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun multi-eca--refresh (&rest _)
  "Re-collect entries and re-render the dashboard, preserving point.
Each window keeps its scroll position and the line highlight is
redrawn, so the 1s elapsed-time ticker does not disturb the view."
  (setq multi-eca--refresh-timer nil)
  (when-let* ((buf (get-buffer multi-eca-buffer-name)))
    (with-current-buffer buf
      (let* ((key (multi-eca--entry-key (multi-eca--entry-at-point)))
             (line (line-number-at-pos))
             (offset (multi-eca--block-offset))
             (windows (get-buffer-window-list buf nil t))
             (starts (mapcar #'window-start windows))
             (width (multi-eca--window-width))
             (entries (multi-eca--collect-entries))
             (inhibit-read-only t))
        (erase-buffer)
        (multi-eca--render entries width)
        (setq multi-eca--rendered-width width)
        (setq-local header-line-format (multi-eca--header-line entries))
        (multi-eca--restore-point key line offset)
        (cl-mapc (lambda (window start)
                   (set-window-point window (point))
                   (set-window-start window (min start (point-max)) t))
                 windows starts)
        ;; Erasing the buffer collapsed the hl-line overlay.
        (when (bound-and-true-p hl-line-mode)
          (hl-line-highlight)))))
  (multi-eca--ensure-ticker))

(defun multi-eca--any-chat-running-p ()
  "Return non-nil when any chat of any session is loading."
  (seq-some (lambda (session)
              (seq-some (lambda (buf)
                          (eq (buffer-local-value 'eca-chat--chat-loading buf) t))
                        (multi-eca--session-live-chats session)))
            (eca-vals eca--sessions)))

(defun multi-eca--stop-ticker ()
  "Cancel the elapsed-time ticker timer."
  (when (timerp multi-eca--ticker-timer)
    (cancel-timer multi-eca--ticker-timer))
  (setq multi-eca--ticker-timer nil))

(defun multi-eca--ensure-ticker ()
  "Start or stop the 1s ticker based on visibility and running chats."
  (if (and (get-buffer-window multi-eca-buffer-name t)
           (multi-eca--any-chat-running-p))
      (unless (timerp multi-eca--ticker-timer)
        (setq multi-eca--ticker-timer
              (run-with-timer 1 1 #'multi-eca--tick)))
    (multi-eca--stop-ticker)))

(defun multi-eca--tick ()
  "Refresh the dashboard from the elapsed-time ticker.
Skip the ticks run where the text must not change, see
`eca--text-change-unsafe-p'.  Stop the ticker once the dashboard
is no longer displayed."
  (if (get-buffer-window multi-eca-buffer-name t)
      (unless (and (fboundp 'eca--text-change-unsafe-p)
                   (eca--text-change-unsafe-p))
        (multi-eca--refresh))
    (multi-eca--stop-ticker)))

(defun multi-eca--schedule-refresh (&rest _)
  "Schedule a debounced dashboard refresh.
No-op when the dashboard buffer does not exist."
  (when (or (get-buffer-window multi-eca-buffer-name t)
            (get-buffer multi-eca-buffer-name))
    (when (timerp multi-eca--refresh-timer)
      (cancel-timer multi-eca--refresh-timer))
    (setq multi-eca--refresh-timer
          (run-with-idle-timer 0.1 nil #'multi-eca--refresh))))

(defun multi-eca--on-status-change (session)
  "Schedule a dashboard refresh after a status transition of SESSION.
When the current buffer is a chat with a turn in progress, also drop
its manual unread mark: eca tracks whether the new response is read."
  (when (and multi-eca--marked-unread eca-chat--chat-loading)
    (multi-eca--unmark-unread (current-buffer) session))
  (multi-eca--schedule-refresh))

(defun multi-eca--marked-unread-p (&rest _)
  "Return non-nil when the current chat was marked unread by hand.
Installed as a before-until advice on `eca-chat--clear-unread', which
eca runs whenever the chat is shown, so the mark outlives previews."
  multi-eca--marked-unread)

(defun multi-eca--forget-unread-mark (&rest _)
  "Drop the manual unread mark of the chat about to be cleared.
Installed as a before advice on `eca-chat--clear', which then resets
eca's own unread state."
  (setq multi-eca--marked-unread nil))

(defun multi-eca--on-chat-kill ()
  "Schedule a dashboard refresh when an ECA chat buffer is killed."
  (when (derived-mode-p 'eca-chat-mode)
    (multi-eca--schedule-refresh)))

(defun multi-eca--on-chat-opened (&rest _)
  "Schedule a dashboard refresh when a chat is opened or forked.
Installed as an after advice on `eca-chat-opened' so new chats
\(forks, resumes, replays) appear in the dashboard immediately."
  (multi-eca--schedule-refresh))

(defun multi-eca--on-window-change (_frame)
  "Schedule a refresh when window contents change while visible.
Keeps the currently-visited chevron accurate when chat windows are
shown or hidden through any code path (RET, preview, `C-x 1',
window deletions)."
  (when (get-buffer-window multi-eca-buffer-name t)
    (multi-eca--schedule-refresh)))

(defun multi-eca--on-window-size-change (_window)
  "Schedule a refresh when the dashboard no longer fits its window.
Installed buffer-locally on `window-size-change-functions'; lines
are laid out for a fixed width, see `multi-eca--rendered-width'."
  (unless (eql (multi-eca--window-width) multi-eca--rendered-width)
    (multi-eca--schedule-refresh)))

(defun multi-eca--revert (&rest _)
  "Buffer-local `revert-buffer-function' for the dashboard."
  (multi-eca--refresh))

;;;; Context sync & preview

(defun multi-eca--sync-line-context (entry)
  "Pin `eca-session' resolution to ENTRY's session for this buffer.
Sets the buffer-local session-id cache and `default-directory', and
when ENTRY carries a chat buffer marks it as the session's last chat
buffer, so `eca-transient-menu' and eca commands act on the line at
point."
  (when-let* ((session (plist-get entry :session)))
    (setq-local eca--session-id-cache (eca--session-id session))
    (when-let* ((dir (car (eca--session-workspace-folders session))))
      (setq-local default-directory dir))
    (when-let* ((buf (plist-get entry :buffer)))
      (when (buffer-live-p buf)
        (setf (eca--session-last-chat-buffer session) buf)))))

(defun multi-eca--preview (entry)
  "Display ENTRY's chat buffer in the preview window without selecting it.
Skips work when the buffer is dead or already the last previewed one.
Moves the preview window point to the end only when the buffer was not
already visible."
  (setq multi-eca--preview-timer nil)
  (let ((buf (plist-get entry :buffer))
        (session (plist-get entry :session)))
    (when (and (buffer-live-p buf)
               (not (eq buf multi-eca--last-previewed)))
      (setq multi-eca--last-previewed buf)
      (when session
        (setf (eca--session-last-chat-buffer session) buf))
      (let* ((was-visible (get-buffer-window buf t))
             (window (display-buffer buf multi-eca-display-action)))
        (when (and window (not was-visible))
          (set-window-point window (with-current-buffer buf (point-max))))))))

(defun multi-eca--schedule-preview (entry)
  "Schedule a debounced preview of chat ENTRY."
  (when (timerp multi-eca--preview-timer)
    (cancel-timer multi-eca--preview-timer))
  (setq multi-eca--preview-timer
        (run-with-idle-timer multi-eca-preview-delay nil
                             #'multi-eca--preview entry)))

(defun multi-eca--post-command ()
  "Sync per-line context and schedule the chat preview after commands."
  (when-let* ((entry (multi-eca--entry-at-point)))
    (multi-eca--sync-line-context entry)
    (when (and multi-eca--follow
               (eq (plist-get entry :type) 'chat))
      (multi-eca--schedule-preview entry))))

;;;; Navigation

(defun multi-eca--find-line (step pred)
  "Return position of the nearest line in STEP direction matching PRED.
STEP is 1 to search forward or -1 to search backward.  PRED is called
with the entry of each candidate line; only the first line of each
entry block is a candidate.  Return nil when no line matches."
  (save-excursion
    (let (result)
      (while (and (not result)
                  (zerop (forward-line step)))
        (let ((entry (multi-eca--entry-at-point)))
          (when (and entry
                     (not (multi-eca--continuation-line-p))
                     (funcall pred entry))
            (setq result (point)))))
      result)))

(defun multi-eca--chat-line-p (entry)
  "Return non-nil when ENTRY is a chat entry."
  (eq (plist-get entry :type) 'chat))

(defun multi-eca--attention-line-p (entry)
  "Return non-nil when ENTRY is a chat entry worth jumping to.
That is an unread chat or one needing attention (approval or question)."
  (and (multi-eca--chat-line-p entry)
       (let ((status (plist-get entry :status)))
         (or (multi-eca--attention-status-p status)
             (eq status 'unread)))))

(defun multi-eca-next-chat ()
  "Move point to the next chat line."
  (interactive)
  (if-let* ((pos (multi-eca--find-line 1 #'multi-eca--chat-line-p)))
      (goto-char pos)
    (message "No more chats")))

(defun multi-eca-previous-chat ()
  "Move point to the previous chat line."
  (interactive)
  (if-let* ((pos (multi-eca--find-line -1 #'multi-eca--chat-line-p)))
      (goto-char pos)
    (message "No more chats")))

(defun multi-eca-next-attention ()
  "Move point to the next chat that needs attention or is unread."
  (interactive)
  (if-let* ((pos (multi-eca--find-line 1 #'multi-eca--attention-line-p)))
      (goto-char pos)
    (message "No chats need attention or are unread")))

(defun multi-eca-previous-attention ()
  "Move point to the previous chat that needs attention or is unread."
  (interactive)
  (if-let* ((pos (multi-eca--find-line -1 #'multi-eca--attention-line-p)))
      (goto-char pos)
    (message "No chats need attention or are unread")))

;;;; Commands

(defun multi-eca-refresh ()
  "Refresh the dashboard immediately."
  (interactive)
  (multi-eca--refresh))

(defun multi-eca-quit ()
  "Quit the dashboard, restoring the window layout saved on entry.
Buries the dashboard buffer and jumps back to the window
configuration and point captured by `multi-eca' before it went
fullscreen, like `magit-quit'.  Falls back to `quit-window' when
no configuration was saved."
  (interactive)
  (multi-eca--stop-ticker)
  (let ((prev multi-eca--previous-window-configuration))
    (setq multi-eca--previous-window-configuration nil)
    (if prev
        (progn
          (bury-buffer (current-buffer))
          (register-val-jump-to prev nil))
      (quit-window))))

(defun multi-eca--goto-group (id)
  "Move point to the group header line for session ID.
Return non-nil when the header was found."
  (goto-char (point-min))
  (let ((found nil))
    (while (and (not found) (not (eobp)))
      (let ((entry (multi-eca--entry-at-point)))
        (if (and (eq (plist-get entry :type) 'group)
                 (equal id (multi-eca--entry-key entry)))
            (setq found t)
          (forward-line 1))))
    found))

(defun multi-eca-toggle-fold ()
  "Toggle folding of the session group at point.
Point ends up on the group's header line, also when the fold was
toggled from one of the group's chat lines."
  (interactive)
  (let* ((entry (multi-eca--entry-at-point))
         (key (and entry (plist-get entry :group-key))))
    (unless key
      (user-error "No group at point"))
    (if (gethash key multi-eca--collapsed)
        (remhash key multi-eca--collapsed)
      (puthash key t multi-eca--collapsed))
    (multi-eca--refresh)
    (multi-eca--goto-group key)))

(defun multi-eca-tab ()
  "Toggle folding on a project line, otherwise jump to the next chat.
Mirrors TAB in Info buffers: on a project (group) header the
project's chats are folded or unfolded; on any other line point
moves to the next chat entry."
  (interactive)
  (let ((entry (multi-eca--entry-at-point)))
    (if (eq (plist-get entry :type) 'group)
        (multi-eca-toggle-fold)
      (multi-eca-next-chat))))

(defun multi-eca-toggle-follow ()
  "Toggle the cursor-follow chat preview in the dashboard."
  (interactive)
  (setq multi-eca--follow (not multi-eca--follow))
  (message "multi-eca follow %s" (if multi-eca--follow "enabled" "disabled")))

(defun multi-eca-preview ()
  "Toggle the preview of the chat at point without selecting its window.
When the chat is not visible, display it in the main area.  When it
is already visible, hide it: delete its window when another
main-area window remains, else (the sole main window next to the
sidebar) switch that window to its previous buffer."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (buf (plist-get entry :buffer))
         (win (get-buffer-window buf)))
    (if win
        (progn
          ;; Keep `multi-eca--last-previewed' pointing at BUF so the
          ;; cursor-follow preview does not immediately re-show the
          ;; window while point stays on this line.
          (setq multi-eca--last-previewed buf)
          (if (and (window-deletable-p win)
                   (cdr (multi-eca--main-windows)))
              (delete-window win)
            (switch-to-prev-buffer win)))
      (setq multi-eca--last-previewed nil)
      (multi-eca--preview entry))))

(defun multi-eca--focus-chat (buf session)
  "Select a window showing chat BUF of SESSION in the main area.
Reuses a window already showing BUF, else displays it via
`multi-eca-display-action'; falls back to
`eca-chat--switch-to-buffer' when no window could be used."
  (if-let* ((window (or (get-buffer-window buf)
                        (display-buffer buf multi-eca-display-action))))
      (progn
        (select-window window)
        (setf (eca--session-last-chat-buffer session) buf))
    (eca-chat--switch-to-buffer buf session)))

(defun multi-eca-visit ()
  "Focus the chat at point, or toggle folding when on a group header.
The chat is selected in the main area right of the dashboard
sidebar, reusing its window when already visible.  Visiting also
drops the manual unread mark, see `multi-eca-toggle-unread'."
  (interactive)
  (let ((entry (multi-eca--entry-at-point)))
    (pcase (and entry (plist-get entry :type))
      ('chat (let ((buf (plist-get entry :buffer))
                   (session (plist-get entry :session)))
               (when (buffer-live-p buf)
                 (multi-eca--unmark-unread buf session))
               (multi-eca--focus-chat buf session)))
      ('group (multi-eca-toggle-fold))
      (_ (user-error "Nothing at point")))))

(defun multi-eca--mark-unread (buf session)
  "Mark chat BUF of SESSION unread until `multi-eca--unmark-unread'."
  (with-current-buffer buf
    (setq multi-eca--marked-unread t)
    (setq-local eca-chat--unread t)
    (eca-chat--invalidate-tab-line-cache session)
    (eca-chat--force-tab-line-update)
    (eca-chat--notify-status-changed session)))

(defun multi-eca--unmark-unread (buf session)
  "Drop the manual unread mark of chat BUF of SESSION, making it read.
No-op when BUF has no such mark."
  (with-current-buffer buf
    (when multi-eca--marked-unread
      (setq multi-eca--marked-unread nil)
      (eca-chat--clear-unread session))))

(defun multi-eca-toggle-unread ()
  "Mark the chat at point unread, or drop the mark set that way.
Unlike the unread state eca sets itself, the mark survives showing
the chat, so the cursor-follow preview leaves it alone.  It lasts
until the chat starts a new turn or is cleared, this command runs
again, or \\<multi-eca-list-mode-map>\\[multi-eca-visit] visits the chat."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (buf (plist-get entry :buffer))
         (session (plist-get entry :session)))
    (cond
     ((buffer-local-value 'multi-eca--marked-unread buf)
      (multi-eca--unmark-unread buf session)
      (message "Marked %S as read" (plist-get entry :title)))
     ;; A stopping chat has no in-progress status, but eca still sets its
     ;; unread flag when the stop completes, which would undo the mark.
     ((or (buffer-local-value 'eca-chat--chat-loading buf)
          (multi-eca--in-progress-status-p (multi-eca--chat-status buf)))
      (user-error "Chat is still in progress"))
     (t
      (multi-eca--mark-unread buf session)
      (message "Marked %S as unread" (plist-get entry :title))))
    (multi-eca--refresh)))

(defun multi-eca-accept-tool-calls ()
  "Accept every pending tool call of the chat at point."
  (interactive)
  (let ((entry (multi-eca--chat-entry-at-point)))
    (multi-eca--sync-line-context entry)
    (if (fboundp 'eca-chat-tool-call-accept-all)
        (eca-chat-tool-call-accept-all)
      (user-error "Function `eca-chat-tool-call-accept-all' is not available"))))

(defun multi-eca-new-chat ()
  "Start a new chat in the session at point."
  (interactive)
  (let ((entry (multi-eca--entry-at-point)))
    (unless (and entry (plist-get entry :session))
      (user-error "No session at point"))
    (multi-eca--sync-line-context entry)
    (eca-chat-new)))

(defun multi-eca-close-chat ()
  "Close the chat buffer at point without deleting it server-side.
The chat history is preserved and can be reopened later via
`eca-chat-resume'.  Any window showing the chat switches to a
sibling chat first.  Use \\[multi-eca-delete-chat] to delete a
chat permanently."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (buf (plist-get entry :buffer))
         (session (plist-get entry :session))
         (chat-id (buffer-local-value 'eca-chat--id buf)))
    (when (y-or-n-p (format "Close chat %S (history kept, resumable)? "
                            (plist-get entry :title)))
      (when session
        (eca-chat--switch-windows-to-sibling session buf)
        (when chat-id
          (setf (eca--session-chats session)
                (eca-dissoc (eca--session-chats session) chat-id))))
      ;; Mark the chat closed so eca's `kill-buffer' hook neither prompts
      ;; about server-side deletion nor re-runs the cleanup done above.
      (with-current-buffer buf
        (setq-local eca-chat--closed t))
      (kill-buffer buf)
      (multi-eca--schedule-refresh))))

(defun multi-eca-delete-chat ()
  "Permanently delete the chat at point from the server, then refresh.
This removes the chat from the server history — it will no longer
be available via `eca-chat-resume'.  Use \\[multi-eca-close-chat]
to merely close the buffer while keeping the history."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (buf (plist-get entry :buffer)))
    (when (y-or-n-p (format "Permanently delete chat %S from server history? "
                            (plist-get entry :title)))
      (with-current-buffer buf
        (eca-chat-delete))
      (multi-eca--schedule-refresh))))

(defun multi-eca-rename-chat ()
  "Rename the chat at point, then refresh."
  (interactive)
  (let ((entry (multi-eca--chat-entry-at-point)))
    (multi-eca--sync-line-context entry)
    (call-interactively #'eca-chat-rename)
    (multi-eca--schedule-refresh)))

(defun multi-eca--chat-fork-candidates (buf)
  "Return fork-point candidates from the user messages of chat BUF.
Each element is (LABEL . CONTENT-ID), newest message first.  LABEL
is the numbered first line of the message, truncated for display."
  (with-current-buffer buf
    (let ((ovs (seq-sort-by
                #'overlay-start #'<
                (seq-filter
                 (lambda (ov) (overlay-get ov 'eca-chat--user-message-id))
                 (overlays-in (point-min) (point-max))))))
      (nreverse
       (seq-map-indexed
        (lambda (ov idx)
          (let* ((start (overlay-start ov))
                 (text (save-excursion
                         (goto-char start)
                         (buffer-substring-no-properties start (line-end-position)))))
            (cons (format "%d │ %s" (1+ idx)
                          (truncate-string-to-width (string-trim text) 70 nil nil "…"))
                  (overlay-get ov 'eca-chat--user-message-id))))
        ovs)))))

(defun multi-eca--fork-completion-table (labels)
  "Return a completion table over LABELS preserving their order."
  (lambda (string pred action)
    (if (eq action 'metadata)
        '(metadata (category . multi-eca-fork)
                   (display-sort-function . identity))
      (complete-with-action action labels string pred))))

(defun multi-eca-fork-chat ()
  "Fork the chat at point into a new chat.
Prompts for the fork point: \"latest\" copies the full chat history
and settings (the server's native /fork command), while picking a
user message forks the history up to and including that message,
dropping everything after it."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (buf (plist-get entry :buffer))
         (session (plist-get entry :session))
         (candidates (cons (cons "latest (full copy)" 'latest)
                           (multi-eca--chat-fork-candidates buf)))
         (choice (completing-read
                  "Fork from: "
                  (multi-eca--fork-completion-table (mapcar #'car candidates))
                  nil t))
         (target (cdr (assoc choice candidates))))
    (multi-eca--sync-line-context entry)
    (if (eq target 'latest)
        (eca-chat-send-prompt "/fork")
      (eca-api-request-sync
       session
       :method "chat/fork"
       :params (list :chatId (buffer-local-value 'eca-chat--id buf)
                     :contentId target)))
    (multi-eca--schedule-refresh)))

(defun multi-eca-select-model ()
  "Select the model used by the chat at point."
  (interactive)
  (let ((entry (multi-eca--chat-entry-at-point)))
    (multi-eca--sync-line-context entry)
    (call-interactively #'eca-chat-select-model)
    (multi-eca--schedule-refresh)))

(defun multi-eca-select-agent ()
  "Select the agent (behavior/prompt) used by the chat at point."
  (interactive)
  (let ((entry (multi-eca--chat-entry-at-point)))
    (multi-eca--sync-line-context entry)
    (call-interactively #'eca-chat-select-agent)
    (multi-eca--schedule-refresh)))

(defun multi-eca-compact-chat ()
  "Compact the chat at point via the server's /compact command.
Summarizes the chat so far, cleaning previous history to reduce
context.  Prompts for optional additional input guiding the
summary; leave it empty to compact with the default behavior."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (input (string-trim
                 (read-string "Compact additional input (optional): "))))
    (multi-eca--sync-line-context entry)
    (eca-chat-send-prompt
     (if (string-empty-p input)
         "/compact"
       (concat "/compact " input)))
    (multi-eca--schedule-refresh)))

(defun multi-eca--session-name-at-point (entry)
  "Return the project name of ENTRY's session, erroring when absent."
  (let ((session (and entry (plist-get entry :session))))
    (unless session
      (user-error "No session at point"))
    (eca--session-project-name session)))

(defun multi-eca-stop-session ()
  "Stop the ECA session at point after confirmation, then refresh.
Stopping shuts the server down and kills all its chat buffers."
  (interactive)
  (let* ((entry (multi-eca--entry-at-point))
         (name (multi-eca--session-name-at-point entry)))
    (when (y-or-n-p (format "Stop ECA session %S and kill its chats? " name))
      (multi-eca--sync-line-context entry)
      (eca-stop)
      (multi-eca--schedule-refresh))))

(defun multi-eca-restart-session ()
  "Restart the ECA session at point after confirmation, then refresh.
Restarting stops the server (killing its chat buffers) and starts
a fresh session for the same workspace."
  (interactive)
  (let* ((entry (multi-eca--entry-at-point))
         (name (multi-eca--session-name-at-point entry)))
    (when (y-or-n-p (format "Restart ECA session %S (kills its chats)? " name))
      (multi-eca--sync-line-context entry)
      (eca-restart)
      (multi-eca--schedule-refresh))))

;;;; Custom groups

(defun multi-eca-group-new (name)
  "Create an empty custom chat group called NAME."
  (interactive (list (read-string "New group name: ")))
  (let ((name (string-trim name)))
    (when (string-empty-p name)
      (user-error "Group name cannot be empty"))
    (when (assoc name multi-eca--custom-groups)
      (user-error "Group %S already exists" name))
    (setq multi-eca--custom-groups
          (append multi-eca--custom-groups (list (cons name nil))))
    (multi-eca--schedule-refresh)
    (message "Created group %S" name)))

(defun multi-eca--group-remove-chat (chat-id)
  "Remove CHAT-ID from every custom group."
  (setq multi-eca--custom-groups
        (mapcar (lambda (group)
                  (cons (car group) (delete chat-id (cdr group))))
                multi-eca--custom-groups)))

(defun multi-eca-group-add ()
  "Add the chat at point to a custom group.
Prompts with completion over the existing groups; entering a new
name creates that group.  A chat belongs to at most one group, so
it is moved when already grouped."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (chat-id (multi-eca--buffer-chat-id (plist-get entry :buffer)))
         (name (string-trim
                (completing-read "Add chat to group: "
                                 (mapcar #'car multi-eca--custom-groups)))))
    (when (string-empty-p name)
      (user-error "Group name cannot be empty"))
    (multi-eca--group-remove-chat chat-id)
    (unless (assoc name multi-eca--custom-groups)
      (setq multi-eca--custom-groups
            (append multi-eca--custom-groups (list (cons name nil)))))
    (let ((group (assoc name multi-eca--custom-groups)))
      (setcdr group (append (cdr group) (list chat-id))))
    (multi-eca--schedule-refresh)
    (message "Added %S to group %S" (plist-get entry :title) name)))

(defun multi-eca-group-remove ()
  "Remove the chat at point from its custom group after confirmation.
The chat returns to its project (session) group."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (chat-id (multi-eca--buffer-chat-id (plist-get entry :buffer)))
         (group (multi-eca--chat-custom-group chat-id)))
    (unless group
      (user-error "Chat is not in a custom group"))
    (when (y-or-n-p (format "Remove %S from group %S? "
                            (plist-get entry :title) group))
      (multi-eca--group-remove-chat chat-id)
      (multi-eca--schedule-refresh))))

(defun multi-eca-group-rename ()
  "Rename the custom group at point.
Fold state follows the group to its new name."
  (interactive)
  (let ((entry (multi-eca--entry-at-point)))
    (unless (and entry
                 (eq (plist-get entry :type) 'group)
                 (plist-get entry :custom))
      (user-error "No custom group at point"))
    (let* ((old (plist-get entry :name))
           (new (string-trim
                 (read-string (format "Rename group %S to: " old) old))))
      (when (string-empty-p new)
        (user-error "Group name cannot be empty"))
      (when (and (not (equal new old))
                 (assoc new multi-eca--custom-groups))
        (user-error "Group %S already exists" new))
      (setcar (assoc old multi-eca--custom-groups) new)
      (when (gethash old multi-eca--collapsed)
        (remhash old multi-eca--collapsed)
        (puthash new t multi-eca--collapsed))
      (multi-eca--refresh)
      (multi-eca--goto-group new)
      (message "Renamed group %S to %S" old new))))

(defun multi-eca-group-delete ()
  "Delete the custom group at point after confirmation.
Its chats return to their project (session) groups."
  (interactive)
  (let ((entry (multi-eca--entry-at-point)))
    (unless (and entry
                 (eq (plist-get entry :type) 'group)
                 (plist-get entry :custom))
      (user-error "No custom group at point"))
    (let ((name (plist-get entry :name)))
      (when (y-or-n-p (format "Delete group %S (chats return to their projects)? "
                              name))
        (setq multi-eca--custom-groups
              (assoc-delete-all name multi-eca--custom-groups))
        (remhash name multi-eca--collapsed)
        (multi-eca--refresh)))))

(transient-define-prefix multi-eca-group-menu ()
  "Manage custom chat groups in the multi-eca dashboard."
  ["Chat groups"
   ("n" "New group" multi-eca-group-new)
   ("a" "Add chat at point to a group" multi-eca-group-add)
   ("r" "Remove chat at point from its group" multi-eca-group-remove)
   ("R" "Rename group at point" multi-eca-group-rename)
   ("d" "Delete group at point" multi-eca-group-delete)])

;;;; Compose

(defvar-local multi-eca-compose--target-buffer nil
  "The chat buffer the composed prompt will be sent to.")

(defvar-local multi-eca-compose--session nil
  "The ECA session owning `multi-eca-compose--target-buffer'.")

(defun multi-eca-compose--yank-image-handler (type data)
  "Save clipboard image DATA of MIME TYPE and insert an @file mention.
Writes the image to a temporary eca-screenshot file, like the eca
chat buffer does, and inserts \"@/path/to/file \" at point so the
server picks it up as a file context when the prompt is sent."
  (let* ((extension (eca-chat-media--extension-for-type type))
         (output-path (make-temp-file "eca-screenshot-" nil
                                      (concat "." extension))))
    (condition-case err
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region data nil output-path nil 'silent))
          (insert "@" output-path " ")
          (message "Image added: %s (%s)" output-path
                   (file-size-human-readable
                    (file-attribute-size (file-attributes output-path)))))
      (error
       (user-error "Failed to save yanked image: %s"
                   (error-message-string err))))))

(defun multi-eca-compose--clipboard-image-p ()
  "Return non-nil when an image is available on the clipboard."
  (when-let* ((targets (and (display-graphic-p)
                            (gui-get-selection 'CLIPBOARD 'TARGETS))))
    (seq-some (lambda (type)
                (and (symbolp type)
                     (string-match-p "\\`image/" (symbol-name type))))
              (if (vectorp targets) (append targets nil) targets))))

(defun multi-eca-compose--suppress-chat-fields (orig-fn &rest args)
  "Call ORIG-FN with ARGS unless inside a compose buffer.
Around advice for eca's chat-field predicates
\(`eca-chat--point-at-new-context-p' and
`eca-chat--point-at-prompt-field-p'): they false-positive in
buffers without the chat overlays (the missing context-area start
point makes `line-number-at-pos' fall back to the current line),
which would route completion to chat-only code paths.  In compose
buffers they must simply report nil."
  (unless (derived-mode-p 'multi-eca-compose-mode)
    (apply orig-fn args)))

(defun multi-eca-compose-completion-at-point ()
  "Complete @context and #filepath mentions via the ECA server.
Reuses `eca-chat-completion-at-point' (chat/queryContext and
chat/queryFiles) against the compose buffer's target chat."
  (eca-chat-completion-at-point))

(defun multi-eca-compose-tab ()
  "Complete the @/# mention at point, else do markdown cycling.
With point after an @context or #filepath prefix this triggers
`completion-at-point'; anywhere else it behaves like TAB in
`markdown-mode'."
  (interactive)
  (if (eca-chat--completion-type-at-point)
      (completion-at-point)
    (call-interactively #'markdown-cycle)))

(defun multi-eca-compose-yank ()
  "Yank into the compose buffer, routing images through `yank-media'.
A clipboard image is saved to a temporary file and inserted as an
@file mention; anything else falls back to a plain `yank'."
  (interactive)
  (if (and (fboundp 'yank-media)
           yank-media--registered-handlers
           (multi-eca-compose--clipboard-image-p))
      (call-interactively #'yank-media)
    (call-interactively #'yank)))

(define-derived-mode multi-eca-compose-mode markdown-mode "ECA-Compose"
  "Major mode for composing a prompt destined for an ECA chat.
The target chat is captured when the buffer is created by
`multi-eca-compose'.  Yanking a clipboard image inserts an @file
mention pointing at a temporary screenshot file, mirroring the
eca chat buffer behavior.

\\{multi-eca-compose-mode-map}"
  (setq header-line-format
        (substitute-command-keys
         "Compose prompt: \\[multi-eca-compose-send] to send, \
\\[multi-eca-compose-cancel] to cancel"))
  ;; ECA server completion for @contexts and #filepaths, mirroring the
  ;; chat prompt setup including its completion-style overrides.
  (setq-local completion-at-point-functions
              (list #'multi-eca-compose-completion-at-point))
  (setq-local completion-category-overrides
              (cons '(eca-capf (styles basic substring))
                    completion-category-overrides))
  ;; Paste image from clipboard support, mirroring eca-chat-mode:
  ;; drop the handlers inherited from markdown-mode (which insert
  ;; markdown image links) and register the @file mention handler.
  (when (fboundp 'yank-media-handler)
    (setq-local yank-media--registered-handlers nil)
    (dolist (mime '("image/png" "image/jpeg" "image/jpg"
                    "image/gif" "image/webp"))
      (yank-media-handler mime #'multi-eca-compose--yank-image-handler))))

(define-key multi-eca-compose-mode-map (kbd "C-c C-c") #'multi-eca-compose-send)
(define-key multi-eca-compose-mode-map (kbd "C-c C-k") #'multi-eca-compose-cancel)
(define-key multi-eca-compose-mode-map [remap yank] #'multi-eca-compose-yank)
(define-key multi-eca-compose-mode-map (kbd "TAB") #'multi-eca-compose-tab)
(define-key multi-eca-compose-mode-map (kbd "<tab>") #'multi-eca-compose-tab)

(defun multi-eca-compose ()
  "Compose a prompt for the chat at point in a markdown buffer.
Opens a `multi-eca-compose-mode' buffer targeting the chat under
the cursor.  \\<multi-eca-compose-mode-map>\\[multi-eca-compose-send] \
sends the buffer content as a prompt to that chat;
\\[multi-eca-compose-cancel] discards it."
  (interactive)
  (let* ((entry (multi-eca--chat-entry-at-point))
         (target (plist-get entry :buffer))
         (session (plist-get entry :session))
         (title (plist-get entry :title))
         (buf (generate-new-buffer (format "*eca-compose: %s*" title))))
    (with-current-buffer buf
      (multi-eca-compose-mode)
      (setq multi-eca-compose--target-buffer target
            multi-eca-compose--session session)
      ;; Make `eca-session' resolve to the target's session from this
      ;; buffer, so the send path works regardless of where the compose
      ;; window ends up.
      (setq-local eca--session-id-cache (eca--session-id session))
      (when-let* ((dir (car (eca--session-workspace-folders session))))
        (setq-local default-directory dir))
      ;; Carry the target's chat id so @/# completion queries
      ;; (chat/queryContext, chat/queryFiles) run against that chat.
      (setq-local eca-chat--id
                  (buffer-local-value 'eca-chat--id target)))
    (pop-to-buffer buf)
    (message "Composing for %s" title)))

(defun multi-eca-compose-send ()
  "Send the composed prompt to the captured target chat.
Kills the compose buffer afterwards."
  (interactive)
  (let ((text (string-trim
               (buffer-substring-no-properties (point-min) (point-max))))
        (target multi-eca-compose--target-buffer)
        (session multi-eca-compose--session))
    (when (string-empty-p text)
      (user-error "Nothing to send"))
    (unless (buffer-live-p target)
      (user-error "The target chat buffer no longer exists"))
    (setf (eca--session-last-chat-buffer session) target)
    (eca-chat-send-prompt text)
    (quit-window t)
    (message "Prompt sent to %s" (buffer-name target))))

(defun multi-eca-compose-cancel ()
  "Discard the composed prompt and kill the compose buffer."
  (interactive)
  (quit-window t)
  (message "Compose cancelled"))

;;;; Major mode

(defvar multi-eca-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'multi-eca-visit)
    (define-key map (kbd "TAB") #'multi-eca-tab)
    (define-key map (kbd "<tab>") #'multi-eca-tab)
    (define-key map (kbd "<backtab>") #'multi-eca-previous-chat)
    (define-key map (kbd "SPC") #'multi-eca-preview)
    (define-key map (kbd "g") #'multi-eca-refresh)
    (define-key map (kbd "n") #'multi-eca-next-chat)
    (define-key map (kbd "p") #'multi-eca-previous-chat)
    (define-key map (kbd "<down>") #'multi-eca-next-chat)
    (define-key map (kbd "<up>") #'multi-eca-previous-chat)
    (define-key map (kbd "M-n") #'multi-eca-next-attention)
    (define-key map (kbd "M-p") #'multi-eca-previous-attention)
    (define-key map (kbd "f") #'multi-eca-toggle-follow)
    (define-key map (kbd "u") #'multi-eca-toggle-unread)
    (define-key map (kbd "a") #'multi-eca-accept-tool-calls)
    (define-key map (kbd "+") #'multi-eca-new-chat)
    ;; Same key as `eca-chat-new' in eca chat buffers.
    (define-key map (kbd "C-c C-n") #'multi-eca-new-chat)
    (define-key map (kbd "k") #'multi-eca-close-chat)
    (define-key map (kbd "D") #'multi-eca-delete-chat)
    (define-key map (kbd "G") #'multi-eca-group-menu)
    (define-key map (kbd "d") #'multi-eca-group-delete)
    (define-key map (kbd "M") #'multi-eca-select-model)
    (define-key map (kbd "V") #'multi-eca-select-agent)
    (define-key map (kbd "c") #'multi-eca-compose)
    (define-key map (kbd "C") #'multi-eca-compact-chat)
    (define-key map (kbd "F") #'multi-eca-fork-chat)
    (define-key map (kbd "r") #'multi-eca-rename-chat)
    (define-key map (kbd "R") #'multi-eca-rename-chat)
    (define-key map (kbd "S") #'multi-eca-stop-session)
    (define-key map (kbd "X") #'multi-eca-restart-session)
    (define-key map (kbd "q") #'multi-eca-quit)
    map)
  "Keymap for `multi-eca-list-mode'.")

(define-derived-mode multi-eca-list-mode special-mode "Multi-ECA"
  "Major mode for the global ECA sessions and chats dashboard.

\\{multi-eca-list-mode-map}"
  (setq-local truncate-lines t
              revert-buffer-function #'multi-eca--revert)
  (setq-local hl-line-range-function #'multi-eca--entry-range)
  ;; Details of the entry at point; `mode-line-misc-info' is kept for
  ;; the global indicators living there.
  (setq-local mode-line-format
              (if (boundp 'mode-line-format-right-align)
                  '(" " (:eval (multi-eca--mode-line))
                    mode-line-format-right-align mode-line-misc-info " ")
                '(" " (:eval (multi-eca--mode-line)) "  " mode-line-misc-info)))
  (hl-line-mode 1)
  (add-hook 'post-command-hook #'multi-eca--post-command nil t)
  (add-hook 'window-size-change-functions #'multi-eca--on-window-size-change nil t))

;;;###autoload
(defun multi-eca ()
  "Open the global ECA dashboard listing all sessions and chats.
The dashboard is a narrow left sidebar; chats show in the main
area to its right, starting with the chat at point.  When
`multi-eca-fullscreen' is non-nil, the current window configuration
is saved first and the sidebar plus one main window take over the
frame; \\<multi-eca-list-mode-map>\\[multi-eca-quit] restores it."
  (interactive)
  (require 'eca-util)
  (require 'eca-chat)
  (require 'eca)
  (let ((buf (get-buffer-create multi-eca-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'multi-eca-list-mode)
        (multi-eca-list-mode))
      (multi-eca--refresh))
    (if-let* ((window (get-buffer-window buf)))
        (select-window window)
      (when multi-eca-fullscreen
        (setq multi-eca--previous-window-configuration
              (list (current-window-configuration) (point-marker)))
        (multi-eca--single-main-window))
      (pop-to-buffer buf (multi-eca--list-display-action))
      ;; Lay the lines out again, now for the width of the real window.
      (multi-eca--refresh))
    (with-current-buffer buf
      (unless (multi-eca--chat-line-p (multi-eca--entry-at-point))
        (when-let* ((pos (save-excursion
                           (goto-char (point-min))
                           (multi-eca--find-line 1 #'multi-eca--chat-line-p))))
          (goto-char pos)))
      (setq multi-eca--last-previewed nil)
      (when-let* ((entry (multi-eca--entry-at-point))
                  ((multi-eca--chat-line-p entry)))
        (multi-eca--preview entry)))))

;;;; Global hooks (added once at load; refresh no-ops when buffer is absent)

(add-hook 'eca-chat-session-status-changed-functions #'multi-eca--on-status-change)
(add-hook 'eca-chat-tool-call-functions #'multi-eca--on-tool-call)
(add-hook 'eca-after-initialize-hook #'multi-eca--schedule-refresh)
(add-hook 'kill-buffer-hook #'multi-eca--on-chat-kill)
(add-hook 'window-buffer-change-functions #'multi-eca--on-window-change)
(advice-add 'eca-chat-opened :after #'multi-eca--on-chat-opened)
(advice-add 'eca-chat--clear-unread :before-until #'multi-eca--marked-unread-p)
(advice-add 'eca-chat--clear :before #'multi-eca--forget-unread-mark)
(advice-add 'eca-chat--point-at-new-context-p :around
            #'multi-eca-compose--suppress-chat-fields)
(advice-add 'eca-chat--point-at-prompt-field-p :around
            #'multi-eca-compose--suppress-chat-fields)

(provide 'multi-eca)
;;; multi-eca.el ends here