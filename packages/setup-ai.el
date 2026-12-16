;;; setup-ai.el --- AI tooling configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Configuration for AI-related packages.
;;
;; Sections:
;;   0. agent protocol — standardized keys across all harnesses
;;   1. eca            — editor-code-assistant/eca-emacs
;;   2. claude-code-ide — manzaltu/claude-code-ide.el (parsnips' ghostel fork)
;;   3. agent-shell    — xenodium/agent-shell, ACP-based
;;   4. pilish — dnouri/pilish
;;
;; Standard keys (active globally when `agent-mode' is on):
;;   C-c e   toggle the current harness's chat window (and focus it)
;;   C-c i   send region (or prompted text) to the current harness
;;   C-c .   open the current harness's menu
;;   C-c ,   switch the global harness default
;;   C-c m   open the multi-eca dashboard (global session/chat list)
;;
;; Standard in-buffer keys (active in every harness's chat/input buffer):
;;   C-c .     open menu
;;   C-c C-k   interrupt / abort generation
;;   C-c C-n   new session
;;   C-c C-f   pick / switch session
;;
;; Queueing a message (send-when-idle semantics) is available via the harness
;; transient menu (`C-c .` then RET in agent-shell).
;;
;; "The current harness" is resolved by `agent--active-backend' in three
;; tiers:
;;   1. if point is inside a harness chat buffer, that harness wins;
;;   2. else the value of `agent-current' (settable per-project via
;;      .dir-locals.el thanks to its :safe predicate);
;;   3. else the defcustom default.

;;; Code:

(require 'transient)
(require 'package)
(require 'buffers)

;; Forward declarations — the underlying packages are loaded lazily via
;; use-package, so the dispatcher references them before they are defined.
(declare-function eca-chat-toggle-window "eca-chat")
(declare-function eca-chat-add-context-to-user-prompt "eca-chat")
(declare-function eca-chat-send-prompt "eca-chat")
(declare-function eca-chat-add-filepath-to-user-prompt "eca-chat")
(declare-function eca-transient-menu "eca")
(declare-function eca-chat-stop-prompt "eca-chat")
(declare-function eca-chat-new "eca-chat")
(declare-function eca-chat-select "eca-chat")

;; multi-eca — global "AI ibuffer" dashboard (packages/multi-eca.el).  Loaded
;; lazily on first use; loading it pulls in the eca libraries it renders from.
(autoload 'multi-eca "multi-eca"
  "Display a global dashboard of all ECA sessions and chats." t)

(declare-function agent-shell "agent-shell")
(declare-function agent-shell-menu "agent-shell")
(declare-function agent-shell-interrupt "agent-shell")
(declare-function agent-shell-new-shell "agent-shell")
(declare-function agent-shell-other-buffer "agent-shell")
(declare-function agent-shell-send-region "agent-shell" (&optional pick-shell))
(declare-function agent-shell-send-file "agent-shell" (&optional prompt-for-file pick-shell))
(declare-function agent-shell-prompt-queue "agent-shell")
(declare-function pilish-queue-steering "pilish")
(declare-function agent-shell-project-buffers "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell--display-buffer "agent-shell")

(declare-function claude-code-ide "claude-code-ide")
(declare-function claude-code-ide-emacs-tools-setup "claude-code-ide-emacs-tools")
(declare-function claude-code-ide-toggle "claude-code-ide")
(declare-function claude-code-ide-menu "claude-code-ide")
(declare-function claude-code-ide-send-escape "claude-code-ide")
(declare-function claude-code-ide-send-prompt "claude-code-ide")
(declare-function claude-code-ide-insert-at-mentioned "claude-code-ide")
(declare-function claude-code-ide-list-sessions "claude-code-ide")

(declare-function pilish "pilish")
(declare-function pilish-menu "pilish")
(declare-function pilish-abort "pilish")
(declare-function pilish-new-session "pilish")
(declare-function pilish-session-browser "pilish")

;; Variables referenced before their defining package loads (silence the
;; byte-compiler's free-variable warnings; the real definitions live in eca).
(defvar eca-chat--context-completion-cache)
(defvar eca-chat--file-completion-cache)

;; ─────────────────────────────────────────────────────────────────────────────
;; 0. Agent protocol
;; ─────────────────────────────────────────────────────────────────────────────

(defgroup agent nil
  "Unified keymap and dispatch across AI coding-agent harnesses."
  :group 'tools
  :prefix "agent-")

(defconst agent-backends '(eca agent-shell pi claude-code-ide)
  "Known agent backends, in display order.")

(defcustom agent-current 'eca
  "Which agent harness the standard keys target by default.
Override per-project via `.dir-locals.el':
  ((nil . ((agent-current . eca))))"
  :type '(choice (const eca)
                 (const agent-shell)
                 (const pi)
                 (const claude-code-ide))
  :safe (lambda (v) (memq v agent-backends))
  :group 'agent)

(defvar-local agent--claude-buffer-p nil
  "Non-nil in buffers created by claude-code-ide.
Set by an after-advice on `claude-code-ide' because the package does not
define its own major mode — the buffer inherits from vterm/eat/ghostel.")

(defun agent--active-backend ()
  "Resolve the agent backend for the current buffer.
Inside a harness chat/input buffer the backend is inferred from the major
mode; elsewhere the value of `agent-current' is used."
  (cond
   ((derived-mode-p 'eca-chat-mode 'multi-eca-list-mode) 'eca)
   ((derived-mode-p 'agent-shell-mode) 'agent-shell)
   ((derived-mode-p 'pilish-chat-mode
                    'pilish-input-mode) 'pi)
   (agent--claude-buffer-p 'claude-code-ide)
   (t agent-current)))

(defun agent--label (backend)
  "Return a human-readable label for BACKEND."
  (pcase backend
    ('eca             "ECA")
    ('agent-shell     "agent-shell")
    ('pi              "pi")
    ('claude-code-ide "Claude Code IDE")
    (_ (symbol-name backend))))

(defun agent-toggle-window ()
  "Toggle the chat window of the current agent backend and focus it."
  (interactive)
  (pcase (agent--active-backend)
    ('eca             (call-interactively #'my/eca-toggle))
    ('agent-shell     (call-interactively #'my/agent-shell-toggle))
    ('pi              (call-interactively #'my/pilish-toggle))
    ('claude-code-ide (call-interactively #'claude-code-ide-toggle))
    (backend (user-error "Unknown agent backend: %s" backend))))

(defun agent-send-chat-context-dwim (beg end)
  "Send context to the current agent in a DWIM manner.
BEG and END bound the active region, or are nil when no region is active.
They are resolved in the `interactive' form rather than via the \"r\" spec so
the command never errors with \"The mark is not set\" in buffers that have
never had a mark.
Resolution order:
  1. With an active region BEG..END, delegate to the backend's region-sender
     (which is expected to toggle/focus its chat window).
  2. With no region but visiting a file, send a reference to that file.
     Most harnesses accept an @path/to/file mention; each backend's native
     file-sender handles the current buffer's file.
  3. Otherwise (a non-file buffer), read free-form text from the minibuffer
     and send it as a prompt."
  (interactive (if (use-region-p)
                   (list (region-beginning) (region-end))
                 (list nil nil)))
  (let ((backend (agent--active-backend)))
    (cond
     ;; 1. Region selected → send the region.
     ((use-region-p)
      (pcase backend
        ('eca             (call-interactively #'eca-chat-add-context-to-user-prompt))
        ('agent-shell     (call-interactively #'agent-shell-send-region))
        ('pi              (my/pi-send-dwim beg end))
        ('claude-code-ide (call-interactively #'claude-code-ide-insert-at-mentioned))
        (_ (user-error "Unknown agent backend: %s" backend))))
     ;; 2. No region, but visiting a file → send the file itself.
     ((buffer-file-name)
      (pcase backend
        ('eca             (call-interactively #'eca-chat-add-filepath-to-user-prompt))
        ('agent-shell     (call-interactively #'agent-shell-send-file))
        ('pi              (my/pi-send-file))
        ('claude-code-ide (call-interactively #'claude-code-ide-insert-at-mentioned))
        (_ (user-error "Unknown agent backend: %s" backend))))
     ;; 3. Non-file buffer → prompt for free-form text.
     (t
      (let ((text (read-string (format "Send to %s: " (agent--label backend)))))
        (unless (string-empty-p text)
          (pcase backend
            ('eca             (eca-chat-send-prompt text))
            ('agent-shell     (progn (my/agent-shell-toggle)
                                     (insert text)))
            ('pi              (my/pi-send-to-input (concat text "\n")))
            ('claude-code-ide (claude-code-ide-send-prompt text))
            (_ (user-error "Unknown agent backend: %s" backend)))))))))

(defun agent-open-menu ()
  "Open the transient menu of the current agent backend."
  (interactive)
  (pcase (agent--active-backend)
    ('eca             (call-interactively #'eca-transient-menu))
    ('agent-shell     (call-interactively #'agent-shell-menu))
    ('pi              (call-interactively #'pilish-menu))
    ('claude-code-ide (call-interactively #'claude-code-ide-menu))
    (backend (user-error "Unknown agent backend: %s" backend))))

(defun agent-interrupt ()
  "Stop the in-progress generation for the current agent backend."
  (interactive)
  (pcase (agent--active-backend)
    ('eca             (call-interactively #'eca-chat-stop-prompt))
    ('agent-shell     (call-interactively #'agent-shell-interrupt))
    ('pi              (call-interactively #'pilish-abort))
    ('claude-code-ide (call-interactively #'claude-code-ide-send-escape))
    (backend (user-error "Unknown agent backend: %s" backend))))

(defun agent-new-session ()
  "Start a new session with the current agent backend."
  (interactive)
  (pcase (agent--active-backend)
    ('eca             (call-interactively #'eca-chat-new))
    ('agent-shell     (call-interactively #'agent-shell-new-shell))
    ('pi              (call-interactively #'pilish-new-session))
    ('claude-code-ide (call-interactively #'claude-code-ide))
    (backend (user-error "Unknown agent backend: %s" backend))))

(defun agent-switch-session ()
  "Pick among existing sessions of the current agent backend."
  (interactive)
  (pcase (agent--active-backend)
    ('eca             (call-interactively #'eca-chat-select))
    ('agent-shell     (call-interactively #'agent-shell-other-buffer))
    ('pi              (call-interactively #'pilish-session-browser))
    ('claude-code-ide (call-interactively #'claude-code-ide-list-sessions))
    (backend (user-error "Unknown agent backend: %s" backend))))

(defun agent-queue-message ()
  "Queue a message to the current agent backend (send now if idle).
Queueing is only supported by agent-shell and pi; ECA and claude-code-ide
do not expose a queue API."
  (interactive)
  (pcase (agent--active-backend)
    ('agent-shell     (call-interactively #'agent-shell-prompt-queue))
    ('pi              (call-interactively #'pilish-queue-steering))
    ('eca             (user-error "Queue not supported for ECA"))
    ('claude-code-ide (user-error "Queue not supported for Claude Code IDE"))
    (backend          (user-error "Queue not supported for backend: %s" backend))))

(defun agent-switch-backend ()
  "Interactively set `agent-current' for this Emacs session."
  (interactive)
  (let* ((choice (completing-read
                  "Set default agent backend: "
                  (mapcar #'symbol-name agent-backends)
                  nil t nil nil
                  (symbol-name agent-current))))
    (setq agent-current (intern choice))
    (message "Agent backend: %s" (agent--label agent-current))))

(defvar agent-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c .")   #'agent-open-menu)
    (define-key map (kbd "C-c C-k") #'agent-interrupt)
    (define-key map (kbd "C-c C-n") #'agent-new-session)
    (define-key map (kbd "C-c C-f") #'agent-switch-session)
    map)
  "Keymap for `agent-chat-mode', active inside harness chat/input buffers.")

(define-minor-mode agent-chat-mode
  "Minor mode installed in every agent harness chat/input buffer.
Provides a consistent set of keybindings across eca, agent-shell,
pilish, and claude-code-ide buffers."
  :lighter " Agent"
  :keymap agent-chat-mode-map)

(defvar agent-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c e") #'agent-toggle-window)
    (define-key map (kbd "C-c i") #'agent-send-chat-context-dwim)
    (define-key map (kbd "C-c .") #'agent-open-menu)
    (define-key map (kbd "C-c ,") #'agent-switch-backend)
    (define-key map (kbd "C-c m") #'multi-eca)
    map)
  "Global keymap for `agent-mode'.")

(define-minor-mode agent-mode
  "Global minor mode installing the unified agent-harness keybindings."
  :global t
  :lighter nil
  :keymap agent-mode-map)

(agent-mode 1)

;; ─────────────────────────────────────────────────────────────────────────────
;; 1. eca — Editor Code Assistant
;; ─────────────────────────────────────────────────────────────────────────────

(defun my/eca-fix-autoloads ()
  "Regenerate ECA autoloads if broken by package-vc.
package-vc sometimes produces an empty autoloads file with no actual
autoload forms — just the `load-path' boilerplate.  Detect by absence of
any `(autoload' form and regenerate if needed."
  (when-let* ((pkg-dir (and (package-installed-p 'eca)
                            (package-desc-dir (cadr (assq 'eca package-alist)))))
              (autoloads-file (expand-file-name "eca-autoloads.el" pkg-dir)))
    (when (and (file-exists-p autoloads-file)
               (with-temp-buffer
                 (insert-file-contents autoloads-file)
                 (not (search-forward "(autoload " nil t))))
      (message "ECA: Regenerating missing autoloads...")
      (package-generate-autoloads "eca" pkg-dir)
      (load autoloads-file nil t)
      (message "ECA: Autoloads regenerated successfully."))))

(defun my/eca-recover-completion-item (item)
  "Return ITEM with `eca-chat-completion-item' text property restored if missing.
Some completion UIs (e.g. `consult-completion-in-region') call `completing-read'
and insert the returned string without text properties.  This searches the
buffer-local completion caches for a candidate whose plain text matches ITEM
and returns the original propertized string."
  (if (get-text-property 0 'eca-chat-completion-item item)
      item
    (let ((found nil))
      (dolist (cache (list eca-chat--context-completion-cache
                           eca-chat--file-completion-cache))
        (unless found
          (maphash (lambda (_query candidates)
                     (unless found
                       (setq found (seq-find
                                    (lambda (c)
                                      (string= (substring-no-properties c) item))
                                    candidates))))
                   cache)))
      (or found item))))

(defun my/eca-chat-mode-hook ()
  "Disable various minor modes in ECA chat buffers for cleaner experience."
  (when (fboundp 'denote-rename-buffer-mode) (denote-rename-buffer-mode -1)))

(my/eca-fix-autoloads)

(defvar my/eca-anthropic-api-url nil
  "Anthropic base URL for the ECA server of a project, or nil.
Set it in a project's .dir-locals.el, e.g. to the course's request
logger:  ((nil . ((my/eca-anthropic-api-url . \"http://localhost:8787\"))))
See `my/eca-server-env-wrapper' for how it is used.")
(put 'my/eca-anthropic-api-url 'safe-local-variable #'string-or-null-p)

(defun my/eca--dir-local (root var)
  "Return VAR's .dir-locals.el value for directory ROOT, or nil.
Read for ROOT itself rather than the current buffer, because ECA may
start its server from a chat buffer, which loads no dir-locals."
  (with-temp-buffer
    (setq default-directory (file-name-as-directory root))
    (let ((enable-local-variables :safe))
      (hack-dir-local-variables-non-file-buffer))
    (and (local-variable-p var) (symbol-value var))))

(require 'url-parse)

(defun my/eca--listening-p (url)
  "Return non-nil when something accepts connections at URL's host and port."
  (let ((parsed (url-generic-parse-url url)))
    (condition-case nil
        (progn (delete-process
                (open-network-stream "eca-url-probe" nil (url-host parsed)
                                     (url-port parsed)))
               t)
      (error nil))))

(defun my/eca-server-env-wrapper (command roots)
  "Give the ECA server COMMAND the ANTHROPIC_API_URL its project asks for.
Used as `eca-process-wrapper-function'.  The URL is
`my/eca-anthropic-api-url' from the .dir-locals.el of the first
workspace in ROOTS.  It is used only when something listens there at
startup, so ECA still works with the logger off; run `eca-restart'
after starting or stopping it.  Only the server gets the variable."
  (let ((url (seq-some (lambda (root)
                         (my/eca--dir-local root 'my/eca-anthropic-api-url))
                       roots)))
    (if (and url (my/eca--listening-p url))
        (progn
          (message "ECA: Anthropic traffic -> %s" url)
          (append (list "env" (concat "ANTHROPIC_API_URL=" url)) command))
      command)))

;; TEMPORARY (2026-12-14): eca installs from the `emacs-config' branch of
;; my fork, which is upstream master plus my unmerged fix rendering
;; `ask_user' questions as Markdown:
;;   https://github.com/editor-code-assistant/eca-emacs/pull/356
;; To update eca meanwhile, run `my/eca-fork-sync!' instead of
;; `package-vc-upgrade': it merges upstream into the branch, pushes it and
;; upgrades, or tells when the PR is merged.  Then switch back:
;;   1. :vc below -> "https://github.com/editor-code-assistant/eca-emacs"
;;      :branch "master";
;;   2. in elpa/eca: git remote set-url origin <upstream url> &&
;;      git checkout -B master --track origin/master, then
;;      M-x package-vc-rebuild eca (`use-package' never reinstalls an
;;      installed package, so the :vc change alone does nothing);
;;   3. delete `my/eca-fork-sync!' and this comment.
(defconst my/eca-fork-pr 356
  "Number of my open eca-emacs PR that the fork branch carries.")

(defconst my/eca-fork-checkout
  (expand-file-name "~/workspace/eca-emacs-worktrees/emacs-config/")
  "Worktree of the `emacs-config' branch of my eca-emacs fork.
Its remotes are `origin', my fork, and `upstream'.")

(defun my/eca--fork-git (&rest args)
  "Run git with ARGS in `my/eca-fork-checkout'.
Return a cons of its exit code and its trimmed output."
  (let ((default-directory my/eca-fork-checkout))
    (with-temp-buffer
      (cons (apply #'call-process "git" nil t nil args)
            (string-trim (buffer-string))))))

(defun my/eca-fork-sync! ()
  "Update eca from my fork, with the changes of upstream merged in.
When PR `my/eca-fork-pr' is merged, only say so: then eca should
install from upstream again, see the comment above `use-package eca'.
Otherwise merge upstream master and the PR branch into the
`emacs-config' branch, push it to my fork and upgrade eca from it."
  (interactive)
  (let ((state (string-trim
                (shell-command-to-string
                 (format "gh pr view %d --repo editor-code-assistant/eca-emacs \
--json state --jq .state" my/eca-fork-pr)))))
    (if (equal state "MERGED")
        (message "eca-emacs PR #%d is merged: switch eca back to upstream, \
see setup-ai.el" my/eca-fork-pr)
      (pcase-dolist (`(,step . ,args)
                     '(("fetch" "fetch" "--multiple" "upstream" "origin")
                       ("merge" "merge" "--no-edit" "upstream/master")
                       ("merge" "merge" "--no-edit"
                        "origin/fix/ask-question-markdown")
                       ("push" "push" "origin" "HEAD:emacs-config")))
        (pcase-let ((`(,exit . ,output) (apply #'my/eca--fork-git args)))
          (unless (zerop exit)
            (when (equal step "merge")
              (my/eca--fork-git "merge" "--abort"))
            (user-error "eca fork: git %s failed in %s: %s"
                        step my/eca-fork-checkout output))))
      (package-vc-upgrade (cadr (assq 'eca package-alist)))
      (message "eca upgraded from my fork (PR #%d: %s); restart Emacs to load it"
               my/eca-fork-pr (if (string-empty-p state) "state unknown" state)))))

(use-package eca
  :vc (:url "https://github.com/ovistoica/eca-emacs" :branch "emacs-config" :rev :newest)

  :defines (eca-chat-focus-on-open
            eca-chat-mode-map)
  :functions (eca-session
              eca-chat--get-last-buffer
              eca-chat--display-buffer
              eca-chat-send-prompt
              eca-chat--expandable-content-toggle
              eca-chat--add-expandable-content
              eca-chat-content-received)
  :preface
  (defun my/eca-send-prompt-from-minibuffer ()
    "Prompt for a message in the minibuffer and send it to the current ECA chat."
    (interactive)
    (let ((prompt (read-string "ECA Prompt: ")))
      (when (and prompt (not (string-empty-p prompt)))
        (eca-chat-send-prompt prompt))))

  (defun my/agent--balance-window-width (window)
    "Resize side WINDOW to an equal share of the frame columns.
Matches the `balance-windows' behavior used by `my/split-window-right'
and `my/delete-window', which never resizes side windows: WINDOW gets
the width of a balanced main window, and the remaining main windows
are re-balanced afterwards."
    (let* ((frame (window-frame window))
           (total (window-total-width (frame-root-window frame)))
           (mains (seq-remove
                   (lambda (w)
                     (or (eq w window)
                         (window-parameter w 'window-side)))
                   (window-list frame 'no-minibuffer)))
           (share (/ total (1+ (length mains))))
           (delta (- share (window-total-width window))))
      (unless (zerop delta)
        (ignore-errors (window-resize window delta t t)))
      (balance-windows (window-main-window frame))))

  (defun my/eca--display-buffer (buffer &optional focus)
    "Display ECA chat BUFFER as a dismissible right side window.
Unlike `eca-chat--display-buffer', the window does NOT carry the
`no-delete-other-windows' parameter, so `C-x 1' and full-screen
commands (magit, etc.) can close it normally.  The window takes a
balanced, equal share of the frame width.
When FOCUS is non-nil, select the window after displaying it."
    (let* ((action '((display-buffer-in-side-window)
                     (side . right)
                     (slot . 0)
                     (window-width . my/agent--balance-window-width)))
           (win (display-buffer buffer action)))
      (when (and win focus)
        (select-window win))
      win))

  (defun my/eca-toggle ()
    "Toggle the ECA chat window as a dismissible right side window.
Mirrors the behaviour of `my/agent-shell-toggle': visible window is
closed with `delete-window', invisible buffer is shown via
`my/eca--display-buffer' (no `no-delete-other-windows' guard)."
    (interactive)
    (when-let* ((session (eca-session)))
      (let ((buffer (eca-chat--get-last-buffer session)))
        (if (buffer-live-p buffer)
            (if-let ((win (get-buffer-window buffer)))
                ;; Window is visible — close it (just like agent-shell-toggle)
                (if (> (count-windows) 1)
                    (delete-window win)
                  (switch-to-prev-buffer))
              ;; Window is hidden — show it and focus it
              (my/eca--display-buffer buffer t)
              (with-current-buffer buffer
                (goto-char (point-max))))
          ;; No buffer yet — fall back to the standard open command
          (eca-chat-toggle-window)))))

  (defun my/eca-ensure-chat-window-visible (&rest _)
    "Ensure the ECA chat window is visible before interacting with it."
    (when-let* ((session (eca-session))
                (buffer (eca-chat--get-last-buffer session)))
      (unless (get-buffer-window buffer t)
        (my/eca--display-buffer buffer nil))))

  (defvar-local my/eca-auto-expand-blocks nil
    "When non-nil, auto-expand new expandable blocks as they are added.")

  (defun my/eca-auto-expand-block (id &rest _)
    "Expand ID immediately if `my/eca-auto-expand-blocks' is set in this buffer."
    (when (and (derived-mode-p 'eca-chat-mode) my/eca-auto-expand-blocks)
      (eca-chat--expandable-content-toggle id t nil)))

  (defun my/eca-chat-expand-all-blocks (&optional sticky)
    "Expand all collapsed blocks in the current ECA chat buffer.
With prefix argument STICKY, also keep all future blocks in this
buffer expanded automatically."
    (interactive "P")
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when-let* ((id (overlay-get ov 'eca-chat--expandable-content-id)))
        (eca-chat--expandable-content-toggle id t nil)))
    (when sticky
      (setq-local my/eca-auto-expand-blocks t)
      (message "ECA: future blocks in this buffer will auto-expand")))

  (defun my/eca-chat-collapse-all-blocks (&optional sticky)
    "Collapse all expanded blocks in the current ECA chat buffer.
With prefix argument STICKY, also disable future auto-expansion in
this buffer."
    (interactive "P")
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when-let* ((id (overlay-get ov 'eca-chat--expandable-content-id)))
        (eca-chat--expandable-content-toggle id t t)))
    (when sticky
      (setq-local my/eca-auto-expand-blocks nil)
      (message "ECA: auto-expand disabled for this buffer")))

  (defcustom my/eca-subagent-text-batch-interval 0.25
    "Seconds to collect streamed subagent text before rendering it.
ECA batches top-level assistant text, see
`eca-chat-stream-flush-interval', but renders each subagent text
chunk as soon as it arrives.  While the subagent block is open, every
chunk refontifies the visible markdown, and Emacs lags while a
subagent streams its report.  When nil, render each chunk at once."
    :type '(choice (const :tag "Render each chunk" nil)
                   (number :tag "Seconds"))
    :group 'eca)

  (defvar my/eca-subagent-text--pending nil
    "Held subagent text, newest subagent first.
Each entry is (SESSION PARAMS . CHUNKS), CHUNKS newest first.")

  (defvar my/eca-subagent-text--timer nil
    "Timer that renders `my/eca-subagent-text--pending'.")

  (defvar my/eca-subagent-text--flushing nil
    "Non-nil while held text renders, so it is not held again.")

  (defun my/eca-subagent-text-p (params)
    "Return non-nil when PARAMS carry streamed subagent assistant text."
    (and (plist-get params :parentChatId)
         (equal (plist-get params :role) "assistant")
         (let ((content (plist-get params :content)))
           (and (equal (plist-get content :type) "text")
                (stringp (plist-get content :text))))))

  (defun my/eca-subagent-text-flush! ()
    "Render the held subagent text, one joined chunk per subagent."
    (when (timerp my/eca-subagent-text--timer)
      (cancel-timer my/eca-subagent-text--timer))
    (setq my/eca-subagent-text--timer nil)
    (let ((pending (reverse my/eca-subagent-text--pending))
          (my/eca-subagent-text--flushing t))
      (setq my/eca-subagent-text--pending nil)
      (dolist (entry pending)
        (let* ((params (cadr entry))
               (text (apply #'concat (reverse (cddr entry))))
               (content (plist-put (copy-sequence (plist-get params :content))
                                   :text text)))
          (condition-case err
              (eca-chat-content-received
               (car entry)
               (plist-put (copy-sequence params) :content content))
            (error (message "ECA: rendering subagent text failed: %S" err)))))))

  (defun my/eca-subagent-text--on-timer ()
    "Render the held subagent text from the batch timer.
A timer can run during redisplay, where changing buffer text can
crash Emacs, see `eca--text-change-unsafe-p'.  Then keep the text
held and try again shortly, as ECA does for its own stream text."
    (setq my/eca-subagent-text--timer nil)
    (if (and (fboundp 'eca--text-change-unsafe-p)
             (eca--text-change-unsafe-p))
        (setq my/eca-subagent-text--timer
              (run-with-timer 0.05 nil #'my/eca-subagent-text--on-timer))
      (my/eca-subagent-text-flush!)))

  (defun my/eca-batch-subagent-text (orig &rest args)
    "Hold streamed subagent text and render it in batches.
Around advice for `eca-chat-content-received' calling ORIG with ARGS,
which are SESSION and PARAMS.  The text chunks of each subagent are
joined and rendered every `my/eca-subagent-text-batch-interval'
seconds.  Any other content renders the held text first, so the
content keeps its order."
    (let ((session (nth 0 args))
          (params (nth 1 args)))
      (cond
       (my/eca-subagent-text--flushing
        (apply orig args))
       ((and my/eca-subagent-text-batch-interval
             (my/eca-subagent-text-p params))
        (let* ((chat-id (plist-get params :chatId))
               (text (plist-get (plist-get params :content) :text))
               (entry (seq-find (lambda (e)
                                  (and (eq (car e) session)
                                       (equal (plist-get (cadr e) :chatId) chat-id)))
                                my/eca-subagent-text--pending)))
          (if entry
              (setcdr (cdr entry) (cons text (cddr entry)))
            (push (cons session (cons params (list text)))
                  my/eca-subagent-text--pending))
          (unless (timerp my/eca-subagent-text--timer)
            (setq my/eca-subagent-text--timer
                  (run-with-timer my/eca-subagent-text-batch-interval nil
                                  #'my/eca-subagent-text--on-timer)))))
       (t
        (when my/eca-subagent-text--pending
          (my/eca-subagent-text-flush!))
        (apply orig args)))))

  :hook ((eca-chat-mode . my/eca-chat-mode-hook)
         (eca-chat-mode . agent-chat-mode))
  ;; `C-x <left>'/`C-x <right>' (`previous-buffer'/`next-buffer') walk the
  ;; window's buffer history, which mixes chats from every project (e.g. the
  ;; multi-eca preview window) and only goes "next" after going "previous".
  ;; Cycle the session-scoped chat tab-line instead, in tab order.
  :bind ((:map eca-chat-mode-map
               ("C-c C-o" . my/eca-chat-expand-all-blocks)
               ("C-c C-c" . my/eca-chat-collapse-all-blocks)
               ([remap next-buffer] . tab-line-switch-to-next-tab)
               ([remap previous-buffer] . tab-line-switch-to-prev-tab)))
  :ensure t
  :config
  ;; Ensure chat window is visible before adding context.  Both senders end by
  ;; calling `eca-chat--select-window', which errors when the window is hidden,
  ;; so display it first.
  (advice-add 'eca-chat-add-context-to-user-prompt :before #'my/eca-ensure-chat-window-visible)
  (advice-add 'eca-chat-add-filepath-to-user-prompt :before #'my/eca-ensure-chat-window-visible)

  ;; Register the auto-expand advice once globally — it is a no-op in buffers
  ;; where my/eca-auto-expand-blocks is nil (the default).
  (advice-add 'eca-chat--add-expandable-content :after #'my/eca-auto-expand-block)

  ;; Render streamed subagent text in batches: ECA renders each chunk on
  ;; arrival, which lags Emacs while an open subagent block streams its
  ;; report.  Drop this once eca-emacs batches subagent text itself.
  (advice-add 'eca-chat-content-received :around #'my/eca-batch-subagent-text)

  ;; Fix @file completion with consult-completion-in-region (and any completing-read-based
  ;; UI).  Those UIs call completing-read and insert the returned string, which strips text
  ;; properties — including `eca-chat-completion-item' that exit functions need to resolve
  ;; the selected candidate.  The advice recovers the propertized original from the cache.
  (advice-add 'eca-chat--completion-context-from-prompt-exit-function
              :filter-args (lambda (args)
                             (cons (my/eca-recover-completion-item (car args)) (cdr args))))
  (advice-add 'eca-chat--completion-context-from-new-context-exit-function
              :filter-args (lambda (args)
                             (cons (my/eca-recover-completion-item (car args)) (cdr args))))
  (advice-add 'eca-chat--completion-file-from-prompt-exit-function
              :filter-args (lambda (args)
                             (cons (my/eca-recover-completion-item (car args)) (cdr args))))

  (setq eca-chat-hide-markdown-markup nil)

  :custom
  (eca-process-wrapper-function #'my/eca-server-env-wrapper)
  (eca-chat-auto-add-repomap nil)
  ;; (eca-worktree-mode 'isolated)
  ;; Keep tool call blocks open after they complete — no manual tabbing needed.
  (eca-chat-shrink-called-tools nil)
  ;; Disable ECA's built-in side-window logic so it never attaches
  ;; `no-delete-other-windows' to the chat window.  All display is
  ;; handled by `my/eca--display-buffer' / `my/eca-toggle', which
  ;; mirrors agent-shell's dismissible-side-window behaviour.
  (eca-chat-use-side-window nil))

;; ─────────────────────────────────────────────────────────────────────────────
;; 2. claude-code-ide
;;    Using parsnips' fork with ghostel backend support (PR #190 upstream).
;;    Once merged upstream, switch back to:
;;      :vc (:url "https://github.com/manzaltu/claude-code-ide.el")
;; ─────────────────────────────────────────────────────────────────────────────

(defun my/claude-code-ide--mark-buffer (&rest _)
  "Mark the current buffer as a claude-code-ide buffer and enable agent keys."
  (setq-local agent--claude-buffer-p t)
  (agent-chat-mode 1))

(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :custom
  ;; Window configuration
  (claude-code-ide-window-side 'right)
  (claude-code-ide-window-width 90)
  (claude-code-ide-window-height 20)
  (claude-code-ide-use-side-window t)
  (claude-code-ide-focus-on-open t)
  (claude-code-ide-focus-claude-after-ediff t)
  (claude-code-ide-show-claude-window-in-ediff t)

  ;; CLI configuration
  (claude-code-ide-cli-path "claude")
  (claude-code-ide-cli-debug nil)
  (claude-code-ide-cli-extra-flags "")
  (claude-code-ide-system-prompt nil)

  ;; MCP tools
  (claude-code-ide-mcp-allowed-tools 'auto)

  ;; Terminal backend — set to 'ghostel to test, 'vterm is the default
  (claude-code-ide-terminal-backend 'ghostel)
  (claude-code-ide-prevent-reflow-glitch t)
  :config
  (claude-code-ide-emacs-tools-setup)
  ;; After claude-code-ide creates its session buffer, mark it and enable
  ;; the unified in-buffer keymap.  The package does not define its own major
  ;; mode, so we cannot hook on that — we rely on the command creating the
  ;; buffer and leaving it current.
  (advice-add 'claude-code-ide :after #'my/claude-code-ide--mark-buffer))

;; ─────────────────────────────────────────────────────────────────────────────
;; 3. agent-shell
;; ─────────────────────────────────────────────────────────────────────────────

(defun my/agent-shell-toggle ()
  "Toggle agent shell display, falling back to any shell if none for project."
  (interactive)
  (if-let ((shell-buffer (or (and (derived-mode-p 'agent-shell-mode)
                                  (current-buffer))
                             (seq-first (agent-shell-project-buffers))
                             (seq-first (agent-shell-buffers)))))
      (if-let ((window (get-buffer-window shell-buffer)))
          (if (> (count-windows) 1)
              (delete-window window)
            (switch-to-prev-buffer))
        (agent-shell--display-buffer shell-buffer))
    (call-interactively #'agent-shell)))

(use-package acp
  :vc (:url "https://github.com/xenodium/acp.el" :rev :newest))

(use-package agent-shell
  :vc (:url "https://github.com/xenodium/agent-shell" :rev :newest)
  :init
  (require 'diff)
  :hook (agent-shell-mode . agent-chat-mode)
  :custom
  ;; Window configuration
  (agent-shell-display-action
   '((display-buffer-in-side-window)
     (side . right)
     (window-width . 90)))
  ;; Show icons for different agent configs
  (agent-shell-show-config-icons t)
  ;; Expand the thought-process blocks but collapse tool-use blocks by default
  (agent-shell-thought-process-expand-by-default t)
  (agent-shell-tool-use-expand-by-default nil)
  ;; Context sources for prompts
  (agent-shell-context-sources '(files region error line))
  :config
  (transient-define-prefix agent-shell-menu ()
    "Agent Shell commands."
    ["Shell"
     [("a" "Open shell" agent-shell)
      ("t" "Toggle shell" agent-shell-toggle)
      ("n" "New shell" agent-shell-new-shell)
      ("S" "Resume session" agent-shell-resume-session)
      ("c" "Compose prompt" agent-shell-prompt-compose)
      ("o" "Other buffer" agent-shell-other-buffer)]
     [("i" "Interrupt" agent-shell-interrupt)
      ("r" "Resume pending" agent-shell-prompt-queue-resume)
      ("R" "Remove pending" agent-shell-prompt-queue-remove)]]
    ["Session"
     [("m" "Set model" agent-shell-set-session-model)
      ("M" "Set mode" agent-shell-set-session-mode)
      ("C" "Cycle mode" agent-shell-cycle-session-mode)]]
    ["Send"
     [("RET" "Queue request" agent-shell-prompt-queue)
      ("f" "Send file" agent-shell-send-file)
      ("F" "Send other file" agent-shell-send-other-file)
      ("s" "Send screenshot" agent-shell-send-screenshot)
      ("!" "Insert shell output" agent-shell-insert-shell-command-output)]]
    ["Logs & Debug"
     [("T" "Open transcript" agent-shell-open-transcript)
      ("v" "View traffic" agent-shell-view-traffic)
      ("l" "View ACP logs" agent-shell-view-acp-logs)
      ("L" "Toggle logging" agent-shell-toggle-logging)
      ("V" "Version" agent-shell-version)]]))

;; ─────────────────────────────────────────────────────────────────────────────
;; 4. pilish — Emacs frontend for the pi CLI coding agent
;;    https://github.com/dnouri/pilish
;;
;; REQUIREMENTS
;;   - Emacs 29+ with tree-sitter support
;;   - pi CLI installed and authenticated:
;;       npm install -g @earendil-works/pi-coding-agent
;;       pi --login
;;
;; SIDE PANEL DESIGN
;;   Uses `display-buffer-in-side-window' so the panel lives at the right
;;   edge of the frame independently of your main windows.  C-x 1 in the
;;   main area never kills it.  Width is controlled by `my/pi-panel-width'
;;   (default 0.4 = 40% of the frame).
;;
;;   Mode-line tweaks applied when the panel opens:
;;     - Chat buffer: mode-line hidden entirely (input below gives context).
;;     - Input buffer: shortened to *pi:<project>* and auto-sudoedit-mode
;;       (ASE) indicator suppressed.
;;
;; HELPER FUNCTIONS (reusable building blocks)
;;   `my/pi-send-to-input' TEXT
;;       Appends TEXT to the pi input buffer for the current project,
;;       opens the side panel if hidden, and focuses the input window.
;;       Use this to build your own send commands (e.g. send a compile
;;       error, a git diff hunk, a CIDER exception, etc.).
;; ─────────────────────────────────────────────────────────────────────────────

(use-package pilish
  :ensure t

  :functions (pilish--session-directory
              pilish--find-session
              pilish--setup-session)

  :preface

  (defcustom my/pi-panel-width 0.4
    "Width of the pi side panel as a fraction of the frame width."
    :type 'number
    :group 'pilish)

  (defun my/pi--short-name (dir)
    "Return the last path component of DIR as a short project name."
    (file-name-nondirectory (directory-file-name dir)))

  (defun my/pi--open-panel (chat-buf input-buf dir)
    "Display CHAT-BUF (top) and INPUT-BUF (bottom) as a right side panel.
DIR is the session directory used to derive the short project name shown
in the mode-line.  Uses side windows so the main window layout is untouched."
    (let ((input-height (or (bound-and-true-p pilish-input-window-height) 10))
          (win-params   '((no-delete-other-windows . t)))
          (label        (format " *pi:%s*" (my/pi--short-name dir))))
      (display-buffer chat-buf
                      `((display-buffer-in-side-window)
                        (side              . right)
                        (slot              . 0)
                        (window-width      . ,my/pi-panel-width)
                        (window-parameters . ,win-params)))
      (display-buffer input-buf
                      `((display-buffer-in-side-window)
                        (side              . right)
                        (slot              . 1)
                        (window-width      . ,my/pi-panel-width)
                        (window-height     . ,input-height)
                        (window-parameters . ,win-params)))
      ;; Chat: hide mode-line entirely (input below provides context)
      (with-current-buffer chat-buf
        (setq-local mode-line-format nil))
      ;; Input: short label + suppress ASE indicator
      (with-current-buffer input-buf
        (setq-local mode-line-buffer-identification
                    (list (propertize label 'face 'mode-line-buffer-id)))
        (make-local-variable 'minor-mode-alist)
        (setq minor-mode-alist
              (assq-delete-all 'auto-sudoedit-mode minor-mode-alist)))))

  (defun my/pi--close-panel (chat-buf input-buf)
    "Close the pi side panel windows for CHAT-BUF and INPUT-BUF."
    (dolist (buf (list chat-buf input-buf))
      (when-let ((win (get-buffer-window buf)))
        (delete-window win))))

  (defun my/pilish-toggle ()
    "Toggle the pi side panel for the current project.
Opens a right-side panel with chat on top and input on bottom.
Creates a new session if none exists for the current project."
    (interactive)
    (let* ((dir       (pilish--session-directory))
           (chat-buf  (pilish--find-session dir))
           (input-buf (and chat-buf
                           (buffer-local-value
                            'pilish--input-buffer chat-buf))))
      (if (and chat-buf (get-buffer-window chat-buf))
          (my/pi--close-panel chat-buf input-buf)
        (unless chat-buf
          (setq chat-buf  (pilish--setup-session dir))
          (setq input-buf (buffer-local-value
                           'pilish--input-buffer chat-buf)))
        (my/pi--open-panel chat-buf input-buf dir)
        (when-let ((win (get-buffer-window input-buf)))
          (select-window win)))))

  (defun my/pi-send-to-input (text)
    "Append TEXT to the pi input buffer for the current project and focus it.
Creates a new pi session if one does not exist yet.
Opens the side panel if not currently visible."
    (let* ((dir      (pilish--session-directory))
           (chat-buf (or (pilish--find-session dir)
                         (pilish--setup-session dir)))
           (input-buf (buffer-local-value 'pilish--input-buffer chat-buf)))
      (with-current-buffer input-buf
        (goto-char (point-max))
        (unless (bobp)
          (unless (bolp) (insert "\n")))
        (insert text))
      (unless (get-buffer-window chat-buf)
        (my/pi--open-panel chat-buf input-buf dir))
      ;; Scroll chat to bottom so window-point-insertion-type keeps it there
      ;; as pi streams its response.
      (when-let ((chat-win (get-buffer-window chat-buf)))
        (set-window-point chat-win (with-current-buffer chat-buf (point-max))))
      (when-let ((win (get-buffer-window input-buf)))
        (select-window win))
      (goto-char (point-max))))

  ;; ── Image paste support ──────────────────────────────────────────────────
  ;; When in the pi input buffer and the clipboard holds an image, C-y saves
  ;; it to a temp file and inserts the path so pi picks it up as a file
  ;; reference.  Plain text yanks are unaffected.
  ;; Mirrors the approach used by eca (eca-chat-context.el).

  (defun my/pi--yank-image-handler (type data)
    "Save clipboard image DATA of MIME TYPE to a temp file and insert path."
    (let* ((ext  (if (string-match "image/\\(.*\\)" (symbol-name type))
                     (match-string 1 (symbol-name type))
                   "png"))
           (path (make-temp-file "pi-clipboard-picture-" nil (concat "." ext))))
      (let ((coding-system-for-write 'no-conversion))
        (write-region data nil path nil 'silent))
      (insert path " ")
      (message "Image saved to %s" path)))

  (defun my/pi--clipboard-has-image-p ()
    "Return non-nil if the clipboard contains image data."
    (when-let* ((targets (ignore-errors
                           (gui-get-selection 'CLIPBOARD 'TARGETS))))
      (seq-some (lambda (type)
                  (and (symbolp type)
                       (string-match-p "^image/" (symbol-name type))))
                (if (vectorp targets) (append targets nil) targets))))

  (defun my/pi--yank-considering-image (orig-fun &rest args)
    "Yank image from clipboard when in pi input buffer, else call ORIG-FUN."
    (if (and (display-graphic-p)
             (derived-mode-p 'pilish-input-mode)
             (fboundp 'yank-media)
             (boundp 'yank-media--registered-handlers)
             yank-media--registered-handlers
             (my/pi--clipboard-has-image-p))
        (call-interactively #'yank-media)
      (apply orig-fun args)))

  (defun my/pi--setup-image-yank ()
    "Register image yank handlers for the current pi input buffer."
    (when (fboundp 'yank-media-handler)
      (setq-local yank-media--registered-handlers nil)
      (dolist (mime '("image/png" "image/jpeg" "image/jpg"
                      "image/gif" "image/webp"))
        (yank-media-handler mime #'my/pi--yank-image-handler)))
    (advice-add 'yank :around #'my/pi--yank-considering-image))

  (defun my/pi-send-dwim (beg end)
    "Send to pi: region as a fenced code block, or prompt for free-form text.
BEG and END bound the active region, or are nil when no region is active.
With an active region, formats it with file path and line range and sends it.
Without a region, reads a message from the minibuffer and sends that."
    (interactive (if (use-region-p)
                     (list (region-beginning) (region-end))
                   (list nil nil)))
    (if (use-region-p)
        (my/pi-send-to-input (region-to-string beg end))
      (let ((text (read-string "Send to pi: ")))
        (unless (string-empty-p text)
          (my/pi-send-to-input (concat text "\n"))))))

  (defun my/pi-send-file ()
    "Send a reference to the current buffer's file to the pi session.
Unlike the other harnesses, pi exposes no one-shot send-file command — only
interactive `@' completion in its input buffer.  This inserts pi's native
@path file reference (project-relative when possible) so pi resolves it as a
file, mirroring what `@' completion produces."
    (let* ((file (buffer-file-name))
           (dir  (ignore-errors (pilish--session-directory)))
           (rel  (if (and dir (file-in-directory-p file dir))
                     (file-relative-name file dir)
                   file)))
      (my/pi-send-to-input (concat "@" rel " "))))

  :hook ((pilish-input-mode . my/pi--setup-image-yank)
         (pilish-chat-mode  . agent-chat-mode)
         (pilish-input-mode . agent-chat-mode))

  :custom
  (pilish-input-markdown-highlighting t)

  :init
  ;; Allow M-x pi as a shorthand
  (defalias 'pi #'pilish))

(provide 'setup-ai)
;;; setup-ai.el ends here
