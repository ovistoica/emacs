;;; setup-org-mode.el --- Org mode configuration -*- lexical-binding: t; -*-

;;; Commentary:
;;; Configuration for Org mode including TODO keywords, capture templates,
;;; agenda files, and RSS feeds.

;;; Code:

(require 'dash)
(require 'org-slack-export)

;; Silence byte-compiler warnings for org variables set in :config
(defvar org-indent-mode-turns-on-hiding-stars)
(defvar org-capture-templates)
(defvar org-feed-alist)
(defvar org-original-agenda-files)

;; Declare org functions used outside of org-mode context
(declare-function org-back-to-heading "org")
(declare-function org-update-parent-todo-statistics "org")
(declare-function org-sort-entries "org")
(declare-function org-get-todo-state "org")
(declare-function org-get-tags "org")
(declare-function org-toggle-tag "org")
(declare-function org-up-heading-safe "org")
(declare-function org-yank "org")
(declare-function org-display-inline-images "org")

;; Load macOS-specific configuration if on macOS
(when (eq system-type 'darwin)
  (require 'romanian-mac))


(use-package org
  :ensure nil
  :defer t

  :functions (modus-themes-get-color-value)

  :preface
  (defvar my/org-todo-face-colors nil
    "Alist of (FACE . MODUS-COLOR-SYMBOL) pairs.
Populated by `set-todo-face' and consumed by `my/org-sync-todo-faces'
to color Org TODO keyword faces from the active Modus theme palette.")

  (defvar my/org-todo-keyword-faces nil
    "Alist of (KEYWORD . FACE) pairs, in `org-todo-keyword-faces' format.
Populated by `set-todo-face' and assigned to `org-todo-keyword-faces'.")

  (defmacro set-modus-todo-face (keyword color)
    "Define and register a face for the Org TODO KEYWORD.
KEYWORD is a string such as \"PENDING_QA\".  COLOR is a Modus theme
color symbol, looked up later via `modus-themes-get-color-value'.

Derives a face name from KEYWORD (lower-cased, underscores turned
into hyphens, prefixed with `my/org-todo-'), defines it via
`defface' with an auto-generated docstring, and registers it in
`my/org-todo-face-colors' and `my/org-todo-keyword-faces'."
    (declare (indent defun))
    (let ((face (intern (concat "my/org-todo-"
                                (downcase (replace-regexp-in-string
                                           "_" "-" keyword))))))
      `(progn
         (defface ,face '((t :weight bold))
           ,(format "Face for the %s Org keyword." keyword))
         (setf (alist-get ',face my/org-todo-face-colors) ',color)
         (setf (alist-get ,keyword my/org-todo-keyword-faces nil nil #'equal)
               ',face))))

  (set-modus-todo-face "TODO" red-faint)
  (set-modus-todo-face "INPROGRESS" yellow-warmer)
  (set-modus-todo-face "REPEAT" blue)
  (set-modus-todo-face "PENDING_QA" cyan)
  (set-modus-todo-face "NEXT" red-intense)
  (set-modus-todo-face "PROJ" magenta)
  (set-modus-todo-face "WAIT" yellow)
  (set-modus-todo-face "SOMEDAY" fg-alt)
  (set-modus-todo-face "DONE" bg-added-fringe)

  (defun my/org-sync-todo-faces (&rest _)
    "Color the Org TODO keyword faces from the active Modus theme palette."
    (when (fboundp 'modus-themes-get-color-value)
      (dolist (spec my/org-todo-face-colors)
        (set-face-attribute (car spec) nil
                            :foreground (modus-themes-get-color-value (cdr spec))))))

  (defun my/org-clipboard-has-image-p ()
    "Return non-nil if the clipboard contains image data."
    (when-let* ((targets (ignore-errors
                           (gui-get-selection 'CLIPBOARD 'TARGETS))))
      (seq-some (lambda (type)
                  (and (symbolp type)
                       (string-match-p "^image/" (symbol-name type))))
                (if (vectorp targets) (append targets nil) targets))))

  (defun my/org-yank-dwim ()
    "Yank a clipboard image as a file link, or fall back to `org-yank'.
When the clipboard holds an image, save it to disk via `yank-media'
\(see `org-yank-image-save-method'), insert a link at point, and
refresh inline image display.  Otherwise behave like `org-yank'."
    (interactive)
    (if (and (display-graphic-p)
             (fboundp 'yank-media)
             (my/org-clipboard-has-image-p))
        (progn
          (call-interactively #'yank-media)
          (org-display-inline-images))
      (call-interactively #'org-yank)))

  (defun my/org-add-ids-to-headlines-in-file ()
    "Add ID properties to all headlines in the current file which do not already have one."
    (interactive)
    (org-map-entries 'org-id-get-create))

  (defun my/org-auto-id-enabled-p ()
    "Return non-nil unless the buffer opts out of automatic IDs.
A file opts out with a header line like `#+AUTO_ID: nil' (also accepts
false, no, off or 0)."
    (let ((value (car (cdr (assoc "AUTO_ID"
                                  (org-collect-keywords '("AUTO_ID")))))))
      (not (and value
                (member (downcase (string-trim value))
                        '("nil" "false" "no" "off" "0"))))))

  (defun my/org-maybe-add-ids-before-save ()
    "Add IDs to headlines before save unless the file sets `#+AUTO_ID: nil'."
    (when (my/org-auto-id-enabled-p)
      (my/org-add-ids-to-headlines-in-file)))

  (defun my/org-disable-generate-id ()
    "Disable automatic ID generation for the current Org buffer.
Insert or update a `#+AUTO_ID: nil' header line and remove the ID
generating functions from this buffer's `before-save-hook'.  Existing
IDs are not removed, and the buffer is not saved automatically."
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "Not in an Org buffer"))
    (org-with-wide-buffer
     (let* ((case-fold-search t)
            (limit (save-excursion
                     (goto-char (point-min))
                     (if (re-search-forward org-outline-regexp-bol nil t)
                         (match-beginning 0)
                       (point-max)))))
       (goto-char (point-min))
       (if (re-search-forward "^[ \t]*#\\+AUTO_ID:.*$" limit t)
           (replace-match "#+AUTO_ID: nil" t t)
         (while (looking-at "^[ \t]*#\\+[[:alnum:]_-]+:")
           (forward-line 1))
         (when (and (eobp) (not (bolp)))
           (insert "\n"))
         (insert "#+AUTO_ID: nil\n"))))
    (remove-hook 'before-save-hook #'my/org-maybe-add-ids-before-save t)
    (remove-hook 'before-save-hook #'my/org-add-ids-to-headlines-in-file t)
    (message "Automatic ID generation disabled for %s" (buffer-name)))

  (defun my/org-copy-id-to-clipboard ()
    "Copy the ID property of the org node at point.
If no ID is available, create one for the node."
    (interactive)
    (when (eq major-mode 'org-mode)
      (setq mytmpid (funcall 'org-id-get-create))
      (kill-new mytmpid)
      (message "Copied %s succesfully to clipboard" mytmpid)))

  (defvar my/gcal-org-files '("work-gmail.org" "personal-gmail.org")
    "Google Calendar files written by gcal-org (see ~/dotfiles/gcal-org).
Every sync replaces them, so they are read-only from Emacs's side.")

  (defvar my/org-shared-agenda-files
    '("inbox.org" "reminders-beorg.org")
    "Agenda files included in every focus context.")

  (defun my/org-focus (label &rest area-files)
    "Restrict the agenda to AREA-FILES plus `my/org-shared-agenda-files'.
When AREA-FILES is nil, reset to `org-original-agenda-files'.
LABEL is used in the echo-area message."
    (setq org-agenda-files (if area-files
                               (append area-files my/org-shared-agenda-files)
                             org-original-agenda-files))
    (org-agenda-redo-all)
    (message "Org agenda focused on %s tasks" label))

  :custom
  (org-todo-keywords
   '((sequence "NEXT(n@/!)"  "INPROGRESS(i@/!)" "TODO(t@/!)" "REPEAT(r)" "PROJ(p)" "WAIT(w@/!)" "SOMEDAY(s@/!)"
               "|" "DONE(d@)" "CANCELED(c@)")))

  (org-todo-keyword-faces my/org-todo-keyword-faces)

  (org-use-fast-todo-selection t)

  (org-log-done 'note)
  (org-log-reschedule 'time)

  (org-enforce-todo-dependencies t)
  (org-enforce-todo-checkbox-dependencies t)
  (org-track-ordered-property-with-tag t) ;; Add a tag to ordered Projects
  (org-agenda-dim-blocked-tasks t) ;; Tasks that have a dependency



  ;; Log a "State \"Y\" from \"X\"" timestamp line into a LOGBOOK drawer for
  ;; every keyword transition (see the "!" flags above), not just on DONE.
  (org-log-into-drawer t)

  ;; Save clipboard-pasted images to an images/ dir next to the org file
  ;; and insert a relative file: link.  Set to 'attach to use org-attach
  ;; per-heading directories instead.
  (org-yank-image-save-method "images/")

  :bind (:map org-mode-map
              ("C-y" . my/org-yank-dwim)
              ("M-+" . org-shiftright)
              ("C-S-<down>" . org-metadown)
              ("C-S-<up>" . org-metaup))


  :hook ((org-mode . auto-fill-mode)
         (enable-theme-functions . my/org-sync-todo-faces)
         (org-mode . (lambda ()
                       (add-hook 'before-save-hook
                                 #'my/org-maybe-add-ids-before-save nil 'local))))

  :config

  ;; Agenda focus keybindings.  Bound here instead of :bind because
  ;; use-package's binder doesn't recognize the λ macro as a command, and
  ;; `org-agenda-mode-map' only exists once org-agenda is loaded.
  (with-eval-after-load 'org-agenda
    (define-key org-agenda-mode-map (kbd "C-c w")
                (λ (my/org-focus "work" "work.org" "work-gmail.org")))
    (define-key org-agenda-mode-map (kbd "C-c p")
                (λ (my/org-focus "private" "private.org")))
    (define-key org-agenda-mode-map (kbd "C-c l")
                (λ (my/org-focus "life" "private.org" "cafenea.org" "shipclojure.org"
                                 "personal-gmail.org")))
    (define-key org-agenda-mode-map (kbd "C-c f")
                (λ (my/org-focus "cafenea" "cafenea.org")))
    (define-key org-agenda-mode-map (kbd "C-c s")
                (λ (my/org-focus "ShipClojure" "shipclojure.org")))
    (define-key org-agenda-mode-map (kbd "C-c a")
                (λ (my/org-focus "all")))
    ;; Let S-<left>/S-<right> fall through to windmove instead of
    ;; rescheduling the item at point one day earlier/later.
    (unbind-key "S-<left>" org-agenda-mode-map)
    (unbind-key "S-<right>" org-agenda-mode-map))

  ;; Color the TODO keyword faces from the current theme now (the hook keeps
  ;; them in sync on later theme switches).
  (my/org-sync-todo-faces)

  ;; Disable to support integration of window-mode with org schedule
  (unbind-key "S-<up>" org-mode-map)
  (unbind-key "S-<down>" org-mode-map)
  (unbind-key "S-<left>" org-mode-map)
  (unbind-key "S-<right>" org-mode-map)

  ;; Don't do literal modifications to the file
  (setq org-adapt-indentation nil)

  ;;Use indent mode but keep the stars visible
  (setq org-indent-mode-turns-on-hiding-stars nil)

  (setq org-directory "~/Dropbox/org")

  (setq org-capture-templates
        '(("b" "Add book to read" entry
           (file+headline "~/Dropbox/org/private.org" "Books to read")
           (file "~/Dropbox/org/tpl-book.txt"))
          ("j" "Journal" entry
           (file+olp+datetree "~/Dropbox/org/journal.org")
           "* %?\nEntered on %U\n  %i\n ")
          ("p" "Private templates")
          ("ps" "Shopping item" entry
           (file+headline "~/Dropbox/org/inbox.org" "Shopping list")
           "* TODO %? :SHOPPING:\n")
          ("pt" "TODO entry" entry
           (file+headline "~/Dropbox/org/private.org" "Capture")
           (file "~/Dropbox/org/tpl-todo.txt"))
          ("w" "Work templates")
          ("wt" "TODO entry" entry
           (file+headline "~/Dropbox/org/work.org" "Capture")
           (file "~/Dropbox/org/tpl-todo.txt"))
          ("wm" "Meeting notes" entry
           (file+headline "~/Dropbox/org/work.org" "Meetings")
           (file "~/Dropbox/org/tpl-meeting.txt"))
          ("c" "Cafenea templates")
          ("ct" "TODO entry" entry
           (file+headline "~/Dropbox/org/cafenea.org" "Capture")
           (file "~/Dropbox/org/tpl-todo.txt"))
          ("s" "ShipClojure templates")
          ("st" "TODO entry" entry
           (file+headline "~/Dropbox/org/shipclojure.org" "Capture")
           (file "~/Dropbox/org/tpl-todo.txt"))
          ("h" "Health / nutrition")
          ("hw" "Log weight" plain
           (function nutrition-capture-target)
           "%(nutrition-capture-weight)"
           :immediate-finish t)
          ("hc" "Log calories" plain
           (function nutrition-capture-target)
           "%(nutrition-capture-calories)"
           :immediate-finish t)
          ("hm" "Log measurements" plain
           (function nutrition-capture-target)
           "%(nutrition-capture-measurements)"
           :immediate-finish t)
          ("a" "Add birthday/anniversary" plain
           (file+headline "~/Dropbox/org/birthdays.org" "Birthdays")
           "%\\%(org-anniversary %^{Year} %^{Month} %^{Day}) %^{Person} is %d years old\n")))


  (setq org-agenda-files (append '("work.org" "private.org" "cafenea.org" "shipclojure.org"
                                   "inbox.org" "reminders-beorg.org"
                                   "birthdays.org"
                                   "nutrition-log-2026.org" "habits.org")
                                 my/gcal-org-files))
  (setq org-original-agenda-files org-agenda-files)

  ;; gcal-org replaces its files on every sync; reload them without asking
  ;; "changed on disk; reread?", which would block the agenda (and the
  ;; desktop bar's export).  Matched against the abbreviated path, so match
  ;; the file name only.
  (dolist (file my/gcal-org-files)
    (add-to-list 'revert-without-query
                 (concat "/" (regexp-quote file) "\\'")))

  (setq org-feed-alist
        '(("Slashdot"
           "https://rss.slashdot.org/Slashdot/slashdot"
           "~/Dropbox/org/feeds.org" "Slashdot Entries")
          ("Clojure deref"
           "https://clojure.org/feed.xml"
           "~/Dropbox/org/feeds.org" "Clojure Deref Entries")))

  ;; Update [/] cookies after a selection of commands

  (--each '(org-yank
            org-kill-line
            kill-whole-line
            duplicate-current-line-or-region)
    (advice-add it :after 'my/org-update-parent-cookie))

    (advice-add 'org-agenda-todo :after
              (lambda (&rest _) (org-save-all-org-buffers)))

  (require 'ox-gfm nil t))


(use-package ox-gfm
  :ensure t)

(use-package org-pomodoro
  :defer t)

(use-package org-upcoming-modeline
  :after org

  :config
  (defun my/org-ql-mute-no-headings-message (orig-fn &rest args)
    "Call ORIG-FN with ARGS, muting org-ql's \"No headings in buffer\" message.
Some agenda files (e.g. beorg-synced ones) are transiently empty while
an external process rewrites them, causing noisy messages on every
`org-upcoming-modeline' refresh."
    (cl-letf* ((real-message (symbol-function 'message))
               ((symbol-function 'message)
                (lambda (format-string &rest message-args)
                  (unless (and (stringp format-string)
                               (string-prefix-p "org-ql: No headings in buffer"
                                                format-string))
                    (apply real-message format-string message-args)))))
      (apply orig-fn args)))

  (advice-add 'org-ql--select :around #'my/org-ql-mute-no-headings-message)

  (defun my/org-timer-running? ()
    "Return non-nil when an org-pomodoro or `org-timer' timer is active."
    (or (and (fboundp 'org-pomodoro-active-p) (org-pomodoro-active-p))
        (bound-and-true-p org-timer-countdown-timer)
        (and (bound-and-true-p org-timer-start-time)
             (not (bound-and-true-p org-timer-pause-time)))))

  (defun my/org-upcoming-modeline-hide-when-timing (&rest _)
    "Blank `org-upcoming-modeline-string' while a pomodoro or org timer runs."
    (when (my/org-timer-running?)
      (setq org-upcoming-modeline-string nil)))

  (advice-add 'org-upcoming-modeline--set-string
              :after #'my/org-upcoming-modeline-hide-when-timing)

  ;; Refresh immediately on pomodoro/timer transitions instead of waiting
  ;; for the next `org-upcoming-modeline-interval' tick.
  (defun my/org-upcoming-modeline-refresh (&rest _)
    "Recompute the upcoming-event modeline string right away.
Deferred so that timer state (e.g. `org-timer-stop-hook', which runs
before the timer is cleared) has settled."
    (run-at-time 0.2 nil
                 (lambda ()
                   (when org-upcoming-modeline-mode
                     (org-upcoming-modeline--set-string)
                     (force-mode-line-update t)))))

  (dolist (hook '(org-pomodoro-started-hook
                  org-pomodoro-finished-hook
                  org-pomodoro-killed-hook
                  org-pomodoro-break-finished-hook
                  org-timer-start-hook
                  org-timer-stop-hook
                  org-timer-done-hook))
    (add-hook hook #'my/org-upcoming-modeline-refresh))

  (org-upcoming-modeline-mode))

(defun my/org-update-parent-cookie (&rest _)
  "Update parent TODO statistics cookie after certain operations."
  (when (equal major-mode 'org-mode)
    (save-excursion
      (ignore-errors
        (forward-char 1)
        (org-back-to-heading)
        (org-update-parent-todo-statistics)))
    (save-excursion
      (ignore-errors
        (forward-char -1)
        (org-back-to-heading)
        (org-update-parent-todo-statistics)))))

;; Add Romanian diacritics hook on macOS
(when (eq system-type 'darwin)
  (add-hook 'org-mode-hook 'my/setup-romanian-diacritics))



(provide 'setup-org-mode)
;;; setup-org-mode.el ends here
