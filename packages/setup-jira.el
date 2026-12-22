;;; setup-jira.el --- Jira integration via jira.el  -*- lexical-binding: t; -*-

;;; Commentary:
;; Configures jira.el for TeamOhana's Atlassian Jira instance.
;;
;; The Jira API token is fetched lazily from 1Password on the first call
;; to `jira-issues', so Emacs startup is unaffected even if 1Password is
;; not yet unlocked.
;;
;; Saved queries are defined in `my/jira-saved-queries' and merged into
;; `jira-filters' after the package initialises.  They appear instantly
;; under the `F  Apply named filter' action in the issues list menu.
;;
;; Two ways to use a saved query:
;;   1. `M-x jira-issues', then press `F' and select by name.
;;   2. Call `M-x my/jira-open-saved-query' for a standalone prompt.

;;; Code:

(declare-function jira-issues--reset-pagination "jira-issues")
(declare-function jira-issues--fetch-and-display "jira-issues")
(declare-function jira-issues-mode "jira-issues")
(declare-function jira-api--initialize-current-url "jira-api")
(declare-function jira-api-get-basic-data "jira-api")
(declare-function jira-complete-ask-issue "jira-complete" (&optional prompt))
(declare-function jira-detail-show-issue "jira-detail" (key))

(defvar jira-issues--current-jql)

(defvar jira-token)

;;; Token — lazy fetch from 1Password ----------------------------------

(defconst my/jira-1p-token-ref "op://TeamOhana/Jira CLI Token/credential"
  "1Password secret reference for the Jira API token.")

(defun my/jira-fetch-token-from-1password ()
  "Fetch the Jira API token from 1Password and set `jira-token'.
Signals a `user-error' if the `op' CLI is not found or not signed in."
  (unless (executable-find "op")
    (user-error "1Password CLI `op' not found on PATH"))
  (let* ((result (string-trim
                  (shell-command-to-string
                   (concat "op read " (shell-quote-argument my/jira-1p-token-ref)))))
         (failed (or (string-empty-p result)
                     (string-match-p "\\[ERROR\\]" result))))
    (if failed
        (user-error "Could not read Jira token from 1Password (is `op' signed in?)")
      (setq jira-token result)
      (message "jira: token loaded from 1Password"))))

(defun my/jira-ensure-token! ()
  "Fetch the Jira token from 1Password unless `jira-token' is already set."
  (when (or (not (boundp 'jira-token))
            (null jira-token)
            (string-empty-p jira-token))
    (my/jira-fetch-token-from-1password)))

(defun my/jira--ensure-token-then-call (orig-fn &rest args)
  "Fetch the Jira token from 1Password if not yet set, then call ORIG-FN with ARGS.
Self-removes after the first successful fetch so subsequent calls
pay no overhead."
  (my/jira-ensure-token!)
  ;; Remove self so this overhead never runs again in this session.
  (advice-remove 'jira-issues #'my/jira--ensure-token-then-call)
  (apply orig-fn args))

;;; API gateway ---------------------------------------------------------
;;
;; The 1Password token is a *scoped* Atlassian API token.  Atlassian
;; accepts scoped tokens only through the api.atlassian.com gateway; the
;; site URL answers 401 (x-seraph-loginreason: AUTHENTICATED_FAILED).
;; `jira-base-url' stays on the site, so "open in browser" links work,
;; and only the REST URLs that jira.el builds are rewritten here.

(defconst my/jira-site-url "https://teamohana.atlassian.net"
  "The TeamOhana Jira site URL, used for browser links.")

(defconst my/jira-api-gateway-url
  "https://api.atlassian.com/ex/jira/7fa964ce-1020-4f9d-a9bd-2281e32368f4"
  "The api.atlassian.com gateway URL for the TeamOhana Jira site (cloud id).")

(defun my/jira--api-url-via-gateway (url)
  "Return URL with the Jira site prefix replaced by the API gateway prefix."
  (if (string-prefix-p my/jira-site-url url)
      (concat my/jira-api-gateway-url (substring url (length my/jira-site-url)))
    url))

;;; Change status from an issue detail buffer ---------------------------
;;
;; jira.el asks tablist for the marked issues in every buffer.  Outside a
;; tabulated list, tablist returns the line at point (id nil) and counts
;; every line that starts with `*' as marked.  So in an issue detail
;; buffer the change menu (`C') said "Run jira-issues first", and with two
;; `*' lines it greyed out Resolution and Estimate.  These advices ask
;; tablist only in tabulated lists, like upstream PR #96
;; (github.com/unmonoqueteclea/jira.el/pull/96).  Remove them once
;; jira.el includes that fix.

(defun my/jira--in-tablist-p ()
  "Return non-nil when the current buffer is a tabulated list."
  (derived-mode-p 'tabulated-list-mode))

(defun my/jira--marked-items-only-in-tablist (orig-fn &rest args)
  "Call ORIG-FN with ARGS in a tabulated list; elsewhere return nil."
  (when (my/jira--in-tablist-p)
    (apply orig-fn args)))

(defun my/jira--marked-item-or-detail-key (orig-fn &rest args)
  "Call ORIG-FN with ARGS in a tabulated list.
Elsewhere return `jira-detail--current-key'."
  (if (my/jira--in-tablist-p)
      (apply orig-fn args)
    (bound-and-true-p jira-detail--current-key)))

;;; Saved queries -------------------------------------------------------
;;
;; `jira-filters' is an alist of (NAME . JQL) used by the built-in
;; `F  Apply named filter' action in the issues list.
;;
;; Defined before `use-package jira' below so the `:config' block can call
;; `my/jira-merge-saved-queries' during package initialisation.

(defvar jira-filters)

(defvar my/jira-saved-queries
  '(("My open issues"
     . "assignee = currentUser() AND statusCategory != Done ORDER BY updated DESC")
    ("Current sprint — mine"
     . "assignee = currentUser() AND sprint in openSprints() ORDER BY priority ASC")
    ("In progress"
     . "assignee = currentUser() AND status = \"In Progress\" ORDER BY updated DESC")
    ("Current sprint — unassigned"
     . "assignee is EMPTY AND sprint in openSprints() AND statusCategory != Done ORDER BY priority ASC")
    ("Reported by me — open"
     . "reporter = currentUser() AND statusCategory != Done ORDER BY created DESC")
    ("Completed last 2 weeks"
     . "assignee = currentUser() AND statusCategory = Done AND updated >= -2w ORDER BY updated DESC"))
  "Alist of (NAME . JQL) saved Jira queries.
Merged into `jira-filters' on startup so they appear under the
`F  Apply named filter' action in the Jira issues list.")

(defun my/jira-merge-saved-queries ()
  "Merge `my/jira-saved-queries' into `jira-filters'.
Entries already present in `jira-filters' (fetched from the API)
take precedence; local queries fill in anything missing."
  (dolist (entry my/jira-saved-queries)
    (unless (assoc (car entry) jira-filters)
      (push entry jira-filters))))

(use-package jira
  :config
  (setq jira-base-url my/jira-site-url)
  ;; Send REST calls through the gateway; see "API gateway" above.
  ;; `jira-api--url' is jira.el's single URL builder for every request.
  (advice-add 'jira-api--url :filter-return #'my/jira--api-url-via-gateway)
  ;; Let `C' in an issue detail buffer act on that issue; see above.
  (advice-add 'jira-utils-marked-items :around #'my/jira--marked-items-only-in-tablist)
  (advice-add 'jira-utils-multiple-marked-items-p
              :around #'my/jira--marked-items-only-in-tablist)
  (advice-add 'jira-utils-marked-item :around #'my/jira--marked-item-or-detail-key)
  (setq jira-username "ovi@teamohana.com")
  ;; Token is intentionally not set here — fetched lazily on first use.
  (setq jira-token nil)
  (setq jira-token-is-personal-access-token nil)
  (setq jira-api-version 3)

  ;; Register the lazy-fetch advice.
  (advice-add 'jira-issues :around #'my/jira--ensure-token-then-call)

  ;; Show a useful default set of columns in the issues table.
  (setq jira-issues-table-fields
        '(:key :issue-type-name :status-name :assignee-name :summary))

  ;; Default to no type filter — let queries control scope.
  (setq jira-issues-default-type nil)

  ;; Fetch more issues per page (default is 30).
  (setq jira-issues-max-results 100)

  ;; Seed jira-filters with local saved queries immediately so they are
  ;; available before (or instead of) the async API fetch of Atlassian
  ;; "My Filters".  jira-api-get-basic-data will append API filters
  ;; later; duplicates are keyed by name so API filters with the same
  ;; name will naturally shadow these.
  (my/jira-merge-saved-queries))

;; Re-merge after jira-api-get-basic-data runs (it resets jira-filters
;; with the API response, which would wipe local entries).
(add-hook 'jira-issues-mode-hook #'my/jira-merge-saved-queries)

;;; Quick-open commands -------------------------------------------------

(defun my/jira-show-jql! (jql)
  "Open the *Jira Issues* buffer and list the issues that match JQL.
Sets up the buffer like `jira-issues', but skips its first fetch.  That
fetch uses the menu's default arguments (`--myself'), and while it runs
jira.el drops any other fetch, so the list showed every issue assigned
to you instead of the JQL result.  Note that `g' (`tablist-revert')
lists with the menu arguments again."
  (require 'jira-issues)
  (my/jira-ensure-token!)
  (switch-to-buffer "*Jira Issues*")
  (jira-issues-mode)
  (jira-api--initialize-current-url)
  (jira-api-get-basic-data)
  (setq jira-issues--current-jql jql)
  (jira-issues--reset-pagination)
  (jira-issues--fetch-and-display nil))

(defun my/jira-open-saved-query ()
  "Prompt for a saved query by name and open the issues list with it applied."
  (interactive)
  (my/jira-ensure-token!)
  (let* ((all-queries (append my/jira-saved-queries jira-filters))
         (name (completing-read "Jira saved query: " (mapcar #'car all-queries) nil t))
         (jql  (cdr (assoc name all-queries))))
    (when jql
      (my/jira-show-jql! jql))))

(defun my/jira-open-issue ()
  "Prompt for a Jira issue key or URL and show that issue.
The prompt defaults to the issue key or Jira URL at point."
  (interactive)
  (require 'jira-complete)
  (require 'jira-detail)
  (my/jira-ensure-token!)
  ;; On bad input `jira-complete-ask-issue' returns its error message, so
  ;; check the key here.
  (let ((key (upcase (or (jira-complete-ask-issue "Jira issue (key or URL)") ""))))
    (unless (string-match-p "\\`[A-Z][A-Z0-9]*-[0-9]+\\'" key)
      (user-error "Not a Jira issue key or URL"))
    (jira-detail-show-issue key)))

(defvar my/jira-search-history nil
  "Minibuffer history for `my/jira-search'.")

(defun my/jira-search-jql (keywords &optional mine)
  "Return JQL for a full-text search on KEYWORDS, newest updates first.
`text ~' matches summary, description and comments.  With MINE
non-nil, keep only issues assigned to the current user.  Signals a
`user-error' when KEYWORDS is blank."
  (let ((words (string-trim keywords)))
    (when (string-empty-p words)
      (user-error "No search keywords"))
    (format "%stext ~ \"%s\" ORDER BY updated DESC"
            (if mine "assignee = currentUser() AND " "")
            (replace-regexp-in-string "[\"\\]" "\\\\\\&" words))))

(defun my/jira-search (keywords &optional mine)
  "List Jira issues that match KEYWORDS, newest updates first.
With a prefix argument (MINE), keep only issues assigned to you."
  (interactive
   (list (read-string (if current-prefix-arg "Search my Jira issues: " "Search Jira: ")
                      nil 'my/jira-search-history)
         current-prefix-arg))
  (my/jira-show-jql! (my/jira-search-jql keywords mine)))

;; `C-x j' is the Jira prefix; org-mode adds `l' and `i' (settings/work.el).
(keymap-global-set "C-x j o" #'my/jira-open-issue)
(keymap-global-set "C-x j s" #'my/jira-search)

(provide 'setup-jira)
;;; setup-jira.el ends here
