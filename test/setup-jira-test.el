;;; setup-jira-test.el --- Tests for setup-jira -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT tests for the Jira API URL rewrite in `setup-jira'.  The Jira
;; token is a scoped API token, which Atlassian accepts only through the
;; api.atlassian.com gateway; the site URL answers 401.  Run from the
;; repository root:
;;
;;   emacs -Q --batch -L . -L packages -l ert -l test/setup-jira-test.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; The tests load jira.el from `elpa/' and are skipped when it is not
;; installed there.

;;; Code:

(require 'ert)
(require 'use-package)
(require 'package)

;; `setup-jira' must not install packages in tests.
(setq use-package-ensure-function #'ignore)
(setq package-user-dir (expand-file-name "elpa" default-directory))
(package-initialize)

(defvar jira-base-url)
(defvar jira-api-version)
(declare-function jira-api--url "jira-api" (base-url endpoint))
(declare-function jira-api--get-current-url "jira-api" ())

(defconst setup-jira-test--site "https://teamohana.atlassian.net"
  "The Jira site URL configured in `setup-jira'.")

(defconst setup-jira-test--gateway
  "https://api.atlassian.com/ex/jira/7fa964ce-1020-4f9d-a9bd-2281e32368f4"
  "The api.atlassian.com gateway URL for the TeamOhana Jira site.")

(defmacro setup-jira-test--load ()
  "Load jira.el and `setup-jira', or skip the test if jira.el is missing.
A macro, because `skip-unless' works only in the body of `ert-deftest'."
  '(progn
     (skip-unless (require 'jira nil t))
     (require 'setup-jira)))

(ert-deftest setup-jira/api-calls-go-through-gateway ()
  "API endpoints resolve to the gateway URL, not the site URL."
  (setup-jira-test--load)
  (let ((jira-api-version 3))
    (should (equal (jira-api--url jira-base-url "myself")
                   (concat setup-jira-test--gateway "/rest/api/3/myself")))
    (should (equal (jira-api--url jira-base-url "search/jql")
                   (concat setup-jira-test--gateway "/rest/api/3/search/jql")))))

(ert-deftest setup-jira/full-site-endpoint-goes-through-gateway ()
  "A full site URL passed as the endpoint is rewritten to the gateway too."
  (setup-jira-test--load)
  (should (equal (jira-api--url jira-base-url
                                (concat setup-jira-test--site "/rest/api/3/issue/CHM-1"))
                 (concat setup-jira-test--gateway "/rest/api/3/issue/CHM-1"))))

(ert-deftest setup-jira/browse-links-stay-on-site ()
  "Issue links for the browser keep the site URL."
  (setup-jira-test--load)
  (should (equal (jira-api--get-current-url) setup-jira-test--site)))

(ert-deftest setup-jira/search-jql ()
  "Keywords become a full-text JQL search, newest updates first."
  (setup-jira-test--load)
  (should (equal (my/jira-search-jql "recruiting  sorting ")
                 "text ~ \"recruiting  sorting\" ORDER BY updated DESC"))
  (should (equal (my/jira-search-jql "impersonation" t)
                 (concat "assignee = currentUser() AND text ~ \"impersonation\""
                         " ORDER BY updated DESC"))))

(ert-deftest setup-jira/search-jql-escapes ()
  "Double quotes and backslashes in keywords are escaped for JQL."
  (setup-jira-test--load)
  (should (equal (my/jira-search-jql "\"Not set\" a\\b")
                 "text ~ \"\\\"Not set\\\" a\\\\b\" ORDER BY updated DESC")))

(ert-deftest setup-jira/search-jql-empty ()
  "Blank keywords signal a `user-error'."
  (setup-jira-test--load)
  (should-error (my/jira-search-jql "   ") :type 'user-error))

(defvar jira-detail--current-key)
(declare-function jira-utils-marked-items "jira-utils" ())
(declare-function jira-utils-marked-item "jira-utils" ())

(ert-deftest setup-jira/detail-buffer-targets-its-issue ()
  "In an issue detail buffer, the change menu acts on that buffer's issue.
jira.el picks its issues with this expression; it used to give (nil),
and the menu said \"Run jira-issues first\"."
  (setup-jira-test--load)
  (require 'jira-utils)
  (with-temp-buffer
    ;; tablist treats the line at point as the item when point is not at
    ;; the end of the buffer, so the buffer needs some text, as a real
    ;; detail buffer has.
    ;; Lines that start with `*' look like tablist marks.
    (insert "CHM-508  Some issue summary\n\nDescription\n* one\n* two\n")
    (goto-char (point-min))
    (setq-local jira-detail--current-key "CHM-508")
    (should (equal (or (jira-utils-marked-items) (list (jira-utils-marked-item)))
                   '("CHM-508")))
    ;; Otherwise the menu greys out Resolution and Estimate.
    (should-not (jira-utils-multiple-marked-items-p))))

(ert-deftest setup-jira/issue-list-keeps-marked-rows ()
  "In a tabulated list, marked rows and the row at point still count."
  (setup-jira-test--load)
  (require 'jira-utils)
  (with-temp-buffer
    (tablist-mode)
    (setq tabulated-list-format [("Key" 10 nil)]
          tabulated-list-entries '(("EX-1" ["EX-1"]) ("EX-2" ["EX-2"]) ("EX-3" ["EX-3"])))
    (tabulated-list-init-header)
    (tabulated-list-print)
    (goto-char (point-min))
    (should (equal (jira-utils-marked-items) '("EX-1")))
    (should (equal (jira-utils-marked-item) "EX-1"))
    (tablist-put-mark)
    (forward-line 2)
    (tablist-put-mark)
    (should (equal (jira-utils-marked-items) '("EX-1" "EX-3")))
    (should (jira-utils-multiple-marked-items-p))))

(provide 'setup-jira-test)
;;; setup-jira-test.el ends here
