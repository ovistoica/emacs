;;; pr-review-bitbucket-test.el --- Pure tests of the Bitbucket module -*- lexical-binding: t; -*-

;;; Commentary:

;; Link parsing, the choice of the clone, the facts of a pull request and the
;; sorting of `bkt' and fetch errors.  No git, no network, no buffers.

;;; Code:

(require 'buttercup)
(require 'pr-review-bitbucket)

(describe "pr-review-host-parse-link on Bitbucket"
  (it "reads the workspace, repository and id of a pull request link"
    (expect (pr-review-host-parse-link
             'bitbucket "https://bitbucket.org/ohanainc/kapital/pull-requests/14593")
            :to-equal '(:workspace "ohanainc" :repo "kapital" :id 14593)))

  (it "accepts a trailing path, query or fragment"
    (dolist (link '("https://bitbucket.org/ohanainc/kapital/pull-requests/14593/diff"
                    "https://bitbucket.org/ohanainc/kapital/pull-requests/14593/overview"
                    "https://bitbucket.org/ohanainc/kapital/pull-requests/14593/"
                    "https://bitbucket.org/ohanainc/kapital/pull-requests/14593?w=1"
                    "https://bitbucket.org/ohanainc/kapital/pull-requests/14593#comment-9"
                    "  https://bitbucket.org/ohanainc/kapital/pull-requests/14593\n"))
      (expect (pr-review-host-parse-link 'bitbucket link)
              :to-equal '(:workspace "ohanainc" :repo "kapital" :id 14593))))

  (it "returns nil for anything else"
    (dolist (text '(""
                    "14593"
                    "https://bitbucket.org/ohanainc/kapital"
                    "https://bitbucket.org/ohanainc/kapital/pull-requests/"
                    "https://bitbucket.org/ohanainc/kapital/pull-requests/abc"
                    "https://bitbucket.org/ohanainc/kapital/pull-requests/14593abc"
                    "https://github.com/ohanainc/kapital/pull/14593"
                    "https://bitbucket.org.evil.com/ohanainc/kapital/pull-requests/1"
                    "see https://bitbucket.org/ohanainc/kapital/pull-requests/14593"))
      (expect (pr-review-host-parse-link 'bitbucket text) :to-be nil))))

(describe "pr-review-host-link on Bitbucket"
  (it "returns the canonical link of a pull request"
    (expect (pr-review-host-link 'bitbucket "ohanainc" "kapital" 14593)
            :to-equal "https://bitbucket.org/ohanainc/kapital/pull-requests/14593")))

(describe "pr-review-host-choose-clones on Bitbucket"
  (it "matches an SSH origin"
    (expect (pr-review-host-choose-clones
             'bitbucket
             '(("~/workspace/kapital/"
                ("origin" . "git@ssh.bitbucket.org:ohanainc/kapital.git"))
               ("~/workspace/other/" ("origin" . "git@bitbucket.org:ohanainc/other.git")))
             "ohanainc" "kapital")
            :to-equal '("~/workspace/kapital/")))

  (it "matches an HTTPS origin, with or without user and .git"
    (expect (pr-review-host-choose-clones
             'bitbucket
             '(("/a/" ("origin" . "https://ovi@bitbucket.org/ohanainc/kapital.git"))
               ("/b/" ("origin" . "https://bitbucket.org/ohanainc/kapital"))
               ("/c/" ("origin" . "ssh://git@bitbucket.org/ohanainc/kapital.git/")))
             "ohanainc" "kapital")
            :to-equal '("/a/" "/b/" "/c/")))

  (it "matches a clone by any of its remotes, not only origin"
    (expect (pr-review-host-choose-clones
             'bitbucket
             '(("/fork/" ("origin" . "git@bitbucket.org:ovi/kapital.git")
                ("upstream" . "git@bitbucket.org:ohanainc/kapital.git"))
               ("/other/" ("origin" . "git@bitbucket.org:ovi/kapital.git")))
             "ohanainc" "kapital")
            :to-equal '("/fork/")))

  (it "returns nil when no remote names the repository"
    (expect (pr-review-host-choose-clones
             'bitbucket
             '(("/a/" ("origin" . "git@bitbucket.org:ohanainc/kapital-old.git"))
               ("/b/" ("origin" . "git@bitbucket.org:other/kapital.git")
                ("upstream" . "git@bitbucket.org:xohanainc/kapital.git"))
               ("/d/"))
             "ohanainc" "kapital")
            :to-be nil))

  (it "lets the override alist win over the match"
    (expect (pr-review-host-choose-clones
             'bitbucket
             '(("/a/" ("origin" . "git@bitbucket.org:ohanainc/kapital.git")))
             "ohanainc" "kapital"
             '(("ohanainc/other" . "/x/") ("ohanainc/kapital" . "/y/")))
            :to-equal '("/y/"))))

(describe "pr-review-host-remote-names-p on Bitbucket"
  (it "is non-nil for a remote URL that names the repository"
    (expect (pr-review-host-remote-names-p
             'bitbucket "git@bitbucket.org:ohanainc/kapital.git" "ohanainc" "kapital")
            :to-be-truthy)
    (expect (pr-review-host-remote-names-p
             'bitbucket "git@bitbucket.org:ovi/kapital.git" "ohanainc" "kapital")
            :not :to-be-truthy)))

(describe "pr-review-host-review-remote on Bitbucket"
  (it "is the one remote that names the repository"
    (expect (pr-review-host-review-remote
             'bitbucket
             '(("origin" . "git@bitbucket.org:ovi/kapital.git")
               ("upstream" . "git@bitbucket.org:ohanainc/kapital.git"))
             "ohanainc" "kapital")
            :to-equal "upstream"))

  (it "is origin when several remotes name the repository"
    (expect (pr-review-host-review-remote
             'bitbucket
             '(("mirror" . "git@bitbucket.org:ohanainc/kapital.git")
               ("origin" . "https://bitbucket.org/ohanainc/kapital"))
             "ohanainc" "kapital")
            :to-equal "origin"))

  (it "is else the first remote that names it, in the order given"
    (expect (pr-review-host-review-remote
             'bitbucket
             '(("a" . "git@bitbucket.org:ohanainc/kapital.git")
               ("b" . "https://bitbucket.org/ohanainc/kapital")
               ("origin" . "git@bitbucket.org:ovi/kapital.git"))
             "ohanainc" "kapital")
            :to-equal "a"))

  (it "is origin, else the first remote, when no remote names the repository"
    (expect (pr-review-host-review-remote
             'bitbucket
             '(("a" . "/a") ("origin" . "/o"))
             "ohanainc" "kapital")
            :to-equal "origin")
    (expect (pr-review-host-review-remote 'bitbucket '(("a" . "/a") ("b" . "/b"))
                                          "ohanainc" "kapital")
            :to-equal "a")))

(defconst pr-review-bitbucket-test--ssh-stderr
  (concat "ssh: Could not resolve hostname bitbucket.org: Name or service not known\n"
          "fatal: Could not read from remote repository.\n\n"
          "Please make sure you have the correct access rights\n"
          "and the repository exists.\n")
  "Stderr of `git fetch' without network.")

(describe "pr-review-bitbucket-error-kind"
  (it "sorts each stderr into its kind"
    (dolist (case
             `((not-found . ,(concat "Error: GET https://api.bitbucket.org/2.0/repositories/"
                                     "ohanainc/kapital/pullrequests/999999: 404 Not Found"))
               (no-access . ,(concat "Error: GET https://api.bitbucket.org/2.0/repositories/"
                                     "ohanainc/secret/pullrequests/1: 404 Not Found\n"
                                     "Repository ohanainc/secret not found"))
               (no-access . "Error: 403 Forbidden")
               (timeout . "bkt timed out after 15 s")
               (source-branch-gone . "fatal: couldn't find remote ref refs/heads/CHM-881-fix\n")
               (network . ,pr-review-bitbucket-test--ssh-stderr)
               (network . ,(concat "ssh: connect to host bitbucket.org port 22: "
                                   "Connection timed out\n"))
               (network . "Error: dial tcp: lookup api.bitbucket.org: no such host")
               (other . "fatal: bad object 1234\n")
               (other . "")))
      (expect (cons (pr-review-bitbucket-error-kind (cdr case)) (cdr case))
              :to-equal case))))

(describe "pr-review-host-error-message on Bitbucket"
  (it "names the pull request, what failed and the first error line"
    (expect (pr-review-host-error-message
             'bitbucket 14593 "fetch" pr-review-bitbucket-test--ssh-stderr)
            :to-equal (concat "#14593: fetch failed: ssh: Could not resolve hostname "
                              "bitbucket.org: Name or service not known")))

  (it "names the branch that is gone"
    (expect (pr-review-host-error-message
             'bitbucket 14593 "fetch" "fatal: couldn't find remote ref refs/heads/CHM-881-fix\n")
            :to-equal "#14593: source branch CHM-881-fix is gone from Bitbucket"))

  (it "words each other kind"
    (expect (pr-review-host-error-message
             'bitbucket 7 "Bitbucket request" "\nError: GET /x: 404 Not Found\n")
            :to-equal "#7: pull request not found on Bitbucket: Error: GET /x: 404 Not Found")
    (expect (pr-review-host-error-message 'bitbucket 7 "Bitbucket request" "Error: 403 Forbidden")
            :to-equal "#7: no access to the repository on Bitbucket: Error: 403 Forbidden")
    (expect (pr-review-host-error-message
             'bitbucket 7 "Bitbucket request" "bkt timed out after 15 s")
            :to-equal "#7: Bitbucket request timed out: bkt timed out after 15 s")
    (expect (pr-review-host-error-message 'bitbucket 7 "fetch" "fatal: bad object 1234\n")
            :to-equal "#7: fetch failed: fatal: bad object 1234")
    (expect (pr-review-host-error-message 'bitbucket 7 "fetch" "")
            :to-equal "#7: fetch failed: no error output")))

(describe "pr-review-bitbucket-pull-request-facts"
  (it "maps the fields of a pull request to a plist"
    (expect (pr-review-bitbucket-pull-request-facts
             '((id . 14593)
               (title . "Change report part currencies")
               (description . "Line one\nLine two")
               (state . "OPEN")
               (author (display_name . "Ovi Stoica") (uuid . "{x}"))
               (source (branch (name . "CHM-881-currencies"))
                       (commit (hash . "0123456789ab"))
                       (repository (full_name . "ohanainc/kapital")))
               (destination (branch (name . "main"))
                            (commit (hash . "ba9876543210"))
                            (repository (full_name . "ohanainc/kapital")))))
            :to-equal '(:title "Change report part currencies"
                        :author "Ovi Stoica"
                        :author-id "{x}"
                        :description "Line one\nLine two"
                        :state open
                        :source "CHM-881-currencies"
                        :destination "main"
                        :source-hash "0123456789ab"
                        :destination-hash "ba9876543210"
                        :source-repository "ohanainc/kapital"
                        :from-fork nil
                        :closed-by nil)))

  (it "names who closed a merged or declined pull request"
    (expect (plist-get (pr-review-bitbucket-pull-request-facts
                        '((state . "MERGED") (closed_by (display_name . "Ann Lee"))))
                       :closed-by)
            :to-equal "Ann Lee"))

  (it "reads the states pr-review knows as symbols, and keeps another as its string"
    (expect (mapcar (lambda (state)
                      (plist-get (pr-review-bitbucket-pull-request-facts
                                  `((state . ,state)))
                                 :state))
                    '("OPEN" "MERGED" "DECLINED" "SUPERSEDED"))
            :to-equal '(open merged closed "SUPERSEDED")))

  (it "says a pull request is from a fork when its source repository is another"
    (expect (plist-get (pr-review-bitbucket-pull-request-facts
                        '((source (repository (full_name . "someone/kapital")))
                          (destination (repository (full_name . "ohanainc/kapital")))))
                       :from-fork)
            :not :to-be nil)))

(describe "The Bitbucket state names"
  (it "says open, merged and declined"
    (expect (mapcar (apply-partially #'pr-review-host-state-name 'bitbucket)
                    '(open merged closed))
            :to-equal '("open" "merged" "declined"))))

(describe "The Bitbucket adapter"
  (it "reads the current user as the uuid of GET /user"
    (spy-on 'pr-review-bitbucket--api
            :and-return-value '((display_name . "Ovi Stoica") (uuid . "{u-1}")))
    (expect (pr-review-host-current-user 'bitbucket) :to-equal "{u-1}")
    (expect 'pr-review-bitbucket--api :to-have-been-called-with "/user"))

  (it "still refuses a pull request from a fork"
    (expect (pr-review-host-check 'bitbucket "ohanainc" "kapital" 7
                                  '(:state open :source-repository "someone/kapital"
                                           :from-fork t))
            :to-throw 'user-error
            (list (concat "#7 comes from the fork someone/kapital. "
                          "pr-review reviews only branches of ohanainc/kapital."))))

  (it "gives the facts of a pull request, with the author id"
    (spy-on 'pr-review-bitbucket--api
            :and-return-value '((state . "OPEN") (author (display_name . "A") (uuid . "{a}"))))
    (let ((facts (pr-review-host-pull-request 'bitbucket "ws" "repo" 7)))
      (expect (plist-get facts :author-id) :to-equal "{a}")
      (expect (plist-get facts :state) :to-be 'open))
    (expect 'pr-review-bitbucket--api
            :to-have-been-called-with "/repositories/ws/repo/pullrequests/7"))

  (it "passes the facts to the callback of an asynchronous read"
    (let (got)
      (spy-on 'pr-review-bitbucket--api
              :and-call-fake (lambda (_path callback)
                               (funcall callback '((state . "OPEN") (author (uuid . "{a}")))
                                        nil)))
      (pr-review-host-pull-request 'bitbucket "ws" "repo" 7
                                   (lambda (facts error) (setq got (list facts error))))
      (expect (plist-get (car got) :author-id) :to-equal "{a}")
      (expect (cadr got) :to-be nil)))

  (it "signals an error of the code host seam"
    (expect (get 'pr-review-bitbucket-error 'error-conditions)
            :to-contain 'pr-review-host-error))

  (it "posts one inline range comment as a draft with POST and a JSON body"
    (spy-on 'pr-review-bitbucket--api
            :and-return-value
            '((id . 4242) (pending . t)
              (links
               (html
                (href . "https://bitbucket.org/ws/repo/pull-requests/7/_/diff#comment-4242")))))
    (expect (pr-review-host-post-comment 'bitbucket "ws" "repo" 7 "0123abc"
                                         '(:file "src/a.clj" :side new :first 3 :last 5)
                                         "Use a constant." t)
            :to-equal '(:id 4242
                        :link "https://bitbucket.org/ws/repo/pull-requests/7/_/diff#comment-4242"
                        :pending t))
    (let ((args (spy-calls-args-for 'pr-review-bitbucket--api 0)))
      (expect (seq-take args 3)
              :to-equal '("/repositories/ws/repo/pullrequests/7/comments" nil "POST"))
      (expect (json-parse-string (nth 3 args) :object-type 'alist)
              :to-equal '((content (raw . "Use a constant."))
                          (inline (path . "src/a.clj") (to . 5) (start_to . 3))
                          (pending . t)))))

  (it "reads a comment that came back published as not pending"
    (spy-on 'pr-review-bitbucket--api
            :and-return-value '((id . 5) (pending) (links (html (href . "L")))))
    (expect (pr-review-host-post-comment 'bitbucket "ws" "repo" 7 "0123abc" nil "Hi." t)
            :to-equal '(:id 5 :link "L" :pending nil))))

(describe "pr-review-bitbucket-comment-request"
  (it "has no inline for a comment on the pull request, and no pending when published"
    (expect (pr-review-bitbucket-comment-request nil "Hi." nil)
            :to-equal '((content (raw . "Hi.")))))

  (it "has only the path for a comment on a whole file"
    (expect (pr-review-bitbucket-comment-request '(:file "a.clj") "Hi." nil)
            :to-equal '((content (raw . "Hi.")) (inline (path . "a.clj")))))

  (it "has to for one new-side line, and start_to for a range"
    (expect (pr-review-bitbucket-comment-request
             '(:file "a.clj" :side new :first 4 :last 4) "Hi." nil)
            :to-equal '((content (raw . "Hi.")) (inline (path . "a.clj") (to . 4))))
    (expect (pr-review-bitbucket-comment-request
             '(:file "a.clj" :side new :first 2 :last 4) "Hi." nil)
            :to-equal '((content (raw . "Hi."))
                        (inline (path . "a.clj") (to . 4) (start_to . 2)))))

  (it "has from and start_from on the old side, and pending for a draft"
    (expect (pr-review-bitbucket-comment-request
             '(:file "a.clj" :side old :first 2 :last 4) "Hi." t)
            :to-equal '((content (raw . "Hi."))
                        (inline (path . "a.clj") (from . 4) (start_from . 2))
                        (pending . t)))
    (expect (pr-review-bitbucket-comment-request
             '(:file "a.clj" :side old :first 4 :last 4) "Hi." nil)
            :to-equal '((content (raw . "Hi.")) (inline (path . "a.clj") (from . 4))))))

(describe "pr-review-bitbucket-full-sha"
  (it "expands a short hash through the commit endpoint of the repository"
    (spy-on 'pr-review-bitbucket--api
            :and-return-value
            '((hash . "0123456789abcdef0123456789abcdef01234567") (type . "commit")))
    (expect (pr-review-bitbucket-full-sha "ws" "repo" "0123456789ab")
            :to-equal "0123456789abcdef0123456789abcdef01234567")
    (expect 'pr-review-bitbucket--api
            :to-have-been-called-with "/repositories/ws/repo/commit/0123456789ab"))

  (it "returns a full SHA as it is, without a request"
    (spy-on 'pr-review-bitbucket--api)
    (expect (pr-review-bitbucket-full-sha "ws" "repo"
                                          "0123456789abcdef0123456789abcdef01234567")
            :to-equal "0123456789abcdef0123456789abcdef01234567")
    (expect 'pr-review-bitbucket--api :not :to-have-been-called))

  (it "signals a Bitbucket error when the answer has no full SHA"
    (spy-on 'pr-review-bitbucket--api :and-return-value '((type . "error")))
    (expect (pr-review-bitbucket-full-sha "ws" "repo" "0123456789ab")
            :to-throw 'pr-review-bitbucket-error)))

(describe "pr-review-bitbucket--api"
  :var (dir)
  (before-each
    (setq dir (make-temp-file "pr-review-bkt-" t))
    (let ((script (expand-file-name "bkt" dir)))
      (with-temp-file script
        (insert "#!/bin/sh\n"
                "[ \"$1\" = api ] || exit 2\n"
                "if [ \"$2\" = /missing ]; then\n"
                "  echo 'Error: GET /missing: 404 Not Found' >&2; exit 1\n"
                "fi\n"
                "if [ \"$3\" = -X ] && [ \"$5\" = --input ]; then\n"
                "  printf '{\"path\":\"%s\",\"method\":\"%s\",\"input\":%s}' \"$2\" \"$4\" \"$6\"\n"
                "  exit 0\n"
                "fi\n"
                "printf '{\"path\":\"%s\",\"state\":\"OPEN\",\"none\":null,"
                "\"list\":[1,2],\"source\":{\"branch\":{\"name\":\"b\"}}}' \"$2\"\n"))
      (set-file-modes script #o755)
      (setq pr-review-bitbucket-program script)))
  (after-each
    (setq pr-review-bitbucket-program "bkt")
    (delete-directory dir t))

  (it "returns the parsed JSON of an API path"
    (expect (pr-review-bitbucket--api "/repositories/ws/repo/pullrequests/1")
            :to-equal '((path . "/repositories/ws/repo/pullrequests/1")
                        (state . "OPEN") (none) (list 1 2)
                        (source (branch (name . "b")))))
    (expect (with-current-buffer "*pr-review-log*" (buffer-string))
            :to-match "api /repositories/ws/repo/pullrequests/1"))

  (it "signals the error kind and the error output on failure"
    (expect (pr-review-bitbucket--api "/missing")
            :to-throw 'pr-review-bitbucket-error
            '(:kind not-found :err "Error: GET /missing: 404 Not Found\n" :path "/missing"))
    (expect (with-current-buffer "*pr-review-log*" (buffer-string))
            :to-match "Error: GET /missing: 404 Not Found"))

  (it "sends a method and a JSON body with -X and --input, synchronously"
    (expect (pr-review-bitbucket--api "/repositories/ws/repo/pullrequests/1/comments" nil
                                      "POST" "{\"content\":{\"raw\":\"Hi\"}}")
            :to-equal '((path . "/repositories/ws/repo/pullrequests/1/comments")
                        (method . "POST") (input (content (raw . "Hi")))))
    (expect (with-current-buffer "*pr-review-log*" (buffer-string))
            :to-match "api /repositories/ws/repo/pullrequests/1/comments -X POST --input"))

  ;; Regression: while another process keeps sending output, as an ECA
  ;; chat or a language server does, Emacs may never run the sentinel of
  ;; the finished `bkt' process; the call froze Emacs until C-g.
  (it "returns while another process keeps sending output"
    (let ((noise (make-process :name "pr-review-test-noise" :connection-type 'pipe
                               :noquery t :command '("yes" "noise")
                               :filter #'ignore)))
      (unwind-protect
          (expect (with-timeout (5 'hung)
                    (alist-get 'state (pr-review-bitbucket--api "/user")))
                  :to-equal "OPEN")
        (delete-process noise))))

  (it "calls the callback with the result when run asynchronously"
    (let (calls)
      (pr-review-bitbucket--api "/ok" (lambda (result error) (push (list result error) calls)))
      (with-timeout (10 (error "No callback"))
        (while (not calls) (accept-process-output nil 0.05)))
      (expect (alist-get 'path (car (car calls))) :to-equal "/ok")
      (expect (cadr (car calls)) :to-be nil)))

  (it "calls the callback with the error when run asynchronously"
    (let (calls)
      (pr-review-bitbucket--api "/missing"
                                (lambda (result error) (push (list result error) calls)))
      (with-timeout (10 (error "No callback"))
        (while (not calls) (accept-process-output nil 0.05)))
      (expect (car calls)
              :to-equal '(nil (:kind not-found :err "Error: GET /missing: 404 Not Found\n"
                               :path "/missing"))))))

(provide 'pr-review-bitbucket-test)
;;; pr-review-bitbucket-test.el ends here
