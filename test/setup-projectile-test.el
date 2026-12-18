;;; setup-projectile-test.el --- Tests for setup-projectile -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT tests for `my/ignore-project?': which project roots stay out of
;; `projectile-known-projects'.  Run from the repository root:
;;
;;   emacs -Q --batch -L . -L packages -l ert -l test/setup-projectile-test.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; The test with Projectile itself loads it from `elpa/' and is skipped
;; when it is not installed there.

;;; Code:

(require 'ert)
(require 'use-package)

;; `setup-projectile' says `:ensure t'; tests never install packages.
(setq use-package-ensure-function #'ignore)
(require 'setup-projectile)

(defvar projectile-known-projects)
(defvar projectile-known-projects-file)
(defvar projectile-ignored-project-function)
(declare-function projectile-add-known-project "projectile" (project-root))
(declare-function projectile-project-root "projectile" (&optional dir))

(ert-deftest my/ignore-project?-review-worktree ()
  "A review worktree of reviewnator is ignored, with or without a final slash.
A review label after the id, as in `review-14593-CHM-513', is ignored too."
  (should (my/ignore-project? "/home/u/work/kapital-worktrees/review-14593/"))
  (should (my/ignore-project? "/home/u/work/kapital-worktrees/review-14593"))
  (should (my/ignore-project? "/home/u/work/kapital-worktrees/review-14593-CHM-513/"))
  (should (my/ignore-project? "/home/u/work/kapital-worktrees/review-14593-fix-report")))

(ert-deftest my/ignore-project?-other-projects ()
  "Main clones, agent worktrees and lookalikes are not ignored."
  (should-not (my/ignore-project? "/home/u/work/kapital/"))
  (should-not (my/ignore-project? "/home/u/work/kapital-worktrees/CHM-513/"))
  (should-not (my/ignore-project? "/home/u/work/kapital-worktrees/review-notes/"))
  (should-not (my/ignore-project? "/home/u/work/kapital-worktrees/review-14593/sub/"))
  (should-not (my/ignore-project? "/home/u/work/review-14593/")))

(ert-deftest my/ignore-project?-gitlibs ()
  "Clojure's \".gitlibs\" dependency checkouts are still ignored."
  (should (my/ignore-project? "/home/u/.gitlibs/libs/io.github/foo/abc123/")))

(defconst setup-projectile-test--root
  (file-name-directory
   (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "Root of the configuration that this test file is in.")

(defun setup-projectile-test--projectile-dir ()
  "Return the directory of the installed Projectile package, or nil.
A worktree of the configuration has no `elpa/', so the main checkout's
is used then."
  (car (or (file-expand-wildcards
            (expand-file-name "elpa/projectile-[0-9]*" setup-projectile-test--root))
           (file-expand-wildcards
            (expand-file-name "elpa/projectile-[0-9]*" user-emacs-directory))
           (file-expand-wildcards "~/.config/emacs/elpa/projectile-[0-9]*"))))

(ert-deftest my/ignore-project?-projectile ()
  "Projectile finds the root of a review worktree but does not remember it."
  (let ((projectile-dir (setup-projectile-test--projectile-dir)))
    (skip-unless projectile-dir)
    ;; Without `after-load-alist' the `:config' of `setup-projectile' does
    ;; not run: no `projectile-mode', so the user's known-projects file is
    ;; never read or written.
    (let ((load-path (cons projectile-dir load-path))
          (after-load-alist nil))
      (require 'projectile))
    (let* ((parent (make-temp-file "setup-projectile-test-" t))
           (root (file-name-as-directory
                  (expand-file-name "repo-worktrees/review-7" parent)))
           (projectile-known-projects nil)
           (projectile-known-projects-file (expand-file-name "known-projects.eld" parent))
           (projectile-ignored-project-function #'my/ignore-project?))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "src" root) t)
            (with-temp-file (expand-file-name ".git" root)
              (insert "gitdir: /nowhere\n"))
            (should (equal (projectile-project-root (expand-file-name "src/" root))
                           (file-truename root)))
            (projectile-add-known-project root)
            (should (equal projectile-known-projects nil)))
        (delete-directory parent t)))))

;;; setup-projectile-test.el ends here
