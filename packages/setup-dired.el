;;; setup-dired.el --- Dired configuration -*- lexical-binding: t; -*-

(with-eval-after-load 'dired
  (require 'dired-x)

  ;; Open markdown files with Typora via dired-do-open
  (setq dired-guess-shell-alist-user
        '(("\\.md\\'" "typora")
          ("\\.markdown\\'" "typora")))

  ;; Advise dired-do-open to use typora for markdown files
  (defun dired-do-open--markdown-typora (orig-fn &rest args)
    "Open markdown files with Typora instead of xdg-open."
    (let ((files (dired-get-marked-files)))
      (if (and files
               (cl-every (lambda (f)
                           (string-match-p "\\.\\(md\\|markdown\\)\\'" f))
                         files))
          (apply #'start-process "typora" nil "typora" files)
        (apply orig-fn args))))
  (advice-add 'dired-do-open :around #'dired-do-open--markdown-typora)

  ;; Make dired less verbose, toggle with (
  (add-hook 'dired-mode-hook 'dired-hide-details-mode)

  ;; Move files between split panes
  (setq dired-dwim-target t)

  ;; Sort directories first
  ;; (setq dired-use-ls-dired t)
  ;; (setq dired-listing-switches "-lAXGh --group-directories-first --sort=name")

  ;; Don't ask me for recursive copies
  (setq dired-recursive-copies 'always)

  ;; C-a is nicer in dired if it moves back to start of files
  (define-key dired-mode-map (kbd "C-a") 'dired-back-to-start-of-files)

  ;; Mirror OSX folder navigation
  (define-key dired-mode-map (kbd "M-<up>") 'dired-jump)
  (define-key dired-mode-map (kbd "M-<down>") 'dired-find-file)

  ;; Delete files with k
  (define-key dired-mode-map (kbd "k") 'dired-do-delete)
  
  ;; Easier up directory
  (define-key dired-mode-map (kbd "-") 'dired-up-directory)

  ;; Open a directory in Nautilus (GNOME Files)
  (defun dired-open-in-nautilus (&optional dir)
    "Open DIR (or the current Dired directory) in Nautilus (GNOME Files)."
    (interactive)
    (start-process "nautilus" nil "nautilus" (or dir (dired-current-directory))))

  ;; E opens the file at point externally, unless point is on a
  ;; directory or on empty space, in which case it opens that
  ;; directory (or the current one) in Nautilus instead.
  (defun dired-do-open-or-nautilus ()
    "Open file at point externally, or open a directory in Nautilus.

If point is on a regular file, behave like `dired-do-open'.  If
point is on a directory, open that directory in Nautilus.  If
point is on empty space (no file at point), open the current
Dired directory in Nautilus."
    (interactive)
    (let ((file (dired-get-filename nil t)))
      (cond
       ((null file) (dired-open-in-nautilus (dired-current-directory)))
       ((file-directory-p file) (dired-open-in-nautilus file))
       (t (dired-do-open)))))
  (define-key dired-mode-map (kbd "E") 'dired-do-open-or-nautilus))

;; Annotate images (arrows, text, ...) with Omasnap, Omarchy's screenshot editor.
(defun my/annotate-image (&optional file)
  "Open image FILE in the Omasnap annotation editor.
Interactively, use the image at point in Dired, or the file visited by
the current buffer (e.g. in `image-mode').  Omasnap edits the image in a
separate window; Emacs is not blocked."
  (interactive)
  (let ((file (expand-file-name
               (or file
                   (and (derived-mode-p 'dired-mode) (dired-get-filename nil t))
                   buffer-file-name
                   (user-error "No image at point")))))
    (unless (executable-find "omasnap")
      (user-error "Omasnap is not installed (Omarchy only)"))
    (unless (and (file-regular-p file)
                 (string-match-p (image-file-name-regexp) file))
      (user-error "Not an image file: %s" (file-name-nondirectory file)))
    (start-process "omasnap" nil "omasnap" "--file" file)
    (message "Annotating %s" (file-name-nondirectory file))))

(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "C-c a") #'my/annotate-image))

(with-eval-after-load 'image-mode
  (define-key image-mode-map (kbd "C-c a") #'my/annotate-image))

;; Nicer navigation also in writeable dired
(with-eval-after-load 'wdired
  (define-key wdired-mode-map (kbd "C-a") 'dired-back-to-start-of-files)
  (define-key wdired-mode-map (vector 'remap 'beginning-of-buffer) 'dired-back-to-top)
  (define-key wdired-mode-map (vector 'remap 'end-of-buffer) 'dired-jump-to-bottom))

(defun dired-back-to-start-of-files ()
  (interactive)
  (backward-char (- (current-column) 2)))

(use-package dired-subtree
  :ensure t
  :after dired
  :bind (:map dired-mode-map
              ("<tab>" . dired-subtree-toggle)
              ("TAB" . dired-subtree-toggle)
              ("<backtab>" . dired-subtree-remove)
              ("S-TAB" . dired-subtree-remove))
  :config
  (setq dired-subtree-use-backgrounds nil))

(use-package dired-quick-sort
  :after dired
  :init
  (dired-quick-sort-setup)
  :config
  ;; Allow per-directory sort defaults via .dir-locals.el without prompting,
  ;; e.g. ~/Downloads: ((dired-mode . ((dired-quick-sort-sort-by-last . "time"))))
  (put 'dired-quick-sort-sort-by-last 'safe-local-variable #'stringp)
  (put 'dired-quick-sort-time-last 'safe-local-variable #'stringp)
  (put 'dired-quick-sort-reverse-last 'safe-local-variable #'characterp)
  (put 'dired-quick-sort-group-directories-last 'safe-local-variable #'characterp))

(defun my/dired-insert-directory-dotfiles-first (orig &rest args)
  "Call ORIG (`dired-insert-directory') with ARGS under C collation.
In the C locale, `.' sorts before letters, so dotfiles and dot-directories
appear first within their respective groups.  Only name sorting is
affected; time/size sorts and `--group-directories-first' behave as usual."
  (let ((process-environment (cons "LC_COLLATE=C" process-environment)))
    (apply orig args)))

(advice-add 'dired-insert-directory :around
            #'my/dired-insert-directory-dotfiles-first)

;; Diminish dired in modeline
(with-eval-after-load 'dired
  (when (fboundp 'diminish)
    (diminish 'dired-mode)))

(use-package dired-toggle-sudo
  :ensure t
  :after dired
  :bind (:map dired-mode-map
              ("C-c C-s" . dired-toggle-sudo))
  :config
  ;; Allow to use: /sudo:user@host:/path/to/file
  (with-eval-after-load 'tramp
    (add-to-list 'tramp-default-proxies-alist
                 '(".*" "\\`.+\\'" "/ssh:%h:"))))

(provide 'setup-dired)
;;; setup-dired.el ends here
