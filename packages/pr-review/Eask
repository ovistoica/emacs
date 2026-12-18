;; -*- mode: eask; lexical-binding: t -*-

(setq load-prefer-newer t)

;; Never load a `.eln' in place of a `.elc': an interactive Emacs using
;; this checkout native-compiles it into the eln-cache, and native code
;; ignores buttercup spies on primitives (e.g. `completing-read'), so
;; tests would hit real prompts and block reading stdin.
(setq load-no-native t)

(package "pr-review"
         "0.1.0"
         "Review pull requests of a code host in Magit")

(keywords "vc" "tools")

(package-file "pr-review.el")

(files "pr-review*.el")

(source 'gnu)
(source 'melpa)

(depends-on "emacs" "29.1")
(depends-on "magit")
(depends-on "transient")

(development
 (depends-on "buttercup")
 (depends-on "markdown-mode")
 (depends-on "eca")
 ;; The tests of the LSP root and of finish run the real session code,
 ;; with `lsp-session-file' in a temp directory; no server starts.
 (depends-on "lsp-mode")
 (depends-on "magit-difftastic" :repo "rschmukler/magit-difftastic" :fetcher 'github))
