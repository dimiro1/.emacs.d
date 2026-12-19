;;; setup.el --- Shared batch setup and dependencies -*- lexical-binding: t; -*-

(load (expand-file-name "early-init.el" user-emacs-directory))
(require 'package)
(package-initialize)

(defconst miro-packages
  (append '(vertico marginalia consult orderless corfu avy expand-region magit diff-hl
            modus-themes ef-themes spacious-padding parinfer-rust-mode eca)
          (when (eq system-type 'darwin) '(exec-path-from-shell))
          (unless (locate-library "markdown-ts-mode") '(markdown-mode))))

(defconst miro-grammars
  (append '(go gomod gowork python javascript jsdoc typescript tsx)
          (when (locate-library "markdown-ts-mode") '(markdown markdown-inline))))
