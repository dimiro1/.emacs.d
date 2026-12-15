;;; load.el --- Load the configuration in a batch process -*- lexical-binding: t; -*-

;; Keep test runs from writing interactive histories on exit.
(prepare-user-lisp)
(load (expand-file-name "init.el" user-emacs-directory))
(setq kill-emacs-hook nil)
