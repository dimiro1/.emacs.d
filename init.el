;;; init.el --- Personal configuration for Emacs 31+ -*- lexical-binding: t; -*-

;; Emacs adds user-lisp/ to load-path and compiles it before reading init.el.
;; Run make bootstrap once before starting a fresh checkout.
(require 'miro-system)
(require 'miro-processes)
(require 'miro-defaults)
(require 'miro-appearance)
(require 'miro-completion)
(require 'miro-project)
(require 'miro-eca)
(require 'miro-languages)
(require 'miro-git)

(load custom-file 'noerror 'nomessage)
;; Honor saved theme and typography preferences on the first load.
(load-theme (car miro-theme-pair) t)
