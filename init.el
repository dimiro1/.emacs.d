;;; init.el --- Personal configuration for Emacs 31+ -*- lexical-binding: t; -*-

;; Emacs adds user-lisp/ to load-path and compiles it before reading init.el.
;; Run make bootstrap once before starting a fresh checkout.
(require 'init-system)
(require 'init-defaults)
(require 'init-appearance)
(require 'init-completion)
(require 'init-development)
(require 'init-languages)
(require 'init-git)

(load custom-file 'noerror 'nomessage)
