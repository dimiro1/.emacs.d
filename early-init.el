;;; early-init.el --- Configure frames before they appear -*- lexical-binding: t; -*-

(when (< emacs-major-version 31)
  (error "This configuration requires Emacs 31 or newer"))

;; Start maximized, leaving subsequent frames independent.
(add-to-list 'initial-frame-alist '(fullscreen . maximized))

;; Terminal-only builds can omit the graphical frame controls.
(when (fboundp 'tool-bar-mode)
  (setopt tool-bar-mode nil))
(when (fboundp 'scroll-bar-mode)
  (setopt scroll-bar-mode nil))

(setopt tab-bar-mode nil
        tab-bar-show nil
        global-tab-line-mode nil
        inhibit-startup-screen t)

;; Keep the standard archives ahead of MELPA for packages offered by both.
(with-eval-after-load 'package
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
  ;; GNU ELPA's Avy 0.5.0 lacks the linum-mode declaration for modern Emacs.
  (setopt package-pinned-packages '((avy . "melpa"))
          package-archive-priorities '(("gnu" . 2) ("nongnu" . 1))))
