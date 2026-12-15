;;; early-init.el --- Configure frames before they appear -*- lexical-binding: t; -*-

(when (< emacs-major-version 31)
  (error "This configuration requires Emacs 31 or newer"))

(setopt tool-bar-mode nil
        scroll-bar-mode nil
        tab-bar-mode nil
        tab-bar-show nil
        global-tab-line-mode nil
        inhibit-startup-screen t)

;; Keep the standard archives ahead of MELPA for packages offered by both.
(with-eval-after-load 'package
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
  (setopt package-archive-priorities '(("gnu" . 2) ("nongnu" . 1))))
