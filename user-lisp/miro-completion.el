;;; miro-completion.el --- Minibuffer, navigation and completion at point -*- lexical-binding: t; -*-

(use-package vertico
  :custom (vertico-mode t))

(use-package marginalia
  :custom (marginalia-mode t))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion))
     (eglot (styles basic flex))
     (eglot-capf (styles basic flex)))))

(use-package consult
  :bind (("C-x b" . consult-buffer)
         ("C-x p b" . consult-project-buffer)
         ("C-x p g" . consult-ripgrep)
         ("C-c t s" . consult-theme)
         ("M-y"   . consult-yank-pop)
         ("M-g g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-s l" . consult-line)
         ("M-s r" . consult-ripgrep)))

(use-package xref
  :defer t
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref))

(use-package avy
  :bind (("C-:" . avy-goto-char-timer)
         ("C-;" . avy-goto-char-timer))
  :custom
  (avy-all-windows t)
  (avy-keys '(?t ?n ?s ?e ?r ?i ?a ?o))) ; Colemak-DH home row

(defun miro-completion--corfu-auto ()
  "Enable automatic suggestions only for programming buffers."
  (setopt-local corfu-auto t))

(defvar corfu--index)
(defun miro-corfu-return ()
  "Accept an explicit selection, otherwise start a new line."
  (interactive)
  (if (>= corfu--index 0)
      (corfu-insert)
    (corfu-quit)
    (newline)))

(use-package corfu
  :demand t
  :functions (corfu-insert corfu-quit)
  :hook (prog-mode . miro-completion--corfu-auto)
  :bind (:map corfu-map
              ("RET" . miro-corfu-return)
              ("C-n" . corfu-next)
              ("C-p" . corfu-previous))
  :custom
  (corfu-preselect 'prompt)
  (corfu-auto-prefix 2)
  (corfu-auto-delay 0.2)
  (global-corfu-minibuffer nil)
  (global-corfu-mode t)
  :config
  ;; Let our RET command decide whether to accept the current preview.
  (add-to-list 'corfu-continue-commands 'miro-corfu-return))

(use-package corfu-popupinfo
  :after corfu
  :custom
  (corfu-popupinfo-delay '(0.8 . 0.4))
  (corfu-popupinfo-mode t))

(provide 'miro-completion)
