;;; init-languages.el --- Language modes, servers and formatters -*- lexical-binding: t; -*-

(require 'init-development)
(declare-function eglot-format-buffer "eglot")
(declare-function eglot-managed-p "eglot")
(defvar eglot-workspace-configuration)

(use-package treesit
  :custom
  (treesit-auto-install-grammar nil)
  (treesit-enabled-modes '(python-ts-mode js-ts-mode go-ts-mode
                           typescript-ts-mode tsx-ts-mode)))

(defun my-format-go ()
  (when (and (featurep 'eglot) (eglot-managed-p))
    (my-format-safely
     (lambda ()
       ;; gopls may offer no import edits when everything is already sorted.
       (condition-case nil
           (funcall (if (fboundp 'refactor-organize-imports)
                        'refactor-organize-imports
                      'eglot-code-action-organize-imports)
                    (point-min) (point-max))
         (user-error nil))
       (eglot-format-buffer)))))

(defun my-go-setup ()
  (setq-local eglot-workspace-configuration '(:gopls (:gofumpt t)))
  (my-enable-language-tools "gopls" #'my-format-go))

(use-package go-ts-mode
  :mode (("\\.go\\'" . go-ts-mode)
         ("/go\\.mod\\'" . go-mod-ts-mode)
         ("/go\\.work\\'" . go-work-ts-mode))
  :hook (go-ts-mode . my-go-setup))

(require 'init-python)
(require 'init-js-ts)

;; Emacs 32 ships markdown-ts-mode.  Emacs 31 uses the NonGNU ELPA mode.
(unless (locate-library "markdown-ts-mode")
  (use-package markdown-mode
    :no-require t
    :mode ("\\.md\\'" "\\.markdown\\'")))

(defun my-enable-parinfer ()
  (electric-pair-local-mode -1)
  (parinfer-rust-mode 1))

(use-package parinfer-rust-mode
  :commands parinfer-rust-mode
  :hook ((emacs-lisp-mode lisp-interaction-mode lisp-mode scheme-mode
                          clojure-mode clojurescript-mode clojurec-mode
                          clojure-ts-mode) . my-enable-parinfer)
  :custom
  (parinfer-rust-preferred-mode "smart")
  (parinfer-rust-auto-download nil)
  (parinfer-rust-disable-troublesome-modes t))

(provide 'init-languages)
