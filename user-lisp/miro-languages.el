;;; miro-languages.el --- Tree-sitter, language modes and hooks -*- lexical-binding: t; -*-

(require 'miro-language-tools)

(declare-function eglot-format-buffer "eglot")
(declare-function eglot-managed-p "eglot")

(use-package treesit
  :custom
  (treesit-font-lock-level 4)
  (treesit-auto-install-grammar nil)
  (treesit-enabled-modes '(python-ts-mode js-ts-mode go-ts-mode
                           typescript-ts-mode tsx-ts-mode)))

(defun miro-languages--format-go ()
  (when (and (featurep 'eglot) (eglot-managed-p))
    (miro-format-safely
     (lambda ()
       ;; gopls may offer no import edits when everything is already sorted.
       (condition-case nil
           (funcall (if (fboundp 'refactor-organize-imports)
                        'refactor-organize-imports
                      'eglot-code-action-organize-imports)
                    (point-min) (point-max))
         (user-error nil))
       (eglot-format-buffer)))))

(defun miro-languages--setup-go ()
  (miro-enable-language-tools "gopls" #'miro-languages--format-go))

(use-package go-ts-mode
  :mode (("\\.go\\'" . go-ts-mode)
         ("/go\\.mod\\'" . go-mod-ts-mode)
         ("/go\\.work\\'" . go-work-ts-mode))
  :hook (go-ts-mode . miro-languages--setup-go))

(require 'miro-python)
(require 'miro-js-ts)

(use-package elisp-inlay-hints
  :hook (emacs-lisp-mode . elisp-inlay-hints-mode))

;; Emacs 32 ships markdown-ts-mode.  Emacs 31 uses the NonGNU ELPA mode.
(unless (locate-library "markdown-ts-mode")
  (use-package markdown-mode
    :no-require t
    :mode ("\\.md\\'" "\\.markdown\\'")))

(defun miro-languages--enable-parinfer ()
  (electric-pair-local-mode -1)
  (parinfer-rust-mode 1))

(use-package parinfer-rust-mode
  :commands parinfer-rust-mode
  :hook ((emacs-lisp-mode lisp-interaction-mode lisp-mode scheme-mode
                          clojure-mode clojurescript-mode clojurec-mode
                          clojure-ts-mode) . miro-languages--enable-parinfer)
  :custom
  (parinfer-rust-preferred-mode "smart")
  (parinfer-rust-auto-download nil)
  (parinfer-rust-disable-troublesome-modes t))

(provide 'miro-languages)
