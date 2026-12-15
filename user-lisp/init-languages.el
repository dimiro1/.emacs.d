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

(defun my-format-python ()
  (when (executable-find "ruff")
    (my-format-safely
     (lambda ()
       (my-filter-buffer "ruff" "check" "--select" "I" "--fix-only"
                         "--stdin-filename" buffer-file-name "-")
       (my-filter-buffer "ruff" "format" "--stdin-filename" buffer-file-name "-")))))

(defun my-python-setup ()
  (my-enable-language-tools "pyright-langserver" #'my-format-python))

(use-package python
  :hook (python-ts-mode . my-python-setup))

(defun my-project-prettier ()
  "Find the nearest Prettier executable within this project."
  (when-let* ((project (project-current))
              (root (directory-file-name (project-root project)))
              (dir (directory-file-name default-directory)))
    (catch 'found
      (while (file-in-directory-p dir root)
        (let ((bin (expand-file-name "node_modules/.bin/prettier" dir)))
          (when (file-executable-p bin) (throw 'found bin)))
        (when (file-equal-p dir root) (throw 'found nil))
        (setq dir (directory-file-name (file-name-directory dir)))))))

(defun my-format-web ()
  (my-format-safely
   (lambda ()
     (when-let* ((bin (my-project-prettier)))
       (my-filter-buffer bin "--stdin-filepath" buffer-file-name)))))

(defun my-web-setup ()
  (my-enable-language-tools "typescript-language-server" #'my-format-web))

(use-package js
  :mode ("\\.[cm]?jsx?\\'" . js-ts-mode)
  :hook (js-ts-mode . my-web-setup))

(use-package typescript-ts-mode
  :mode (("\\.[cm]?ts\\'" . typescript-ts-mode)
         ("\\.tsx\\'" . tsx-ts-mode))
  :hook ((typescript-ts-mode tsx-ts-mode) . my-web-setup))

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
