;;; init-python.el --- Pyright and optional formatting -*- lexical-binding: t; -*-

(require 'init-development)

(defcustom my-python-formatter nil
  "Optional formatter for projects that request it in .dir-locals.el."
  :type '(choice (const nil) (const black) (const ruff))
  :safe (lambda (value) (memq value '(nil black ruff)))
  :group 'python)

(defun my-format-python ()
  "Run only the explicitly selected formatter, without sorting imports."
  (when my-python-formatter
    (my-format-safely
     (lambda ()
       (let* ((name (symbol-name my-python-formatter))
              (bin (or (my-project-executable (concat ".venv/bin/" name))
                       (executable-find name))))
         (when bin
           (my-filter-buffer bin (if (eq my-python-formatter 'black) "--quiet" "format")
                             "--stdin-filename" buffer-file-name "-")))))))

(defun my-python-setup ()
  (my-enable-language-tools "pyright-langserver" #'my-format-python))

(use-package python
  :hook (python-ts-mode . my-python-setup))

(provide 'init-python)
