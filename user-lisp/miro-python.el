;;; miro-python.el --- Pyright and optional formatting -*- lexical-binding: t; -*-

(require 'miro-language-tools)
(require 'miro-project)

(defcustom miro-python-formatter nil
  "Optional formatter for projects that request it in .dir-locals.el."
  :type '(choice (const nil) (const black) (const ruff))
  :safe (lambda (value) (memq value '(nil black ruff)))
  :group 'python)

(defun miro-python--format ()
  "Run only the explicitly selected formatter, without sorting imports."
  (when miro-python-formatter
    (miro-format-safely
     (lambda ()
       (let* ((name (symbol-name miro-python-formatter))
              (bin (or (miro-project-executable (concat ".venv/bin/" name))
                       (executable-find name))))
         (when bin
           (miro-filter-buffer bin
                               (if (eq miro-python-formatter 'black) "--quiet" "format")
                               "--stdin-filename" buffer-file-name "-")))))))

(defun miro-python--setup ()
  (miro-enable-language-tools "pyright-langserver" #'miro-python--format))

(use-package python
  :hook (python-ts-mode . miro-python--setup))

(provide 'miro-python)
