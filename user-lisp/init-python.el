;;; init-python.el --- Python project formatting and import sorting -*- lexical-binding: t; -*-

(require 'init-development)

(defcustom my-python-formatter 'auto
  "Formatter to use on save.  Set this per project in .dir-locals.el."
  :type '(choice (const auto) (const black) (const ruff) (const nil))
  :safe (lambda (value) (memq value '(auto black ruff nil)))
  :group 'python)

(defcustom my-python-import-sorter 'auto
  "Import sorter to run before formatting, independently of the formatter."
  :type '(choice (const auto) (const isort) (const ruff) (const nil))
  :safe (lambda (value) (memq value '(auto isort ruff nil)))
  :group 'python)

(defun my-python-detect-tools (dirs)
  "Return the formatter and import sorter declared in DIRS.
Use Python's standard TOML parser in isolated mode.  Never evaluate a
project's Python files or guess from dependencies installed on PATH."
  (when-let* ((python (and dirs (executable-find "python3"))))
    (with-temp-buffer
      (when (equal 0 (apply #'call-process python nil '(t nil) nil "-I" "-S"
                            (expand-file-name "scripts/python-tools.py" user-emacs-directory) dirs))
        (mapcar (lambda (name) (unless (equal name "none") (intern-soft name)))
                (split-string (buffer-string)))))))

(defun my-python-executable (dirs tool)
  "Prefer a project virtual environment for the selected TOOL."
  (when tool
    (let ((name (symbol-name tool)))
      (or (my-project-executable dirs (concat ".venv/bin/" name))
          (executable-find name)))))

(defun my-python-apply-tools ()
  "Resolve settings at save time so directory locals and external edits apply."
  (let* ((dirs (my-project-directories))
         (auto (when (memq 'auto (list my-python-formatter my-python-import-sorter))
                 (my-python-detect-tools dirs)))
         (formatter (if (eq my-python-formatter 'auto) (car auto) my-python-formatter))
         (sorter (if (eq my-python-import-sorter 'auto) (cadr auto) my-python-import-sorter)))
    (when-let* ((bin (my-python-executable dirs sorter)))
      (pcase sorter
        ('isort
         (if (file-exists-p buffer-file-name)
             (my-filter-buffer bin "--filename" buffer-file-name "-")
           (my-filter-buffer bin "-")))
        ('ruff (my-filter-buffer bin "check" "--select" "I001" "--fix-only"
                                 "--stdin-filename" buffer-file-name "-"))))
    (when-let* ((bin (my-python-executable dirs formatter)))
      (pcase formatter
        ('black (my-filter-buffer bin "--quiet" "--stdin-filename" buffer-file-name "-"))
        ('ruff (my-filter-buffer bin "format" "--stdin-filename" buffer-file-name "-"))))))

(defun my-format-python ()
  (my-format-safely #'my-python-apply-tools))

(defun my-python-setup ()
  (my-enable-language-tools "pyright-langserver" #'my-format-python))

(use-package python
  :hook (python-ts-mode . my-python-setup))

(provide 'init-python)
