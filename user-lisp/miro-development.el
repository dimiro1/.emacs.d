;;; miro-development.el --- Project-aware language services -*- lexical-binding: t; -*-

(use-package treesit
  :defer t
  :custom (treesit-font-lock-level 4))

(use-package project
  :defer t
  :custom
  (project-list-file (locate-user-emacs-file "var/projects"))
  (project-switch-commands
   '((project-find-file "Find file")
     (consult-project-buffer "Buffer")
     (consult-ripgrep "Ripgrep")
     (project-find-dir "Find directory")
     (project-vc-dir "VC-Dir")
     (project-eshell "Eshell")
     (project-any-command "Other")))
  (project-mode-line 'non-remote))

(defun miro-development--eglot-workspace-configuration (_server)
  "Eglot calls this in a temporary buffer at the project root."
  (cond
   ((derived-mode-p 'go-ts-mode 'go-mode) '(:gopls (:gofumpt t)))
   ((and (derived-mode-p 'python-mode 'python-ts-mode)
         (not (file-remote-p default-directory)))
    (let ((python (expand-file-name ".venv/bin/python")))
      (when (and (file-regular-p python) (file-executable-p python))
        `(:python (:pythonPath ,python)))))))

(use-package eglot
  :commands eglot-ensure
  :custom
  (eglot-sync-connect nil)
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0))
  :config
  ;; Project settings in .dir-locals.el take precedence over this default.
  (setq-default eglot-workspace-configuration #'miro-development--eglot-workspace-configuration)
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) . ("pyright-langserver" "--stdio"))))

(defun miro-enable-language-tools (server formatter)
  "Use FORMATTER on save and start SERVER in local projects."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (add-hook 'before-save-hook formatter 10 t)
    (when (and (executable-find server) (project-current))
      (eglot-ensure))))

(defun miro-project-executable (relative)
  "Find RELATIVE between the current directory and the project root."
  (when-let* ((project (project-current))
              (dir (locate-dominating-file default-directory relative))
              (_ (file-in-directory-p dir (project-root project)))
              (file (expand-file-name relative dir)))
    (and (file-regular-p file) (file-executable-p file) file)))

(defun miro-filter-buffer (program &rest args)
  "Replace the buffer with PROGRAM's stdout only after successful exit."
  (let ((output (generate-new-buffer " *formatter*"))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (let ((status (apply #'call-process-region (point-min) (point-max)
                             program nil (list output nil) nil args)))
          (unless (and (equal status 0)
                       (or (zerop (buffer-size)) (> (buffer-size output) 0)))
            (error "%s failed (exit %s)" (file-name-nondirectory program) status))
          (replace-region-contents (point-min) (point-max) output))
      (kill-buffer output))))

(defun miro-format-safely (formatter)
  "Run FORMATTER on the full buffer, rolling back partial results on error."
  (when (and (buffer-modified-p) (not buffer-read-only))
    (save-excursion
      (save-restriction
        (widen)
        (condition-case err
            (atomic-change-group (funcall formatter))
          (error (message "Saving without formatting: %s" (error-message-string err))))))))

(provide 'miro-development)
