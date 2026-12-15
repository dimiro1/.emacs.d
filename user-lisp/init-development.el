;;; init-development.el --- Project-aware language services -*- lexical-binding: t; -*-

(use-package project
  :defer t
  :custom (project-list-file (locate-user-emacs-file "var/projects")))

(use-package eglot
  :commands eglot-ensure
  :custom
  (eglot-sync-connect nil)
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0)))

(defun my-enable-language-tools (server formatter)
  "Use FORMATTER on save and start SERVER in local projects."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (add-hook 'before-save-hook formatter 10 t)
    (when (and (executable-find server) (project-current))
      (eglot-ensure))))

(defun my-project-directories ()
  "List directories from the current file up to the local project root."
  (when-let* ((_ (not (file-remote-p default-directory)))
              (project (project-current)))
    (let ((root (project-root project))
          (dir (file-name-as-directory (expand-file-name default-directory)))
          dirs)
      (while (and dir (file-in-directory-p dir root))
        (push dir dirs)
        (setq dir (unless (file-equal-p dir root) (file-name-parent-directory dir))))
      (nreverse dirs))))

(defun my-project-executable (dirs relative)
  "Find the nearest executable named RELATIVE in DIRS."
  (seq-some (lambda (dir)
              (let ((path (expand-file-name relative dir)))
                (and (file-regular-p path) (file-executable-p path) path)))
            dirs))

(defun my-filter-buffer (program &rest args)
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

(defun my-format-safely (formatter)
  "Run FORMATTER on the full buffer, rolling back partial results on error."
  (when (and (buffer-modified-p) (not buffer-read-only))
    (save-excursion
      (save-restriction
        (widen)
        (condition-case err
            (atomic-change-group (funcall formatter))
          (error (message "Saving without formatting: %s" (error-message-string err))))))))

(provide 'init-development)
