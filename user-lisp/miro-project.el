;;; miro-project.el --- Project settings and executable lookup -*- lexical-binding: t; -*-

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

(defun miro-project-executable (relative)
  "Find RELATIVE between the current directory and the project root."
  (when-let* ((project (project-current))
              (dir (locate-dominating-file default-directory relative))
              (_ (file-in-directory-p dir (project-root project)))
              (file (expand-file-name relative dir)))
    (and (file-regular-p file) (file-executable-p file) file)))

(provide 'miro-project)
