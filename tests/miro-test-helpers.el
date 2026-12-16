;;; miro-test-helpers.el --- Disposable local Git repositories -*- lexical-binding: t; -*-

(require 'miro-worktree)

(defmacro miro-test-with-repository (&rest body)
  "Run BODY in a disposable repository with no access to network remotes."
  (declare (indent 0))
  `(let* ((parent (file-name-as-directory (file-truename (make-temp-file "miro test " t))))
          (default-directory (expand-file-name "api/" parent))
          (process-environment (append '("GIT_CONFIG_NOSYSTEM=1" "GIT_CONFIG_GLOBAL=/dev/null"
                                         "GIT_ALLOW_PROTOCOL=file")
                                       process-environment))
          (project-list-file (expand-file-name "projects" parent))
          (project--list nil))
     (unwind-protect
         (progn
           (make-directory default-directory)
           (miro-worktree--git "init" "-q" "-b" "main")
           (miro-worktree--git "config" "user.name" "Test")
           (miro-worktree--git "config" "user.email" "test@example.org")
           (write-region "first\nsecond\n" nil "file.txt" nil 'silent)
           (miro-worktree--git "add" "file.txt")
           (miro-worktree--git "commit" "-qm" "Initial")
           ,@body)
       (delete-directory parent t))))

(provide 'miro-test-helpers)
