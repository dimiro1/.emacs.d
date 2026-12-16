;;; miro-system.el --- Local state and the shell environment -*- lexical-binding: t; -*-

(dolist (dir '("etc" "var/backups" "var/auto-save"))
  (make-directory (locate-user-emacs-file dir) t))

(setopt custom-file (locate-user-emacs-file "etc/custom.el")
        bookmark-default-file (locate-user-emacs-file "etc/bookmarks")
        recentf-save-file (locate-user-emacs-file "var/recentf")
        savehist-file (locate-user-emacs-file "var/history")
        save-place-file (locate-user-emacs-file "var/places")
        url-configuration-directory (locate-user-emacs-file "var/url/")
        transient-history-file (locate-user-emacs-file "var/transient/history.el")
        transient-levels-file (locate-user-emacs-file "etc/transient/levels.el")
        transient-values-file (locate-user-emacs-file "etc/transient/values.el")
        backup-directory-alist `(("." . ,(locate-user-emacs-file "var/backups/")))
        auto-save-file-name-transforms
        `((".*" ,(locate-user-emacs-file "var/auto-save/") t))
        auto-save-list-file-prefix (locate-user-emacs-file "var/auto-save/.saves-")
        vc-make-backup-files t
        version-control t
        kept-new-versions 6
        kept-old-versions 2
        delete-old-versions t)

;; A daemon has no graphical frame yet, but needs PATH before opening files.
(use-package exec-path-from-shell
  :no-require t
  :commands exec-path-from-shell-initialize
  :if (and (eq system-type 'darwin) (not noninteractive)
           (or (daemonp) (display-graphic-p)))
  :custom (exec-path-from-shell-variables '("PATH" "MANPATH" "SDKROOT"))
  :init (exec-path-from-shell-initialize))

(provide 'miro-system)
