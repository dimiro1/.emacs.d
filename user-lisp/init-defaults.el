;;; init-defaults.el --- Editing and file synchronization -*- lexical-binding: t; -*-

(setopt indent-tabs-mode nil
        scroll-conservatively 101
        scroll-margin 3
        tab-always-indent 'complete)

(setopt delete-selection-mode t
        electric-pair-mode t
        show-paren-mode t
        which-key-mode t
        recentf-mode t
        savehist-mode t
        save-place-mode t)

;; File notifications catch agent writes.  Keep polling as a fallback for
;; missed events such as atomic file replacements.  Never force a revert.
(use-package autorevert
  :custom
  (auto-revert-use-notify t)
  (auto-revert-avoid-polling nil)
  (auto-revert-verbose nil)
  (global-auto-revert-non-file-buffers t)
  (global-auto-revert-mode t))

(use-package dired
  :defer t
  :custom (dired-auto-revert-buffer t))

;; Track touched lines, including a paste or a deletion.  Markers follow
;; subsequent edits.  Consecutive keystrokes on the same line need one pair.
(defvar-local my-changed-lines nil)

(defun my-track-lines (beg end _old-length)
  "Remember the lines intersecting BEG through END until the next save."
  (unless (or revert-buffer-in-progress
              (and my-changed-lines
                   (<= (caar my-changed-lines) beg end (cdar my-changed-lines))))
    (save-excursion
      (goto-char beg)
      (let ((start (copy-marker (line-beginning-position))))
        (goto-char end)
        (push (cons start (copy-marker (line-end-position) t)) my-changed-lines)))))

(defun my-forget-lines ()
  (setq my-changed-lines nil))

(defun my-trim-lines ()
  "Leave whitespace on untouched lines alone."
  (save-restriction
    (widen)
    (dolist (range my-changed-lines)
      (delete-trailing-whitespace (car range) (cdr range)))))

(define-minor-mode my-trim-mode
  "Trim trailing whitespace on modified lines when saving."
  :lighter nil
  (if my-trim-mode
      (progn
        (add-hook 'after-change-functions #'my-track-lines nil t)
        (add-hook 'before-save-hook #'my-trim-lines nil t)
        (add-hook 'after-save-hook #'my-forget-lines nil t)
        (add-hook 'after-revert-hook #'my-forget-lines nil t))
    (remove-hook 'after-change-functions #'my-track-lines t)
    (remove-hook 'before-save-hook #'my-trim-lines t)
    (remove-hook 'after-save-hook #'my-forget-lines t)
    (remove-hook 'after-revert-hook #'my-forget-lines t)
    (my-forget-lines)))

(use-package editorconfig
  :custom
  (editorconfig-trim-whitespaces-mode #'my-trim-mode)
  (editorconfig-mode t))

(defun my-programming-defaults ()
  (setopt-local truncate-lines t)
  (display-line-numbers-mode 1)
  (hl-line-mode 1)
  (my-trim-mode 1))

(add-hook 'prog-mode-hook #'my-programming-defaults)

(provide 'init-defaults)
