;;; miro-defaults.el --- Editing and file synchronization -*- lexical-binding: t; -*-

(setopt indent-tabs-mode nil
        scroll-conservatively 101
        scroll-margin 3
        tab-always-indent 'complete)

(setopt delete-selection-mode t
        electric-pair-mode t
        show-paren-mode t
        which-key-mode t
        repeat-mode t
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

(defvar dired-actual-switches)
(defun miro-defaults--setup-dired ()
  "Show size, date and name.  Use `(' to toggle full details."
  ;; Only add GNU ls options to default local listings.  Remote hosts
  ;; may use a different ls, and explicit switches should take precedence.
  (when (and (equal dired-actual-switches "-Alhp")
             (not (file-remote-p default-directory))
             (or (eq system-type 'gnu/linux) (equal insert-directory-program "gls")))
    (dired-sort-other "-Alhp --group-directories-first --time-style=long-iso" t))
  ;; The date occupies one column in long-iso and three in traditional ls.
  (setopt-local dired-hide-details-preserved-columns
                (if (string-match-p "--time-style=long-iso" dired-actual-switches)
                    '(5 6)
                  '(5 6 7 8)))
  (dired-hide-details-mode 1)
  (hl-line-mode 1))

(use-package dired
  :functions (dired-sort-other dired-hide-details-mode)
  :hook (dired-mode . miro-defaults--setup-dired)
  :custom
  (dired-auto-revert-buffer t)
  (dired-listing-switches "-Alhp"))

;; Track touched lines, including a paste or a deletion.  Markers follow
;; subsequent edits.  Consecutive keystrokes on the same line need one pair.
(defvar-local miro-defaults--changed-lines nil)

(defun miro-defaults--track-lines (beg end _old-length)
  "Remember the lines intersecting BEG through END until the next save."
  (unless (or revert-buffer-in-progress
              (and miro-defaults--changed-lines
                   (<= (caar miro-defaults--changed-lines) beg end
                       (cdar miro-defaults--changed-lines))))
    (save-excursion
      (goto-char beg)
      (let ((start (copy-marker (line-beginning-position))))
        (goto-char end)
        (push (cons start (copy-marker (line-end-position) t)) miro-defaults--changed-lines)))))

(defun miro-defaults--forget-lines ()
  (setq miro-defaults--changed-lines nil))

(defun miro-defaults--trim-lines ()
  "Leave whitespace on untouched lines alone."
  (save-restriction
    (widen)
    (dolist (range miro-defaults--changed-lines)
      (delete-trailing-whitespace (car range) (cdr range)))))

(define-minor-mode miro-trim-mode
  "Trim trailing whitespace on modified lines when saving."
  :lighter nil
  (if miro-trim-mode
      (progn
        (add-hook 'after-change-functions #'miro-defaults--track-lines nil t)
        (add-hook 'before-save-hook #'miro-defaults--trim-lines nil t)
        (add-hook 'after-save-hook #'miro-defaults--forget-lines nil t)
        (add-hook 'after-revert-hook #'miro-defaults--forget-lines nil t))
    (remove-hook 'after-change-functions #'miro-defaults--track-lines t)
    (remove-hook 'before-save-hook #'miro-defaults--trim-lines t)
    (remove-hook 'after-save-hook #'miro-defaults--forget-lines t)
    (remove-hook 'after-revert-hook #'miro-defaults--forget-lines t)
    (miro-defaults--forget-lines)))

(use-package editorconfig
  :custom
  (editorconfig-trim-whitespaces-mode #'miro-trim-mode)
  (editorconfig-mode t))

(defun miro-defaults--setup-programming ()
  (setopt-local truncate-lines t)
  (display-line-numbers-mode 1)
  (hl-line-mode 1)
  (miro-trim-mode 1))

(add-hook 'prog-mode-hook #'miro-defaults--setup-programming)

(provide 'miro-defaults)
