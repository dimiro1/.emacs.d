;;; miro-git.el --- Git indicators and live status for external edits -*- lexical-binding: t; -*-

(use-package diff-hl
  :functions diff-hl-magit-post-refresh
  :custom
  (diff-hl-draw-borders nil)
  (global-diff-hl-mode t))

(use-package ediff
  :defer t
  :custom
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  (ediff-split-window-function #'split-window-horizontally))

(use-package miro-review
  :bind ("C-c r" . miro-review)
  :commands (miro-review-session miro-review-pr miro-review-resume
             miro-review-stack miro-review-stack-next
             miro-review-stack-previous miro-review-stack-jump
             miro-review-diff miro-review-diff-since-refresh
             miro-review-refresh miro-review-open miro-review-finish))

(use-package miro-review-magit
  :commands (miro-review-magit-insert miro-review-magit-gutter
             miro-review-magit-check-visible))

(defun miro-git--review-gutter ()
  "Only load review support for files in linked checkouts."
  (when-let* ((file buffer-file-name)
              (_ (not (file-remote-p file)))
              (root (locate-dominating-file file ".git"))
              (_ (file-regular-p (expand-file-name ".git" root))))
    (miro-review-magit-gutter)))

(add-hook 'diff-hl-mode-on-hook #'miro-git--review-gutter)

(defvar magit-this-process)
(defvar magit-inhibit-refresh)
(defvar-local miro-git--last-head nil)

(defun miro-git--refresh-visible-status ()
  "Refresh each visible local status once, without saving repository buffers."
  (when (and (>= (float-time (or (current-idle-time) 0)) 3)
             (not (or (active-minibuffer-window) (bound-and-true-p transient--prefix)
                      magit-inhibit-refresh (process-live-p magit-this-process))))
    (let ((magit-inhibit-refresh t)) ; Avoid nested refreshes during process I/O.
      (when (featurep 'miro-review-magit)
        (miro-review-magit-check-visible))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when-let* ((_ (derived-mode-p 'magit-status-mode))
                      (window (get-buffer-window buffer 'visible))
                      (_ (not (or mark-active (file-remote-p default-directory))))
                      (_ (file-directory-p default-directory)))
            (with-selected-window window
              ;; A full magit-refresh can prompt to save other buffers.
              (magit-refresh-buffer)
              (let ((head (magit-rev-parse-safe "HEAD")))
                (unless (equal head miro-git--last-head)
                  (setq miro-git--last-head head)
                  (diff-hl-magit-post-refresh))))))))))

(use-package magit
  :functions (magit-rev-parse-safe magit-refresh-buffer
              magit-add-section-hook magit-insert-status-headers)
  :bind ("C-x g" . magit-status)
  :custom
  ;; Highlight each hunk on first visit to keep large diffs quick to open.
  (magit-diff-fontify-hunk t)
  (magit-diff-refine-hunk t)
  (magit-diff-specify-hunk-foreground nil)
  (magit-diff-use-indicator-faces t)
  :config
  (magit-add-section-hook 'magit-status-sections-hook #'miro-review-magit-insert
                          #'magit-insert-status-headers t)
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh)
  ;; Repeating idle timers fire once per idle period.  A regular timer
  ;; keeps updating the view even while we read without pressing keys.
  (defvar miro-git--refresh-timer
    (unless noninteractive
      (run-at-time 3 3 #'miro-git--refresh-visible-status))))

(use-package miro-worktree
  :bind (("C-c w w" . miro-worktree-switch)
         ("C-c w c" . miro-worktree-create)
         ("C-c w b" . miro-worktree-checkout)
         ("C-c w d" . miro-worktree-remove)))

(provide 'miro-git)
