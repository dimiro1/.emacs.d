;;; miro-git.el --- Git indicators and live status for external edits -*- lexical-binding: t; -*-

(use-package diff-hl
  :functions diff-hl-magit-post-refresh
  :custom
  (diff-hl-draw-borders nil)
  (global-diff-hl-mode t))

(defvar magit-this-process)
(defvar magit-inhibit-refresh)
(defvar-local miro-git--last-head nil)

(defun miro-git--refresh-visible-status ()
  "Refresh each visible local status once, without saving repository buffers."
  (when (and (>= (float-time (or (current-idle-time) 0)) 3)
             (not (or (active-minibuffer-window) (bound-and-true-p transient--prefix)
                      magit-inhibit-refresh (process-live-p magit-this-process))))
    (let ((magit-inhibit-refresh t)) ; Avoid nested refreshes during process I/O.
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
  :functions (magit-rev-parse-safe magit-refresh-buffer)
  :bind ("C-x g" . magit-status)
  :custom
  ;; Highlight each hunk on first visit to keep large diffs quick to open.
  (magit-diff-fontify-hunk t)
  (magit-diff-refine-hunk t)
  (magit-diff-specify-hunk-foreground nil)
  (magit-diff-use-indicator-faces t)
  :config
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
