;;; miro-review-magit.el --- Review sections, diffs and file gutters -*- lexical-binding: t; -*-

(require 'magit)
(require 'miro-review-stack)
(require 'miro-review-git)
(require 'diff-hl)

(declare-function miro-review-session "miro-review")
(declare-function miro-review-diff "miro-review")
(declare-function miro-review-stack-jump "miro-review")

(defvar-keymap magit-miro-stack-pr-section-map
  :doc "Keys on individual PRs in a stack."
  "RET" #'miro-review-magit-visit)

(defun miro-review-magit-visit ()
  "Switch to the stack PR at point."
  (interactive)
  (miro-review-stack-jump (magit-section-value-if 'miro-stack-pr)))

(defun miro-review-magit--stack (review)
  (pcase-let* (((map :stack :entries :number) review)
               (entry (miro-review-stack-find entries number))
               (position (plist-get entry :position)))
    (magit-insert-section (miro-stack stack)
      (magit-insert-heading
        (format "Stack #%d (%s)" stack
                (if position (format "%d/%d" position (length entries))
                  (format "PR #%d left the stack" number))))
      (pcase-dolist (`(,text . ,pr) (miro-review-stack-rows review))
        (magit-insert-section (miro-stack-pr pr)
          (insert (if (= number pr) (propertize text 'face 'magit-branch-current) text)
                  "\n")))
      (insert "\n"))))

(defvar-keymap magit-miro-review-section-map
  :doc "Keys on the review section in Magit status."
  "RET" #'miro-review-diff)

(defvar-local miro-review-magit--root nil
  "Review checkout tracked by this file or pinned diff buffer.")

(defconst miro-review-magit--warning
  (propertize " Review paused: checkout changed. " 'face 'warning))

(defun miro-review-magit--diff-warning (stale)
  "Keep Magit's range visible but flag a STALE checkout."
  (let ((shown (eq (car-safe header-line-format) miro-review-magit--warning)))
    (cond ((and stale (not shown))
           (setq header-line-format (list miro-review-magit--warning header-line-format)))
          ((and shown (not stale))
           (setq header-line-format (cadr header-line-format))))))

(defun miro-review-magit--sync (root active)
  "Sync buffers in ROOT to ACTIVE, restoring normal Git gutters if paused."
  (let ((base (plist-get (plist-get active :current) :merge-base)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (equal root miro-review-magit--root)
          (cond
           ((derived-mode-p 'magit-diff-mode)
            (miro-review-magit--diff-warning (not active)))
           ((and buffer-file-name diff-hl-mode (not (equal base diff-hl-reference-revision)))
            (setq-local diff-hl-reference-revision base)
            (when (file-exists-p buffer-file-name) (diff-hl-update)))))))))

(defun miro-review-magit-check-visible ()
  "Recheck each visible review once, even with no Magit status window."
  (let (seen)
    (dolist (buffer (buffer-list))
      (when-let* ((root (buffer-local-value 'miro-review-magit--root buffer))
                  (_ (not (member root seen)))
                  (_ (get-buffer-window buffer 'visible))
                  (_ (file-directory-p root)))
        (push root seen)
        (let* ((default-directory root)
               (review (miro-review-session)))
          (miro-review-magit--sync root (and review (miro-review-git-matches-p review) review)))))))

(defun miro-review-magit-insert ()
  "Show local review details only at the expected branch and commit."
  (when-let* ((review (miro-review-session)))
    (let ((active (miro-review-git-matches-p review)))
      (miro-review-magit--sync default-directory (and active review))
      (if active
          (miro-review-magit--summary review)
        (magit-insert-section (miro-paused)
          (magit-insert-heading
            (propertize (format "Review paused. Expected %s at %.10s"
                                (plist-get review :branch)
                                (plist-get (plist-get review :current) :head))
                        'face 'warning))
          (insert "\n"))))))

(defun miro-review-magit--summary (review)
  (pcase-let* (((map :number :current) review)
               ((map :title :author :target) current))
    (magit-insert-section (miro-review number)
      (magit-insert-heading
        (format "Review #%d  %s" number (string-replace "\n" " " title)))
      (insert (format "  @%s → %s    " author target)
              (propertize "Show PR diff (RET)" 'face 'link) "\n\n")))
  (when (plist-get review :stack)
    (miro-review-magit--stack review)))

(defun miro-review-magit-gutter ()
  "Use the saved merge base only in the matching review checkout."
  (when-let* ((review (miro-review-session)))
    (setq miro-review-magit--root (miro-worktree-root))
    (setq-local diff-hl-reference-revision
                (and (miro-review-git-matches-p review)
                     (plist-get (plist-get review :current) :merge-base)))))

(defun miro-review-magit-refresh (root)
  "Refresh tracked file and status buffers in review ROOT."
  (let* ((review (miro-review-session))
         (active (and review (miro-review-git-matches-p review) review)))
    (miro-review-magit--sync root active)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'magit-status-mode) (equal default-directory root))
          (magit-refresh-buffer))))))

(defun miro-review-magit-diff (review &optional since-refresh)
  "Show REVIEW in Magit, optionally comparing heads SINCE-REFRESH."
  (pcase-let* (((map :current :previous) review)
               ((map :merge-base :head) current)
               (from (if since-refresh
                         (or (plist-get previous :head)
                             (user-error "No previous review snapshot"))
                       merge-base)))
    (let ((buffer (magit-diff-range (concat from ".." head) '("--stat"))))
      (with-current-buffer buffer (setq miro-review-magit--root default-directory))
      buffer)))

(provide 'miro-review-magit)
