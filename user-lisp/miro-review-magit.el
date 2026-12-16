;;; miro-review-magit.el --- Review sections, diffs and file gutters -*- lexical-binding: t; -*-

(require 'magit)
(require 'diff-hl)

(declare-function miro-review-session "miro-review")
(declare-function miro-review-diff "miro-review")

(defvar-keymap magit-miro-review-section-map
  :doc "Keys on the review section in Magit status."
  "RET" #'miro-review-diff)

(defun miro-review-magit-insert ()
  "Insert a local review summary after the Magit status headers."
  (when-let* ((review (miro-review-session)))
    (pcase-let* (((map :number :current) review)
                 ((map :title :author :target) current))
      (magit-insert-section (miro-review number)
        (magit-insert-heading
          (format "Review #%d  %s" number (string-replace "\n" " " title)))
        (insert (format "  @%s → %s    " author target)
                (propertize "Show PR diff (RET)" 'face 'link) "\n\n")))))

(defun miro-review-magit-gutter ()
  "Compare this file with the merge base of its saved review."
  (when-let* ((review (miro-review-session)))
    (setq-local diff-hl-reference-revision
                (plist-get (plist-get review :current) :merge-base))))

(defun miro-review-magit-refresh (root)
  "Update existing file and status buffers in review ROOT."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond
       ((and buffer-file-name diff-hl-mode (not (file-remote-p buffer-file-name))
             (file-in-directory-p buffer-file-name root))
        (miro-review-magit-gutter)
        (diff-hl-update))
       ((and (derived-mode-p 'magit-status-mode) (equal default-directory root))
        (magit-refresh-buffer))))))

(defun miro-review-magit-diff (review &optional since-refresh)
  "Show REVIEW in Magit, optionally comparing heads SINCE-REFRESH."
  (pcase-let* (((map :current :previous) review)
               ((map :merge-base :head) current)
               (from (if since-refresh
                         (or (plist-get previous :head)
                             (user-error "No previous review snapshot"))
                       merge-base)))
    (magit-diff-range (concat from ".." head) '("--stat"))))

(provide 'miro-review-magit)
