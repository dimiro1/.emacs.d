;;; miro-review-git.el --- Local checkouts and pinned review revisions -*- lexical-binding: t; -*-

(require 'miro-worktree)

(defun miro-review-git-fetch-command (remote snapshot)
  "Fetch the exact PR commits from REMOTE without changing FETCH_HEAD."
  (list "git" "fetch" "--no-tags" "--no-write-fetch-head" "--no-recurse-submodules"
        "--" remote (plist-get snapshot :head) (plist-get snapshot :base)))

(defun miro-review-git-merge-base (snapshot)
  "Find the common ancestor of the two fetched commits in SNAPSHOT."
  (pcase-let (((map :base :head) snapshot))
    (or (magit-merge-base base head)
        (user-error "Cannot find the PR merge base, check for shallow history"))))

(defun miro-review-git--pin-name (review sha)
  ;; A GC in the primary checkout can miss refs under refs/worktree/.
  (concat "refs/miro-review/" (plist-get review :branch) "/" sha))

(defun miro-review-git--commits (review)
  (delete-dups
   (cl-loop for key in '(:current :previous)
            for snapshot = (plist-get review key)
            when snapshot append (list (plist-get snapshot :head) (plist-get snapshot :base)))))

(defun miro-review-git-pin (review)
  "Keep both snapshots reachable even if the PR is force-pushed."
  (dolist (sha (miro-review-git--commits review))
    (unless (magit-git-success "update-ref" "--no-deref"
                               (miro-review-git--pin-name review sha) sha)
      (user-error "Cannot pin review commit %s" sha))))

(defun miro-review-git-unpin (old new)
  "Release revisions no longer needed after saving NEW over OLD."
  (dolist (sha (seq-difference (miro-review-git--commits old)
                               (miro-review-git--commits new)))
    (unless (magit-git-success "update-ref" "--no-deref" "-d"
                               (miro-review-git--pin-name old sha) sha)
      (display-warning 'miro-review (format "Could not release review commit %s" sha)))))

(defun miro-review-git-check (review &optional allow-commits)
  "Verify the current linked checkout and return its worktree entry.
ALLOW-COMMITS permits a moved branch tip during forced cleanup only."
  (pcase-let* (((map :branch :current) review)
               (head (plist-get current :head))
               (pin (miro-review-git--pin-name review head))
               (root (miro-worktree-root))
               (linked (cdr (magit-list-worktrees)))
               (entry (seq-find (lambda (item) (equal (car item) root)) linked)))
    (unless (and entry (equal branch (nth 2 entry))
                 (equal head (magit-rev-parse-safe "--verify" pin)))
      (user-error "Review checkout, branch or saved revision no longer matches"))
    (unless (or allow-commits (equal head (nth 1 entry)))
      (user-error "Local branch %s has moved since the review was saved" branch))
    entry))

(defun miro-review-git-checkout (review)
  "Move the current clean review branch to the verified PR head."
  (pcase-let (((map :branch :current) review))
    (unless (magit-git-success "checkout" "--no-overwrite-ignore" "--no-recurse-submodules"
                               "-B" branch (plist-get current :head) "--")
      (user-error "Checkout failed in %s, inspect Git status before retrying"
                  default-directory))))

(defun miro-review-git-finish (review force)
  "Remove REVIEW, allowing confirmed local changes with FORCE."
  (let* ((entry (miro-review-git-check review force))
         (head (nth 1 entry))
         (expected (plist-get (plist-get review :current) :head)))
    (unless (or (equal head expected)
                (yes-or-no-p (format "Branch moved from %.10s to %.10s. Discard local commits? "
                                    expected head)))
      (user-error "Review kept"))
    (let ((default-directory (miro-worktree-remove-entry entry force t)))
      (miro-review-git-unpin review nil)
      (miro-worktree-visit default-directory))))

(provide 'miro-review-git)
