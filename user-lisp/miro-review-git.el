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

(defun miro-review-git-matches-p (review)
  "Check branch and HEAD for display, without scanning other worktrees."
  (and (equal (plist-get review :branch) (magit-get-current-branch))
       (equal (plist-get (plist-get review :current) :head)
              (magit-rev-parse-safe "--verify" "HEAD"))))

(defun miro-review-git-check (review &optional allow-commits)
  "Verify the current linked checkout and return its worktree entry.
ALLOW-COMMITS permits a moved branch tip during forced cleanup only."
  (pcase-let* (((map :branch :current) review)
               (head (plist-get current :head))
               (pin (miro-review-git--pin-name review head))
               (root (miro-worktree-root))
               (worktrees (magit-list-worktrees))
               (linked (cdr worktrees))
               (entry (seq-find (lambda (item) (equal (car item) root)) linked)))
    (unless (and entry (equal branch (nth 2 entry))
                 (= 1 (cl-count branch worktrees :key #'caddr :test #'equal))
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

(defun miro-review-git--inactive-tip (pr)
  "Return the local tip of an owned, inactive PR branch."
  (pcase-let* (((map :branch :current) pr)
               (pin (miro-review-git--pin-name pr (plist-get current :head)))
               (ref (concat "refs/heads/" branch))
               (tip (magit-rev-parse-safe "--verify" ref)))
    (unless (and tip (not (magit-git-success "symbolic-ref" "-q" ref))
                 (equal (plist-get current :head) (magit-rev-parse-safe "--verify" pin)))
      (user-error "Missing or unverified review branch %s" branch))
    (when (member branch (mapcar #'caddr (magit-list-worktrees)))
      (user-error "Review branch %s is checked out elsewhere" branch))
    tip))

(defun miro-review-git-switch (review cached)
  "Switch to REVIEW in place.  Never reset a CACHED branch."
  (pcase-let* (((map :branch :current) review)
               (head (plist-get current :head)))
    (if cached
        (progn
          (unless (equal (miro-review-git--inactive-tip review) head)
            (user-error "Local branch %s has moved since the review was saved" branch))
          (miro-worktree--git "switch" "--no-guess" "--no-overwrite-ignore"
                              "--no-recurse-submodules" "--" branch))
      (miro-worktree--git "switch" "--no-track" "--no-overwrite-ignore"
                          "--no-recurse-submodules" "-c" branch head))))

(defun miro-review-git--branches (review entry)
  "Collect verified branch names and tips for REVIEW at ENTRY."
  (cons (cons (nth 2 entry) (nth 1 entry))
        (cl-loop for pr across (or (plist-get review :others) [])
                 collect (cons (plist-get pr :branch) (miro-review-git--inactive-tip pr)))))

(defun miro-review-git--confirm-tip (pr tip force)
  "Require explicit consent to discard an unexpected TIP of PR."
  (let ((expected (plist-get (plist-get pr :current) :head))
        (branch (plist-get pr :branch)))
    (unless (or (equal tip expected)
                (and force
                     (yes-or-no-p (format "%s moved from %.10s to %.10s. Discard local commits? "
                                          branch expected tip))))
      (user-error "Review kept, branch %s has moved" branch))))

(defun miro-review-git-finish (review force verify)
  "Remove REVIEW, rechecking ownership with VERIFY after confirmation."
  (let* ((entry (miro-review-git-check review force))
         (prs (cons review (append (plist-get review :others) nil)))
         (branches (miro-review-git--branches review entry)))
    (dolist (pr prs)
      (miro-review-git--confirm-tip pr (cdr (assoc (plist-get pr :branch) branches)) force))
    (cl-flet ((recheck ()
                (funcall verify)
                (let ((now (miro-review-git-check review force)))
                  (unless (equal branches (miro-review-git--branches review now))
                    (user-error "Review branch changed during confirmation")))))
      (let ((default-directory (miro-worktree-remove-entry entry force branches #'recheck)))
        (dolist (pr prs) (miro-review-git-unpin pr nil))
        (miro-worktree-visit default-directory)))))

(provide 'miro-review-git)
