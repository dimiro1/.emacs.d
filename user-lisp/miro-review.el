;;; miro-review.el --- Review GitHub pull requests in local projects -*- lexical-binding: t; -*-

(require 'miro-review-github)
(require 'miro-review-git)
(require 'miro-review-magit)
(require 'transient)

;;;; Session metadata

(defun miro-review--file ()
  (expand-file-name "miro-review.json"
                    (or (magit-gitdir) (user-error "Missing Git directory"))))

(defun miro-review--head (review)
  (plist-get (plist-get review :current) :head))

(defun miro-review--snapshot-p (snapshot)
  (pcase-let (((map :head :base :merge-base :target :title :author) snapshot))
    (and (seq-every-p #'miro-review-github-sha-p (list head base merge-base))
         (seq-every-p #'stringp (list target title author)))))

(defun miro-review--valid-p (review)
  (pcase-let (((map :kind :repo :remote :number :branch :url :current :previous) review))
    (and (equal kind "pr") (integerp number) (> number 0)
         (stringp repo) (stringp remote)
         (equal branch (format "review-pr-%d" number))
         (equal url (format "https://%s/pull/%d" repo number))
         (miro-review--snapshot-p current)
         (or (null previous) (miro-review--snapshot-p previous)))))

(defun miro-review-session ()
  "Read the current worktree's saved review without contacting GitHub."
  (when-let* ((root (and (not (file-remote-p default-directory))
                         (locate-dominating-file default-directory ".git")))
              (_ (file-regular-p (expand-file-name ".git" root)))
              (file (ignore-errors (miro-review--file)))
              (_ (file-exists-p file)))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents file)
          (let ((review (json-parse-buffer :object-type 'plist)))
            (if (miro-review--valid-p review) review
              (user-error "Invalid session data"))))
      (error (message "Cannot read %s: %s" file (error-message-string err)) nil))))

(defun miro-review--current ()
  (or (miro-review-session) (user-error "No saved review in this worktree")))

(defun miro-review--sessions ()
  "Return (ROOT . REVIEW) pairs for registered review worktrees."
  (cl-loop for (root) in (cdr (magit-list-worktrees))
           for review = (let ((default-directory root))
                          (when (file-directory-p root) (miro-review-session)))
           when review collect (cons root review)))

(defun miro-review--store (review old)
  "Prepare REVIEW before moving OLD, then publish the metadata atomically."
  (let* ((file (miro-review--file))
         (temp (make-temp-file (concat file ".")))
         (coding-system-for-write 'utf-8-unix))
    (condition-case err
        (progn
          (write-region (json-serialize review) nil temp nil 'silent)
          (miro-review-git-pin review)
          (when (and old (not (equal (miro-review--head old) (miro-review--head review))))
            ;; Pinning commits can take long enough for an external editor to save.
            (miro-review--check-refresh old)
            (miro-review-git-checkout review))
          (miro-review-git-check review)
          (rename-file temp file t))
      (error (user-error "%s. Inspect %s and pending metadata in %s"
                         (error-message-string err) default-directory temp)))
    (miro-review-git-unpin old review)))

;;;; Asynchronous network requests

(defvar miro-review--pending nil "Review operations in flight, keyed by repository and PR.")

(defun miro-review--idle-key (review)
  (let ((key (cons (magit-gitdir nil t) (plist-get review :branch))))
    (when (member key miro-review--pending)
      (user-error "Review operation already in progress"))
    key))

(defun miro-review--complete (process root output done)
  "Handle a network result independently of the user's current buffer."
  (condition-case err
      (with-temp-buffer
        (setq default-directory root)
        (unless (zerop (process-exit-status process))
          (user-error "%s failed: %s" (car (process-command process)) (string-trim output)))
        (funcall done output))
    (error (message "PR review: %s" (error-message-string err)))))

(defun miro-review--run (review command done)
  "Run COMMAND for REVIEW and pass its output to DONE in the original directory."
  (let ((key (miro-review--idle-key review))
        (root default-directory)
        (process-environment (append '("GH_PROMPT_DISABLED=1" "GIT_TERMINAL_PROMPT=0")
                                     process-environment))
        chunks)
    (make-process
     :name "PR review" :command command :connection-type 'pipe
     :coding 'utf-8-unix :noquery t
     :filter (lambda (_ text) (push text chunks))
     :sentinel
     (lambda (process _event)
       (when (memq (process-status process) '(exit signal))
         (setq miro-review--pending (delete key miro-review--pending))
         (miro-review--complete process root (string-join (nreverse chunks)) done))))
    (push key miro-review--pending)))

(defun miro-review--check-remote (review)
  (pcase-let (((map :repo :remote) review))
    (unless (equal repo (miro-review-github-remote remote))
      (user-error "Remote %s no longer matches %s" remote repo))))

(defun miro-review--request (review)
  "Resolve REVIEW on GitHub, then fetch the two commits by ID."
  (unless (executable-find "gh") (user-error "Install GitHub CLI (gh) to fetch PRs"))
  (miro-review--check-remote review)
  (message "Looking up PR #%d..." (plist-get review :number))
  (miro-review--run review (miro-review-github-command review)
                    (lambda (response)
                      (miro-review--fetch review
                                          (miro-review-github-snapshot review response)))))

(defun miro-review--fetch (review snapshot)
  (miro-review--check-remote review)
  (message "Fetching PR #%d..." (plist-get review :number))
  (miro-review--run
   review (miro-review-git-fetch-command (plist-get review :remote) snapshot)
   (lambda (_)
     (miro-review--check-remote review)
     (miro-review--apply review (plist-put snapshot :merge-base
                                          (miro-review-git-merge-base snapshot))))))

;;;; Applying a verified snapshot

(defun miro-review--show (review)
  (project-remember-project (project-current nil default-directory))
  (miro-review-magit-refresh default-directory)
  (miro-review-magit-diff review))

(defun miro-review--check-refresh (review)
  (unless (equal review (miro-review--current))
    (user-error "Review changed during refresh"))
  (miro-review-git-check review)
  (miro-worktree-check-clean default-directory))

(defun miro-review--with-snapshot (review snapshot)
  "Keep the last distinct revisions even when only the PR title changed."
  (let* ((old (plist-get review :current))
         (changed (seq-some (lambda (key)
                              (not (equal (plist-get old key) (plist-get snapshot key))))
                            '(:head :base :target)))
         (next (plist-put (copy-sequence review) :current snapshot)))
    (if changed (plist-put next :previous old) next)))

(defun miro-review--update (review snapshot)
  "Refresh REVIEW from the fetched SNAPSHOT."
  (miro-review--check-refresh review)
  (let ((next (miro-review--with-snapshot review snapshot)))
    (unless (equal next review) (miro-review--store next review))
    (miro-review--show next)
    (unless (magit-rev-ancestor-p (miro-review--head review) (miro-review--head next))
      (message "PR history was rewritten. Showing the full diff"))))

(defun miro-review--apply (review snapshot)
  (if (plist-get review :current)
      (miro-review--update review snapshot)
    (let* ((branch (plist-get review :branch))
           (default-directory (miro-worktree-add branch :base (plist-get snapshot :head)))
           (session (plist-put review :current snapshot)))
      (miro-review--store session nil)
      (miro-review--show session))))

(defun miro-review--visit (root)
  (with-temp-buffer
    (setq default-directory root)
    (let ((review (miro-review--current)))
      (miro-review-git-check review)
      (miro-review--show review))))

;;;; Commands

(defun miro-review-pr (input)
  "Start or resume a review by PR number or GitHub URL."
  (interactive (list (read-string "Pull request number or URL: ")))
  (let* ((default-directory (miro-worktree-root))
         (review (miro-review-github-resolve input))
         (existing (seq-find (lambda (entry)
                               (equal (plist-get (cdr entry) :url) (plist-get review :url)))
                             (miro-review--sessions))))
    (if existing (miro-review--visit (car existing))
      (miro-review--request review))))

(defun miro-review-resume ()
  "Pick a saved review in this repository, including offline."
  (interactive)
  (let* ((default-directory (miro-worktree-root))
         (choices (cl-loop for (root . review) in (miro-review--sessions)
                           for snapshot = (plist-get review :current)
                           collect (cons (format "#%d  %s  @%s  %s"
                                                 (plist-get review :number)
                                                 (plist-get snapshot :title)
                                                 (plist-get snapshot :author)
                                                 (plist-get review :repo))
                                         root))))
    (unless choices (user-error "No reviews in this repository"))
    (miro-review--visit (cdr (assoc (completing-read "Resume review: " choices nil t)
                                    choices)))))

(defun miro-review-diff ()
  "Show all changes introduced by the saved PR."
  (interactive)
  (miro-review-magit-diff (miro-review--current)))

(defun miro-review-diff-since-refresh ()
  "Compare the previous and current PR heads."
  (interactive)
  (miro-review-magit-diff (miro-review--current) t))

(defun miro-review-refresh ()
  "Refresh the current PR after checking for local edits."
  (interactive)
  (let ((default-directory (miro-worktree-root))
        (review (miro-review--current)))
    (miro-review--check-refresh review)
    (miro-review--request review)))

(defun miro-review-open ()
  "Open the saved PR in the browser."
  (interactive)
  (browse-url (plist-get (miro-review--current) :url)))

(defun miro-review-finish (&optional force)
  "Remove this review.  With FORCE, allow explicitly confirmed local changes."
  (interactive "P")
  (let ((review (miro-review--current)))
    (miro-review--idle-key review)
    (miro-review--check-remote review)
    (miro-review-git-finish review force)))

(transient-define-prefix miro-review ()
  "Review a GitHub pull request."
  [["Review"
    ("p" "Pull request" miro-review-pr)
    ("r" "Resume" miro-review-resume)]
   ["Changes" :if miro-review-session
    ("d" "Full diff" miro-review-diff)
    ("i" "Since refresh" miro-review-diff-since-refresh
     :if (lambda () (plist-get (miro-review-session) :previous)))
    ("f" "Refresh" miro-review-refresh)]
   ["Session" :if miro-review-session
    ("o" "Open on GitHub" miro-review-open)
    ("x" "Finish" miro-review-finish)]])

(provide 'miro-review)
