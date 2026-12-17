;;; miro-review.el --- Review GitHub pull requests in local projects -*- lexical-binding: t; -*-

(require 'miro-review-stack)
(require 'miro-review-git)
(require 'miro-review-magit)
(require 'miro-review-hooks)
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

(defun miro-review--valid-pr-p (pr stack)
  (pcase-let (((map :number :branch :current :previous) pr))
    (and (natnump number) (> number 0)
         (equal branch (if stack (miro-review-stack-branch stack number)
                         (format "review-pr-%d" number)))
         (miro-review--snapshot-p current)
         (or (null previous) (miro-review--snapshot-p previous)))))

(defun miro-review--valid-stack-p (review)
  (pcase-let* (((map :stack :entries :others) review)
               (seen (list (plist-get review :number))))
    (and (natnump stack) (> stack 0) (vectorp entries) (vectorp others)
         (cl-loop for entry across entries for index from 1
                  always (pcase-let (((map :number :position :title :state :head :base) entry))
                           (and (natnump number) (> number 0) (equal position index)
                                (stringp title) (member state '("OPEN" "DRAFT" "MERGED" "CLOSED"))
                                (miro-review-github-sha-p head) (miro-review-github-sha-p base))))
         (cl-loop for pr across others for number = (plist-get pr :number)
                  always (and (miro-review--valid-pr-p pr stack)
                              (not (member number seen)) (push number seen))))))

(defun miro-review--valid-p (review)
  (pcase-let (((map :kind :repo :remote :number :url :stack) review))
    (and (stringp repo) (stringp remote)
         (pcase kind
           ("pr" (not (or stack (plist-get review :others))))
           ("stack" (miro-review--valid-stack-p review)))
         (miro-review--valid-pr-p review stack)
         (equal url (format "https://%s/pull/%d" repo number)))))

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

(defun miro-review--active ()
  "Return the saved review only when its files match the checked-out revision."
  (let ((review (miro-review--current)))
    (unless (miro-review-git-matches-p review)
      (user-error "Review paused. Expected %s at %.10s"
                  (plist-get review :branch) (miro-review--head review)))
    review))

(defun miro-review--sessions ()
  "Return (ROOT . REVIEW) pairs for registered review worktrees."
  (cl-loop for (root) in (miro-worktree-available t)
           for review = (let ((default-directory root)) (miro-review-session))
           when (and review (miro-worktree-same-repository-p root))
           collect (cons root review)))

(defun miro-review--changed-buffers (old next)
  "Collect existing file buffers affected by the change from OLD to NEXT."
  (let ((paths (magit-git-items "diff" "--name-only" "--no-renames" "-z"
                                (miro-review--head old) (miro-review--head next) "--")))
    (cl-loop for path in paths
             for file = (expand-file-name path)
             for buffer = (get-file-buffer file)
             when (and buffer (file-regular-p file))
             collect (cons buffer file))))

(defun miro-review--sync-files (files)
  "Reload changed FILES in place and close files removed by the checkout."
  (pcase-dolist (`(,buffer . ,file) files)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (equal buffer-file-name file) (not (buffer-modified-p)))
          (if (file-regular-p file)
              (revert-buffer :ignore-auto :noconfirm :preserve-modes)
            (kill-buffer buffer)))))))

(defun miro-review--transition (old next)
  "Decide which checkout operation is needed to publish NEXT."
  (cond
   ((not old) 'create)
   ((not (equal (plist-get old :branch) (plist-get next :branch)))
    (if (miro-review-stack-find (plist-get old :others) (plist-get next :number))
        'switch 'visit))
   ((not (equal (miro-review--head old) (miro-review--head next))) 'refresh)
   ((not (equal (plist-get old :current) (plist-get next :current))) 'retarget)
   (t 'metadata)))

(defun miro-review--checkout (old next action)
  "Recheck the checkout just before moving it.  Keep inactive snapshots pinned."
  (when (memq action '(visit switch refresh))
    (miro-review--check-refresh old)
    (pcase action
      ('refresh (miro-review-git-checkout next))
      ('switch (miro-review-git-switch next t))
      ('visit (miro-review-git-switch next nil))))
  ;; Old snapshots stay pinned.  A refused checkout must not leave new refs.
  (when (memq action '(create visit refresh retarget))
    (miro-review-git-pin next))
  (miro-review-git-check next))

(defun miro-review--store (review old)
  "Prepare REVIEW before moving OLD, then publish the metadata atomically."
  (let* ((action (miro-review--transition old review))
         (buffers (and (memq action '(visit switch refresh))
                       (miro-review--changed-buffers old review)))
         (file (miro-review--file))
         (temp (make-temp-file (concat file ".")))
         (coding-system-for-write 'utf-8-unix))
    (condition-case err
        (progn
          (write-region (json-serialize review) nil temp nil 'silent)
          (miro-review--checkout old review action)
          (rename-file temp file t))
      (error (user-error "%s. Inspect %s and pending metadata in %s"
                         (error-message-string err) default-directory temp)))
    (when (memq action '(refresh retarget))
      (miro-review-git-unpin old review))
    (miro-review--sync-files buffers)))

;;;; Asynchronous network requests

(defvar miro-review--pending nil "Review operations in flight, keyed by repository and session.")

(defun miro-review--idle-key (review)
  (let* ((id (or (plist-get review :stack) (plist-get review :branch)))
         (key (cons (magit-gitdir nil t) id)))
    (when (member key miro-review--pending)
      (user-error "Review operation already in progress"))
    key))

(defun miro-review--complete (process root output done failed)
  "Handle a network result independently of the user's current buffer."
  (condition-case err
      (with-temp-buffer
        (setq default-directory root)
        (cond ((zerop (process-exit-status process)) (funcall done output))
              (failed (funcall failed (string-trim output)))
              (t (user-error "%s failed: %s" (car (process-command process))
                             (string-trim output)))))
    (error (message "PR review: %s" (error-message-string err)))))

(defun miro-review--run (review command done &optional failed)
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
         (miro-review--complete process root (string-join (nreverse chunks)) done failed))))
    (push key miro-review--pending)))

(defun miro-review--check-remote (review)
  (pcase-let (((map :repo :remote) review))
    (unless (equal repo (miro-review-github-remote remote))
      (user-error "Remote %s no longer matches %s" remote repo))))

(defun miro-review--received (review old response)
  "Use the fresh PR state even if it changed since stack discovery."
  (let ((snapshot (miro-review-github-snapshot review response)))
    (when (plist-get review :stack)
      (miro-review-stack-update-entry review snapshot))
    (if (member (plist-get snapshot :state) '("CLOSED" "MERGED"))
        (progn
          (when old
            (miro-review--publish
             (plist-put (copy-sequence old) :entries (plist-get review :entries)) old))
          (user-error "PR #%d has %s. Checkout unchanged"
                      (plist-get review :number) (downcase (plist-get snapshot :state))))
      (miro-review--fetch review snapshot old))))

(defun miro-review--request (review &optional old)
  "Resolve REVIEW on GitHub, then fetch the two commits by ID."
  (unless (executable-find "gh") (user-error "Install GitHub CLI (gh) to fetch PRs"))
  (miro-review--check-remote review)
  (message "Looking up PR #%d..." (plist-get review :number))
  (miro-review--run review (miro-review-github-command review)
                    (lambda (response) (miro-review--received review old response))))

(defun miro-review--fetch (review snapshot old)
  (miro-review--check-remote review)
  (message "Fetching PR #%d..." (plist-get review :number))
  (miro-review--run
   review (miro-review-git-fetch-command (plist-get review :remote) snapshot)
   (lambda (_)
     (miro-review--check-remote review)
     (miro-review--apply review (plist-put snapshot :merge-base
                                          (miro-review-git-merge-base snapshot)) old))))

;;;; Applying a verified snapshot

(defun miro-review--show (review)
  (project-remember-project (project-current nil default-directory))
  (miro-review-magit-refresh default-directory)
  (miro-review-magit-diff review))

(defun miro-review--check-refresh (review)
  (miro-review--verify review)
  (miro-review-git-check review)
  (miro-worktree-check-clean default-directory))

(defun miro-review--with-snapshot (review snapshot)
  "Keep the previous distinct head when only the base moves."
  (let ((next (plist-put (copy-sequence review) :current snapshot)))
    (if (equal (miro-review--head review) (miro-review--head next))
        next
      (plist-put next :previous (plist-get review :current)))))

(defun miro-review--verify (review)
  (miro-review--check-remote review)
  (unless (equal review (miro-review--current))
    (user-error "Review changed during operation")))

(defun miro-review--publish (next old)
  "Recheck OLD after any network activity before displaying NEXT."
  (if (eq (miro-review--transition old next) 'metadata)
      (progn (miro-review--verify old) (miro-review-git-check old))
    (miro-review--check-refresh old))
  (unless (equal next old) (miro-review--store next old))
  (miro-review--show next))

(defun miro-review--apply (review snapshot &optional old)
  "Apply a verified SNAPSHOT, optionally replacing the saved session OLD."
  (let* ((stack (plist-get review :stack))
         (next (miro-review--with-snapshot review snapshot))
         (saved (or old (and (plist-get review :current) review))))
    (if saved
        (progn
          (miro-review--publish next saved)
          (when (and (equal (plist-get saved :branch) (plist-get next :branch))
                     (not (magit-rev-ancestor-p (miro-review--head saved)
                                                (miro-review--head next))))
            (message "PR history was rewritten. Showing the full diff")))
      (let* ((path (and stack (miro-worktree-directory (format "review-stack-%d" stack))))
             (default-directory (miro-worktree-add (plist-get next :branch)
                                                   :directory path :base (plist-get snapshot :head))))
        (miro-review--store next nil)
        (miro-review--show next)))))

(defun miro-review--visit (root &optional action)
  (with-temp-buffer
    (setq default-directory root)
    (let ((review (miro-review--current)))
      (miro-review-git-check review)
      (if (plist-get review :stack)
          (miro-review--load-stack review (or action 'resume))
        (miro-review--show review)))))

;;;; Stacks

(defun miro-review--stack-current ()
  (let ((review (miro-review--active)))
    (unless (plist-get review :stack) (user-error "Not in a stack review"))
    (miro-review--idle-key review)
    review))

(defun miro-review--go (review number old)
  "Visit NUMBER using the saved snapshot or fetch it on first visit."
  (unless (miro-review-stack-open-p (miro-review-stack-find (plist-get review :entries) number))
    (user-error "Choose an open PR in this stack"))
  (let ((next (miro-review-stack-select review number)))
    (if (plist-get next :current)
        ;; The command may have been invoked from a file this switch removes.
        (with-temp-buffer (miro-review--publish next old))
      (when old (miro-review--check-refresh old))
      (miro-review--request next old))))

(defun miro-review--stack-ready (review entries action)
  "Apply complete stack ENTRIES according to ACTION."
  (let* ((old (and (plist-get review :current) review))
         (next (plist-put (copy-sequence review) :entries entries))
         (current (miro-review-stack-find entries (plist-get review :number))))
    (cond
     ((eq action 'refresh)
      (if (miro-review-stack-open-p current)
          (miro-review--request next old)
        (miro-review--publish next old)
        (message "Current PR is %s. Keeping its saved snapshot"
                 (downcase (or (plist-get current :state) "no longer in the stack")))))
     ((seq-some #'miro-review-stack-open-p entries)
      (miro-review--go next (miro-review-stack-start next (eq action 'choose)) old))
     (old
      (miro-review--publish next old)
      (when (y-or-n-p "No open PRs remain. Finish this stack review? ")
        (miro-review--verify next)
        (miro-review-finish)))
     (t (user-error "No open PRs in this stack")))))

(defun miro-review--load-stack (review action)
  "Read fresh stack membership, falling back to saved order on resume."
  (miro-review--idle-key review)
  (miro-review--check-remote review)
  (message "Looking up stack #%d..." (plist-get review :stack))
  (cl-labels
      ((ready (entries) (miro-review--stack-ready review entries action))
       (failed (why)
         (unless (and (plist-get review :current) (not (eq action 'refresh)))
           (user-error "Stack lookup failed: %s" why))
         (message "Using saved stack order: %s" why)
         (ready (plist-get review :entries)))
       (run (command done)
         (miro-review--run review command done #'failed)))
    (if (executable-find "gh")
        (miro-review-github-stack review #'run #'ready)
      (failed "Install GitHub CLI (gh) to fetch stacks"))))

(defun miro-review-stack (input &optional choose)
  "Open a stack by number or URL.  With prefix CHOOSE, pick a starting PR."
  (interactive (list (read-string "Stack number or URL: ")
                     (or current-prefix-arg (transient-scope 'miro-review))))
  (let* ((default-directory (miro-worktree-root))
         (review (miro-review-github-resolve input t))
         (existing (seq-find (lambda (entry)
                               (and (equal (plist-get (cdr entry) :stack) (plist-get review :stack))
                                    (equal (plist-get (cdr entry) :repo) (plist-get review :repo))))
                             (miro-review--sessions)))
         (action (if choose 'choose 'resume)))
    (if existing (miro-review--visit (car existing) action)
      (miro-review--load-stack review action))))

(defun miro-review-stack-jump (&optional number)
  "Choose an open PR or jump to NUMBER in the current stack."
  (interactive)
  (let* ((default-directory (miro-worktree-root))
         (review (miro-review--stack-current)))
    (miro-review--go review (or number (miro-review-stack-read review)) review)))

(defun miro-review--step (backwards)
  (let* ((default-directory (miro-worktree-root))
         (review (miro-review--stack-current))
         (number (miro-review-stack-neighbor review backwards)))
    (unless number
      (user-error "No %s open PR. Use C-c r j to jump" (if backwards "previous" "next")))
    (miro-review--go review number review)))

(defun miro-review-stack-next ()
  "Switch to the next open PR."
  (interactive)
  (miro-review--step nil))

(defun miro-review-stack-previous ()
  "Switch to the previous open PR."
  (interactive)
  (miro-review--step t))

(defun miro-review--resume-label (review)
  (pcase-let (((map :stack :number :current :repo) review))
    (format "%s#%d  %s  @%s  %s"
            (if stack (format "Stack #%d  " stack) "")
            number (plist-get current :title) (plist-get current :author) repo)))

;;;; Commands

(defun miro-review-pr (input)
  "Start or resume a review by PR number or GitHub URL."
  (interactive (list (read-string "Pull request number or URL: ")))
  (let* ((default-directory (miro-worktree-root))
         (review (miro-review-github-resolve input))
         (existing (seq-find (lambda (entry)
                               (and (not (plist-get (cdr entry) :stack))
                                    (equal (plist-get (cdr entry) :url) (plist-get review :url))))
                             (miro-review--sessions))))
    (if existing (miro-review--visit (car existing))
      (miro-review--request review))))

(defun miro-review-resume ()
  "Pick a saved review in this repository, including offline."
  (interactive)
  (let* ((default-directory (miro-worktree-root))
         (choices (cl-loop for (root . review) in (miro-review--sessions)
                           collect (cons (miro-review--resume-label review) root))))
    (unless choices (user-error "No reviews in this repository"))
    (miro-review--visit (cdr (assoc (completing-read "Resume review: " choices nil t)
                                    choices)))))

(defun miro-review-diff ()
  "Show all changes introduced by the saved PR."
  (interactive)
  (miro-review-magit-diff (miro-review--active)))

(defun miro-review-diff-since-refresh ()
  "Compare the previous and current PR heads."
  (interactive)
  (miro-review-magit-diff (miro-review--active) t))

(defun miro-review-refresh ()
  "Refresh the current PR after checking for local edits."
  (interactive)
  (let ((default-directory (miro-worktree-root))
        (review (miro-review--current)))
    (miro-review--check-refresh review)
    (if (plist-get review :stack)
        (miro-review--load-stack review 'refresh)
      (miro-review--request review))))

(defun miro-review-open ()
  "Open the saved PR in the browser."
  (interactive)
  (browse-url (plist-get (miro-review--active) :url)))

(defun miro-review-finish (&optional force)
  "Remove this review.  With FORCE, allow explicitly confirmed local changes."
  (interactive "P")
  (let ((review (miro-review--current)))
    (miro-review--idle-key review)
    (miro-review--check-remote review)
    (miro-review-git-finish review force (lambda () (miro-review--verify review)))))

(transient-define-prefix miro-review ()
  "Review a GitHub pull request."
  [["Review"
    ("p" "Pull request" miro-review-pr)
    ("s" "Stack" miro-review-stack)
    ("r" "Resume" miro-review-resume)
    ("a" "Agent hooks" miro-review-hooks)]
   ["Stack" :if (lambda () (plist-get (miro-review-session) :stack))
    ("n" "Next" miro-review-stack-next)
    ("b" "Previous" miro-review-stack-previous)
    ("j" "Jump" miro-review-stack-jump)]
   ["Changes" :if miro-review-session
    ("d" "Full diff" miro-review-diff)
    ("i" "Since refresh" miro-review-diff-since-refresh
     :if (lambda () (plist-get (miro-review-session) :previous)))
    ("f" "Refresh" miro-review-refresh)]
   ["Session" :if miro-review-session
    ("o" "Open on GitHub" miro-review-open)
    ("x" "Finish" miro-review-finish)]]
  (interactive)
  (transient-setup 'miro-review nil nil :scope current-prefix-arg))

(provide 'miro-review)
