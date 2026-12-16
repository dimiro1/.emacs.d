;;; miro-worktree.el --- Git worktrees as Emacs projects -*- lexical-binding: t; -*-

(require 'magit)
(require 'project)
(require 'miro-processes)
(require 'miro-utils)

;;;; Repository and checkout operations

(defun miro-worktree-root ()
  "Return the current local Git root."
  (when (file-remote-p default-directory)
    (user-error "Worktree commands require a local checkout"))
  (or (magit-toplevel) (user-error "Not in a Git worktree")))

(defun miro-worktree--primary ()
  "Return the primary checkout, independent of the current branch."
  (pcase (car (magit-list-worktrees))
    (`(,path ,_ ,_ nil . ,_) (file-name-as-directory path))
    (_ (user-error "No primary checkout in this repository"))))

(defun miro-worktree--available-p (entry)
  "Return non-nil if Magit ENTRY has an accessible checkout."
  (pcase-let ((`(,path ,_ ,_ ,bare ,_ ,_ ,prunable) entry))
    (and (not bare) (not prunable)
         (file-exists-p (expand-file-name ".git" path)))))

(defun miro-worktree-available (&optional linked-only)
  "Return accessible worktrees with unambiguous paths.
With LINKED-ONLY, exclude the primary checkout."
  (let* ((all (magit-list-worktrees))
         (live (seq-filter #'miro-worktree--available-p all)))
    ;; Magit can resolve a missing nested checkout to its parent's root.
    (cl-loop for entry in live
             unless (and linked-only (eq entry (car all)))
             when (= 1 (cl-count (car entry) live :key #'car :test #'equal))
             collect entry)))

(defun miro-worktree-same-repository-p (path)
  "Return non-nil if PATH shares the current repository's Git directory."
  (when-let* ((origin (magit-gitdir nil t))
              (target (magit-gitdir path t)))
    (file-equal-p origin target)))

(defun miro-worktree--matches-p (entry)
  "Check the branch and commit of ENTRY against the checkout on disk."
  (pcase-let ((`(,path ,head ,branch . ,_) entry))
    (let ((default-directory path))
      (and (equal branch (magit-get-current-branch))
           (equal head (magit-rev-parse-safe "--verify" "HEAD"))))))

(defun miro-worktree--validate (entry &optional linked-only)
  "Recheck ENTRY and return its path, requiring a linked checkout if LINKED-ONLY."
  (unless (and (member entry (miro-worktree-available linked-only))
               (miro-worktree-same-repository-p (car entry))
               (miro-worktree--matches-p entry))
    (user-error "Worktree changed or unavailable, select it again"))
  (car entry))

(defun miro-worktree--git (&rest args)
  "Run Git with ARGS and report failures before changing editor state."
  (with-temp-buffer
    (unless (eql 0 (apply #'process-file "git" nil '(t t) nil args))
      (user-error "git %s: %s" (car args) (string-trim (buffer-string))))))

(defun miro-worktree-directory (branch &optional prompt)
  "Suggest a sibling of the primary checkout for BRANCH.
With PROMPT, allow the user to edit the path."
  (let ((path (concat (directory-file-name (miro-worktree--primary)) "."
                      (string-replace "/" "-" branch))))
    (if prompt
        (read-directory-name "Worktree directory: " (file-name-directory path)
                             path nil (file-name-nondirectory path))
      path)))

(defun miro-worktree--check-branch (branch)
  "Reject invalid or existing new BRANCH names before fetching."
  (unless (equal branch (magit-git-str "check-ref-format" "--branch" branch))
    (user-error "Invalid branch name: %s" branch))
  (when (member branch (magit-list-local-branch-names))
    (user-error "Branch %s exists, use C-c w b" branch)))

(defun miro-worktree--add (path revision options)
  "Run worktree add with OPTIONS and report any checkout left at PATH."
  (condition-case err
      (apply #'miro-worktree--git "worktree" "add"
             (append options (list "--" path revision)))
    (user-error
     ;; A post-checkout hook can fail after Git has registered the worktree.
     (if (and (file-directory-p path)
              (seq-some (lambda (entry) (file-equal-p path (car entry)))
                        (magit-list-worktrees)))
         (user-error "Worktree exists at %s but setup failed. %s"
                     path (error-message-string err))
       (signal (car err) (cdr err))))))

(cl-defun miro-worktree-add (branch &key base track directory)
  "Check out BRANCH in DIRECTORY and return its path without visiting it.
With BASE, create a new branch at that revision.  TRACK requests an
upstream for a new branch based on a remote-tracking ref.  Without
DIRECTORY, use a sibling of the primary checkout."
  (let* ((default-directory (miro-worktree-root))
         (path (directory-file-name
                (expand-file-name (or directory (miro-worktree-directory branch))))))
    (when (or (file-remote-p path) (file-exists-p path) (file-symlink-p path))
      (user-error "Choose an unused local worktree path: %s" path))
    (if base
        (progn
          (miro-worktree--check-branch branch)
          (miro-worktree--add path base (list (if track "--track" "--no-track") "-b" branch)))
      (unless (member branch (magit-list-local-branch-names))
        (user-error "No local branch named %s" branch))
      (miro-worktree--add path branch nil))
    (file-name-as-directory path)))

(defun miro-worktree-visit (path)
  "Open project dispatch for the checkout at PATH."
  (unless (and (not (file-remote-p path)) (file-directory-p path)
               (when-let* ((root (magit-toplevel path))) (file-equal-p root path)))
    (user-error "Worktree no longer available: %s" path))
  (project-switch-project (file-name-as-directory path)))

;;;; Starting revisions

(defun miro-worktree-remote ()
  "Use Magit's primary remote or ask if several alternatives remain."
  (or (magit-primary-remote)
      (pcase (magit-list-remotes)
        ('nil nil)
        (`(,only) only)
        (remotes (completing-read "Fetch from: " remotes nil t)))))

(defun miro-worktree--fetch-base (remote)
  "Fetch REMOTE's default branch without moving any local branch."
  (message "Fetching the default branch from %s..." remote)
  (condition-case err
      (let ((process-environment (cons "GIT_TERMINAL_PROMPT=0" process-environment)))
        (miro-worktree--git "fetch" "--no-tags" "--no-recurse-submodules"
                            "--" remote "HEAD")
        (or (magit-rev-parse-safe "--verify" "FETCH_HEAD^{commit}")
            (user-error "Cannot resolve FETCH_HEAD")))
    (user-error
     (let ((fallback (or (magit-main-branch remote) (magit-main-branch))))
       (unless (and fallback
                    (y-or-n-p (format "%s. Use local %s instead? "
                                      (error-message-string err) fallback)))
         (signal (car err) (cdr err)))
       fallback))))

(defun miro-worktree--base (branch prompt)
  "Choose the starting revision for BRANCH, fetching unless PROMPT is set."
  (if prompt
      (magit-read-starting-point "Create" branch (magit-main-branch))
    (if-let* ((remote (miro-worktree-remote)))
        (miro-worktree--fetch-base remote)
      (or (magit-main-branch) (magit-read-starting-point "Create" branch)))))

(defun miro-worktree-create (&optional custom)
  "Create and visit a new branch from the latest default branch.
With prefix CUSTOM, choose a local revision and directory instead."
  (interactive "P")
  (let* ((default-directory (miro-worktree-root))
         (branch (read-string "New branch: ")))
    (miro-worktree--check-branch branch)
    (miro-worktree-visit
     (miro-worktree-add branch :base (miro-worktree--base branch custom)
                        :directory (miro-worktree-directory branch custom)))))

(defun miro-worktree--checkout (ref custom)
  "Find or create the checkout of local or remote REF.
With CUSTOM, ask for the directory of a new checkout."
  (pcase-let* ((`(,remote . ,branch) (magit-split-branch-name ref))
               (local (or (equal remote ".")
                          (equal ref (magit-get-upstream-branch branch))))
               (existing (and local (cl-find branch (magit-list-worktrees)
                                             :key #'caddr :test #'equal))))
    (if existing
        (miro-worktree--validate existing)
      (miro-worktree-add branch :base (unless local (concat "refs/remotes/" ref))
                         :track (not local)
                         :directory (miro-worktree-directory branch custom)))))

(defun miro-worktree-checkout (&optional custom)
  "Visit or check out an existing local or remote-tracking branch.
With prefix CUSTOM, choose the directory for a new checkout."
  (interactive "P")
  (let* ((default-directory (miro-worktree-root))
         (refs (append (magit-list-local-branch-names)
                       (seq-remove (lambda (ref) (string-suffix-p "/HEAD" ref))
                                   (magit-list-remote-branch-names))))
         (ref (completing-read "Check out branch: " refs nil t)))
    (miro-worktree-visit (miro-worktree--checkout ref custom))))

;;;; Worktree picker

(defun miro-worktree--line-count (output kind)
  "Read the number of KIND lines in Git's C locale shortstat OUTPUT."
  (if (string-match (concat "\\([0-9]+\\) " kind) output)
      (string-to-number (match-string 1 output))
    0))

(defun miro-worktree--counts (diff files &optional commits)
  "Return additions, deletions, untracked files and divergence.
DIFF, FILES and COMMITS are Git outputs or nil for unavailable data."
  (let ((divergence (and commits (split-string commits))))
    (list (and diff (miro-worktree--line-count diff "insertion"))
          (and diff (miro-worktree--line-count diff "deletion"))
          (and files (cl-count 0 files))
          (when-let* ((ahead (car divergence))) (string-to-number ahead))
          (when-let* ((behind (cadr divergence))) (string-to-number behind)))))

(defun miro-worktree--query (path args done)
  "Run a read-only Git query in PATH, passing output or nil to DONE."
  (let ((process-environment (cons "LC_ALL=C" process-environment))
        chunks)
    (make-process
     :name "worktree stats" :noquery t :connection-type 'pipe
     :command (append (list "git" "--no-optional-locks" "-C" path) args)
     :coding 'no-conversion
     :filter (lambda (_ chunk) (push chunk chunks))
     :sentinel (lambda (process _)
                 (when (memq (process-status process) '(exit signal))
                   (funcall done (when (zerop (process-exit-status process))
                                   (string-join (nreverse chunks)))))))))

(defun miro-worktree--queries (base)
  "Return the Git queries for one row, omitting divergence without BASE."
  (append '(("diff" "--no-ext-diff" "--shortstat" "HEAD" "--")
            ("ls-files" "-z" "--others" "--exclude-standard"))
          (when base
            (list (list "rev-list" "--left-right" "--count" (concat "HEAD..." base) "--")))))

(defun miro-worktree--collect (paths base update)
  "Collect stats for PATHS against BASE, calling UPDATE once per row.
Run one Git process at a time.  Return a function to cancel the queue."
  (let ((queries (miro-worktree--queries base)) process)
    (cl-labels
        ((next ()
           (when-let* ((path (pop paths)))
             (query path queries nil)))
         (query (path commands results)
           (if commands
               (setq process
                     (miro-worktree--query
                      path (car commands)
                      (lambda (output)
                        (query path (cdr commands) (cons output results)))))
             (funcall update path (apply #'miro-worktree--counts (nreverse results)))
             (next))))
      (next)
      (lambda ()
        (when (process-live-p process)
          (set-process-sentinel process #'ignore)
          (delete-process process))))))

(defun miro-worktree--numbers (counts widths)
  "Format COUNTS with independent right-aligned column WIDTHS."
  (string-join
   (cl-mapcar
    (lambda (sign face count width)
      (let ((label (if count (concat sign (number-to-string count))
                     (if counts "—" "…"))))
        (propertize (string-pad label width nil t)
                    'face (if (and count (> count 0)) face 'shadow))))
    '("+" "-" "?" "↑" "↓")
    '(success error warning font-lock-constant-face font-lock-keyword-face)
    (or counts '(nil nil nil nil nil)) widths)
   " "))

(defun miro-worktree--column-width (width count)
  "Reserve space for the sign and every digit without shrinking WIDTH."
  (if count (max width (1+ (length (number-to-string count)))) width))

(defun miro-worktree--row (candidate current branch-width numbers width)
  "Render CANDIDATE in WIDTH columns with a CURRENT marker and NUMBERS.
BRANCH-WIDTH is shared across the full list, including filtered rows."
  (let* ((split (string-search " " candidate))
         (branch (substring candidate 0 split))
         (path (substring candidate (1+ split)))
         (prefix (concat (if current "* " "  ") branch
                         (make-string (+ 2 (- branch-width (string-width branch))) ?\s)
                         numbers "  "))
         (short (miro-shorten-path path (- width (string-width prefix)))))
    (add-face-text-property 0 (length short) 'shadow t short)
    (concat prefix short)))

(defun miro-worktree--choices (entries)
  "Pair stable, searchable labels with their Magit worktree ENTRIES."
  (cl-loop for entry in entries
           for (path head branch) = entry
           collect (cons (concat (or branch (substring head 0 8)) " "
                                 (abbreviate-file-name (directory-file-name path)))
                         entry)))

(declare-function vertico--exhibit "vertico")

(defun miro-worktree--refresh (minibuffer)
  "Refresh only the live picker in MINIBUFFER, preserving its selection."
  (when-let* ((win (active-minibuffer-window))
              (_ (eq minibuffer (window-buffer win)))
              (_ (bound-and-true-p vertico-mode)))
    (with-selected-window win (vertico--exhibit))))

(defun miro-worktree--complete (prompt choices base update)
  "Read one of CHOICES with PROMPT while collecting stats against BASE.
Call UPDATE with each result and stop outstanding queries on exit."
  (let (cancel)
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (setq cancel (miro-worktree--collect (mapcar #'cadr choices) base
                                                   (apply-partially update (current-buffer)))))
          (let ((key (completing-read prompt choices nil t nil t)))
            (or (cdr (assoc key choices)) (user-error "No worktree selected"))))
      (when cancel (funcall cancel)))))

(defun miro-worktree--read (prompt entries)
  "Read a checkout from ENTRIES with PROMPT and live statistics."
  (let* ((choices (or (miro-worktree--choices entries)
                      (user-error "No worktrees available")))
         (root (miro-worktree-root))
         (base (or (magit-main-branch)
                   (when-let* ((remote (magit-primary-remote))) (magit-main-branch remote))))
         (branch-width (cl-loop for (key . _) in choices
                                maximize (string-width key 0 (string-search " " key))))
         (widths '(6 6 4 4 4))
         (stats (make-hash-table :test #'equal)))
    (cl-labels
        ((render (candidate)
           (let* ((path (cadr (assoc candidate choices)))
                  (numbers (miro-worktree--numbers (gethash path stats) widths))
                  (width (1- (window-body-width (minibuffer-window)))))
             (list (miro-worktree--row candidate (equal path root) branch-width
                                       numbers width) "" "")))
         (update (minibuffer path counts)
           (puthash path counts stats)
           (setq widths (cl-mapcar #'miro-worktree--column-width widths counts))
           (miro-worktree--refresh minibuffer)))
      (let ((completion-extra-properties
             (list :affixation-function (lambda (cands) (mapcar #'render cands)))))
        (miro-worktree--complete prompt choices base #'update)))))

(defun miro-worktree-switch ()
  "Select an existing worktree and open its project dispatch menu."
  (interactive)
  (let* ((default-directory (miro-worktree-root))
         (entry (miro-worktree--read "Switch worktree: " (miro-worktree-available))))
    (miro-worktree-visit (miro-worktree--validate entry))))

;;;; Removal

(defun miro-worktree--inside-p (path root)
  "Whether local PATH is ROOT or a descendant of ROOT."
  (and path (not (file-remote-p path))
       (or (string-prefix-p root (file-name-as-directory (expand-file-name path)))
           (file-in-directory-p path root))))

(defun miro-worktree--check-buffer ()
  "Reject unsaved files and live jobs, leaving Eglot to manage its servers."
  (when (and buffer-file-name (buffer-modified-p))
    (user-error "Save or discard changes in %s first" (buffer-name)))
  (when-let* ((process (get-buffer-process (current-buffer)))
              (_ (process-live-p process))
              (_ (not (process-get process 'jsonrpc-connection))))
    (user-error "Stop the process in %s first" (buffer-name))))

(defun miro-worktree--buffers (root)
  "Check buffers under ROOT and return the ones to close after removal."
  (seq-filter
   (lambda (buffer)
     (with-current-buffer buffer
       (when (miro-worktree--inside-p (or buffer-file-name default-directory) root)
         (miro-worktree--check-buffer)
         (or buffer-file-name
             (derived-mode-p 'dired-mode 'magit-mode 'diff-mode 'compilation-mode
                             'comint-mode 'eshell-mode)))))
   (buffer-list)))

(defun miro-worktree--external (root)
  "List other processes with working directories under ROOT."
  (let ((owned (cons (emacs-pid) (mapcar #'process-id (process-list)))))
    (cl-loop for (pid dir) in (miro-processes-working-directories)
             when (and (not (memq pid owned)) (miro-worktree--inside-p dir root))
             collect (format "%s (PID %d) in %s"
                             (or (alist-get 'comm (process-attributes pid)) "process")
                             pid (abbreviate-file-name dir)))))

(defun miro-worktree--confirm-external (path)
  "Warn about processes working under PATH without terminating them."
  (when-let* ((others (miro-worktree--external path)))
    (unless (yes-or-no-p (format "Processes still running:\n%s\nContinue anyway? "
                                 (string-join others "\n")))
      (user-error "Worktree kept"))))

(defun miro-worktree--records (&rest args)
  "Read NUL-separated Git records for ARGS, aborting on failure."
  (with-temp-buffer
    (unless (eql 0 (apply #'magit-git-insert args))
      (user-error "Cannot check worktree changes in %s" default-directory))
    (split-string (buffer-string) "\0" t)))

(defun miro-worktree--file-state (file)
  "Detect edits to FILE even when its Git status stays the same."
  (let ((attrs (file-attributes file)))
    (list file (file-attribute-size attrs) (file-attribute-modification-time attrs)
          (file-attribute-status-change-time attrs))))

(defun miro-worktree--changes (path)
  "Capture staged revisions and working file changes at PATH, or nil if clean."
  (let* ((default-directory path)
         (status (miro-worktree--records "status" "--porcelain=v2" "-z"
                                        "--untracked-files=all" "--no-renames")))
    (when status
      (cons status
            (mapcar #'miro-worktree--file-state
                    (miro-worktree--records "ls-files" "-z" "--modified"
                                            "--others" "--exclude-standard"))))))

(defun miro-worktree-check-clean (path)
  "Require a clean checkout and saved file buffers under PATH."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and buffer-file-name (buffer-modified-p)
                 (miro-worktree--inside-p buffer-file-name path))
        (user-error "Save or discard changes in %s first" (buffer-name)))))
  (when (miro-worktree--changes path)
    (user-error "Uncommitted changes in %s" path)))

(defun miro-worktree--confirm (path force &optional branch)
  "Confirm removing PATH and return the changes approved for discard.
Require FORCE to allow discarding changes.  Mention deletion of BRANCH."
  (let ((dirty (miro-worktree--changes path))
        (use-short-answers nil))
    (when (and dirty (not force))
      (user-error "Uncommitted changes in %s, use C-u to discard them" path))
    (miro-worktree--buffers path)
    (miro-worktree--confirm-external path)
    (unless (cond
             (branch
              (yes-or-no-p
               (format "Remove %s (including ignored files)%s and delete %s? "
                       path (if dirty ", discard uncommitted changes" "") branch)))
             (dirty
              (yes-or-no-p (format "Remove %s and discard uncommitted changes? " path)))
             (t (y-or-n-p (format "Remove worktree %s and keep its branch? " path))))
      (user-error "Worktree kept"))
    dirty))

(defun miro-worktree--delete-branches (branches)
  "Delete BRANCHES together only if unused and still at their approved tips."
  (let ((busy (mapcar #'caddr (magit-list-worktrees))))
    (with-temp-buffer
      (pcase-dolist (`(,name . ,tip) branches)
        (insert "delete refs/heads/" name " " tip "\n"))
      (unless (and (not (seq-intersection busy (mapcar #'car branches)))
                   (eql 0 (call-process-region (point-min) (point-max) "git" nil nil nil
                                               "update-ref" "--no-deref" "--stdin")))
        (user-error "Worktree removed. Check remaining branches and pins for %s"
                    (mapconcat #'car branches ", "))))))

(defun miro-worktree-remove-entry (entry force &optional branches verify)
  "Confirm and remove the linked checkout ENTRY.
FORCE permits explicitly confirmed removal of dirty worktrees.
When provided, delete BRANCHES (an alist of names and approved tips)
after removal.  Call VERIFY after confirmation, before removing anything.
Return the primary path if the current worktree was removed."
  (let* ((path (car entry))
         (branch (and branches (mapconcat #'car branches ", ")))
         (primary (miro-worktree--primary))
         (current (file-equal-p path (miro-worktree-root))))
    (when (or (file-equal-p path primary) (nth 5 entry))
      (user-error "Cannot remove the primary or a locked worktree"))
    (miro-worktree--validate entry t)
    (let* ((discard (miro-worktree--confirm path force branch))
           (_ (when verify (funcall verify)))
           (buffers (miro-worktree--buffers path)))
      (let ((default-directory primary))
        (miro-worktree--validate entry t)
        ;; Clean removals rely on Git's own refusal to discard changes.
        (when (and discard (not (equal discard (miro-worktree--changes path))))
          (user-error "Files changed during confirmation, review %s again" path))
        (apply #'miro-worktree--git "worktree" "remove"
               (append (when discard '("--force")) (list "--" path))))
      (project-forget-project (abbreviate-file-name path))
      (dolist (buffer buffers)
        (when (and (buffer-live-p buffer) (not (buffer-modified-p buffer)))
          (kill-buffer buffer)))
      (let ((default-directory primary))
        (when branches (miro-worktree--delete-branches branches))
        (and current primary)))))

(defun miro-worktree--remove (entry force)
  (when-let* ((primary (miro-worktree-remove-entry entry force)))
    (miro-worktree-visit primary)))

(defun miro-worktree-remove (&optional force)
  "Remove a linked worktree, keeping its branch.
With prefix FORCE, allow discarding confirmed Git changes."
  (interactive "P")
  (let* ((default-directory (miro-worktree-root))
         (entry (miro-worktree--read "Remove worktree: " (miro-worktree-available t))))
    (miro-worktree--remove entry force)))

(provide 'miro-worktree)
