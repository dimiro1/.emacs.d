;;; miro-review-hooks.el --- Opt-in agent review notices -*- lexical-binding: t; -*-

(require 'json)
(require 'seq)
(require 'transient)

(defun miro-review-hooks--script ()
  (expand-file-name "scripts/miro-review-context.py" user-emacs-directory))

(defun miro-review-hooks--settings (client)
  (if (equal client "codex")
      (expand-file-name "hooks.json" (or (getenv "CODEX_HOME") "~/.codex"))
    (expand-file-name "settings.json" (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))))

(defun miro-review-hooks--command (client)
  (format "python3 -I %s %s" (shell-quote-argument (miro-review-hooks--script)) client))

(defun miro-review-hooks--file-text (file)
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun miro-review-hooks--parse (file contents)
  (if (null contents)
      (make-hash-table :test 'equal)
    (with-temp-buffer
      (insert contents)
      (goto-char (point-min))
      (let ((data (json-parse-buffer)))
        (skip-chars-forward " \t\r\n")
        (unless (and (hash-table-p data) (eobp))
          (user-error "Expected a JSON object in %s" file))
        data))))

(defun miro-review-hooks--read (file)
  (miro-review-hooks--parse file (miro-review-hooks--file-text file)))

(defun miro-review-hooks--groups (data)
  (let* ((hooks (gethash "hooks" data (make-hash-table :test 'equal)))
         (groups (gethash "UserPromptSubmit" hooks [])))
    (unless (and (vectorp groups)
                 (seq-every-p (lambda (group)
                                (and (hash-table-p group) (vectorp (gethash "hooks" group))))
                              groups))
      (user-error "Invalid UserPromptSubmit configuration"))
    groups))

(defun miro-review-hooks--owned-p (handler command)
  (and (hash-table-p handler)
       (equal (gethash "type" handler) "command")
       (equal (gethash "command" handler) command)))

(defun miro-review-hooks--registered-p (groups command)
  (seq-some (lambda (group)
              (seq-some (lambda (handler) (miro-review-hooks--owned-p handler command))
                        (gethash "hooks" group)))
            groups))

(defun miro-review-hooks--without-command (groups command)
  (cl-loop for group across groups
           for handlers = (gethash "hooks" group)
           for keep = (seq-remove (lambda (h) (miro-review-hooks--owned-p h command)) handlers)
           if (= (length handlers) (length keep)) collect group
           else if keep collect (progn (puthash "hooks" (vconcat keep) group) group)))

(defun miro-review-hooks--save (file data original)
  "Save DATA from the visited buffer if FILE still contains ORIGINAL."
  (let* ((check (lambda ()
                  (unless (equal original (miro-review-hooks--file-text file))
                    (user-error "%s changed during setup. Revisit it and retry" file))))
         ;; Check once more after any before-save hooks have run.
         (write-contents-functions (cons check write-contents-functions)))
    (funcall check)
    (atomic-change-group
      (erase-buffer)
      ;; json-serialize returns UTF-8 bytes.  Decode before pretty-printing.
      (insert (decode-coding-string (json-serialize data) 'utf-8))
      (json-pretty-print-buffer)
      (goto-char (point-max))
      (insert "\n")
      (save-buffer))))

(defun miro-review-hooks--edit (data command install)
  "Update COMMAND in DATA for INSTALL or removal.  Return non-nil on change."
  (let* ((groups (miro-review-hooks--groups data))
         (registered (miro-review-hooks--registered-p groups command))
         (hooks (or (gethash "hooks" data) (make-hash-table :test 'equal))))
    (unless (eq install (and registered t))
      (if install
          (let ((handler (make-hash-table :test 'equal))
                (group (make-hash-table :test 'equal)))
            (puthash "type" "command" handler)
            (puthash "command" command handler)
            (puthash "hooks" (vector handler) group)
            (puthash "UserPromptSubmit" (vconcat groups (vector group)) hooks))
        (let ((keep (miro-review-hooks--without-command groups command)))
          (if keep (puthash "UserPromptSubmit" (vconcat keep) hooks)
            (remhash "UserPromptSubmit" hooks))))
      (if (zerop (hash-table-count hooks)) (remhash "hooks" data)
        (puthash "hooks" hooks data))
      t)))

(defun miro-review-hooks--update (client install)
  (let ((file (miro-review-hooks--settings client)))
    (when install (make-directory (file-name-directory file) t))
    (if (and (not install) (not (file-exists-p file)))
        (message "%s review hook already absent" client)
      (with-current-buffer (or (find-buffer-visiting file) (find-file-noselect file))
        (save-restriction
          (widen)
          (when (or (buffer-modified-p) (not (verify-visited-file-modtime (current-buffer))))
            (user-error "Resolve pending edits to %s first" file))
          (let* ((original (and (not (eql -1 (visited-file-modtime)))
                                (buffer-substring-no-properties (point-min) (point-max))))
                 (data (miro-review-hooks--parse file original)))
            (if (miro-review-hooks--edit data (miro-review-hooks--command client) install)
                (progn
                  (miro-review-hooks--save file data original)
                  (message "%s review hook %s%s" client (if install "registered" "removed")
                           (if (and install (equal client "codex")) ". Review it in Codex /hooks" "")))
              (message "%s review hook already %s" client (if install "registered" "absent")))))))))

(defun miro-review-hooks-install (client)
  "Register the review notice for CLIENT in its user settings."
  (interactive (list (completing-read "Install for: " '("codex" "claude") nil t)))
  (unless (and (executable-find "python3") (file-readable-p (miro-review-hooks--script)))
    (user-error "The review hook needs python3 and %s" (miro-review-hooks--script)))
  (miro-review-hooks--update client t))

(defun miro-review-hooks-remove (client)
  "Remove the review notice for CLIENT from its user settings."
  (interactive (list (completing-read "Remove from: " '("codex" "claude") nil t)))
  (miro-review-hooks--update client nil))

(defun miro-review-hooks-status ()
  "Show registrations found in each client's user settings."
  (interactive)
  (with-help-window "*Review hook status*"
    (princ (format "Helper: %s (%s)\nPython: %s\n\n" (miro-review-hooks--script)
                   (if (file-readable-p (miro-review-hooks--script)) "found" "missing")
                   (or (executable-find "python3") "missing")))
    (dolist (client '("codex" "claude"))
      (let ((file (miro-review-hooks--settings client)))
        (princ (format "%s — %s\n  %s\n" client
                       (condition-case err
                           (if (miro-review-hooks--registered-p
                                (miro-review-hooks--groups (miro-review-hooks--read file))
                                (miro-review-hooks--command client))
                               "registered" "unregistered")
                         (error (error-message-string err)))
                       file))))
    (princ "\nUse /hooks in the client to inspect the loaded hook and its trust status.")))

(defun miro-review-hooks-preview ()
  "Show this worktree's verified context without consuming a session notice."
  (interactive)
  (let ((root default-directory))
    (when (file-remote-p root) (user-error "Preview requires a local worktree"))
    (with-temp-buffer
      (let ((default-directory root))
        (unless (zerop (call-process "python3" nil t nil "-I" (miro-review-hooks--script) "--preview"))
          (user-error "Could not run review helper: %s" (buffer-string)))
        (message "%s" (string-trim-right (buffer-string)))))))

(transient-define-prefix miro-review-hooks ()
  "Manage experimental review notices for local agents."
  [["Agent hooks"
    ("s" "Status" miro-review-hooks-status)
    ("p" "Preview worktree context" miro-review-hooks-preview)
    ("i" "Install for client" miro-review-hooks-install)
    ("r" "Remove from client" miro-review-hooks-remove)]])

(provide 'miro-review-hooks)
