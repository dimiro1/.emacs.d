;;; miro-processes.el --- Stop local TCP listeners -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'miro-utils)

(defun miro-processes--lsof (&rest args)
  "Group lsof name fields by PID, with the selection given by ARGS."
  (unless (executable-find "lsof")
    (user-error "Install lsof to inspect local processes"))
  (with-temp-buffer
    ;; Field output preserves spaces in directory names.  Exit 1 also
    ;; means no matches, for example when a listener has just exited.
    (let ((status (apply #'call-process "lsof" nil t nil "-nP" "-a" "-Fpn" args))
          records)
      (unless (memq status '(0 1))
        (user-error "Cannot query processes with lsof (%s)" status))
      (goto-char (point-min))
      (while (re-search-forward (rx bol (or (seq "p" (group (+ digit)))
                                            (seq "n" (group (+ nonl)))) eol) nil t)
        (if (match-string 1)
            (push (list (string-to-number (match-string 1))) records)
          (when records (push (match-string 2) (cdar records)))))
      records)))

(defun miro-processes-working-directories (&optional pid)
  "Return (PID DIRECTORY) pairs for this user's processes, optionally just PID."
  (let ((default-directory "/"))
    (apply #'miro-processes--lsof "-u" (number-to-string (user-uid)) "-d" "cwd"
           (when pid (list "-p" (number-to-string pid))))))

(defun miro-processes--ports (addresses)
  "Collect distinct TCP ports from IPv4 and IPv6 ADDRESSES."
  (let (ports)
    (dolist (address addresses)
      (when (string-match ":\\([0-9]+\\)\\'" address)
        (push (string-to-number (match-string 1 address)) ports)))
    (sort (delete-dups ports) #'<)))

(defun miro-processes--listeners (&optional pid)
  "Return (PID NAME PORTS START) for each eligible listener, optionally just PID."
  (let ((sockets (apply #'miro-processes--lsof "-u" (number-to-string (user-uid))
                        "-iTCP" "-sTCP:LISTEN"
                        (when pid (list "-p" (number-to-string pid)))))
        listeners)
    (pcase-dolist (`(,id . ,addresses) sockets)
      (when-let* ((_ (and (> id 1) (/= id (emacs-pid))))
                  (attrs (process-attributes id))
                  (_ (equal (alist-get 'euid attrs) (user-uid)))
                  (name (alist-get 'comm attrs))
                  (start (alist-get 'start attrs))
                  (ports (miro-processes--ports addresses)))
        (push (list id name ports start) listeners)))
    listeners))

(defun miro-processes--choices (listeners dirs)
  "Align LISTENERS and their working DIRS before filtering begins."
  ;; Each TCP port gets five digits plus a comma and space.  The last
  ;; separator becomes the gap before the process name.
  (let* ((ports-width (* 7 (cl-loop for (_ _ ports) in listeners maximize (length ports))))
         (name-width (cl-loop for (_ name) in listeners maximize (string-width name)))
         (pid-width (cl-loop for (pid) in listeners maximize (length (number-to-string pid))))
         (layout (format "%%-%ds%%-%ds  PID %%-%dd  " ports-width name-width pid-width))
         (width (1- (window-body-width (minibuffer-window)))))
    (cl-loop for item in listeners
             for (pid name ports) = item
             for numbers = (mapconcat (lambda (port) (format "%5d" port)) ports ", ")
             for prefix = (format layout (propertize numbers 'face 'font-lock-constant-face)
                                  name pid)
             for dir = (cadr (assq pid dirs))
             for room = (- width (string-width prefix))
             for path = (if dir (miro-shorten-path dir room) "?")
             collect (cons (concat prefix (propertize path 'face 'shadow)) item))))

(defun miro-processes--read ()
  "Choose a listener by port, executable, PID or working directory."
  (let ((listeners (miro-processes--listeners)))
    (unless listeners (user-error "No local TCP listeners found for this user"))
    (let* ((pids (mapconcat (lambda (item) (number-to-string (car item))) listeners ","))
           (dirs (miro-processes--lsof "-p" pids "-d" "cwd"))
           (choices (miro-processes--choices listeners dirs))
           (choice (completing-read "Stop listener: " choices nil t nil t)))
      (or (cdr (assoc choice choices)) (user-error "No listener selected")))))

(defun miro-kill-port (&optional force)
  "Select a local TCP listener and ask before sending SIGTERM.
With a prefix argument FORCE, require explicit confirmation for SIGKILL.
Stopping a process affects all of its listening ports."
  (interactive "P")
  ;; Keep discovery and signaling on the same host even in a TRAMP buffer.
  (let ((default-directory "/"))
    (pcase-let* ((`(,pid ,name ,ports ,start) (miro-processes--read))
                 (label (format "%s (PID %d) on TCP %s" name pid
                                (mapconcat #'number-to-string ports ", ")))
                 (signal (if force 'SIGKILL 'SIGTERM)))
      (when (if force
                (let ((use-short-answers nil))
                  (yes-or-no-p (format "Force kill %s? " label)))
              (y-or-n-p (format "Stop %s? " label)))
        ;; A server can restart or change ports while the prompt is open.
        (pcase-let ((`(,id ,command ,current ,started)
                     (car (miro-processes--listeners pid))))
          (unless (and (equal id pid) (equal command name) (equal current ports)
                       (time-equal-p started start))
            (user-error "Listener changed or exited. Select it again")))
        (unless (zerop (signal-process pid signal))
          (user-error "Could not send %s to %s" signal label))
        (message "Sent %s to %s" signal label)))))

(provide 'miro-processes)
