;;; miro-review-test-helpers.el --- Disposable PR fixtures -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'miro-review)
(require 'miro-test-helpers (locate-user-emacs-file "tests/miro-test-helpers"))

(defun miro-review-test-response (base head &optional number state)
  (json-serialize
   (list :number (or number 42) :state (if state "closed" "open") :merged (if (eq state 'merged) t :false)
         :title "Review café" :user '(:login "alice")
         :base (list :sha base :ref "main")
         :head (list :sha head :repo '(:full_name "fork/api")))))

(defun miro-review-test-wait ()
  (with-timeout (10 (ert-fail "Review operation timed out"))
    (while miro-review--pending (accept-process-output nil 0.05))))

(defun miro-review-test-commit (source text &optional file)
  (let ((default-directory source))
    (write-region text nil (or file "file.txt") nil 'silent)
    (when file (miro-worktree--git "add" "--" file))
    (miro-worktree--git "commit" "-qam" text)
    (magit-rev-parse "HEAD")))

(defun miro-review-test-assert-diff (root from head)
  "Check the visible Magit comparison and its project, independently of point."
  (with-current-buffer (window-buffer)
    (should (derived-mode-p 'magit-diff-mode))
    (should (equal default-directory root))
    (should (file-equal-p (project-root (project-current)) root))
    (should (equal magit-buffer-diff-range (concat from ".." head)))))

(defun miro-review-test-start ()
  "Open the fixture PR and fail immediately if its setup failed."
  (miro-review-pr "42")
  (miro-review-test-wait)
  (with-current-buffer (window-buffer)
    (should (derived-mode-p 'magit-diff-mode))))

(defmacro miro-review-test-with-remote (&rest body)
  "Run BODY with a real local remote and an offline gh executable."
  (declare (indent 0))
  `(miro-test-with-repository
     (let* ((main default-directory)
            (source (expand-file-name "source/" parent))
            (root (expand-file-name "api.review-pr-42/" parent))
            (base (magit-rev-parse "HEAD"))
            (exec-path (cons parent exec-path))
            (gh (expand-file-name "gh" parent))
            (miro-review--pending nil))
       (miro-worktree--git "clone" "-q" "." source)
       (miro-worktree--git "-C" source "config" "user.name" "Reviewer")
       (miro-worktree--git "-C" source "config" "user.email" "test@example.org")
       (miro-worktree--git "remote" "add" "origin" "git@github.com:team/api.git")
       (miro-worktree--git "config" (concat "url." source ".insteadOf")
                           "git@github.com:team/api.git")
       (write-region (concat "#!/bin/sh\n"
                             "test \"$1 $2 $3\" = 'api --hostname github.com' || exit 3\n"
                             "case \"$4\" in\n"
                             "  repos/team/api/pulls/42) printf '%s' \"$MIRO_PR\" ;;\n"
                             "  repos/team/api/pulls/43) printf '%s' \"$MIRO_PR_43\" ;;\n"
                             "  repos/team/api/stacks/42) echo '{\"number\":42,\"node_id\":\"S_42\"}' ;;\n"
                             "  graphql) test \"$7 $8\" = '-f id=S_42' || exit 4\n"
                             "    case \"$5:$6\" in '-f:query='*PullRequestStack*position*) ;; *) exit 5 ;; esac\n"
                             "    case \"$#\" in\n"
                             "      8) printf '%s' \"$MIRO_FIRST\" ;;\n"
                             "      10) test \"$9 ${10}\" = '-f after=more' || exit 6\n"
                             "          printf '%s' \"$MIRO_LAST\" ;;\n"
                             "      *) exit 7 ;; esac ;;\n"
                             "  *) exit 3 ;;\nesac\n") nil gh nil 'silent)
       (set-file-modes gh #o755)
       (let ((head (miro-review-test-commit source "new code\n")))
         (setenv "MIRO_PR" (miro-review-test-response base head))
         (save-window-excursion
           (unwind-protect
               (cl-letf (((symbol-function 'miro-worktree--external) (lambda (_) nil)))
                 ,@body)
             (dolist (buffer (buffer-list))
               (with-current-buffer buffer
                 (when (and default-directory (string-prefix-p parent default-directory)
                            (or buffer-file-name (derived-mode-p 'magit-mode)))
                   (set-buffer-modified-p nil)
                   (kill-buffer buffer))))))))))

(provide 'miro-review-test-helpers)
