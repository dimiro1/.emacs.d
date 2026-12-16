;;; miro-review-github.el --- Resolve GitHub pull requests -*- lexical-binding: t; -*-

(require 'miro-worktree)

(defconst miro-review-github--name
  (rx (group (+ (any alnum "_-")) "/" (+ (any alnum "_.-")))))

(defun miro-review-github-remote (remote)
  "Return the normalized host/owner/repository for REMOTE, if recognized."
  (when-let* ((url (magit-get "remote" remote "url"))
              (pattern (concat (rx bos (or "git@" (seq (or "https" "ssh") "://"
                                                        (opt (+ (not (any "/@"))) "@")))
                                   (group (+ (any alnum ".-"))) (any ":/"))
                               miro-review-github--name (rx (opt "/") eos)))
              (_ (string-match pattern url)))
    (downcase (concat (match-string 1 url) "/"
                      (string-remove-suffix ".git" (match-string 2 url))))))

(defun miro-review-github--parse (input)
  "Parse INPUT into a PR number and optional repository."
  (cond
   ((string-match-p (rx bos (any "1-9") (* digit) eos) input)
    (list (string-to-number input)))
   ((string-match (concat (rx bos "https://" (group (+ (any alnum ".-"))) "/")
                          miro-review-github--name
                          (rx "/pull/" (group (any "1-9") (* digit))
                              (opt (any "/?#") (* nonl)) eos)) input)
    (cons (string-to-number (match-string 3 input))
          (downcase (concat (match-string 1 input) "/" (match-string 2 input)))))
   (t (user-error "Expected a PR number or GitHub pull request URL"))))

(defun miro-review-github-resolve (input)
  "Resolve INPUT against configured remotes without contacting GitHub."
  (pcase-let* ((`(,number . ,repo) (miro-review-github--parse (string-trim input)))
               (remote (if repo
                           (seq-find (lambda (name)
                                       (equal repo (miro-review-github-remote name)))
                                     (magit-list-remotes))
                         (miro-worktree-remote)))
               (identity (and remote (miro-review-github-remote remote))))
    (unless identity (user-error "No matching GitHub remote for %s" input))
    (list :kind "pr" :repo identity :remote remote :number number
          :branch (format "review-pr-%d" number)
          :url (format "https://%s/pull/%d" identity number))))

(defun miro-review-github-command (review)
  "Build the gh request for REVIEW, independent of the CLI default repo."
  (pcase-let* (((map :repo :number) review)
               (`(,host ,owner ,name) (split-string repo "/")))
    (list "gh" "api" "--hostname" host
          (format "repos/%s/%s/pulls/%d" owner name number))))

(defun miro-review-github-sha-p (sha)
  "Whether SHA is a full GitHub commit ID."
  (and (stringp sha) (string-match-p (rx bos (= 40 hex-digit) eos) sha)))

(defun miro-review-github-snapshot (review response)
  "Extract a pinned snapshot from the GitHub RESPONSE for REVIEW."
  (pcase-let* (((map :number :title :user :base :head)
                (json-parse-string response :object-type 'plist))
               (target (plist-get base :ref))
               (author (plist-get user :login))
               (base-id (plist-get base :sha))
               (head-id (plist-get head :sha)))
    (unless (and (equal number (plist-get review :number))
                 (stringp title) (stringp author) (stringp target)
                 (miro-review-github-sha-p base-id) (miro-review-github-sha-p head-id))
      (user-error "Invalid pull request response from GitHub"))
    (list :head head-id :base base-id :target target :author author :title title)))

(provide 'miro-review-github)
