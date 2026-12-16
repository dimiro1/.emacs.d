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

(defun miro-review-github--parse (input stack)
  "Parse INPUT into a number and optional repository for a PR or STACK."
  (cond
   ((string-match-p (rx bos (any "1-9") (* digit) eos) input)
    (list (string-to-number input)))
   ((string-match (concat (rx bos "https://" (group (+ (any alnum ".-"))) "/")
                          miro-review-github--name
                          (if stack (rx "/" (or "stack" "stacks") "/") "/pull/")
                          (rx (group (any "1-9") (* digit))
                              (opt (any "/?#") (* nonl)) eos)) input)
    (cons (string-to-number (match-string 3 input))
          (downcase (concat (match-string 1 input) "/" (match-string 2 input)))))
   (t (user-error "Expected a %s number or URL" (if stack "stack" "PR")))))

(defun miro-review-github-resolve (input &optional stack)
  "Resolve PR or STACK INPUT against configured remotes without contacting GitHub."
  (pcase-let* ((`(,number . ,repo) (miro-review-github--parse (string-trim input) stack))
               (remote (if repo
                           (seq-find (lambda (name)
                                       (equal repo (miro-review-github-remote name)))
                                     (magit-list-remotes))
                         (miro-worktree-remote)))
               (identity (and remote (miro-review-github-remote remote))))
    (unless identity (user-error "No matching GitHub remote for %s" input))
    (if stack
        (list :kind "stack" :repo identity :remote remote :stack number)
      (list :kind "pr" :repo identity :remote remote :number number
            :branch (format "review-pr-%d" number)
            :url (format "https://%s/pull/%d" identity number)))))

(defun miro-review-github-command (review)
  "Build the gh request for REVIEW, independent of the CLI default repo."
  (pcase-let* (((map :repo :number) review)
               (`(,host ,owner ,name) (split-string repo "/")))
    (list "gh" "api" "--hostname" host
          (format "repos/%s/%s/pulls/%d" owner name number))))

(defun miro-review-github-sha-p (sha)
  "Whether SHA is a full GitHub commit ID."
  (and (stringp sha) (string-match-p (rx bos (= 40 hex-digit) eos) sha)))

(defun miro-review-github--pr-state (pr)
  "Normalize the individual REST response to the stack's display states."
  (pcase (plist-get pr :state)
    ("closed" (if (eq (plist-get pr :merged) t) "MERGED" "CLOSED"))
    ("open" (if (eq (plist-get pr :draft) t) "DRAFT" "OPEN"))
    (_ (user-error "Missing or invalid PR state from GitHub"))))

(defun miro-review-github-snapshot (review response)
  "Extract a pinned snapshot from the GitHub RESPONSE for REVIEW."
  (pcase-let* ((pr (json-parse-string response :object-type 'plist))
               ((map :number :title :user :base :head) pr)
               (target (plist-get base :ref))
               (author (plist-get user :login))
               (base-id (plist-get base :sha))
               (head-id (plist-get head :sha)))
    (unless (and (equal number (plist-get review :number))
                 (stringp title) (stringp author) (stringp target)
                 (miro-review-github-sha-p base-id) (miro-review-github-sha-p head-id))
      (user-error "Invalid pull request response from GitHub"))
    (append (list :head head-id :base base-id :target target :author author :title title)
            (when (plist-get review :stack)
              (list :state (miro-review-github--pr-state pr))))))

;;;; Native GitHub stacks

(defconst miro-review-github--query
  "query($id: ID!, $after: String) {
     node(id: $id) {
       ... on PullRequestStack {
         number size
         entries(first: 100, after: $after) {
           nodes { position pullRequest {
             number title state isDraft headRefOid baseRefOid
           } }
           pageInfo { hasNextPage endCursor }
         }
       }
     }
   }")

(defun miro-review-github--entry (node)
  (pcase-let* (((map :position :pullRequest) node)
               ((map :number :title :state :isDraft :headRefOid :baseRefOid) pullRequest))
    (unless (and (natnump position) (> position 0) (natnump number) (> number 0)
                 (stringp title) (member state '("OPEN" "CLOSED" "MERGED"))
                 (memq isDraft '(t :false))
                 (miro-review-github-sha-p headRefOid)
                 (miro-review-github-sha-p baseRefOid))
      (user-error "Invalid or missing PR in GitHub stack"))
    (list :position position :number number :title title
          :state (if (and (equal state "OPEN") (eq isDraft t)) "DRAFT" state)
          :head headRefOid :base baseRefOid)))

(defun miro-review-github--order (nodes size)
  "Order NODES by GitHub position and reject partial or ambiguous lists."
  (let* ((entries (mapcar #'miro-review-github--entry nodes))
         (numbers (mapcar (lambda (entry) (plist-get entry :number)) entries)))
    (unless (= size (length entries) (length (delete-dups numbers)))
      (user-error "Incomplete stack or duplicate pull requests"))
    (setq entries (sort entries :key (lambda (pr) (plist-get pr :position))))
    (cl-loop for entry in entries for index from 1
             unless (= index (plist-get entry :position))
             do (user-error "Invalid stack positions"))
    (vconcat entries)))

(defun miro-review-github--stack-page (response stack expected)
  "Return (SIZE NODES NEXT-CURSOR) for one complete page of STACK."
  (pcase-let* (((map :data :errors) (json-parse-string response :object-type 'plist))
               ((map :number :entries :size) (plist-get data :node))
               (nodes (plist-get entries :nodes))
               ((map :hasNextPage :endCursor) (plist-get entries :pageInfo)))
    (unless (and (not errors) (equal number stack) (natnump size)
                 (or (null expected) (= size expected)) (vectorp nodes)
                 (memq hasNextPage '(t :false)))
      (user-error "Invalid or changing GitHub stack"))
    (when (eq hasNextPage t)
      (unless (and (stringp endCursor) (not (string-empty-p endCursor))
                   (> (length nodes) 0))
        (user-error "Missing GitHub stack cursor or entries")))
    (list size nodes (and (eq hasNextPage t) endCursor))))

(defun miro-review-github-stack (review run done)
  "Request stack metadata for REVIEW, then call DONE with ordered PRs.
RUN accepts a command and a callback.  Publish only after all pages validate."
  (pcase-let* (((map :repo :stack) review)
               (`(,host ,owner ,name) (split-string repo "/"))
               (api (list "gh" "api" "--hostname" host))
               (size nil) (nodes nil) (seen nil))
    (cl-labels
        ((page (id &optional cursor)
           (funcall run
                    (append api (list "graphql" "-f" (concat "query=" miro-review-github--query)
                                      "-f" (concat "id=" id))
                            (when cursor (list "-f" (concat "after=" cursor))))
                    (lambda (response) (collect-page id response))))
         (collect-page (id response)
           (pcase-let ((`(,count ,batch ,next)
                        (miro-review-github--stack-page response stack size)))
             (setq size count nodes (append batch nodes))
             (cond ((not next) (funcall done (miro-review-github--order nodes size)))
                   ((or (member next seen) (>= (length nodes) size))
                    (user-error "Invalid GitHub stack pagination"))
                   (t (push next seen) (page id next))))))
      (funcall run (append api (list (format "repos/%s/%s/stacks/%d" owner name stack)))
               (lambda (response)
                 (pcase-let (((map :number :node_id)
                              (json-parse-string response :object-type 'plist)))
                   (unless (and (equal number stack) (stringp node_id)
                                (not (string-empty-p node_id)))
                     (user-error "Invalid GitHub stack"))
                   (page node_id)))))))

(provide 'miro-review-github)
