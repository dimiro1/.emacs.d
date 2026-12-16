;;; miro-review-stack.el --- Stack order and cached PR snapshots -*- lexical-binding: t; -*-

(require 'miro-review-github)

;; The active PR has the same fields as a standalone review.  Keep inactive
;; snapshots separate from GitHub's list so removed PRs remain ours to clean up.
(defun miro-review-stack-find (entries number)
  "Return the PR with NUMBER in ENTRIES, if present."
  (seq-find (lambda (entry) (equal (plist-get entry :number) number)) entries))

(defun miro-review-stack--saved (review number)
  (if (equal number (plist-get review :number)) review
    (miro-review-stack-find (plist-get review :others) number)))

(defun miro-review-stack-branch (stack number)
  (format "review-stack-%d-pr-%d" stack number))

(defun miro-review-stack-select (review number)
  "Build a proposed session for NUMBER without changing REVIEW."
  (pcase-let* (((map :repo :remote :stack :entries :others) review)
               (saved (miro-review-stack--saved review number))
               (old (when (plist-get review :current)
                      (cl-loop for key in '(:number :branch :current :previous)
                               append (list key (plist-get review key))))))
    (list :kind "stack" :repo repo :remote remote :stack stack :entries entries
          :number number :branch (miro-review-stack-branch stack number)
          :url (format "https://%s/pull/%d" repo number)
          :current (plist-get saved :current) :previous (plist-get saved :previous)
          :others (vconcat (seq-remove (lambda (pr) (= number (plist-get pr :number)))
                                       (if old (cons old (append others nil)) others))))))

(defun miro-review-stack-update-entry (review snapshot)
  "Record the latest PR lookup in REVIEW without mutating saved entries."
  (let* ((entries (copy-sequence (plist-get review :entries)))
         (entry (miro-review-stack-find entries (plist-get review :number)))
         (copy (copy-sequence entry)))
    (dolist (key '(:title :state :head :base))
      (plist-put copy key (plist-get snapshot key)))
    (aset entries (1- (plist-get entry :position)) copy)
    (plist-put review :entries entries)))

(defun miro-review-stack-open-p (entry)
  (member (plist-get entry :state) '("OPEN" "DRAFT")))

(defun miro-review-stack-neighbor (review &optional backwards)
  "Find the adjacent open PR in REVIEW, optionally going BACKWARDS."
  (pcase-let* (((map :entries :number) review)
               (order (append entries nil))
               (rest (cdr (memq (miro-review-stack-find entries number)
                                (if backwards (nreverse order) order)))))
    (plist-get (seq-find #'miro-review-stack-open-p rest) :number)))

(defun miro-review-stack--updated-p (review entry)
  (when-let* ((pr (miro-review-stack--saved review (plist-get entry :number)))
              (saved (plist-get pr :current)))
    (seq-some (lambda (key) (not (equal (plist-get entry key) (plist-get saved key))))
              '(:head :base))))

(defun miro-review-stack--row (review entry width column)
  "Align the PR number and status, keeping the full title searchable."
  (pcase-let* (((map :number :state :title) entry)
               (current (equal number (plist-get review :number)))
               (label (unless (equal state "OPEN") (downcase state)))
               (updated (when (miro-review-stack--updated-p review entry) "updated"))
               (status (string-join (delq nil (list label updated)) "  "))
               (text (copy-sequence (replace-regexp-in-string "[\n\r\t]" " " title)))
               (display (truncate-string-to-width text column 0 nil "…")))
    (when (> (string-width text) column)
      (put-text-property 0 (length text) 'display display text))
    (cons (string-trim-right
           (format "%s #%s  %s%s%s" (if current "→" " ")
                   (string-pad (number-to-string number) width) text
                   (make-string (+ 2 (- column (string-width display))) ?\s) status))
          number)))

(defun miro-review-stack-rows (review &optional open-only)
  "Return aligned (TEXT . NUMBER) rows in stack order for REVIEW.
Limit to open PRs for the picker when OPEN-ONLY is non-nil."
  (let* ((entries (plist-get review :entries))
         (width (cl-loop for pr across entries
                         maximize (length (number-to-string (plist-get pr :number)))))
         (column (cl-loop for pr across entries
                          maximize (min 54 (string-width (plist-get pr :title))))))
    (cl-loop for pr across entries
             when (or (not open-only) (miro-review-stack-open-p pr))
             collect (miro-review-stack--row review pr width column))))

(defun miro-review-stack-read (review)
  "Read an open PR, keeping GitHub's order during completion."
  (let* ((rows (or (miro-review-stack-rows review t) (user-error "No open PRs")))
         (completion-extra-properties '(:display-sort-function identity
                                        :cycle-sort-function identity))
         (choice (completing-read "Stack PR: " rows nil t)))
    (or (cdr (assoc choice rows)) (user-error "Choose an open PR"))))

(defun miro-review-stack-start (review choose)
  "Return the starting PR, or nil when the stack has no open PRs."
  (pcase-let* (((map :number :entries) review)
               (saved (miro-review-stack-find entries number))
               (first (seq-find #'miro-review-stack-open-p entries)))
    (when first
      (cond (choose (miro-review-stack-read review))
            ((not number) (plist-get first :number))
            ((miro-review-stack-open-p saved) number)
            (t (or (miro-review-stack-neighbor review)
                   (miro-review-stack-read review)))))))

(provide 'miro-review-stack)
