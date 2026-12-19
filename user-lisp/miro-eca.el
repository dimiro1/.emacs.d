;;; miro-eca.el --- ECA chat settings -*- lexical-binding: t; -*-

(use-package eca
  :bind ("C-c A" . eca)
  :custom
  ;; Keep each review checkout's chat and context separate.
  (eca-worktree-mode 'isolated))

(provide 'miro-eca)
