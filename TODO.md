# Future work

## Easy

- [ ] Evaluate Evil mode for Vim-style editing in Emacs.

## Moderate

- [ ] Add a command to review and clean up obsolete local branches after
  their worktrees have been removed.
- [ ] Explore opt-in `UserPromptSubmit` hooks for [Codex](https://developers.openai.com/codex/hooks/)
  and [Claude Code](https://code.claude.com/docs/en/hooks#userpromptsubmit).
  Read the worktree's `miro-review.json` and verify the branch and HEAD
  before supplying the current PR and diff range with the next prompt.

## Hard

- [ ] Validate [stack reviews](docs/review.md#stack-reviews) on a real GitHub
  stack. Check per-PR diffs, switching, resume, refresh and cleanup.
- [ ] Explore [author mode](docs/review.md#deferred-work) for editing and
  pushing changes to your own PRs while preserving the feature branch.
- [ ] Add inline code explanations modeled on Neovim’s `:Annotate`.
  Let users choose Claude or Codex to explain a file, function, or region
  without editing the source. Show callers, callees, and entry points,
  flag uncertain links, and expand notes at point. Cache notes per worktree
  and backend, dim stale notes, and support refresh and clear.
