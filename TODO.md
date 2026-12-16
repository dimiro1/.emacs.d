# Future work

## Easy

- [ ] Evaluate Evil mode for Vim-style editing in Emacs.

## Moderate

- [ ] Add a command to review and clean up obsolete local branches after
  their worktrees have been removed.

## Hard

- [ ] Try a [standalone PR review](README.md#github-pr-reviews) on a real
  multi-commit PR before adding stacks. Check the [review workflow](docs/review.md#implementation-and-verification).
- [ ] Add [stack reviews](docs/review.md#stack-milestone) with one worktree
  per stack and a local branch for each visited PR.
- [ ] Explore [author mode](docs/review.md#deferred-work) for editing and
  pushing changes to your own PRs while preserving the feature branch.
- [ ] Add inline code explanations modeled on Neovim’s `:Annotate`.
  Let users choose Claude or Codex to explain a file, function, or region
  without editing the source. Show callers, callees, and entry points,
  flag uncertain links, and expand notes at point. Cache notes per worktree
  and backend, dim stale notes, and support refresh and clear.
