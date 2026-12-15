# Future work

- [ ] Add a changed-file picker like Neovim’s `Space g`. List staged,
  unstaged, and untracked files in the current Git worktree. Let users
  filter the list, preview changes, and open the selected file.
- [ ] Manage Git worktrees from Emacs using Worktrunk (`wt`).
- [ ] Configure Magit’s built-in Ediff integration for side-by-side file
  review in one frame. Start with the working copy versus the staged
  version, like Fugitive’s `:Gdiffsplit`, and support comparing revisions.
- [ ] Add a Magit and Ediff walkthrough to the README. Cover opening a
  comparison, switching to side-by-side view, focusing the control panel,
  moving between changes, resuming a session, and quitting.
- [ ] Build a review module modeled on Neovim’s `config-review` workflow.
  Support GitHub PRs and stacks in dedicated worktrees, browsing changed
  files, resuming reviews, refreshing diffs, approving the reviewed version,
  and cleaning up finished reviews.
- [ ] Add inline code explanations modeled on Neovim’s `:Annotate`.
  Let users choose Claude or Codex to explain a file, function, or region
  without editing the source. Show callers, callees, and entry points,
  flag uncertain links, and expand notes at point. Cache notes per worktree
  and backend, dim stale notes, and support refresh and clear.
- [ ] Evaluate Evil mode for Vim-style editing in Emacs.
- [ ] Add a command like Neovim’s `:KillPort` to stop a process listening
  on a TCP port. Prompt for the port if omitted, let the user choose among
  multiple listeners, and ask for confirmation before stopping the process.
