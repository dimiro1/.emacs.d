# Reviewing GitHub pull requests in Emacs

**Status** — [Standalone PR reviews](../README.md#github-pr-reviews) are
implemented. Validate them on a real PR before adding stacks. Stack
commands, keys and session fields below are planned.

## The review loop

1. From any checkout of the repository, press `C-c r p` and enter a PR
   number or paste its GitHub URL.
2. Emacs creates a sibling worktree at the exact PR head and opens the full
   change in Magit. The checkout is clean. The original project stays open.
3. Use `M-g i` to find a changed file, `j` to jump between its summary and
   patch, and `e` to compare a modified file side by side. Use `C-j` to
   explore the working copy with Eglot or `RET` to read a revision.
4. Return to the PR diff with `C-c r d`. Use `C-x g` to see review details
   alongside any local experiments. Run tests or an external agent in the
   review directory.
5. Open the PR in the browser to comment, request changes or approve.
   All review decisions stay on GitHub.
6. Switch projects to pause. Resume later, refresh to inspect new commits,
   or finish to remove the local review environment.

The worktree is an ordinary `project.el` project. Keep Emacs's normal buffer
and window behavior. Reuse [Magit and Ediff](../README.md#reviewing-commits-and-pull-requests)
for file selection, navigation and comparison.

## Commands

`C-c r` opens a context-sensitive Transient. Every action is also an
interactive command available through `M-x`. Hide stack actions until the
stack milestone and only offer session actions where they apply.

| Key after `C-c r` | Command | Purpose |
| --- | --- | --- |
| `p` | `miro-review-pr` | Start or resume a standalone PR |
| `s` | `miro-review-stack` | Open a stack by ID, optionally at a specific PR |
| `r` | `miro-review-resume` | Pick an existing review in this repository |
| `d` | `miro-review-diff` | Show the full PR diff |
| `i` | `miro-review-diff-since-refresh` | Compare the previous and current heads |
| `f` | `miro-review-refresh` | Fetch the current PR and update its snapshot |
| `o` | `miro-review-open` | Open the current PR on GitHub |
| `n` / `b` | `miro-review-stack-next` / `miro-review-stack-previous` | Move within the stack |
| `x` | `miro-review-finish` | Confirm local cleanup |

## Session identity and checkout

A session belongs to a GitHub repository and is identified by its kind and
number. A PR and a stack with the same number are separate sessions.

| Session | Sibling directory | Checked-out local branch |
| --- | --- | --- |
| PR #123 | `api.review-pr-123/` | `review-pr-123` |
| Stack #42 at PR #123 | `api.review-stack-42/` | `review-stack-42-pr-123` |
| Same stack at PR #124 | `api.review-stack-42/` | `review-stack-42-pr-124` |

For numeric input, follow [the existing remote selection](../user-lisp/miro-worktree.el).
Prefer Magit's primary remote (`magit.primaryRemote`, then `upstream`, then
`origin`), use a sole remaining remote or prompt when ambiguous. A PR URL
must match a configured remote by host, owner and repository. Use that
repository for both GitHub queries and Git fetches. Save the identity so
changing the default remote cannot redirect an existing review.

Use Git and authenticated `gh`. Call `miro-worktree-add` to create a local
review branch at the verified PR head SHA without configuring an upstream.
Leave the index and working files at that revision. Never take over an
existing branch or directory based on its name. Reuse a matching, verified
session.

## What the reviewer sees

Add a small review section to Magit status with the PR number, title,
author, target and a link to the full range diff. Keep Magit's staged,
unstaged and untracked sections for local edits. Status refreshes read
local metadata only.

Each snapshot records the target branch, base SHA, head SHA and their
merge-base SHA. Use the actual target of each PR, including in stacks.

| View | Comparison |
| --- | --- |
| Full PR in Magit | Saved merge base to saved head |
| Since refresh | Previous head to current head of the same PR |
| File gutter | Saved merge base to the working file |
| Local changes in Magit status | Normal Git status against the checked-out head |

Set `diff-hl-reference-revision` only in the review worktree's file buffers.
Update existing buffers after refresh or navigation, and apply it to newly
opened files. `C-x v [` and `C-x v ]` visit changes. Local edits also appear
in the gutter. The pinned Magit range stays stable as files change.

## Persistence and resume

Store `miro-review.json` in the worktree's own Git administrative directory.
Ask Git for that directory with `git rev-parse --absolute-git-dir` from the
checkout. Discover sessions through Git's registered worktrees. Both the
review picker and `C-c w w` use the same session data.

| Scope | Saved data |
| --- | --- |
| Session | Repository identity, remote, kind, ID, current PR and owned branches |
| Each visited PR | Number, URL, title, author, branch, current and previous snapshots |
| Stack | Ordered entries, open or closed state, visits and last position |

Validate the registered checkout, repository, branch and expected head
before changing anything. Treat missing or inconsistent metadata as a
recovery case. A matching filename alone never authorizes deletion.

Reopening a review uses its saved snapshot, even offline. Keep the Git
objects for both comparisons reachable under `refs/miro-review/<branch>/<sha>`.
These references are shared across worktrees so garbage collection in the
primary checkout preserves the previous head after a force push.

## Refresh and failure handling

- Run `gh` requests and `git fetch` asynchronously with progress in the
  echo area. Keep local Git operations synchronous. Allow one operation
  per session at a time.
- Resolve and fetch the exact head and base, verify the objects and compute
  their merge base before changing the checkout. Recheck local state after
  network operations. A failed fetch leaves the last usable review intact.
- Protect unsaved buffers and local changes. If an external agent changes
  the checkout during a fetch, stop before overwriting its work.
- Keep the current and previous snapshots per PR. A refresh with identical
  revisions preserves the last meaningful comparison. A target change can
  change the full diff even if the head stays the same.
- When the old head is no longer an ancestor of the new one, warn about
  rewritten history and open the full diff. The head-to-head comparison
  remains available explicitly and may include upstream changes.
- Prepare a temporary JSON file in the Git directory before switching commits.
  Verify the checkout, then rename the file atomically. On failure, inspect
  the reported worktree and pending file. Check its branch and head against
  Git before using it to recover the session.

## Finish

Ordinary finish confirms removal of the review worktree and only the
branches and snapshot references created for that session. For a stack,
this includes every visited PR. Finishing never changes anything on GitHub.

Reuse [worktree removal safeguards](../README.md#git-worktrees). Block
ordinary cleanup on staged, unstaged or untracked changes and unexpected
local commits, including on inactive stack branches. With `C-u`, show what
would be discarded and require explicit confirmation. Warn about ignored
files and external processes. Never discard unsaved buffers, bypass
ownership checks or delete branches used by another checkout.

Recheck the approved state immediately before removal. If worktree removal
fails, keep its branches. Report any remaining resources if cleanup only
partly succeeds. General worktree removal normally keeps branches, so direct
review users to the finish command for complete cleanup.

## Stack milestone

Keep **one directory and one Emacs project for the entire stack**. Switch
local branches in place so Codex or Claude can stay in that directory.
Create each branch and fetch its PR on first visit. Returning to a visited
PR restores its snapshot until the reviewer explicitly refreshes it.

- Start at the requested open PR, the saved position or the first open PR.
  Follow GitHub's order, skip closed and merged entries and stop at either end.
- On resume or explicit refresh, update stack membership and ordering.
  Use the saved order offline. Refreshing the list alone never replaces
  reviewed code. Offline navigation requires a previously fetched snapshot.
- Show a collapsible stack section in Magit status. Mark current, visited
  and unvisited entries. Visits imply no approval. Press `RET` to jump.
- Before switching, require a clean worktree and no unsaved file buffers
  in that project. Leave stashing and discarding to the user. Update the
  saved position, Magit and gutters only after a successful switch.

## Implementation and verification

| Module | Responsibility |
| --- | --- |
| `miro-review.el` | Interactive commands, Transient, session lifecycle and persistence |
| `miro-review-github.el` | Repository resolution, asynchronous GitHub queries and stack metadata |
| `miro-review-git.el` | Fetches, worktrees, branches, snapshot comparisons and cleanup |
| `miro-review-magit.el` | Status sections, range diffs and review-local gutters |

Use the existing `use-package` conventions. Share worktree operations through
small public functions. Extract state or stack modules only as complexity grows.

1. **Standalone PRs.** Implement start, review, resume, refresh, open and finish.
   Use temporary Git repositories and stub GitHub responses in ERT. Cover
   URL and remote selection, fork PRs, collisions, offline resume, failed
   fetches, concurrent edits, rebases, changed targets and cleanup safeguards.
   Run `make check` and `make test` locally. Keep the tests offline so the
   existing CI workflow can run them without GitHub credentials.
2. **Real review.** Try a multi-commit PR. Compare the file list with
   GitHub, navigate with Ediff and Eglot, restart Emacs, resume and finish.
   Verify the original checkout and unrelated branches remain untouched.
3. **Stacks.** Test branch switching in a single directory, per-PR bases,
   cached visits, ordering changes, dirty buffers, navigation boundaries
   and cleanup across branches.

### Implementation details to settle

- Decide what to show when a saved PR has left its stack or the last
  open PR has merged. Refreshing metadata should preserve local work.

## Deferred work

Treat the user's own PRs like any other review for now. A future author
mode could work on the actual feature branch, support pushing changes and
keep that branch on finish. Keep author-owned branches outside review cleanup.
