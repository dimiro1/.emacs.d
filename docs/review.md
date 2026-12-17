# Reviewing GitHub pull requests in Emacs

See [PR reviews](../README.md#github-pr-reviews) for the commands and
[stacked pull requests](../README.md#stacked-pull-requests) for navigation.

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
interactive command available through `M-x`. Stack navigation appears
only inside a stack review.

| Key after `C-c r` | Command | Purpose |
| --- | --- | --- |
| `p` | `miro-review-pr` | Start or resume a standalone PR |
| `s` | `miro-review-stack` | Start or resume by stack ID or URL. Use `C-u C-c r s` to choose a PR |
| `r` | `miro-review-resume` | Pick an existing review in this repository |
| `d` | `miro-review-diff` | Show the full PR diff |
| `i` | `miro-review-diff-since-refresh` | Compare the previous and current heads |
| `f` | `miro-review-refresh` | Fetch the current PR and update its snapshot |
| `o` | `miro-review-open` | Open the current PR on GitHub |
| `n` / `b` | `miro-review-stack-next` / `miro-review-stack-previous` | Move within the stack |
| `j` | `miro-review-stack-jump` | Choose an open PR in the current stack |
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
| Stack | Ordered entries, GitHub state, upstream revisions and last PR number |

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
- Rotate the previous snapshot only when the PR head changes. A new base
  updates the full diff and gutters without replacing the previous head.
- Keep existing snapshots pinned until the checkout succeeds. Only then
  pin the new revisions and publish the session. A refused checkout leaves
  no new references for cleanup.
- When the old head is no longer an ancestor of the new one, warn about
  rewritten history and open the full diff. The head-to-head comparison
  remains available explicitly and may include upstream changes.
- Prepare a temporary JSON file in the Git directory before switching commits.
  Verify the checkout, then rename the file atomically. On failure, inspect
  the reported worktree and pending file. Check its branch and head against
  Git before using it to recover the session.

## Agent review notices

`C-c r a` opens the experimental agent hooks menu from any checkout.
Press `i` and choose `codex` or `claude` to register the shared Python 3
helper in that client's user settings. Press `s` to see the settings paths
and registration status, or `r` to remove a registration. In Codex,
review and trust the command with `/hooks`. See the
[Codex hook reference](https://developers.openai.com/codex/hooks/) and
[Claude Code hook reference](https://code.claude.com/docs/en/hooks#userpromptsubmit).

1. Start the agent in a review worktree. On the first submitted prompt,
   the hook supplies the verified PR URL, local branch, HEAD and a
   `git diff --no-relative <merge-base>..<head>` command for the same range shown in Magit.
2. Submit another prompt in the same session. The hook stays silent.
3. Switch PRs in Emacs with `C-c r n` or `C-c r j`. On the next prompt
   the hook reports the previous and current PR and the new range. A
   refresh that changes either end of the range also triggers one notice.

If you switch branches manually, detach HEAD or make a local commit, the
next prompt in a session that saw this review gets one pause notice with
the actual checkout and HEAD. The old PR range is omitted. When the checkout
matches again, the next prompt receives the verified context, even for the
same PR and range. A session starting in a paused review stays quiet
until the checkout matches. Missing metadata also produces no hook output.

An in-progress turn gets no notification at switch time.
`C-c r a p` previews the checkout and review status without consuming a notice.
The helper remembers its last emitted worktree, PR and range per client
and session in `$XDG_CACHE_HOME/miro-review/prompt-context.sqlite3`
(default `~/.cache/miro-review/`). It records no prompt text. A new
session gets its own first notice.

To undo the experiment, use `C-c r a r` once for each registered client
before reverting the Emacs changes. The client registrations live outside
this repository.

## Finish

Ordinary finish confirms removal of the review worktree and only the
branches and snapshot references created for that session. For a stack,
this includes every visited PR. Finishing never changes anything on GitHub.

If external processes are using the review directory, `C-c r x` lists
their names, PIDs and working directories. Press `RET` or `k` to keep
the worktree, `l` to leave the processes running and continue to the
removal confirmation, or `s` to choose processes. Move with the arrow
keys or `C-n` and `C-p`. Press `RET` or `SPC` on a row to move it
between **Available** and **Selected to stop**. Typing does not filter the list.
Choose **Stop selected** to review the marked processes. Confirming
sends SIGTERM immediately, even if you later cancel worktree removal.
Emacs checks each process's identity and directory again before signaling
it, then shows any processes still using the worktree.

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

## Stack reviews

Resolve the stack number through [GitHub REST](https://docs.github.com/en/rest/pulls/stacks).
Use the returned node ID to read every page of
[stack entries](https://docs.github.com/en/graphql/reference/pulls#pullrequeststackentry).
Order PRs by position and reject incomplete or ambiguous results.
The saved session keeps the active PR at the top level, the last known
GitHub order in `entries` and inactive snapshots in `others`.

Keep **one directory and one Emacs project for the entire stack**. Switch
local branches in place so Codex or Claude can stay in that directory.
Create each branch and fetch its PR on first visit. Returning to a visited
PR restores its snapshot until the reviewer explicitly refreshes it.

- Start at the first open PR or resume at the saved PR by number. Use the
  same Vertico picker for an explicit start (`C-u C-c r s`) and jumps
  (`C-c r j`). Both list open PRs in GitHub's stack order.
- On resume, advance to the next open PR if the saved PR closed or merged.
  Show the picker if only earlier PRs remain open or the saved PR left
  the stack. If none remain open, offer to finish. Keep all visited
  snapshots until cleanup.
- Next and previous skip closed and merged PRs and stop at either end.
  Use the saved order offline. If fetching an unvisited PR fails, report
  the error and stay on the current PR. Cached PRs remain available.
- On resume or explicit refresh, update stack membership, order and GitHub
  state. Mark a saved PR as updated if its upstream head or base SHA changed.
  Only explicit refresh updates the current snapshot. If the current PR
  closed or merged, keep its snapshot and show its new state without switching.
- Show a collapsible stack section in Magit status with aligned PR numbers,
  titles and state indicators (draft, merged, closed, updated). Mark the
  current PR. Leave review progress to GitHub. Press `RET` to jump to an
  open PR and `TAB` to toggle the section.
- Before switching, require a clean worktree and no unsaved file buffers
  in that project. Leave stashing and discarding to the user. Warn about
  external processes only on removal. Update the saved position, Magit
  and gutters only after a successful switch.
- After switching, refresh unmodified file buffers in the review worktree
  whose contents changed on disk. Close an unmodified buffer only if the
  switch removed its file. Preserve other buffers and the window layout
  where possible. Recheck each buffer for edits before refreshing or closing it.

## Implementation and verification

| Module | Responsibility |
| --- | --- |
| `miro-review.el` | Interactive commands, Transient, session lifecycle and persistence |
| `miro-review-stack.el` | Navigation, per-PR snapshot selection and stack rows |
| `miro-review-github.el` | Repository resolution, asynchronous GitHub queries and stack metadata |
| `miro-review-git.el` | Fetches, worktrees, branches, snapshot comparisons and cleanup |
| `miro-review-magit.el` | Status sections, range diffs and review-local gutters |

Use the existing `use-package` conventions. Share worktree operations through
small public functions.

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
   and cleanup across branches. Switch back from a PR that added one file
   and changed another. Verify that the added file's buffer closes, the
   changed file reloads in place and buffers in other worktrees stay intact.
   Check that failed switches leave buffers alone.

## Deferred work

Treat the user's own PRs like any other review for now. A future author
mode could work on the actual feature branch, support pushing changes and
keep that branch on finish. Keep author-owned branches outside review cleanup.
