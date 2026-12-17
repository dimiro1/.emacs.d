# Emacs for development and review

A small Emacs 31+ configuration for editing code and reviewing changes made by
external tools. Start with [init.el](init.el). Each `require` loads one module
from [user-lisp/](user-lisp/), which Emacs discovers and compiles at startup.

## First run

Use an Emacs build with tree-sitter and dynamic modules. Have Git, Make, curl,
GnuPG and a C/C++ toolchain on your PATH. From this directory, run

```sh
make bootstrap
```

This installs missing Emacs packages, compiles the grammar revisions chosen
by Emacs, downloads the matching native Parinfer module, reports missing tools
and runs the offline checks. Run it again after changing Emacs versions or
adding a dependency. Normal startup does not fetch packages or grammars.
Use `M-x list-packages` for manual package upgrades.

Start Emacs graphically or with `emacs -nw`. For a persistent session, run
`emacs --daemon` once and connect with `emacsclient -c` or `emacsclient -t`.

Graphical frames use IosevkaMiro Regular at 15 pt. On a new machine, install
the [Normal width fonts](fonts/IosevkaMiro/Normal/) before starting Emacs.
On macOS, copy the TTF files into `~/Library/Fonts/`. The
[font directory](fonts/IosevkaMiro/) also includes the Extended width,
the custom build plan and the SIL Open Font License.
Terminal sessions use the terminal emulator's font.

On macOS, graphical and daemon sessions import PATH, MANPATH and SDKROOT from
the shell. Restart an existing daemon after changing the configuration.

## Themes

Emacs starts with Redshift Midnight. Use `C-c t t` to toggle between
Midnight and Dawn, or customize `miro-theme-pair` to choose another pair.
`C-c t s` previews installed themes through Consult, including Redshift,
Paper, Daylight and the Ef themes. Press `RET` to keep one or `C-g` to cancel.

### MiniScheme

Use `C-c t s` to try `minischeme-dark` or `minischeme-light`. Both use the
original [MiniScheme v0.19.0 palettes](https://github.com/nvim-mini/mini.nvim/blob/v0.19.0/colors/minischeme.lua),
including the muted line numbers, with Modus providing Emacs package faces.
Local blue tints distinguish text selections, selected Magit entries and
the current completion candidate from the current line.
The startup theme and `C-c t t` pair stay unchanged.

While MiniScheme is active, extra Tree-sitter rules in Go, Python, JavaScript,
TypeScript and TSX distinguish imports, returns and parameters. Switching
away or canceling a preview removes the rules.

### Redshift

Edit [redshift-palettes.json](themes/redshift-palettes.json) to change colors.
The `dark` and `light` sections supply shared colors. A named variant can
override any of them. Use `C-c t p` to compare all five variants on the
same code, annotations and diff, followed by swatches and hex values.
Save the JSON and press `g` in the preview to refresh it. Press `q` to close.
Reload the active theme with `M-x load-theme` to apply the saved colors.

Redshift uses Modus for package faces. Tree-sitter level 4 provides syntax
highlighting and Eglot adds semantic colors when the server supports them.
Declarations use bold. Customize `redshift-italics` to change the styling of
comments, documentation and parameters, then reload the theme.

`make check` validates the palettes and checks contrast. Ordinary text needs
4.5:1 on the main editor surfaces. Punctuation, line numbers and stale
annotations need 3:1. Decorative guides are exempt.

## Reviewing external changes

Press `C-x g` to open Magit status. Check **Untracked files** for new files,
then press `d w` to review staged and unstaged changes together against HEAD.
In the diff buffer, use `M-g i` to filter changed filenames with Consult
and jump to a file's diff.

| Key in a Magit diff | Action |
| --- | --- |
| `j` | Jump between a file in the summary and its diff |
| `TAB` | Expand or collapse the file or hunk at point |
| `n` / `p` | Move to the next or previous section |
| `M-n` / `M-p` | Move between files from a file heading, or between hunks within a file |
| `SPC` / `DEL` | Scroll forward or backward |
| `C-j` | Open the working copy at the corresponding line |
| `g` / `q` | Refresh the diff or quit the diff window |

Magit highlights syntax and word-level changes as you move into each hunk.
Visited hunks stay highlighted until the buffer refreshes.

To follow ongoing edits, leave Magit status visible beside the file you are
reviewing. A timer checks every three seconds after at least three seconds of
idle time. It refreshes local status buffers, including external staging and
commits. A selection, minibuffer prompt, transient menu or active Magit
process pauses the refresh. Press `g` for an immediate refresh.

Emacs watches files and also polls for missed events. Unmodified buffers
reload and Dired follows directory changes. Unsaved buffers keep your edits.
Use `M-x diff-buffer-with-file` to compare them with the version on disk
before deciding which changes to keep.

`diff-hl` shows uncommitted changes against HEAD in the fringe or terminal
margin. Use `C-x v [` and `C-x v ]` to visit hunks. When an agent commits,
review the commit from Magit's log. In a PR review checkout the gutter uses
the PR's merge base instead.

### Reviewing commits and pull requests

From `C-x g`, press `l l` for the current branch's log and `RET` on a
commit to see what it changed. To compare a branch manually, check it out
and press `d r` in Magit status. Enter `origin/main...HEAD` if the PR targets
`main` on `origin`. The three dots start the diff at the common ancestor.
For a stacked PR, use the branch it targets in place of `origin/main`.

Use `M-g i` to find a changed file, then `j` to jump between the summary
and the patch. Press `C-j` to explore the working copy with project tools
or `RET` to visit the version in the diff. Local edits show up separately
in `C-x g`. Press `?` in Magit to explore the available commands.

### Comparing a file side by side

In a commit or range diff, put point on a modified file or hunk and press
`e` (equivalent to `E E`). Ediff shows the earlier version on the left and
the later version on the right. For a new or deleted file, use `RET` to read
the available version. Magit may ask for another file if one side is missing.

For local changes, start from Magit status and choose a comparison.

| Key | Left | Right |
| --- | --- | --- |
| `E u` | Index (staged version) | Working copy |
| `E i` | HEAD | Index |
| `E w` | HEAD | Working copy |

Use the **Ediff Control Panel** below the two files. If focus is in a
file, press `C-x o` until you reach the panel. Press `n` and `p` to move
between differences, `|` to switch the split direction, and `q` to quit
and restore the Magit windows. To pause, press `z`. Resume with
`M-x ediff-show-registry` and `RET` on the session.

## GitHub PR reviews

Install GitHub CLI and sign in with `gh auth login`. In a local checkout,
press `C-c r p` and enter a PR number or paste its GitHub URL. Numbers use
Magit's primary remote. A URL must match a configured remote.

Emacs fetches the PR in the background. For PR #42 in `api`, it creates
`api.review-pr-42/` on a local branch named `review-pr-42` and opens the full
diff in Magit. Use `M-g i` to find a file, `e` to compare revisions and
`C-j` to explore source. The gutter includes both PR and local changes.
`C-x g` shows local changes separately. Press `RET` on the review section
to return to the saved diff.

| Key | Action |
| --- | --- |
| `C-c r p` | Start or reopen a standalone PR |
| `C-c r s` | Start or resume a GitHub stack by number or URL |
| `C-u C-c r s` | Choose a starting PR from the stack |
| `C-c r n` / `C-c r b` | Next / previous open PR |
| `C-c r j` | Jump to an open PR in this stack |
| `C-c r r` | Resume a saved review in this repository, even offline |
| `C-c r d` | Show the full PR diff |
| `C-c r f` | Refresh the current review from GitHub |
| `C-c r i` | Compare the previous and current PR heads after a refresh |
| `C-c r a` | Install, inspect or preview [experimental agent review notices](docs/review.md#agent-review-notices) |
| `C-c r o` | Open GitHub to comment, request changes or approve |
| `C-c r x` | Finish and remove the local review after confirmation |

Switch projects to pause. Refresh requires a clean checkout and saved
buffers. `C-c r i` compares the last two distinct PR heads. If only the
base changes, the full diff updates and the incremental comparison stays
available. After a rebase, that comparison can include upstream changes.

If another tool switches the branch or moves its tip, Magit status shows
the expected branch and commit. Review commands pause and the gutters
return to ordinary Git changes. Restore the expected checkout to resume.

Use **Finish** for reviews. It removes the worktree, its review branches and
saved revisions, including ignored files in the checkout. General worktree
removal leaves branches and review references behind. To discard local
changes or unexpected commits, use `C-u M-x miro-review-finish` and confirm.
Save or discard unsaved buffer edits first.

### Stacked pull requests

Use `C-c r s` with a native GitHub stack number or URL. Stack #42 in
`api` uses one project, `api.review-stack-42/`. Emacs creates a local
branch for each PR on first visit. Your terminal can stay in this
directory. Let active agents finish before switching PRs.

Open Magit status with `C-x g`. Press `TAB` to fold the stack or `RET`
on an open PR to switch to it. Save buffers and commit or stash local
changes first. Emacs reloads changed files and closes buffers for files
removed by the switch. Each diff uses that PR's own merge base.

Resuming checks the stack order and flags upstream changes as `updated`.
Use `C-c r f` to refresh the current PR. Other PRs keep their saved
snapshots. Offline, use `C-c r j` to revisit a previously fetched PR.
If GitHub reports that a PR closed or merged on your first visit, Emacs
updates the list and keeps your current checkout.
Finishing removes the entire stack review, including branches for PRs
that have since left the stack. Standalone reviews stay separate.

## Git worktrees

Each local checkout is an Emacs project. The mode line shows the project
name alongside the Git branch for tracked files. Switching opens the usual
`C-x p p` menu for that directory. Press `f` to find a file. Existing
buffers stay open, so you can compare files across worktrees.

| Key | Command | With `C-u` |
| --- | --- | --- |
| `C-c w w` | Switch worktrees | Same picker |
| `C-c w c` | Create a branch and worktree | Choose a starting revision and directory without fetching |
| `C-c w b` | Check out an existing branch | Choose the directory for a new checkout |
| `C-c w d` | Remove a worktree and keep its branch | Allow discarding Git changes after confirmation |

Filter the picker by branch or path. The current checkout has a `*`.
As Git finishes each row, `+` and `-` show tracked line changes against
HEAD, `?` counts untracked files, and `↑` and `↓` count commits ahead of
and behind the local default branch. A dash means a count is unavailable.

Creating `feature/login` from any checkout of `~/dev/api` suggests
`~/dev/api.feature-login`. Creation fetches the default branch from
Magit's primary remote (`magit.primaryRemote`, then `upstream`, then
`origin`) without moving local branches. If fetching fails, Emacs asks
before using a cached revision. Repositories without a remote use their
local default branch. Existing branch completion uses local Git data.
Fetch in Magit to discover new remote branches.

Removal needs `lsof` to warn about external processes working in the
directory. Save or discard unsaved file edits and stop active Emacs jobs
first, even with `C-u`. **Git deletes ignored files too**, including
local `.env` files. After successful removal, Emacs closes the checkout's
unmodified file buffers and forgets the project. Removing the current
checkout opens project dispatch for the primary worktree.

## Language tools

Install the tools you use separately. Run `make doctor` to check availability.
Eglot starts asynchronously for local source files in recognized projects
when the corresponding server is available. Use `M-x eglot` for individual
files. The server shuts down when its last managed buffer closes.

| Files | Language server | Save behavior |
| --- | --- | --- |
| Go | `gopls` | Organize imports and format with gofumpt through Eglot |
| Python | `pyright-langserver` | Manual by default, with optional Black or Ruff |
| JS, JSX, TS, TSX | `typescript-language-server` | Manual by default, with optional Prettier or Biome |
| Markdown | None | Manual formatting |
| Lisp | None | Parinfer Smart mode with local electric pairing disabled |

Install Go and Node.js as needed, then choose the corresponding servers.

```sh
go install golang.org/x/tools/gopls@latest
npm install --global pyright typescript-language-server typescript@6
```

Consult project searches also need `rg` (ripgrep). Emacs 32 uses its built-in
Markdown mode and Emacs 31 uses `markdown-mode`. Built-in EditorConfig reads
project preferences. Code buffers trim whitespace on edited lines by default.
A formatter failure rolls back partial formatting and lets the save continue.

### Project settings

Pyright uses the project's `.venv/bin/python` when it is executable.
Otherwise Pyright chooses its interpreter. Explicit directory-local
`eglot-workspace-configuration` settings take precedence.

Only Go organizes imports and formats on save by default. Python, JavaScript
and TypeScript leave that to the project. To opt in to formatting, add the
settings you want to the project's `.dir-locals.el` and reopen the files.

```elisp
((nil . ((miro-python-formatter . black)
         (miro-js-ts-formatter . biome))))
```

Python accepts `black` or `ruff` and prefers `.venv/bin/` over PATH. JS and TS
accept `prettier` or `biome` from `node_modules/.bin/`. Use `nil` or omit a
setting to leave formatting off. Enable these tools only in trusted projects.

## Stopping a local server

Run `M-x miro-kill-port` and type a port, process name, PID or part of a
working directory. The picker also matches directory names hidden by the
ellipsis. Each row represents one process and lists all its listening TCP
ports. Use the directory to distinguish worktrees running
the same server. The command needs `lsof` on PATH and shows only processes
owned by your user, excluding the current Emacs process.

Press `RET` to select a process, then `y` to request a graceful shutdown
with `SIGTERM`. If it stays running, use `C-u M-x miro-kill-port` and type
`yes` to send `SIGKILL`. Both actions affect the whole process. If the
listener changes before confirmation, run the command again.

## Everyday keys

| Key | Action |
| --- | --- |
| `C-x p` | Project commands |
| `C-c w` | Git worktrees |
| `C-c r` | GitHub PR reviews |
| `C-x b` / `M-y` | Switch buffers / browse the kill ring |
| `C-s` / `M-s l` | Incremental search / search buffer lines |
| `C-:` / `C-;` | Jump to visible text across windows with Avy |
| `C-x p g` / `M-s r` | Search with Consult and ripgrep (`rg`) from the project root |
| `C-x p b` | Browse project buffers and recent files with Consult |
| `M-g g` / `M-g i` | Go to a line / jump to a symbol |
| `M-.` / `M-?` / `M-,` | Definition / references / return |
| `C-c t t` | Toggle the preferred dark and light themes |
| `C-c t s` | Choose a theme with live preview |
| `C-c t p` | Compare Redshift palettes |

For Avy, type a few characters, pause and press the label at your target.
The labels use the Colemak-DH home row.

Use space-separated search terms in any order in the minibuffer. Corfu
suggests completions after two characters in programming modes. Elsewhere,
use `C-M-i` to request completion. TAB indents or completes, `C-n` and `C-p`
move through candidates, and RET accepts an explicit selection or inserts
a newline. Pause on a prefix to see available commands with Which Key.

## Maintaining the setup

| Module | Responsibility |
| --- | --- |
| [miro-system](user-lisp/miro-system.el) | Local state, backups and shell environment |
| [miro-utils](user-lisp/miro-utils.el) | Shared display helpers |
| [miro-processes](user-lisp/miro-processes.el) | Find and stop local TCP listeners |
| [miro-defaults](user-lisp/miro-defaults.el) | Editing, file refresh, EditorConfig and whitespace |
| [miro-appearance](user-lisp/miro-appearance.el) | Redshift themes, fonts and padding |
| [miro-completion](user-lisp/miro-completion.el) | Minibuffer, Corfu and Consult bindings |
| [miro-project](user-lisp/miro-project.el) | Project settings, switch menu and executable lookup |
| [miro-language-tools](user-lisp/miro-language-tools.el) | Eglot, language server startup and shared formatting helpers |
| [miro-languages](user-lisp/miro-languages.el) | Tree-sitter, language modes and hooks |
| [miro-python](user-lisp/miro-python.el) | Pyright and optional formatting |
| [miro-js-ts](user-lisp/miro-js-ts.el) | JS/TS language server and optional formatting |
| [miro-git](user-lisp/miro-git.el) | Magit refresh, diff highlighting and gutter indicators |
| [miro-worktree](user-lisp/miro-worktree.el) | Worktree picker, creation, checkout and removal |
| [miro-review](user-lisp/miro-review.el) | PR commands, sessions and [review design](docs/review.md) |
| [miro-review-stack](user-lisp/miro-review-stack.el) | Stack order, PR selection and cached snapshots |
| [miro-review-github](user-lisp/miro-review-github.el) | Remote selection and GitHub requests |
| [miro-review-git](user-lisp/miro-review-git.el) | Review snapshots and Git operations |
| [miro-review-magit](user-lisp/miro-review-magit.el) | Review status, diffs and gutters |

Each module provides a feature matching its filename, such as `miro-git`.
Use `miro-` for commands, options and shared functions such as
`miro-toggle-theme`, `miro-theme-pair` and `miro-format-safely`.
Keep private helpers and variables under `miro-<module>--`, as in
`miro-python--setup` and `miro-git--last-head`. Type `M-x miro` to browse
the configuration's commands.

Use `setopt` for user options, `setopt-local` for buffer-specific options,
and `:custom` in `use-package` declarations. Keep bindings beside their
packages. Add new external dependencies to [scripts/setup.el](scripts/setup.el).
GNU ELPA and NonGNU ELPA take priority over MELPA. Customize saves local
settings to `etc/custom.el`. The ignored `var/` directory holds history,
backups and recovery files.

Run `make check` to compile the modules with warnings treated as errors
and load the configuration offline. Run `make test` for focused ERT
regressions. GitHub Actions runs `make bootstrap` and `make test` on
Emacs 31.1 for pushes, pull requests and manual runs.
