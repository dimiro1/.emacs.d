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
Graphical frames use JetBrains Mono at 14 pt. Terminal sessions use the
terminal emulator's font.
On macOS, graphical and daemon sessions import PATH, MANPATH and SDKROOT from
the shell. Restart an existing daemon after changing the configuration.

## Reviewing external changes

Open a repository with `C-x g`. Leave Magit visible beside the file you are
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
review the commit from Magit's log. The gutter is for the current working tree.

## Language tools

Install the tools you use separately. Run `make doctor` to check availability.
Eglot starts asynchronously for local source files in recognized projects
when the corresponding server is available. Use `M-x eglot` for individual
files. The server shuts down when its last managed buffer closes.

| Files | Language server | Save behavior |
| --- | --- | --- |
| Go | `gopls` | Organize imports and format with gofumpt through Eglot |
| Python | `pyright-langserver` | Format with Black or Ruff and sort imports with isort or Ruff |
| JS, JSX, TS, TSX | `typescript-language-server` | Format with project-local Prettier or Biome |
| Markdown | None | Manual formatting |
| Lisp | None | Parinfer Smart mode with local electric pairing disabled |

For example, install Go, Node.js and uv as needed, then choose from these
commands. Install formatters according to the project's conventions.

```sh
go install golang.org/x/tools/gopls@latest
npm install --global pyright typescript-language-server typescript@6
uv tool install ruff                 # or black and isort separately
npm install --save-dev prettier      # or @biomejs/biome
```

Consult project searches also need `rg` (ripgrep). Emacs 32 uses its built-in
Markdown mode and Emacs 31 uses `markdown-mode`. Built-in EditorConfig reads
project preferences. Code buffers trim whitespace on edited lines by default.
A formatter failure rolls back partial formatting and lets the save continue.

### Project formatting

On save, Emacs looks for the nearest tool settings up to the project root.
Missing tools and ambiguous choices skip the affected step. Use this in
trusted repositories because saving can run project-local executables.

- Python prefers `.venv/bin/` and falls back to PATH. Automatic detection
  uses Python 3.11+ and its standard TOML parser. It recognizes
  `[tool.black]`, `[tool.isort]`, and Ruff's explicit `[tool.ruff.format]`
  and import sorting rules (`I` or `I001`). Standalone Ruff and isort
  configuration files also work. A lint-only Ruff setup leaves formatting
  alone. Import sorting runs first.
- JS and TS use `node_modules/.bin/` only. A Prettier config file or a
  `prettier` key in `package.json` selects Prettier. A `biome.json` or
  `biome.jsonc` selects Biome. If both are configured together, choose one
  explicitly.

Override each choice in the project's `.dir-locals.el`. Use `nil` to skip
a step or `auto` to restore detection. For example, this project uses Black,
leaves imports alone and uses Biome for JS and TS.

```elisp
((python-ts-mode . ((my-python-formatter . black)
                    (my-python-import-sorter . nil)))
 (nil . ((my-js-ts-formatter . biome))))
```

## Everyday keys

| Key | Action |
| --- | --- |
| `C-x p` | Project commands |
| `C-x b` / `M-y` | Switch buffers / browse the kill ring |
| `C-s` / `M-s l` | Incremental search / search buffer lines |
| `C-:` / `C-;` | Jump to visible text across windows with Avy |
| `M-s r` | Search the project with ripgrep |
| `M-g g` / `M-g i` | Go to a line / jump to a symbol |
| `M-.` / `M-?` / `M-,` | Definition / references / return |
| `C-c t t` | Toggle Ef Night and Ef Day |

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
| [init-system](user-lisp/init-system.el) | Local state, backups and shell environment |
| [init-defaults](user-lisp/init-defaults.el) | Editing, file refresh, EditorConfig and whitespace |
| [init-appearance](user-lisp/init-appearance.el) | Theme pair, Modus fallback and padding |
| [init-completion](user-lisp/init-completion.el) | Minibuffer, Corfu and Consult bindings |
| [init-development](user-lisp/init-development.el) | Projects, Eglot and safe formatting |
| [init-languages](user-lisp/init-languages.el) | Language-specific hooks and tools |
| [init-python](user-lisp/init-python.el) | Python formatting and import sorting |
| [init-js-ts](user-lisp/init-js-ts.el) | JavaScript and TypeScript formatting |
| [init-git](user-lisp/init-git.el) | Magit refresh and gutter indicators |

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
