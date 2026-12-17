# Emacs

## First install

Requires Emacs 31+ with Tree-sitter and dynamic modules. I use Emacs 32
from [`emacs-plus@master`](https://github.com/d12frosted/homebrew-emacs-plus).

macOS includes curl. Install the Xcode Command Line Tools and ripgrep.

```sh
xcode-select --install  # Git, Make and the C/C++ toolchain
brew install ripgrep

# Optional tools
brew install gopls gh
# brew install pyright                     # If you plan to use Python
# brew install typescript-language-server  # If you plan to use JavaScript or TypeScript

git clone https://github.com/dimiro1/.emacs.d.git ~/.emacs.d
cd ~/.emacs.d
make bootstrap
```

On macOS, install [IosevkaMiro](fonts/IosevkaMiro/README.md) with
`cp fonts/IosevkaMiro/Normal/*.ttf ~/Library/Fonts/`.
For [PR reviews](docs/review.md), run `gh auth login`.

## Maintenance

- `make bootstrap` after upgrading Emacs or adding dependencies.
- `make doctor` to find missing tools.
- `make check` to compile and check startup offline.
- `make test` to run the test suite.
- `M-x list-packages` to upgrade packages.
