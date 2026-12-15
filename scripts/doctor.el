;;; doctor.el --- Report dependencies without installing anything -*- lexical-binding: t; -*-

(princ (format "Emacs %s (%s)\n" emacs-version system-type))
(dolist (pkg my-packages)
  (princ (format "%-28s %s\n" pkg (if (package-installed-p pkg) "OK" "missing"))))
(dolist (lang my-grammars)
  (princ (format "tree-sitter %-16s %s\n" lang
                 (if (and (treesit-available-p) (treesit-language-available-p lang))
                     "OK" "missing"))))
(princ (format "%-28s %s\n" "Parinfer native module"
               (if (and (require 'parinfer-rust-mode nil t)
                        (featurep 'parinfer-rust))
                   (parinfer-rust-version) "missing")))
(dolist (tool '("git" "cc" "c++" "curl" "rg" "gopls" "pyright-langserver"
                "typescript-language-server" "node" "ruff"))
  (princ (format "%-28s %s\n" tool (or (executable-find tool) "not found"))))
(princ "Prettier is resolved inside each project.\n")
