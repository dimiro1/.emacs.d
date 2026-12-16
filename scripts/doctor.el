;;; doctor.el --- Report dependencies without installing anything -*- lexical-binding: t; -*-

(princ (format "Emacs %s (%s)\n" emacs-version system-type))
(dolist (pkg miro-packages)
  (princ (format "%-28s %s\n" pkg (if (package-installed-p pkg) "OK" "missing"))))
(dolist (lang miro-grammars)
  (princ (format "tree-sitter %-16s %s\n" lang
                 (if (and (treesit-available-p) (treesit-language-available-p lang))
                     "OK" "missing"))))
(princ (format "%-28s %s\n" "Parinfer native module"
               (if (and (require 'parinfer-rust-mode nil t)
                        (featurep 'parinfer-rust))
                   (parinfer-rust-version) "missing")))
(dolist (tool '("git" "cc" "c++" "curl" "rg" "lsof" "gopls" "pyright-langserver"
                "typescript-language-server" "node" "python3"))
  (princ (format "%-28s %s\n" tool (or (executable-find tool) "not found"))))
