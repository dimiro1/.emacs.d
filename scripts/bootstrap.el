;;; bootstrap.el --- Install missing dependencies explicitly -*- lexical-binding: t; -*-

(unless (treesit-available-p)
  (error "Emacs needs tree-sitter support"))
(unless module-file-suffix
  (error "Emacs needs dynamic module support"))

;; Keep package installation out of normal startup and the byte compiler.
(unless (seq-every-p #'package-installed-p miro-packages)
  (package-refresh-contents)
  (dolist (pkg miro-packages)
    (unless (package-installed-p pkg)
      (package-install pkg))))

(require 'parinfer-rust-mode)
(unless (file-exists-p parinfer-rust-library)
  (make-directory parinfer-rust-library-directory t)
  (let ((url (concat "https://github.com/justinbarclay/parinfer-rust-emacs/releases/download/v"
                     (car parinfer-rust-supported-versions) "/"
                     (file-name-nondirectory parinfer-rust-library))))
    (unless (zerop (call-process "curl" nil t nil "-fsSL" "--retry" "2"
                                 "--remove-on-error" "-o" parinfer-rust-library url))
      (error "Failed to fetch %s" url))))
(require 'parinfer-rust parinfer-rust-library)

;; Use the grammar revisions shipped with this version of Emacs.
(require 'treesit)
(dolist (lib '(go-ts-mode python js typescript-ts-mode))
  (require lib))
(when (memq 'markdown miro-grammars)
  (require 'markdown-ts-mode))
(dolist (lang miro-grammars)
  (unless (treesit-language-available-p lang)
    (treesit-install-language-grammar lang)
    (unless (treesit-language-available-p lang)
      (error "Could not install the %s grammar" lang))))
