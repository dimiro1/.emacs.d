;;; init-js-ts.el --- JavaScript and TypeScript project tools -*- lexical-binding: t; -*-

(require 'init-development)

(defcustom my-js-ts-formatter 'auto
  "Project-local formatter to use on save for JavaScript and TypeScript."
  :type '(choice (const auto) (const prettier) (const biome) (const nil))
  :safe (lambda (value) (memq value '(auto prettier biome nil)))
  :group 'tools)

(defun my-prettier-config-p (dir)
  "Check for a Prettier configuration file or a package.json setting in DIR."
  (or (directory-files dir nil
                       (rx bos (or (seq ".prettierrc" (? "." (or "yaml" "yml" "json" "json5" "toml")))
                                    (seq (or ".prettierrc" "prettier.config") "."
                                         (? (any "cm")) (or "js" "ts")))
                           eos)
                       t 1)
      (let ((package (expand-file-name "package.json" dir)))
        (when (file-readable-p package)
          (with-temp-buffer
            (insert-file-contents package)
            (gethash "prettier" (json-parse-buffer)))))))

(defun my-js-ts-detect-formatter (dirs)
  "Use the nearest formatter configuration in DIRS unless both are present."
  (catch 'found
    (dolist (dir dirs)
      (let ((biome (or (file-exists-p (expand-file-name "biome.json" dir))
                       (file-exists-p (expand-file-name "biome.jsonc" dir))))
            (prettier (my-prettier-config-p dir)))
        (cond ((and biome prettier) (throw 'found nil))
              (biome (throw 'found 'biome))
              (prettier (throw 'found 'prettier)))))))

(defun my-js-ts-apply-formatter ()
  "Run the selected formatter from this project's node_modules."
  (when-let* ((dirs (my-project-directories))
              (tool (if (eq my-js-ts-formatter 'auto)
                        (my-js-ts-detect-formatter dirs)
                      my-js-ts-formatter))
              (bin (my-project-executable dirs (concat "node_modules/.bin/" (symbol-name tool)))))
    (pcase tool
      ('prettier (my-filter-buffer bin "--stdin-filepath" buffer-file-name))
      ('biome (my-filter-buffer bin "format" "--stdin-file-path" buffer-file-name)))))

(defun my-format-js-ts ()
  (my-format-safely #'my-js-ts-apply-formatter))

(defun my-js-ts-setup ()
  (my-enable-language-tools "typescript-language-server" #'my-format-js-ts))

(use-package js
  :mode ("\\.[cm]?jsx?\\'" . js-ts-mode)
  :hook (js-ts-mode . my-js-ts-setup))

(use-package typescript-ts-mode
  :mode (("\\.[cm]?ts\\'" . typescript-ts-mode)
         ("\\.tsx\\'" . tsx-ts-mode))
  :hook ((typescript-ts-mode tsx-ts-mode) . my-js-ts-setup))

(provide 'init-js-ts)
