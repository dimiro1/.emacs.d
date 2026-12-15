;;; init-js-ts.el --- JavaScript and TypeScript project tools -*- lexical-binding: t; -*-

(require 'init-development)

(defcustom my-js-ts-formatter nil
  "Optional project-local formatter selected in .dir-locals.el."
  :type '(choice (const nil) (const prettier) (const biome))
  :safe (lambda (value) (memq value '(nil prettier biome)))
  :group 'tools)

(defun my-format-js-ts ()
  (when my-js-ts-formatter
    (my-format-safely
     (lambda ()
       (when-let* ((name (symbol-name my-js-ts-formatter))
                   (bin (my-project-executable (concat "node_modules/.bin/" name))))
         (pcase my-js-ts-formatter
           ('prettier (my-filter-buffer bin "--stdin-filepath" buffer-file-name))
           ('biome (my-filter-buffer bin "format" "--stdin-file-path" buffer-file-name))))))))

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
