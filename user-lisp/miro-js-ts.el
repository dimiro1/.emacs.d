;;; miro-js-ts.el --- JavaScript and TypeScript project tools -*- lexical-binding: t; -*-

(require 'miro-language-tools)
(require 'miro-project)

(defcustom miro-js-ts-formatter nil
  "Optional project-local formatter selected in .dir-locals.el."
  :type '(choice (const nil) (const prettier) (const biome))
  :safe (lambda (value) (memq value '(nil prettier biome)))
  :group 'tools)

(defun miro-js-ts--format ()
  (when miro-js-ts-formatter
    (miro-format-safely
     (lambda ()
       (when-let* ((name (symbol-name miro-js-ts-formatter))
                   (bin (miro-project-executable (concat "node_modules/.bin/" name))))
         (pcase miro-js-ts-formatter
           ('prettier (miro-filter-buffer bin "--stdin-filepath" buffer-file-name))
           ('biome (miro-filter-buffer bin "format" "--stdin-file-path" buffer-file-name))))))))

(defun miro-js-ts--setup ()
  (miro-enable-language-tools "typescript-language-server" #'miro-js-ts--format))

(use-package js
  :mode ("\\.[cm]?jsx?\\'" . js-ts-mode)
  :hook (js-ts-mode . miro-js-ts--setup))

(use-package typescript-ts-mode
  :mode (("\\.[cm]?ts\\'" . typescript-ts-mode)
         ("\\.tsx\\'" . tsx-ts-mode))
  :hook ((typescript-ts-mode tsx-ts-mode) . miro-js-ts--setup))

(provide 'miro-js-ts)
