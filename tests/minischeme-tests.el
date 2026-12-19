;;; minischeme-tests.el --- Optional MiniScheme themes -*- lexical-binding: t; -*-

(require 'ert)
(require 'consult)
(require 'eglot)
(require 'elisp-inlay-hints)
(require 'treesit)

(defmacro minischeme-test--with-themes (&rest body)
  "Run BODY and restore the previously enabled themes."
  (declare (indent 0))
  `(let ((saved custom-enabled-themes))
     (unwind-protect
         (progn ,@body)
       (mapc #'disable-theme custom-enabled-themes)
       (mapc #'enable-theme (reverse saved)))))

(ert-deftest minischeme-optional-palettes ()
  (minischeme-test--with-themes
    (let ((pair (copy-sequence miro-theme-pair)))
      (pcase-dolist
          (`(,theme ,bg ,fg ,muted ,line ,azure ,orange ,blue ,yellow ,inlay)
           '((minischeme-dark "#081823" "#d5d7c0" "#91937d" "#435562" "#a1ddff"
                              "#fcc9a0" "#c8cdff" "#e0d699" "#8093a3")
             (minischeme-light "#f3f1e9" "#34394a" "#6c7285" "#b2b0a8" "#006699"
                               "#835200" "#492c93" "#626200" "#616b79")))
        (should (memq theme (custom-available-themes)))
        (consult-theme theme)
        (should (equal custom-enabled-themes (list theme)))
        ;; Batch frames don't display the color-only Modus face specs.
        (let ((palette (modus-themes-get-theme-palette theme t t)))
          (let ((region (modus-themes-retrieve-palette-value 'bg-region palette)))
            (should (eq (modus-themes-retrieve-palette-value 'fg-region palette) 'unspecified))
            (should (equal region (modus-themes-retrieve-palette-value 'bg-hover-secondary palette)))
            (dolist (role '(bg-hl-line bg-completion))
              (should-not (equal region (modus-themes-retrieve-palette-value role palette)))))
          (pcase-dolist (`(,role ,value)
                         `((bg-main ,bg) (fg-main ,fg) (fg-dim ,muted)
                           (fg-line-number-inactive ,line) (fnname ,azure)
                           (fnname-call ,azure) (bracket ,orange) (bg-search-lazy ,azure)))
            (should (equal (modus-themes-retrieve-palette-value role palette) value))))
        (should (eq (face-attribute 'font-lock-keyword-face :weight) 'bold))
        (should (equal (face-attribute 'font-lock-keyword-face :foreground) fg))
        (should (eq (face-attribute 'font-lock-comment-face :slant) 'normal))
        (dolist (face '(font-lock-comment-face font-lock-comment-delimiter-face
                        font-lock-doc-face font-lock-doc-markup-face))
          (should (equal (face-attribute face :foreground nil t) yellow)))
        (dolist (face '(elisp-inlay-hints eglot-inlay-hint-face
                        eglot-parameter-hint-face eglot-type-hint-face))
          (should (equal (face-attribute face :foreground nil t) inlay))
          (should (equal (face-attribute face :height nil t) 0.85))
          (should (eq (face-attribute face :weight nil t) 'normal))
          (should (eq (face-attribute face :slant nil t) 'normal)))
        (should (equal (face-attribute 'minischeme-return :foreground) orange))
        (should (equal (face-attribute 'minischeme-import :foreground) blue))
        (when (facep 'eglot-semantic-method)
          (should (equal (face-attribute 'eglot-semantic-method :foreground) azure))
          (should (equal (face-attribute 'eglot-semantic-parameter :foreground) blue))
          (should (eq (face-attribute 'eglot-semantic-definition :weight nil t) 'unspecified))))
      (should (equal miro-theme-pair pair)))))

(defun minischeme-test--face (text)
  "Return the face on the first occurrence of TEXT."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (get-text-property (1- (point)) 'face)))

(ert-deftest minischeme-tree-sitter-captures ()
  (minischeme-test--with-themes
    (consult-theme 'minischeme-dark)
    (pcase-dolist
        (`(,mode ,source ,extra ,face)
         '((go-ts-mode "package main\nimport \"fmt\"\nfunc f(arg string) string { return arg }"
                       "package" minischeme-import)
           (python-ts-mode "from os import path\ndef f(arg: str):\n    return arg"
                           "str" font-lock-builtin-face)
           (js-ts-mode "import x from 'y'; export const greet = (arg) => { return arg; }"
                       "greet" font-lock-function-name-face)
           (typescript-ts-mode "import x from 'y'; function f(arg: string) { return arg; }"
                               "string" font-lock-builtin-face)
           (tsx-ts-mode "import x from 'y'; function f({arg}: Props) { return <div id={arg}/>; }"
                        "/>" font-lock-delimiter-face)))
      (with-temp-buffer
        (insert source)
        (funcall mode)
        (font-lock-ensure)
        (should (eq (minischeme-test--face "import") 'minischeme-import))
        (should (eq (minischeme-test--face "arg") 'minischeme-parameter))
        (should (eq (minischeme-test--face "return") 'minischeme-return))
        (should (eq (minischeme-test--face extra) face))))))

(ert-deftest minischeme-preview-restores-existing-buffers ()
  (minischeme-test--with-themes
    (consult-theme 'redshift-midnight)
    (with-temp-buffer
      (insert "def f(arg):\n    yield from arg\n    return 'import' # return")
      (python-ts-mode)
      (font-lock-ensure)
      (let ((original (copy-sequence treesit-font-lock-settings)))
        (dolist (theme '(minischeme-dark minischeme-light minischeme-dark))
          (consult-theme theme)
          (font-lock-ensure)
          (should (= (length treesit-font-lock-settings) (1+ (length original))))
          (should (eq (minischeme-test--face "from") 'minischeme-return))
          (should (eq (minischeme-test--face "import") 'font-lock-string-face))
          (should (eq (minischeme-test--face "# return") 'font-lock-comment-face)))
        (consult-theme 'redshift-midnight)
        (font-lock-ensure)
        (should (equal treesit-font-lock-settings original))
        (should (eq (minischeme-test--face "return") 'font-lock-keyword-face))
        (should-not (memq #'minischeme--install-rule after-change-major-mode-hook))))))
