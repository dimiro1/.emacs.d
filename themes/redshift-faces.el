;;; redshift-faces.el --- Map Redshift colors to Modus and Emacs faces -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'modus-themes)
(require 'redshift-palette)

(defgroup redshift nil
  "Redshift color themes."
  :group 'faces)

(defcustom redshift-italics t
  "Italicize comments, documentation, parameters and type parameters.
Reload the current theme after changing this option."
  :type 'boolean
  :group 'redshift)

(defface redshift-annotation
  '((t :inherit font-lock-comment-face))
  "Explanation displayed above a source line."
  :group 'redshift)

(defface redshift-annotation-overview
  '((t :inherit redshift-annotation :weight bold))
  "File overview displayed above the first source line."
  :group 'redshift)

(defface redshift-annotation-stale
  '((t :inherit shadow))
  "Annotation whose source has changed."
  :group 'redshift)

;; Each row maps one JSON color to the Modus roles that use it.
(defconst redshift--modus-roles
  '((canvas bg-main fringe bg-line-number-inactive)
    (cursorline bg-hl-line bg-inactive bg-line-number-active bg-diff-context)
    (panel bg-dim bg-active bg-popup bg-mode-line-active bg-mode-line-inactive
           border-mode-line-active border-mode-line-inactive bg-paren-expression)
    ;; Magit uses bg-hover-secondary for selected commits, files and hunks.
    (selection bg-region bg-completion bg-hover bg-hover-secondary bg-search-lazy bg-search-static)
    (guide border)
    (fill cursor bg-search-current bg-search-replace)
    (fill_ink fg-search-current fg-search-replace)
    (text fg-main fg-mode-line-active variable variable-use identifier)
    (strong fg-alt fg-paren-match fg-line-number-active fg-search-lazy fg-search-static
            fg-prompt name accent-0)
    (dim fg-dim fg-mode-line-inactive)
    (comment comment)
    (faint fg-space fg-line-number-inactive)
    (doc docstring docmarkup)
    (punct bracket delimiter punctuation)
    (keyword keyword accent-1 fg-completion-match-0)
    (operator operator)
    (macro preprocessor)
    (type type magenta magenta-cooler)
    (builtin builtin)
    (fn fnname fnname-call blue fg-link underline-link accent-2 fg-completion-match-1)
    (method blue-cooler)
    (property property cyan-cooler)
    (constant constant)
    (string string cyan green)
    (escape rx-backslash)
    (regexp rx-construct)
    (number number)
    (error red err fg-prominent-err modeline-err fg-removed fg-removed-intense bg-removed-fringe)
    (warning yellow warning fg-prominent-warning modeline-warning fg-changed
             fg-changed-intense bg-changed-fringe)
    (info info fg-prominent-note modeline-info fg-added fg-added-intense bg-added-fringe
          fg-completion-match-2 accent-3)
    (added bg-added bg-added-faint bg-green-nuanced)
    (removed bg-removed bg-removed-faint bg-red-nuanced)
    (changed bg-changed bg-changed-faint bg-yellow-nuanced)
    (added_text bg-added-refine bg-green-subtle)
    (removed_text bg-removed-refine bg-red-subtle)
    (changed_text bg-changed-refine bg-yellow-subtle)))

(defun redshift--modus-palette (colors)
  "Translate COLORS into the two-element lists expected by Modus."
  ;; Let the underlying syntax faces supply the selected text's foreground.
  (cons '(fg-region unspecified)
        (cl-loop for (role . targets) in redshift--modus-roles
                 append (mapcar (lambda (target) (list target (alist-get role colors))) targets))))

;; Eglot applies modifier faces on top of the token type.  Give modifiers
;; only their own attributes so a definition retains its type's color.
(defconst redshift--token-faces
  '((eglot-semantic-namespace namespace)
    (eglot-semantic-type type)
    (eglot-semantic-class class)
    (eglot-semantic-interface interface)
    (eglot-semantic-struct struct)
    (eglot-semantic-enum enum)
    (eglot-semantic-enumMember enumMember)
    (eglot-semantic-typeParameter typeParameter)
    (eglot-semantic-parameter parameter)
    (eglot-semantic-variable text)
    (eglot-semantic-property property)
    (eglot-semantic-event event)
    (eglot-semantic-function fn)
    (eglot-semantic-method method)
    (eglot-semantic-macro macro)
    (eglot-semantic-keyword keyword)
    (eglot-semantic-modifier modifier)
    (eglot-semantic-comment comment)
    (eglot-semantic-string string)
    (eglot-semantic-number number)
    (eglot-semantic-regexp regexp)
    (eglot-semantic-operator operator)
    (eglot-semantic-decorator decorator)
    (eglot-semantic-documentation doc)
    (eglot-semantic-declaration nil :weight bold)
    (eglot-semantic-definition nil :weight bold)
    (eglot-semantic-deprecated nil :strike-through t)
    (eglot-semantic-readonly nil)
    (eglot-semantic-static nil)
    (eglot-semantic-abstract nil)
    (eglot-semantic-async nil)
    (eglot-semantic-modification nil)
    (eglot-semantic-defaultLibrary nil)
    ;; Font Lock and Tree-sitter also work without a language server.
    (font-lock-function-name-face fn :weight bold)
    (font-lock-function-call-face fn)
    (font-lock-variable-name-face text :weight bold)
    (font-lock-variable-use-face text)
    (font-lock-property-name-face property :weight bold)
    (font-lock-property-use-face property)
    (font-lock-comment-face comment)
    (font-lock-comment-delimiter-face comment)
    (font-lock-doc-face doc)
    (font-lock-doc-markup-face doc)
    (font-lock-escape-face escape)
    (font-lock-regexp-face regexp)
    (typescript-ts-jsx-tag-face constructor)
    (typescript-ts-jsx-attribute-face property)
    (eglot-inlay-hint-face inlay :height 0.85 :weight normal :slant normal)
    (elisp-inlay-hints inlay :height 0.85 :weight normal :slant normal)
    (redshift-annotation annotation)
    (redshift-annotation-overview annotation :weight bold)
    (redshift-annotation-stale stale)))

(defun redshift--face-spec (colors entry)
  "Build a theme face from COLORS and one ENTRY in `redshift--token-faces'."
  (pcase-let ((`(,face ,role . ,attributes) entry))
    `(,face ((t :inherit nil
                ,@(when role (list :foreground (alist-get role colors)))
                ,@(when (memq role '(comment doc parameter typeParameter))
                    (list :slant (if redshift-italics 'italic 'normal)))
                ,@attributes)))))

(defvar redshift--faces nil
  "Face forms passed to Modus while defining a Redshift variant.")

(defun redshift-define-theme (theme description)
  "Define THEME with DESCRIPTION from the current JSON file."
  (let* ((colors (alist-get theme (redshift-read-palettes)))
         (mode (alist-get theme redshift-variants))
         (core (if (eq mode 'dark) 'modus-themes-vivendi-palette 'modus-themes-operandi-palette))
         ;; Modus stores each theme's palette by variable name.
         (overrides (intern (format "%s-palette-overrides" theme)))
         ;; Modus evaluates these forms before its defaults, giving our
         ;; definitions priority when Emacs enables the theme.
         (redshift--faces
          (cons '`(eglot-highlight-symbol-face ((t :background ,bg-region :underline ,fg-dim)))
                (mapcar (lambda (entry) (list 'quote (redshift--face-spec colors entry)))
                        redshift--token-faces))))
    (set overrides (redshift--modus-palette colors))
    (modus-themes-theme theme 'redshift description mode core nil overrides 'redshift--faces)))

(provide 'redshift-faces)
