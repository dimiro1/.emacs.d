;;; minischeme-treesit.el --- Extra syntax distinctions for MiniScheme -*- lexical-binding: t; -*-

(require 'treesit)

(defface minischeme-import '((t :inherit font-lock-keyword-face))
  "Import and module keywords." :group 'faces)
(defface minischeme-return '((t :inherit font-lock-keyword-face))
  "Return and yield keywords." :group 'faces)
(defface minischeme-parameter '((t :inherit font-lock-variable-name-face))
  "Function parameters." :group 'faces)

(defconst minischeme--languages
  '((go-ts-mode . go) (python-ts-mode . python) (js-ts-mode . javascript)
    (typescript-ts-mode . typescript) (tsx-ts-mode . tsx)))

(defun minischeme--query (language)
  "Distinguish MiniHues captures grouped together by LANGUAGE's major mode."
  (pcase language
    ('go
     `(["import" "package"] @minischeme-import
       "return" @minischeme-return
       (package_identifier) @font-lock-property-name-face
       (parameter_declaration (identifier) @minischeme-parameter)
       (variadic_parameter_declaration (identifier) @minischeme-parameter)
       ["chan" "map" (nil) (iota)] @font-lock-builtin-face
       ((type_identifier) @font-lock-builtin-face
        (:match ,(rx bos (or "any" "bool" "byte" "comparable" "complex64"
                             "complex128" "error" "float32" "float64" "rune"
                             "string" "uintptr" (seq (? "u") "int" (? (or "8" "16" "32" "64"))))
                     eos)
                @font-lock-builtin-face))))
    ('python
     `("import" @minischeme-import
       (import_from_statement "from" @minischeme-import)
       (future_import_statement "from" @minischeme-import)
       (aliased_import "as" @minischeme-import)
       (import_statement name: (dotted_name (identifier) @font-lock-property-name-face))
       (import_from_statement module_name: (dotted_name (identifier) @font-lock-property-name-face))
       (import_statement (aliased_import
                          name: (dotted_name (identifier) @font-lock-property-name-face)
                          alias: (identifier) @font-lock-property-name-face))
       ["return" "yield"] @minischeme-return
       (yield "from" @minischeme-return)
       (parameters (identifier) @minischeme-parameter)
       (lambda_parameters (identifier) @minischeme-parameter)
       (typed_parameter (identifier) @minischeme-parameter)
       (default_parameter name: (identifier) @minischeme-parameter)
       (typed_default_parameter name: (identifier) @minischeme-parameter)
       (keyword_argument name: (identifier) @minischeme-parameter)
       (list_splat_pattern (identifier) @minischeme-parameter)
       (dictionary_splat_pattern (identifier) @minischeme-parameter)
       (none) @font-lock-builtin-face
       (expression_statement (string) @font-lock-string-face)
       ((identifier) @font-lock-builtin-face
        (:match ,(rx bos (or "self" "cls" "bool" "int" "float" "complex"
                             "list" "tuple" "range" "str" "bytes" "bytearray"
                             "memoryview" "set" "frozenset" "dict" "type" "object") eos)
                @font-lock-builtin-face))))
    ((or 'javascript 'typescript 'tsx)
     (append
      `(["import" "export" "from" "as"] @minischeme-import
        ["return" "yield"] @minischeme-return
        [(this) (super) (null) (undefined)] @font-lock-builtin-face
        ((identifier) @font-lock-builtin-face
         (:match ,(rx bos (or "arguments" "module" "console" "window" "document"
                              "self" "Object" "Function" "Boolean" "Symbol" "Number"
                              "Math" "Date" "String" "RegExp" "Map" "Set" "WeakMap"
                              "WeakSet" "Promise" "Array" "Error" "TypeError") eos)
                 @font-lock-builtin-face))
        (variable_declarator name: (identifier) @font-lock-function-name-face
                             value: [(arrow_function) (function_expression)])
        (ternary_expression ["?" ":"] @font-lock-keyword-face)
        (arrow_function parameter: (identifier) @minischeme-parameter))
      (let ((parent (if (eq language 'javascript) 'formal_parameters 'required_parameter)))
        `((,parent (object_pattern (shorthand_property_identifier_pattern) @minischeme-parameter))
          (,parent (object_pattern (object_assignment_pattern
                                    (shorthand_property_identifier_pattern) @minischeme-parameter)))
          (,parent (object_pattern (pair_pattern value: (identifier) @minischeme-parameter)))
          (,parent (array_pattern (identifier) @minischeme-parameter))))
      (when (eq language 'tsx)
        '((jsx_opening_element ["<" ">"] @font-lock-delimiter-face)
          (jsx_closing_element ["</" ">"] @font-lock-delimiter-face)
          (jsx_self_closing_element ["<" "/>"] @font-lock-delimiter-face)))
      (if (eq language 'javascript)
          '((formal_parameters (identifier) @minischeme-parameter)
            (formal_parameters (assignment_pattern left: (identifier) @minischeme-parameter))
            (formal_parameters (rest_pattern (identifier) @minischeme-parameter)))
        '((predefined_type) @font-lock-builtin-face
          (required_parameter pattern: (identifier) @minischeme-parameter)
          (optional_parameter pattern: (identifier) @minischeme-parameter)
          (required_parameter (rest_pattern (identifier) @minischeme-parameter))))))))

(defvar-local minischeme--rule nil
  "Extra rule in this buffer, retained by identity for removal.")

(defvar minischeme--compiled-queries nil)

(defun minischeme--compiled-query (language)
  "Compile once per LANGUAGE, even when previewing across many buffers."
  (unless (assq language minischeme--compiled-queries)
    (setf (alist-get language minischeme--compiled-queries)
          (condition-case err
              (treesit-query-compile language (minischeme--query language) t)
            (treesit-query-error
             (display-warning 'minischeme
                              (format "Using standard %s highlighting. %s"
                                      language (error-message-string err)))
             nil))))
  (alist-get language minischeme--compiled-queries))

(defun minischeme--refresh-buffer ()
  "Invalidate highlighting outside any current narrowing as well."
  (save-restriction
    (widen)
    (font-lock-flush)))

(defun minischeme--install-rule ()
  "Add a final override to an existing Tree-sitter setup."
  (when-let* ((language (alist-get major-mode minischeme--languages))
              ((and treesit-font-lock-settings (not minischeme--rule)))
              (query (minischeme--compiled-query language)))
    (setq minischeme--rule
          (car (treesit-font-lock-rules
                :language language :feature 'keyword :override t query)))
    (setq-local treesit-font-lock-settings
                (append treesit-font-lock-settings (list minischeme--rule)))
    (minischeme--refresh-buffer)))

(defun minischeme--remove-rule ()
  "Keep any other changes made to this buffer's fontification rules."
  (when minischeme--rule
    (setq-local treesit-font-lock-settings
                (remq minischeme--rule treesit-font-lock-settings))
    (kill-local-variable 'minischeme--rule)
    (minischeme--refresh-buffer)))

(defvar minischeme--active nil)

(defun minischeme--sync-rules (_theme)
  "Update current and future buffers on theme switches, including previews."
  (let ((active (and (memq (car custom-enabled-themes) '(minischeme-dark minischeme-light)) t)))
    (unless (eq active minischeme--active)
      (setq minischeme--active active)
      (if active
          (add-hook 'after-change-major-mode-hook #'minischeme--install-rule)
        (remove-hook 'after-change-major-mode-hook #'minischeme--install-rule))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (if active (minischeme--install-rule) (minischeme--remove-rule)))))))

(add-hook 'enable-theme-functions #'minischeme--sync-rules)
(add-hook 'disable-theme-functions #'minischeme--sync-rules)

(provide 'minischeme-treesit)
