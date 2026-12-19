;;; minischeme.el --- MiniScheme palettes and faces for Modus -*- lexical-binding: t; -*-

;; Port of https://github.com/nvim-mini/mini.nvim/tree/v0.19.0
;; See colors/minischeme.lua and lua/mini/hues.lua.  License in minischeme-LICENSE.

(require 'modus-themes)
(require 'minischeme-treesit)

;; Each row gives the MiniScheme name, dark and light values, then the
;; Modus roles that share that color.  Both variants use azure as accent.
(defconst minischeme--colors
  '((bg-edge2  "#000812" "#fdfbf2" bg-tab-bar)
    (bg-edge   "#020f19" "#f8f6ee" bg-dim bg-popup bg-inactive bg-tab-other
               bg-mode-line-inactive border-mode-line-inactive)
    (bg        "#081823" "#f3f1e9" bg-main fringe bg-line-number-inactive
               bg-tab-current fg-search-current fg-search-lazy fg-search-static
               fg-search-replace)
    (bg-mid    "#253642" "#d2d0c9" bg-hl-line bg-line-number-active
               bg-diff-context bg-paren-expression)
    (bg-mid2   "#435562" "#b2b0a8" bg-active bg-hover bg-paren-match
               fg-line-number-inactive fg-space)
    ;; Local azure tints distinguish text and Magit selections from the
    ;; current line without changing the upstream neutral or syntax colors.
    (selection "#345c78" "#a4c7df" bg-region bg-hover-secondary)
    (candidate "#29465b" "#bfd9eb" bg-completion)
    (fg-edge2  "#f1f3dc" "#0d111f")
    (fg-edge   "#e3e5ce" "#212636" fg-alt)
    (fg        "#d5d7c0" "#34394a" fg-main cursor keyword type operator variable variable-use)
    (fg-mid    "#b3b59f" "#4f5567" fg-mode-line-active fg-mode-line-inactive)
    (fg-mid2   "#91937d" "#6c7285" fg-dim)
    (inlay     "#8093a3" "#616b79")
    (red       "#ffc0c4" "#870600" red-cooler red-faint red-intense err underline-err
               modeline-err fg-removed fg-removed-intense bg-removed-fringe fg-prominent-err)
    (orange    "#fcc9a0" "#835200" red-warmer yellow-warmer rust bracket delimiter
               punctuation fg-heading-1 accent-1)
    (yellow    "#e0d699" "#626200" yellow-cooler yellow-faint yellow-intense gold
               comment docstring docmarkup identifier property warning underline-warning modeline-warning
               fg-prominent-warning bg-search-current fg-heading-2)
    (green     "#b4e3b5" "#1d7300" green-warmer green-cooler green-faint green-intense
               olive string fg-added fg-added-intense bg-added-fringe fg-heading-3)
    (cyan      "#94e6e5" "#008064" cyan-warmer cyan-cooler cyan-faint cyan-intense
               builtin rx-backslash rx-construct fg-prompt fg-completion-match-0
               fg-changed fg-changed-intense bg-changed-fringe fg-heading-4 accent-2)
    (azure     "#a1ddff" "#006699" blue-cooler blue-faint blue-intense fnname fnname-call
               name border fg-line-number-active fg-link underline-link accent-0
               fg-completion-match-1 bg-search-lazy bg-search-static fg-heading-5)
    (blue      "#c8cdff" "#492c93" blue-warmer indigo bg-search-replace preprocessor info underline-note
               modeline-info fg-prominent-note fg-completion-match-2 fg-heading-6)
    (purple    "#f0c3f2" "#780d60" magenta magenta-warmer magenta-cooler magenta-faint
               magenta-intense pink constant number fg-completion-match-3 accent-3)
    (red-bg    "#410c16" "#ffd9d1" bg-red-nuanced bg-red-subtle bg-red-intense
               bg-removed bg-removed-faint bg-prominent-err)
    (orange-bg "#492500" "#ffe5c5" bg-clay)
    (yellow-bg "#403700" "#f3f5c7" bg-yellow-nuanced bg-yellow-subtle bg-yellow-intense
               bg-added-refine bg-removed-refine bg-changed-refine bg-prominent-warning)
    (green-bg  "#002c06" "#dcfbd5" bg-green-nuanced bg-green-subtle bg-green-intense
               bg-added bg-added-faint)
    (cyan-bg   "#004c49" "#caffeb" bg-cyan-nuanced bg-cyan-subtle bg-cyan-intense
               bg-changed bg-changed-faint)
    (azure-bg  "#003851" "#c6e8ff" bg-mode-line-active border-mode-line-active)
    (blue-bg   "#1c1b47" "#e1ddff" bg-blue-nuanced bg-blue-subtle bg-blue-intense
               bg-prominent-note)
    (purple-bg "#351137" "#ffddf6" bg-magenta-nuanced bg-magenta-subtle bg-magenta-intense)))

(defun minischeme--palette (mode)
  "Build Modus palette overrides for background MODE."
  (let ((dark (eq mode 'dark)))
    (append
     '((fg-region unspecified) (fg-paren-match unspecified))
     (cl-loop for (name night day . roles) in minischeme--colors
              for value = (if dark night day)
              append (cons (list name value)
                           (mapcar (lambda (role) (list role name)) roles)))
     ;; MiniHues uses the same chromatic colors for normal and bright ANSI.
     (cl-loop for color in '(black red green yellow blue magenta cyan white)
              for normal in (list (if dark 'bg-edge2 'fg-edge2) 'red 'green
                                  'yellow 'azure 'purple 'cyan (if dark 'fg-mid2 'bg-mid2))
              for bright in (list (if dark 'bg-mid2 'fg-mid2) 'red 'green
                                  'yellow 'azure 'purple 'cyan (if dark 'fg-edge2 'bg-edge2))
              append (list (list (intern (format "fg-term-%s" color)) normal)
                           (list (intern (format "bg-term-%s" color)) normal)
                           (list (intern (format "fg-term-%s-bright" color)) bright)
                           (list (intern (format "bg-term-%s-bright" color)) bright))))))

(defconst minischeme-dark-palette (minischeme--palette 'dark))
(defconst minischeme-light-palette (minischeme--palette 'light))

;; Modus evaluates these forms with palette names bound to their hex values.
;; Preserve the underlying syntax color on selections and semantic modifiers.
(defconst minischeme--faces
  '(`(font-lock-keyword-face ((t :foreground ,fg :weight bold)))
    `(font-lock-type-face ((t :foreground ,fg)))
    `(font-lock-builtin-face ((t :foreground ,cyan)))
    `(font-lock-escape-face ((t :foreground ,cyan)))
    `(font-lock-regexp-face ((t :foreground ,cyan)))
    `(font-lock-property-use-face ((t :foreground ,yellow)))
    `(font-lock-comment-face ((t :foreground ,yellow :slant normal)))
    `(font-lock-comment-delimiter-face ((t :inherit font-lock-comment-face)))
    `(font-lock-doc-face ((t :inherit font-lock-comment-face)))
    `(font-lock-doc-markup-face ((t :inherit font-lock-comment-face)))
    `(minischeme-import ((t :foreground ,blue :weight bold)))
    `(minischeme-return ((t :foreground ,orange :weight bold)))
    `(minischeme-parameter ((t :foreground ,blue)))
    `(typescript-ts-jsx-tag-face ((t :foreground ,cyan)))
    `(typescript-ts-jsx-attribute-face ((t :foreground ,cyan)))
    `(eglot-semantic-namespace ((t :foreground ,yellow)))
    `(eglot-semantic-parameter ((t :foreground ,blue)))
    `(eglot-semantic-property ((t :foreground ,yellow)))
    `(eglot-semantic-method ((t :foreground ,azure)))
    `(eglot-semantic-function ((t :foreground ,azure)))
    `(eglot-semantic-decorator ((t :foreground ,azure)))
    `(eglot-semantic-operator ((t :foreground ,fg)))
    `(eglot-semantic-regexp ((t :foreground ,cyan)))
    `(eglot-semantic-keyword ((t :inherit nil :weight bold)))
    `(eglot-semantic-modifier ((t :inherit nil :weight bold)))
    `(eglot-semantic-defaultLibrary ((t :foreground ,cyan)))
    `(eglot-semantic-deprecated ((t :foreground ,red)))
    `(eglot-semantic-declaration ((t :inherit nil)))
    `(eglot-semantic-definition ((t :inherit nil)))
    `(eglot-semantic-readonly ((t :inherit nil)))
    `(eglot-semantic-static ((t :inherit nil)))
    `(eglot-semantic-abstract ((t :inherit nil)))
    `(eglot-semantic-async ((t :inherit nil)))
    `(eglot-semantic-modification ((t :inherit nil)))
    `(eglot-semantic-documentation ((t :inherit nil)))
    `(eglot-inlay-hint-face ((t :foreground ,inlay :height 0.85 :weight normal :slant normal)))
    `(elisp-inlay-hints ((t :foreground ,inlay :height 0.85 :weight normal :slant normal)))
    `(eglot-highlight-symbol-face ((t :background ,bg-mid2)))
    `(show-paren-match ((t :background ,bg-mid2 :weight bold)))
    `(line-number-current-line ((t :background ,bg-mid :foreground ,azure :weight bold)))
    `(corfu-default ((t :foreground ,fg :background ,bg-mid)))
    `(corfu-current ((t :foreground ,bg-mid :background ,fg)))
    `(corfu-border ((t :background ,azure)))
    `(corfu-bar ((t :background ,bg-mid2)))
    `(flymake-error ((t :underline (:color ,red :style line))))
    `(flymake-warning ((t :underline (:color ,yellow :style line))))
    `(flymake-note ((t :underline (:color ,blue :style line))))))

(provide 'minischeme)
