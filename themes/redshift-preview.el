;;; redshift-preview.el --- Inspect the saved palettes without switching themes -*- lexical-binding: t; -*-

(require 'redshift-faces)

(defun redshift-preview--sample (theme colors)
  "Show THEME with a code sample rendered from COLORS."
  (cl-labels
      ((paint (role text &optional style)
         (propertize text 'face `(:foreground ,(alist-get role colors) ,@style)))
       (line (surface &rest pieces)
         (let ((start (point)))
           (insert "  ")
           (dolist (piece pieces)
             (pcase piece
               ((pred stringp) (insert piece))
               (`(,role ,text . ,style) (insert (paint role text style)))))
           (insert "\n")
           (add-face-text-property
            start (point) `(:background ,(alist-get surface colors)
                            :foreground ,(alist-get 'text colors) :extend t) t))))
    (let ((slant (if redshift-italics 'italic 'normal)))
      (line 'panel `(strong ,(symbol-name theme) :weight bold)
            "    " `(dim ,(alist-get 'canvas colors)))
      (line 'canvas '(annotation "┊ Keep only products in stock."))
      (line 'canvas `(comment "// Quantities are in whole units." :slant ,slant))
      (line 'canvas `(doc "/** Return true for visible items with stock. */" :slant ,slant))
      (line 'canvas '(keyword "function ") '(fn "inStock" :weight bold) '(punct "(")
            `(parameter "item" :slant ,slant) '(punct ": ") '(type "Product") '(punct ") {"))
      (line 'cursorline "    " '(keyword "return ") `(parameter "item" :slant ,slant)
            '(punct ".") '(property "stock") '(operator " > ") '(number "0")
            '(operator " && ") `(parameter "item" :slant ,slant)
            '(punct ".") '(method "status") '(punct "() ")
            '(operator "!== ") '(string "\"hidden\"") '(punct ";"))
      (line 'canvas '(punct "}"))
      (line 'canvas '(fn "inStock") '(punct "(")
            '(inlay "item: " :height 0.85 :weight normal :slant normal)
            '(text "product") '(punct ");"))
      (line 'selection '(error "Error") "     " '(warning "Warning") "     " '(info "Info")
            "     " '(note "Hint") "     " '(stale "┊ Outdated annotation"))
      (line 'removed '(error "− return item.stock >= 0;"))
      (line 'added '(info "+ return item.stock > 0;"))
      (insert "\n"))))

(defun redshift-preview--table (palettes)
  "Compare swatches and hexadecimal values across PALETTES."
  (insert (format "%-16s" "Role"))
  (dolist (entry palettes)
    (insert (format "%-12s" (capitalize (string-remove-prefix "redshift-" (symbol-name (car entry)))))))
  (insert "\n")
  (dolist (role redshift-roles)
    (insert (format "%-16s" role))
    (dolist (entry palettes)
      (let ((color (alist-get role (cdr entry))))
        (insert (propertize "  " 'face `(:background ,color)) " " color "  ")))
    (insert "\n")))

(defun redshift-preview--refresh (&rest _)
  "Repaint the preview from the saved JSON, preserving the current position."
  (let ((palettes (redshift-read-palettes))
        (inhibit-read-only t)
        (pos (point)))
    (erase-buffer)
    (insert "Redshift    g Refresh    q Close    C-c t s Try a theme\n\n")
    (pcase-dolist (`(,name . ,palette) palettes)
      (redshift-preview--sample name palette))
    (redshift-preview--table palettes)
    (goto-char (min pos (point-max)))
    (set-buffer-modified-p nil)))

(defun redshift-preview ()
  "Compare all five Redshift palettes.  Press g to reread the JSON."
  (interactive)
  (let ((buffer (get-buffer-create "*Redshift*")))
    (with-current-buffer buffer
      (special-mode)
      (setq-local revert-buffer-function #'redshift-preview--refresh
                  truncate-lines t)
      (redshift-preview--refresh))
    (pop-to-buffer buffer)))

(provide 'redshift-preview)
