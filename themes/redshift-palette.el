;;; redshift-palette.el --- Read Redshift colors independently of Modus -*- lexical-binding: t; -*-

(require 'json)

(defconst redshift-palette-file
  (expand-file-name "redshift-palettes.json" (file-name-directory (macroexp-file-name))))

(defconst redshift-variants
  '((redshift-midnight . dark) (redshift . dark)
    (redshift-dawn . light) (redshift-paper . light) (redshift-daylight . light)))

(defconst redshift-roles
  '(text strong dim inlay comment doc keyword modifier operator punct string escape regexp
    number constant builtin fn method constructor parameter property event namespace
    type class struct interface enum enumMember typeParameter decorator macro
    annotation stale error warning info note faint canvas cursorline panel selection
    guide fill fill_ink added removed changed added_text removed_text changed_text))

(defun redshift-read-palettes ()
  "Read all variants from disk, giving variant colors priority over shared ones."
  (let ((data (with-temp-buffer
                (insert-file-contents redshift-palette-file)
                (json-parse-buffer :object-type 'alist))))
    (dolist (section data)
      (unless (or (memq (car section) '(dark light)) (assq (car section) redshift-variants))
        (error "Unknown Redshift palette %s" (car section)))
      (pcase-dolist (`(,role . ,value) (cdr section))
        (unless (and (memq role redshift-roles) (stringp value)
                     (string-match-p (rx bos "#" (= 6 xdigit) eos) value))
          (error "Invalid Redshift color %s/%s = %S" (car section) role value))))
    (mapcar
     (pcase-lambda (`(,theme . ,group))
       (let ((palette (append (alist-get theme data) (alist-get group data))))
         (dolist (role redshift-roles)
           (unless (assq role palette)
             (error "Missing Redshift color %s/%s" theme role)))
         (cons theme palette)))
     redshift-variants)))

(provide 'redshift-palette)
