;;; miro-utils.el --- Shared display helpers -*- lexical-binding: t; -*-

(defun miro-shorten-path (path width)
  "Return PATH shortened for display in WIDTH columns.
Abbreviate the home directory and elide the middle with an ellipsis
when needed, preserving whole directory names where possible."
  (let* ((text (copy-sequence (abbreviate-file-name path)))
         (size (string-width text)))
    (when (> size width)
      (if (< width 2)
          (put-text-property 0 (length text) 'display (if (> width 0) "…" "") text)
        (let* ((budget (1- width))
               (tail (truncate-string-to-width text size (- size (/ budget 2))))
               (cut (- (length text) (length tail)))
               (boundary (string-match "/." text cut))
               (end (or boundary cut))
               ;; Give any space left over from the suffix to the prefix.
               (head (truncate-string-to-width text (- budget (string-width text end))))
               (dir (file-name-directory head))
               (start (if (and boundary (> (length dir) 2))
                          (length dir)
                        (length head))))
          (put-text-property start end 'display "…" text))))
    text))

(provide 'miro-utils)
