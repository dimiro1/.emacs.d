;;; check-palettes.el --- Check Redshift contrast without a display -*- lexical-binding: t; -*-

(require 'color)
(require 'redshift-palette)

(defun redshift-check--luminance (hex)
  "Return relative luminance from HEX without terminal color approximation."
  (let ((rgb (mapcar (lambda (start)
                       (/ (string-to-number (substring hex start (+ start 2)) 16) 255.0))
                     '(1 3 5))))
    (cadr (apply #'color-srgb-to-xyz rgb))))

(defun redshift-check--contrast (theme colors foreground background minimum)
  "Check FOREGROUND against BACKGROUND in THEME's COLORS for MINIMUM contrast."
  (let* ((fg (redshift-check--luminance (alist-get foreground colors)))
         (bg (redshift-check--luminance (alist-get background colors)))
         (ratio (/ (+ 0.05 (max fg bg)) (+ 0.05 (min fg bg)))))
    (when (< ratio minimum)
      (error "%s: %s on %s has %.2f:1 contrast, expected at least %.1f:1"
             theme foreground background ratio minimum))))

(defun redshift-check-palettes ()
  "Check text, muted elements and special foreground/background pairs."
  (pcase-dolist (`(,theme . ,colors) (redshift-read-palettes))
    (dolist (role redshift-roles)
      ;; Decorative guides and surface colors are not body text.
      (unless (memq role '(guide canvas cursorline panel selection fill fill_ink
                          added removed changed added_text removed_text changed_text))
        (dolist (surface '(canvas cursorline panel selection))
          (redshift-check--contrast
           theme colors role surface
           (cond ((memq role '(faint punct stale)) 3.0)
                 ;; Keep small hints readable on the editing background
                 ;; and current line, and muted on selections and panels.
                 ((and (eq role 'inlay) (memq surface '(selection panel))) 3.0)
                 (t 4.5))))))
    (pcase-dolist (`(,fg ,bg) '((fill_ink fill) (info added) (error removed) (warning changed)))
      (redshift-check--contrast theme colors fg bg 4.5))))
