;;; miro-appearance.el --- Themes, fonts and spacing -*- lexical-binding: t; -*-

(let ((dir (locate-user-emacs-file "themes/")))
  (add-to-list 'custom-theme-load-path dir)
  (add-to-list 'load-path dir))

(defcustom miro-theme-pair '(redshift-midnight redshift-dawn)
  "Preferred themes, dark first."
  :type '(list (symbol :tag "Dark") (symbol :tag "Light"))
  :group 'faces)

(defun miro-toggle-theme ()
  "Switch between the two themes in `miro-theme-pair'."
  (interactive)
  (let ((next (if (custom-theme-enabled-p (car miro-theme-pair))
                  (cadr miro-theme-pair)
                (car miro-theme-pair))))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme next t)))

(keymap-global-set "C-c t t" #'miro-toggle-theme)

(use-package redshift-preview
  :no-require t
  :bind ("C-c t p" . redshift-preview))

;; Face heights are in tenths of a point. Keep the font across theme changes.
(custom-set-faces
 '(default ((((type graphic)) (:family "IosevkaMiro" :width normal :weight normal :height 150)))))

(use-package spacious-padding
  :if (or (display-graphic-p) (daemonp))
  :custom
  (spacious-padding-widths
   '(:internal-border-width 10 :header-line-width 3 :mode-line-width 4
     :custom-button-width 3 :right-divider-width 12
     :scroll-bar-width 8 :fringe-width 8))
  (spacious-padding-mode t))

(provide 'miro-appearance)
