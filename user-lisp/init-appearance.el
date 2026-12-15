;;; init-appearance.el --- Themes, fonts and spacing -*- lexical-binding: t; -*-

(defcustom my-theme-pair
  (if (locate-library "ef-themes")
      '(ef-night ef-day)
    '(modus-vivendi-tinted modus-operandi-tinted))
  "Preferred themes, dark first."
  :type '(list (symbol :tag "Dark") (symbol :tag "Light"))
  :group 'faces)

(defun my-toggle-theme ()
  "Switch between the two themes in `my-theme-pair'."
  (interactive)
  (let ((next (if (custom-theme-enabled-p (car my-theme-pair))
                  (cadr my-theme-pair)
                (car my-theme-pair))))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme next t)))

(load-theme (car my-theme-pair) t)
(keymap-global-set "C-c t t" #'my-toggle-theme)

;; Face heights are in tenths of a point. Keep the font across theme changes.
(custom-set-faces
 '(default ((((type graphic)) (:family "JetBrains Mono" :height 140)))))

(use-package spacious-padding
  :if (or (display-graphic-p) (daemonp))
  :custom
  (spacious-padding-widths
   '(:internal-border-width 10 :header-line-width 3 :mode-line-width 4
     :custom-button-width 3 :right-divider-width 12
     :scroll-bar-width 8 :fringe-width 8))
  (spacious-padding-mode t))

(provide 'init-appearance)
