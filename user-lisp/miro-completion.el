;;; miro-completion.el --- Minibuffer, navigation and completion at point -*- lexical-binding: t; -*-

(use-package vertico
  :custom (vertico-mode t))

(use-package marginalia
  :custom (marginalia-mode t))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion))
     (eglot (styles basic flex))
     (eglot-capf (styles basic flex)))))

(use-package consult
  :bind (("C-x b" . consult-buffer)
         ("C-x p b" . consult-project-buffer)
         ("C-x p g" . consult-ripgrep)
         ("C-c t s" . consult-theme)
         ("M-y"   . consult-yank-pop)
         ("M-g g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-s l" . consult-line)
         ("M-s r" . consult-ripgrep)))

;; Xref remembers point but loses the scroll position.  Give each history
;; marker its own view, even for repeated visits to the same position.
;; Weak keys let Emacs reclaim views when Xref drops their markers.
(defvar miro-completion--xref-views (make-hash-table :test #'eq :weakness 'key)
  "Window starts and pixel offsets keyed by Xref's history markers.")

(defvar xref-history-storage)
(defun miro-completion--xref-save-view (command &rest args)
  "Remember the view that COMMAND adds to the back history."
  ;; Capture the top of the window before M-. moves it.  A marker tracks
  ;; edits above the first visible line, which may be partly scrolled off.
  (let ((history (funcall xref-history-storage))
        (view (cons (copy-marker (window-start)) (window-vscroll nil t))))
    (prog1 (apply command args)
      ;; Xref pushes the origin onto the back stack only after the jump.
      (when-let* ((marker (caar history)))
        (puthash marker view miro-completion--xref-views)))))

(defun miro-completion--xref-restore-view (command)
  "Restore the original view after COMMAND returns to an Xref marker."
  ;; Look up the view before M-, pops the marker, then let Xref switch
  ;; buffers and restore point before adjusting the window.
  (let* ((marker (caar (funcall xref-history-storage)))
         (view (gethash marker miro-completion--xref-views)))
    (prog1 (funcall command)
      (when (and view (eq (marker-buffer (car view)) (current-buffer)))
        ;; Let redisplay keep point visible if the window has shrunk.
        (set-window-start nil (car view) t)
        (set-window-vscroll nil (cdr view) t)))))

(use-package xref
  :defer t
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :config
  (advice-add 'xref-find-definitions :around #'miro-completion--xref-save-view)
  (advice-add 'xref-go-forward :around #'miro-completion--xref-save-view)
  (advice-add 'xref-go-back :around #'miro-completion--xref-restore-view))

(use-package avy
  :bind (("C-:" . avy-goto-char-timer)
         ("C-;" . avy-goto-char-timer))
  :custom
  (avy-all-windows t)
  (avy-keys '(?t ?n ?s ?e ?r ?i ?a ?o))) ; Colemak-DH home row

(use-package expand-region
  :bind (("C-=" . er/expand-region)
         ("C--" . er/contract-region))
  ;; Let repeat-mode handle both directions without a second temporary map.
  :custom (expand-region-fast-keys-enabled nil)
  :init
  (defvar-keymap miro-expand-region-repeat-map
    :repeat t
    "=" #'er/expand-region
    "-" #'er/contract-region))

(defun miro-completion--corfu-auto ()
  "Enable automatic suggestions only for programming buffers."
  (setopt-local corfu-auto t))

(defvar corfu--index)
(defun miro-corfu-return ()
  "Accept an explicit selection, otherwise start a new line."
  (interactive)
  (if (>= corfu--index 0)
      (corfu-insert)
    (corfu-quit)
    (newline)))

(use-package corfu
  :demand t
  :functions (corfu-insert corfu-quit)
  :hook (prog-mode . miro-completion--corfu-auto)
  :bind (:map corfu-map
              ("RET" . miro-corfu-return)
              ("C-n" . corfu-next)
              ("C-p" . corfu-previous))
  :custom
  (corfu-preselect 'prompt)
  (corfu-auto-prefix 2)
  (corfu-auto-delay 0.2)
  (global-corfu-minibuffer nil)
  (global-corfu-mode t)
  :config
  ;; Let our RET command decide whether to accept the current preview.
  (add-to-list 'corfu-continue-commands 'miro-corfu-return))

(use-package corfu-popupinfo
  :after corfu
  :custom
  (corfu-popupinfo-delay '(0.8 . 0.4))
  (corfu-popupinfo-mode t))

(provide 'miro-completion)
