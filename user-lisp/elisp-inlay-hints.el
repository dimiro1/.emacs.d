;;; elisp-inlay-hints.el --- Inline parameter names for Emacs Lisp -*- lexical-binding: t; -*-

;;; Commentary:
;; Use known signatures without evaluating code from the buffer.
;; Switch detail in one buffer with M-x elisp-inlay-hints-set-level.

;;; Code:

(require 'jit-lock)
(require 'seq)

(defun elisp-inlay-hints--set-option (option value)
  "Set the default for OPTION to VALUE and refresh buffers using it."
  (set-default option value)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (bound-and-true-p elisp-inlay-hints-mode)
                 (not (local-variable-p option)))
        (jit-lock-refontify)))))

(defcustom elisp-inlay-hints-level 'aggressive
  "How much detail to show in Emacs Lisp calls.
Minimal labels literal function arguments.  Balanced adds nested calls
and selected forms.  Aggressive includes variables, macros and the first
argument of a named rest parameter."
  :type '(choice (const minimal) (const balanced) (const aggressive))
  :set #'elisp-inlay-hints--set-option
  :group 'lisp)

(defcustom elisp-inlay-hints-forms
  '(;; Branches, bindings, loops and error handling
    if when unless if-let if-let* when-let when-let* and-let* let let*
    pcase pcase-let pcase-let* dolist dotimes while
    condition-case condition-case-unless-debug unwind-protect
    ;; Buffers, windows and files
    with-current-buffer with-selected-window with-temp-file with-eval-after-load
    goto-char set-window-start set-window-vscroll buffer-substring-no-properties
    expand-file-name directory-files make-temp-file copy-file rename-file write-region
    ;; Search and replacement
    looking-back re-search-forward re-search-backward search-forward search-backward
    string-match string-match-p string-replace replace-match replace-regexp-in-string split-string
    ;; Collections
    plist-get plist-put alist-get gethash puthash mapcar mapconcat
    seq-map seq-find seq-filter seq-remove seq-some seq-every-p seq-reduce seq-sort
    ;; Hooks, prompts and processes
    add-hook remove-hook add-to-list keymap-set completing-read read-string
    call-process process-file run-at-time)
  "Functions, macros and special forms to label in full at the balanced level.
Minimal skips macros.  Aggressive discovers function and macro signatures
automatically.  Neither level uses this list."
  :type '(repeat symbol)
  :set #'elisp-inlay-hints--set-option
  :group 'lisp)

(defcustom elisp-inlay-hints-excluded-functions '(+ - * / = /= < > <= >=)
  "Skip labels on these calls but still label calls within their arguments."
  :type '(repeat symbol)
  :set #'elisp-inlay-hints--set-option
  :group 'lisp)

(defface elisp-inlay-hints
  '((t :inherit shadow :height 0.85 :weight normal :slant normal))
  "Face for inline parameter names."
  :group 'lisp)

(defconst elisp-inlay-hints--literal
  (rx (or "\""
          (seq (or "nil" "t"
                   (seq (opt (any "+-")) (+ digit) (opt "." (* digit))
                        (opt (any "eE") (opt (any "+-")) (+ digit))))
               symbol-end))))

(defconst elisp-inlay-hints--head
  (rx "(" (* space) (group (+ (or (syntax word) (syntax symbol))))))

(defun elisp-inlay-hints--quote-depth (depth)
  "Update backquote DEPTH for the reader prefixes before point.
Return nil for literal data that cannot contain executable forms."
  (save-excursion
    (forward-comment (- (point-max)))
    ;; Each comma escapes one level, including consecutive commas in
    ;; nested templates.  A function-quoted lambda keeps its body live.
    (while (and (> depth 0)
                (or (eq (char-before) ?,)
                    (and (eq (char-before) ?@) (eq (char-before (1- (point))) ?,))))
      (backward-char (if (eq (char-before) ?@) 2 1))
      (setq depth (1- depth))
      (forward-comment (- (point-max))))
    (unless (and (zerop depth) (eq (char-before) ?')
                 (not (eq (char-before (1- (point))) ?#)))
      (- depth (skip-chars-backward "`")))))

(defun elisp-inlay-hints--local-function-p (fn)
  "Check whether the local function definitions at point bind FN."
  (save-excursion
    (when (eq (char-after) ?\()
      (forward-char)
      (forward-comment (point-max))
      (while (and (eq (char-after) ?\()
                  (not (and (looking-at elisp-inlay-hints--head)
                            (eq fn (shorthands-intern-soft (match-string-no-properties 1))))))
        (forward-sexp)
        (forward-comment (point-max)))
      (eq (char-after) ?\())))

(defun elisp-inlay-hints--argument-role (head child fn)
  "Classify CHILD in a call to HEAD, starting at its first argument.
A nil role means ordinary code.  Suppress global hints for a shadowed FN."
  (pcase head
    ((or 'let 'let* 'if-let 'if-let* 'when-let 'when-let* 'and-let* 'pcase-let 'pcase-let*)
     (when (= (point) child) 'bindings))
    ((or 'lambda 'dolist 'dotimes)
     (when (= (point) child) 'binding))
    ((or 'defun 'defmacro 'defsubst 'cl-defun 'cl-defmacro 'cl-defsubst)
     (forward-sexp)
     (forward-comment (point-max))
     (when (= (point) child) 'data))
    ((or 'cl-labels 'cl-flet 'cl-macrolet)
     ;; Unlike cl-labels, cl-flet binds names only in the body.
     (cond ((and (or (eq head 'cl-labels) (/= (point) child))
                 (elisp-inlay-hints--local-function-p fn))
            'data)
           ((= (point) child) 'definitions)))
    ((or 'condition-case 'condition-case-unless-debug)
     (forward-sexp)
     (forward-comment (point-max))
     (when (> child (point)) 'handler))
    ('cond 'clause)
    ('pcase (when (/= (point) child) 'handler))))

(defun elisp-inlay-hints--child-role (role child fn)
  "Classify CHILD given the enclosing list's ROLE while checking FN."
  (pcase role
    ('bindings 'binding)
    ('definitions 'definition)
    ;; The first element is a condition or pattern.  The body is code.
    ('handler
     (forward-char)
     (forward-comment (point-max))
     (when (= (point) child) 'data))
    ((or 'definition 'nil)
     (when (looking-at elisp-inlay-hints--head)
       (let ((head (shorthands-intern-soft (match-string-no-properties 1))))
         (goto-char (match-end 0))
         (forward-comment (point-max))
         (if (eq role 'definition)
             (when (= (point) child) 'data)
           (elisp-inlay-hints--argument-role head child fn)))))))

(defun elisp-inlay-hints--call-p (fn parents)
  "Whether FN at point is a call, given PARENTS from outermost inward."
  (save-excursion
    (let ((path (append parents (list (point))))
          (depth 0) role)
      (while (and path depth (not (eq role 'data)))
        (goto-char (pop path))
        (setq depth (elisp-inlay-hints--quote-depth depth))
        (when (eq depth 0)
          (cond
           ((or (eq (char-after) ?\[)
                ;; The operators inside an rx pattern are not function calls.
                (and (not role) (looking-at-p (rx "(" (* space) (or "quote" "rx") symbol-end))))
            (setq role 'data))
           (path (setq role (elisp-inlay-hints--child-role role (car path) fn))))))
      (and (eq depth 0) (null role)))))

(defun elisp-inlay-hints--callee ()
  "Return the callee at an opening paren and move past its name."
  (when (looking-at elisp-inlay-hints--head)
    (let ((fn (shorthands-intern-soft (match-string-no-properties 1)))
          (after-name (match-end 0))
          (state (syntax-ppss)))
      (when (and fn (fboundp fn) (not (nth 8 state))
                 (not (memq fn elisp-inlay-hints-excluded-functions))
                 (condition-case nil
                     (elisp-inlay-hints--call-p fn (nth 9 state))
                   (scan-error nil)))
        (goto-char after-name)
        fn))))

(defconst elisp-inlay-hints--fallback-signatures
  '((if cond then &rest else)
    (let varlist &rest body)
    (let* varlist &rest body)
    (while test &rest body)
    (dolist spec &rest body)
    (dotimes spec &rest body)
    (unwind-protect bodyform &rest unwindforms))
  "Names for common forms where Emacs reports generic arg1, arg2, etc.")

(defun elisp-inlay-hints--parameters (fn full)
  "Return positional names for FN, including one rest label when FULL."
  (when (or (functionp fn) (and full (or (macrop fn) (special-form-p fn))))
    (let ((args (help-function-arglist fn t)))
      (when (eq (car-safe args) 'arg1)
        (setq args (or (alist-get fn elisp-inlay-hints--fallback-signatures) args)))
      (when (consp args)
        (let ((stop (if full '(&key &aux) '(&rest &body &key &aux))))
          (seq-remove (lambda (arg) (memq arg '(&optional &rest &body)))
                      (seq-take-while (lambda (arg) (not (memq arg stop))) args)))))))

(defun elisp-inlay-hints--show-p (arg full)
  "Whether ARG adds information at point for the current level or FULL call."
  (and (symbolp arg)
       (or full (looking-at-p elisp-inlay-hints--literal)
           (and (eq elisp-inlay-hints-level 'balanced) (eq (char-after) ?\()))
       ;; Compiled signatures may expose only arg1, arg2 and rest.
       (not (string-match-p (rx string-start (or "rest" (seq "arg" (+ digit))) string-end)
                            (symbol-name arg)))
       (not (looking-at-p (concat (regexp-quote (symbol-name arg)) "\\_>")))))

(defun elisp-inlay-hints--annotate (parameter)
  "Display PARAMETER before the argument at point."
  (let ((overlay (make-overlay (point) (1+ (point)) nil t)))
    (overlay-put overlay 'elisp-inlay-hints t)
    (overlay-put overlay 'evaporate t)
    (overlay-put overlay 'before-string
                 (propertize (concat (symbol-name parameter) ": ")
                             'face 'elisp-inlay-hints))))

(defvar-local elisp-inlay-hints--highlighted nil
  "Hint overlays currently sharing the line highlight.")

(defun elisp-inlay-hints--sync-highlight ()
  "Carry the current line's background through inline labels."
  ;; A before-string does not pick up the surrounding hl-line overlay.
  (let* ((line (bound-and-true-p hl-line-overlay))
         (hints (when (and line (overlay-buffer line))
                  (seq-filter (lambda (ov) (overlay-get ov 'elisp-inlay-hints))
                              (overlays-in (overlay-start line) (overlay-end line))))))
    (unless (equal hints elisp-inlay-hints--highlighted)
      (dolist (ov elisp-inlay-hints--highlighted)
        (when (overlay-buffer ov)
          (overlay-put ov 'before-string
                       (propertize (overlay-get ov 'before-string)
                                   'face 'elisp-inlay-hints))))
      (dolist (ov hints)
        (overlay-put ov 'before-string
                     (propertize (overlay-get ov 'before-string)
                                 'face (list 'elisp-inlay-hints (overlay-get line 'face)))))
      (setq elisp-inlay-hints--highlighted hints))))

(defun elisp-inlay-hints--call (start beg end)
  "Label arguments in BEG..END for the call at START."
  (save-excursion
    (goto-char start)
    (let* ((case-fold-search nil)
           (fn (elisp-inlay-hints--callee))
           (full (or (eq elisp-inlay-hints-level 'aggressive)
                     (and (eq elisp-inlay-hints-level 'balanced)
                          (memq fn elisp-inlay-hints-forms))))
           (args (and fn (elisp-inlay-hints--parameters fn full))))
      (when args (forward-comment (point-max)))
      (condition-case nil
          (while (and args (< (point) end)
                      (not (looking-at-p (rx (syntax close-parenthesis)))))
            (let ((arg (pop args)))
              (when (and (<= beg (point)) (elisp-inlay-hints--show-p arg full))
                (elisp-inlay-hints--annotate arg)))
            (when args
              (forward-sexp 1)
              (forward-comment (point-max))))
        ;; An unfinished expression is normal while typing.
        (scan-error nil)))))

;; Dynamically bound by `jit-lock-after-change'.
(defvar jit-lock-start)
(defvar jit-lock-end)

(defun elisp-inlay-hints--extend-change (beg end _old-length)
  "Invalidate the lines touched by an edit between BEG and END."
  ;; Changing a callee can change every label on its line.  Invalidate
  ;; on edit so redisplay can still process long lines in small chunks.
  (save-excursion
    (goto-char beg)
    (setq jit-lock-start (min jit-lock-start (line-beginning-position)))
    (goto-char end)
    (setq jit-lock-end (max jit-lock-end (line-end-position)))))

(defun elisp-inlay-hints--fontify (beg end)
  "Refresh parameter hints in the region being fontified from BEG to END."
  (save-excursion
    (save-match-data
      (remove-overlays beg end 'elisp-inlay-hints t)
      ;; A multiline call can begin before this fontification chunk.
      (dolist (start (nth 9 (syntax-ppss beg)))
        (elisp-inlay-hints--call start beg end))
      (goto-char beg)
      (while (search-forward "(" end t)
        (elisp-inlay-hints--call (1- (point)) beg end))
      (elisp-inlay-hints--sync-highlight))))

(defun elisp-inlay-hints--clear ()
  "Remove all parameter hints, including those outside the restriction."
  (setq elisp-inlay-hints--highlighted nil)
  (save-restriction
    (widen)
    (remove-overlays nil nil 'elisp-inlay-hints t)))

;;;###autoload
(define-minor-mode elisp-inlay-hints-mode
  "Show inline parameter names according to `elisp-inlay-hints-level'."
  :lighter nil
  (if elisp-inlay-hints-mode
      (progn
        (jit-lock-register #'elisp-inlay-hints--fontify t)
        (add-hook 'jit-lock-after-change-extend-region-functions
                  #'elisp-inlay-hints--extend-change nil t)
        (add-hook 'post-command-hook #'elisp-inlay-hints--sync-highlight 90 t)
        (add-hook 'change-major-mode-hook #'elisp-inlay-hints--clear nil t))
    (jit-lock-unregister #'elisp-inlay-hints--fontify)
    (remove-hook 'jit-lock-after-change-extend-region-functions
                 #'elisp-inlay-hints--extend-change t)
    (remove-hook 'post-command-hook #'elisp-inlay-hints--sync-highlight t)
    (remove-hook 'change-major-mode-hook #'elisp-inlay-hints--clear t)
    (elisp-inlay-hints--clear)))

;;;###autoload
(defun elisp-inlay-hints-set-level (level)
  "Use hint LEVEL in the current buffer and refresh its labels."
  (interactive
   (list (intern (completing-read "Hint level: " '("minimal" "balanced" "aggressive")
                                  nil t nil nil (symbol-name elisp-inlay-hints-level)))))
  (setq-local elisp-inlay-hints-level level)
  (when elisp-inlay-hints-mode
    (jit-lock-refontify)))

(provide 'elisp-inlay-hints)
;;; elisp-inlay-hints.el ends here
