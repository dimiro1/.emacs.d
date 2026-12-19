;;; elisp-inlay-hints-tests.el --- Inline parameter labels -*- lexical-binding: t; -*-

(require 'ert)
(require 'elisp-inlay-hints)

(defun elisp-inlay-hints-test--text ()
  "Return the buffer text with parameter hints rendered in place."
  (jit-lock-fontify-now)
  (with-output-to-string
    (dotimes (i (buffer-size))
      (dolist (overlay (overlays-at (1+ i)))
        (when (overlay-get overlay 'elisp-inlay-hints)
          (princ (overlay-get overlay 'before-string))))
      (write-char (char-after (1+ i))))))

(ert-deftest elisp-inlay-hints-positional-literals ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (should elisp-inlay-hints-mode)
    (elisp-inlay-hints-set-level 'minimal)
    (insert "(set-window-start nil (car view) t)\n"
            "(substring (substring \"abcd\" 0 3) ; start\n  -2 nil)")
    (set-buffer-modified-p nil)
    (let ((source (buffer-string)))
      (should (equal (elisp-inlay-hints-test--text)
                     (concat "(set-window-start window: nil (car view) noforce: t)\n"
                             "(substring (substring string: \"abcd\" from: 0 to: 3)"
                             " ; start\n  from: -2 to: nil)")))
      (should-not (buffer-modified-p))
      (should (equal (buffer-string) source))
      (elisp-inlay-hints-mode -1)
      (should (equal (elisp-inlay-hints-test--text) source)))))

(ert-deftest elisp-inlay-hints-ignore-data-and-unknown-parameters ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert ";; (substring text 1)\n\"(substring text 2)\"\n"
            "'(substring text 3) (quote (substring text 4))\n"
            "[(substring text 5)] `((substring text 6))\n"
            "(defun example (length size) size) (lambda (list code) code)\n"
            "(elisp-inlay-hints-test-unknown 1) (rx (any \"+-\") (+ digit))")
    (should (equal (elisp-inlay-hints-test--text) (buffer-string)))))

(ert-deftest elisp-inlay-hints-executable-parts-of-quoted-forms ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "#'(lambda (length) (substring x 1))\n"
            "`((length a) ,(length b) ,@(length c) ,\n (length d))\n"
            "`(a `(b ,(length x) ,,(length y)))\n"
            "'(a `(b ,(length z)))")
    (should (equal (elisp-inlay-hints-test--text)
                   (concat "#'(lambda (length) (substring string: x from: 1))\n"
                           "`((length a) ,(length sequence: b) ,@(length sequence: c) ,\n"
                           " (length sequence: d))\n"
                           "`(a `(b ,(length x) ,,(length sequence: y)))\n"
                           "'(a `(b ,(length z)))")))))

(ert-deftest elisp-inlay-hints-clauses-and-handler-bodies ()
  (with-temp-buffer
    (emacs-lisp-mode)
    ;; Isolate the nested calls from the macros' own signatures.
    (setq-local elisp-inlay-hints-excluded-functions
                '(condition-case condition-case-unless-debug cond pcase))
    (insert "(condition-case err (length xs) (error (message \"failed\")))\n"
            "(condition-case-unless-debug nil (run) ((error quit) (length xs)))\n"
            "(cond (length (length xs)) ((length ys) t))\n"
            "(pcase (length xs) (length (length ys)))")
    (should (equal (elisp-inlay-hints-test--text)
                   (concat "(condition-case err (length sequence: xs) "
                           "(error (message format-string: \"failed\")))\n"
                           "(condition-case-unless-debug nil (run) "
                           "((error quit) (length sequence: xs)))\n"
                           "(cond (length (length sequence: xs)) ((length sequence: ys) t))\n"
                           "(pcase (length sequence: xs) (length (length sequence: ys)))")))))

(ert-deftest elisp-inlay-hints-local-function-scope ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local elisp-inlay-hints-excluded-functions '(cl-labels cl-flet))
    (insert "(cl-labels ((other (x) (length x)) (length (list n) (length list n)))\n"
            "  (length (substring xs 1) n))\n"
            "(cl-flet ((length (list n) (length list))) (length foo n))\n"
            "(length foo)")
    (should (equal (elisp-inlay-hints-test--text)
                   (concat "(cl-labels ((other (x) (length x)) (length (list n) (length list n)))\n"
                           "  (length (substring string: xs from: 1) n))\n"
                           "(cl-flet ((length (list n) (length sequence: list))) (length foo n))\n"
                           "(length sequence: foo)")))))

(ert-deftest elisp-inlay-hints-balanced-forms-and-bindings ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (elisp-inlay-hints-set-level 'balanced)
    (insert "(let ((length 2)) (if ready x y))\n"
            "(let (length n) n) (dolist (list items) list)\n"
            "(when-let* ((buf (find))) (with-current-buffer buf (run)))\n"
            "(seq-find test rows) (string-match pattern text)")
    (should (equal (elisp-inlay-hints-test--text)
                   (concat "(let varlist: ((length 2)) body: (if cond: ready then: x else: y))\n"
                           "(let varlist: (length n) body: n) (dolist spec: (list items) body: list)\n"
                           "(when-let* varlist: ((buf (find))) body: "
                           "(with-current-buffer buffer-or-name: buf body: (run)))\n"
                           "(seq-find pred: test sequence: rows) (string-match regexp: pattern string: text)")))))

(ert-deftest elisp-inlay-hints-levels ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(substring text (point) 3) (goto-char position) (when ready (run))")
    (should (equal (elisp-inlay-hints-test--text)
                   (concat "(substring string: text from: (point) to: 3) "
                           "(goto-char position) (when cond: ready body: (run))")))
    (elisp-inlay-hints-set-level 'balanced)
    (should (equal (elisp-inlay-hints-test--text)
                   "(substring text from: (point) to: 3) (goto-char position) (when cond: ready body: (run))"))
    (elisp-inlay-hints-set-level 'minimal)
    (should (equal (elisp-inlay-hints-test--text)
                   "(substring text (point) to: 3) (goto-char position) (when ready (run))"))))

(ert-deftest elisp-inlay-hints-exclusions-and-nested-calls ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local elisp-inlay-hints-excluded-functions '(message -))
    (insert "(message \"%s\" (goto-char pos))\n"
            "(forward-comment (- (point-max)))\n"
            "(looking-back (rx (any \"+-\")) (line-beginning-position))")
    (should (equal (elisp-inlay-hints-test--text)
                   (concat "(message \"%s\" (goto-char position: pos))\n"
                           "(forward-comment count: (- (point-max)))\n"
                           "(looking-back regexp: (rx (any \"+-\")) limit: (line-beginning-position))")))))

(ert-deftest elisp-inlay-hints-discover-macro-without-expanding ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (cl-letf (((symbol-function 'elisp-inlay-hints-test-with-resource)
               (cons 'macro (lambda (resource &optional policy &rest body)
                              (error "Unexpected macro expansion")))))
      (insert "(elisp-inlay-hints-test-with-resource handle (choose) (fetch) (save))")
      (should (equal (elisp-inlay-hints-test--text)
                     "(elisp-inlay-hints-test-with-resource resource: handle policy: (choose) body: (fetch) (save))")))))

(ert-deftest elisp-inlay-hints-if-let-branches-in-scratch ()
  (with-temp-buffer
    (lisp-interaction-mode)
    (elisp-inlay-hints-set-level 'balanced)
    (insert "(if-let* ((err (plist-get status :error)))\n"
            "    (message \"Failed: %s\" err)\n"
            "  (goto-char url-http-end-of-headers)\n"
            "  (handle-response))")
    (let ((expected (concat "(if-let* varlist: ((err (plist-get plist: status prop: :error)))\n"
                            "    then: (message format-string: \"Failed: %s\" err)\n"
                            "  else: (goto-char position: url-http-end-of-headers)\n"
                            "  (handle-response))")))
      (should (equal (elisp-inlay-hints-test--text) expected))
      ;; Refresh just the middle of the call, as when scrolling.
      (goto-char (point-min))
      (forward-line 2)
      (jit-lock-refontify (point) (line-end-position))
      (should (equal (elisp-inlay-hints-test--text) expected)))
    (erase-buffer)
    (insert "(if-let* ((x value)) x)")
    (should (equal (elisp-inlay-hints-test--text) "(if-let* varlist: ((x value)) then: x)"))))

(ert-deftest elisp-inlay-hints-customization-refreshes-existing-buffers ()
  (let ((level (default-value 'elisp-inlay-hints-level))
        (forms (default-value 'elisp-inlay-hints-forms))
        (excluded (default-value 'elisp-inlay-hints-excluded-functions)))
    (unwind-protect
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert "(substring xs 1)")
          (should (equal (elisp-inlay-hints-test--text) "(substring string: xs from: 1)"))
          (setopt elisp-inlay-hints-level 'minimal)
          (should (equal (elisp-inlay-hints-test--text) "(substring xs from: 1)"))
          (elisp-inlay-hints-set-level 'balanced)
          (setopt elisp-inlay-hints-level 'aggressive)
          (should (eq elisp-inlay-hints-level 'balanced))
          (should (equal (elisp-inlay-hints-test--text) "(substring xs from: 1)"))
          (setopt elisp-inlay-hints-forms '(substring))
          (should (equal (elisp-inlay-hints-test--text) "(substring string: xs from: 1)"))
          (setopt elisp-inlay-hints-excluded-functions '(substring))
          (should (equal (elisp-inlay-hints-test--text) "(substring xs 1)")))
      (setopt elisp-inlay-hints-level level
              elisp-inlay-hints-forms forms
              elisp-inlay-hints-excluded-functions excluded))))

(ert-deftest elisp-inlay-hints-fontify-long-lines-in-chunks ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (dotimes (_ 2000) (insert "(substring s 1 3) "))
    ;; Split the first call between the string and its offsets.
    (jit-lock-fontify-now 1 13)
    (let ((first (car (overlays-at 12))))
      (should (equal (overlay-get first 'before-string) "string: "))
      (should-not (overlays-in 13 (point-max)))
      (jit-lock-fontify-now 13 19)
      (should (eq first (car (overlays-at 12))))
      (should (equal (get-char-property 14 'before-string) "from: "))
      (should (equal (get-char-property 16 'before-string) "to: "))
      (should-not (overlays-in 19 (point-max))))))

(ert-deftest elisp-inlay-hints-refresh-while-editing ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (elisp-inlay-hints-set-level 'minimal)
    (insert "(substring text 1")
    (should (equal (elisp-inlay-hints-test--text) "(substring text from: 1"))
    (goto-char 2)
    (delete-char (length "substring"))
    (insert "make-string")
    (should (equal (elisp-inlay-hints-test--text) "(make-string text init: 1"))
    (goto-char (point-max))
    (insert "0)")
    (should (equal (elisp-inlay-hints-test--text) "(make-string text init: 10)"))
    (fundamental-mode)
    (should (equal (elisp-inlay-hints-test--text) (buffer-string)))))

(ert-deftest elisp-inlay-hints-follow-line-highlight ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(goto-char pos)\n(goto-char pos)\n")
    (goto-char (point-min))
    (hl-line-highlight)
    (jit-lock-fontify-now)
    (cl-flet ((label-face (line)
                (save-excursion
                  (goto-char (point-min))
                  (forward-line line)
                  (search-forward "(goto-char ")
                  (let ((label (get-char-property (point) 'before-string)))
                    (get-text-property 0 'face label)))))
      (should (equal (label-face 0) '(elisp-inlay-hints hl-line)))
      (should (eq (label-face 1) 'elisp-inlay-hints))
      (forward-line 1)
      (hl-line-highlight)
      (elisp-inlay-hints--sync-highlight)
      (should (eq (label-face 0) 'elisp-inlay-hints))
      (should (equal (label-face 1) '(elisp-inlay-hints hl-line)))
      (hl-line-mode -1)
      (elisp-inlay-hints--sync-highlight)
      (should (eq (label-face 1) 'elisp-inlay-hints)))))
