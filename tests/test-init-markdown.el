;;; test-init-markdown.el --- Tests for Markdown rendering integration -*- lexical-binding: t; -*-

;;; Commentary:
;; `markdown-ts-appear' is wired to the built-in `markdown-ts-mode'; keep
;; the dispatch, grammar sources, rich `C-c l' map, and package hook covered.
;; `etaf-md' provides the rendered reading view behind `C-c l p r' and the
;; live preview behind `C-c l p s'.

;;; Code:

(require 'ert)
(require 'seq)

(defconst riven/test-init-markdown-repo-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the RivenEmacs repository.")

(defun riven/test-init-markdown-file (relative-path)
  "Return the contents of RELATIVE-PATH in the repository."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative-path riven/test-init-markdown-repo-root))
    (buffer-string)))

(defun riven/test-init-markdown-forms (relative-path)
  "Return all top-level forms of RELATIVE-PATH in the repository."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative-path riven/test-init-markdown-repo-root))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defun riven/test-init-markdown-find (tree predicate)
  "Return the first subtree of TREE satisfying PREDICATE, or nil."
  (cond
   ((funcall predicate tree) tree)
   ((consp tree)
    (or (riven/test-init-markdown-find (car tree) predicate)
        (riven/test-init-markdown-find (cdr tree) predicate)))))

(defun riven/test-init-markdown-use-package (package)
  "Return the `use-package' declaration of PACKAGE in init-markdown.el."
  (riven/test-init-markdown-find
   (riven/test-init-markdown-forms "lisp/editor/init-markdown.el")
   (lambda (form)
     (and (consp form)
          (eq (car form) 'use-package)
          (eq (cadr form) package)))))

(ert-deftest riven/markdown-ts-appear-is-wired ()
  "Markdown opens in `markdown-ts-mode' when grammars are ready."
  (let ((config (riven/test-init-markdown-file "lisp/editor/init-markdown.el")))
    (should (string-match-p "(use-package markdown-ts-appear" config))
    (should (string-match-p "markdown-ts-appear-mode" config))
    (should (string-match-p "markdown-ts-mode-maybe" config))
    (should (string-match-p "riven/markdown-install-ts-keys" config))))

(ert-deftest riven/markdown-grammars-are-configured ()
  "The managed tree-sitter list includes both Markdown grammars."
  (let ((treesit-config
         (riven/test-init-markdown-file "lisp/parser/init-treesit.el")))
    (should (string-match-p "(markdown ." treesit-config))
    (should (string-match-p "(markdown-inline ." treesit-config))
    (should (string-match-p "markdown markdown-inline" treesit-config))))

(ert-deftest riven/etaf-md-is-loaded-on-demand ()
  "etaf-md comes from its own archive and loads only when a command runs."
  (let ((declaration (riven/test-init-markdown-use-package 'etaf-md)))
    (should (eq (plist-get (nthcdr 2 declaration) :ensure) t))
    (should (equal (plist-get (nthcdr 2 declaration) :commands)
                   '(etaf-md-open etaf-md-preview)))))

(defun riven/test-init-markdown-package-archives (file)
  "Return the list `package-archives' is set to in the repository FILE."
  (let* ((assignment (riven/test-init-markdown-find
                      (riven/test-init-markdown-forms file)
                      (lambda (form)
                        (and (consp form)
                             (eq (car form) 'setq)
                             (memq 'package-archives form)))))
         (value (plist-get (cdr assignment) 'package-archives)))
    (and (eq (car-safe value) 'quote) (cadr value))))

(ert-deftest riven/etaf-archive-is-registered-in-both-startup-paths ()
  "`early-init.el' and `init.el' offer the archive that publishes etaf-md."
  (let ((early (riven/test-init-markdown-package-archives "early-init.el"))
        (init (riven/test-init-markdown-package-archives "init.el")))
    (should (member '("etaf" . "https://etaf.top/packages/") early))
    (should (member '("etaf" . "https://etaf.top/packages/") init))
    ;; init.el keeps the two lists in sync.
    (should (equal early init))))

(ert-deftest riven/etaf-md-preview-keys-are-bound ()
  "`C-c l p' offers the etaf-md views next to the existing previews."
  (let ((config (riven/test-init-markdown-file "lisp/editor/init-markdown.el")))
    (should (string-match-p "(define-key map (kbd \"p r\") #'etaf-md-open)" config))
    (should (string-match-p "(define-key map (kbd \"p s\") #'etaf-md-preview)" config))
    (should (string-match-p "(define-key map (kbd \"p p\") #'grip-mode)" config))))

(ert-deftest riven/etaf-doc-face-weights-are-translated ()
  "The style etaf-doc derives from a face is advised into Ebox's terms."
  (let ((advice (riven/test-init-markdown-find
                 (riven/test-init-markdown-forms "lisp/editor/init-markdown.el")
                 (lambda (form)
                   (and (consp form) (eq (car form) 'advice-add))))))
    (should (equal advice
                   '(advice-add 'etaf-doc-highlight--face-props :filter-return
                                #'+etaf-doc-css-face-props)))))

(defun riven/test-init-markdown-installed-p (package)
  "Return non-nil when PACKAGE is installed under the repository's `elpa/'."
  (let ((elpa (expand-file-name "elpa/" riven/test-init-markdown-repo-root)))
    (and (file-directory-p elpa)
         (directory-files elpa nil (format "\\`%s\\(-[0-9].*\\)?\\'" package)))))

(defun riven/test-init-markdown-run-child (&rest args)
  "Run ARGS in a batch child Emacs that sees the installed packages.
The child gets the repository on `load-path' and activates `elpa/', but
never installs anything and never loads `init.el'.  Return (STATUS . OUTPUT)."
  (let* ((root riven/test-init-markdown-repo-root)
         (sandbox (file-name-as-directory (make-temp-file "riven-etaf-md-" t))))
    (unwind-protect
        (with-temp-buffer
          (cons (apply #'call-process
                       (concat invocation-directory invocation-name)
                       nil (list (current-buffer) t) nil
                       (append
                        (list "-Q" "--batch"
                              "-L" (expand-file-name "lisp" root)
                              "-L" (expand-file-name "lisp/core" root)
                              "-L" (expand-file-name "lisp/editor" root)
                              "--eval"
                              (prin1-to-string
                               `(progn
                                  (require 'package)
                                  (setq user-emacs-directory ,sandbox)
                                  (setq package-user-dir ,(expand-file-name "elpa" root))
                                  ;; A real session finds the grammars under
                                  ;; `local-dir'; keep that resolution.
                                  (setq treesit-extra-load-path
                                        (list ,(expand-file-name "local/tree-sitter" root)))
                                  (package-initialize)
                                  ;; A test never downloads anything.
                                  (setq treesit-auto-install-grammar nil)
                                  (setq use-package-ensure-function
                                        (lambda (name &rest _)
                                          (unless (package-installed-p name)
                                            (user-error "%s is not installed" name))))
                                  (defalias 'use-package-vc-install #'ignore))))
                        args))
                (buffer-string)))
      (delete-directory sandbox t))))

(defvar riven/test-init-markdown-failed nil
  "Whether a `riven/test-init-markdown-check' failed in this Emacs.")

(defun riven/test-init-markdown-check (label ok &rest detail)
  "Print OK for LABEL with DETAIL, and remember when it is nil."
  (message "%s %s %s" (if ok "PASS" "FAIL") label (mapconcat #'prin1-to-string detail " "))
  (unless ok (setq riven/test-init-markdown-failed t)))

(defun riven/test-init-markdown-child-setup ()
  "Load `init-markdown' in the child and apply the theme's font weights.
`riven/apply-theme-face-overrides' gives `font-lock-keyword-face' a
`semi-bold' weight, which etaf-doc 0.1.2 hands to Ebox unchanged although
Ebox only accepts CSS weights: a code block then fails to render unless
`init-markdown' translates the style."
  (require 'init-markdown)
  (set-face-attribute 'font-lock-keyword-face nil :weight 'semi-bold)
  (set-face-attribute 'font-lock-function-name-face nil :weight 'semi-bold)
  (set-face-attribute 'font-lock-string-face nil :slant 'reverse-italic))

(defun riven/test-init-markdown-shows-p (buffer needle)
  "Return non-nil once the live BUFFER contains NEEDLE."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (string-match-p needle
                         (buffer-substring-no-properties (point-min) (point-max))))))

(defun riven/test-init-markdown-wait (predicate &optional timeout)
  "Call PREDICATE until it returns non-nil or TIMEOUT seconds have passed."
  (let ((end (+ (float-time) (or timeout 10))) result)
    (while (and (< (float-time) end)
                (not (setq result (funcall predicate))))
      (accept-process-output nil 0.1))
    result))

(defun riven/test-init-markdown-error-text (err)
  "Return a short description of the error ERR.
An error raised inside a preview may carry a reactive object whose printed
form is enormous, so only symbols, numbers and short strings are printed."
  (let* ((data (mapcar (lambda (item)
                         (if (or (symbolp item) (numberp item)
                                 (and (stringp item) (< (length item) 300)))
                             item
                           (list 'not-printed (type-of item))))
                       (cdr err)))
         ;; DATA holds only printable values, so formatting it cannot run long.
         (text (error-message-string (cons (car err) data))))
    (truncate-string-to-width
     (substring-no-properties
      (if (equal text "peculiar error")
          (format "%s: %s" (car err) (mapconcat #'prin1-to-string data " "))
        text))
     600)))

(defmacro riven/test-init-markdown-in-child (&rest body)
  "Run BODY in a child Emacs, then report its verdict and exit."
  (declare (indent 0))
  `(condition-case err
       (progn
         ,@body
         (message "RESULT: %s" (if riven/test-init-markdown-failed "FAILED" "ALL PASS"))
         (kill-emacs (if riven/test-init-markdown-failed 1 0)))
     (error (message "RESULT: FAILED %s" (riven/test-init-markdown-error-text err))
            (kill-emacs 1))))

(defun riven/test-init-markdown-grammars-ready-p ()
  "Return non-nil when both Markdown tree-sitter grammars are available."
  (and (fboundp 'treesit-language-available-p)
       (treesit-language-available-p 'markdown)
       (treesit-language-available-p 'markdown-inline)))

(defun riven/test-init-markdown-show-sample (sample)
  "Visit SAMPLE, show it in the selected window and return its buffer.
Keys sent with `execute-kbd-macro' go to the selected window's buffer."
  (let ((source (find-file-noselect sample)))
    (set-window-buffer (selected-window) source)
    source))

(defun riven/test-init-markdown-reading-view-check (sample)
  "Open SAMPLE with `C-c l p r' in this child Emacs and exit with the verdict."
  (riven/test-init-markdown-in-child
    (riven/test-init-markdown-check "etaf-md is autoloaded, not loaded"
                                    (and (fboundp 'etaf-md-open)
                                         (not (featurep 'etaf-md)))
                                    (featurep 'etaf-md))
    (riven/test-init-markdown-child-setup)
    (dolist (mode (delq nil (list #'markdown-mode
                                  ;; The built-in markdown-ts-mode ships no
                                  ;; autoload cookies, so load the library
                                  ;; before using the mode function.
                                  (and (riven/test-init-markdown-grammars-ready-p)
                                       (require 'markdown-ts-mode nil t)
                                       #'markdown-ts-mode))))
      (with-temp-buffer
        (funcall mode)
        (dolist (binding '(("C-c l p r" . etaf-md-open)
                           ("C-c l p s" . etaf-md-preview)
                           ("C-c l p p" . grip-mode)))
          (riven/test-init-markdown-check
           (format "%s runs %s in %s" (car binding) (cdr binding) major-mode)
           (eq (key-binding (kbd (car binding))) (cdr binding))
           (key-binding (kbd (car binding)))))))
    (with-current-buffer (riven/test-init-markdown-show-sample sample)
      (let* ((source (current-buffer))
             (windows (length (window-list)))
             (reading-view nil))
        (when (riven/test-init-markdown-grammars-ready-p)
          (riven/test-init-markdown-check ".md opens in the built-in markdown-ts-mode"
                                          (derived-mode-p 'markdown-ts-mode)
                                          major-mode))
        (execute-kbd-macro (kbd "C-c l p r"))
        (setq reading-view (current-buffer))
        (riven/test-init-markdown-check
         "C-c l p r shows the reading view in this window"
         (and (string-match-p "\\`\\*ETAF Markdown: .*\\*\\'" (buffer-name))
              (eq (window-buffer) reading-view)
              (= (length (window-list)) windows))
         (list (buffer-name) (window-buffer) (length (window-list))))
        ;; etaf-md paints after the command returns.
        (riven/test-init-markdown-wait
         (lambda () (riven/test-init-markdown-shows-p reading-view "bullet item")) 20)
        (dolist (needle '("Rendered heading" "bullet item" "def greet" "hello"))
          (riven/test-init-markdown-check (format "reading view contains %S" needle)
                                          (riven/test-init-markdown-shows-p reading-view needle)))
        (execute-kbd-macro (kbd "q"))
        (riven/test-init-markdown-check
         "q closes the reading view and returns to the source"
         (and (not (buffer-live-p reading-view))
              (eq (current-buffer) source)
              (= (length (window-list)) windows))
         (list (buffer-live-p reading-view) (current-buffer) (length (window-list))))))))

(defun riven/test-init-markdown-live-preview-check (sample)
  "Toggle the live preview of SAMPLE with `C-c l p s' in this child Emacs."
  (riven/test-init-markdown-in-child
    (riven/test-init-markdown-child-setup)
    (with-current-buffer (riven/test-init-markdown-show-sample sample)
      (let ((source (current-buffer))
            (live nil)
            (windows (length (window-list))))
        (execute-kbd-macro (kbd "C-c l p s"))
        (setq live (get-buffer (format "*ETAF Markdown: %s*"
                                       (file-name-nondirectory sample))))
        (riven/test-init-markdown-check
         "C-c l p s opens the live preview beside the source"
         (and (buffer-live-p live)
              (= (length (window-list)) (1+ windows))
              (eq (current-buffer) source))
         (list (and live (buffer-live-p live)) (length (window-list)) (current-buffer)))
        (riven/test-init-markdown-wait
         (lambda () (riven/test-init-markdown-shows-p live "bullet item")) 20)
        (dolist (needle '("Rendered heading" "bullet item" "def greet"))
          (riven/test-init-markdown-check (format "live preview contains %S" needle)
                                          (riven/test-init-markdown-shows-p live needle)))
        (goto-char (point-max))
        (insert "\n\n## Live Heading From Test\n\nA *live* paragraph.\n")
        (riven/test-init-markdown-check
         "the live preview follows an unsaved edit"
         (riven/test-init-markdown-wait
          (lambda () (riven/test-init-markdown-shows-p live "Live Heading From Test")) 10))
        (execute-kbd-macro (kbd "C-c l p s"))
        (riven/test-init-markdown-check
         "C-c l p s toggles the split off"
         (and (= (length (window-list)) windows)
              (eq (current-buffer) source))
         (list (length (window-list)) (current-buffer)
               (and (buffer-live-p live) (buffer-name live))))))))

(defconst riven/test-init-markdown-sample
  "# Rendered heading\n\nA *paragraph*.\n\n- bullet item\n\n```python\ndef greet(name):\n    \"\"\"Hello.\"\"\"\n    return \"hello \" + name\n```\n"
  "Markdown sample rendered by the etaf-md tests.")

(defun riven/test-init-markdown-with-sample (check)
  "Run CHECK on a fresh Markdown sample in a child Emacs.
Return (STATUS . OUTPUT) and assert that the child reported `ALL PASS'."
  (let* ((sample (make-temp-file "riven-etaf-md-" nil ".md"
                                 riven/test-init-markdown-sample))
         (result (riven/test-init-markdown-run-child
                  "-l" (expand-file-name "tests/test-init-markdown.el"
                                         riven/test-init-markdown-repo-root)
                  "--eval" (format "(%s %S)" check sample))))
    (unwind-protect
        (progn
          (ert-info ((cdr result))
            (should (zerop (car result)))
            (should (string-match-p "RESULT: ALL PASS" (cdr result)))
            (should-not (string-match-p "FAIL" (cdr result))))
          result)
      (delete-file sample))))

(ert-deftest riven/etaf-md-reading-view-renders-themed-code ()
  "The reading view renders code highlighted with the theme's font weights.
Runs in a child Emacs against the installed packages, and is skipped while
etaf-md has not been installed."
  (skip-unless (riven/test-init-markdown-installed-p "etaf-md"))
  (riven/test-init-markdown-with-sample 'riven/test-init-markdown-reading-view-check))

(ert-deftest riven/etaf-md-live-preview-follows-the-source ()
  "The live preview splits the window and follows an edit of the source.
Runs in a child Emacs against the installed packages, and is skipped while
etaf-md has not been installed."
  (skip-unless (riven/test-init-markdown-installed-p "etaf-md"))
  (riven/test-init-markdown-with-sample 'riven/test-init-markdown-live-preview-check))

;;; test-init-markdown.el ends here
