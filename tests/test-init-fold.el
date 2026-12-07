;;; test-init-fold.el --- Tests for the folding module -*- lexical-binding: t; -*-

;;; Commentary:
;; Folding is the built-in hideshow.  Emacs 31 folds tree-sitter buffers
;; through their `list' thing and falls back to regexp-based block detection
;; in the remaining programming modes; keep both paths and the `M-i' toggle
;; covered.

;;; Code:

(require 'ert)

(defconst riven/test-init-fold-repo-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the RivenEmacs repository.")

(require 'init-fold)

(defun riven/test-init-fold-toggle (mode text)
  "Toggle folding twice in a MODE buffer holding TEXT; return the visibility log.
Each entry is (INNER-HIDDEN . TAIL-HIDDEN) for the lines carrying those
markers, captured right after each toggle with point back on the block."
  (with-temp-buffer
    (funcall mode)
    (insert text)
    (should hs-minor-mode)
    (let ((report (lambda ()
                    (goto-char (point-min))
                    (search-forward "inner")
                    (let ((inner (and (invisible-p (1- (point))) t)))
                      (search-forward "tail")
                      (cons inner (and (invisible-p (1- (point))) t))))))
      (goto-char (point-min))
      (hs-toggle-hiding)
      (let ((after-hide (funcall report)))
        (goto-char (point-min))
        (hs-toggle-hiding)
        (list after-hide (funcall report))))))

(ert-deftest riven/init-fold-toggles-with-the-built-in-hideshow ()
  "`M-i' toggles the built-in hideshow in programming buffers."
  (should (eq (key-binding (kbd "M-i")) #'hs-toggle-hiding))
  (should (memq #'hs-minor-mode prog-mode-hook)))

(ert-deftest riven/init-fold-folds-regexp-based-blocks ()
  "Modes without a tree-sitter `list' thing fall back to block regexps."
  (should (equal (riven/test-init-fold-toggle
                  #'emacs-lisp-mode
                  "(defun riven/test-outer ()\n  (let ((x 1))\n    (list inner)))\n\n(setq tail 2)\n")
                 '((t . nil) (nil . nil)))))

(ert-deftest riven/init-fold-folds-tree-sitter-blocks ()
  "Tree-sitter buffers fold through their `list' thing."
  (let ((grammar-dir (expand-file-name "local/tree-sitter" riven/test-init-fold-repo-root)))
    (skip-unless (file-directory-p grammar-dir))
    (cl-pushnew grammar-dir treesit-extra-load-path :test #'equal)
    (skip-unless (treesit-language-available-p 'python)))
  (should (equal (riven/test-init-fold-toggle
                  #'python-ts-mode
                  "def outer():\n    if x:\n        return inner\n\ntail = 2\n")
                 '((t . nil) (nil . nil)))))

;;; test-init-fold.el ends here
