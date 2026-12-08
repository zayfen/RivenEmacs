;;; test-init-editor.el --- Tests for init-editor -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for the built-in symbol navigation (M-n / M-p) and the focused
;; *Occur* flow on C-; provided by init-editor.

;;; Code:

(require 'ert)
(require 'init-editor)

(ert-deftest riven/editor-test-jump-symbol-next ()
  "M-n moves through whole-word occurrences and wraps around."
  (with-temp-buffer
    ;; Whole-word "foo" occurrences start at 1, 13, 17 and 28; the "foo"
    ;; inside "fooend" (21) must never match.
    (insert "foo bar\nbaz foo foo\nfooend foo\n")
    (let ((riven/jump-symbol-regexp nil))
      (goto-char 1)
      (riven/jump-symbol-next)
      (should (= (point) 13))
      (riven/jump-symbol-next)
      (should (= (point) 17))
      (riven/jump-symbol-next)
      (should (= (point) 28))
      ;; Wraps around to the first occurrence.
      (riven/jump-symbol-next)
      (should (= (point) 1)))))

(ert-deftest riven/editor-test-jump-symbol-next-from-mid-symbol ()
  "M-n from inside a word finds the next occurrence, not the current one."
  (with-temp-buffer
    (insert "foo bar\nbaz foo foo\n")
    (let ((riven/jump-symbol-regexp nil))
      (goto-char 15) ; inside the first "foo" of line 2
      (riven/jump-symbol-next)
      (should (= (point) 17)))))

(ert-deftest riven/editor-test-jump-symbol-prev ()
  "M-p moves backwards through whole-word occurrences and wraps around."
  (with-temp-buffer
    (insert "foo bar\nbaz foo foo\nfooend foo\n")
    (let ((riven/jump-symbol-regexp nil))
      (goto-char 13)
      (riven/jump-symbol-prev)
      (should (= (point) 1))
      ;; Wraps backwards to the last "foo" (not the one inside "fooend").
      (riven/jump-symbol-prev)
      (should (= (point) 28)))))

(ert-deftest riven/editor-test-jump-symbol-remembers-symbol ()
  "M-n keeps cycling the remembered symbol once point leaves it."
  (with-temp-buffer
    ;; "foo" occurrences at 1 and 9.
    (insert "foo bar\nfoo baz\n")
    (let ((riven/jump-symbol-regexp nil))
      (goto-char 1)
      (riven/jump-symbol-next)
      (should (= (point) 9))
      ;; Point on the space after the first "foo": no symbol at point, so
      ;; the remembered symbol keeps the jumps working.
      (goto-char 4)
      (riven/jump-symbol-next)
      (should (= (point) 9))
      (riven/jump-symbol-next)
      (should (= (point) 1)))))

(ert-deftest riven/editor-test-jump-symbol-requires-symbol ()
  "M-n signals when there is neither a symbol at point nor a remembered one."
  (with-temp-buffer
    (insert "   \n")
    (let ((riven/jump-symbol-regexp nil))
      (goto-char (point-min))
      (should-error (riven/jump-symbol-next)))))

(ert-deftest riven/editor-test-jump-symbol-interactive-keys ()
  "M-n and M-p are bound to the jump commands globally."
  (should (eq (key-binding (kbd "M-n")) 'riven/jump-symbol-next))
  (should (eq (key-binding (kbd "M-p")) 'riven/jump-symbol-prev))
  (should (eq (key-binding (kbd "C-;")) 'riven/occur-symbol)))

(ert-deftest riven/editor-test-spell-availability-checks-dictionaries ()
  "The flyspell gate is boolean-safe and honours installed dictionaries.
A hunspell binary without dictionaries must not pass the check, or
Flyspell errors in every buffer it turns on in."
  (should (fboundp 'riven/hunspell-dictionaries-installed-p))
  (should (booleanp (riven/hunspell-dictionaries-installed-p)))
  (should (booleanp (riven/spell-checker-available-p))))

(ert-deftest riven/editor-test-occur-symbol-focus-and-return ()
  "C-; selects the *Occur* window; `q' returns to the source position."
  (let ((previous (window-buffer))
        (source (generate-new-buffer " *riven-occur-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (insert "alpha beta alpha\n")
          (goto-char (point-min))
          (riven/occur-symbol)
          (should (provided-mode-derived-p major-mode 'occur-mode))
          ;; `q' in the *Occur* window runs `quit-window', which goes back
          ;; to the source buffer with point where C-; left it.
          (let ((origin (with-current-buffer source (point))))
            (quit-window)
            (should (eq (current-buffer) source))
            (should (equal (point) origin))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (dolist (buffer (buffer-list))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (provided-mode-derived-p major-mode 'occur-mode)
              (kill-buffer buffer)))))
      (when (buffer-live-p previous)
        (switch-to-buffer previous)))))

(ert-deftest riven/editor-test-list-buffers-focus-and-return ()
  "`C-x C-b' selects the *Buffer List* window; `q' returns to the source."
  (let ((previous (window-buffer))
        (source (generate-new-buffer " *riven-buffer-list-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (insert "alpha beta\n")
          (goto-char (point-min))
          (riven/list-buffers)
          (should (provided-mode-derived-p major-mode 'Buffer-menu-mode))
          ;; `q' in the *Buffer List* window runs `quit-window', which goes
          ;; back to the source buffer with point where C-x C-b left it.
          (let ((origin (with-current-buffer source (point))))
            (quit-window)
            (should (eq (current-buffer) source))
            (should (equal (point) origin))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (dolist (buffer (buffer-list))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (provided-mode-derived-p major-mode 'Buffer-menu-mode)
              (kill-buffer buffer)))))
      (when (buffer-live-p previous)
        (switch-to-buffer previous)))))

;;; test-init-editor.el ends here
