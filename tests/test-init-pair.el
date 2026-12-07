;;; test-init-pair.el --- Tests for init-pair -*- lexical-binding: t; -*-

;;; Commentary:
;; Pairing is the built-in `electric-pair-mode'; keep the mode, the
;; `{ RET' newline behaviour and `riven/rewrap-pair' covered.

;;; Code:

(require 'ert)

(defconst rivenEmacs-pair-test-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the RivenEmacs repository.")

(require 'init-pair)

(ert-deftest rivenEmacs-pair-test-electric-pair-mode-is-on ()
  "Delimiters pair through the built-in Electric Pair mode."
  (should (bound-and-true-p electric-pair-mode))
  ;; `{ RET' keeps opening a newline between the pair.
  (should electric-pair-open-newline-between-pairs))

(ert-deftest rivenEmacs-pair-test-rewrap-replaces-the-surrounding-pair ()
  "`riven/rewrap-pair' rewrites the delimiters around point."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(alpha beta)")
    (goto-char (+ (point-min) 7))          ; inside the list
    (riven/rewrap-pair ?\[)
    (should (equal (buffer-string) "[alpha beta]"))
    (goto-char (+ (point-min) 3))
    (riven/rewrap-pair ?\()
    (should (equal (buffer-string) "(alpha beta)")))
  (with-temp-buffer
    ;; Braces are delimiters here; in `emacs-lisp-mode' `{` is punctuation
    ;; and `matching-paren' would close it with itself.
    (css-mode)
    (insert "{alpha beta}")
    (goto-char (+ (point-min) 4))
    (riven/rewrap-pair ?\()
    (should (equal (buffer-string) "(alpha beta)"))
    (goto-char (+ (point-min) 6))
    (riven/rewrap-pair ?\{)
    (should (equal (buffer-string) "{alpha beta}"))))

;;; test-init-pair.el ends here
