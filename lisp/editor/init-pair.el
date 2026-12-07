;;; -*- coding: utf-8; lexical-binding: t; -*-
;;; init-pair.el --- Delimiter pairing via the built-in Electric Pair mode

;;; Commentary:
;; `electric-pair-mode' inserts and skips matching delimiters in every
;; buffer.  `electric-pair-open-newline-between-pairs' (on by default) gives
;; `{ RET' the newline-and-indent behaviour smartparens used to provide, and
;; tree-sitter modes do not pair `<', so the old per-mode opt-outs are
;; unnecessary.  `C-c c w' rewraps the surrounding pair with
;; `riven/rewrap-pair'.

;;; Code:

(require 'elec-pair)

(electric-pair-mode 1)

(defun riven/rewrap-pair (char)
  "Replace the delimiter pair surrounding point with CHAR and its match.
Paired punctuation closes with `matching-paren'; any other character
(quotes, backquote) closes with itself.  Point is left just after the new
opening delimiter."
  (interactive "cRewrap surrounding pair with: ")
  (let ((closer (or (matching-paren char) char)))
    (up-list -1)                          ; move in front of the opener
    (let ((beg (point)))
      (forward-sexp 1)                    ; move past the closer
      (let ((end (point)))
        (goto-char (1- end))
        (delete-char 1)
        (insert closer)
        (goto-char beg)
        (delete-char 1)
        (insert char)
        (forward-char)))))

(provide 'init-pair)
;;; init-pair.el ends here
