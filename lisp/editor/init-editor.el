;; -*- coding: utf-8; lexical-binding: t -*-

;; install expand-region

(use-package expand-region
  :vc (:url "https://github.com/magnars/expand-region.el")
  :bind ("C-=" . er/expand-region))

;; Symbol-at-point occurrences go through the built-in occur: `e' in the
;; *Occur* buffer makes the results editable and writes them back.
(defun riven/occur-symbol ()
  "List the occurrences of the symbol at point in an *Occur* buffer.
With no symbol at point, fall back to a plain `occur' prompt."
  (interactive)
  (let ((symbol (thing-at-point 'symbol)))
    (if symbol
        (occur (concat "\\<" (regexp-quote symbol) "\\>"))
      (call-interactively #'occur))))

(global-set-key (kbd "C-;") #'riven/occur-symbol)

(use-package avy
  :vc (:url "https://github.com/abo-abo/avy")
  :commands (avy-goto-char-2)
  :config
  (avy-setup-default))

(use-package link-hint
  :ensure t
  :commands (link-hint-open-link))

(use-package visual-regexp
  :commands (vr/replace))

;; Editing a file as root uses the built-in TRAMP commands instead of a
;; package: `C-x x @' revisits the current file as root and `@' in Dired
;; opens the file at point as root.

;; Project-wide search and search/replace use the built-in
;; `project-find-regexp' / `project-query-replace-regexp'; their *xref*
;; buffer becomes editable with `e' on Emacs 31.

;; Symbol highlighting uses the built-in hi-lock instead of a package:
;; `M-s h .' highlights the symbol at point, `M-s h u' unhighlights it,
;; `M-s h r' writes a face-prompting regexp, and `M-s .' searches the symbol
;; at point incrementally.

(use-package hl-todo
  :vc (:url "https://github.com/tarsius/hl-todo")
  :hook (prog-mode . hl-todo-mode))

(defun riven/goggles-mode-maybe ()
  "Enable `goggles-mode` only when the package is available."
  (when (fboundp 'goggles-mode)
    (goggles-mode 1)))

(use-package goggles
  :vc (:url "https://github.com/minad/goggles" :branch "main")
  :hook ((prog-mode text-mode) . riven/goggles-mode-maybe)
  :config
  (setq-default goggles-pulse t))

;; Spell checking uses the built-in Flyspell (jinx needed enchant instead);
;; it activates as soon as hunspell or aspell is on PATH.
(defun riven/spell-checker-available-p ()
  "Return non-nil when an ispell backend binary is available."
  (or (executable-find "hunspell")
      (executable-find "aspell")
      (executable-find "ispell")))

(unless (riven/spell-checker-available-p)
  (message "flyspell idle: install hunspell or aspell to enable spell checking."))

(use-package flyspell
  :ensure nil
  :if (riven/spell-checker-available-p)
  :hook ((text-mode . flyspell-mode)
         (prog-mode . flyspell-prog-mode))
  :bind (("M-$" . flyspell-correct-word-before-point)
         ("C-M-$" . ispell-change-dictionary))
  :custom
  (flyspell-issue-message-flag nil)
  (ispell-dictionary "en_US"))

(provide 'init-editor)
