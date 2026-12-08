;; -*- coding: utf-8; lexical-binding: t -*-

;; install expand-region

(use-package expand-region
  :vc (:url "https://github.com/magnars/expand-region.el")
  :bind ("C-=" . er/expand-region))

;; Symbol-at-point occurrences go through the built-in occur: `e' in the
;; *Occur* buffer makes the results editable and writes them back.
(defun riven/select-window-with-mode (mode)
  "Select the first window whose buffer's major mode derives from MODE.
Return the selected window, or nil when no window shows such a buffer.
Moves focus into popup lists (*Occur*, *Buffer List*, ...); their `q'
\(`quit-window') then returns to the original buffer and position."
  (when-let* ((window (get-window-with-predicate
                       (lambda (w)
                         (provided-mode-derived-p
                          (buffer-local-value 'major-mode (window-buffer w))
                          mode)))))
    (select-window window)))

(defun riven/occur-symbol ()
  "List the occurrences of the symbol at point in an *Occur* buffer.
With no symbol at point, fall back to a plain `occur' prompt.  Select
the *Occur* window so its keys apply immediately; `q' there quits the
window and returns to this buffer at its current position."
  (interactive)
  (let ((symbol (thing-at-point 'symbol)))
    (if symbol
        (occur (concat "\\<" (regexp-quote symbol) "\\>"))
      (call-interactively #'occur)))
  (riven/select-window-with-mode 'occur-mode))

(global-set-key (kbd "C-;") #'riven/occur-symbol)

(defun riven/list-buffers ()
  "List buffers and select the *Buffer List* window.
`q' in the list runs `quit-window' and returns to the original
buffer and position."
  (interactive)
  (call-interactively #'list-buffers)
  (riven/select-window-with-mode 'Buffer-menu-mode))

(global-set-key (kbd "C-x C-b") #'riven/list-buffers)

;; Jumping between the occurrences of the symbol at point (symbol-overlay
;; used to own these keys) is a plain word search over the current buffer.
(defvar riven/jump-symbol-regexp nil
  "Word-delimited regexp remembered by `riven/jump-symbol-next'/-prev'.
It is refreshed whenever the jump starts from a symbol, so M-n / M-p
keep cycling between its occurrences once point has left it.")

(defun riven/jump-symbol--regexp ()
  "Return the word-delimited regexp for an M-n / M-p symbol jump.
Prefer the symbol at point and remember it; otherwise fall back to the
symbol remembered by the previous jump."
  (or (when-let* ((symbol (thing-at-point 'symbol)))
        (setq riven/jump-symbol-regexp
              (concat "\\<" (regexp-quote symbol) "\\>")))
      riven/jump-symbol-regexp
      (user-error "No symbol at point")))

(defun riven/jump-symbol-next (&optional arg)
  "Move to the next occurrence of the symbol at point.
With ARG, move that many occurrences forward.  The search wraps around
at the end of the buffer."
  (interactive "p")
  (let ((regexp (riven/jump-symbol--regexp)))
    (dotimes (_ (or arg 1))
      ;; Step off the occurrence at point so the search finds the next one.
      (skip-syntax-forward "w_")
      (unless (re-search-forward regexp nil 'move)
        (goto-char (point-min))
        (re-search-forward regexp))
      (goto-char (match-beginning 0)))))

(defun riven/jump-symbol-prev (&optional arg)
  "Move to the previous occurrence of the symbol at point.
With ARG, move that many occurrences backward.  The search wraps
around at the beginning of the buffer."
  (interactive "p")
  (let ((regexp (riven/jump-symbol--regexp)))
    (dotimes (_ (or arg 1))
      (skip-syntax-backward "w_")
      (unless (re-search-backward regexp nil 'move)
        (goto-char (point-max))
        (re-search-backward regexp))
      (goto-char (match-beginning 0)))))

(global-set-key (kbd "M-n") #'riven/jump-symbol-next)
(global-set-key (kbd "M-p") #'riven/jump-symbol-prev)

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
;; it activates when a backend binary *and* its dictionaries are on PATH.
(defun riven/hunspell-dictionaries-installed-p ()
  "Return non-nil when hunspell finds at least one installed dictionary.
Homebrew installs the hunspell binary without any dictionary files;
enabling Flyspell then errors in every buffer, so ask hunspell itself
(`hunspell -D' lists an absolute path per available dictionary on
stderr) before trusting the binary alone."
  (when-let* ((hunspell (executable-find "hunspell"))
              (output (with-output-to-string
                        (with-current-buffer standard-output
                          (ignore-errors
                            (call-process hunspell nil '(t t) nil "-D"))))))
    (and (string-match-p "AVAILABLE DICTIONARIES[^\n]*\n/" output)
         t)))

(defun riven/spell-checker-available-p ()
  "Return non-nil when an ispell backend with dictionaries is available."
  (or (riven/hunspell-dictionaries-installed-p)
      (executable-find "aspell")
      (executable-find "ispell")))

(unless (riven/spell-checker-available-p)
  (message "flyspell idle: install hunspell dictionaries (en_US.aff and en_US.dic in ~/Library/Spelling) to enable spell checking."))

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
