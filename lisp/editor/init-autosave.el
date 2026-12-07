;;; -*- coding: utf-8; lexical-binding: t; -*-
;;; init-autosave.el --- Visited-file autosave via the built-in mode

;;; Commentary:
;; `auto-save-visited-mode' periodically writes file-visiting buffers to
;; their files (no separate auto-save files), replacing super-save.  Trailing
;; whitespace is trimmed on save through the built-in buffer-local
;; `delete-trailing-whitespace-mode'.

;;; Code:

(use-package files
  :ensure nil
  :custom
  (auto-save-visited-interval 1)
  (auto-save-visited-predicate
   (lambda ()
     ;; Keep encrypted files out of automatic saves, as super-save did.
     (and buffer-file-name
          (not (string-match-p "\\.gpg\\'" buffer-file-name)))))
  :config
  (auto-save-visited-mode 1))

;; Trim trailing whitespace whenever a code or prose buffer is saved.
(dolist (hook '(prog-mode-hook text-mode-hook))
  (add-hook hook #'delete-trailing-whitespace-mode))

(provide 'init-autosave)
;;; init-autosave.el ends here
