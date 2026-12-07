;;; -*- coding: utf-8; lexical-binding: t -*-
;;; init-fold.el --- Config for code fold -*- lexical-binding: t; -*-
;;; Code: fold feature

;; Hideshow is the only folding engine: Emacs 31 folds tree-sitter buffers
;; through their `list' thing and falls back to regexp-based block detection in
;; the remaining programming modes.
(require 'hideshow)

(add-hook 'prog-mode-hook #'hs-minor-mode)
(keymap-global-set "M-i" #'hs-toggle-hiding)

(use-package hideif
  :init
  (dolist (h '(c++-mode-hook c++-ts-mode-hook c-mode-hook c-ts-mode-hook cuda-mode-hook))
      (add-hook h #'hide-ifdef-mode))
  :custom
  (hide-ifdef-shadow t)
  (hide-ifdef-initially t))

(provide 'init-fold)
;;; init-fold.el ends here
