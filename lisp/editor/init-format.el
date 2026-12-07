;;; -*- coding: utf-8; lexical-binding: t -*-
;;; init-format.el --- Config for code format -*- lexical-binding: t; -*-

(defcustom riven/autoformat-max-size (* 3000 80)
  "Buffers larger than this many bytes skip save-time re-indentation.
Reindenting a huge buffer on every save freezes Emacs for too long."
  :type 'integer
  :group 'rivenEmacs)

;; Emacs 31 built-ins replace aggressive-indent: yanked text is reindented
;; where the mode can reindent reliably, and JSON/CSS buffers are reindented
;; when saved.
(customize-set-variable 'electric-indent-actions '(yank))

(defun riven/format--indent-buffer ()
  "Reindent the whole current buffer."
  (indent-region (point-min) (point-max)))

(defun riven/format-enable-save-indent ()
  "Reindent JSON/CSS buffers on save, unless the buffer is too large."
  (when (< (buffer-size) riven/autoformat-max-size)
    (add-hook 'before-save-hook #'riven/format--indent-buffer nil t)))

(dolist (hook '(json-ts-mode-hook css-ts-mode-hook))
  (add-hook hook #'riven/format-enable-save-indent))


(defun riven/apheleia-format-dwim ()
  "Format current region if active, otherwise format the whole buffer."
  (interactive)
  (if (and (use-region-p) (fboundp 'apheleia-format-region))
      (apheleia-format-region (region-beginning) (region-end))
    (apheleia-format-buffer)))

(use-package apheleia
  :ensure t
  :commands (apheleia-format-buffer apheleia-format-region)
  :bind ("C-S-i" . riven/apheleia-format-dwim)
  :config
  ;; Keep shell formatting options consistent with previous setup.
  (setf (alist-get 'riven/shfmt apheleia-formatters)
        '("shfmt" "-i" "4" "-ci"))
  (setf (alist-get 'sh-mode apheleia-mode-alist) 'riven/shfmt)
  (setf (alist-get 'bash-ts-mode apheleia-mode-alist) 'riven/shfmt))


;; 开启 ESLint 的自动修复模式：需要预先在全局安装 eslint_d 包
;; (use-package reformatter
;;   :config
;;   (progn
;;     (reformatter-define eslintd-fix
;;       :program (executable-find "eslint_d")
;;       :args (list "--fix-to-stdout" "--stdin" "--stdin-filename" (buffer-file-name))
;;       :input-file (reformatter-temp-file-in-current-directory "js")
;;       :exit-code-success-p (lambda (code) (or (eq code 1) (eq code 0))))))



(provide 'init-format)
