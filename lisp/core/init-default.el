;;; -*- coding: utf-8; lexical-binding: t -*-

(defun +directory-ensure (&rest path-parts)
  "Concatenate PATH-PARTS to construct a path and return it.
Ensure the path exists, if not create it. The exact behavior is to create the
parent directory if the path is a file, and if the path is a directory, create
that directory."
  (let* ((path (mapconcat #'identity path-parts nil))
         (parent-dir (file-name-directory path)))
    (unless (file-directory-p parent-dir)
      (ignore-errors (mkdir parent-dir t))
      (unless (file-directory-p parent-dir)
        (error "Cannot create directory %s" parent-dir)))
    path))

(setq
 make-backup-files nil
 auto-save-default nil
 ;; `package-vc-allow-build-commands' is intentionally left at its default nil:
 ;; enabling it would let :vc packages run arbitrary build commands while
 ;; installing/upgrading.  `init-reader' already guards its `reader' build
 ;; behind `(locate-library "render-core")', and the package is prebuilt.

 ;; No need to see GNU agitprop.
 inhibit-startup-screen t
 ;; No need to remind me what a scratch buffer is.
 initial-scratch-message nil
 ;; Double-spaces after periods is morally wrong.
 sentence-end-double-space nil
 ;; Never ding at me, ever.
 ring-bell-function 'ignore
 ;; Save existing clipboard text into the kill ring before replacing it.
 save-interprogram-paste-before-kill t
 ;; Prompts should go in the minibuffer, not in a GUI.
 use-dialog-box nil
 ;; Fix undo in commands affecting the mark.
 mark-even-if-inactive nil
 ;; Let C-k delete the whole line.
 kill-whole-line t
 ;; accept 'y' or 'n' instead of yes/no
 ;; the documentation advises against setting this variable
 ;; the documentation can get bent imo
 use-short-answers t
 ;; eke out a little more scrolling performance
 fast-but-imprecise-scrolling t
 ;; when I say to quit, I mean quit
 confirm-kill-processes nil
 ;; if native-comp is having trouble, there's not very much I can do
 native-comp-async-report-warnings-errors 'silent
 ;; unicode ellipses are better
 truncate-string-ellipsis "…"
 ;; I want to close these fast, so switch to it so I can just hit 'q'
 help-window-select t
 ;; this certainly can't hurt anything
 delete-by-moving-to-trash t
 ;; keep the point in the same place while scrolling
 scroll-preserve-screen-position t
 ;; more info in completions
 completions-detailed t
 ;; highlight error messages more aggressively
 next-error-message-highlight t
 ;; don't let the minibuffer muck up my window tiling
 read-minibuffer-restore-windows t
 ;; scope save prompts to individual projects
 save-some-buffers-default-predicate 'save-some-buffers-root
 ;; don't keep duplicate entries in kill ring
 kill-do-not-save-duplicates t
 ;; desktop-save-buffer t

 ;; ====== Recent files ======
 ;; Increase the maximum number of saved items
 recentf-max-saved-items 50
 ;; Ignore case when searching recentf files
 recentf-case-fold-search t
 ;; Keep raw absolute paths; avoids costly path handlers in consult/recentf flows.
 recentf-filename-handlers nil
 ;; Exclude some files from being remembered by recentf
 recentf-exclude
 `(,(rx (* anychar)
        (or
         "elfeed-db"
         "eln-cache"
         "/cache/"
         ".maildir/"
         ".cache/"
         "node_modules"
         ".git")
        (* anychar)
        (? (or "html" "pdf" "tex" "epub")))
   ,(rx "/"
        (or "rsync" "ssh" "tmp" "yadm" "sudoedit" "sudo")
        (* anychar)))

 ;; ====== Default directories for builtin packages ======
 auto-save-list-file-prefix (+directory-ensure local-dir "auto-save/")
 abbrev-file-name (concat local-dir "abbrev.el")
 project-list-file (concat local-dir "project-list.el")
 url-configuration-directory (+directory-ensure local-dir "url/")
 url-cookie-file (concat local-dir "url/cookie.el")
 url-history-file (concat local-dir "url/history.el")
 url-cache-directory (+directory-ensure cache-dir "url/")
 save-place-file (concat local-dir "save-place.el")
 savehist-file (concat local-dir "savehist.el")
 org-id-locations-file (concat cache-dir "org/id-locations.el")
 org-persist-directory (+directory-ensure cache-dir "org/persist/")
 org-publish-timestamp-directory (+directory-ensure cache-dir "org/publish/timestamps/")
 org-preview-latex-image-directory (+directory-ensure cache-dir "org/preview/latex-image/")
 recentf-save-file (concat local-dir "recentf-save.el")
 type-break-file-name (concat local-dir "type-break.el")
 bookmark-default-file (concat local-dir "bookmark.el")
 ede-project-placeholder-cache-file (concat local-dir "ede-projects.el")
 kkc-init-file-name (concat local-dir "kkc-init-file.el")
 eshell-directory-name (+directory-ensure local-dir "eshell/")
 eshell-history-file-name (concat local-dir "eshell/history.el")
 eshell-last-dir-ring-file-name (concat local-dir "eshell/last-dir-ring.el")
 eshell-aliases-file (concat local-dir "eshell/aliases")
 eshell-rc-script (concat local-dir "eshell/rc")
 eshell-login-script (concat local-dir "eshell/login")
 calc-settings-file (concat local-dir "calc-settings.el")
 auto-insert-directory (+directory-ensure local-dir "auto-insert/")
 image-dired-dir (+directory-ensure local-dir "image-dired/")
 image-dired-tags-db-file (concat local-dir "image-dired/tags-db.el")
 image-dired-temp-rotate-image-file (concat cache-dir "image-dired/temp-rotate-image")
 eudc-options-file (concat local-dir "eudc-options.el")
 eww-bookmarks-directory (+directory-ensure local-dir "eww/bookmarks/")
 shadow-info-file (concat local-dir "shadow/info.el")
 shadow-todo-file (concat local-dir "shadow/todo.el")
 semanticdb-default-system-save-directory (concat local-dir "semantic/")
 warning-frame-parameters nil           ;To stop Emacs from displaying warnings in a separate frame and instead show them in the echo area (minibuffer)
 )

;; `case-fold-search' and `default-directory' are automatically buffer-local
;; (`local-variable-if-set-p' returns t for both).  Setting them with `setq' in
;; the block above would only affect whichever buffer happened to be current
;; while this file was loaded (normally *scratch*), not the global default.
;; Use `setq-default' so new buffers inherit the intended defaults.
(setq-default case-fold-search nil) ; search case-sensitively by default
;; My source directory - use configuration management.
(setq-default default-directory (rivenEmacs-get-default-directory))

;; Emacs 31 may warn about missing lexical-binding cookie in third-party
;; ELPA files. Keep startup clean by suppressing this specific warning type.
;; `warning-inhibit-types' and `warning-suppress-types' are pre-dumped in
;; loaddefs and always bound here; `warning-suppress-log-types' is only
;; defined inside `warnings.el', which is autoloaded and not yet loaded at
;; this point, so it must stay guarded to avoid a void-variable error.
(add-to-list 'warning-inhibit-types '(files missing-lexbind-cookie))
(add-to-list 'warning-suppress-types '(files missing-lexbind-cookie))
(when (boundp 'warning-suppress-log-types)
  (add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie)))

;; Never mix tabs and spaces. Never use tabs, period.
;; We need the setq-default here because this becomes
;; a buffer-local variable when set.
(setq-default
 indent-tabs-mode nil
 truncate-lines nil
 fill-column 120
 display-line-numbers-width 4
 tab-width 2
 line-spacing 0.18
 )

(set-charset-priority 'unicode)
(prefer-coding-system 'utf-8-unix)

(delete-selection-mode t)
;;(global-display-line-numbers-mode t)
(column-number-mode)
;; savehist is enabled by init-minibuffer.el (`use-package savehist').

;; Highlight the current line in code and prose.  Emacs 31's
;; `global-hl-line-buffers' limits the global mode to the buffers the former
;; prog-mode/text-mode hooks used to target.
(require 'hl-line)
(setq global-hl-line-buffers '(derived-mode . (prog-mode text-mode)))
(global-hl-line-mode 1)

;; Single-key repeats for commands that ship a `repeat-map', e.g. the smerge
;; conflict commands (`C-c m n' followed by `p', `u', `l', ...).
(repeat-mode 1)

(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'conf-mode-hook #'display-line-numbers-mode)


;; Hide/show code blocks, a.k.a. code folding
(add-hook 'conf-mode-hook #'hs-minor-mode)

;; (bind-key "s-<up>" #'ff-find-related-file)
;; (bind-key "C-c a f" #'ff-find-related-file)

(setq require-final-newline t)


(use-package dabbrev
  ;;  :bind* (("M-/" . #'dabbrev-completion))
  :custom
  (dabbrev-check-all-buffers t)
  (dabbrev-case-replace nil))

;; `default-frame-alist' already contains `(fullscreen . maximized)' in
;; early-init.el; do not duplicate it here.

(when (window-system)
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (tooltip-mode -1)
  (pixel-scroll-mode 1))

(setq display-time-format "%Y-%m-%d %H:%M %A")  ; Set the date and time format
(setq display-time-24hr-format t)
(setq display-time-default-load-average nil) ; Do not show load average
(display-time-mode 1)                        ; Enable time display in the modeline

;; (when (eq system-type 'darwin)
;;   (setq ns-auto-hide-menu-bar t))

(add-hook 'compilation-mode-hook 'visual-line-mode)

(minibuffer-depth-indicate-mode)

(recentf-mode 1)
;; (desktop-save-mode 1)
(global-subword-mode 1)


;;improve performance of long file
(setq-default bidi-display-reordering nil)
(setq bidi-inhibit-bpa t
      long-line-threshold 1000
      large-hscroll-threshold 1000
      syntax-wholeline-max 1000)

;; or same as DoomEmacs
;; (setq-default bidi-paragraph-direction 'left-to-right)
;; which-key is enabled by init-which-key.el.  In-buffer completion is owned by
;; corfu (init-completion-ui.el), so `global-completion-preview-mode' is not
;; enabled here: it would duplicate the corfu popup.

;; enable auto revert buffer
(global-auto-revert-mode 1)

(provide 'init-default)
;;; init-default.el ends here
