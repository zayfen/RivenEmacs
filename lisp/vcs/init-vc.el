;; -*- coding: utf-8; lexical-binding: t -*-
;;; init-vc.el --- Git and version control

(use-package magit
  :custom
  (magit-diff-refine-hunk t)
  (magit-revision-show-gravatars t)
  (magit-save-repository-buffers nil)
  ;; Show in new window
  (magit-display-buffer-function #'magit-display-buffer-fullcolumn-most-v1)
  :hook (magit-status-mode . magit-todos-mode))

(keymap-global-unset "C-c M-g")


(use-package magit-todos
  :after magit
  :config
  (magit-todos-mode 1))


(use-package diff-hl
  :hook (find-file    . diff-hl-mode)
  :hook (dired-mode   . diff-hl-dired-mode)
  :hook (vc-dir-mode  . diff-hl-dir-mode)
  :custom
  (diff-hl-draw-borders nil)
  :config
  ;; NOTE: `diff-hl-flydiff-mode' was removed deliberately. It re-runs git on
  ;; every buffer edit to refresh the gutter, which is the dominant per-keystroke
  ;; cost in git repos. Plain `diff-hl-mode' refreshes on save and on
  ;; `magit-pre/post-refresh-hook', which is good enough.
  (add-hook 'magit-pre-refresh-hook #'diff-hl-magit-pre-refresh)
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

(use-package git-timemachine
  :custom
  (git-timemachine-show-minibuffer-details t))

(defalias 'git-hunk-toggle-mode #'diff-hl-show-hunk)
(keymap-global-set "C-c h" #'diff-hl-show-hunk)


(use-package git-modes
  :init
  :mode ("/.dockerignore\\'" . gitignore-mode))

(use-package ediff
  :custom
  ;; Split horizontally
  (ediff-split-window-function #'split-window-horizontally)
  ;; Setup all windows in one frame
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  :config
  (defvar +ediff--saved-window-config nil)

  ;; Save the current window configuration
  (add-hook
   'ediff-before-setup-hook
   (defun +ediff--save-window-config-h ()
     (setq +ediff--saved-window-config (current-window-configuration))))

  ;; Restore the saved window configuration on quit or suspend
  (dolist (hook '(ediff-quit-hook ediff-suspend-hook))
    (add-hook
     hook
     (defun +ediff--restore-window-config-h ()
       (when (window-configuration-p +ediff--saved-window-config)
         (set-window-configuration +ediff--saved-window-config)))
     101))

  (setq ediff-keep-variants nil)
  (setq ediff-make-buffers-readonly-at-startup nil)
  (setq ediff-merge-revisions-with-ancestor t)
  (setq ediff-show-clashes-only t)

  (setq ediff-split-window-function 'split-window-horizontally)
  (setq ediff-window-setup-function 'ediff-setup-windows-plain)

  ;; Always expand org buffers in ediff mode.  `org.el' is loaded lazily
  ;; (via `org-mode-hook'), so the hook must not assume `org-show-all'
  ;; is defined: guard on the buffer's major mode and on Org being loaded.
  (add-hook
   'ediff-prepare-buffer-hook
   (defun +ediff--reveal-org-h ()
     "Unfold folded Org content when Ediff prepares a buffer.
No-op when the buffer is not in `org-mode' or Org is not loaded yet."
     (when (and (derived-mode-p 'org-mode)
                (fboundp 'org-show-all))
       (org-show-all)))))


;; config smerge-mode
(use-package smerge-mode
  :ensure nil
  :init
;;rr  (setq smerge-command-prefix ")

  :config
  ;; https://github.com/alphapapa/unpackaged.el#smerge-mode
  (defhydra hydra/smerge
    (:color pink :hint nil :post (smerge-auto-leave))
    "
^Move^       ^Keep^               ^Diff^                 ^Other^
^^-----------^^-------------------^^---------------------^^-------
_n_ext       _b_ase               _<_: upper/base        _C_ombine
_p_rev       _u_pper              _=_: upper/lower       _r_esolve
^^           _l_ower              _>_: base/lower        _k_ill current
^^           _a_ll                _R_efine
^^           _RET_: current       _E_diff
"
    ("n" smerge-next)
    ("p" smerge-prev)
    ("b" smerge-keep-base)
    ("u" smerge-keep-upper)
    ("l" smerge-keep-lower)
    ("a" smerge-keep-all)
    ("RET" smerge-keep-current)
    ("\C-m" smerge-keep-current)
    ("<" smerge-diff-base-upper)
    ("=" smerge-diff-upper-lower)
    (">" smerge-diff-base-lower)
    ("R" smerge-refine)
    ("E" smerge-ediff)
    ("A" smerge-resolve-all "resolve all")
    ("C" smerge-combine-with-next)
    ("r" smerge-resolve)
    ("k" smerge-kill-current)
    ("q" nil "cancel" :color blue))

  :bind (:map smerge-mode-map
              ("C-c m" . hydra/smerge/body))
  )

;; Make conflict resolution reachable without manually enabling smerge-mode:
;; `magit-merge'/`magit-rebase' visit conflicted files through find-file, and
;; buffers that were already open get another chance after a revert.
(defun riven/smerge-mode-maybe-enable ()
  "Enable `smerge-mode' when the current buffer contains conflict markers."
  (when (and buffer-file-name
             (not (bound-and-true-p smerge-mode))
             (save-excursion
               (goto-char (point-min))
               (re-search-forward "^<<<<<<< " nil t)))
    (smerge-mode 1)))

(add-hook 'find-file-hook #'riven/smerge-mode-maybe-enable)
(add-hook 'after-revert-hook #'riven/smerge-mode-maybe-enable)

(setq ediff-window-setup-function 'ediff-setup-windows-plain)

(provide 'init-vc)
