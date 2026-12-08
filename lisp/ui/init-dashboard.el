;; -*- coding: utf-8; lexical-binding: t -*-

;;; init-dashboard.el --- Startup dashboard with recent files and projects

;;; Commentary:
;; The emacs-dashboard package opens a welcome buffer at startup listing
;; recent files, projects and bookmarks.  It gives a purpose to plain
;; `emacs' launches now that the desktop session is disabled by default
;; (see init-session.el); `emacs file.el' and batch starts keep their
;; usual behaviour because `dashboard-setup-startup-hook' only arms its
;; hooks when no file arguments were given.

;;; Code:

;; Variables provided by packages/built-ins loaded at runtime; declared
;; so byte-compiling this file stays warning-free.
(defvar recentf-max-saved-items)
(defvar dashboard-set-heading-icons)
(defvar dashboard-set-file-icons)
(declare-function dashboard-setup-startup-hook "dashboard" ())

;; recentf (built-in) feeds the dashboard "Recent Files" section and
;; `consult-recent-file'; without the minor mode the list stays empty.
;; The history file lands in `user-emacs-directory' (local-dir).
(setq recentf-max-saved-items 50)
(recentf-mode 1)

(use-package dashboard
  :ensure nil                              ; installed in elpa/ by package.el
  :demand t                                ; must arm its startup hooks during init
  :custom
  (dashboard-banner-logo-title "Welcome to RivenEmacs")
  (dashboard-startup-banner 'official)
  (dashboard-center-content t)
  (dashboard-vertically-centered t)
  (dashboard-show-shortcuts t)
  (dashboard-projects-backend 'project-el) ; built-in project.el, not projectile
  (dashboard-items '((recents . 6)
                     (projects . 5)
                     (bookmarks . 5)))
  :config
  ;; File/heading icons reuse the nerd-icons backend init-theme.el sets up.
  (when (locate-library "nerd-icons")
    (setq dashboard-set-heading-icons t
          dashboard-set-file-icons t))
  ;; Switches to the dashboard buffer on `emacs-startup-hook' when Emacs
  ;; starts without command-line file arguments; no-op in batch mode.
  (dashboard-setup-startup-hook))

(provide 'init-dashboard)

;;; init-dashboard.el ends here
