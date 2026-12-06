;;; early-init.el --- early initialization tweaks -*- lexical-binding: t; -*-

;; begin - treesit cache to avoid repeated checks
;; (defvar riven/treesit-cache (make-hash-table :test 'eq))

;; (defun riven/treesit-cached-check (orig-fn lang &rest args)
;;   "Cache wrapper for treesit check functions."
;;   (if (hash-table-p riven/treesit-cache)
;;       (or (gethash lang riven/treesit-cache)
;;           (let* ((start-time (current-time))
;;                  (result (apply orig-fn lang args)))
;;             (puthash lang result riven/treesit-cache)
;;             (message "[treesit] %s -> %s (%.3fs)"
;;                      lang
;;                      (if result "✓" "✗")
;;                      (float-time (time-since start-time)))
;;             result))
;;     (apply orig-fn lang args)))

;; ;; Only advice treesit-language-available-p (the main one used by treesit-auto)
;; (advice-add 'treesit-language-available-p :around #'riven/treesit-cached-check)
;; end

(setq
 package-enable-at-startup t            ;; set to true, so need not to call package-initialize any more.
 use-package-verbose 1
 ;; Defer loading packages by default, use `:demand' to force loading a package
 use-package-always-defer t 
 use-package-always-ensure t
 gc-cons-threshold most-positive-fixnum
 gc-cons-percentage 0.6
 load-prefer-newer noninteractive
 default-frame-alist '((tool-bar-lines . 0)
                       (menu-bar-lines . 0)
                       (vertical-scroll-bars)
                       (mouse-color . "blue")
                       (left-fringe . 4)
                       (right-fringe . 4)
                       (undecorated-round . t) ; round corner
                       (fullscreen . maximized))
 tool-bar-mode nil
 menu-bar-mode nil
 scroll-bar-mode nil
 create-lockfiles nil
 warning-minimum-level :error
 read-process-output-max (* 1024 1024)
 inhibit-compacting-font-caches t
 ;; jit-lock-defer-time 0.1
 inhibit-automatic-native-compilation t
 )

;; do some GC stuff
(defvar config:file-name-handler-alist-cache file-name-handler-alist)
(setq file-name-handler-alist nil)
(defun config:restore-post-init-settings ()
  (setq gc-cons-threshold 16777216 ; 16mb
        gc-cons-percentage 0.1)
  (setq file-name-handler-alist config:file-name-handler-alist-cache))
(add-hook 'emacs-startup-hook #'config:restore-post-init-settings)
;;(add-hook 'after-init-hook #'(lambda () (setq gc-cons-threshold 800000)))

(defun config:defer-gc ()
  (setq gc-cons-threshold most-positive-fixnum))
(defun config:-do-restore-gc ()
  (setq gc-cons-threshold 16777216))
(defun config:restore-gc ()
  (run-at-time 1 nil #'config:-do-restore-gc))

(add-hook 'minibuffer-setup-hook #'config:defer-gc)
(add-hook 'minibuffer-exit-hook #'config:restore-gc)
;; END  do some GC stuff


(advice-add 'tool-bar-setup :override #'ignore)

;; NOTE: these are guarded by `boundp' intentionally — NOT for version
;; compatibility, but for *load order*. `early-init.el' runs before
;; `warnings.el' is preloaded, so `warning-suppress-log-types' is still
;; void here. `warning-suppress-types' happens to be pre-bound, but we
;; guard both for symmetry and to avoid a `void-variable' crash if the
;; preload set ever changes.
(if (boundp 'warning-suppress-log-types)
    (add-to-list 'warning-suppress-log-types '(unlock-file)))
(if (boundp 'warning-suppress-types)
    (add-to-list 'warning-suppress-types '(unlock-file)))

;; load env
(load (expand-file-name "lisp/env.el" (file-name-directory (file-truename (or load-file-name (buffer-file-name))))) nil t)

(setq user-emacs-directory local-dir)
(setq package-user-dir repo-dir)
(setq load-path (append (list lisp-dir) load-path))
(setq load-path (append (list repo-dir) load-path))


(setq custom-file (concat root-dir "custom.el"))
(when (file-exists-p custom-file)
  (load custom-file))


;; use <command> key as <meta>
(setq mac-option-key-is-meta nil
      mac-command-key-is-meta t
      mac-command-modifier 'meta
      mac-option-modifier 'none)


;; Use HTTPS for package archives.  Do not downgrade GnuTLS here: the old
;; "NORMAL:-VERS-TLS1.3" override weakened transport security for every
;; network connection, not just the ELPA mirrors.
;;
;; NOTE: `package-check-signature' is intentionally left at its default
;; (`allow-unsigned') because MELPA does not sign its packages, while GNU and
;; Nongnu do.  Users who only install from signed archives can set it to
;; `all' or `good' for a stricter supply chain.
;;
;; `etaf' is the upstream archive that publishes `etaf-md' and its
;; dependencies (etaf, etaf-ui, etaf-doc, etaf-media, ebox, ecss); none of
;; them are on GNU/Nongnu ELPA or MELPA.  Keep this list in sync with init.el.
(setq package-archives '(("gnu"    . "https://mirrors.tuna.tsinghua.edu.cn/elpa/gnu/")
                         ("nongnu" . "https://mirrors.tuna.tsinghua.edu.cn/elpa/nongnu/")
                         ("melpa"  . "https://mirrors.tuna.tsinghua.edu.cn/elpa/melpa/")
                         ("etaf"   . "https://etaf.top/packages/")))

(defun riven/initialize-package-system ()
  "Initialize package.el after RivenEmacs package directories are configured."
  (require 'package)
  (unless package--initialized
    (package-initialize)))

(riven/initialize-package-system)

;; Auto-refresh package archives if index is missing (e.g., after deleting elpa/)
(defun riven/package-refresh-if-missing ()
  "Refresh package archives if archive-contents is missing."
  (unless (file-exists-p (concat repo-dir "archives/melpa/archive-contents"))
    (message "Package index missing, refreshing...")
    (package-refresh-contents)))
(add-hook 'after-init-hook #'riven/package-refresh-if-missing 5)

(when (featurep 'native-compile)
  (setq
   native-comp-async-report-warnings-errors 'silent
   native-comp-verbose 0 		; Turn off verbose messages in production
   native-comp-debug 0 			; Turn off debug messages in production
   ;; Make native compilation happens asynchronously.
   native-comp-jit-compilation nil)

  ;; Set the right directory to store the native compilation cache to avoid
  ;; messing with "~/.emacs.d/".
  (startup-redirect-eln-cache (concat local-dir "eln/")))
