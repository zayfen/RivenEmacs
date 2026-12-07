;;; test-init-vc.el --- Tests for init-vc -*- lexical-binding: t; -*-

;;; Commentary:
;; Guard the merge-conflict ergonomics: conflicted files must enable
;; smerge-mode automatically, and every resolution command of the former
;; hydra must stay reachable through the `C-c m' prefix and `repeat-mode'.

;;; Code:

(require 'ert)
(require 'seq)

(defconst riven/test-init-vc-repo-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the RivenEmacs repository.")

(defun riven/test-init-vc-read-forms ()
  "Return all top-level forms from init-vc.el."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "lisp/vcs/init-vc.el" riven/test-init-vc-repo-root))
    (let (forms)
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defun riven/test-init-vc-read-file (relative-path)
  "Return the contents of RELATIVE-PATH below the repository root."
  (with-temp-buffer
    (insert-file-contents (expand-file-name relative-path riven/test-init-vc-repo-root))
    (buffer-string)))

(defun riven/test-init-vc-find (tree predicate)
  "Return the first element of TREE matching PREDICATE, or nil."
  (cond
   ((funcall predicate tree) tree)
   ((consp tree)
    (or (riven/test-init-vc-find (car tree) predicate)
        (riven/test-init-vc-find (cdr tree) predicate)))))

(ert-deftest riven/init-vc-auto-enables-smerge-mode ()
  "Conflict-marker buffers enable smerge-mode without manual setup."
  (let ((forms (riven/test-init-vc-read-forms)))
    (should (seq-some
             (lambda (form)
               (and (consp form)
                    (eq (car form) 'defun)
                    (eq (cadr form) 'riven/smerge-mode-maybe-enable)))
             forms))
    (should (member '(add-hook 'find-file-hook
                               #'riven/smerge-mode-maybe-enable)
                    forms))
    (should (member '(add-hook 'after-revert-hook
                               #'riven/smerge-mode-maybe-enable)
                    forms))))

(defun riven/test-init-vc-smerge-init-form ()
  "Return the `:init' body of the smerge-mode declaration in init-vc.el."
  (let ((declaration (riven/test-init-vc-find
                      (riven/test-init-vc-read-forms)
                      (lambda (form)
                        (and (consp form)
                             (eq (car form) 'use-package)
                             (eq (cadr form) 'smerge-mode))))))
    (plist-get (nthcdr 2 declaration) :init)))

(ert-deftest riven/init-vc-smerge-prefix-is-set-before-the-library-loads ()
  "The `C-c m' prefix is chosen in `:init', before `smerge-mode-map' is built."
  (should (equal (riven/test-init-vc-smerge-init-form)
                 '(setq smerge-command-prefix "\C-cm")))
  ;; The hydra that used to own `C-c m' is gone.
  (should-not (string-match-p "defhydra" (riven/test-init-vc-read-file "lisp/vcs/init-vc.el"))))

(defun riven/test-init-vc-load-smerge-with-configured-prefix ()
  "Load `smerge-mode' with the configuration from init-vc.el.
`smerge-mode-map' is built from `smerge-command-prefix' while the library
loads, and `defvar' does not rebuild it on a second load, so the configured
prefix must be in place before the first load of the session.  The `:config'
bindings are applied afterwards, exactly as use-package would."
  (eval (riven/test-init-vc-smerge-init-form) t)
  (unless (featurep 'smerge-mode)
    (load "smerge-mode" nil t))
  (eval (plist-get (nthcdr 2 (riven/test-init-vc-find
                              (riven/test-init-vc-read-forms)
                              (lambda (form)
                                (and (consp form)
                                     (eq (car form) 'use-package)
                                     (eq (cadr form) 'smerge-mode)))))
                   :config)
        t))

(ert-deftest riven/init-vc-smerge-prefix-reaches-every-resolution-command ()
  "`C-c m' reaches the former hydra's commands, including the ones `repeat-mode' cannot repeat."
  (with-temp-buffer
    (riven/test-init-vc-load-smerge-with-configured-prefix)
    (smerge-mode 1)
    (dolist (entry '(("C-c m n" . smerge-next)
                     ("C-c m p" . smerge-prev)
                     ("C-c m u" . smerge-keep-upper)
                     ("C-c m l" . smerge-keep-lower)
                     ("C-c m b" . smerge-keep-base)
                     ("C-c m a" . smerge-keep-all)
                     ("C-c m RET" . smerge-keep-current)
                     ("C-c m R" . smerge-refine)
                     ("C-c m E" . smerge-ediff)
                     ("C-c m A" . smerge-resolve-all)
                     ("C-c m k" . smerge-kill-current)))
      (should (eq (key-binding (kbd (car entry))) (cdr entry))))))

(ert-deftest riven/init-vc-smerge-commands-repeat-without-prefix ()
  "`repeat-mode' provides the single-key repeats the retired hydra offered."
  (should (string-match-p "^(repeat-mode 1)"
                          (riven/test-init-vc-read-file "lisp/core/init-default.el")))
  (riven/test-init-vc-load-smerge-with-configured-prefix)
  (dolist (entry '(("n" . smerge-next)
                   ("p" . smerge-prev)
                   ("u" . smerge-keep-upper)
                   ("l" . smerge-keep-lower)
                   ("b" . smerge-keep-base)
                   ("a" . smerge-keep-all)
                   ("RET" . smerge-keep-current)
                   ("R" . smerge-refine)))
    (should (eq (lookup-key smerge-repeat-map (kbd (car entry))) (cdr entry)))))

;;; test-init-vc.el ends here
