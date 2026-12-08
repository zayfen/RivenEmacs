;;; test-init-dashboard.el --- Tests for init-dashboard -*- lexical-binding: t; -*-

;;; Commentary:
;; Text-parsing tests (like test-init-theme.el): the dashboard package
;; is not on the offline test load-path, so the module is verified by
;; reading its forms instead of loading them.

;;; Code:

(require 'ert)
(require 'seq)

(defconst rivenEmacs-dashboard-test-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the RivenEmacs repository.")

(defun rivenEmacs-dashboard-test-read-forms (file)
  "Read all top-level Lisp forms from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defun rivenEmacs-dashboard-test-forms ()
  "Return top-level forms from init-dashboard."
  (rivenEmacs-dashboard-test-read-forms
   (expand-file-name "lisp/ui/init-dashboard.el"
                     rivenEmacs-dashboard-test-root)))

(ert-deftest rivenEmacs-dashboard-test-declares-dashboard-package ()
  "The module eagerly declares the dashboard package."
  (let ((use-package-form
         (seq-find (lambda (form)
                     (and (consp form) (eq (car form) 'use-package)
                          (eq (cadr form) 'dashboard)))
                   (rivenEmacs-dashboard-test-forms))))
    (should use-package-form)
    ;; :demand t is required so dashboard-setup-startup-hook arms its
    ;; startup hooks during init.
    (should (equal (plist-get (cddr use-package-form) :demand) t))
    (should (equal (plist-get (cddr use-package-form) :ensure) nil))))

(ert-deftest rivenEmacs-dashboard-test-enables-recentf ()
  "recentf is turned on so the recents section has content."
  (let ((forms (rivenEmacs-dashboard-test-forms)))
    (should (seq-some (lambda (form)
                        (and (consp form) (eq (car form) 'recentf-mode)
                             (equal (cadr form) 1)))
                      forms))
    (should (seq-some (lambda (form)
                        (and (consp form)
                             (eq (car form) 'setq)
                             (eq (cadr form) 'recentf-max-saved-items)))
                      forms))))

(defun rivenEmacs-dashboard-test-custom-entries (form)
  "Return the :custom entries of a use-package FORM.
use-package accepts each `(var value)' pair as its own argument after
the keyword, so collect every list between :custom and the next keyword."
  (let* ((tail (memq :custom (cddr form)))
         (rest (cdr tail))
         out)
    (while (and rest (consp (car rest)) (not (keywordp (car rest))))
      (push (car rest) out)
      (setq rest (cdr rest)))
    (nreverse out)))

(ert-deftest rivenEmacs-dashboard-test-uses-built-in-project-backend ()
  "Projects come from built-in project.el, not projectile."
  (let* ((use-package-form
          (seq-find (lambda (form)
                      (and (consp form) (eq (car form) 'use-package)
                           (eq (cadr form) 'dashboard)))
                    (rivenEmacs-dashboard-test-forms)))
         (customs (rivenEmacs-dashboard-test-custom-entries use-package-form)))
    (should use-package-form)
    (should (member '(dashboard-projects-backend 'project-el) customs))
    (should (member '(dashboard-vertically-centered t) customs))
    (should (member '(dashboard-items '((recents . 6) (projects . 5)
                                        (bookmarks . 5)))
                    customs))
    ;; No projectile dependency sneaks back in.
    (should-not (string-match-p
                 "projectile-"
                 (with-temp-buffer
                   (insert-file-contents
                    (expand-file-name "lisp/ui/init-dashboard.el"
                                      rivenEmacs-dashboard-test-root))
                   (buffer-string))))))

(ert-deftest rivenEmacs-dashboard-test-loaded-by-init ()
  "init.el loads the dashboard module with the other UI modules."
  (let ((init-text
         (with-temp-buffer
           (insert-file-contents
            (expand-file-name "init.el" rivenEmacs-dashboard-test-root))
           (buffer-string))))
    (should (string-match-p "(require 'init-dashboard)" init-text))
    ;; Loaded inside the UI group, after the theme/font modules.
    (should (< (string-match-p "(require 'init-theme)" init-text)
               (string-match-p "(require 'init-dashboard)" init-text)
               (string-match-p "(require 'init-undo)" init-text)))))

;;; test-init-dashboard.el ends here
