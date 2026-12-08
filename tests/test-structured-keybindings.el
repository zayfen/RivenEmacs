;;; test-structured-keybindings.el --- Structured keybinding tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'init-keybindings)

(defmacro riven/test-with-quiet-keybinding-diagnostics (&rest body)
  "Evaluate BODY without missing-command diagnostics from unloaded packages."
  `(cl-letf (((symbol-function 'riven/keybindings--warn-missing-command) #'ignore))
     ,@body))

(defun riven/test-apply-structured-keybindings ()
  "Apply keybindings in a quiet test context."
  (riven/test-with-quiet-keybinding-diagnostics
   (riven/keybindings-config)))

(ert-deftest riven/structured-keybindings-file-group ()
  "File group owns file and file-backed buffer commands."
  (riven/test-apply-structured-keybindings)
  (dolist (entry '(("C-c f f" . consult-fd)
                   ("C-c f F" . +consult-fd-in-home)
                   ("C-c f r" . consult-recent-file)
                   ("C-c f d" . crux-recentf-find-directory)
                   ("C-c f s" . project-find-regexp)
                   ("C-c f g" . consult-git-grep)
                   ("C-c f b" . ibuffer-list-buffers)
                   ("C-c f p" . riven/keybindings-copy-current-file-path)
                   ("C-c f n" . riven/keybindings-rename-current-file-or-buffer)
                   ("C-c f D" . riven/keybindings-delete-current-file-or-buffer)
                   ("C-c f R" . revert-buffer-quick)
                   ("C-c f e" . set-buffer-file-coding-system)
                   ("C-c f m" . bookmark-set)
                   ("C-c f h" . vundo)))
    (should (eq (key-binding (kbd (car entry))) (cdr entry)))))

(ert-deftest riven/structured-keybindings-project-search-and-session-groups ()
  "Project, Search, and Session groups use noun prefixes."
  (riven/test-apply-structured-keybindings)
  (dolist (entry '(("C-c p p" . project-switch-project)
                   ("C-c p f" . project-find-file)
                   ("C-c p s" . consult-ripgrep-ex)
                   ("C-c p r" . project-query-replace-regexp)
                   ("C-c p d" . riven/keybindings-project-dired)
                   ("C-c s l" . consult-line)
                   ("C-c s i" . consult-imenu)
                   ("C-c s o" . consult-outline)
                   ("C-c s c" . avy-goto-char-2)
                   ("C-c s /" . consult-ripgrep)
                   ("C-c x s" . rivenEmacs-session-save)
                   ("C-c x l" . rivenEmacs-session-load)
                   ("C-c x d" . rivenEmacs-session-delete)))
    (should (eq (key-binding (kbd (car entry))) (cdr entry)))))

(ert-deftest riven/structured-keybindings-ai-hub-includes-dsh-emacs ()
  "The AI hub hosts the DeepSeek Harness client; the old direct key is retired."
  (riven/test-apply-structured-keybindings)
  (should (fboundp 'dsh-emacs))
  (should (eq (key-binding (kbd "C-c a d")) 'dsh-emacs))
  (should-not (key-binding (kbd "C-c d"))))

(ert-deftest riven/structured-keybindings-code-error-tool-window-ai-agent-groups ()
  "Remaining top-level groups expose representative approved commands."
  (riven/test-apply-structured-keybindings)
  (dolist (entry '(("C-c g g" . magit-status)
                   ("C-c g n" . diff-hl-next-hunk)
                   ("C-c g p" . diff-hl-previous-hunk)
                   ("C-c g G" . gptel-generate-commit-message)
                   ("C-c c d" . riven/xref-find-definitions-or-search)
                   ("C-c c D" . riven/eglot-find-declaration-dispatch)
                   ("C-c c a" . eglot-code-actions)
                   ("C-c c h" . riven/eldoc-doc-buffer-focus)
                   ("C-c c s" . delete-pair)
                   ("C-c c q" . quickrun)
                   ("C-c e l" . riven/flymake-show-buffer-diagnostics-focus)
                   ("C-c e n" . flymake-goto-next-error)
                   ("C-c t t" . ghostel)
                   ("C-c t d" . docker)
                   ("C-c t ." . fanyi-dwim)
                   ("C-c w s" . split-window-below)
                   ("C-c w u" . winner-undo)
                   ("C-c a a" . ai-code-menu)
                   ("C-c a c" . gptel)
                   ("C-c a d" . dsh-emacs)
                   ("C-c a S" . riven/gptel-summarize-region-review)
                   ("C-c a R" . gptel-extensions-refactor)
                   ("C-c a W" . riven/gptel-work)
                   ("C-c a M" . riven/gptel-mcp-verify)
                   ("C-c g m" . magit-merge)
                   ("C-c g P" . magit-merge-preview)
                   ("C-c g r" . magit-rebase)
                   ("C-c g A" . magit-merge-abort)))
    (should (eq (key-binding (kbd (car entry))) (cdr entry)))))

(ert-deftest riven/structured-keybindings-retire-old-semantic-prefixes ()
  "Old Buffer/Open/Query/Session meanings are not kept as aliases."
  (riven/test-apply-structured-keybindings)
  (dolist (entry '(("C-c b l" . ibuffer-list-buffers)
                   ("C-c o t" . ghostel)
                   ("C-c o d" . docker)
                   ("C-c q d" . devdocs-lookup)
                   ("C-c q ." . fanyi-dwim)
                   ("C-c s s" . rivenEmacs-session-save)
                   ("C-c s d" . rivenEmacs-session-delete)))
    (should-not (eq (key-binding (kbd (car entry))) (cdr entry)))))

(ert-deftest riven/structured-keybindings-remove-unused-control-c-caret ()
  "The unused `C-c ^' prefix is not left behind as an empty prefix map."
  (riven/test-apply-structured-keybindings)
  (should-not (lookup-key mode-specific-map (kbd "^"))))

(ert-deftest riven/structured-keybindings-clear-stale-owned-prefixes ()
  "Reapplying keybindings clears stale commands from retired owned prefixes."
  (dolist (entry '(("C-c b l" . ibuffer-list-buffers)
                   ("C-c o t" . ghostel)
                   ("C-c q d" . devdocs-lookup)
                   ("C-c s d" . rivenEmacs-session-delete)
                   ("C-c ! l" . flymake-show-buffer-diagnostics)
                   ("C-c ^" . ignore)
                   ("C-c =" . ignore)
                   ("C-c d" . ignore)
                   ("C-c e u" . ignore)))
    (keymap-global-set (car entry) (cdr entry)))
  (riven/test-apply-structured-keybindings)
  (dolist (entry '(("C-c b l" . ibuffer-list-buffers)
                   ("C-c o t" . ghostel)
                   ("C-c q d" . devdocs-lookup)
                   ("C-c s d" . rivenEmacs-session-delete)
                   ("C-c ! l" . flymake-show-buffer-diagnostics)
                   ("C-c ^" . ignore)
                   ("C-c =" . ignore)
                   ("C-c d" . ignore)
                   ("C-c e u" . ignore)))
    (should-not (eq (key-binding (kbd (car entry))) (cdr entry)))))

(ert-deftest riven/structured-keybindings-yas-prefix-uses-yas-label ()
  "`C-c &' is labelled as Yas for which-key."
  (require 'which-key)
  (riven/test-apply-structured-keybindings)
  (should (assoc "C-c &" which-key--prefix-title-alist))
  (should (equal (cdr (assoc "C-c &" which-key--prefix-title-alist)) "Yas")))

(ert-deftest riven/structured-keybindings-c-c-top-level-hides-non-groups ()
  "`C-c' top-level which-key entries show labelled groups, hide the rest."
  (require 'which-key)
  (riven/test-apply-structured-keybindings)
  (let ((act-entry (which-key--maybe-replace '("C-c ;" . "embark-dwim")))
        (hunk-entry (which-key--maybe-replace '("C-c h" . "diff-hl-show-hunk")))
        (ai-entry (which-key--maybe-replace '("C-c a" . "prefix")))
        (debug-entry (which-key--maybe-replace '("C-c D" . "prefix")))
        (file-entry (which-key--maybe-replace '("C-c f" . "prefix")))
        (retired-agent-entry (which-key--maybe-replace '("C-c =" . "prefix")))
        (retired-dsh-entry (which-key--maybe-replace '("C-c d" . "dsh-emacs")))
        (non-group-entry (which-key--maybe-replace '("C-c z" . "some-command"))))
    (should (equal act-entry '("C-c ;" . "Act")))
    (should (equal hunk-entry '("C-c h" . "Hunk")))
    (should (equal ai-entry '("C-c a" . "AI")))
    (should (equal debug-entry '("C-c D" . "Debug")))
    (should (equal file-entry '("C-c f" . "File")))
    (should-not retired-agent-entry)
    (should-not retired-dsh-entry)
    (should-not non-group-entry)))

(ert-deftest riven/structured-keybinding-helper-commands-are-interactive ()
  "Helper commands used by specs exist and are interactive."
  (dolist (command '(riven/eldoc-doc-buffer-focus
                     riven/keybindings-copy-current-file-path
                     riven/keybindings-rename-current-file-or-buffer
                     riven/keybindings-delete-current-file-or-buffer
                     riven/keybindings-project-dired
                     riven/rewrap-pair))
    (should (fboundp command))
    (should (commandp command))))

(ert-deftest riven/structured-keybinding-spec-has-no-conflicting-duplicates ()
  "Declarative leader specs do not contain conflicting duplicate group actions."
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (group riven/keybindings-leader-spec)
      (pcase-let ((`(,prefix ,_title ,bindings) group))
        (dolist (entry bindings)
          (pcase-let* ((`(,key ,cmd ,_wk) entry)
                       (id (format "%s:%s" prefix key))
                       (previous (gethash id seen)))
            (when previous
              (should (eq previous cmd)))
            (puthash id cmd seen)))))
    (should (= (hash-table-count seen)
               (apply #'+
                      (mapcar (lambda (group) (length (nth 2 group)))
                              riven/keybindings-leader-spec))))))

(provide 'test-structured-keybindings)
;;; test-structured-keybindings.el ends here
