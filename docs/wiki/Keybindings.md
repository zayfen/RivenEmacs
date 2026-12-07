# Keybindings Reference

RivenEmacs uses **`C-c` as the structured command entry** (not `SPC`).
All leader bindings are declared in spec files under `lisp/keymaps/` and applied
by the declarative engine at `after-init-hook`.

> Tip: press `C-c` then wait 1 s — `which-key` shows every available prefix.

All AI entry points live under one hub: `C-c a` covers gptel, the `ai-code`
CLI agents, the DeepSeek Harness client (`dsh-emacs`) and MCP setup.  The old
`C-c =` (agents) and `C-c d` (DSH) bindings are retired; the debugger's dape
prefix stays on `C-c D`.

---

## `C-c` Leader Prefixes

### `C-c f` — File

| Key | Action |
|-----|--------|
| `C-c f f` | find file (consult-fd) |
| `C-c f F` | find file from home |
| `C-c f r` | recent file |
| `C-c f d` | recent directory |
| `C-c f s` | search file contents (project-find-regexp) |
| `C-c f g` | git grep |
| `C-c f b` | ibuffer |
| `C-c f p` | copy buffer path |
| `C-c f n` | rename file/buffer |
| `C-c f D` | delete file/buffer |
| `C-c f R` | revert buffer |
| `C-c f e` | change encoding |
| `C-c f m` | bookmark set |
| `C-c f h` | vundo (undo history) |

### `C-c p` — Project

| Key | Action |
|-----|--------|
| `C-c p p` | switch project |
| `C-c p f` | find file in project |
| `C-c p b` | project buffers |
| `C-c p s` | ripgrep in project |
| `C-c p g` | git grep in project |
| `C-c p r` | search/replace in project (project-query-replace-regexp) |
| `C-c p c` | clean invalid buffers |
| `C-c p z` | forget zombie project |
| `C-c p d` | project dired |

### `C-c s` — Search

| Key | Action |
|-----|--------|
| `C-c s l` | line |
| `C-c s i` | imenu |
| `C-c s o` | outline |
| `C-c s m` / `M` | mark / global mark |
| `C-c s c` | avy char-2 |
| `C-c s k` | keep lines |
| `C-c s u` | focus lines |
| `C-c s h` | highlight symbol at point (hi-lock) |
| `C-c s /` | ripgrep |

### `C-c g` — Git

| Key | Action |
|-----|--------|
| `C-c g g` | magit-status |
| `C-c g b` | magit-blame |
| `C-c g d` | magit-diff |
| `C-c g l` | magit-log |
| `C-c g c` | magit-clone |
| `C-c g i` | magit-init |
| `C-c g s` | magit-stage |
| `C-c g m` | magit-merge (merge transient) |
| `C-c g P` | magit-merge-preview |
| `C-c g r` | magit-rebase |
| `C-c g A` | magit-merge-abort |
| `C-c g h` / `n` / `p` | diff-hl hunk prev/next |
| `C-c g t` | git-timemachine |
| `C-c g G` | generate commit message (gptel) |

Merge/rebase conflicts: visiting a conflicted file automatically enables
`smerge-mode`; its commands live under `C-c m`, and `repeat-mode` repeats them
without the prefix (`n`/`p` navigate, `u`/`l`/`b` keep side, `a` all, `RET`
current, `R` refine). `E` (ediff), `k` (kill) and `A` (resolve all) are
prefix-only. The Magit merge transient (`C-c g m`) already exposes
`--ff-only`/`--no-ff`, strategy, edit-message, no-commit, preview and squash
actions.

### `C-c c` — Code (LSP)

Owned exactly once, by the **global leader spec**
(`lisp/keymaps/keybindings-spec-core.el`); there is no separate
`eglot-mode-map` prefix any more. The keys are bound globally and dispatch to
Eglot/xref commands; the Eglot-specific entries (rename, code actions, …)
naturally require an Eglot-managed buffer, while the pairing/quickrun keys
work everywhere.

Mouse hover: in Eglot-managed buffers, resting the pointer on a symbol shows its
hover documentation in the echo area (no key; toggle with
`M-x riven/eglot-mouse-hover-mode`).

| Key | Action |
|-----|--------|
| `C-c c d` | find definition (`M-.`) |
| `C-c c D` | find declaration |
| `C-c c r` | find references (`M-?`) |
| `C-c c i` | find implementation |
| `C-c c t` | find type definition |
| `C-c c a` | code actions |
| `C-c c f` | format (`riven/eglot-format-dispatch`) |
| `C-c c R` | rename symbol |
| `C-c c h` | show documentation for the symbol at point (ElDoc buffer) |
| `C-c c k` | kill smart line |
| `C-c c s` | splice sexp |
| `C-c c w` | rewrap sexp |
| `C-c c q` | quickrun |

### `C-c e` — Error / Diagnostics

| Key | Action |
|-----|--------|
| `C-c e l` | list diagnostics |
| `C-c e n` / `p` | next / prev error |
| `C-c e s` | flymake start |
| `C-c e v` | flymake log |
| `C-c e f` | eslint-fix |

### `C-c t` — Tool

| Key | Action |
|-----|--------|
| `C-c t t` | terminal (ghostel) |
| `C-c t d` | docker |
| `C-c t r` | reader (epub) |
| `C-c t n` | elfeed (RSS) |
| `C-c t q` | quickrun |
| `C-c t D` | devdocs |
| `C-c t .` | fanyi dictionary |
| `C-c t m` | woman (man page) |
| `C-c t g` | google search |
| `C-c t T` | google translate |
| `C-c t o` | open in system explorer |

### `C-c w` — Window

| Key | Action |
|-----|--------|
| `C-c w s` | split below |
| `C-c w v` | split right |
| `C-c w d` | delete window |
| `C-c w o` | delete other windows |
| `C-c w w` | other window |
| `C-c w b` | balance windows |
| `C-c w u` / `r` | winner undo / redo |

### `C-c a` — AI (gptel + agents + DSH + MCP)

| Key | Action |
|-----|--------|
| `C-c a c` | gptel chat (console) |
| `C-c a m` | gptel-menu (models, backends, presets) |
| `C-c a s` | gptel send |
| `C-c a r` | rewrite region |
| `C-c a R` | refactor region/buffer (gptel-extensions) |
| `C-c a t` | translate region (review) |
| `C-c a S` | summarize region (review) |
| `C-c a w` | write article |
| `C-c a W` | gptel Work mode (core agent tools) |
| `C-c a D` | ask document |
| `C-c a a` | ai-code-menu (agent menu) |
| `C-c a 1` | codex |
| `C-c a 2` | opencode |
| `C-c a 3` | cursor-cli |
| `C-c a 4` | claude-code |
| `C-c a 5` | aider |
| `C-c a d` | DeepSeek Harness client (dsh-emacs, session list) |
| `C-c a M` | MCP tools (connect and verify) |

`C-c a a` is the single entry point for `ai-code-menu`; the retired
`M-*`, `C-c = =` duplicates were removed.  Commit-message generation moved to
the Git group (`C-c g G`).

### `C-c n` — Note (Org)

| Key | Action |
|-----|--------|
| `C-c n a` | org-agenda |
| `C-c n c` | org-capture |
| `C-c n s` | org-ql-search |
| `C-c n t` | org todo |
| `C-c n d` | deadline |
| `C-c n e` | effort |
| `C-c n p` | property |
| `C-c n r` | refile |
| `C-c n l` | insert link |
| `C-c n f` | footnote |
| `C-c n x` | export |
| `C-c n w` | report last-week tasks |

### `C-c x` — Session

| Key | Action |
|-----|--------|
| `C-c x s` | save session |
| `C-c x l` | load session |
| `C-c x r` | reload session |
| `C-c x c` | current session |
| `C-c x k` | clear session |
| `C-c x d` | delete session |

---

## Navigation `M-g`

| Key | Action |
|-----|--------|
| `M-g c` | avy char-2 |
| `M-g g` | goto line |
| `M-g i` | imenu |
| `M-g l` | goto link |
| `M-g o` | outline |
| `M-g m` / `M` | mark / global mark |
| `M-g n` / `p` | next / prev error |
| `M-g [` / `]` | diff-hl hunk prev/next |

---

## Global / Mode Bindings

| Key | Action | Where |
|-----|--------|-------|
| `M-.` / `M-,` / `M-?` | xref find-def / back / refs | LSP buffers |
| `M-y` | consult-yank-pop | global |
| `C-x b` | consult-buffer | global |
| `C-.` | embark-act | global |
| `C-S-i` | apheleia format | prog |
| `M-$` / `C-M-$` | flyspell correct word / change dictionary | global |
| `C-=` | expand-region | global |
| `C-;` | occur on the symbol at point (`e` edits the results) | global |
| `M-i` | hideshow toggle (built-in; folds tree-sitter blocks on Emacs 31) | prog |
| `M-_` | vundo | global |
| `M-[` | goto-last-change | global |
| `C-x o/1/2/3/0` | switch-window variants | global |
| `C-x d` | dirvish | global |
| `C-c h` | diff-hl-show-hunk | global (visible in which-key) |
| `C-c C-n` / `C-c C-p` | next / previous signature overload | Eglot-managed buffers (shadows major-mode `C-c C-n`/`C-c C-p`) |
| `C-c ;` | embark-dwim | global (visible in which-key) |
| `C-c m` | smerge resolution prefix + repeat-mode repeats (auto-enabled in conflicted files) | merge buffers |
| `C-x x @` | edit current file as root (built-in TRAMP; `@` in Dired opens at point as root) | global |
| `C-c C-e` | JSX tag ops (rename/jump/delete) | tsx-ts-mode |
| `C-c l` | markdown insert/menu keymap (includes `p p` grip preview) | markdown-mode / markdown-ts-mode |
| `C-c l p r` / `C-c l p s` | etaf-md rendered reading view in the current window (`q` returns to the source) / toggle the side-by-side live preview; `?` inside the view lists its keys (`n`/`p` headings, `M-t` theme, `[`/`]` width) | markdown-mode / markdown-ts-mode |
| `C-c C-p` | grip live preview | legacy markdown-mode fallback only |
| `<f5>` | toggle ef-themes (light `ef-deuteranopia-light` ↔ dark `ef-night` by default) | global |
| `C-c D` | dape debug | prog |
| `M-0..M-9` | indexed candidate insert | corfu active |
| `M-h` | toggle documentation for the selected completion candidate | corfu popup active |
| `M-n` / `M-p` | scroll the documentation popup forward/backward (falls back to next/previous candidate when no docs are shown) | corfu popup active |
| `C-n` / `C-p` | next/previous completion candidate | corfu popup active |
