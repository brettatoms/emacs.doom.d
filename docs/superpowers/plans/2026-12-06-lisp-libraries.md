# Move personal libraries to `lisp/` implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Move `ba.el`, `banzai.el`, and the agent-shell code from `config.el`
into Doom-free libraries in `lisp/`, with every keybinding left in `config.el`.

**Architecture:** Libraries in `lisp/` hold commands and behavior only and
load under `emacs -Q`. `config.el` loads them with `use-package` and a
`:load-path` pointing at `lisp/`, and it owns all `map!` calls, advice on
other packages, and hook wiring.

**Tech Stack:** Emacs Lisp, Emacs 31.1, Doom Emacs, `use-package`, ERT.

**Spec:** `docs/superpowers/specs/2026-12-06-lisp-libraries-design.md`

## Global constraints

- No behavior changes. Every command, key, and hook works as it does today.
- No renames. All `ba/` and `banzai-` names stay as they are.
- No Doom macros (`map!`, `after!`, `defadvice!`, `add-hook!`) in `lisp/`.
- `config.el` uses `use-package` and `with-eval-after-load`, never
  `use-package!` or `after!` (see `AGENTS.md`).
- No trailing whitespace, and no whitespace on blank lines.
- Don't commit. The user's rules forbid commits without explicit approval;
  the executor stops at the end and asks.
- The `:load-path` form for every library is
  `(lambda () (expand-file-name "lisp" doom-user-dir))`, matching
  `claude-eww`.

## Test command

Batch Emacs needs the installed packages on `load-path`. Every test step
uses this prefix, written here once as `EMACS_BATCH`:

```sh
emacs -Q --batch \
  --eval '(dolist (d (directory-files "~/.emacs.d/.local/straight/build-31.1/" t "^[^.]")) (add-to-list (quote load-path) d))' \
  -L lisp
```

## Review focus

These conditions aren't covered by the batch tests. Each one needs a manual
check after you restart Emacs (Task 3).

1. `SPC p A` in a fresh Emacs, before agent-shell has loaded, starts a shell.
   This exercises the `:commands` autoload.
2. Opening a file in a project whose `.dir-locals.el` sets
   `agent-shell-preferred-agent-config` doesn't show an unsafe-variable
   prompt, even before `ba-agent-shell` loads.
3. The first agent-shell buffer gets `make-cursor-line-fully-visible` set
   locally. This checks that the `:hook` wiring loads the library.
4. `SPC r b r` and the other banzai keys work in normal state.
5. In the queue picker, `C-; d` (embark) still removes a queued prompt.

---

### Task 1: Move `ba.el` and `banzai.el` to `lisp/`

**Files:**
- Move: `ba.el` to `lisp/ba.el`, and `banzai.el` to `lisp/banzai.el`
- Modify: `lisp/ba.el:1`, the header line
- Modify: `lisp/banzai.el:102-112`, to remove `banzai-setup-key-bindings`
- Modify: `config.el:672-687`, the `use-package ba` and `use-package banzai`
  blocks

**Interfaces:**
- Produces: `lisp/` is the only directory from `~/.doom.d` on `load-path`.

- [ ] **Step 1: Move the files**

  Run: `git mv ba.el banzai.el lisp/`
  Expected: `git status` shows both as renamed, and their uncommitted edits
  are still present (`git diff -M HEAD --stat` lists them).

- [ ] **Step 2: Fix the `ba.el` header**

  Replace `;;; ../Nextcloud/doom.d/ba.el -*- lexical-binding: t; -*-` with
  `;;; ba.el --- Personal utility commands -*- lexical-binding: t; -*-`.

- [ ] **Step 3: Remove `banzai-setup-key-bindings` from `lisp/banzai.el`**

  Delete the function (lines 102-112). Leave the commented-out
  `banzai-at-work-setup-key-bindings` block alone; it's pre-existing.

- [ ] **Step 4: Update `config.el`**

  - In `use-package ba` and `use-package banzai`, replace
    `:load-path doom-user-dir` with the `lisp/` form from Global constraints.
  - In `use-package banzai` `:config`, replace `(banzai-setup-key-bindings)`
    with the same five bindings as a `map! :leader` call: `:n "r b r"`
    `banzai-system-reset`, `"r b s"` `banzai-system-stop`, `"r b g"`
    `banzai-system-go`, `"r b j"` `banzai-jack-in`, and `"r b k"`
    `banzai-kill-repl`.

- [ ] **Step 5: Verify both libraries load in plain Emacs**

  Run: `EMACS_BATCH --eval '(progn (require (quote ba)) (require (quote banzai)) (message "OK %s" (locate-library "ba")))'`
  Expected: `OK .../doom.d/lisp/ba.el`, and no errors.

- [ ] **Step 6: Verify no references remain**

  Run: `grep -rn "banzai-setup-key-bindings\|load-path doom-user-dir" config.el lisp/`
  Expected: no output.

### Task 2: Create `lisp/ba-agent-shell.el`

**Files:**
- Create: `lisp/ba-agent-shell.el`
- Create: `test/ba-agent-shell-test.el`
- Modify: `config.el:751-966`, the agent-shell section

**Interfaces:**
- Produces, all in `lisp/ba-agent-shell.el`, with names and signatures
  unchanged from `config.el`:
  - `ba/agent-shell-show-queue ()`, interactive
  - `ba/agent-shell-queue-delete-candidate (candidate)`, interactive
  - `ba/agent-shell-in-project (dir &optional pick-agent)`, interactive
  - `ba/agent-shell-keep-input-visible-h ()`
  - The private `ba/agent-shell-queue--*` helpers and variables,
    `ba/agent-shell--project-agent`, and `ba/agent-shell-queue-embark-map`
  - `(provide 'ba-agent-shell)`

- [ ] **Step 1: Write the failing test**

  Create `test/ba-agent-shell-test.el` (`lexical-binding: t`). It does
  `(require 'ba-agent-shell)` and the same setup as the earlier throwaway
  test: `projectile-mode` on, project directories under
  `(file-truename temporary-file-directory)` so that macOS's `/tmp` symlink
  can't hide a mismatch, and fake shells created by setting `major-mode`,
  `agent-shell--state` with `:buffer`, and `shell-maker--config`. A helper
  `ba-agent-shell-test--run (shell target)` calls
  `ba/agent-shell-in-project` from SHELL, with `agent-shell--start`,
  `agent-shell--auto-preferred-config`,
  `agent-shell--display-and-insert-context`, and `agent-shell-toggle`
  stubbed through `cl-letf`, and `inhibit-interaction` bound to `t`. It
  returns `(:start CWD)`, `(:display BUFFER-NAME)`, or `(:toggle)`.

  ```elisp
  (ert-deftest ba-agent-shell-test-new-project-starts-shell-there ()
    ;; From shell A, project B with no shell.
    (should (equal (ba-agent-shell-test--run a b-dir) (list :start b-dir)))
    (should (equal (buffer-local-value 'default-directory a) a-dir)))

  (ert-deftest ba-agent-shell-test-existing-project-shell-is-reused ()
    ;; From shell A, project C, which has shell C.
    (should (equal (ba-agent-shell-test--run a c-dir) (list :display "shell c"))))

  (ert-deftest ba-agent-shell-test-own-project-reuses-current-shell ()
    (should (equal (ba-agent-shell-test--run a a-dir) (list :display "shell a"))))
  ```

- [ ] **Step 2: Run the test to verify it fails**

  Run: `EMACS_BATCH -l test/ba-agent-shell-test.el -f ert-run-tests-batch-and-exit`
  Expected: an error loading the test file:
  `Cannot open load file ... ba-agent-shell`.

- [ ] **Step 3: Create `lisp/ba-agent-shell.el`**

  Move the code that's listed under Produces from `config.el`, unchanged
  except for the following:
  - Add a standard file header (`;;; ba-agent-shell.el --- ... -*-
    lexical-binding: t; -*-`), a short Commentary, and `;;; Code:`.
  - Add `(require 'agent-shell)` and `(require 'project)` at the top.
    Delete the `(defvar project-current-directory-override)`,
    `(defvar agent-shell-preferred-agent-config)`, and
    `(defvar agent-shell-cwd-function)` declarations, and their comment.
    Delete the `(require 'agent-shell)` inside `ba/agent-shell-in-project`.
  - Replace `(after! embark ...)` with `(with-eval-after-load 'embark ...)`.
  - In `ba/agent-shell-show-queue`, change the final `(evil-insert-state)`
    to `(when (bound-and-true-p evil-local-mode) (evil-insert-state))`.
  - Turn the `add-hook!` form into a plain
    `(defun ba/agent-shell-keep-input-visible-h () ...)` with the same
    docstring and body. Move the ultra-scroll comment above the `defun`.
  - Add `declare-function` for the external functions that the byte
    compiler can't see: `vertico-exit`, `evil-insert-state`,
    `projectile-project-root`, and `projectile-known-projects`.
  - End with `(provide 'ba-agent-shell)` and `;;; ba-agent-shell.el ends
    here`.

  Do not move the `put ... 'safe-local-variable` line; it stays in
  `config.el`.

- [ ] **Step 4: Update `config.el`**

  - Delete the moved code from `config.el`.
  - Keep `use-package acp`, `use-package agent-shell`, both
    `map! :after agent-shell` blocks, the `SPC p A` `map!`, and
    `(put 'agent-shell-preferred-agent-config 'safe-local-variable #'symbolp)`.
  - Replace `defadvice! +agent-shell-no-g-bindings-a` with
    `(defun ba/agent-shell-no-g-bindings-a (fn &rest args) ...)`, with the
    same docstring and body, and
    `(advice-add 'evil-collection-agent-shell-setup :around #'ba/agent-shell-no-g-bindings-a)`.
    Keep the existing comment above it.
  - Add the `use-package ba-agent-shell` block from the spec, with
    `:commands (ba/agent-shell-in-project ba/agent-shell-show-queue)` and
    `:hook (agent-shell-mode . ba/agent-shell-keep-input-visible-h)`.

- [ ] **Step 5: Run the tests to verify they pass**

  Run: `EMACS_BATCH -l test/ba-agent-shell-test.el -f ert-run-tests-batch-and-exit`
  Expected: `Ran 3 tests, 3 results as expected, 0 unexpected`.

- [ ] **Step 6: Byte-compile the new library**

  Run: `EMACS_BATCH --eval '(setq byte-compile-dest-file-function (lambda (_) (make-temp-file "bas" nil ".elc")))' -f batch-byte-compile lisp/ba-agent-shell.el`
  Expected: no `Warning:` or `Error:` lines in the full output. The
  `byte-compile-dest-file-function` setting keeps the `.elc` file out of the
  repo.

### Task 3: Whole-config checks and handoff

**Files:**
- No new edits, unless a check fails.

- [ ] **Step 1: Check that `config.el` parses**

  Run: `emacs -Q --batch --eval '(with-temp-buffer (insert-file-contents "config.el") (goto-char (point-min)) (condition-case e (while t (read (current-buffer))) (end-of-file (message "parses OK"))))'`
  Expected: `parses OK`.

- [ ] **Step 2: Check whitespace**

  Run: `git diff -U0 HEAD -- config.el lisp/ test/ | grep -nE '^\+.*[[:space:]]$'; grep -nE '[[:space:]]$' lisp/ba-agent-shell.el test/ba-agent-shell-test.el`
  Expected: no output.

- [ ] **Step 3: Check that nothing from the agent-shell section was lost**

  For each symbol listed under Task 2 Produces, and for
  `ba/agent-shell-no-g-bindings-a`, run `grep -rn "SYMBOL" config.el lisp/`.
  Replace `SYMBOL` with the symbol name.
  Expected: each symbol is defined exactly once.

- [ ] **Step 4: Hand off for the restart checks**

  Stop. Ask the user to restart Emacs, then to run the Review focus checks
  and `(locate-library "newsticker")`, which must return the built-in
  package path under the Emacs installation. Then ask whether to commit.
