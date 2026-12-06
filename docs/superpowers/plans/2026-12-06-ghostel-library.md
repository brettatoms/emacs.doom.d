# Move ghostel customizations to `lisp/ba-ghostel.el` implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Move every ghostel and evil-ghostel function from `config.el`, and
`ba/switch-to-ghostel` from `lisp/ba.el`, into a Doom-free
`lisp/ba-ghostel.el`, leaving hooks, keys, and settings in `config.el`.

**Architecture:** Same pattern as `lisp/ba-agent-shell.el`. The library
requires ghostel, evil, and evil-ghostel and holds only definitions.
`config.el` loads it with `use-package ba-ghostel` (`:after evil-ghostel`,
`:commands ba/switch-to-ghostel`) and does the wiring in that block's
`:config`.

**Tech Stack:** Emacs Lisp, Emacs 31.1, Doom Emacs, `use-package`, ERT,
ghostel, evil, evil-ghostel.

**Spec:** `docs/superpowers/specs/2026-12-06-ghostel-library-design.md`

## Global constraints

- No behavior changes and no renames. Moved code is copied verbatim,
  including its comments, except where a step says otherwise.
- No Doom macros in `lisp/`. `config.el` uses `use-package` and
  `with-eval-after-load`, never `use-package!` or `after!`.
- No trailing whitespace, and no whitespace on blank lines.
- Don't commit. Stop at the end and ask the user.
- `:load-path` is `(lambda () (expand-file-name "lisp" doom-user-dir))`.
- Out of scope: the ultra-scroll advice (`config.el:946`),
  `ba/switch-to-coding-agent-session`, and the commented-out
  `;; (use-package ghostel ...)` block.

## Test command

`EMACS_BATCH` means the runner from the previous plan, copied into this
plan's workspace as `emacs-batch`:

```sh
emacs -Q --batch \
  --eval '(dolist (d (directory-files "~/.emacs.d/.local/straight/build-31.1/" t "^[^.]")) (add-to-list (quote load-path) d))' \
  -L lisp "$@"
```

Tests: `EMACS_BATCH -l test/ba-ghostel-test.el -f ert-run-tests-batch-and-exit`

## Review focus

Batch tests can't cover these conditions. Check each one after a restart
(Task 2).

1. In fullscreen Claude Code, `C-u`, `C-d`, `gg`, `G`, and `j` or `k` at the
   edge of the output area scroll Claude Code's output.
2. In a plain shell in ghostel, the same keys behave as ordinary evil motions.
3. `S-RET` in insert state and `C-<escape>` reach the terminal.
4. `SPC o 1` works in a fresh Emacs before any ghostel buffer exists (the
   `:commands` autoload).
5. When Claude Code exits, the buffer name loses its session title.

---

### Task 1: Create `lisp/ba-ghostel.el` and rewire `config.el`

**Files:**
- Create: `lisp/ba-ghostel.el`
- Create: `test/ba-ghostel-test.el`
- Modify: `config.el`, in the `use-package evil-ghostel` block (around
  line 955) and the `use-package ghostel` block (around line 1085)
- Modify: `lisp/ba.el`, to remove `ba/switch-to-ghostel`

**Interfaces:**
- Produces, in `lisp/ba-ghostel.el`, with names and signatures unchanged:
  - `ba/ghostel--claude-fullscreen-p ()`
  - `ba/ghostel--send-scroll-key (key mods)`
  - `ba/evil-ghostel--scroll (key mods fallback)`
  - The interactive commands `ba/evil-ghostel-scroll-up`,
    `ba/evil-ghostel-scroll-down`, `ba/evil-ghostel-scroll-page-up`,
    `ba/evil-ghostel-scroll-page-down`, `ba/evil-ghostel-goto-first-line`,
    and `ba/evil-ghostel-goto-line`
  - The motions `ba/evil-ghostel-previous-line (count)` and
    `ba/evil-ghostel-next-line (count)`
  - `ba/ghostel--claude-output-end ()`, which returns a buffer position
  - `ba/evil-ghostel--claude-anchor-inhibit (_window force)`
  - `ba/ghostel-fix-spinner-glyphs ()`,
    `ba/ghostel-send-shift-return ()`, `ba/ghostel-send-escape ()`, and
    `ba/ghostel-restore-name-on-finish (buffer _exit-status)`
  - `ba/switch-to-ghostel (n)`
  - `(provide 'ba-ghostel)`

- [ ] **Step 1: Write the failing tests**

  Create `test/ba-ghostel-test.el` (`lexical-binding: t`), requiring `ert`,
  `cl-lib`, and `ba-ghostel`. `RULE` stands for `(make-string 30 ?─)`.

  ```elisp
  (ert-deftest ba-ghostel-test-output-end-is-line-above-input-box ()
    ;; "out1\nout2\nRULE\n> input\nRULE\nfooter\n"
    (should (= (ba/ghostel--claude-output-end) START-OF-out2-LINE)))

  (ert-deftest ba-ghostel-test-output-end-without-input-box-is-last-line ()
    ;; "a\nb\nc\n"
    (should (= (ba/ghostel--claude-output-end) START-OF-c-LINE)))

  (ert-deftest ba-ghostel-test-scroll-falls-back-when-not-fullscreen ()
    ;; Stub `ba/ghostel--claude-fullscreen-p' to nil and `evil-scroll-up'
    ;; to an interactive recorder; call `ba/evil-ghostel-scroll-up'.
    (should (equal called '(evil-scroll-up)))
    (should-not sent))

  (ert-deftest ba-ghostel-test-scroll-sends-key-when-fullscreen ()
    ;; Stub `ba/ghostel--claude-fullscreen-p' to t and `ghostel-send-key' to
    ;; record (KEY MODS ghostel-scroll-on-input); call
    ;; `ba/evil-ghostel-goto-first-line'.
    (should (equal sent '(("home" "ctrl" nil)))))
  ```

  Stub only Lisp functions through `cl-letf`, never C primitives such as
  `process-attributes`: native compilation is broken on this machine, and
  stubbing a primitive needs a native-compiled trampoline.

- [ ] **Step 2: Run the tests to verify they fail**

  Run the test command.
  Expected: `Cannot open load file ... ba-ghostel`.

- [ ] **Step 3: Create `lisp/ba-ghostel.el`**

  - Standard header (`;;; ba-ghostel.el --- ... -*- lexical-binding: t;
    -*-`), a Commentary noting that the file has no Doom dependencies and
    that wiring lives in `config.el`, and `;;; Code:`.
  - `(require 'ghostel)`, `(require 'evil)`, and `(require 'evil-ghostel)`.
  - Copy from `use-package evil-ghostel`'s `:config`, in order and
    dedented by two spaces, everything except the
    `(add-hook 'ghostel-inhibit-anchor-functions ...)` and
    `(evil-define-key* ...)` forms. The `evil-add-command-properties`
    `dolist` moves with the commands.
  - Copy from `use-package ghostel`'s `:config`, dedented the same way, the
    four `defun`s listed under Produces. Don't copy the `setopt`, the
    `add-hook`, or the `map!`.
  - Move `ba/switch-to-ghostel`, with its docstring, from `lisp/ba.el`.
    Leave the commented-out `;; (with-eval-after-load 'ghostel` lines above
    it in `ba.el`.
  - `cl-loop` in `ba/ghostel-fix-spinner-glyphs` needs `(require 'cl-lib)`.
  - End with `(provide 'ba-ghostel)` and `;;; ba-ghostel.el ends here`.

- [ ] **Step 4: Rewire `config.el`**

  - `use-package evil-ghostel`: keep `:ensure`, `:after`, and `:hook`, and
    delete `:config` and everything in it.
  - `use-package ghostel`: keep `:defer`, the commented `:hook` line, the
    commented `setq`, and the `setopt` with its comment. Delete the rest of
    `:config`.
  - Add, directly after `use-package ghostel`, the `use-package ba-ghostel`
    block from the spec. Its `:config` contains, verbatim from the old
    code: the anchor-inhibit `add-hook` with the comment that precedes it,
    the `ghostel-command-finish-functions` `add-hook`, the
    `evil-define-key*` form with its eight remaps, and the `map!` for
    `S-<return>` and `C-<escape>`. Move the comment that explains why the
    remaps live in `evil-ghostel-mode-map` to sit above `evil-define-key*`.

- [ ] **Step 5: Run the tests to verify they pass**

  Run the test command.
  Expected: `Ran 4 tests, 4 results as expected, 0 unexpected`.

- [ ] **Step 6: Byte-compile the library**

  Run: `EMACS_BATCH --eval '(setq byte-compile-dest-file-function (lambda (_) (make-temp-file "bg" nil ".elc")))' -f batch-byte-compile lisp/ba-ghostel.el`
  Expected: exit 0, and no `Warning:` or `Error:` lines in the full output.
  If a warning is about a free variable or function from ghostel, evil, or
  evil-ghostel, add a `defvar` or `declare-function` declaration and record
  a ruling.

### Task 2: Whole-config checks and handoff

- [ ] **Step 1: Check that `config.el` parses**

  Same command as the previous plan's Task 3 Step 1. Expected: `parses OK`.

- [ ] **Step 2: Check the `use-package` wiring in batch**

  Write a throwaway script in the workspace that sets `doom-user-dir`,
  defines `map!` as a no-op macro, and `eval`s config.el's
  `use-package ghostel`, `use-package evil-ghostel`, and
  `use-package ba-ghostel` forms. Expected:
  - Before `(require 'ghostel)`: `ba/switch-to-ghostel` is an autoload, and
    `ba-ghostel` isn't a feature.
  - After `(require 'evil)` and `(require 'ghostel)`: `ba-ghostel` is a
    feature, both hook functions are on their hooks, and
    `(lookup-key (evil-get-auxiliary-keymap evil-ghostel-mode-map 'normal) [remap evil-next-line])`
    returns `ba/evil-ghostel-next-line`.

- [ ] **Step 3: Check whitespace and definitions**

  - No trailing whitespace in added lines or new files (the previous plan's
    command, with the new file names).
  - Each symbol under Task 1 Produces is defined exactly once across
    `config.el` and `lisp/`.
  - `grep -n "ghostel" lisp/ba.el` shows only the coding-agent switcher and
    the commented-out block.

- [ ] **Step 4: Hand off**

  Stop. Ask the user to restart Emacs and run the Review focus checks, and
  then ask about committing.
