# Move personal libraries to `lisp/` and make them Doom-free

## Intent

`config.el` holds about 215 lines of agent-shell customization, which makes
it hard to navigate. Move that code into its own library, and move the
existing personal libraries (`ba.el`, `banzai.el`) next to it in `lisp/`.

A second benefit: `use-package ba :load-path doom-user-dir` currently puts
all of `~/.doom.d` on `load-path`. As a result, the scratch file
`newsticker.el` hides Emacs's built-in `newsticker` package, and
`config.el`, `packages.el`, and `spacemacs.el` can all be found with
`require`. Doom doesn't add `~/.doom.d` to `load-path` itself, so after the
move nothing does.

## Goals

- `lisp/` holds `ba.el`, `banzai.el`, and a new `ba-agent-shell.el`.
- The libraries contain no Doom code. Each one loads under `emacs -Q` when
  its package dependencies are on `load-path`.
- `config.el` keeps every keybinding and all package configuration.

## Non-goals

- No behavior changes. Every command, key, and hook works as it does today.
- No renames. `ba/` names stay, so `M-x` history and bindings carry over.
- No cleanup of unrelated code in the moved files.

## Approaches

1. **Keybindings stay in `config.el`** (chosen). Libraries hold commands and
   behavior only. They load and test in plain Emacs, and keybindings stay in
   one file. Cost: a feature's commands and keys live in two files.
2. **Libraries bind their own keys behind `(featurep 'doom)`.** Each feature
   lives in one file, but the Doom branch can't be tested in batch, and
   leader-key choices spread across several files.
3. **Prefix keymaps in the libraries, bound under a leader key in
   `config.el`.** Doom-free bindings, but the which-key `:desc` labels need
   extra machinery for no gain. Rejected.

## Design

### File moves

- `git mv ba.el banzai.el lisp/`, so history and uncommitted edits are kept.
- Fix the auto-generated `;;; ../Nextcloud/doom.d/ba.el` header line in
  `ba.el`.

### `lisp/banzai.el`

Remove `banzai-setup-key-bindings`. Its five `SPC r b` bindings move into
the `:config` of `use-package banzai` in `config.el`.

### `lisp/ba-agent-shell.el` (new)

Moves from `config.el`:

- The queue picker: `ba/agent-shell-show-queue`, its helpers, and its
  variables.
- The embark keymap for queued prompts, inside
  `(with-eval-after-load 'embark ...)` and not `after!`.
- `ba/agent-shell--project-agent` and `ba/agent-shell-in-project`.
- `ba/agent-shell-keep-input-visible-h`, the function only. `config.el`
  adds it to the hook.

Changes while moving:

- `(require 'agent-shell)` and `(require 'project)` at the top. These
  replace the `defvar` declarations and the `require` inside
  `ba/agent-shell-in-project`.
- The queue picker calls `evil-insert-state` only when
  `(bound-and-true-p evil-local-mode)`. With evil enabled, behavior is
  unchanged.

### `config.el`

- `use-package ba` and `use-package banzai` load from `lisp/`, using the
  same `:load-path` form as `claude-eww`.
- `use-package acp`, `use-package agent-shell`, and the authentication
  setting stay.
- The insert-state and local-leader `map!` blocks stay, and the `SPC p A`
  binding stays.
- `defadvice! +agent-shell-no-g-bindings-a` becomes a named function plus
  `advice-add`, and stays in `config.el` because it's about keys.
- New block:

  ```elisp
  (use-package ba-agent-shell
    :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
    :commands (ba/agent-shell-in-project ba/agent-shell-show-queue)
    :hook (agent-shell-mode . ba/agent-shell-keep-input-visible-h))
  ```

- `(put 'agent-shell-preferred-agent-config 'safe-local-variable
  #'symbolp)` stays in `config.el`. It must take effect before any buffer
  reads dir-locals, and the library loads lazily.

## Verification

- Byte-compile `lisp/ba-agent-shell.el` in `emacs -Q --batch` with its
  dependencies on `load-path`: no warnings.
- Load all three libraries in `emacs -Q --batch`: no errors.
- Rerun the `SPC p A` ERT test against the real library, not lines extracted
  from `config.el`.
- Check that `config.el` parses.
- After you restart Emacs: `(locate-library "newsticker")` returns the
  built-in package, and `SPC p A`, `SPC r b`, the local-leader keys, and the
  queue picker work.

## Left to the builder

- The order of definitions inside `ba-agent-shell.el` and its file header
  wording.
- Whether `ba.el` and `banzai.el` need a `declare-function` or two to stay
  warning-free. They aren't byte-compiled today, so this isn't required.
