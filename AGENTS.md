# AGENTS.md

Personal [Doom Emacs](https://github.com/doomemacs/doomemacs) configuration —
this repo *is* `DOOMDIR`. Each machine has its own clone at `~/.doom.d`.

## Layout

| Path | Purpose |
|---|---|
| `init.el` | The `doom!` block — which modules and flags are enabled |
| `config.el` | Package configuration, settings, keybindings, and hook wiring |
| `packages.el` | `package!` declarations for third-party packages |
| `lisp/` | Personal libraries, all Doom-free: `ba.el`, `banzai.el`, `ba-agent-shell.el`, `ba-agent-shell-perf.el`, `ba-agent-shell-suggest.el`, `ba-ghostel.el`, `ba-lit.el`, `claude-eww.el` |
| `test/` | ERT tests for the `lisp/` libraries, one `<library>-test.el` each |
| `docs/superpowers/` | Local-only design docs and plans; git-ignored, not part of the repo |

Code with real logic goes in a `lisp/` library; `config.el` keeps only the
wiring: `use-package` blocks with `:load-path (lambda () (expand-file-name
"lisp" doom-user-dir))`, `map!` keybindings, settings, and hooks. Libraries
contain no Doom macros, so they load and test under `emacs -Q`.

Only `lisp/` goes on `load-path`. Never point `:load-path` at `doom-user-dir`
itself: that exposes every root `.el` file to `require`, and the untracked
scratch `newsticker.el` would then hide Emacs's built-in `newsticker`.
`darkstar.el`, `spacemacs.el`, `newsticker.el`, and the `*.el.old` files are
untracked scratch — nothing loads them.

## Where Emacs itself lives

Discovering this is the main time sink, so start here:

- **Emacs 31.1.** `~/.emacs.d` is a symlink to `~/emacs/doomemacs`.
- **Doom's own modules are not in `~/.emacs.d/modules/`.** That directory holds
  only a single `doom/` module. The real ones are under
  `~/emacs/doomemacs/sources/doom+/modules/<category>/<module>/{config,packages}.el`.
  Read these before adding config for a module — Doom often already sets what
  you were about to set, and already binds the keys.
- **Installed package source:** `~/.emacs.d/.local/straight/repos/<pkg>/`, with
  the loadable copy at `~/.emacs.d/.local/straight/build-31.1/<pkg>/`. Older
  `build-*` directories are left over from earlier Emacs versions. Reading a
  package's actual source beats guessing at its API.

## Workflow

After editing `packages.el`, run `doom sync`, then restart Emacs. Changes to
`config.el` alone need only a restart or `doom/reload`.

An Emacs server is usually running, so `emacsclient --eval` works — but prefer
not to disturb a live session.

## Verifying changes

Test in a throwaway process rather than the running Emacs. To run the tests,
from the repo root:

```sh
emacs -Q --batch \
  --eval '(dolist (d (directory-files "~/.emacs.d/.local/straight/build-31.1/" t "^[^.]")) (add-to-list (quote load-path) d))' \
  -L lisp -l test/ba-agent-shell-test.el -l test/ba-ghostel-test.el \
  -l test/ba-lit-test.el -l test/ba-test.el \
  -l test/ba-agent-shell-suggest-test.el -l test/ba-agent-shell-perf-test.el \
  -f ert-run-tests-batch-and-exit
```

The same prefix byte-compiles a library to check for warnings; point
`byte-compile-dest-file-function` at a temp file so no `.elc` lands in `lisp/`.

Traps worth knowing:

- **Stubbing a function the package itself defines doesn't hold** if you stub
  it before the package loads; loading overwrites the stub. Stub after
  `require`, with `cl-letf`.
- **Don't stub C primitives** (`completing-read`, `process-attributes`,
  `start-process`). Stubbing one needs a native-compiled trampoline, and native
  compilation is broken on this machine
  (`clang: error: invalid version number in '-mmacosx-version-min=18.0'`).
  Stub the Lisp function that calls the primitive instead.
- **`provide` inside the file you're loading won't fire
  `with-eval-after-load`.** Those forms defer via `after-load-functions` until
  the current file finishes loading, so an assertion right after `provide` sees
  nothing. `require` the real package from its own file instead.
- **`use-package :after` also holds back `:commands` and `:init`**, and with
  `:commands` it never loads the library at all. To load a library when another
  package loads and still have its autoloads at startup, use `:commands` plus
  `:init (with-eval-after-load 'OTHER (require 'LIB))`. Check with
  `macroexpand-1` on the `use-package` form.
- **`use-package` blocks that have `:hook` are deferred.** `evil-ghostel`, for
  example, loads on the first `ghostel-mode-hook` run, not when ghostel loads.
- **Doom ignores `:ensure`.** In a batch harness that evaluates `config.el`'s
  `use-package` forms, set `use-package-ensure-function` to `ignore`, or
  package.el tries to install the package.
- **Don't `let`-bind `default-directory` around code that may look at other
  buffers.** It's buffer-local, so the binding changes the *current* buffer's
  value: from inside an agent-shell buffer it makes that shell look as if it
  runs in the bound directory.
- **On macOS, `/tmp` is a symlink to `/private/tmp`.** Build test paths from
  `(file-truename temporary-file-directory)`, or two spellings of one path can
  hide a mismatch.

Config that touches external state (databases, caches, files outside this repo)
can be modified by benchmarks and tests. Check that state before and after.

## Conventions

- `use-package` and `with-eval-after-load` — **not** Doom's `use-package!` or
  `after!`. These were deliberately migrated away from; match the current style.
- `setopt` for user options, `map!` for keybindings, `:leader` for `SPC` bindings.
- No trailing whitespace, and no whitespace on blank lines.
- Comment *why*, not *what* — see the existing blocks in `config.el` for the
  register.

## Stack

Evil (`+everywhere`), vertico + consult + orderless for minibuffer completion,
corfu for in-buffer, projectile, dirvish, magit, lsp-mode. Main languages:
Clojure, Python, Go, JS/TS, Nix, Zig.
