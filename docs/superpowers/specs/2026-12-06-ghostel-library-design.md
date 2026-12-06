# Move ghostel customizations to `lisp/ba-ghostel.el`

## Intent

`config.el` holds about 190 lines of ghostel and evil-ghostel code. Move it
into one Doom-free library, following the pattern set by `ba-agent-shell.el`
(see `2026-12-06-lisp-libraries-design.md`): commands and behavior go in
`lisp/`, and keybindings and hook wiring stay in `config.el`.

## Goals

- `lisp/ba-ghostel.el` holds every ghostel and evil-ghostel function from
  `config.el`, plus `ba/switch-to-ghostel` from `lisp/ba.el`.
- The library has no Doom code and loads under `emacs -Q`.

## Non-goals

- No behavior changes and no renames.
- `ba/switch-to-coding-agent-session` stays in `ba.el`, because it covers
  agent-shell too.
- The ultra-scroll advice at `config.el:946` stays as it is. It patches
  ultra-scroll, not ghostel.
- `ba/ghostel-fix-spinner-glyphs` moves unchanged, although nothing calls
  it.

## Approaches

1. **One file that requires ghostel, evil, and evil-ghostel** (chosen).
   It's simpler, and nothing in this setup runs ghostel without evil.
2. **Two files, mirroring upstream's `ghostel` and `evil-ghostel` split.**
   The ghostel part would work without evil, at the cost of an extra file
   and `use-package` block for a case that doesn't occur.

## Design

### `lisp/ba-ghostel.el`

- `(require 'ghostel)`, `(require 'evil)`, and `(require 'evil-ghostel)`.
- These move unchanged from `use-package evil-ghostel`'s `:config`:
  `ba/ghostel--claude-fullscreen-p`, `ba/ghostel--send-scroll-key`,
  `ba/evil-ghostel--scroll`, the six `ba/evil-ghostel-scroll-*` and
  `ba/evil-ghostel-goto-*` commands, the `evil-add-command-properties` call
  that sets `:jump`, `ba/evil-ghostel-previous-line`,
  `ba/ghostel--claude-output-end`, `ba/evil-ghostel-next-line`, and
  `ba/evil-ghostel--claude-anchor-inhibit`. Their comments move with them.
- These move unchanged from `use-package ghostel`'s `:config`:
  `ba/ghostel-fix-spinner-glyphs`, `ba/ghostel-send-shift-return`,
  `ba/ghostel-send-escape`, and `ba/ghostel-restore-name-on-finish`.
- `ba/switch-to-ghostel` moves from `lisp/ba.el`.

### `config.el`

- `use-package evil-ghostel` keeps `:ensure`, `:after`, and `:hook`. Its
  `:config` goes away.
- `use-package ghostel` keeps `:defer` and the buffer-name `setopt`, with
  its comment.
- New block:

  ```elisp
  (use-package ba-ghostel
    :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
    :after evil-ghostel
    :commands ba/switch-to-ghostel
    :config
    (add-hook 'ghostel-inhibit-anchor-functions
              #'ba/evil-ghostel--claude-anchor-inhibit)
    (add-hook 'ghostel-command-finish-functions
              #'ba/ghostel-restore-name-on-finish)
    (evil-define-key* 'normal evil-ghostel-mode-map ...)  ; the eight remaps
    (map! :map ghostel-mode-map
          :i "S-<return>" #'ba/ghostel-send-shift-return
          "C-<escape>" #'ba/ghostel-send-escape))
  ```

  `:after evil-ghostel` loads the library when ghostel loads, which is when
  the old `:config` blocks ran. `:commands` lets `SPC o 1` through
  `SPC o 4` load it before any ghostel buffer exists.

## Verification

- Byte-compile `lisp/ba-ghostel.el` in batch: no warnings.
- `test/ba-ghostel-test.el` (ERT): `ba/ghostel--claude-output-end` returns
  the line above the input box's rule, and falls back to the last line
  when no input box is present. The scroll commands call their evil
  fallback when Claude Code isn't fullscreen.
- In batch, evaluate `config.el`'s `use-package` forms: `ba/switch-to-ghostel`
  is an autoload, and after ghostel and evil-ghostel load, both hooks and
  the eight remaps are in place.
- After a restart: scrolling in fullscreen Claude Code, `S-RET`,
  `C-<escape>`, `SPC o 1`, and the title clearing when a command finishes.
