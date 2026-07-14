# Claude Session Switcher — Design

Date: 2026-07-14

## Problem

Switching between ghostel buffers running Claude Code is slow. The current
workflow is `SPC b b`, type "ghost", then pick from the ghostel buffers. We
want a dedicated command that lists only the ghostel buffers with Claude Code
actually running, presented by session name, so switching is a matter of
typing the session name.

`SPC b c` is currently bound to `clone-buffer`, which is unused. We rebind it.

## Detection

A ghostel buffer counts as "running Claude" when a **direct child process** of
its terminal shell is a `claude` process.

- Each ghostel buffer stores the OS pid of its shell child in the buffer-local
  `ghostel--pid`.
- When Claude runs, it is a direct child of that shell (verified: `claude`'s
  parent is the `zsh` that ghostel spawned; `comm` is literally `claude`).
- We detect it with `list-system-processes` + `process-attributes`, matching on
  `ppid == ghostel--pid` and `comm == "claude"`.

This is independent of the terminal title, so other title-setting TUIs (htop,
vim, lazygit, btop) do not pollute the list. It is also independent of the
`claude-code-ide` package — sessions launched by typing `claude` at a ghostel
shell prompt are detected the same as any other.

Linux-specific: relies on `process-attributes` returning `ppid` and `comm`.
That is fine for the target platform. `comm` may be empty on some other OSes,
but this config runs on Linux.

## Completion

Candidates are displayed by **session name** — the buffer-local `ghostel--title`
that Claude sets via OSC 2 — so the user types the session name directly. If a
Claude buffer has no title (edge case), fall back to the buffer name. Ghostel
already uniquifies buffer names, so name collisions resolve to distinct buffers.

Empty case: if no Claude sessions are found, `(message "No Claude sessions
running")` and do nothing. The command is purely a switcher.

## Switch behavior

`switch-to-buffer` in the same window (matching `SPC b b`), then
`evil-insert-state` to match the existing `ba/switch-to-ghostel`.

## Implementation

Helper — is Claude a direct child of PID:

```elisp
(defun ba/claude-running-under-pid-p (pid)
  "Return non-nil if a direct child of PID is a `claude' process."
  (when pid
    (cl-some (lambda (p)
               (let ((attrs (process-attributes p)))
                 (and (eql (alist-get 'ppid attrs) pid)
                      (equal (alist-get 'comm attrs) "claude"))))
             (list-system-processes))))
```

Command:

```elisp
(defun ba/switch-to-claude-session ()
  "Switch to a ghostel buffer running Claude Code, chosen by session name."
  (interactive)
  (let ((table (cl-loop for buf in (buffer-list)
                        for pid = (buffer-local-value 'ghostel--pid buf)
                        when (and (eq (buffer-local-value 'major-mode buf) 'ghostel-mode)
                                  (ba/claude-running-under-pid-p pid))
                        collect (cons (or (buffer-local-value 'ghostel--title buf)
                                          (buffer-name buf))
                                      buf))))
    (if (null table)
        (message "No Claude sessions running")
      (let ((choice (completing-read "Claude session: " table nil t)))
        (switch-to-buffer (cdr (assoc choice table)))
        (evil-insert-state 1)))))
```

Keybinding:

```elisp
(map! :leader "b c" #'ba/switch-to-claude-session)
```

## File placement

- `ba/switch-to-claude-session` and `ba/claude-running-under-pid-p` in
  `~/.doom.d/ba.el`, next to `ba/switch-to-ghostel`.
- The keybinding in `config.el`, near the other `b`/ghostel bindings.

## Tradeoffs

- Linux-only (uses `process-attributes` ppid/comm).
- Scans all system processes once per invocation — negligible for an
  interactive command.
- Detects Claude regardless of launch method; no dependency on
  `claude-code-ide`.
