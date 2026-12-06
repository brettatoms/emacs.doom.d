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

A ghostel buffer counts as "running Claude" when a `claude` process is a
**descendant** of its terminal shell.

- Each ghostel buffer stores the OS pid of its shell child in the buffer-local
  `ghostel--pid`.
- `claude` is not always a *direct* child of that pid. The depth is
  platform-dependent:
  - **Linux:** ghostel's pid is the shell itself, and `claude`'s parent is that
    shell — so `claude` is a direct child.
  - **macOS:** ghostel spawns the terminal through `/usr/bin/login`, so the tree
    is `login (ghostel--pid) → zsh → claude`. `claude`'s parent is the `zsh`,
    which is a *child* of `ghostel--pid`, not `ghostel--pid` itself.
- So we match on **ancestry**, not direct parentage: for each `claude` process
  (`comm == "claude"`), walk up the ppid chain and record every ancestor pid. A
  ghostel buffer is "running Claude" when its `ghostel--pid` is in that set.
- We build the ppid map and collect `claude` pids in a single
  `list-system-processes` + `process-attributes` scan (avoids an
  O(buffers x processes) blowup), then walk ancestry once per `claude` process.

This is independent of the terminal title, so other title-setting TUIs (htop,
vim, lazygit, btop) do not pollute the list. It is also independent of the
`claude-code-ide` package — sessions launched by typing `claude` at a ghostel
shell prompt are detected the same as any other.

Portability: relies on `process-attributes` returning `ppid` and `comm`, which
holds on both Linux and macOS (`comm` is literally `claude` on both). The
ancestry walk guards against cycles and pids missing from the map (e.g. pid 0
or already-reaped parents).

## Completion

Candidates are displayed by **session name** — the buffer-local `ghostel-title`
that Claude sets via OSC 2 — so the user types the session name directly. If a
Claude buffer has no title (edge case), fall back to the buffer name. Ghostel
already uniquifies buffer names, so name collisions resolve to distinct buffers.

Empty case: if no Claude sessions are found, `(message "No Claude sessions
running")` and do nothing. The command is purely a switcher.

## Switch behavior

`switch-to-buffer` in the same window (matching `SPC b b`), then
`evil-insert-state` to match the existing `ba/switch-to-ghostel`.

## Implementation

Helpers — one system-process scan to build the ppid map and collect `claude`
pids, then an ancestry walk that yields the set of terminal pids running Claude:

```elisp
(defun ba/claude-process-tree ()
  "Return a cons of (PPID-MAP . CLAUDE-PIDS) from one system-process scan.
PPID-MAP maps each pid to its parent pid.  CLAUDE-PIDS is the list of
pids whose `comm' is `claude'."
  (let ((ppid-map (make-hash-table :test 'eql))
        (claude-pids nil))
    (dolist (p (list-system-processes))
      (let ((attrs (process-attributes p)))
        (puthash p (alist-get 'ppid attrs) ppid-map)
        (when (equal (alist-get 'comm attrs) "claude")
          (push p claude-pids))))
    (cons ppid-map claude-pids)))

(defun ba/claude-terminal-pids ()
  "Return a hash set of terminal pids that (transitively) run `claude'.
For each `claude' process, walks up the parent chain and records every
ancestor pid.  This matches whether `claude' is a direct child of the
ghostel shell (Linux) or a grandchild via a `/usr/bin/login' wrapper
\(macOS), and tolerates any other intervening processes."
  (let* ((tree (ba/claude-process-tree))
         (ppid-map (car tree))
         (claude-pids (cdr tree))
         (set (make-hash-table :test 'eql)))
    (dolist (pid claude-pids set)
      ;; Walk up the ancestry chain, guarding against cycles and pids
      ;; missing from the map (e.g. pid 0 / already-reaped parents).
      (let ((cur (gethash pid ppid-map))
            (seen (make-hash-table :test 'eql)))
        (while (and cur (not (gethash cur seen)))
          (puthash cur t seen)
          (puthash cur t set)
          (setq cur (gethash cur ppid-map)))))))
```

Command:

```elisp
(defun ba/switch-to-claude-session ()
  "Switch to a ghostel buffer running Claude Code, chosen by session name."
  (interactive)
  (let* ((claude-terminals (ba/claude-terminal-pids))
         (table (cl-loop for buf in (buffer-list)
                         for pid = (buffer-local-value 'ghostel--pid buf)
                         when (and (eq (buffer-local-value 'major-mode buf) 'ghostel-mode)
                                   pid (gethash pid claude-terminals))
                         collect (cons (or (buffer-local-value 'ghostel-title buf)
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
