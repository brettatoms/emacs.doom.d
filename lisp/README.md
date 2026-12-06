# claude-eww

Render rich HTML output from a terminal coding agent into an Emacs `eww`
popup.

When you run a terminal agent — Claude Code, aider, or anything else — inside
an Emacs terminal buffer (vterm, eat, term/ansi-term, ghostel), the agent is a
subprocess of Emacs. If the Emacs server is running, that subprocess can call
`emacsclient --eval` to push content back up into the parent Emacs.
`claude-eww` is the Emacs side of that bridge: it renders an HTML file or
string in a dedicated popup buffer, so the agent can show structured output —
comparison tables, diffs, dashboards — as rendered HTML next to the terminal
instead of as ASCII you'd otherwise leave Emacs to read.

```
agent (subprocess)  ──writes HTML to temp file──┐
                    ──emacsclient --eval─────────┤
                                                 ▼
parent Emacs        claude-eww-show-file → *claude-eww* popup (shr/eww)
```

## Why

A terminal is a poor medium for wide tables, multi-column comparisons, and
structured status output. A browser renders them well but means leaving Emacs.
If you already live in Emacs and run your agent in an Emacs terminal, the
parent Emacs is right there — `eww` can render the HTML in a popup window you
never have to switch applications to see.

This is the [HTML-as-output](https://claude.com/blog/using-claude-code-the-unreasonable-effectiveness-of-html)
idea, kept inside Emacs.

## Requirements

- Emacs 27.1+ with `libxml2` (for `libxml-parse-html-region`) — standard in
  almost all builds.
- A running Emacs server (`M-x server-start`, or `(server-start)` in your
  init; Doom starts one by default).
- The agent running inside an Emacs terminal (vterm, eat, term, ghostel). Any
  of them sets the `INSIDE_EMACS` environment variable, which the shell bridge
  keys off.

No external dependencies, no compilation. Rendering uses Emacs' built-in
`shr`/`eww` engine.

## Install

### 1. The Emacs package

Put `claude-eww.el` on your `load-path` and load it. The entry points are
autoloaded, so a `require` is optional.

**Doom Emacs** — add a local recipe in `packages.el`:

```elisp
(package! claude-eww
  :recipe (:host github :repo "youruser/claude-eww"))
```

or, if vendored under `lisp/` in your private config:

```elisp
(use-package! claude-eww
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :commands (claude-eww-show-file claude-eww-show-string)
  :init
  (set-popup-rule! "^\\*claude-eww\\*$"
    :side 'right :size 0.45 :select nil :quit t :ttl nil))
```

**vanilla / `use-package`:**

```elisp
(use-package claude-eww
  :load-path "/path/to/claude-eww"
  :commands (claude-eww-show-file claude-eww-show-string))
```

### 2. The shell bridge

Install the `claude-eww` script somewhere on your `PATH` (e.g.
`~/.local/bin/claude-eww`) and make it executable:

```sh
install -m 755 bin/claude-eww ~/.local/bin/claude-eww
```

The script reads HTML from stdin or a file, writes it to a temp file, and calls
the Emacs entry point via `emacsclient`. It no-ops with a clear message when
not inside an Emacs terminal or when no Emacs server is reachable.

## Usage

From inside the agent's terminal:

```sh
# Pipe HTML in
some-command | claude-eww --title "AWS account status"

# Or render a file
claude-eww --title "Migration plan" /tmp/plan.html
```

`--title` becomes the popup's header line. A single buffer (`*claude-eww*`) is
reused and overwritten on each call, so repeated renders update the same popup
rather than stacking windows.

### Driving it from Claude Code

This repo includes a Claude Code skill (`skills/claude-eww/SKILL.md`) that tells
the agent to auto-render genuinely rich content (tables, diffs, dashboards) via
the bridge when running inside an Emacs terminal, and to keep prose in the
terminal. Copy it into `~/.claude/skills/claude-eww/`.

## Rendering: what works, what doesn't

The backend is `shr`, Emacs' built-in HTML renderer. **It is not a web
browser** — no JavaScript, no layout CSS. Verified against real output:

**Renders well:**
- `<table>` layout — clean column alignment, header rows, `colspan`/`rowspan`.
  This is shr's best feature; use tables for all structure.
- Foreground `color:` on spans/headings/cells — the one CSS property that
  reliably survives. Use it for status/severity cues.
- Semantic structure: `<h1>`–`<h3>`, `<p>`, `<ul>`/`<ol>`, `<dl>`,
  `<blockquote>`, `<hr>`.
- `<pre>` and `<code>` — preserved whitespace, monospace. Good for diffs.
- Images, including SVG when Emacs has librsvg.

**Silently dropped:**
- `background` / `background-color` — no block or cell fills.
- `border`, `padding`, `margin` — no boxes or callout cards.
- `<script>`, external/`<style>` CSS, web fonts, flexbox/grid, positioning.

So: lay out with tables (not bordered `<div>` cards), convey status with
foreground `color:` only, and use `<pre>` for code/diffs. For diagrams, emit
SVG (if librsvg is present) or `<pre>` ASCII — Mermaid won't run.

## Configuration

| Variable | Default | Purpose |
|---|---|---|
| `claude-eww-buffer-name` | `"*claude-eww*"` | Display buffer name. |
| `claude-eww-select-window` | `nil` | Whether to focus the popup after rendering. |
| `claude-eww-renderer-function` | `#'claude-eww-render-with-shr` | Backend renderer. |
| `claude-eww-display-buffer-action` | `nil` | Explicit `display-buffer` action; `nil` defers to `display-buffer-alist` / popup rules. |
| `claude-eww-after-render-hook` | `nil` | Run in the buffer after rendering. |

### Window placement

By default `claude-eww` calls `display-buffer` and lets your
`display-buffer-alist` (or a Doom `set-popup-rule!`) place the buffer — see the
Doom example above. To configure placement from the package itself instead, set
`claude-eww-display-buffer-action`:

```elisp
(setq claude-eww-display-buffer-action
      '((display-buffer-in-side-window)
        (side . right) (window-width . 0.45)))
```

### Full-fidelity rendering with xwidgets

If your Emacs was built `--with-xwidgets`, you can swap in a real WebKit
backend for full CSS/JS fidelity (flexbox, grid, Mermaid, etc.):

```elisp
(setq claude-eww-renderer-function #'claude-eww-render-with-xwidget)
```

`claude-eww-render-with-xwidget` signals a `user-error` on a build without
xwidget support, so it's safe to set conditionally:

```elisp
(when (featurep 'xwidget-internal)
  (setq claude-eww-renderer-function #'claude-eww-render-with-xwidget))
```

You can also supply your own renderer function: it's called with `(html title)`
in the display buffer and should fill it.

## License

GPL-3.0-or-later.
