;;; ba-ghostel.el --- Personal ghostel and evil-ghostel commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Commands and helpers for ghostel terminals, mostly for running Claude Code
;; in them: scroll keys and line motions that reach Claude Code's fullscreen
;; mode, key senders, title cleanup, and buffer switching.
;;
;; This file has no Doom dependencies.  Hooks, keybindings, and settings live
;; in config.el.

;;; Code:

(require 'cl-lib)
(require 'ghostel)
(require 'evil)
(require 'evil-ghostel)

;; Claude Code's fullscreen mode (`/tui fullscreen') draws on the alt
;; screen, which has no scrollback for Emacs to scroll; Claude Code scrolls
;; its own output.  Forward the scroll keys it understands instead, but only
;; to Claude Code: other alt-screen apps (vim, less, htop) keep evil's
;; behavior.
(defun ba/ghostel--claude-fullscreen-p ()
  "Non-nil when Claude Code is running fullscreen in this ghostel buffer."
  (and (ghostel-alt-screen-p)
       (when-let* ((pid (ghostel-foreground-pid)))
         (equal (alist-get 'comm (process-attributes pid)) "claude"))))

(defun ba/ghostel--send-scroll-key (key mods)
  "Send KEY with MODS without snapping point to the terminal cursor.
`ghostel-send-key' treats every key as typed input, which with
`ghostel-scroll-on-input' anchors point to Claude Code's input box."
  (let ((ghostel-scroll-on-input nil))
    (ghostel-send-key key mods)))

(defun ba/evil-ghostel--scroll (key mods fallback)
  "Send KEY with MODS to fullscreen Claude Code, else call FALLBACK."
  (if (ba/ghostel--claude-fullscreen-p)
      (ba/ghostel--send-scroll-key key mods)
    (call-interactively fallback)))

(defun ba/evil-ghostel-scroll-up ()
  "Send PgUp to fullscreen Claude Code, else `evil-scroll-up'."
  (interactive)
  (ba/evil-ghostel--scroll "prior" nil #'evil-scroll-up))

(defun ba/evil-ghostel-scroll-down ()
  "Send PgDn to fullscreen Claude Code, else `evil-scroll-down'."
  (interactive)
  (ba/evil-ghostel--scroll "next" nil #'evil-scroll-down))

(defun ba/evil-ghostel-scroll-page-up ()
  "Send PgUp to fullscreen Claude Code, else `evil-scroll-page-up'."
  (interactive)
  (ba/evil-ghostel--scroll "prior" nil #'evil-scroll-page-up))

(defun ba/evil-ghostel-scroll-page-down ()
  "Send PgDn to fullscreen Claude Code, else `evil-scroll-page-down'."
  (interactive)
  (ba/evil-ghostel--scroll "next" nil #'evil-scroll-page-down))

(defun ba/evil-ghostel-goto-first-line ()
  "Send Ctrl+Home to fullscreen Claude Code, else `evil-goto-first-line'."
  (interactive)
  (ba/evil-ghostel--scroll "home" "ctrl" #'evil-goto-first-line))

(defun ba/evil-ghostel-goto-line ()
  "Send Ctrl+End to fullscreen Claude Code, else `evil-ghostel-goto-cursor'."
  (interactive)
  (ba/evil-ghostel--scroll "end" "ctrl" #'evil-ghostel-goto-cursor))

;; Keep the jump-list entry the wrapped motions record.
(dolist (cmd '(ba/evil-ghostel-goto-first-line ba/evil-ghostel-goto-line))
  (evil-add-command-properties cmd :jump t))

;; j and k scroll one line once point is at the edge of Claude Code's
;; output area, as in an ordinary buffer.  Claude Code has no default one-line scroll key, so
;; Ctrl+Shift+Up and Ctrl+Shift+Down are bound to `scroll:lineUp' and
;; `scroll:lineDown' in ~/.claude/keybindings.json.  Motions, not plain
;; commands, so evil keeps the goal column across j and k.
(evil-define-motion ba/evil-ghostel-previous-line (count)
  "Move COUNT lines up; on the top row, scroll fullscreen Claude Code."
  :type line
  (if (and (= (line-beginning-position) (point-min))
           (ba/ghostel--claude-fullscreen-p))
      (dotimes (_ (or count 1))
        (ba/ghostel--send-scroll-key "up" "shift,ctrl"))
    (evil-previous-line count)))

(defun ba/ghostel--claude-output-end ()
  "Return the start of the last line of Claude Code's output area.
That is the line above the rule over the input box, the second full-width
rule from the bottom.  Without an input box, such as during a permission
dialog, return the start of the buffer's last line."
  (save-excursion
    (goto-char (point-max))
    (forward-line -1)
    (let ((last (point))
          (rule "^─\\{20\\}"))
      (if (and (re-search-backward rule nil t)
               (re-search-backward rule nil t)
               (zerop (forward-line -1)))
          (point)
        last))))

(evil-define-motion ba/evil-ghostel-next-line (count)
  "Move COUNT lines down; on the last output row, scroll fullscreen Claude Code."
  :type line
  (if (and (ba/ghostel--claude-fullscreen-p)
           (= (line-beginning-position) (ba/ghostel--claude-output-end)))
      (dotimes (_ (or count 1))
        (ba/ghostel--send-scroll-key "down" "shift,ctrl"))
    (evil-ghostel-next-line count)))

;; Each redraw anchors point to the terminal cursor, which in Claude Code
;; sits in the input box, so a scroll's redraw yanks point there.
;; evil-ghostel vetoes that anchor in normal state only at a shell prompt;
;; do the same while Claude Code runs fullscreen.
(defun ba/evil-ghostel--claude-anchor-inhibit (_window force)
  "Keep normal-state point in place over fullscreen Claude Code, unless FORCE."
  (and (not force)
       (memq evil-state '(normal visual operator motion))
       ghostel--cursor-char-pos
       (/= (point) ghostel--cursor-char-pos)
       (ba/ghostel--claude-fullscreen-p)))

(defun ba/ghostel-fix-spinner-glyphs ()
  "Remap glyphs to ASCII `*' that emacs renders in proportional fallback
fonts, causing line jitter as Claude Code's spinner/status icons flash.
Covers the Dingbats block (U+2700-U+27BF) and U+23FA (BLACK CIRCLE FOR
RECORD), the flashing action-marker icon. None of these glyphs exist in
any monospace font on macOS, so the only stable fix is substitution."
  (unless buffer-display-table
    (setq buffer-display-table (make-display-table)))
  (let ((glyph (vector (make-glyph-code ?* 'default))))
    (cl-loop for c from #x2700 to #x27BF
             do (aset buffer-display-table c glyph))
    (aset buffer-display-table #x23FA glyph)))

(defun ba/ghostel-send-shift-return ()
  "Send Shift+Enter to ghostel using CSI u encoding.
Forces the literal byte sequence so it works even when the TUI hasn't
negotiated CSI-u / Kitty keyboard mode (mirrors `vterm-send-shift-return')."
  (interactive)
  (ghostel-send-string "\e[13;2u"))

(defun ba/ghostel-send-escape ()
  "Send <escape> to the ghostel terminal."
  (interactive)
  (ghostel-send-key "escape"))

(defun ba/ghostel-restore-name-on-finish (buffer _exit-status)
  "Clear BUFFER's stale terminal title when a command finishes.
A program like Claude Code sets the terminal title to its session name
and does not clear it on exit, so the title lingers in the mode line, and
in the buffer name once `ghostel-buffer-name-function' is set.
`ghostel--set-title' with nil is ghostel's own title-clear path: it drops
the title, reverts a title-derived name to `ghostel--initial-name', and
refreshes `mode-line-buffer-identification'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (ghostel--set-title nil))))

(defun ba/switch-to-ghostel (n)
  "Switch to ghostel buffer N, creating it if needed.
Mirrors `ba/switch-to-vterm' but delegates to `ghostel', which handles
buffer reuse via its identity tracker even when title tracking has
renamed the buffer.
A freshly created buffer is already in insert state and has not been
redrawn yet, so `evil-ghostel--insert-state-entry' would fail on a nil
`ghostel--cursor-pos'.  Only switch state when there is a state to switch."
  (interactive "p")
  (ghostel n)
  (unless (evil-insert-state-p)
    (evil-insert-state 1)))

(provide 'ba-ghostel)

;;; ba-ghostel.el ends here
