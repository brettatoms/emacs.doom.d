;;; claude-eww.el --- Render terminal-agent HTML output in an Emacs popup -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Adams

;; Author: Brett Adams <brett.adams@banzai.org>
;; Maintainer: Brett Adams <brett.adams@banzai.org>
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: hypermedia, tools, processes
;; URL: https://github.com/bsadams/claude-eww

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; When you run a terminal coding agent (Claude Code, aider, etc.) inside an
;; Emacs terminal buffer -- vterm, eat, term/ansi-term, or ghostel -- the
;; agent is a subprocess of Emacs.  If the Emacs server is running, that
;; subprocess can call `emacsclient --eval' to push content back up into the
;; parent Emacs.  This package is the Emacs side of that bridge: it renders an
;; HTML file or string in a dedicated popup buffer so the agent can show rich,
;; structured output (comparison tables, diffs, dashboards) without you
;; switching to a browser.
;;
;; The rendering backend is Emacs' built-in `shr'/`eww' engine.  shr is not a
;; web browser: it has no JavaScript and no layout CSS (flexbox/grid).  It
;; renders semantic HTML well -- tables, headings, lists, <pre>, blockquotes,
;; inline color, and images (including SVG when Emacs has librsvg).  Author
;; HTML for that engine: lay out with tables, not flex; use <pre> for diffs;
;; emit pre-rendered SVG for diagrams.
;;
;; A renderer seam (`claude-eww-renderer-function') lets you swap in an
;; xwidget-webkit backend on an Emacs built --with-xwidgets, which gives full
;; CSS/JS fidelity.  See `claude-eww-render-with-xwidget'.
;;
;; Entry points:
;;   `claude-eww-show-file'    -- render an HTML file
;;   `claude-eww-show-string'  -- render an HTML string
;;
;; These are normally driven from the shell by the bundled `claude-eww'
;; script, e.g.  some-command | claude-eww
;; which writes a temp file and calls
;;   emacsclient --eval '(claude-eww-show-file "/tmp/....html")'

;;; Code:

(require 'shr)
(require 'eww)

(defgroup claude-eww nil
  "Render terminal-agent HTML output in an Emacs popup."
  :group 'hypermedia
  :prefix "claude-eww-")

(defcustom claude-eww-buffer-name "*claude-eww*"
  "Name of the buffer used to display rendered HTML.
A single buffer is reused across calls so window/popup rules stay
stable.  Wrap the name in earmuffs to mark it a special buffer."
  :type 'string
  :group 'claude-eww)

(defcustom claude-eww-select-window nil
  "Whether to select the popup window after rendering.
When nil (the default) the HTML appears but keyboard focus stays
where it was -- usually the terminal buffer running the agent."
  :type 'boolean
  :group 'claude-eww)

(defcustom claude-eww-renderer-function #'claude-eww-render-with-shr
  "Function used to render HTML into the display buffer.
Called with two arguments: the HTML string and the title string
\(may be nil).  It runs with the display buffer current and should
fill it with rendered content.

Built-in choices:
  `claude-eww-render-with-shr'      -- built-in shr/eww engine (default)
  `claude-eww-render-with-xwidget'  -- WebKit, needs --with-xwidgets

You may also supply your own function."
  :type 'function
  :group 'claude-eww)

(defcustom claude-eww-display-buffer-action nil
  "Optional `display-buffer' ACTION for the popup buffer.
When nil, normal `display-buffer-alist' handling applies, so a
Doom `set-popup-rule!' or a plain `display-buffer-alist' entry for
`claude-eww-buffer-name' governs placement.  Set this to override
that with an explicit action, e.g.

  (setq claude-eww-display-buffer-action
        \\='((display-buffer-in-side-window)
          (side . right) (window-width . 0.45)))"
  :type '(choice (const :tag "Use display-buffer-alist" nil)
                 (cons :tag "Explicit display-buffer action" sexp sexp))
  :group 'claude-eww)

(defcustom claude-eww-after-render-hook nil
  "Hook run in the display buffer after HTML has been rendered."
  :type 'hook
  :group 'claude-eww)

(defvar-local claude-eww--title nil
  "Title supplied for the currently displayed HTML, if any.")

;;;; Rendering backends

(defun claude-eww-render-with-shr (html title)
  "Render HTML string into the current buffer using shr.
TITLE, when non-nil, is used for the header line."
  (let ((inhibit-read-only t))
    (erase-buffer)
    ;; Parse and render with shr; this is exactly what eww does for a
    ;; local document, minus the network machinery.
    (let ((dom (with-temp-buffer
                 (insert html)
                 (libxml-parse-html-region (point-min) (point-max)))))
      (shr-insert-document dom))
    (goto-char (point-min)))
  (setq claude-eww--title title))

(declare-function xwidget-webkit-goto-uri "xwidget")
(declare-function make-xwidget "xwidget")

(defun claude-eww-render-with-xwidget (html _title)
  "Render HTML in a WebKit xwidget in the current buffer.
Signals a `user-error' if this Emacs was built without xwidgets.
HTML is written to a temp file and loaded via a file:// URI."
  (unless (and (featurep 'xwidget-internal) (fboundp 'make-xwidget))
    (user-error "This Emacs was built without xwidget support"))
  (let ((file (make-temp-file "claude-eww-" nil ".html" html)))
    (require 'xwidget)
    (xwidget-webkit-browse-url (concat "file://" file) t)))

;;;; Display

(defun claude-eww--prepare-buffer ()
  "Return the display buffer, in `claude-eww-mode'."
  (let ((buf (get-buffer-create claude-eww-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'claude-eww-mode)
        (claude-eww-mode)))
    buf))

(defun claude-eww--update-header (buffer)
  "Set BUFFER's header line from its title, if any."
  (with-current-buffer buffer
    (setq header-line-format
          (when claude-eww--title
            (concat " " claude-eww--title)))))

;;;###autoload
(defun claude-eww-show-string (html &optional title)
  "Render HTML string in the `claude-eww' popup buffer.
TITLE, when non-nil, is shown in the header line.  Returns the
display buffer.  The window is selected only when
`claude-eww-select-window' is non-nil."
  (let ((buffer (claude-eww--prepare-buffer)))
    (with-current-buffer buffer
      (funcall claude-eww-renderer-function html title)
      (claude-eww--update-header buffer)
      (run-hooks 'claude-eww-after-render-hook))
    (let ((window (display-buffer buffer claude-eww-display-buffer-action)))
      (when (and window claude-eww-select-window)
        (select-window window)))
    buffer))

;;;###autoload
(defun claude-eww-show-file (file &optional title)
  "Render the HTML in FILE in the `claude-eww' popup buffer.
TITLE is passed through to `claude-eww-show-string'.  This is the
entry point the bundled shell bridge calls via `emacsclient'."
  (claude-eww-show-string
   (with-temp-buffer
     (insert-file-contents file)
     (buffer-string))
   title))

;;;; Mode

(defvar claude-eww-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "g") #'eww-reload)
    map)
  "Keymap for `claude-eww-mode'.")

(define-derived-mode claude-eww-mode special-mode "Claude-EWW"
  "Major mode for HTML rendered from a terminal agent.
Inherits shr/eww keybindings for following links and navigation."
  :interactive nil
  ;; eww-mode keymap gives us shr link navigation (TAB, RET, etc.);
  ;; inherit from it so rendered links behave as users expect.
  (set-keymap-parent claude-eww-mode-map eww-mode-map)
  (use-local-map claude-eww-mode-map)
  (setq-local shr-inhibit-images nil)
  (setq buffer-read-only t))

(provide 'claude-eww)

;;; claude-eww.el ends here
