;; ~/.doom.d/config.el -*- lexical-binding: t; -*-
;;
;; To reenable font smoothing on Mac
;; defaults write org.gnu.Emacs CGFontRenderingFontSmoothingDisabled -bool NO
;;
;; To control anti-aliasing on OSX:
;; defaults write org.gnu.Emacs AppleFontSmoothing -int 0 (none)
;; defaults write org.gnu.Emacs AppleFontSmoothing -int 1 (light)
;; defaults write org.gnu.Emacs AppleFontSmoothing -int 2 (medium)
;; defaults write org.gnu.Emacs AppleFontSmoothing -int 3 (strong)

;; Maximize frame on startup
(unless (frame-parameter nil 'fullscreen)
  (toggle-frame-maximized))

;; Set platform specific variables
(cond
 ((string-equal system-type "darwin")
  (global-set-key (kbd "<pinch>")        'ignore) ;; disable accidental zoom from touchpad
  (global-set-key (kbd "<C-wheel-up>")   'ignore)
  (global-set-key (kbd "<C-wheel-down>") 'ignore)
  (global-set-key (kbd "<C-mouse-4>")    'ignore)
  (global-set-key (kbd "<C-mouse-5>")    'ignore)
  ;; This needs to be set for doom to use fd on Mac since doom adds some weird advice to
  ;; projectile-get-ext-command. Both of these commands should be found with
  ;; executable-find but for some reason they're nil.
  (setopt doom-fd-executable "/opt/homebrew/bin/fd"
          doom-ripgrip-executable "/opt/homebrew/bin/rg"
          ;; Performance improvements from
          ;; https://readingworldmagazine.com/emacs/2021-08-11-2021-08-11-emacs-snitch-and-how-to-improve-performance/
          ns-use-srgb-colorspace t
          mac-command-modifier 'ctrl
          mac-control-modifier 'meta
          mac-option-modifier 'meta)))

;; Sizes are in pixels, and Emacs ignores GNOME's text scaling factor. The Linux
;; size is for a 4K monitor at 100% display scale.
(let ((size (if (eq system-type 'gnu/linux) 26 18)))
  (set-frame-font (format "CommitMono:size=%d" size))
  (setq doom-font (font-spec :family "CommitMono"
                             :size size)))

;; Route Braille (used by terminal spinners like Claude Code's) to a
;; monospace font that has the glyphs. Default fallback is Apple Braille,
;; which is proportional and causes line jitter as the spinner cycles.
(set-fontset-font t '(#x2800 . #x28FF) "CommitMono Nerd Font Mono")

(setopt inhibit-startup-screen t
        doom-localleader-key ","
        doom-snippets-dir (expand-file-name "~/emacs/snippets")

        ;; Disable workspace switching for projects to allow us to have files open
        ;; from different projects in the same frame.
        +workspaces-on-switch-project-behavior nil

        ;; TODO: trying to remove annoying messsage when killing buffers not in
        ;; perspective....maybe best we just disable perspective mode
        persp-autokill-buffer-on-remove 'dont-ask-kill-weak

        ;; The indexing method can't be 'alien if we want to sort by recently-active
        projectile-indexing-method 'hybrid
        projectile-sort-order 'recently-active

        ;; ws-butler-global-mode t
        enable-local-variables t

        ;; Set jit-lock-defer-time to 0 to defer fontification until there is not
        ;; pending input.
        jit-lock-defer-time 0

        ;; https://docs.cider.mx/cider/troubleshooting.html#empty-java-stacktraces
        ;; cider-clojure-cli-global-options "-J-XX:-OmitStackTraceInFastThrow"

        auth-sources '("~/.authinfo")

        ;; TODO: This is disabled b/c it cause keypress lag.
        ;; evil-escape-key-sequence "kj"

        ;; For faster rending in large files
        bidi-paragraph-direction 'left-to-right
        bidi-display-reordering 'left-to-right
        bidi-inhibit-bpa t

        global-so-long-mode t

        ;; Always create a new buffer for an async shell comamnd if the default buffer
        ;; has a process attached.
        async-shell-command-buffer 'new-buffer

        ;; Number of lines from the edge of the buffer to start scrolling
        ;; scroll-margin 4
        )

;; allow saving the buffer in insert mode without leaving insert mode
(map! "C-x s" 'save-buffer)

(map! :leader
      ;; SPC-. finds a file in the same directory as the open file
      :g "." (lambda ()
               (interactive)
               (let ((default-directory (file-name-directory buffer-file-name)))
                 (call-interactively #'find-file)))

      ;; Open the project magit status buffer like Spacemacs
      :g "p v" 'projectile-vc
      :g "p t" 'projectile-toggle-between-implementation-and-test

      ;; TODO: unbind SPC-o-f to open a new frame

      ;; Go to the next Flycheck error like Spacemacs
      :g "e n" 'flycheck-next-error
      :g "e l" 'flycheck-list-errors

      ;; Search in project like Spacemacs
      ;; :g "/" '+default/search-project

      ;; Toggle line comments
      :nv ";" 'evilnc-comment-or-uncomment-lines

      ;; Toggle line (comments)
      ;; :nv "r l" 'ivy-resume

      ;; TODO: This conflicts with the doom search commands, e.g. SPC-s-p but it seems like
      ;; it shouldn't b/c its only when in visual mode.
      ;; :v "s" 'evil-surround-region

      :nv "j l" 'evil-avy-goto-line
      :nv "j w" 'evil-avy-goto-word-1

      ;; Spacemacs style window jumping
      ;; :g "0" 'winum-select-window-0-or-10
      :g "0" 'treemacs-select-window
      :g "1" 'winum-select-window-1
      :g "2" 'winum-select-window-2
      :g "3" 'winum-select-window-3
      :g "4" 'winum-select-window-4

      :g "5" 'winum-select-window-5

      ;; "SPC o f" causes me to open a lot of new frames on accident
      :nv "o f" nil

      :nv "b x" 'doom/switch-to-scratch-buffer
      :nv "b s" 'doom/switch-to-scratch-buffer

      :nv "r s" 'replace-string
      :nv "r r" 'replace-string
      :nv "r q" 'query-replace

      :nv "f o" 'ba/xdg-open)

;; Personal commands; loaded before the bindings and advice below that use them.
(use-package ba
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :config
  (map!
   :leader
   :nv "o 1" (defun ba/switch-to-ghostel-1 () (interactive) (ba/switch-to-ghostel 1))
   :nv "o 2" (defun ba/switch-to-ghostel-2 () (interactive) (ba/switch-to-ghostel 2))
   :nv "o 3" (defun ba/switch-to-ghostel-3 () (interactive) (ba/switch-to-ghostel 3))
   :nv "o 4" (defun ba/switch-to-ghostel-4 () (interactive) (ba/switch-to-ghostel 4))
   "b c" #'agent-shell-switch-buffer))

;; C-g in insert state. corfu-map and yas-keymap outrank the insert-state map,
;; so the command has to be bound in those maps too or they swallow the key.
(with-eval-after-load 'corfu
  (define-key corfu-map (kbd "C-g") #'ba/insert-escape))
(with-eval-after-load 'yasnippet
  (define-key yas-keymap (kbd "C-g") #'ba/insert-escape))
(with-eval-after-load 'evil
  (evil-define-key* '(insert replace) 'global (kbd "C-g") #'ba/insert-escape))

(load-theme 'doom-spacegrey :no-confirm)

;; Darker background than the theme's #2b303b, for more contrast with the text.
;; org-hide's foreground has to match the background or hidden text shows.
;; The current line is highlighted only in the selected window, which marks
;; the window that has focus; Doom's per-window hl-line draws the other
;; windows' lines with `hl-line-nonselected'.
(custom-set-faces
 '(default ((t (:background "#232830"))))
 '(org-hide ((t (:foreground "#232830"))))
 '(hl-line ((t (:background "#1c2026"))))
 '(hl-line-nonselected ((t (:inherit nil)))))

;; agent-shell derives from comint-mode, which Doom leaves out of the
;; current-line highlight.
(add-to-list 'global-hl-line-modes 'agent-shell-mode t)

;; Where ~/devel is a symlink, resolving it leaves projectile and recentf with
;; paths under both spellings.  Abbreviate the resolved path back to ~/devel.
;; `find-file-visit-truename' must stay nil: with it on, `magit-toplevel'
;; returns the resolved root while buffer files keep the abbreviated one, and
;; file-scoped magit commands get a path outside the repository.
(setopt find-file-visit-truename nil)
(let ((devel (expand-file-name "~/devel/"))
      (real (file-truename "~/devel/")))
  (unless (string= devel real)
    (add-to-list 'directory-abbrev-alist
                 (cons (concat "\\`" (regexp-quote real)) devel))))

;; Doom overrides `projectile-dirconfig-file' so a `.project' file can hold the
;; ignore/keep rules, but its override takes no arguments while projectile now
;; passes a project root. Drop it: rules live in `.projectile'. `.project' is
;; still a root marker via `projectile-project-root-files-bottom-up'.
(with-eval-after-load 'projectile
  (advice-remove 'projectile-dirconfig-file #'projectile-dirconfig-file@support-dotproject-file))

(with-eval-after-load 'doom-modeline
  (setopt doom-modeline-lsp nil
          ;; Not really necessary since doom-modeline respects display-time-mode
          doom-modeline-time nil
          doom-modeline-battery nil
          ;; doom-modeline-height 20 ;; This gets overridden by the char size
          doom-modeline-repl nil
          doom-modeline-debug nil
          ;; all-the-icons-scale-factor 1.1
          ))

;; agent-shell buffers get a short mode line: the buffer name on the left and
;; agent-shell's model, mode, and context segment (in misc-info) on the right.
;; Size, position, major mode, and process state say little about a shell.
(with-eval-after-load 'doom-modeline
  (doom-modeline-def-modeline 'agent-shell
    '(bar workspace-name window-number modals matches buffer-info-simple)
    '(misc-info))
  (add-to-list 'doom-modeline-mode-alist '(agent-shell-mode . agent-shell))
  ;; doom-modeline renders the right side with `format-mode-line' and then
  ;; returns it for redisplay to format again, which drops a literal `%' and
  ;; the character after it ("(7%)" shows as "(7").  Escape it once more.
  (defun ba/doom-modeline-escape-rhs-a (parts)
    "Escape `%' in the rendered right side, the last of PARTS."
    (append (butlast parts)
            (list (string-replace "%" "%%" (car (last parts))))))
  (advice-add 'doom-modeline-format--agent-shell :filter-return
              #'ba/doom-modeline-escape-rhs-a))

;; The `matches' segment shows the buffer size when there is nothing to match.
(defun ba/agent-shell-hide-buffer-size-h ()
  "Hide the buffer size from this buffer's mode line."
  (setq-local size-indication-mode nil))
(add-hook 'agent-shell-mode-hook #'ba/agent-shell-hide-buffer-size-h)

(with-eval-after-load 'org
  (setopt org-startup-folded 'fold))

(with-eval-after-load 'devdocs
  (map! :leader
        :map devdocs-mode-map
        :nv "d d" 'devdocs-lookup))

;; clean up whitespace in prog modes
;; (add-hook 'prog-mode-hook #'ws-butler-mode)
(add-hook 'prog-mode-hook
          (lambda ()
            (ws-butler-mode)
            (add-hook 'before-save-hook #'delete-trailing-whitespace)))

;; (add-hook 'prog-mode-hook (lambda () (rainbow-delk)))

;; At startup, not Doom's first file visit: an agent-shell started before any
;; file is opened would otherwise launch its agent without the direnv env.
(envrc-global-mode 1)

(with-eval-after-load 'yasnippet
  ;; TODO: Should we set the doom-snippets-dir instead?
  (setopt +snippets-dir (expand-file-name "~/emacs/snippets")))

(with-eval-after-load 'sql
  (add-hook! 'sql-mode (lambda () (setq-local devdocs-current-docs '("postgresql~16"))))
  (set-popup-rule! "^\*SQL" :ignore t)
  (setopt sql-debug-send t
          sql-send-terminator t))

(with-eval-after-load 'lsp-mode
  ;; TODO: Temporary disable lsp eldoc for performance reasons, mac only?
  (setopt lsp-eldoc-enable-hover nil)

  ;; Fix potential lockups
  ;; https://github.com/hlissner/doom-emacs/issues/4093
  ;; Update 11/17/2022: Disabled  b/c of "too many open files" error
  (setopt lsp-enable-file-watchers nil)

  ;; It seems like the lsp client was still trying to use flake8 even
  ;; though its disabled in the custom settings
  (setopt lsp-pylsp-plugins-flake8-enabled nil)
  (setopt lsp-pylsp-plugins-mccabe-enabled nil)
  (setopt lsp-pylsp-plugins-pycodestyle-enabled nil)
  (setopt lsp-pylsp-plugins-pyflakes-enabled nil)

  ;; Disable lsp-ui. Doom's lsp module turns it on from `lsp-mode-hook' (and
  ;; stops `lsp--auto-configure' from doing so), so removing it there is enough.
  (remove-hook 'lsp-mode-hook #'lsp-ui-mode)

  (add-to-list 'lsp-disabled-clients 'semgrep-ls) ;; semgrep-ls kept crashing
  (add-to-list 'lsp-language-id-configuration '(web-mode . "html"))

  (lsp-register-custom-settings
   '(("pylsp.plugins.black.enabled" t t)
     ("pylsp.plugins.ruff.enabled" t t)
     ;; Don't load other configration sources
     ("pylsp.configurationSources" [])
     ;; The ruff plugins disables flake8, pycodestyle, mccabe and pyflakes
     ;; already but doing it here again for good measure.
     ("pylsp.plugins.flake8.enabled" nil t)
     ("pylsp.plugins.pycodestyle.enabled" nil t)
     ("pylsp.plugins.mccabe.enabled" nil t)
     ("pylsp.plugins.pyflakes.enabled" nil t)
     ;; pylsp mypy config
     ("pylsp.plugins.pylsp_mypy.enabled" t t)
     ("pylsp.plugins.pylsp_mypy.live_mode" t t)
     ("pylsp.plugins.pylsp_mypy.strict" t t)

     ;;
     ;; // --- pylsp_mypy settings ---
     ;;   // Execute via `dmypy run` rather than `mypy`. This uses the `dmypy` daemon and may dramatically improve the
     ;;   // responsiveness of the `pylsp` server, however this currently does not work in `live_mode`. Enabling this
     ;;   // disables `live_mode`, even for conflicting configs.
     ;;   "pylsp.plugins.pylsp_mypy.dmypy": false,
     ;;   // Provide type checking as you type. This writes to a tempfile every time a check is done. Turning off
     ;;   // `live_mode` means you must save your changes for mypy diagnostics to update correctly.
     ;;   "pylsp.plugins.pylsp_mypy.live_mode": true,
     ;;   // Refers to the `strict` option of `mypy`. This option often is too strict to be useful.
     ;;   "pylsp.plugins.pylsp_mypy.strict": false,
     ))

  ;; Disable the deprecated Microsoft Python language server
  (add-to-list 'lsp-disabled-clients 'mspyls)

  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\venv\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.tox\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.mypy_cache\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.pytest_cache\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.expo\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.log\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.clj-kondo\\'"))

;; Workaround for https://github.com/doomemacs/doomemacs/issues/8541
(let ((lfile (concat doom-local-dir "straight/repos/transient/lisp/transient.el")))
  (if (file-exists-p lfile)
      (load lfile)))

(with-eval-after-load 'magit
  (map! :map magit-mode-map
        :nv "z" 'magit-stash))

(with-eval-after-load 'diff-hl
  ;; Shows uncommitted changes in the fringe
  (global-diff-hl-mode 1))

(with-eval-after-load 'lsp-treemacs-themes
  (setopt lsp-treemacs-theme "Idea"))

;; Keep flymake out of untrusted, file-less buffers; see `ba/flymake-allowed-p'.
(advice-add 'flymake-mode :before-while #'ba/flymake-allowed-p)

(with-eval-after-load 'web-mode
  (add-to-list 'auto-mode-alist '("\\.ftl.?\\'" . web-mode))
  ;; (add-to-list '+format-on-save-enabled-modes 'html-mode t)
  (add-to-list 'web-mode-engines-alist '("freemarker" . "\\.ftl.?\\'")))

;; Add cider-edit-jack-in-command to safe local variables list so we don't get a message
;; when this variable is in a project's dir locals.
(put 'cider-edit-jack-in-command
     'safe-local-variable
     #'always)

;; clojure-mode
(with-eval-after-load 'clojure-mode
  ;; Wrap comments past the 90th column
  (setopt fill-column 90)
  ;; (setopt cider-auto-mode t)

  ;; Node: This was from Beacon but I'm leaving it here just in case
  ;; (put-clojure-indent 'defresolver :defn)

  ;; TODO: https://metaredux.com/posts/2026/07/25/modernizing-cider-completion.html
  ;; cider-use-completing-read-for-symbol

  ;; TODO: font lock for defresolver
  (font-lock-add-keywords 'clojure-mode
                          `((,(concat "(\\(?:\.*/\\)?"
                                      (regexp-opt '("defresolver") t)
                                      "\\>")
                             1 font-lock-builtin-face)))

  ;; Don't use rainbow delimeters since we set the parens to a lighter color in the theme
  ;; (remove-hook 'clojure-mode-hook #'rainbow-delimiters-mode)
  (map! :map clojure-mode-map
        :nv ">" 'sp-forward-slurp-sexp
        :nv "<" 'sp-forward-barf-sexp
        :nv ", n s" 'clojure-sort-ns))

(add-hook 'clojure-mode-hook (lambda ()
                               (setq-local devdocs-current-docs '("clojure~1.11"))))

(with-eval-after-load 'cider
  ;; See https://github.com/practicalli/doom-emacs-config/blob/main/%2Bclojure.el
  ;; although some settings already incorporated into doom
  (setopt cider-show-error-buffer t)               ;'only-in-repl
  (setopt cider-use-xref nil) ;; "Use lsp"
  (setopt cider-print-fn 'puget) ;; "Pretty printing with sorted keys / set values"
  (setopt cider-result-overlay-position 'at-point) ;; "Results shown right after expression"
  (setopt cider-repl-buffer-size-limit 100) ;; "Limit lines shown in REPL buffer"
  (setopt cider-repl-history-size 42)
  (setopt cider-enable-nrepl-jvmti-agent t) ;; "Start JVM with -Djdk.attach.allowAttachSelf"
  (setopt cider-download-java-sources t))

;; Make sure that .edn files are associated with Cider mode so you can jack in
(add-hook 'edn-mode-local-vars-hook #'cider-mode)

;;
;; Custom packages, see ./packages.el
;;

(use-package banzai
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :config
  (add-hook 'after-save-hook 'auto-eval-sql-clj-on-hug-sql-edit)
  (map! :leader
        :n "r b r" 'banzai-system-reset
        :n "r b s" 'banzai-system-stop
        :n "r b g" 'banzai-system-go
        :n "r b j" 'banzai-jack-in
        :n "r b k" 'banzai-kill-repl
        ;; :n "r p R" 'pendant-stop-and-go
        ))

;; Render HTML pushed up from a terminal agent (Claude Code etc.) running in
;; a vterm/eat/term/ghostel buffer into an eww popup. The package is Doom-free;
;; placement is configured here via Doom's popup system.
(use-package claude-eww
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :commands (claude-eww-show-file claude-eww-show-string))

;; Top-level so it re-registers on `doom/reload' (a `set-popup-rule!' buried in
;; a deferred use-package :init does not reliably fire on reload).
(set-popup-rule! "^\\*claude-eww\\*$"
  :side 'right :size 0.45 :select nil :quit t :ttl nil)

;; Rank directories by frecency, sharing zoxide's database with the shell: `cd'
;; in a terminal and the directory is available here, open a file here and the
;; shell's `z' learns it. Surfaced as a `consult-dir' source, so it is reachable
;; from the "C-x C-d" already bound in `vertico-map' -- inside a `find-file'
;; prompt that rewrites the prompt to the chosen directory.
;;
;; `zoxide query -l' emits in descending frecency order already, so :items needs
;; no sorting. `zoxide-add' is asynchronous, so tracking costs nothing on the
;; file-open path.
(use-package zoxide
  :hook ((find-file . ba/zoxide-add-local)
         (dired-mode . ba/zoxide-add-local))
  :config
  ;; Prepended, not appended: Doom adds three TRAMP/container sources of its
  ;; own, so appending would bury the frecency ranking at the bottom of the list.
  (with-eval-after-load 'consult-dir
    (add-to-list 'consult-dir-sources 'ba/consult-dir--source-zoxide)))

;; Loosen matching inside the directory picker so "bz" finds "banzai". Doom
;; already offers flex on demand via the `~' affix; this makes it the default
;; here only. Flex matches across the whole path and so widens the candidate set
;; considerably ("bz" also hits every zodiac/ path), but the Zoxide source is
;; frecency-ordered, which sorts the intended directory back to the top -- the
;; same loose-match-plus-ranking trade zoxide itself makes. Deliberately not
;; global: find-file, M-x and corfu keep the stricter styles, where nothing
;; re-ranks the extra matches away.
(with-eval-after-load 'consult-dir
  (advice-add 'consult-dir :around #'ba/consult-dir-flex-a))

(use-package acp)

(use-package agent-shell
  :config
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))

  ;; Start Claude without asking.  Override per project with a .dir-locals.el
  ;; setting of this variable, or per shell with `C-u SPC p A'.
  (setopt agent-shell-preferred-agent-config 'claude-code)

  ;; Show the last `ba/agent-shell-replay-turns' turns when resuming a session.
  ;; A full replay of a long session blocks Emacs while it renders.  The replay
  ;; is read from the local transcript, so it costs no API usage.
  (setopt agent-shell-session-restore-verbosity 'last)

  ;; A new shell starts with an empty prompt unless there's a region, dired
  ;; files, or an error at point.  The default `line' source fills the prompt
  ;; with whatever line point was on.
  (setopt agent-shell-context-sources '(files region error))

  ;; Draw markdown tables without alternating row backgrounds.
  (setq agent-shell-markdown-table-zebra-stripe nil)

  ;; No header banner.  With no header, agent-shell shows model, thought
  ;; level, mode, and context usage in `mode-line-misc-info' instead.
  (setopt agent-shell-header-style nil)

  ;; An error's Details button opens *acp error*: show it as a bottom popup
  ;; that q or ESC closes.  The buffer gets `special-mode', which binds q,
  ;; before it is displayed; switching modes afterwards would drop the
  ;; popup's buffer-local state.
  (set-popup-rule! "^\\*acp error\\*$" :size 0.3 :select t :quit t :ttl 0)
  (defun ba/agent-shell-error-buffer-special-mode-a (&rest _)
    "Create the *acp error* buffer in `special-mode'."
    (with-current-buffer (get-buffer-create "*acp error*")
      (unless (derived-mode-p 'special-mode)
        (special-mode))))
  (advice-add 'agent-shell--view-as-error :before
              #'ba/agent-shell-error-buffer-special-mode-a))


(map! :after agent-shell
      :map agent-shell-mode-map
      :i "C-k" #'kill-line
      :i "C-d" #'delete-char
      ;; evil-collection's comint setup puts input history on the arrows;
      ;; keep them moving between lines.  History stays on M-p/M-n.
      :i "<up>" #'previous-line
      :i "<down>" #'next-line)

;; evil-collection binds 15 agent-shell commands under `g', which crowds the
;; which-key popup.  Skip them for agent-shell only and use the local leader.
(defun ba/agent-shell-no-g-bindings-a (fn &rest args)
  "Set up evil-collection's agent-shell bindings without the `g' keys."
  (let ((evil-collection-want-g-bindings nil))
    (apply fn args)))
(advice-add 'evil-collection-agent-shell-setup :around #'ba/agent-shell-no-g-bindings-a)

(map! :after agent-shell
      :map agent-shell-mode-map
      :localleader
      :desc "Cycle mode"      "s" #'agent-shell-cycle-session-mode
      :desc "Set mode"        "m" #'agent-shell-set-session-mode
      :desc "Set model"       "v" #'agent-shell-set-session-model
      :desc "Interrupt"       "x" #'agent-shell-interrupt
      :desc "Other buffer"    "o" #'agent-shell-other-buffer
      :desc "Paste (DWIM)"    "p" #'agent-shell-yank-dwim
      :desc "Reload"          "r" #'agent-shell-reload
      :desc "Restart"         "R" #'agent-shell-restart
      :desc "Fork"            "F" #'agent-shell-fork
      :desc "Compose prompt"  "e" #'agent-shell-prompt-compose
      :desc "Show queue"      "q" #'ba/agent-shell-show-queue
      :desc "Transcript"      "t" #'agent-shell-open-transcript
      (:prefix ("c" . "copy")
       :desc "DWIM"           "c" #'ba/agent-shell-copy-dwim
       :desc "Last output"    "l" #'agent-shell-copy-last-output
       :desc "As markdown"    "m" #'agent-shell-copy-as-markdown
       :desc "Source block"   "s" #'agent-shell-copy-source-block-at-point
       :desc "Link URL"       "u" #'agent-shell-copy-link-url-at-point
       :desc "Blockquote"     "q" #'agent-shell-markdown-copy-blockquote-at-point
       :desc "Session ID"     "i" #'agent-shell-copy-session-id))

;; Lets a project's .dir-locals.el choose its agent for `SPC p A' without an
;; unsafe-variable prompt.  Set here and not in ba-agent-shell, because buffers
;; can read dir-locals before that library loads.
(put 'agent-shell-preferred-agent-config 'safe-local-variable #'symbolp)

(use-package ba-agent-shell
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :commands (ba/agent-shell-in-project ba/agent-shell-show-queue
             ba/agent-shell-copy-dwim
             ba/agent-shell-command-prefix ba/agent-shell-resolve-path
             ba/agent-shell-banzai-claude-config
             ba/agent-shell-hide-container-indicator-a
             ba/agent-shell-drop-compact-summary
             ba/agent-shell-merge-last-turns-a
             ba/agent-shell-defer-heartbeat-quit-a)
  :hook ((agent-shell-mode . ba/agent-shell-keep-input-visible-h)
         (agent-shell-mode . ba/agent-shell-linkify-h))
  :init
  ;; Offer the sandboxed `banzai-claude' agent, which ~/devel/banzai's
  ;; .dir-locals.el selects.  After agent-shell loads, so adding to the configs
  ;; doesn't replace its default list.
  (with-eval-after-load 'agent-shell
    (add-to-list 'agent-shell-agent-configs #'ba/agent-shell-banzai-claude-config t)
    (setopt agent-shell-command-prefix #'ba/agent-shell-command-prefix
            agent-shell-path-resolver-function #'ba/agent-shell-resolve-path)
    (advice-add 'agent-shell--mode-line-format :around
                #'ba/agent-shell-hide-container-indicator-a)
    (add-hook 'agent-shell-incoming-notification-functions
              #'ba/agent-shell-drop-compact-summary)
    (advice-add 'agent-shell--pop-pending-restore :filter-return
                #'ba/agent-shell-merge-last-turns-a)
    (advice-add 'agent-shell--make-heartbeat-handler :filter-return
                #'ba/agent-shell-defer-heartbeat-quit-a))
  :config
  ;; Doom turns off evil-collection's normal-state RET submit, so RET there
  ;; only moves the cursor.  Submit from the input area; elsewhere RET is
  ;; unchanged.
  (map! :map agent-shell-mode-map
        :n "RET" ba/agent-shell-submit-in-input))

;; Skip agent-shell's whole-buffer scans for fragments that don't exist, and
;; collect garbage less often during a replay.  Resuming a long session
;; otherwise blocks Emacs for minutes.
(use-package ba-agent-shell-perf
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :after agent-shell
  :config
  (advice-add 'agent-shell-ui--insert-fragment :before #'ba/agent-shell-ui--note-id-a)
  (advice-add 'agent-shell-ui-update-text :before #'ba/agent-shell-ui--note-text-id-a)
  (advice-add 'agent-shell-viewport--initialize :after #'ba/agent-shell-ui--forget-ids-a)
  (advice-add 'agent-shell-ui-update-fragment :around #'ba/agent-shell-ui-update-fragment-a)
  (advice-add 'agent-shell-ui-delete-fragment :around #'ba/agent-shell-ui-delete-fragment-a)
  (advice-add 'agent-shell-ui--group-header-range :override
              #'ba/agent-shell-ui-group-header-range-a)
  (advice-add 'agent-shell--render-pending-restore :around #'ba/agent-shell-replay-gc-a))

;; Show Claude Code's predicted next prompt, dimmed, at an empty prompt; TAB
;; inserts it.  Each prediction costs a request per turn: set
;; `ba/agent-shell-prompt-suggestions' to nil to stop asking for them.
(use-package ba-agent-shell-suggest
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :after agent-shell
  :config
  (advice-add 'acp-make-initialize-request :filter-return
              #'ba/agent-shell-suggest-add-capability)
  (advice-add 'agent-shell-anthropic-make-claude-code-config :filter-return
              #'ba/agent-shell-suggest-wrap-config)
  ;; evil-collection binds TAB and <tab> in normal state, which outranks the
  ;; mode map, so bind them there too; elsewhere TAB still navigates.
  (map! :map agent-shell-mode-map
        "TAB" #'ba/agent-shell-accept-suggestion-or-next-item
        :n "TAB" #'ba/agent-shell-accept-suggestion-or-next-item
        :n "<tab>" #'ba/agent-shell-accept-suggestion-or-next-item))

(map! :leader
      :desc "Agent shell in project" "p A" #'ba/agent-shell-in-project)

(use-package claude-code-ide
  :config
  (setq claude-code-ide-terminal-backend 'ghostel)
  ;; Optionally enable Emacs MCP tools
  ;; TODO: Maybe this needs a hook to run in prog mode;
  (claude-code-ide-emacs-tools-setup)
  (map! :leader
        :g "i c" 'claude-code-ide-menu))

(use-package dir-config
  :custom
  (dir-config-file-names '(".dir-config.el"))
  (dir-config-allowed-directories '("~/devel"))
  :config
  (dir-config-mode))

(use-package evil-matchit
  :defer t
  :config
  (global-evil-matchit-mode 1))

(use-package sqlformat
  :defer t
  :commands (sqlformat sqlformat-buffer sqlformat-region)
  ;; TODO: Probably better to set sqlformat-on-save-mode per project
  ;; :hook (sql-mode . sqlformat-on-save-mode)
  :init
  (setq sqlformat-command 'pgformatter
        sqlformat-args '("-s2" "-g" "-u1")))

(use-package parenthesis-face
  :defer t
  :after (:any clojure-mode clojure-ts-mode lisp-mode)
  :hook (clojure-mode . parenthesis-face-mode)
  :config
  (custom-set-faces '(parenthesis-face ((t :foreground "gray60")))))


(use-package evil-cleverparens
  :hook ((clojure-mode . evil-cleverparens-mode)
         (lisp-mode . evil-cleverparens-mode)
         (evil-cleverparens-mode . smartparens-strict-mode)
         ;; smartparents strict mode gets confused when deleting blocks of text in
         ;; visual mode, especially with blank lines and even in comment blocks
         (evil-visual-state-entry . (lambda ()
                                      (when (bound-and-true-p evil-cleverparens-mode)
                                        (smartparens-strict-mode -1))))
         (evil-visual-state-exit . (lambda ()
                                     (when (bound-and-true-p evil-cleverparens-mode)
                                       (smartparens-strict-mode 1)))))
  :config
  (require 'evil-cleverparens-text-objects))

(use-package nvm
  :defer t
  :hook (projectile-after-switch-project . (lambda ()
                                             (let ((filename (expand-file-name ".nvmrc" (projectile-project-root))))
                                               (when (file-exists-p filename)
                                                 (nvm-use-for filename))))))

;; Keep ghostel's local `scroll-conservatively' from being clobbered by
;; ultra-scroll; see `ba/ultra-scroll-guard-restore-a'.
(with-eval-after-load 'ultra-scroll
  (advice-add 'ultra-scroll--end-scroll :around #'ba/ultra-scroll-guard-restore-a))

(use-package evil-ghostel
  :ensure t
  :after (ghostel evil)
  :hook ((ghostel-mode . evil-ghostel-mode)
         (ghostel-mode . (lambda () (setq-local evil-escape-inhibit t)))))

(use-package ghostel
  :defer t
  ;; :hook (ghostel-mode . ba/ghostel-fix-spinner-glyphs)
  :config
  ;; (setq ghostel-full-redraw nil)

  ;; Ghostel 1f6a381 (2026-08-12) flipped `ghostel-buffer-name-function' to nil
  ;; so OSC 2 titles no longer rename buffers, keeping names stable for
  ;; switch-to-buffer history and desktop restore, and moved the title into
  ;; `mode-line-buffer-identification' instead.  Go back to the old behaviour:
  ;; the buffer name carries the Claude session title, which is what
  ;; `ba/switch-to-claude-session' and plain `C-x b' pick between.  A nil
  ;; identification format leaves the mode line alone, as it was pre-1f6a381,
  ;; so the title is not shown twice.
  (setopt ghostel-buffer-name-function #'ghostel-buffer-name-by-title
          ghostel-buffer-identification-format nil))

(use-package ba-ghostel
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :commands ba/switch-to-ghostel
  :init
  ;; Load with evil-ghostel, the first time a ghostel buffer opens.  Not
  ;; `:after', which would also hold back the autoload that `SPC o 1' needs.
  (with-eval-after-load 'evil-ghostel
    (require 'ba-ghostel))
  :config
  (add-hook 'ghostel-inhibit-anchor-functions
            #'ba/evil-ghostel--claude-anchor-inhibit)
  (add-hook 'ghostel-command-finish-functions
            #'ba/ghostel-restore-name-on-finish)

  ;; The remaps live in `evil-ghostel-mode-map' because evil-ghostel already
  ;; remaps `evil-goto-line' and `evil-next-line' there, which would shadow a
  ;; `ghostel-mode-map' binding.
  (evil-define-key* 'normal evil-ghostel-mode-map
    [remap evil-scroll-up]        #'ba/evil-ghostel-scroll-up
    [remap evil-scroll-down]      #'ba/evil-ghostel-scroll-down
    [remap evil-scroll-page-up]   #'ba/evil-ghostel-scroll-page-up
    [remap evil-scroll-page-down] #'ba/evil-ghostel-scroll-page-down
    [remap evil-goto-first-line]  #'ba/evil-ghostel-goto-first-line
    [remap evil-goto-line]        #'ba/evil-ghostel-goto-line
    [remap evil-previous-line]    #'ba/evil-ghostel-previous-line
    [remap evil-next-line]        #'ba/evil-ghostel-next-line)

  (map! :map ghostel-mode-map
        :i "S-<return>" #'ba/ghostel-send-shift-return
        "C-<escape>" #'ba/ghostel-send-escape))

;;; -------------------------------------------------------------------
;;; Lit web components: HTML/CSS highlighting inside tagged templates
;;; -------------------------------------------------------------------

(use-package ba-lit
  :load-path (lambda () (expand-file-name "lisp" doom-user-dir))
  :commands ba/lit-register-ts-plugin
  :hook (js-ts-mode . ba/lit-enable-embedded)
  :init
  (with-eval-after-load 'lsp-javascript
    (ba/lit-register-ts-plugin)))

;;; Markdown preview: render YAML frontmatter as a table via pandoc.
;;; Doom's default `+markdown-compile-marked' mangles frontmatter into one
;;; giant heading; pandoc + fm-table.lua turns it into a metadata table.
(with-eval-after-load 'markdown-mode
  (defun +my/markdown-compile-pandoc-frontmatter (beg end output-buffer)
    "Compile markdown via pandoc, rendering YAML frontmatter as a table."
    (when (executable-find "pandoc")
      (call-process-region
       beg end "pandoc" nil output-buffer nil
       "-f" (if (eq major-mode 'gfm-mode) "gfm" "markdown")
       "-t" "html"
       "--mathjax"
       "--lua-filter" (expand-file-name "fm-table.lua" doom-user-dir))))
  (add-to-list '+markdown-compile-functions
               #'+my/markdown-compile-pandoc-frontmatter))
