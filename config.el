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

;; (set-frame-font  "Maple Mono:size=17")
;; (set-frame-font  "Monaspace Neon Var:size=18")
;; (set-frame-font  "Monaspace Neon:size=16")
;; (set-frame-font  "Monaspace Neon:size=17")
;; (set-frame-font  "Monaspace Neon:size=18")
;; (set-frame-font  "Monaspace Argon:size=18")
;; (set-frame-font  "Monaspace Argon Var:size=18")
(set-frame-font  "CommitMono:size=18")
;; (set-frame-font  "IoskeleyMono:size=17")

(setq doom-font (font-spec :family "CommitMono"
                           :size 18))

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

      ;; TODO: unfortunately SPC-h is used for help....we move windows a lot
      ;; more than we use help so maybe we can change the normal SPC-h prefix to
      ;; something else
      ;;
      ;; :n "h" 'evil-window-left
      ;; :n "j" 'evil-window-down
      ;; :n "k" 'evil-window-up
      ;; :n "l" 'evil-window-right

      ;; SPC-; overrides the Doom default of switching workspaces but I don't
      ;; use workspaces very much
      ;; :nv [tab] 'evil-switch-to-windows-last-buffer

      ;; "SPC o f" causes me to open a lot of new frames on accident
      :nv "o f" nil

      :nv "b x" 'doom/switch-to-scratch-buffer
      :nv "b s" 'doom/switch-to-scratch-buffer

      :nv "r s" 'replace-string
      :nv "r r" 'replace-string
      :nv "r q" 'query-replace

      :nv "f o" 'ba/xdg-open)

;; C-g in insert state. corfu-map and yas-keymap outrank the insert-state map,
;; so the command has to be bound in those maps too or they swallow the key.
(defun ba/insert-escape ()
  "Leave insert state, closing an open popup or snippet on the way out.
If the corfu list has been navigated into, only close the popup."
  (interactive)
  (cond
   ((and (bound-and-true-p completion-in-region-mode)
         (boundp 'corfu--index)
         (>= corfu--index 0))
    (corfu-quit))
   (t
    (when (bound-and-true-p completion-in-region-mode)
      (corfu-quit))
    (when (and (fboundp 'yas-active-snippets) (yas-active-snippets))
      (yas-abort-snippet))
    (evil-escape))))

(with-eval-after-load 'corfu
  (define-key corfu-map (kbd "C-g") #'ba/insert-escape))
(with-eval-after-load 'yasnippet
  (define-key yas-keymap (kbd "C-g") #'ba/insert-escape))
(with-eval-after-load 'evil
  (evil-define-key* '(insert replace) 'global (kbd "C-g") #'ba/insert-escape))

;; (with-eval-after-load 'modus-themes
;;   :config
;;   ;; Use modus-themes-list-colors to see the modus face names
;;   (setopt modus-themes-common-palette-overrides `((bg-main "gray98")
;;                                                  (fg-main "gray10")
;;                                                  (bg-region "gray90")
;;                                                  (string green-warmer)
;;                                                  ;; (bg-mode-line-active bg-dim)
;;                                                  (bg-mode-line-active "gray90")
;;                                                  ;; (border-mode-line-active bg-active)
;;                                                  (border-mode-line-active "gray90")
;;                                                  (border-mode-line-inactive bg-mode-line-inactive)
;;                                                  (bg-paren-match bg-magenta-intense)
;;                                                  ;; lighten the magit diff bg colors
;;                                                  (bg-added bg-green-nuanced)
;;                                                  (bg-added-faint bg-green-nuanced)
;;                                                  (bg-added-refine bg-green-nuanced)
;;                                                  (bg-removed bg-red-nuanced)
;;                                                  (bg-removed-faint bg-red-nuanced)
;;                                                  (bg-removed-refine bg-red-nuanced)
;;                                                  ,@modus-themes-preset-overrides-warmer)))

;; (load-theme 'modus-operandi :no-confirm)
;; (load-theme 'modus-vivendi :no-confirm)
(load-theme 'doom-spacegrey :no-confirm)
;; (load-theme 'doom-one :no-confirm)
;; (load-theme 'doom-oceanic-next :no-confirm)
;; (load-theme 'doom-earl-grey :no-confirm)
;; (load-theme 'meltbus :no-confirm)
;; (load-theme 'doom-nord :no-confirm)
;; (load-theme 'leuven :no-confirm)
;; (load-theme 'modus-operandi-tinted :no-confirm)

;; (set-face-attribute 'mode-line nil  :foreground "SkyBlue2"      :background "black")
;; (turn-off-solaire-mode)
(setopt solaire-global-mode t)
;; (setq doom-one-padded-modeline nil)

;;  (set-face-attribute 'doom-modeline-evil-emacs-state nil  :foreground "SkyBlue2"      :background "black")
;; (set-face-attribute 'doom-modeline-evil-normal-state nil :foreground "#EEB422"       :background "black")
;; (set-face-attribute 'doom-modeline-evil-visual-state nil :foreground "dark salmon"   :background "black")
;; (set-face-attribute 'doom-modeline-evil-insert-state nil :foreground "chartreuse3"   :background "white")

;; (use-package modus-themes
;;   :config
;;   (setopt modus-themes-custom-auto-reload t
;;          modus-operandi-palette-overrides '((bg-main "gray98")
;;                                             (fg-main "gray10")
;;                                             (bg-hl-line "azure2")
;;                                             (bg-region "gray90")
;;                                             (fg-region :inherit)
;;                                             (comment "gray50")


;;                                             ;; (clojure-ts-keyword-face red)
;;                                             ;; (comment red)
;;                                             (fl-keyword maroon))
;;          modus-themes-common-palette-overrides `(;; From the section "Make the mode line borderless"
;;                                                  ;; (border-mode-line-active unspecified)
;;                                                  ;; (border-mode-line-inactive unspecified)
;;                                                  (border-mode-line-active bg-mode-line-active)
;;                                                  (border-mode-line-inactive bg-mode-line-inactive)

;;                                                  (bg-added bg-green-nuanced)
;;                                                  (bg-added-faint bg-green-nuanced)
;;                                                  (bg-added-refine bg-green-nuanced)

;;                                                  (bg-removed bg-red-nuanced)
;;                                                  (bg-removed-faint bg-red-nuanced)
;;                                                  (bg-removed-refine bg-red-nuanced)
;;                                                  ;; (fg-diff)

;;                                                  ;;  use header colors of the intense preset
;;                                                  ;; (bg-heading-0 unspecified)
;;                                                  ;; (bg-heading-1 bg-magenta-nuanced)
;;                                                  ;; (bg-heading-2 bg-red-nuanced)
;;                                                  ;; (bg-heading-3 bg-blue-nuanced)
;;                                                  ;; (bg-heading-4 bg-cyan-nuanced)
;;                                                  ;; (bg-heading-5 bg-green-nuanced)
;;                                                  ;; (bg-heading-6 bg-yellow-nuanced)
;;                                                  ;; (bg-heading-7 bg-red-nuanced)
;;                                                  ;; (bg-heading-8 bg-magenta-nuanced)

;;                                                  ;; (overline-heading-0 unspecified)
;;                                                  ;; (overline-heading-1 magenta-cooler)
;;                                                  ;; (overline-heading-2 magenta-warmer)
;;                                                  ;; (overline-heading-3 blue)
;;                                                  ;; (overline-heading-4 cyan)
;;                                                  ;; (overline-heading-5 green)
;;                                                  ;; (overline-heading-6 yellow-cooler)
;;                                                  ;; (overline-heading-7 red-cooler)
;;                                                  ;; (overline-heading-8 magenta)

;;                                                  (bg-paren-match bg-magenta-intense)

;;                                                  ;; Remove the border
;;                                                  ;; (border-mode-line-active unspecified)
;;                                                  ;; (border-mode-line-inactive unspecified)

;;                                                  ;; And expand the preset here.  Note that the ,@ works because
;;                                                  ;; we use the backtick for this list, instead of a straight
;;                                                  ;; quote.
;;                                                  ;; ,@modus-themes-preset-overrides-cooler
;;                                                  ;; ,@modus-themes-preset-overrides-faint
;;                                                  ,@modus-themes-preset-overrides-warmer
;;                                                  ;; ,@modus-themes-preset-overrides-intense
;;                                                  ))

;; :custom-face
;; ;; '(mode-line ((t :background "gray90"
;; ;;                 :box (:line-width 4
;; ;;                       :color "gray90"))))
;; ;; '(mode-line-inactive ((t :background "gray80"
;; ;;                          :box (:line-width 4
;; ;;                                :color "gray80"))))
;; (magit-section-heading ((t :foreground "medium blue")))
;; (magit-diff-file-heading ((t :foreground "gray10")))
;; (cider-test-success-face ((t :foreground "gray90" :background "green")))
;; (diff-hl-insert ((t :foreground "#6cc06c")))

;; (custom-set-faces
;;  '(mode-line-active ((t :background "gray88"
;;                         :box (:line-width 4
;;                               :color "gray88"))))
;;  '(mode-line-inactive ((t :background "gray80"
;;                           :box (:line-width 4
;;                                 :color "gray80"))))
;;  '(magit-section-heading ((t :foreground "medium blue")))
;;  '(magit-diff-file-heading ((t :foreground "gray10")))
;;  '(cider-test-success-face ((t :foreground "gray90" :background "green")))
;;  ;; removes black box around diff insert indicator in fringe but may also make
;;  ;; any characters in the fringe show up
;;  '(diff-hl-insert ((t :foreground "#6cc06c")))
;;  ;; Match clojure-mode
;;  '(clojure-ts-keyword-face ((t :foreground "#721045" :weight medium)))
;;  '(eglot-highlight-symbol-face ((t :background "lavender")))
;;  ;; '(window-divider ((t :background "gray90" :color "gray90")))
;;  ;; '(window-divider-first-pixel ((t :background "red" :color "red")))
;;  ;; '(window-divider-last-pixel ((t :background "red" :color "red")))
;;  ;; '(vertical-border ((t :background "red" :color "red")))
;;  )

;; (load-theme 'modus-operandi :no-confirm))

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

(with-eval-after-load 'org
  (setopt org-startup-folded 'fold))

(add-hook 'js2-mode #'rainbow-mode)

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

(with-eval-after-load 'envrc
  (setopt envrc-global-mode t))

(with-eval-after-load 'yasnippet
  ;; TODO: Should we set the doom-snippets-dir instead?
  (setopt +snippets-dir (expand-file-name "~/emacs/snippets")))

;; (use-package evil-collection
;;   :config
;;   (evil-collection-init 'package-list))

(with-eval-after-load 'sql
  (add-hook! 'sql-mode (lambda () (setopt devdocs-current-docs '("postgresql~16"))))
  (set-popup-rule! "^\*SQL" :ignore t)
  (setopt sql-debug-send t
          sql-send-terminator t))

;; (with-eval-after-load 'eglot
;;   :defer t
;;   :config
;;   ;; eglot need extra time for the clojure-lsp to start
;;   (setopt eglot-connect-timeout 45)
;;   (add-hook
;;    'eglot-managed-mode-hook
;;    (lambda ()
;;      ;; we want eglot to setup callbacks from eldoc, but we don't want eldoc
;;      ;; running after every command. As a workaround, we disable it after we just
;;      ;; enabled it. Now calling `M-x eldoc` will put the help we want in the eldoc
;;      ;; buffer. Alternatively we could tell eglot to stay out of eldoc, and add
;;      ;; the hooks manually, but that seems fragile to updates in eglot.
;;      (eldoc-mode -1)))

;;   ;; (add-to-list 'eglot-server-programs
;;   ;;              '((clojure-mode clojurescript-mode clojurec-mode clojure-ts-mode)
;;   ;;                . ("/usr/bin/clojure-lsp")))

;;   ;;   ;; TODO: figure out why python-mode + eglot uses so much CPU. Maybe it's b/c
;;   ;;   ;; flyckeck has an eglot checker so we're doing it twice.
;;   ;;   (add-to-list 'eglot-server-programs
;;   ;;                `(typescript-tsx-mode . ("typescript-language-server" "--stdio")))
;;   ;;   ;; (add-to-list 'eglot-server-programs
;;   ;;   ;;              `(python-mode . ("pyright" "-v" "venv" "-w")))
;;   ;;   (add-to-list 'eglot-server-programs
;;   ;;                '(graphql-mode . ("graphql-lsp" "server" "--method stream")))

;;   ;;   (map! :leader
;;   ;;         :map eglot-mode-map
;;   ;;         :nv "h e" 'eldoc))
;;   )

(with-eval-after-load 'lsp-mode
  ;; :custom
  ;; (lsp-ui-sideline-mode nil)
  ;; (lsp-ui-sideline-enable nil)
  ;; (lsp-modeline-code-actions-enable nil)
  ;; (lsp-modeline-diagnostics-enable nil)
  ;; (lsp-modeline-workspace-status-enable nil)
  ;; lsp-ui-mode nil
  ;; lsp-auto-configure nil
  ;; lsp-enable
  ;; lsp-headerline-breadcrumb-enable nil
  ;; lsp-lens-enable nil
  ;; lsp-signature-auto-activate t
  ;; lsp-signature-render-documentation t


  ;; TODO: Temporary disable lsp eldoc for performance reasons, mac only?
  (setopt lsp-eldoc-enable-hover nil)
  ;; lsp-eldoc-enable-hover t
  ;; lsp-eldoc-render-all t

  ;; Disabling lsp-auto-configure is the only way I could get lsp-mode to not
  ;; turn on lsp-ui by default.
  ;; lsp-auto-configure nil

  ;; Fix potential lockups
  ;; https://github.com/hlissner/doom-emacs/issues/4093
  ;; Update 11/17/2022: Disabled  b/c of "too many open files" error
  (setopt lsp-enable-file-watchers nil)

  ;; +format-with-lsp causes problems with undo in web-mode,
  ;; could also do (setq-hook! 'web-mode-hook +format-with-lsp nil)
  ;; +format-with-lsp nil

  ;; lsp-before-save-edits nil

  ;; It seems like the lsp client was still trying to use flake8 even
  ;; though its disabled in the custom settings
  (setopt lsp-pylsp-plugins-flake8-enabled nil)
  (setopt lsp-pylsp-plugins-mccabe-enabled nil)
  (setopt lsp-pylsp-plugins-pycodestyle-enabled nil)
  (setopt lsp-pylsp-plugins-pyflakes-enabled nil)

  ;; Disable lsp-ui mode
  (add-hook! 'prog-mode (lambda () (lsp-ui-mode nil)))

  ;; lsp-log-io t
  ;; :config
  (add-to-list 'lsp-disabled-clients 'semgrep-ls) ;; semgrep-ls kept crashing
  (add-to-list 'lsp-language-id-configuration '(web-mode . "html"))

  ;; (setopt lsp-pylsp-server-command '("pylsp" "--verbose"))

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
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.clj-kondo\\'")

  ;;   ;; (add-hook 'web-mode-hook (lambda ()
  ;;   ;;                            (rainbow-mode)
  ;;   ;;                            (setopt +format-with-lsp nil)))

  ;; Don't include snippets in completions by default.
  ;; (setopt +lsp-company-backends 'company-capf)
  ;; (add-to-list '+company-backend-alist '(prog-mode :derived (:separate company-capf)))
  )

;; Workaround for https://github.com/doomemacs/doomemacs/issues/8541
(let ((lfile (concat doom-local-dir "straight/repos/transient/lisp/transient.el")))
  (if (file-exists-p lfile)
      (load lfile)))

(with-eval-after-load 'magit
  ;;   (add-hook! 'magit-pre-refresh . diff-hl-magit-pre-refresh)
  ;;   (add-hook! 'magit-post-refresh . diff-hl-magit-post-refresh)
  (map! :map magit-mode-map
        :nv "z" 'magit-stash)
  ;; TODO: Was this changed to magit-section-disable-line-numbers
  ;; (setopt magit-disable-line-numbers nil)
  ;; (setopt magit-git-debug t)
  ;; remove some hooks from the magit status screen so it loads a bit faster
  ;; (remove-hook 'magit-status-sections-hook 'magit-insert-unpulled-from-upstream)
  )

(with-eval-after-load 'diff-hl
  ;; Shows uncommitted changes in the fringe
  (global-diff-hl-mode 1))

(with-eval-after-load 'treemacs
  (setopt treemacs-load-them "Idea"))

;; (use-package flyover
;;   :defer t
;;   :hook (prog-mode . flyover-mode)
;;   :config
;;   (setq flyover-levels '(error warning info)  ; Show all levels
;;         flyover-use-theme-colors t
;;         flyover-display-mode 'show-only-on-same-line
;;         ;; flyover-show-at-eol nil
;;         ;; flyover-checkers '(flycheck flymake)
;;         ;; flyover-checkers '(flymake)
;;         ;; flyover-virtual-line-type 'straight-arrow
;;         flyover-virtual-line-icon "──► ")
;;   ;; (setq eglot-stay-out-of '(flymake))
;;   )


;; Flymake mode
;; (setq flymake-show-diagnostics-at-end-of-line t
;;       flymake-popon-mode -1)
;; (with-eval-after-load 'flymake-mode
;;   )
;; (add-hook 'flymake-mode (lambda () (flymake-popon-mode -1)))
;; (add-hook 'flymake-popon-mode (lambda () (flymake-popon-mode -1)))

;; Don't start flymake in untrusted buffers that have no file, such as the
;; startup *scratch*. Flymake refuses to run most backends there anyway and
;; warns about it. File buffers are left alone so that always-safe backends
;; (eglot, lsp) keep working in projects outside `trusted-content'.
;; This also blocks `SPC t f' and file-less buffers like Org src edit buffers
;; (`C-c ''). Exempt those here if they ever need flymake.
(defun ba/flymake-allowed-p (&optional arg)
  "Return nil if ARG would enable `flymake-mode' in an untrusted,
file-less buffer."
  (or buffer-file-name
      (trusted-content-p)
      (and (numberp arg) (< arg 1))
      (and (eq arg 'toggle) (bound-and-true-p flymake-mode))))
(advice-add 'flymake-mode :before-while #'ba/flymake-allowed-p)

(with-eval-after-load 'web-mode
  (add-to-list 'auto-mode-alist '("\\.ftl.?\\'" . web-mode))
  ;; (add-to-list '+format-on-save-enabled-modes 'html-mode t)
  (add-to-list 'web-mode-engines-alist '("freemarker" . "\\.ftl.?\\'")))

(add-hook 'web-mode (lambda ()
                      (rainbow-mode)
                      (setopt +format-with-lsp nil)))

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

(add-hook 'clojure-mode (lambda ()
                          (setopt devdocs-current-docs '("clojure~1.11"))))

;; (use-package clojure-ts-mode
;;   :config
;;   ;; There's an existing hook defined somewhere, not sure where, that calls calls cider
;;   ;; mode but tends to toggle it off it its already enabled
;;   (map! :map clojure-ts-mode-map
;;         :nv ">" 'sp-forward-slurp-sexp
;;         :nv "<" 'sp-forward-barf-sexp
;;         :nv ", n s" 'clojure-sort-ns)
;;   )

(with-eval-after-load 'cider
  ;; See https://github.com/practicalli/doom-emacs-config/blob/main/%2Bclojure.el
  ;; although some settings already incorporated into doom
  ;; :after '(clojure-mode clojure-ts-mode)
  ;; :after (clojure-mode pendant)
  ;; :custom
  (setopt cider-show-error-buffer t)               ;'only-in-repl
  (setopt cider-use-xref nil) ;; "Use lsp"
  (setopt cider-print-fn 'puget) ;; "Pretty printing with sorted keys / set values"
  (setopt cider-result-overlay-position 'at-point) ;; "Results shown right after expression"
  (setopt cider-repl-buffer-size-limit 100) ;; "Limit lines shown in REPL buffer"
  (setopt cider-repl-history-size 42)
  (setopt cider-enable-nrepl-jvmti-agent t) ;; "Start JVM with -Djdk.attach.allowAttachSelf"
  (setopt cider-download-java-sources t)
  ;;   (set-keymap-parent clojure-ts-mode-map clojure-mode-map)
  ;;   (set-keymap-parent clojure-ts-clojurescript-mode-map clojurescript-mode-map)
  ;;   (set-keymap-parent clojure-ts-clojurec-mode-map clojurec-mode-map)
  )

;; Make sure that .edn files are associated with Cider mode so you can jack in
(add-hook 'edn-mode-local-vars-hook #'cider-mode)

;;
;; Custom packages, see ./packages.el
;;

(use-package ba
  :load-path doom-user-dir
  :config
  (map!
   :leader
   :nv "o 1" (defun ba/switch-to-ghostel-1 () (interactive) (ba/switch-to-ghostel 1))
   :nv "o 2" (defun ba/switch-to-ghostel-2 () (interactive) (ba/switch-to-ghostel 2))
   :nv "o 3" (defun ba/switch-to-ghostel-3 () (interactive) (ba/switch-to-ghostel 3))
   :nv "o 4" (defun ba/switch-to-ghostel-4 () (interactive) (ba/switch-to-ghostel 4))
   "b c" #'ba/switch-to-coding-agent-session))

(use-package banzai
  :load-path doom-user-dir
  :config
  (add-hook 'after-save-hook 'auto-eval-sql-clj-on-hug-sql-edit)
  (banzai-setup-key-bindings))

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
  (defun ba/zoxide-add-local ()
    "Add `default-directory' to the zoxide database.
Remote directories are skipped: `zoxide-add' expands the path without
consulting TRAMP, which would store a literal \"/ssh:host:/path\" string."
    (unless (file-remote-p default-directory)
      (zoxide-add)))

  (defvar ba/consult-dir--source-zoxide
    `( :name "Zoxide"
       :narrow ?z
       :category file
       :face consult-file
       :history file-name-history
       :enabled ,(lambda () zoxide-executable)
       :items ,#'zoxide-query)
    "Zoxide directory source for `consult-dir'.")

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
  (defun ba/consult-dir-flex-a (fn &rest args)
    "Apply FN to ARGS with `orderless-flex' added to the matching styles."
    (let ((orderless-matching-styles (cons 'orderless-flex orderless-matching-styles)))
      (apply fn args)))
  (advice-add 'consult-dir :around #'ba/consult-dir-flex-a))

(use-package acp)

(use-package agent-shell
  :config
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))

  ;; Evil state-specific RET behavior: insert mode = newline, normal mode = send
  ;; (evil-define-key 'insert agent-shell-mode-map (kbd "RET") #'newline)
  ;; (evil-define-key 'normal agent-shell-mode-map (kbd "RET") #'comint-send-input)

  ;; Configure *agent-shell-diff* buffers to start in Emacs state
  ;; (add-hook 'diff-mode-hook
  ;;           (lambda ()
  ;;             (when (string-match-p "\\*agent-shell-diff\\*" (buffer-name))
  ;;       	(evil-emacs-state))))

  )


(map! :after agent-shell
      :map agent-shell-mode-map
      :i "C-k" #'kill-line
      :i "C-d" #'delete-char)

;; evil-collection binds 15 agent-shell commands under `g', which crowds the
;; which-key popup.  Skip them for agent-shell only and use the local leader.
(defadvice! +agent-shell-no-g-bindings-a (fn &rest args)
  "Set up evil-collection's agent-shell bindings without the `g' keys."
  :around #'evil-collection-agent-shell-setup
  (let ((evil-collection-want-g-bindings nil))
    (apply fn args)))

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
      :desc "Copy session ID" "y" #'agent-shell-copy-session-id
      :desc "Compose prompt"  "c" #'agent-shell-prompt-compose
      :desc "Show queue"      "q" #'ba/agent-shell-show-queue
      :desc "Transcript"      "t" #'agent-shell-open-transcript)

;; A picker for the shell's queued prompts.  RET moves the chosen prompt to the
;; shell's input for editing; C-RET or M-RET steers it into the running turn
;; (or sends it when idle); `C-; d' removes it.  agent-shell has no public queue
;; API, so this reads and writes `:pending-prompts' in its private state, as its
;; own queue commands do.
(defvar ba/agent-shell-queue--shell nil
  "The shell whose queue the picker shows.  Bound while the picker runs.")

(defvar ba/agent-shell-queue--action nil
  "Set to `steer' when the picker is exited with C-RET or M-RET.")

(defun ba/agent-shell-queue--pending (shell)
  "Return SHELL's queued prompts."
  (with-current-buffer shell
    (agent-shell--prompt-queue-migrate)
    (map-elt agent-shell--state :pending-prompts)))

(defun ba/agent-shell-queue--check (shell idx prompt)
  "Signal a `user-error' unless PROMPT is still at IDX in SHELL's queue."
  (unless (equal (nth idx (ba/agent-shell-queue--pending shell)) prompt)
    (user-error "The queue changed; open it again")))

(defun ba/agent-shell-queue--remove (shell idx prompt)
  "Remove PROMPT, the queued prompt at IDX, from SHELL's queue."
  (ba/agent-shell-queue--check shell idx prompt)
  (with-current-buffer shell
    (let ((pending (map-elt agent-shell--state :pending-prompts)))
      (map-put! agent-shell--state :pending-prompts
                (append (seq-take pending idx) (seq-drop pending (1+ idx)))))))

(defun ba/agent-shell-queue--index (candidate)
  "Return the queue index that picker CANDIDATE stands for."
  (1- (string-to-number candidate)))

(defun ba/agent-shell-queue--exit-steer ()
  "Choose the selected queued prompt and steer it."
  (interactive)
  (setq ba/agent-shell-queue--action 'steer)
  (if (bound-and-true-p vertico-mode)
      (vertico-exit)
    (minibuffer-complete-and-exit)))

(defun ba/agent-shell-queue-delete-candidate (candidate)
  "Remove CANDIDATE from the queue that the picker shows."
  (interactive "sQueued prompt: ")
  (let* ((shell ba/agent-shell-queue--shell)
         (idx (ba/agent-shell-queue--index candidate)))
    (ba/agent-shell-queue--remove
     shell idx (nth idx (ba/agent-shell-queue--pending shell)))
    (message "Removed queued prompt %d" (1+ idx))))

(defun ba/agent-shell-show-queue ()
  "Pick one of the current agent shell's queued prompts.
RET removes it from the queue and puts it at the shell's prompt for
editing.  C-RET or M-RET steers it into the running turn instead."
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Not in an agent shell"))
  (let* ((shell (current-buffer))
         (pending (or (ba/agent-shell-queue--pending shell)
                      (user-error "No queued prompts")))
         (candidates
          (seq-map-indexed
           (lambda (prompt idx)
             (let ((lines (split-string (string-trim prompt) "\n")))
               (format "%d: %s%s" (1+ idx) (car lines) (if (cdr lines) " …" ""))))
           pending))
         (ba/agent-shell-queue--shell shell)
         (ba/agent-shell-queue--action nil)
         (choice
          (minibuffer-with-setup-hook
              (:append
               (lambda ()
                 (use-local-map
                  (make-composed-keymap
                   (define-keymap
                     "C-<return>" #'ba/agent-shell-queue--exit-steer
                     "M-RET"      #'ba/agent-shell-queue--exit-steer
                     "M-<return>" #'ba/agent-shell-queue--exit-steer)
                   (current-local-map)))))
            (completing-read
             "Queued prompt: "
             (lambda (string pred action)
               (if (eq action 'metadata)
                   '(metadata (category . agent-shell-queued-prompt)
                              (display-sort-function . identity))
                 (complete-with-action action candidates string pred)))
             nil t)))
         (idx (ba/agent-shell-queue--index choice))
         (prompt (nth idx pending)))
    (if (eq ba/agent-shell-queue--action 'steer)
        (progn
          ;; Remove only after the steer is sent, so a failed steer keeps it.
          (ba/agent-shell-queue--check shell idx prompt)
          (agent-shell-prompt-steer prompt)
          (ba/agent-shell-queue--remove shell idx prompt))
      (ba/agent-shell-queue--remove shell idx prompt)
      (goto-char (point-max))
      (unless (= (point) (marker-position
                          (process-mark (get-buffer-process shell))))
        (insert "\n"))
      (insert prompt)
      (evil-insert-state))))

(after! embark
  (defvar-keymap ba/agent-shell-queue-embark-map
    :doc "Embark actions for a queued agent-shell prompt."
    "d" #'ba/agent-shell-queue-delete-candidate)
  (add-to-list 'embark-keymap-alist
               '(agent-shell-queued-prompt . ba/agent-shell-queue-embark-map)))

;; Declared special so the `let*' in `ba/agent-shell-in-project' binds them
;; dynamically even before project.el or agent-shell is loaded.
(defvar project-current-directory-override)
(defvar agent-shell-preferred-agent-config)
(defvar agent-shell-cwd-function)
(put 'agent-shell-preferred-agent-config 'safe-local-variable #'symbolp)

(defun ba/agent-shell--project-agent (dir)
  "Return `agent-shell-preferred-agent-config' as DIR's .dir-locals.el sets it."
  (with-temp-buffer
    (setq default-directory dir)
    (hack-dir-local-variables-non-file-buffer)
    agent-shell-preferred-agent-config))

(defun ba/agent-shell-in-project (dir &optional pick-agent)
  "Run `agent-shell' as if invoked from project DIR.
Use the agent that DIR's .dir-locals.el sets in
`agent-shell-preferred-agent-config'.  With PICK-AGENT (interactively,
\\[universal-argument]), start a new shell and prompt for the agent,
preselecting the project's agent."
  (interactive
   (let ((current (projectile-project-root)))
     (list (completing-read
            (format-prompt "Agent shell in project"
                           (and current (abbreviate-file-name current)))
            (projectile-known-projects) nil nil nil nil
            (and current (abbreviate-file-name current)))
           current-prefix-arg)))
  (require 'agent-shell)
  (let* ((dir (file-name-as-directory (expand-file-name dir)))
         ;; Not `default-directory': it is buffer-local, so from inside a
         ;; shell it would rebind that shell's cwd and make it look like
         ;; DIR's shell.
         (agent-shell-cwd-function (lambda () dir))
         (project-current-directory-override dir)
         (agent (ba/agent-shell--project-agent dir))
         (agent-shell-preferred-agent-config
          (if pick-agent
              (and agent (symbolp agent) (cons 'preselect agent))
            agent)))
    (agent-shell (and pick-agent '(4)))))

(map! :leader
      :desc "Agent shell in project" "p A" #'ba/agent-shell-in-project)

;; ultra-scroll sets `make-cursor-line-fully-visible' to nil globally, so the
;; line being typed can sit half hidden behind the mode line.  Restore it while
;; point is in the input area; scrollback keeps ultra-scroll's fast path.
(add-hook! 'agent-shell-mode-hook
  (defun ba/agent-shell-keep-input-visible-h ()
    "Keep the line being typed fully visible above the mode line."
    (setq-local make-cursor-line-fully-visible
                (lambda (window)
                  (with-current-buffer (window-buffer window)
                    (when-let* ((proc (get-buffer-process (current-buffer))))
                      (>= (window-point window) (process-mark proc))))))))

;; (use-package pi-coding-agent
;;   :init (defalias 'pi 'pi-coding-agent))

(use-package claude-code-ide
  ;; :defer-incrementally (transient)
  ;; :defer t
  :config
  (setq claude-code-ide-terminal-backend 'ghostel)
  ;; Optionally enable Emacs MCP tools
  ;; TODO: Maybe this needs a hook to run in prog mode;
  (claude-code-ide-emacs-tools-setup)
  (map! :leader
        :g "i c" 'claude-code-ide-menu))

(use-package dir-config
  ;;  :ensure t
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

;; (use-package casual-dired
;;   ;; :ensure t
;;   :defer t
;;   :map  dired-mode-map

;;   :config
;;   (map! :map dired-mode-map
;;         :m "?" 'casual-dired-tmenu)

;;   ;; :bind (:map dired-mode-map ("C-o" . 'casual-dired-tmenu))
;;   )


;; (use-package smart-mode-line
;;   :config
;;   (sml/setup))

;; (use-package mini-modeline
;;   :after (smart-mode-line)
;;   :config
;;   (setq mini-modeline-mode t
;;         mini-modeline-display-gui-line nil
;;         mini-modeline-enhance-visual t
;;         ;; Hide minior modes from the mini modeline
;;         rm-whitelist ""
;;         mini-modeline-face-attr '(:background "gray95"))

;; (setq rm-blacklist ""
;;       ;; (format "^ \\(%s\\)$"
;;       ;;         (mapconcat #'identity
;;       ;;                    '("Fly.*" "Projectile.*" "PgLn" "ws" "Minimode" "WK" "better-jumper" "EGkj" "snipe"
;;       ;;                      "GCMH" "wb" "DirCfg" "yas" "envrc[none]" "SP" "Outl" "ElDoc" "Apheleia")
;;       ;;                    "\\|"))
;;       )
;;)
;;
;;
;;
;;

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
         (evil-visual-state-entry . (lambda () smartparens-strict-mode 1))
         (evil-visual-state-exit . (lambda () smartparens-strict-mode -1)))
  :config
  (require 'evil-cleverparens-text-objects))

;; (use-package indent-bars
;;   ;; :defer t
;;   :custom
;;   (indent-bars-treesit-support t))

;; (use-package inf-janet
;;   :config
;;   (setopt inf-janet-program "/usr/local/bin/janet"))

(use-package nvm
  :defer t
  :hook (projectile-after-switch-project . (lambda ()
                                             (let ((filename (expand-file-name ".nvmrc" (projectile-project-root))))
                                               (when (file-exists-p filename)
                                                 (nvm-use-for filename))))))

;; ultra-scroll temporarily raises `scroll-conservatively' to 101 during a
;; scroll and restores the prior value afterward, but it tracks the saved value
;; in a single GLOBAL variable.  In buffers that set `scroll-conservatively'
;; buffer-locally to >=100 (ghostel terminals do, to keep their decoupled point
;; from triggering a recenter), its save step is skipped (value already >=100)
;; but the restore step still runs, writing a stale value left over from a prior
;; scroll in another buffer -- clobbering the local 101 down to a low value.
;; With a low value, the next forced redisplay (e.g. Claude Code's spinner)
;; while point is up in scrollback makes Emacs recenter, yanking the window a
;; half-page toward the top.  Fix: skip only that restore when the current
;; buffer (where its `setq' lands) has a local value.  The rest of
;; `ultra-scroll--end-scroll' must still run: it restores the throttled mode
;; line, which otherwise stays frozen after a scroll.
;; Reported upstream: https://github.com/jdtsmith/ultra-scroll
(after! ultra-scroll
  (defadvice! +ultra-scroll-guard-restore-a (fn win)
    "Skip ultra-scroll's `scroll-conservatively' restore in buffers that set it locally."
    :around #'ultra-scroll--end-scroll
    (let ((ultra-scroll--scroll-conservatively-orig
           (unless (local-variable-p 'scroll-conservatively)
             ultra-scroll--scroll-conservatively-orig)))
      (funcall fn win))))

(use-package evil-ghostel
  :ensure t
  :after (ghostel evil)
  :hook ((ghostel-mode . evil-ghostel-mode)
         (ghostel-mode . (lambda () (setq-local evil-escape-inhibit t))))
  :config
  ;; Claude Code's fullscreen mode (`/tui fullscreen') draws on the alt
  ;; screen, which has no scrollback for Emacs to scroll; Claude Code scrolls
  ;; its own output.  Forward the scroll keys it understands instead, but only
  ;; to Claude Code: other alt-screen apps (vim, less, htop) keep evil's
  ;; behavior.  These live in `evil-ghostel-mode-map' because evil-ghostel
  ;; already remaps `evil-goto-line' and `evil-next-line' there, which would
  ;; shadow a `ghostel-mode-map' binding.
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

  (add-hook 'ghostel-inhibit-anchor-functions
            #'ba/evil-ghostel--claude-anchor-inhibit)

  (evil-define-key* 'normal evil-ghostel-mode-map
    [remap evil-scroll-up]        #'ba/evil-ghostel-scroll-up
    [remap evil-scroll-down]      #'ba/evil-ghostel-scroll-down
    [remap evil-scroll-page-up]   #'ba/evil-ghostel-scroll-page-up
    [remap evil-scroll-page-down] #'ba/evil-ghostel-scroll-page-down
    [remap evil-goto-first-line]  #'ba/evil-ghostel-goto-first-line
    [remap evil-goto-line]        #'ba/evil-ghostel-goto-line
    [remap evil-previous-line]    #'ba/evil-ghostel-previous-line
    [remap evil-next-line]        #'ba/evil-ghostel-next-line))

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
          ghostel-buffer-identification-format nil)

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

  (add-hook 'ghostel-command-finish-functions
            #'ba/ghostel-restore-name-on-finish)

  (map! :map ghostel-mode-map
        :i "S-<return>" #'ba/ghostel-send-shift-return
        "C-<escape>" #'ba/ghostel-send-escape))

;; (use-package ghostel
;;   :defer t
;;   :after (ghostel evil)
;;   :hook (ghostel-mode . evil-ghostel-mode))

;;; -------------------------------------------------------------------
;;; Lit web components: HTML/CSS highlighting inside tagged templates
;;; -------------------------------------------------------------------

;; Use the tree-sitter-based JS mode for .js files (Emacs 30 has it built in).
(add-to-list 'major-mode-remap-alist '(js-mode . js-ts-mode))

(defun ba/lit--borrow-treesit-settings (mode)
  "Return (FONT-LOCK-SETTINGS . FEATURE-LIST) borrowed from MODE.
Forces :override t on every setting so the embedded faces win over the
host language's `template_string' string face."
  (with-temp-buffer
    (delay-mode-hooks (funcall mode))
    (let ((settings
           (mapcar (lambda (s)
                     (let ((copy (copy-sequence s)))
                       (setf (nth 3 copy) t)
                       copy))
                   treesit-font-lock-settings)))
      (cons settings treesit-font-lock-feature-list))))

(defun ba/lit--merge-feature-lists (&rest feature-lists)
  "Merge `treesit-font-lock-feature-list'-shaped lists pairwise by level."
  (let ((levels (apply #'max (mapcar #'length feature-lists))))
    (cl-loop for i below levels
             collect (delete-dups
                      (apply #'append
                             (mapcar (lambda (fl) (nth i fl))
                                     feature-lists))))))

(defvar ba/lit--html-settings nil)
(defvar ba/lit--css-settings nil)

(defun ba/lit-enable-embedded ()
  "Highlight html`...` as HTML and css`...` as CSS inside `js-ts-mode'.
Captures only `string_fragment' children, so ${...} interpolations stay JS."
  (when (and (treesit-language-available-p 'html)
             (treesit-language-available-p 'css))
    (unless ba/lit--html-settings
      (setq ba/lit--html-settings (ba/lit--borrow-treesit-settings 'html-ts-mode)))
    (unless ba/lit--css-settings
      (setq ba/lit--css-settings (ba/lit--borrow-treesit-settings 'css-ts-mode)))
    ;; Tell treesit which template_string fragments are HTML / CSS.
    (setq-local
     treesit-range-settings
     (treesit-range-rules
      :embed 'html
      :host 'javascript
      '((call_expression
         function: (identifier) @_tag
         (:equal @_tag "html")
         arguments: (template_string (string_fragment) @capture)))
      :embed 'css
      :host 'javascript
      '((call_expression
         function: (identifier) @_tag
         (:equal @_tag "css")
         arguments: (template_string (string_fragment) @capture))))
     ;; Append HTML/CSS font-lock rules to the JS ones.
     treesit-font-lock-settings
     (append treesit-font-lock-settings
             (car ba/lit--html-settings)
             (car ba/lit--css-settings))
     treesit-font-lock-feature-list
     (ba/lit--merge-feature-lists
      treesit-font-lock-feature-list
      (cdr ba/lit--html-settings)
      (cdr ba/lit--css-settings)))
    ;; Make sure the embedded parsers exist for this buffer.
    (treesit-parser-create 'html)
    (treesit-parser-create 'css)
    (treesit-font-lock-recompute-features)))

(add-hook 'js-ts-mode-hook #'ba/lit-enable-embedded)

;; ts-lit-plugin: Lit-aware completion, attribute / property checking,
;; and diagnostics inside the templates via tsserver.  tsserver resolves
;; the plugin via Node module resolution from :location, so we point it
;; at the global npm prefix's `lib' directory.
(defun ba/lit--ts-plugin-location ()
  (let ((prefix (string-trim
                 (shell-command-to-string "npm prefix -g 2>/dev/null"))))
    (when (and prefix (file-directory-p prefix))
      (expand-file-name "lib" prefix))))

(after! lsp-javascript
  (let ((existing (append lsp-clients-typescript-plugins nil))
        (loc (ba/lit--ts-plugin-location)))
    (setq lsp-clients-typescript-plugins
          (vconcat
           (cl-remove-if (lambda (p) (equal (plist-get p :name) "ts-lit-plugin"))
                         existing)
           (vector (list :name "ts-lit-plugin"
                         :location (or loc "")))))))

;; Doom's :lang javascript +lsp wires LSP into js2/rjsx-mode but not
;; js-ts-mode -- add it here so LSP starts in the tree-sitter mode too.
(after! lsp-mode
  (add-hook 'js-ts-mode-hook #'lsp-deferred))

;;; Markdown preview: render YAML frontmatter as a table via pandoc.
;;; Doom's default `+markdown-compile-marked' mangles frontmatter into one
;;; giant heading; pandoc + fm-table.lua turns it into a metadata table.
(after! markdown-mode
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
