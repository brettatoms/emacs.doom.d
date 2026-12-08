;; -*- no-byte-compile: t; -*-
;;; ~/.doom.d/packages.el

;;; Examples:
;; (package! some-package)
;; (package! another-package :recipe (:fetcher github :repo "username/repo"))
;; (package! builtin-package :disable t)
(package! prettier-js)

;; Doom's ui/doom module enables solaire on theme load. It shades buffers by
;; whether they visit a file, not by focus, so it's turned off.
(package! solaire-mode :disable t)

;; (package! paren-face :recipe (:host github :repo "tarsius/paren-face"))
(package! parenthesis-face
  :recipe (:host github
           :repo "tarsius/paren-face"
           :files ("parenthesis-face.el")))
(package! bracket-face
  :recipe (:host github
           :repo "tarsius/paren-face"
           :files ("bracket-face.el")))

(package! evil-cleverparens)
(package! evil-matchit)
;; (package! modus-themes :recipe (:host github :repo "protesilaos/modus-themes"))
;; (package! catppuccin-theme)
(package! nvm :recipe (:host github :repo "rejeep/nvm.el"))
(package! org-journal)

(package! devdocs
  :recipe (:host github
           :repo "astoff/devdocs.el"))

(package! sqlformat
  :recipe (:host github
           :repo "purcell/sqlformat"))

;; Didn't give this much of a try since I had ranger installed which took over
;; the dired sessions.
;; (package! casual-dired :recipe (:host github :repo "kickingvegas/casual-dired"))

(package! dir-config)

;; Frecency-ranked directory jumping. Shares its database with the shell's
;; `z', so directories are ranked by use across both.
(package! zoxide)

(package! rainbow-delimiters
  :recipe (:host github
           :repo "Fanael/rainbow-delimiters"))

;; TODO: Had a hard time getting this to work consistently with flymake, flycheck,
;; lsp-mode, eglot, etc.
;;
;; (package! flyover
;;   :recipe (:host github
;;            :repo "konrad1977/flyover"))

;; ;; TODO: some clojure snippets are included in doom/snippets and we don't really
;; ;; use snippets much so maybe we don't really need these
(package! clojure-snippets
  :recipe (:host github
           :repo "mpenet/clojure-snippets"))

(package! claude-code-ide
  :recipe (:host github
           :repo "manzaltu/claude-code-ide.el"))

;; (package! eca
;;   :recipe (:host github
;;            :repo "editor-code-assistant/eca-emacs"
;;            :files ("*.el")))

;; (package! eat
;;   :recipe (:host codeberg
;;            :repo "akib/emacs-eat"
;;            ;; :files ("*.el")
;;            ))


(package! shell-maker)
(package! acp)
(package! agent-shell)
;; (package! agent-shell
;;   :recipe (:host github
;;            :repo "xenodium/agent-shell"))

;; (package! transient :pin "053d56e4de2dd78bf32f7af7ed5f289a91cdb6ac")
;; (package! magit :pin "b828afbb4b45641998fb6483a08effb1efb214e1")

;; (package! mini-modeline
;;   :recipe (:host github
;;            :repo "kiennq/emacs-mini-modeline"))

;; (package! smart-mode-line
;;   :recipe (:host github
;;            :repo "Malabarba/smart-mode-line"))


;; (package! pi-coding-agent
;;   ;; :init (defalias 'pi 'pi-coding-agent)
;;   )

;; Pinned to 0.55.0 while chasing Claude Code screen corruption seen on 0.56.0.
;; Both recipes share one repo, so they must share one pin.
(package! ghostel
  :recipe (:host github
           :repo "dakra/ghostel")
  ;; :pin "755c61a4bffa3d461d4c36d69c9f95cc9e31ea95"
  )


(package! evil-ghostel
  :recipe (:host github
           :repo "dakra/ghostel"
           :files ("extensions/evil-ghostel/*.el"))
  ;; :pin "755c61a4bffa3d461d4c36d69c9f95cc9e31ea95"
  )

(package! projectile :pin nil)
(package! cider :pin nil)
(package! clojure-mode :pin nil)
(package! clj-refactor :pin nil)


(package! agent-plans
  :recipe (:host github
           :repo "brettatoms/agent-plans.el")
  ;; :load-path
  ;; :commands (agent-plans-find-plan)
  )
