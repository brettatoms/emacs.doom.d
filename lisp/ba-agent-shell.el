;;; ba-agent-shell.el --- Personal agent-shell commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Commands and helpers for agent-shell: a picker for a shell's queued
;; prompts, a command that starts or reuses a shell for a chosen project,
;; and hook functions that keep the input line visible and name the buffer
;; after the session title.
;;
;; This file has no Doom dependencies.  Keybindings and hook wiring live in
;; config.el.

;;; Code:

(require 'agent-shell)
(require 'project)

(declare-function evil-insert-state "evil-states")
(declare-function projectile-known-projects "projectile")
(declare-function projectile-project-root "projectile")
(declare-function vertico-exit "vertico")
(defvar embark-keymap-alist)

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
      (when (bound-and-true-p evil-local-mode)
        (evil-insert-state)))))

(with-eval-after-load 'embark
  (defvar-keymap ba/agent-shell-queue-embark-map
    :doc "Embark actions for a queued agent-shell prompt."
    "d" #'ba/agent-shell-queue-delete-candidate)
  (add-to-list 'embark-keymap-alist
               '(agent-shell-queued-prompt . ba/agent-shell-queue-embark-map)))

(defun ba/agent-shell--project-agent (dir)
  "Return `agent-shell-preferred-agent-config' as DIR's .dir-locals.el sets it."
  (with-temp-buffer
    (setq default-directory dir)
    (hack-dir-local-variables-non-file-buffer)
    agent-shell-preferred-agent-config))

(defun ba/agent-shell-in-project (dir &optional pick-agent)
  "Start a new `agent-shell' in project DIR, even if DIR already has one.
Use the agent that DIR's .dir-locals.el sets in
`agent-shell-preferred-agent-config'.  With PICK-AGENT (interactively,
\\[universal-argument]), prompt for the agent, preselecting the project's
agent."
  (interactive
   (let ((current (projectile-project-root)))
     (list (completing-read
            (format-prompt "Agent shell in project"
                           (and current (abbreviate-file-name current)))
            (projectile-known-projects) nil nil nil nil
            (and current (abbreviate-file-name current)))
           current-prefix-arg)))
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
    (agent-shell '(4))))

;; agent-shell's `line' context source treats a blank line as context, and
;; adding context inserts "\n\n" before it, so starting or resuming a shell
;; from a blank line leaves stray newlines at the prompt.  In a file buffer a
;; blank line even becomes a file reference.  Skip blank lines instead.
(defun ba/agent-shell-line-context (context)
  "Return the current line as agent-shell context, or nil when it is blank.
A replacement for `line' in `agent-shell-context-sources'.  CONTEXT is
the alist agent-shell passes a function source, holding `:shell-buffer'."
  (unless (string-blank-p (buffer-substring-no-properties
                           (line-beginning-position) (line-end-position)))
    (agent-shell--get-current-line-context
     :agent-cwd (when-let* ((shell (map-elt context :shell-buffer)))
                  (with-current-buffer shell
                    (agent-shell-cwd))))))

;; agent-shell names a shell after its agent and project only, so shells in one
;; project differ only by <N>.  Append the session title, which starts as the
;; first prompt and is replaced when the agent sends its own summary.
(defun ba/agent-shell--titled-buffer-name (title)
  "Return the current shell's buffer name with TITLE's first line appended."
  (let ((base (agent-shell--format-buffer-name
               (map-nested-elt agent-shell--state '(:agent-config :buffer-name))
               (agent-shell--project-name)))
        (line (string-trim (car (split-string (string-trim title) "\n")))))
    (if (string-empty-p line)
        base
      (format "%s: %s" base (truncate-string-to-width line 50 nil nil t)))))

(defun ba/agent-shell-rename-to-title (event)
  "Rename the current shell buffer after the session title in EVENT."
  (when-let* ((title (map-nested-elt event '(:data :title))))
    (rename-buffer (ba/agent-shell--titled-buffer-name title) t)))

(defun ba/agent-shell-title-buffer-name-h ()
  "Rename this shell's buffer whenever its session title changes."
  (agent-shell-subscribe-to :shell-buffer (current-buffer)
                            :event 'session-title-changed
                            :on-event #'ba/agent-shell-rename-to-title))

;; ultra-scroll sets `make-cursor-line-fully-visible' to nil globally, so the
;; line being typed can sit half hidden behind the mode line.  Restore it while
;; point is in the input area; scrollback keeps ultra-scroll's fast path.
(defun ba/agent-shell-keep-input-visible-h ()
  "Keep the line being typed fully visible above the mode line."
  (setq-local make-cursor-line-fully-visible
              (lambda (window)
                (with-current-buffer (window-buffer window)
                  (when-let* ((proc (get-buffer-process (current-buffer))))
                    (>= (window-point window) (process-mark proc)))))))

(provide 'ba-agent-shell)

;;; ba-agent-shell.el ends here
