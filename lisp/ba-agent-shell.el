;;; ba-agent-shell.el --- Personal agent-shell commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Commands and helpers for agent-shell: a picker for a shell's queued
;; prompts, a command that starts or reuses a shell for a chosen project,
;; hook functions that keep the input line visible, name the buffer after
;; the session title, and link URLs and file references in output, and a
;; Claude agent config that runs in the banzai workspace's sandbox.
;;
;; This file has no Doom dependencies.  Keybindings and hook wiring live in
;; config.el.

;;; Code:

(require 'agent-shell)
(require 'goto-addr)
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

;; `banzai-claude' is Claude Code run inside the banzai workspace's srtbox
;; sandbox: `ba/agent-shell-command-prefix' starts its agent through
;; `bzc --run'.  claude-agent-acp takes no --add-dir, so the sibling repos that
;; `bzc' passes to claude go in the session's `_meta' instead.
;;
;; The sandbox hides ~, so a path reaching the workspace through a symlink
;; under ~ (/home/brett/devel -> /Users/brett/devel) does not exist inside it.
;; Paths sent to this agent are therefore truenames.
(defvar ba/agent-shell-banzai-additional-directories
  '("~/devel/banzai/banzai-polylith" "~/devel/banzai/infrastructure")
  "Directories a `banzai-claude' session may use, and whose skills it loads.")

(defun ba/agent-shell-banzai-claude-config ()
  "Return the `banzai-claude' agent config."
  (let* ((config (copy-alist (agent-shell-anthropic-make-claude-code-config)))
         (claude-code (map-nested-elt config '(:session-meta claudeCode)))
         (options (cons (cons 'additionalDirectories
                              (vconcat (mapcar #'file-truename
                                               ba/agent-shell-banzai-additional-directories)))
                        (map-elt claude-code 'options))))
    (setf (alist-get :identifier config) 'banzai-claude
          (alist-get :buffer-name config) "Claude (sandbox)"
          (alist-get :mode-line-name config) "Claude (sandbox)"
          (alist-get :session-meta config)
          `((claudeCode . ((options . ,options)
                           ,@(assq-delete-all 'options (copy-alist claude-code))))))
    config))

(defun ba/agent-shell-command-prefix (buffer)
  "Return the command prefix for BUFFER's agent.
A value for `agent-shell-command-prefix': `banzai-claude' runs through
`bzc --run', and every other agent runs unwrapped."
  (when (ba/agent-shell--banzai-claude-p buffer)
    '("bzc" "--run")))

(defun ba/agent-shell-resolve-path (path)
  "Return PATH as the current shell's agent should see it.
A value for `agent-shell-path-resolver-function': the truename for
`banzai-claude', and PATH unchanged for every other agent."
  (if (and path (ba/agent-shell--banzai-claude-p (current-buffer)))
      (file-truename path)
    path))

(defun ba/agent-shell--banzai-claude-p (buffer)
  "Return non-nil when BUFFER's shell runs the `banzai-claude' agent."
  (eq (map-elt (agent-shell-get-config buffer) :identifier) 'banzai-claude))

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

(defun ba/agent-shell-in-input-p ()
  "Return non-nil when point is in the current shell's input area."
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (>= (point) (process-mark proc))))

(defvar ba/agent-shell-submit-in-input
  `(menu-item "" agent-shell-submit
              :filter ,(lambda (cmd) (and (ba/agent-shell-in-input-p) cmd)))
  "Key definition for `agent-shell-submit' that applies only in the input area.
Elsewhere it is undefined, so the key falls through to its other bindings.")

(defun ba/agent-shell-copy-dwim ()
  "Copy the last agent output from the input area, else the code block at point."
  (interactive)
  (if (ba/agent-shell-in-input-p)
      (agent-shell-copy-last-output)
    (agent-shell-copy-source-block-at-point)))

;; agent-shell links URLs and `path:line' references only in rendered replies.
;; Link them everywhere else too (tool output, notices, submitted prompts),
;; except in the input being typed, where opening a link is not wanted.
;;
;; URLs are found as goto-address finds them, but not with
;; `goto-address-fontify': it signals an error when thingatpt finds no URL
;; where its regexp matched, as at the destination of a raw `[url](url)', and
;; an error here also stops font-lock for the chunk.  File references are found
;; and opened with agent-shell's own functions, so they behave as in replies.

;; goto-address binds RET only in read-only buffers, which agent-shell's aren't.
(defvar-keymap ba/agent-shell-url-keymap
  :doc "Keymap on URLs linked by `ba/agent-shell-linkify'."
  :parent goto-address-highlight-keymap
  "RET" #'goto-address-at-point)

(defvar-keymap ba/agent-shell-file-reference-keymap
  :doc "Keymap on file references linked by `ba/agent-shell-linkify'."
  "RET" #'ba/agent-shell-open-file-reference
  "<mouse-2>" #'ba/agent-shell-open-file-reference)

(defun ba/agent-shell-open-file-reference (&optional event)
  "Open the file reference at point, or at mouse EVENT, at its line."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (posn-set-point (event-end event)))
  (agent-shell-markdown--open-local-link
   (or (get-char-property (point) 'ba/agent-shell-file-reference)
       (user-error "No file reference at point"))))

(defun ba/agent-shell--linked-p (start end)
  "Return non-nil when any of START to END is already a link."
  (or (text-property-not-all start end 'agent-shell-markdown-url nil)
      (seq-some (lambda (ov) (overlay-get ov 'ba/agent-shell-link))
                (overlays-in start end))))

(defun ba/agent-shell--make-link (start end keymap help &rest props)
  "Make START to END a link using KEYMAP, described by HELP.
PROPS are more overlay properties, as alternating names and values."
  (let ((ov (make-overlay start end)))
    (overlay-put ov 'face goto-address-url-face)
    (overlay-put ov 'mouse-face goto-address-url-mouse-face)
    (overlay-put ov 'follow-link t)
    (overlay-put ov 'keymap keymap)
    (overlay-put ov 'help-echo help)
    (overlay-put ov 'evaporate t)
    (overlay-put ov 'ba/agent-shell-link t)
    (while props
      (overlay-put ov (pop props) (pop props)))))

(defun ba/agent-shell--link-urls (start end)
  "Link the URLs between START and END."
  (goto-char start)
  (while (re-search-forward goto-address-url-regexp end t)
    (when-let* ((bounds (save-excursion
                          (goto-char (match-beginning 0))
                          (bounds-of-thing-at-point 'url)))
                ((not (ba/agent-shell--linked-p (car bounds) (cdr bounds)))))
      (ba/agent-shell--make-link (car bounds) (cdr bounds) ba/agent-shell-url-keymap
                                 "RET, mouse-1: follow URL"
                                 'goto-address t))))

(defun ba/agent-shell--link-file-references (start end)
  "Link the `path:line' references between START and END to existing files."
  (save-restriction
    ;; The search has no bound of its own.
    (narrow-to-region start end)
    (goto-char start)
    (let ((case-fold-search nil))
      (while-let ((ref (agent-shell-markdown--search-file-reference)))
        (let ((text (buffer-substring-no-properties (car ref) (cdr ref))))
          ;; A word char right after the number makes it part of a word.
          (when (and (not (looking-at-p "[[:alnum:]_]"))
                     (not (ba/agent-shell--linked-p (car ref) (cdr ref)))
                     (agent-shell-markdown--parse-local-link text))
            (ba/agent-shell--make-link (car ref) (cdr ref)
                                       ba/agent-shell-file-reference-keymap
                                       (concat "RET, mouse-1: open " text)
                                       'ba/agent-shell-file-reference text)))))))

(defun ba/agent-shell-linkify (start end)
  "Link URLs and file references on the lines between START and END.
A jit-lock function.  Leaves alone the input area and links agent-shell
already rendered, so those keep agent-shell's own RET and mouse handling."
  (let* ((proc (get-buffer-process (current-buffer)))
         (start (save-excursion (goto-char start) (line-beginning-position)))
         (end (save-excursion (goto-char end) (line-end-position)))
         (end (if proc (min end (process-mark proc)) end)))
    (when (< start end)
      (remove-overlays start end 'ba/agent-shell-link t)
      (save-excursion
        (ba/agent-shell--link-urls start end)
        (ba/agent-shell--link-file-references start end)))))

(defun ba/agent-shell-linkify-h ()
  "Link URLs and file references in this shell's output and submitted prompts."
  (jit-lock-register #'ba/agent-shell-linkify))

(provide 'ba-agent-shell)

;;; ba-agent-shell.el ends here
