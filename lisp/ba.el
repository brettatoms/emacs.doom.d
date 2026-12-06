;;; ba.el --- Personal utility commands -*- lexical-binding: t; -*-

;; https://emacs.stackexchange.com/questions/13080/reloading-directory-local-variables
(defun ba/reload-dir-locals-for-current-buffer ()
  "Reload dir locals for the current buffer"
  (interactive)
  (let ((enable-local-variables :all))
    (hack-dir-local-variables-non-file-buffer)))

(defun ba/reload-dir-locals-for-all-buffer-in-this-directory ()
  "For every buffer with the same `default-directory` as the current buffer's, reload dir-locals."
  (interactive)
  (let ((dir default-directory))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (equal default-directory dir))
        (ba/reload-dir-locals-for-current-buffer)))))

(with-eval-after-load 'vterm
  (defun ba/switch-to-vterm (vterm-buffer-name)
    "Switch to a vterm buffer if one exists else create one."
    (interactive)
    (let* ((vterm-buffer-name (or vterm-buffer-name "vterm<1>"))
           (buffer-names
            (mapcar 'buffer-name (buffer-list)))
           (vterm-buffer-exists (member vterm-buffer-name buffer-names))
           (vterm-window (get-buffer-window vterm-buffer-name)))
      (if vterm-window
          (progn
            (select-window vterm-window)
            (evil-insert-state 1))
        (if vterm-buffer-exists
            (progn
              (switch-to-buffer vterm-buffer-name)
              (evil-insert-state 1))
          (progn
            ;; Start vterm in the project root directory
            (vterm--set-directory (projectile-project-root))
            (vterm vterm-buffer-name)))))))

;; (with-eval-after-load 'ghostel
;;   )

(defgroup ba nil
  "Personal utility functions."
  :group 'emacs)

(defcustom ba/coding-agents
  '((claude . (lambda (attrs)
                (equal (alist-get 'comm attrs) "claude")))
    (pi . (lambda (attrs)
            (and (equal (alist-get 'comm attrs) "node")
                 (let ((args (alist-get 'args attrs)))
                   (and args
                        (or (string-match-p "^pi\\>" args)
                            (string-match-p "pi-coding-agent" args))))))))
  "Alist of (SYMBOL . PREDICATE) mapping coding agents to process detectors.
Each PREDICATE is called with the alist from `process-attributes' and
should return non-nil when the process belongs to that agent."
  :type '(alist :key-type symbol :value-type function)
  :group 'ba)

(defun ba/coding-agent--process-tree ()
  "Return a cons of (PPID-MAP . AGENT-PROCS) from one system-process scan.
PPID-MAP maps each pid to its parent pid.  AGENT-PROCS is a list of
\(AGENT . PID) for each process matching an agent in `ba/coding-agents'."
  (let ((ppid-map (make-hash-table :test 'eql))
        (agent-procs nil))
    (dolist (p (list-system-processes))
      (let ((attrs (process-attributes p)))
        (puthash p (alist-get 'ppid attrs) ppid-map)
        (dolist (agent ba/coding-agents)
          (when (funcall (cdr agent) attrs)
            (push (cons (car agent) p) agent-procs)))))
    (cons ppid-map agent-procs)))

(defun ba/coding-agent--terminal-pids ()
  "Return a hash table mapping terminal pids to agent symbols.
Walks each agent process's ancestry chain, recording every ancestor pid
as a terminal running that agent.  This matches whether the agent is a
direct child of the ghostel shell (Linux) or a grandchild via a
`/usr/bin/login' wrapper (macOS), and tolerates intervening processes."
  (let* ((tree (ba/coding-agent--process-tree))
         (ppid-map (car tree))
         (agent-procs (cdr tree))
         (set (make-hash-table :test 'eql)))
    (dolist (proc agent-procs set)
      (let ((agent (car proc))
            (cur (gethash (cdr proc) ppid-map))
            (seen (make-hash-table :test 'eql)))
        ;; Walk up the ancestry chain, guarding against cycles and pids
        ;; missing from the map (e.g. pid 0 / already-reaped parents).
        (while (and cur (not (gethash cur seen)))
          (puthash cur t seen)
          (puthash cur agent set)
          (setq cur (gethash cur ppid-map)))))))

(defun ba/switch-to-coding-agent-session ()
  "Switch to a coding agent session in ghostel or agent-shell.
Ghostel buffers running any agent in `ba/coding-agents' are prefixed
with their agent name; agent-shell buffers are prefixed with
\"agent-shell\" and show their status."
  (interactive)
  (let* ((terminals (ba/coding-agent--terminal-pids))
         (ghostels (cl-loop for buf in (buffer-list)
                            ;; Check the mode first: until ghostel loads,
                            ;; `ghostel--pid' has no value to read.
                            for pid = (and (eq (buffer-local-value 'major-mode buf) 'ghostel-mode)
                                           (buffer-local-value 'ghostel--pid buf))
                            when (and pid (gethash pid terminals))
                            collect (cons (format "[%s] %s"
                                                  (symbol-name (gethash pid terminals))
                                                  (or (buffer-local-value 'ghostel-title buf)
                                                      (buffer-name buf)))
                                          buf)))
         (shells (when (fboundp 'agent-shell-buffers)
                   (mapcar (lambda (buf)
                             (cons (format "[agent-shell] %s (%s)"
                                           (buffer-name buf)
                                           (agent-shell-status :shell-buffer buf))
                                   buf))
                           (agent-shell-buffers))))
         (table (append ghostels shells)))
    (if (null table)
        (message "No coding agent sessions running")
      (let* ((choice (completing-read "Coding agent session: " table nil t))
             (buf (cdr (assoc choice table))))
        (switch-to-buffer buf)
        ;; Land at the end of the prompt so typing starts a new message.
        (when (derived-mode-p 'agent-shell-mode)
          (goto-char (point-max)))
        (evil-insert-state 1)))))

;; Kept so muscle memory (`M-x ba/switch-to-claude-session') still works.
(defalias 'ba/switch-to-claude-session #'ba/switch-to-coding-agent-session)

;; TODO: Maybe we can do it by adding advice around  cider-popup-buffer-display
(defun ba/assoc-cider-error-buffer-to-project ())

(defun ba/xdg-open (path)
  "Open a file at PATH with xdg-open."
  (interactive
   (list (read-file-name "Path: " nil buffer-file-name t
                         (and buffer-file-name
                              (file-name-nondirectory buffer-file-name)))))
  (shell-command (concat "xdg-open " (shell-quote-argument (expand-file-name path)))))

(with-eval-after-load 'envrc
  (defun ba/envrc-allow-and-reload-all ()
    (interactive)
    (envrc-allow)
    (envrc-reload-all)))


;; Declared special so the `let's below bind them dynamically, even when
;; ba.el loads before orderless or ultra-scroll does.
(defvar orderless-matching-styles)
(defvar ultra-scroll--scroll-conservatively-orig)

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

(defun ba/consult-dir-flex-a (fn &rest args)
  "Apply FN to ARGS with `orderless-flex' added to the matching styles."
  (let ((orderless-matching-styles (cons 'orderless-flex orderless-matching-styles)))
    (apply fn args)))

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
(defun ba/ultra-scroll-guard-restore-a (fn win)
  "Skip ultra-scroll's `scroll-conservatively' restore in buffers that set it locally."
  (let ((ultra-scroll--scroll-conservatively-orig
         (unless (local-variable-p 'scroll-conservatively)
           ultra-scroll--scroll-conservatively-orig)))
    (funcall fn win)))


(provide 'ba)

;;; ba.el ends here
