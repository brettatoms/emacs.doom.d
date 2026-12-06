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
                            for pid = (buffer-local-value 'ghostel--pid buf)
                            when (and (eq (buffer-local-value 'major-mode buf) 'ghostel-mode)
                                      pid (gethash pid terminals))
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



(provide 'ba)

;;; ba.el ends here
