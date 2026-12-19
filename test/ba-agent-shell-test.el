;;; ba-agent-shell-test.el --- Tests for ba-agent-shell -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the repository root, with the installed packages and lisp/ on
;; `load-path':
;;
;;   emacs -Q --batch \
;;     --eval '(dolist (d (directory-files "~/.emacs.d/.local/straight/build-31.1/" t "^[^.]")) (add-to-list (quote load-path) d))' \
;;     -L lisp -l test/ba-agent-shell-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'projectile)
(require 'ba-agent-shell)

(projectile-mode 1)

(defvar ba-agent-shell-test--root
  ;; The truename, so a symlinked temp directory (/tmp on macOS) can't make
  ;; two spellings of one path compare unequal and hide a false match.
  (file-name-as-directory
   (expand-file-name "ba-agent-shell-test" (file-truename temporary-file-directory))))

(defun ba-agent-shell-test--project (name)
  "Return the directory of test project NAME, creating it as a git project."
  (let ((dir (file-name-as-directory (expand-file-name name ba-agent-shell-test--root))))
    (make-directory (expand-file-name ".git" dir) t)
    dir))

(defun ba-agent-shell-test--shell (name dir)
  "Return a fake agent shell buffer called \"shell NAME\" running in DIR."
  (with-current-buffer (get-buffer-create (concat "shell " name))
    (setq major-mode 'agent-shell-mode)
    (setq default-directory dir)
    (setq-local agent-shell--state (list (cons :buffer (current-buffer))))
    (setq-local shell-maker--config '((:name . "fake")))
    (current-buffer)))

(defun ba-agent-shell-test--run (shell target)
  "Run `ba/agent-shell-in-project' for TARGET from SHELL.
Return (:start CWD) when it starts a shell, (:display BUFFER-NAME) when
it shows an existing one, or (:toggle) when it toggles."
  (let (result)
    (cl-letf (((symbol-function 'agent-shell--start)
               (lambda (&rest args)
                 ;; With no :cwd, agent-shell--start resolves the directory
                 ;; this way itself (`project-current-directory-override' is bound).
                 (setq result (list :start (or (plist-get args :cwd)
                                               (agent-shell--new-shell-cwd))))
                 (get-buffer-create " new shell")))
              ((symbol-function 'agent-shell--auto-preferred-config)
               (lambda () '((:identifier . fake))))
              ((symbol-function 'agent-shell--display-and-insert-context)
               (lambda (buffer _text)
                 (unless result
                   (setq result (list :display (buffer-name buffer))))))
              ((symbol-function 'agent-shell-toggle)
               (lambda () (setq result (list :toggle)))))
      (with-current-buffer shell
        (let ((inhibit-interaction t))
          (ba/agent-shell-in-project target))))
    result))

(ert-deftest ba-agent-shell-test-new-project-starts-shell-there ()
  (let* ((a-dir (ba-agent-shell-test--project "a"))
         (b-dir (ba-agent-shell-test--project "b"))
         (a (ba-agent-shell-test--shell "a" a-dir)))
    (should (equal (ba-agent-shell-test--run a b-dir) (list :start b-dir)))
    (should (equal (buffer-local-value 'default-directory a) a-dir))))

(ert-deftest ba-agent-shell-test-project-with-shell-gets-another ()
  ;; From shell A, project C, which already has shell C: a second shell starts.
  (let* ((a-dir (ba-agent-shell-test--project "a"))
         (c-dir (ba-agent-shell-test--project "c"))
         (a (ba-agent-shell-test--shell "a" a-dir)))
    (ba-agent-shell-test--shell "c" c-dir)
    (should (equal (ba-agent-shell-test--run a c-dir) (list :start c-dir)))))

(ert-deftest ba-agent-shell-test-own-project-gets-another-shell ()
  (let* ((a-dir (ba-agent-shell-test--project "a"))
         (a (ba-agent-shell-test--shell "a" a-dir)))
    (should (equal (ba-agent-shell-test--run a a-dir) (list :start a-dir)))))

(ert-deftest ba-agent-shell-test-banzai-claude-config ()
  (let ((config (ba/agent-shell-banzai-claude-config))
        (stock (agent-shell-anthropic-make-claude-code-config)))
    (should (eq (map-elt config :identifier) 'banzai-claude))
    (should (equal (map-elt config :buffer-name) "Claude (sandbox)"))
    (should (eq (map-elt config :client-maker) (map-elt stock :client-maker)))
    ;; The stock options survive alongside the added directories.
    (should (equal (map-nested-elt config '(:session-meta claudeCode options thinking))
                   (map-nested-elt stock '(:session-meta claudeCode options thinking))))
    (should (equal (map-nested-elt config '(:session-meta claudeCode options additionalDirectories))
                   (vconcat (mapcar #'file-truename
                                    ba/agent-shell-banzai-additional-directories))))
    ;; ACP sends `_meta' as JSON, so the directories must serialize as an array.
    (should (string-match-p "\"additionalDirectories\":\\[\""
                            (json-serialize (map-elt config :session-meta))))
    ;; Building it leaves the stock config's meta alone.
    (should-not (map-nested-elt (agent-shell-anthropic-make-claude-code-config)
                                '(:session-meta claudeCode options additionalDirectories)))))

(ert-deftest ba-agent-shell-test-command-prefix-only-for-banzai-claude ()
  (with-temp-buffer
    (setq-local agent-shell--state (list (cons :agent-config '((:identifier . banzai-claude)))))
    (should (equal (ba/agent-shell-command-prefix (current-buffer)) '("bzc" "--run"))))
  (with-temp-buffer
    (setq-local agent-shell--state (list (cons :agent-config '((:identifier . claude-code)))))
    (should-not (ba/agent-shell-command-prefix (current-buffer))))
  (with-temp-buffer
    (should-not (ba/agent-shell-command-prefix (current-buffer)))))

(ert-deftest ba-agent-shell-test-hide-container-indicator ()
  (let ((agent-shell-command-prefix #'ba/agent-shell-command-prefix))
    (with-temp-buffer
      (setq-local agent-shell--state (list (cons :agent-config '((:identifier . banzai-claude)))))
      (should-not (ba/agent-shell-hide-container-indicator-a
                   (lambda () agent-shell-command-prefix))))
    ;; The prefix used to start agents is left alone.
    (should (eq agent-shell-command-prefix #'ba/agent-shell-command-prefix))))

(ert-deftest ba-agent-shell-test-resolve-path-truename-only-for-banzai-claude ()
  (let* ((real (file-name-as-directory (ba-agent-shell-test--project "real")))
         (link (directory-file-name (expand-file-name "link" ba-agent-shell-test--root))))
    (unless (file-symlink-p link)
      (make-symbolic-link (directory-file-name real) link))
    (with-temp-buffer
      (setq-local agent-shell--state (list (cons :agent-config '((:identifier . banzai-claude)))))
      (should (equal (ba/agent-shell-resolve-path (concat link "/")) real))
      (should (equal (ba/agent-shell-resolve-path real) real)))
    (with-temp-buffer
      (setq-local agent-shell--state (list (cons :agent-config '((:identifier . claude-code)))))
      (should (equal (ba/agent-shell-resolve-path (concat link "/")) (concat link "/"))))
    (with-temp-buffer
      (should (equal (ba/agent-shell-resolve-path link) link))
      (should-not (ba/agent-shell-resolve-path nil)))))

(defun ba-agent-shell-test--linked-p (text)
  "Return non-nil when TEXT, found in the current buffer, starts a link."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (seq-some (lambda (ov) (overlay-get ov 'ba/agent-shell-link))
              (overlays-at (match-beginning 0)))))

(ert-deftest ba-agent-shell-test-linkify-skips-input-and-rendered-links ()
  (with-temp-buffer
    (let ((proc (make-pipe-process :name "ba-agent-shell-test" :buffer (current-buffer)
                                   :noquery t)))
      (unwind-protect
          (progn
            (insert "tool output https://output.example/x\n"
                    "reply " (propertize "https://rendered.example"
                                         'agent-shell-markdown-url "https://rendered.example")
                    "\n"
                    "Claude> " (propertize "see https://prompt.example"
                                           'font-lock-face 'comint-highlight-input)
                    "\nClaude> ")
            (set-marker (process-mark proc) (point))
            (insert "https://typing.example")
            (ba/agent-shell-linkify (point-min) (point-max))
            (should (ba-agent-shell-test--linked-p "https://output.example/x"))
            (should (ba-agent-shell-test--linked-p "https://prompt.example"))
            (should-not (ba-agent-shell-test--linked-p "https://rendered.example"))
            (should-not (ba-agent-shell-test--linked-p "https://typing.example"))
            ;; RET opens a link even though the buffer itself isn't read-only.
            (goto-char (point-min))
            (search-forward "https://output")
            (should (eq (key-binding (kbd "RET")) #'goto-address-at-point)))
        (delete-process proc)))))

(ert-deftest ba-agent-shell-test-linkify-survives-raw-markdown-link ()
  ;; thingatpt finds no URL at the destination of `[url](url)'; the other URLs
  ;; on the line are still linked.
  (with-temp-buffer
    (insert "see [https://a.example/x](https://a.example/x) and https://b.example\n")
    (ba/agent-shell-linkify (point-min) (point-max))
    (should (ba-agent-shell-test--linked-p "https://a.example/x"))
    (should (ba-agent-shell-test--linked-p "https://b.example"))))

(ert-deftest ba-agent-shell-test-linkify-file-references ()
  (let* ((dir (ba-agent-shell-test--project "refs"))
         (file (expand-file-name "sample.txt" dir)))
    (with-temp-file file (insert "one\ntwo\nthree\nfour\n"))
    (with-temp-buffer
      (setq default-directory dir)
      (let ((proc (make-pipe-process :name "ba-agent-shell-test" :buffer (current-buffer)
                                     :noquery t)))
        (unwind-protect
            (progn
              (insert "grep: sample.txt:3:three\n"
                      "at 12:30 see missing.txt:4 or sample.txt\n"
                      "reply " (propertize "sample.txt:4"
                                           'agent-shell-markdown-url "sample.txt:4")
                      "\nClaude> ")
              (set-marker (process-mark proc) (point))
              (insert "sample.txt:2")
              (ba/agent-shell-linkify (point-min) (point-max))
              (should (ba-agent-shell-test--linked-p "sample.txt:3"))
              ;; Not files, missing files, bare paths, agent-shell's own links,
              ;; and the input being typed are all left alone.
              (should-not (ba-agent-shell-test--linked-p "12:30"))
              (should-not (ba-agent-shell-test--linked-p "missing.txt:4"))
              (should-not (ba-agent-shell-test--linked-p "sample.txt\n"))
              (should-not (ba-agent-shell-test--linked-p "sample.txt:4"))
              (should-not (ba-agent-shell-test--linked-p "sample.txt:2"))
              ;; RET opens the file at the referenced line.
              (goto-char (point-min))
              (search-forward "sample.txt:3")
              (goto-char (match-beginning 0))
              (should (eq (key-binding (kbd "RET")) #'ba/agent-shell-open-file-reference))
              (ba/agent-shell-open-file-reference)
              (should (equal (buffer-file-name (window-buffer)) file))
              (should (= (line-number-at-pos (window-point)) 3)))
          (delete-process proc)
          (when-let* ((buf (find-buffer-visiting file)))
            (kill-buffer buf)))))))

(ert-deftest ba-agent-shell-test-submit-in-input-only ()
  (with-temp-buffer
    (let ((proc (make-pipe-process :name "ba-agent-shell-test" :buffer (current-buffer)
                                   :noquery t))
          (map (make-sparse-keymap)))
      (unwind-protect
          (progn
            (insert "reply\nClaude> ")
            (set-marker (process-mark proc) (point))
            (insert "a prompt")
            (define-key map (kbd "RET") ba/agent-shell-submit-in-input)
            (use-local-map map)
            (should (eq (key-binding (kbd "RET")) #'agent-shell-submit))
            ;; Above the prompt the binding is undefined, so RET falls through.
            (goto-char (point-min))
            (should (eq (key-binding (kbd "RET")) #'newline)))
        (delete-process proc)))))

(ert-deftest ba-agent-shell-test-copy-dwim ()
  (with-temp-buffer
    (let ((proc (make-pipe-process :name "ba-agent-shell-test" :buffer (current-buffer)
                                   :noquery t))
          (called nil))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-copy-last-output)
                     (lambda () (push 'last-output called)))
                    ((symbol-function 'agent-shell-copy-source-block-at-point)
                     (lambda (&optional _pos) (push 'source-block called))))
            (insert "reply\nClaude> ")
            (set-marker (process-mark proc) (point))
            (insert "a prompt")
            (ba/agent-shell-copy-dwim)
            (goto-char (point-min))
            (ba/agent-shell-copy-dwim)
            (should (equal (nreverse called) '(last-output source-block))))
        (delete-process proc)))))

(defun ba-agent-shell-test--notification (kind text)
  "Return hook args for a session/update of KIND with content TEXT."
  `((:state . ,(list (cons :last-entry-type "user_message_chunk")))
    (:acp-notification
     . ((method . "session/update")
        (params . ((update . ((sessionUpdate . ,kind)
                              (content . ((type . "text") (text . ,text)))))))))))

(ert-deftest ba-agent-shell-test-drop-compact-summary ()
  (let ((summary (ba-agent-shell-test--notification
                  "user_message_chunk"
                  "This session is being continued from a previous conversation that ran out of context.  The summary below covers the earlier portion of the conversation.\n\nSummary:\n1. ...")))
    (should (ba/agent-shell-drop-compact-summary summary))
    (should (null (map-elt (map-elt summary :state) :last-entry-type))))
  ;; A prompt that only quotes the phrase, and agent text, are left alone.
  (let ((quoted (ba-agent-shell-test--notification
                 "user_message_chunk"
                 "Why does it say \"This session is being continued from a previous conversation\"?")))
    (should-not (ba/agent-shell-drop-compact-summary quoted))
    (should (equal (map-elt (map-elt quoted :state) :last-entry-type)
                   "user_message_chunk")))
  (should-not (ba/agent-shell-drop-compact-summary
               (ba-agent-shell-test--notification
                "agent_message_chunk"
                "This session is being continued from a previous conversation"))))

;; Turns are lists of notifications, oldest first.  agent-shell renders only
;; the last element for `last', so the turns to show must be merged into it.
(ert-deftest ba-agent-shell-test-merge-last-turns ()
  (let ((ba/agent-shell-replay-turns 2))
    (should (equal (ba/agent-shell-merge-last-turns-a '((a b) (c) (d e) (f)))
                   '((a b) (c) (d e f))))
    ;; Short sessions become one turn, so no truncation notice shows.
    (should (equal (ba/agent-shell-merge-last-turns-a '((a b) (c))) '((a b c))))
    (should (equal (ba/agent-shell-merge-last-turns-a '((a b))) '((a b))))
    (should-not (ba/agent-shell-merge-last-turns-a nil)))
  (let ((ba/agent-shell-replay-turns 1))
    (should (equal (ba/agent-shell-merge-last-turns-a '((a) (b) (c)))
                   '((a) (b) (c))))))

;; Fails if agent-shell renames the function or changes what it returns.
(ert-deftest ba-agent-shell-test-merge-last-turns-advises-pop ()
  (let ((ba/agent-shell-replay-turns 2)
        (state (list (cons :pending-restore (agent-shell--make-pending-restore)))))
    (dolist (entry '(("user_message_chunk" . "q1") ("agent_message_chunk" . "a1")
                     ("user_message_chunk" . "q2") ("agent_message_chunk" . "a2")
                     ("user_message_chunk" . "q3") ("agent_message_chunk" . "a3")))
      (agent-shell--append-restore-notification
       state (map-elt (ba-agent-shell-test--notification (car entry) (cdr entry))
                      :acp-notification)))
    (advice-add 'agent-shell--pop-pending-restore :filter-return
                #'ba/agent-shell-merge-last-turns-a)
    (unwind-protect
        (should (equal (mapcar (lambda (turn)
                                 (mapcar (lambda (n)
                                           (map-nested-elt n '(params update content text)))
                                         turn))
                               (agent-shell--pop-pending-restore state))
                       '(("q1" "a1") ("q2" "a2" "q3" "a3"))))
      (advice-remove 'agent-shell--pop-pending-restore
                     #'ba/agent-shell-merge-last-turns-a))))

;; Runs a real heartbeat whose handler is interrupted once, as by `C-g' during a
;; redraw.  Also fails if agent-shell renames the handler's constructor.
(ert-deftest ba-agent-shell-test-heartbeat-survives-quit ()
  (should (fboundp 'agent-shell--make-heartbeat-handler))
  (let ((ticks 0) (other-ticks 0) (quits 0) heartbeat other)
    (cl-letf (((symbol-function 'agent-shell--make-heartbeat-handler)
               (lambda (_shell-buffer)
                 (lambda (_value status)
                   (when (eq status 'busy)
                     (setq ticks (1+ ticks))
                     (when (= ticks 3)
                       (signal 'quit nil)))))))
      (advice-add 'agent-shell--make-heartbeat-handler :filter-return
                  #'ba/agent-shell-defer-heartbeat-quit-a)
      (unwind-protect
          (progn
            (setq heartbeat (agent-shell-heartbeat-make
                             :beats-per-second 50
                             :on-heartbeat (agent-shell--make-heartbeat-handler nil)))
            (agent-shell-heartbeat-start :heartbeat heartbeat)
            (setq other (run-at-time 0 0.02 (lambda () (setq other-ticks (1+ other-ticks)))))
            (dotimes (_ 10)
              (condition-case nil (sleep-for 0.05) (quit (setq quits (1+ quits)))))
            (should (> ticks 5))
            ;; The quit still reaches what the timer interrupted, once, and
            ;; leaves other timers running.
            (should (= quits 1))
            (should (> other-ticks 5))
            (should-not (timer--triggered other)))
        (agent-shell-heartbeat-stop :heartbeat heartbeat)
        (when other (cancel-timer other))
        (advice-remove 'agent-shell--make-heartbeat-handler
                       #'ba/agent-shell-defer-heartbeat-quit-a)))))

;;; ba-agent-shell-test.el ends here
