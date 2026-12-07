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

;;; ba/agent-shell-line-context

(defun ba-agent-shell-test--context-on (content)
  "Return what `agent-shell--context' gives on a line holding CONTENT."
  (with-temp-buffer
    (insert content)
    (goto-char (point-min))
    (let ((agent-shell-context-sources '(files region error ba/agent-shell-line-context)))
      (agent-shell--context))))

(ert-deftest ba-agent-shell-test-line-context-skips-blank-lines ()
  ;; agent-shell skips a source that isn't a function, which would pass this
  ;; test without running anything.
  (should (fboundp 'ba/agent-shell-line-context))
  (should-not (ba-agent-shell-test--context-on ""))
  (should-not (ba-agent-shell-test--context-on "   \t")))

(ert-deftest ba-agent-shell-test-line-context-keeps-text-lines ()
  (should (equal (ba-agent-shell-test--context-on "hello world") "hello world")))

(ert-deftest ba-agent-shell-test-line-context-skips-blank-line-in-file ()
  ;; agent-shell's own helper returns a file reference here, even though the
  ;; line is empty.
  (let ((file (make-temp-file "ba-line-context" nil ".txt" "one\n\nthree\n")))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (unwind-protect
              (progn
                (goto-char (point-min))
                (forward-line 1)
                (should-not (ba/agent-shell-line-context nil)))
            (kill-buffer)))
      (delete-file file))))

;;; ba/agent-shell-title-buffer-name-h

(defun ba-agent-shell-test--titled-shell (dir)
  "Return a fake Claude shell in DIR with the title hook installed."
  (with-current-buffer (generate-new-buffer "Claude Agent @ proj")
    (setq major-mode 'agent-shell-mode)
    (setq default-directory dir)
    (setq-local agent-shell--state
                (agent-shell--make-state :agent-config '((:buffer-name . "Claude"))
                                         :buffer (current-buffer)))
    (ba/agent-shell-title-buffer-name-h)
    (current-buffer)))

(ert-deftest ba-agent-shell-test-title-renames-buffer ()
  (let ((shell (ba-agent-shell-test--titled-shell
                (ba-agent-shell-test--project "proj"))))
    (unwind-protect
        (with-current-buffer shell
          (agent-shell--set-session-title "FWA CSV Export")
          (should (equal (buffer-name) "Claude Agent @ proj: FWA CSV Export"))
          ;; A later title replaces the earlier one rather than appending.
          (agent-shell--set-session-title "Contacts table")
          (should (equal (buffer-name) "Claude Agent @ proj: Contacts table")))
      (kill-buffer shell))))

(ert-deftest ba-agent-shell-test-title-uses-first-line-truncated ()
  (let ((shell (ba-agent-shell-test--titled-shell
                (ba-agent-shell-test--project "proj"))))
    (unwind-protect
        (with-current-buffer shell
          (agent-shell--set-session-title
           (concat "  " (make-string 60 ?x) "\nsecond line"))
          (should (equal (buffer-name)
                         (concat "Claude Agent @ proj: "
                                 (truncate-string-to-width
                                  (make-string 60 ?x) 50 nil nil t)))))
      (kill-buffer shell))))

(ert-deftest ba-agent-shell-test-same-title-shells-get-unique-names ()
  (let* ((dir (ba-agent-shell-test--project "proj"))
         (a (ba-agent-shell-test--titled-shell dir))
         (b (ba-agent-shell-test--titled-shell dir)))
    (unwind-protect
        (progn
          (with-current-buffer a (agent-shell--set-session-title "Same"))
          (with-current-buffer b (agent-shell--set-session-title "Same"))
          (should (equal (buffer-name a) "Claude Agent @ proj: Same"))
          (should (equal (buffer-name b) "Claude Agent @ proj: Same<2>")))
      (kill-buffer a)
      (kill-buffer b))))

;;; ba-agent-shell-test.el ends here
