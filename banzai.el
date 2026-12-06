;;; banzai.el -*- lexical-binding: t; -*-

;; Maybe we should define a pendant minor mode that binds keys

;; (defun pendant-user-go ()
;;   (interactive)
;;   (cider-interactive-eval "(dev.system/go pendant)"))

(defvar banzai-root "~/devel/banzai/banzai-polylith/"
  "Root directory of the banzai-polylith repository.")

(defun banzai--repl ()
  "Return a live banzai REPL buffer, or nil."
  (let ((root (file-truename (expand-file-name banzai-root))))
    (seq-find (lambda (buf)
                (with-current-buffer buf
                  (and (derived-mode-p 'cider-repl-mode)
                       (process-live-p (get-buffer-process buf))
                       nrepl-project-dir
                       (file-equal-p nrepl-project-dir root))))
              (buffer-list))))

(defun banzai--eval (form)
  "Eval FORM in the banzai REPL, whatever buffer this is called from.
Evaluating inside the REPL buffer avoids needing a linked sesman session."
  (if-let* ((repl (banzai--repl)))
      (with-current-buffer repl
        (cider-interactive-eval form))
    (message "No banzai REPL running (start one with `banzai-jack-in')")))

(defun banzai-system-reset ()
  (interactive)
  (banzai--eval "(dev.system/reset)"))

(defun banzai-system-stop ()
  (interactive)
  (banzai--eval "(dev.system/halt)"))

(defun banzai-system-go (systems)
  "Prompt for space-separated SYSTEMS and eval (dev.system/go :s1 :s2 ...) in CIDER."
  (interactive "sSystems: ")
  (banzai--eval
   (format "(dev.system/go %s)"
           (mapconcat (lambda (s) (if (string-prefix-p ":" s) s (concat ":" s)))
                      (split-string systems nil t)
                      " "))))

(defun auto-eval-sql-clj-on-hug-sql-edit ()
  "Evaluate sql.clj file in the same directory when editing .hug.sql files.
  Uses the REPL connection specific to the sql.clj file's project without switching
  buffers.

  Use the following to make this run on save:
  (add-hook 'after-save-hook 'auto-eval-sql-clj-on-hug-sql-edit)
  "
  (when (and (buffer-file-name)
             (string-suffix-p ".hug.sql" (buffer-file-name)))
    (let* ((hug-sql-file (buffer-file-name))
           (sql-clj-file (concat (file-name-directory hug-sql-file) "sql.clj")))
      (when (file-exists-p sql-clj-file)
        ;; (message "Found sql.clj file: %s" sql-clj-file)
        (save-window-excursion
          (save-excursion
            (let ((sql-buffer (find-file-noselect sql-clj-file)))
              (with-current-buffer sql-buffer
                ;; (message "CIDER available: %s" (featurep 'cider))
                ;; (message "CIDER connections bound: %s" (boundp
                ;;                                         'cider-connections))
                ;; (when (boundp 'cider-connections)
                ;;   (message "CIDER connections: %s" cider-connections))
                ;; (message "CIDER connected: %s" (and (fboundp 'cider-connected-p)
                ;;                                     (cider-connected-p)))
                (when (and (featurep 'cider)
                           (fboundp 'cider-connected-p)
                           (cider-connected-p))
                  (message "Evaluating %s..." sql-clj-file)
                  (cider-load-file sql-clj-file))))))))))

(defun banzai-jack-in ()
  "Start a CIDER REPL for banzai, or switch to a running one.
Jacks in from the repo's deps.edn so the aliases and nREPL parameters in
its .dir-locals.el apply.  Callable from any buffer."
  (interactive)
  (if-let* ((repl (banzai--repl)))
      (pop-to-buffer repl)
    (with-current-buffer (find-file-noselect
                          (expand-file-name "deps.edn" banzai-root))
      ;; .dir-locals.el sets this to t for clojure-mode; override it so the
      ;; REPL starts without prompting.  CIDER reads it from this buffer.
      (setq-local cider-edit-jack-in-command nil)
      (cider-jack-in-clj '()))))

(defun banzai-kill-repl ()
  "Quit the banzai CIDER REPL.  Callable from any buffer."
  (interactive)
  (if-let* ((repl (banzai--repl)))
      (progn
        (cider-quit repl)
        (message "Killed banzai REPL"))
    (message "No banzai REPL running")))

(defun banzai-setup-key-bindings ()
  "Setup key bindings for pendant."
  (interactive)
  (map! :leader
        :n "r b r" 'banzai-system-reset
        :n "r b s" 'banzai-system-stop
        :n "r b g" 'banzai-system-go
        :n "r b j" 'banzai-jack-in
        :n "r b k" 'banzai-kill-repl
        ;; :n "r p R" 'pendant-stop-and-go
        ))

;; (defun banzai-at-work-setup-key-bindings ()
;;   "Setup key bindings for pendant."
;;   (interactive)
;;   (map! :leader
;;         :n "r w r" 'banzai-at-work-reset
;;         :n "r w s" 'banzai-at-work-stop
;;         :n "r w g" 'banzai-at-work-go
;;         :n "r w R" 'banzai-at-work-stop-and-go))

(provide 'banzai)
