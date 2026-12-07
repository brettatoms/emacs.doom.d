;;; ba-agent-shell-suggest.el --- Prompt suggestions for agent-shell -*- lexical-binding: t; -*-

;;; Commentary:

;; Shows Claude Code's prediction of your next prompt as dimmed text at an
;; empty agent-shell prompt, and inserts it on TAB, as the Claude Code CLI
;; does.
;;
;; claude-agent-acp sends the prediction as an ACP
;; `prompt_suggestions_update', but only to a client whose `initialize'
;; request declares `session.promptSuggestions'.  agent-shell declares no
;; such capability and has no option for it, so
;; `ba/agent-shell-suggest-add-capability' adds it as advice on
;; `acp-make-initialize-request'.  A prediction costs one request per turn;
;; with `ba/agent-shell-prompt-suggestions' nil, none is asked for.
;;
;; This file has no Doom dependencies.  The advice and the TAB binding are
;; wired up in config.el.

;;; Code:

(require 'map)
(require 'seq)

(declare-function agent-shell-next-item "agent-shell")

(defgroup ba-agent-shell-suggest nil
  "Prompt suggestions for agent-shell."
  :group 'ba)

(defcustom ba/agent-shell-prompt-suggestions t
  "Whether to ask the agent for next-prompt suggestions.
Each suggestion costs one extra request per turn.  Takes effect for
shells started after it changes."
  :type 'boolean
  :group 'ba-agent-shell-suggest)

(defface ba/agent-shell-suggestion '((t :inherit shadow))
  "Face for a suggested prompt shown at an empty agent-shell prompt."
  :group 'ba-agent-shell-suggest)

(defvar-local ba/agent-shell-suggest--text nil
  "This shell's suggested prompt, or nil.")

(defvar-local ba/agent-shell-suggest--start nil
  "Marker at the input start the suggestion was made for.
It follows output inserted above the prompt as the process mark does, so
a mismatch with the process mark means the prompt was submitted.")

(defvar-local ba/agent-shell-suggest--overlay nil
  "Overlay showing this shell's suggested prompt, or nil.")

(defun ba/agent-shell-suggest-add-capability (request)
  "Return the ACP initialize REQUEST declaring `session.promptSuggestions'.
Meant as `:filter-return' advice on `acp-make-initialize-request'.  The
empty object, which `json-serialize' writes for nil, is the capability's
valid form; the agent ignores any other value."
  (if-let* ((ba/agent-shell-prompt-suggestions)
            (params (map-elt request :params))
            (capabilities (assq 'clientCapabilities params)))
      (let ((session (assq 'session (cdr capabilities))))
        (if session
            (setcdr session (cons '(promptSuggestions . nil) (cdr session)))
          (setcdr capabilities
                  (append (cdr capabilities) (list '(session (promptSuggestions . nil))))))
        request)
    request))

(defun ba/agent-shell-suggest--input-start ()
  "Return where the input begins in the current shell: its process mark."
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (marker-position (process-mark proc))))

(defun ba/agent-shell-suggest--input-empty-p ()
  "Return non-nil when nothing has been typed at the current shell's prompt."
  (when-let* ((start (ba/agent-shell-suggest--input-start)))
    (= start (point-max))))

(defun ba/agent-shell-suggest--hide ()
  "Remove the overlay showing the current shell's suggestion, keeping the text."
  (when ba/agent-shell-suggest--overlay
    (delete-overlay ba/agent-shell-suggest--overlay)
    (setq ba/agent-shell-suggest--overlay nil)))

(defun ba/agent-shell-suggest--clear ()
  "Forget the current shell's suggested prompt."
  (ba/agent-shell-suggest--hide)
  (when ba/agent-shell-suggest--start
    (set-marker ba/agent-shell-suggest--start nil))
  (setq ba/agent-shell-suggest--text nil
        ba/agent-shell-suggest--start nil)
  (remove-hook 'after-change-functions #'ba/agent-shell-suggest--after-change t))

(defun ba/agent-shell-suggest--update ()
  "Show the stored suggestion while the input is empty, hide it otherwise.
Forget it once the prompt it was made for has been submitted."
  (let ((start (ba/agent-shell-suggest--input-start)))
    (cond
     ((not (and start ba/agent-shell-suggest--text
                (eql start (marker-position ba/agent-shell-suggest--start))))
      (ba/agent-shell-suggest--clear))
     ((not (ba/agent-shell-suggest--input-empty-p))
      (ba/agent-shell-suggest--hide))
     ((not ba/agent-shell-suggest--overlay)
      (let ((overlay (make-overlay start start nil t nil))
            (ghost (propertize ba/agent-shell-suggest--text
                               'face 'ba/agent-shell-suggestion)))
        ;; Keep the cursor before the ghost text, as completion-preview does.
        (add-text-properties 0 1 '(cursor 1) ghost)
        (overlay-put overlay 'after-string ghost)
        (setq ba/agent-shell-suggest--overlay overlay))))))

(defun ba/agent-shell-suggest--after-change (_beg _end _length)
  "Update the suggestion's display after a change to the buffer."
  (ba/agent-shell-suggest--update))

(defun ba/agent-shell-suggest--show (text)
  "Store TEXT as the current shell's suggested prompt.
It shows while the input is empty."
  (ba/agent-shell-suggest--clear)
  (when-let* ((start (ba/agent-shell-suggest--input-start)))
    (setq ba/agent-shell-suggest--text text
          ba/agent-shell-suggest--start (copy-marker start))
    (add-hook 'after-change-functions #'ba/agent-shell-suggest--after-change nil t)
    (ba/agent-shell-suggest--update)))

(defun ba/agent-shell-suggest--text (update)
  "Return the first suggestion's text in UPDATE, or nil when it suggests none."
  (when-let* ((suggestions (map-elt update 'suggestions))
              ((not (seq-empty-p suggestions)))
              (suggestion (seq-first suggestions)))
    (mapconcat (lambda (block) (or (map-elt block 'text) ""))
               (map-elt suggestion 'prompt) "")))

(defun ba/agent-shell-suggest--handle (event)
  "Show the suggestion in EVENT's notification; return non-nil if it had one.
EVENT is what agent-shell passes an agent config's `:notification-handler'."
  (let* ((notification (map-elt event :acp-notification))
         (update (map-nested-elt notification '(params update))))
    (when (and (equal (map-elt notification 'method) "session/update")
               (equal (map-elt update 'sessionUpdate) "prompt_suggestions_update"))
      (when-let* ((buffer (map-nested-elt event '(:state :buffer)))
                  ((buffer-live-p buffer)))
        (with-current-buffer buffer
          (let ((text (ba/agent-shell-suggest--text update)))
            (if (and text (not (string-blank-p text)))
                (ba/agent-shell-suggest--show text)
              (ba/agent-shell-suggest--clear)))))
      t)))

(defun ba/agent-shell-suggest-wrap-config (config)
  "Return agent CONFIG with suggestions handled before its own handler.
Meant as `:filter-return' advice on an agent config maker."
  (let ((original (map-elt config :notification-handler)))
    (map-insert config :notification-handler
                (lambda (event)
                  (or (ba/agent-shell-suggest--handle event)
                      (and (functionp original) (funcall original event)))))))

(defun ba/agent-shell-accept-suggestion-or-next-item ()
  "Insert the suggested prompt, or run `agent-shell-next-item' when none shows."
  (interactive)
  (if-let* ((overlay ba/agent-shell-suggest--overlay)
            ((overlay-buffer overlay))
            ((ba/agent-shell-suggest--input-empty-p))
            ;; Elsewhere in the transcript, TAB keeps navigating.
            ((>= (point) (ba/agent-shell-suggest--input-start)))
            (text (substring-no-properties (overlay-get overlay 'after-string))))
      (progn
        (goto-char (point-max))
        (insert text))
    (call-interactively #'agent-shell-next-item)))

(provide 'ba-agent-shell-suggest)

;;; ba-agent-shell-suggest.el ends here
