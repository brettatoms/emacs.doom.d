;;; ba-agent-shell-suggest-test.el --- Tests for ba-agent-shell-suggest -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with the command in AGENTS.md, adding
;; -l test/ba-agent-shell-suggest-test.el.  The input start, which is the
;; shell process's mark in a real shell, is stubbed so no process is needed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'acp)
(require 'ba-agent-shell-suggest)

(defun ba-suggest-test--notification (&rest texts)
  "Return a session/update notification suggesting TEXTS, as acp.el parses it."
  `((method . "session/update")
    (params . ((update . ((sessionUpdate . "prompt_suggestions_update")
                          (suggestions
                           . ,(vconcat
                               (mapcar (lambda (text)
                                         `((prompt . [((type . "text") (text . ,text))])))
                                       texts)))))))))

(defmacro ba-suggest-test--in-shell (&rest body)
  "Run BODY in a buffer that looks like a shell whose input starts after the prompt."
  (declare (indent 0))
  `(with-temp-buffer
     (insert "earlier output\nClaude> ")
     (let ((input-start (copy-marker (point-max))))
       (cl-letf (((symbol-function 'ba/agent-shell-suggest--input-start)
                  (lambda () (marker-position input-start))))
         ,@body))))

(defun ba-suggest-test--handle (notification)
  "Pass NOTIFICATION to the handler as agent-shell would, for this buffer."
  (ba/agent-shell-suggest--handle
   `((:state . ((:buffer . ,(current-buffer))))
     (:acp-notification . ,notification))))

(defun ba-suggest-test--shown ()
  "Return the suggestion text the current buffer displays, or nil."
  (and (overlayp ba/agent-shell-suggest--overlay)
       (overlay-buffer ba/agent-shell-suggest--overlay)
       (substring-no-properties
        (overlay-get ba/agent-shell-suggest--overlay 'after-string))))

;;; Capability

(ert-deftest ba-suggest-test-capability-added-to-initialize ()
  (let ((ba/agent-shell-prompt-suggestions t))
    (should (string-match-p
             "\"session\":{\"promptSuggestions\":{}}"
             (json-serialize
              (map-elt (ba/agent-shell-suggest-add-capability
                        (acp-make-initialize-request :protocol-version 1))
                       :params))))))

(ert-deftest ba-suggest-test-capability-not-added-when-switched-off ()
  (let ((ba/agent-shell-prompt-suggestions nil)
        (request (acp-make-initialize-request :protocol-version 1)))
    (should (equal (ba/agent-shell-suggest-add-capability (copy-tree request)) request))))

;;; Receiving and showing

(ert-deftest ba-suggest-test-suggestion-is-shown ()
  (ba-suggest-test--in-shell
    (should (ba-suggest-test--handle (ba-suggest-test--notification "run the tests")))
    (should (equal (ba-suggest-test--shown) "run the tests"))
    (should (equal (buffer-string) "earlier output\nClaude> "))))

(ert-deftest ba-suggest-test-empty-list-clears-suggestion ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (should (ba-suggest-test--handle (ba-suggest-test--notification)))
    (should-not (ba-suggest-test--shown))))

(ert-deftest ba-suggest-test-other-notifications-are-not-handled ()
  (ba-suggest-test--in-shell
    (should-not (ba-suggest-test--handle
                 '((method . "session/update")
                   (params . ((update . ((sessionUpdate . "agent_message_chunk"))))))))
    (should-not (ba-suggest-test--shown))))

(ert-deftest ba-suggest-test-typing-clears-suggestion ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (goto-char (point-max))
    (insert "x")
    (should-not (ba-suggest-test--shown))))

(ert-deftest ba-suggest-test-emptying-input-reshows-suggestion ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (goto-char (point-max))
    (insert "xy")
    (delete-region (ba/agent-shell-suggest--input-start) (point-max))
    (should (equal (ba-suggest-test--shown) "run the tests"))))

(ert-deftest ba-suggest-test-submitting-forgets-suggestion ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (goto-char (point-max))
    (insert "do something else\n")
    ;; Submitting moves the process mark to the end of the input.
    (set-marker input-start (point-max))
    (insert-before-markers "response\nClaude> ")
    (should-not (ba-suggest-test--shown))
    (insert "x")
    (delete-region (ba/agent-shell-suggest--input-start) (point-max))
    (should-not (ba-suggest-test--shown))))

(ert-deftest ba-suggest-test-output-above-prompt-keeps-suggestion ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (goto-char (point-min))
    (insert "more output\n")
    (should (equal (ba-suggest-test--shown) "run the tests"))))

;;; Accepting

(ert-deftest ba-suggest-test-tab-accepts-suggestion ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (ba/agent-shell-accept-suggestion-or-next-item)
    (should (equal (buffer-string) "earlier output\nClaude> run the tests"))
    (should (= (point) (point-max)))
    (should-not (ba-suggest-test--shown))))

(ert-deftest ba-suggest-test-deleting-accepted-suggestion-reshows-it ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (ba/agent-shell-accept-suggestion-or-next-item)
    (delete-region (ba/agent-shell-suggest--input-start) (point-max))
    (should (equal (ba-suggest-test--shown) "run the tests"))
    (ba/agent-shell-accept-suggestion-or-next-item)
    (should (equal (buffer-string) "earlier output\nClaude> run the tests"))))

(ert-deftest ba-suggest-test-tab-above-prompt-navigates ()
  (ba-suggest-test--in-shell
    (ba-suggest-test--handle (ba-suggest-test--notification "run the tests"))
    (goto-char (point-min))
    (let (called)
      (cl-letf (((symbol-function 'agent-shell-next-item)
                 (lambda (&rest _) (interactive) (setq called t))))
        (ba/agent-shell-accept-suggestion-or-next-item))
      (should called)
      (should (equal (buffer-string) "earlier output\nClaude> "))
      (should (equal (ba-suggest-test--shown) "run the tests")))))

(ert-deftest ba-suggest-test-tab-falls-through-without-suggestion ()
  (ba-suggest-test--in-shell
    (let (called)
      (cl-letf (((symbol-function 'agent-shell-next-item)
                 (lambda (&rest _) (interactive) (setq called t))))
        (ba/agent-shell-accept-suggestion-or-next-item))
      (should called))))

;;; Chaining the agent config's handler

(ert-deftest ba-suggest-test-wrapped-config-chains-original-handler ()
  (let* ((seen nil)
         (config (ba/agent-shell-suggest-wrap-config
                  `((:identifier . claude-code)
                    (:notification-handler . ,(lambda (_event) (setq seen t) 'original)))))
         (handler (map-elt config :notification-handler)))
    (ba-suggest-test--in-shell
      (should (eq (funcall handler `((:state . ((:buffer . ,(current-buffer))))
                                     (:acp-notification . ((method . "other")))))
                  'original))
      (should seen)
      (setq seen nil)
      (should (funcall handler `((:state . ((:buffer . ,(current-buffer))))
                                 (:acp-notification . ,(ba-suggest-test--notification "x")))))
      (should-not seen))))

;;; ba-agent-shell-suggest-test.el ends here
