;;; ba-agent-shell-perf-test.el --- Tests for ba-agent-shell-perf -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the repository root, with the installed packages and lisp/ on
;; `load-path':
;;
;;   emacs -Q --batch \
;;     --eval '(dolist (d (directory-files "~/.emacs.d/.local/straight/build-31.1/" t "^[^.]")) (add-to-list (quote load-path) d))' \
;;     -L lisp -l test/ba-agent-shell-perf-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)
(require 'agent-shell-viewport)
(require 'ba-agent-shell-perf)

(defconst ba-agent-shell-perf-test--advice
  '((agent-shell-ui--insert-fragment :before ba/agent-shell-ui--note-id-a)
    (agent-shell-ui-update-text :before ba/agent-shell-ui--note-text-id-a)
    (agent-shell-viewport--initialize :after ba/agent-shell-ui--forget-ids-a)
    (agent-shell-ui-update-fragment :around ba/agent-shell-ui-update-fragment-a)
    (agent-shell-ui-delete-fragment :around ba/agent-shell-ui-delete-fragment-a)
    (agent-shell-ui--group-header-range :override ba/agent-shell-ui-group-header-range-a))
  "The advice config.el installs, as (SYMBOL HOW FUNCTION).")

(defmacro ba-agent-shell-perf-test--with-advice (&rest body)
  "Run BODY with the lookup advice installed."
  (declare (indent 0))
  `(unwind-protect
       (progn
         (pcase-dolist (`(,sym ,how ,fn) ba-agent-shell-perf-test--advice)
           (advice-add sym how fn))
         ,@body)
     (pcase-dolist (`(,sym ,_how ,fn) ba-agent-shell-perf-test--advice)
       (advice-remove sym fn))))

(defun ba-agent-shell-perf-test--update (block-id &rest props)
  "Update fragment BLOCK-ID in namespace \"ns\" from PROPS.
PROPS holds model keys, plus `:append' to append to the body."
  (agent-shell-ui-update-fragment
   (apply #'agent-shell-ui-make-fragment-model
          :namespace-id "ns" :block-id block-id
          (map-into (map-filter (lambda (k _) (not (eq k :append))) props) 'plist))
   :append (plist-get props :append)))

(defun ba-agent-shell-perf-test--layout ()
  "Return the buffer's text and each fragment span's id, kind and visibility."
  (let ((pos (point-min)) (spans nil))
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'agent-shell-ui-state nil (point-max)))
            (state (get-text-property pos 'agent-shell-ui-state)))
        (when state
          (push (list pos next (map-elt state :qualified-id) (map-elt state :kind)
                      (map-elt state :collapsed) (get-text-property pos 'invisible))
                spans))
        (setq pos next)))
    (list (buffer-substring-no-properties (point-min) (point-max)) (nreverse spans))))

(defun ba-agent-shell-perf-test--script ()
  "Render a mix of fragment operations into a new buffer; return its layout."
  (with-temp-buffer
    (agent-shell-ui-mode 1)
    (ba-agent-shell-perf-test--update "msg" :label-left "Agent" :body "hello")
    (ba-agent-shell-perf-test--update "msg" :body " world" :append t)
    (ba-agent-shell-perf-test--update "t1" :group-id "g1" :group-label "Tools"
                                      :label-left "Read" :body "file one")
    (ba-agent-shell-perf-test--update "t2" :group-id "g1" :group-label "Tools"
                                      :label-left "Grep" :body "matches")
    (ba-agent-shell-perf-test--update "t1" :label-right "done")
    (agent-shell-ui-delete-fragment :namespace-id "ns" :block-id "permission-t1")
    (goto-char (point-min))
    (search-forward "Grep")
    (agent-shell-ui-toggle-fragment)
    (ba-agent-shell-perf-test--update "t3" :group-id "g2" :group-label "More"
                                      :label-left "Edit" :body "diff")
    (ba-agent-shell-perf-test--update "t2" :body "more matches")
    (agent-shell-ui-delete-fragment :namespace-id "ns" :block-id "t1")
    (ba-agent-shell-perf-test--update "t1" :label-left "Read again" :body "file two")
    (ba-agent-shell-perf-test--update "end" :label-left "Agent" :body "bye")
    (ba-agent-shell-perf-test--layout)))

(ert-deftest ba-agent-shell-perf-test-same-rendering ()
  (let ((plain (ba-agent-shell-perf-test--script))
        (advised (ba-agent-shell-perf-test--with-advice
                   (ba-agent-shell-perf-test--script))))
    (should (string-match-p "Read again" (car plain)))
    (should (equal advised plain))))

(ert-deftest ba-agent-shell-perf-test-new-fragments-skip-search ()
  (with-temp-buffer
    (agent-shell-ui-mode 1)
    (ba-agent-shell-perf-test--with-advice
      (ba-agent-shell-perf-test--update "msg" :label-left "Agent" :body "hello")
      (cl-letf* ((back (symbol-function 'text-property-search-backward))
                 (fwd (symbol-function 'text-property-search-forward))
                 (guard (lambda (search)
                          (lambda (property &optional value predicate not-current)
                            ;; Lookups by id pass a nil VALUE and a predicate.
                            ;; One that finds nothing has scanned the buffer.
                            (or (funcall search property value predicate not-current)
                                (when (and (eq property 'agent-shell-ui-state)
                                           (not value) (functionp predicate))
                                  (error "Fragment lookup scanned the buffer for nothing"))))))
                 ((symbol-function 'text-property-search-backward) (funcall guard back))
                 ((symbol-function 'text-property-search-forward) (funcall guard fwd)))
        (ba-agent-shell-perf-test--update "t1" :group-id "g1" :group-label "Tools"
                                          :label-left "Read" :body "file")
        (agent-shell-ui-delete-fragment :namespace-id "ns" :block-id "permission-t1"))
      (should (string-match-p "Read" (buffer-string))))))

;; A shell that was open before the advice was installed.
(ert-deftest ba-agent-shell-perf-test-finds-earlier-fragments ()
  (with-temp-buffer
    (agent-shell-ui-mode 1)
    (ba-agent-shell-perf-test--update "msg" :label-left "Agent" :body "hello")
    (ba-agent-shell-perf-test--with-advice
      (save-restriction
        (narrow-to-region (point-max) (point-max))
        (ba-agent-shell-perf-test--update "new" :label-left "Agent" :body "new"))
      (ba-agent-shell-perf-test--update "msg" :body "changed")
      (should (string-match-p "changed" (buffer-string)))
      (should-not (string-match-p "hello" (buffer-string)))
      (agent-shell-ui-delete-fragment :namespace-id "ns" :block-id "msg")
      (should-not (string-match-p "changed" (buffer-string))))))

;; `agent-shell-ui-update-text' inserts entries without `--insert-fragment'.
(ert-deftest ba-agent-shell-perf-test-finds-text-entries ()
  (with-temp-buffer
    (agent-shell-ui-mode 1)
    (ba-agent-shell-perf-test--with-advice
      (ba-agent-shell-perf-test--update "msg" :body "hello")
      (agent-shell-ui-update-text :namespace-id "ns" :block-id "text" :text "typed")
      (agent-shell-ui-delete-fragment :namespace-id "ns" :block-id "text")
      (should-not (string-match-p "typed" (buffer-string))))))

;; The viewport shows a turn by inserting text the shell already rendered.
(ert-deftest ba-agent-shell-perf-test-finds-fragments-copied-to-viewport ()
  (let ((response (with-temp-buffer
                    (ba-agent-shell-perf-test--update "tool" :label-left "Read" :body "running")
                    (buffer-string))))
    (with-temp-buffer
      (ba-agent-shell-perf-test--with-advice
        (cl-letf (((symbol-function 'agent-shell-viewport--ensure-buffer) #'ignore)
                  ((symbol-function 'agent-shell-viewport--position) #'ignore)
                  ((symbol-function 'agent-shell-viewport--shell-buffer) #'ignore)
                  ((symbol-function 'agent-shell-viewport--update-header) #'ignore))
          (ba-agent-shell-perf-test--update "live" :label-left "Agent" :body "live")
          (agent-shell-viewport--initialize :prompt "p\n" :response response)
          (ba-agent-shell-perf-test--update "tool" :body "finished")))
      (should (string-match-p "finished" (buffer-string)))
      (should-not (string-match-p "running" (buffer-string))))))

(ert-deftest ba-agent-shell-perf-test-replay-gc-threshold ()
  (let ((gc-cons-threshold 800000))
    (should (= (ba/agent-shell-replay-gc-a (lambda () gc-cons-threshold))
               ba/agent-shell-replay-gc-cons-threshold))
    (should (= gc-cons-threshold 800000))))

;;; ba-agent-shell-perf-test.el ends here
