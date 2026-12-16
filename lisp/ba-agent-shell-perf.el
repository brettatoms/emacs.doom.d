;;; ba-agent-shell-perf.el --- Faster agent-shell fragment lookups -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-shell finds a fragment by scanning the buffer's `agent-shell-ui-state'
;; text property.  Looking up a fragment that doesn't exist yet scans the whole
;; buffer, and a group header lookup scans from the top.  Replaying a long
;; session does thousands of these lookups, so its cost grows with the square
;; of the session's size: a 9 MB replay blocked Emacs for 150 seconds.
;;
;; This keeps a per-buffer set of the fragment ids in the buffer, and skips the
;; lookup for an id missing from it.  New ids come through
;; `agent-shell-ui--insert-fragment' and `agent-shell-ui-update-text', or in
;; text `agent-shell-viewport--initialize' copies from the shell, after which
;; the set is gathered again.  An id in the set may since have been deleted;
;; lookups for those still search.
;;
;; It also raises the GC threshold while a resumed session replays.
;;
;; These functions advise agent-shell internals; config.el wires them up.
;; Remove them once agent-shell avoids the scans itself.

;;; Code:

(require 'agent-shell-ui)
(require 'cl-lib)
(require 'map)
(require 'text-property-search)

(defvar-local ba/agent-shell-ui--ids nil
  "Hash table keyed by the qualified ids of this buffer's fragments, or nil.
Gathered from the buffer on first use, then added to on each insertion.
An id missing here while its fragment is in the buffer would render the
fragment twice.")

(defun ba/agent-shell-ui--note-id (qualified-id)
  "Record that this buffer holds QUALIFIED-ID.
Does nothing until the ids have been gathered, which will find it."
  (when ba/agent-shell-ui--ids
    (puthash qualified-id t ba/agent-shell-ui--ids)))

(defun ba/agent-shell-ui--note-id-a (_model qualified-id &rest _)
  "Record QUALIFIED-ID as inserted in this buffer.
Before advice for `agent-shell-ui--insert-fragment'."
  (ba/agent-shell-ui--note-id qualified-id))

(cl-defun ba/agent-shell-ui--note-text-id-a (&key namespace-id block-id &allow-other-keys)
  "Record the text entry NAMESPACE-ID and BLOCK-ID name.
Before advice for `agent-shell-ui-update-text'."
  (ba/agent-shell-ui--note-id (format "%s-%s" namespace-id block-id)))

(defun ba/agent-shell-ui--forget-ids-a (&rest _)
  "Have this buffer's ids gathered again on next use.
After advice for `agent-shell-viewport--initialize', which fills the
viewport with fragments the shell already rendered."
  (setq ba/agent-shell-ui--ids nil))

(defun ba/agent-shell-ui--may-exist-p (qualified-id)
  "Return nil when this buffer has no QUALIFIED-ID fragment."
  (unless ba/agent-shell-ui--ids
    (setq ba/agent-shell-ui--ids (make-hash-table :test #'equal))
    (save-restriction
      (widen)
      (let ((pos (point-min)))
        (while pos
          (when-let* ((state (get-text-property pos 'agent-shell-ui-state)))
            (ba/agent-shell-ui--note-id (map-elt state :qualified-id)))
          (setq pos (next-single-property-change pos 'agent-shell-ui-state))))))
  (gethash qualified-id ba/agent-shell-ui--ids))

(defun ba/agent-shell-ui-update-fragment-a (fn model &rest args)
  "Call FN with MODEL and ARGS, creating the fragment outright when it's new.
Around advice for `agent-shell-ui-update-fragment': `:create-new' skips
only the search for an existing fragment, which would find nothing."
  (if (or (plist-get args :create-new)
          (ba/agent-shell-ui--may-exist-p
           (format "%s-%s" (map-elt model :namespace-id) (map-elt model :block-id))))
      (apply fn model args)
    (apply fn model :create-new t args)))

(cl-defun ba/agent-shell-ui-delete-fragment-a (fn &rest args &key namespace-id block-id &allow-other-keys)
  "Call FN with ARGS unless the fragment to delete was never inserted.
Around advice for `agent-shell-ui-delete-fragment'.  Each finished tool
call deletes its permission dialog, which a replay never shows."
  (when (ba/agent-shell-ui--may-exist-p (format "%s-%s" namespace-id block-id))
    (apply fn args)))

(defun ba/agent-shell-ui-group-header-range-a (group-qualified-id)
  "Return the range of group header GROUP-QUALIFIED-ID, or nil.
Override advice for `agent-shell-ui--group-header-range', which searches
from the top of the buffer.  The header looked up is nearly always the
newest, so search from the bottom, and skip the search for a header
never inserted."
  (cond
   ((not (ba/agent-shell-ui--may-exist-p group-qualified-id))
    nil)
   ((agent-shell-ui--cached-group-header group-qualified-id))
   (t
    (when-let* ((match (save-mark-and-excursion
                         (goto-char (point-max))
                         (text-property-search-backward
                          'agent-shell-ui-state nil
                          (lambda (_ state)
                            (and (equal (map-elt state :qualified-id) group-qualified-id)
                                 (eq (map-elt state :kind) 'group)))
                          t)))
                (range (agent-shell-ui--block-range
                        :position (prop-match-beginning match))))
      (agent-shell-ui--cache-block group-qualified-id range)
      range))))

;; A replay runs from process output rather than a command, so gcmh never
;; raises `gc-cons-threshold' for it.  At gcmh's idle 800 KB, collecting
;; over a heap holding the session's history took 12 of a replay's 21 seconds.
(defvar ba/agent-shell-replay-gc-cons-threshold (* 64 1024 1024)
  "The `gc-cons-threshold' while agent-shell replays a resumed session.")

(defun ba/agent-shell-replay-gc-a (fn &rest args)
  "Call FN with ARGS, collecting garbage less often.
Around advice for `agent-shell--render-pending-restore'."
  (let ((gc-cons-threshold (max gc-cons-threshold
                                ba/agent-shell-replay-gc-cons-threshold)))
    (apply fn args)))

(provide 'ba-agent-shell-perf)

;;; ba-agent-shell-perf.el ends here
