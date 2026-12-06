;;; ba-ghostel-test.el --- Tests for ba-ghostel -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the repository root, with the installed packages and lisp/ on
;; `load-path':
;;
;;   emacs -Q --batch \
;;     --eval '(dolist (d (directory-files "~/.emacs.d/.local/straight/build-31.1/" t "^[^.]")) (add-to-list (quote load-path) d))' \
;;     -L lisp -l test/ba-ghostel-test.el -f ert-run-tests-batch-and-exit
;;
;; Only Lisp functions are stubbed.  Stubbing a C primitive such as
;; `process-attributes' needs a native-compiled trampoline.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ba-ghostel)

(defconst ba-ghostel-test--rule (make-string 30 ?─)
  "A full-width rule like the ones around Claude Code's input box.")

(defun ba-ghostel-test--line-start (text)
  "Return the start of the first line in the current buffer that is TEXT."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (concat "^" (regexp-quote text) "$"))
    (line-beginning-position)))

(ert-deftest ba-ghostel-test-output-end-is-line-above-input-box ()
  (with-temp-buffer
    (insert "out1\nout2\n" ba-ghostel-test--rule "\n> input\n"
            ba-ghostel-test--rule "\nfooter\n")
    (should (= (ba/ghostel--claude-output-end)
               (ba-ghostel-test--line-start "out2")))))

(ert-deftest ba-ghostel-test-output-end-without-input-box-is-last-line ()
  (with-temp-buffer
    (insert "a\nb\nc\n")
    (should (= (ba/ghostel--claude-output-end)
               (ba-ghostel-test--line-start "c")))))

(ert-deftest ba-ghostel-test-scroll-falls-back-when-not-fullscreen ()
  (let (called sent)
    (cl-letf (((symbol-function 'ba/ghostel--claude-fullscreen-p) #'ignore)
              ((symbol-function 'evil-scroll-up)
               (lambda (&rest _) (interactive) (push 'evil-scroll-up called)))
              ((symbol-function 'ghostel-send-key)
               (lambda (&rest args) (push args sent))))
      (ba/evil-ghostel-scroll-up))
    (should (equal called '(evil-scroll-up)))
    (should-not sent)))

(ert-deftest ba-ghostel-test-scroll-sends-key-when-fullscreen ()
  (let (sent)
    (cl-letf (((symbol-function 'ba/ghostel--claude-fullscreen-p) #'always)
              ((symbol-function 'ghostel-send-key)
               (lambda (key mods)
                 (push (list key mods ghostel-scroll-on-input) sent))))
      (ba/evil-ghostel-goto-first-line))
    (should (equal sent '(("home" "ctrl" nil))))))

;;; ba-ghostel-test.el ends here
