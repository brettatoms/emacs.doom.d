;;; ba-test.el --- Tests for ba -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with the command in AGENTS.md, adding -l test/ba-test.el.  The
;; packages these functions work with (corfu, yasnippet, evil, zoxide,
;; orderless, ultra-scroll) aren't loaded: their functions are stubbed and
;; their variables declared here, as they would be by the real packages.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ba)

;; Special here, as the real packages make them.  `ba' must bind them
;; dynamically even though those packages aren't loaded when it is.
(defvar orderless-matching-styles '(orderless-literal))
(defvar ultra-scroll--scroll-conservatively-orig 5)
(defvar corfu--index -1)

;;; ba/flymake-allowed-p

(ert-deftest ba-test-flymake-allowed-in-file-buffer ()
  (with-temp-buffer
    (setq buffer-file-name "/tmp/x.el")
    (should (ba/flymake-allowed-p))))

(ert-deftest ba-test-flymake-blocked-in-untrusted-fileless-buffer ()
  (with-temp-buffer
    (let ((trusted-content nil))
      (should-not (ba/flymake-allowed-p))
      (should-not (ba/flymake-allowed-p 1)))))

(ert-deftest ba-test-flymake-allowed-when-trusted ()
  (with-temp-buffer
    (let ((trusted-content :all))
      (should (ba/flymake-allowed-p)))))

(ert-deftest ba-test-flymake-disabling-always-allowed ()
  (with-temp-buffer
    (let ((trusted-content nil))
      (should (ba/flymake-allowed-p -1))
      (setq-local flymake-mode t)
      (should (ba/flymake-allowed-p 'toggle)))))

;;; ba/consult-dir-flex-a

(ert-deftest ba-test-consult-dir-flex-adds-flex-for-the-call ()
  (should (equal (ba/consult-dir-flex-a (lambda () orderless-matching-styles))
                 '(orderless-flex orderless-literal)))
  (should (equal orderless-matching-styles '(orderless-literal))))

;;; ba/zoxide-add-local

(ert-deftest ba-test-zoxide-adds-local-directories ()
  (let (added)
    (cl-letf (((symbol-function 'zoxide-add) (lambda (&rest _) (setq added t))))
      (let ((default-directory "/tmp/"))
        (ba/zoxide-add-local)))
    (should added)))

(ert-deftest ba-test-zoxide-skips-remote-directories ()
  (let (added)
    (cl-letf (((symbol-function 'zoxide-add) (lambda (&rest _) (setq added t))))
      (let ((default-directory "/ssh:example.invalid:/tmp/"))
        (ba/zoxide-add-local)))
    (should-not added)))

;;; ba/ultra-scroll-guard-restore-a

(ert-deftest ba-test-ultra-scroll-guard-skips-restore-with-local-value ()
  (with-temp-buffer
    (setq-local scroll-conservatively 101)
    (should-not (ba/ultra-scroll-guard-restore-a
                 (lambda (_win) ultra-scroll--scroll-conservatively-orig) nil))))

(ert-deftest ba-test-ultra-scroll-guard-keeps-restore-without-local-value ()
  (with-temp-buffer
    (should (equal (ba/ultra-scroll-guard-restore-a
                    (lambda (_win) ultra-scroll--scroll-conservatively-orig) nil)
                   5))))

;;; ba/insert-escape

(defmacro ba-test--with-escape-stubs (&rest body)
  "Run BODY with corfu, yasnippet and evil stubbed, recording calls in `calls'."
  (declare (indent 0))
  `(let (calls)
     (cl-letf (((symbol-function 'corfu-quit) (lambda () (push 'corfu-quit calls)))
               ((symbol-function 'evil-escape) (lambda () (push 'evil-escape calls)))
               ((symbol-function 'yas-active-snippets) (lambda () nil)))
       ,@body)
     (nreverse calls)))

(ert-deftest ba-test-insert-escape-leaves-insert-state ()
  (should (equal (ba-test--with-escape-stubs
                   (let ((completion-in-region-mode nil))
                     (ba/insert-escape)))
                 '(evil-escape))))

(ert-deftest ba-test-insert-escape-only-closes-navigated-popup ()
  (should (equal (ba-test--with-escape-stubs
                   (let ((completion-in-region-mode t) (corfu--index 0))
                     (ba/insert-escape)))
                 '(corfu-quit))))

(ert-deftest ba-test-insert-escape-closes-popup-and-leaves ()
  (should (equal (ba-test--with-escape-stubs
                   (let ((completion-in-region-mode t) (corfu--index -1))
                     (ba/insert-escape)))
                 '(corfu-quit evil-escape))))

;;; ba/switch-to-coding-agent-session

(ert-deftest ba-test-switcher-works-before-ghostel-loads ()
  ;; Before ghostel loads, `ghostel--pid' has no value anywhere.  Other test
  ;; files load ghostel, so recreate that state for this test and restore it.
  ;; With nothing to switch to, the command returns what `message' shows.
  (let* ((was-bound (boundp 'ghostel--pid))
         (old (and was-bound (default-value 'ghostel--pid)))
         result)
    (unwind-protect
        (progn
          (makunbound 'ghostel--pid)
          (cl-letf (((symbol-function 'ba/coding-agent--terminal-pids)
                     (lambda () (make-hash-table)))
                    ((symbol-function 'agent-shell-buffers) (lambda () nil)))
            (setq result (ba/switch-to-coding-agent-session))))
      (when was-bound (set-default 'ghostel--pid old)))
    (should (equal result "No coding agent sessions running"))))

;;; ba-test.el ends here
