;;; ba-lit-test.el --- Tests for ba-lit -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with the command in AGENTS.md, adding -l test/ba-lit-test.el.  The
;; template tests use the tree-sitter grammars that Doom installs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ba-lit)

;; Declared here too: a bare `defvar' is file-local, so without this the `let'
;; below would bind the variable lexically, where ba-lit can't see it.
(defvar lsp-clients-typescript-plugins)

(setq treesit-extra-load-path
      (list (expand-file-name "~/.emacs.d/.local/etc/tree-sitter")))

(defun ba-lit-test--face-at (code needle)
  "Return the face at the first NEEDLE in CODE, highlighted as Lit JavaScript."
  (with-temp-buffer
    (insert code)
    (js-ts-mode)
    (ba/lit-enable-embedded)
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward needle)
    (get-text-property (match-beginning 0) 'face)))

(ert-deftest ba-lit-test-merge-feature-lists ()
  (should (equal (ba/lit--merge-feature-lists '((a b) (c)) '((b x)) '((y) (c z) (w)))
                 '((a b x y) (c z) (w)))))

(ert-deftest ba-lit-test-html-template-gets-html-faces ()
  (let ((face (ba-lit-test--face-at "const t = html`<div class=\"x\"></div>`;" "div")))
    (should-not (memq 'font-lock-string-face (ensure-list face)))
    (should (memq 'font-lock-function-name-face (ensure-list face)))))

(ert-deftest ba-lit-test-css-template-gets-css-faces ()
  (let ((face (ba-lit-test--face-at "const s = css`a { color: red; }`;" "color")))
    (should-not (memq 'font-lock-string-face (ensure-list face)))
    (should (memq 'css-property (ensure-list face)))))

(ert-deftest ba-lit-test-register-ts-plugin-replaces-old-entry ()
  (let ((lsp-clients-typescript-plugins
         (vector (list :name "other" :location "/o")
                 (list :name "ts-lit-plugin" :location "/old"))))
    (cl-letf (((symbol-function 'ba/lit--ts-plugin-location) (lambda () "/npm/lib")))
      (ba/lit-register-ts-plugin))
    (should (equal lsp-clients-typescript-plugins
                   [(:name "other" :location "/o")
                    (:name "ts-lit-plugin" :location "/npm/lib")]))))

;;; ba-lit-test.el ends here
