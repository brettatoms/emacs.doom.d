;;; ba-lit.el --- Lit web-components support for js-ts-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Highlights html`...` and css`...` tagged templates as HTML and CSS inside
;; `js-ts-mode', and registers ts-lit-plugin with lsp-mode's TypeScript
;; client for Lit-aware completion and diagnostics.
;;
;; This file has no Doom dependencies.  Hooks and wiring live in config.el.

;;; Code:

(require 'cl-lib)
(require 'treesit)

(defvar lsp-clients-typescript-plugins)

(defun ba/lit--borrow-treesit-settings (mode)
  "Return (FONT-LOCK-SETTINGS . FEATURE-LIST) borrowed from MODE.
Forces :override t on every setting so the embedded faces win over the
host language's `template_string' string face."
  (with-temp-buffer
    (delay-mode-hooks (funcall mode))
    (let ((settings
           (mapcar (lambda (s)
                     (let ((copy (copy-sequence s)))
                       (setf (nth 3 copy) t)
                       copy))
                   treesit-font-lock-settings)))
      (cons settings treesit-font-lock-feature-list))))

(defun ba/lit--merge-feature-lists (&rest feature-lists)
  "Merge `treesit-font-lock-feature-list'-shaped lists pairwise by level."
  (let ((levels (apply #'max (mapcar #'length feature-lists))))
    (cl-loop for i below levels
             collect (delete-dups
                      (apply #'append
                             (mapcar (lambda (fl) (nth i fl))
                                     feature-lists))))))

(defvar ba/lit--html-settings nil)
(defvar ba/lit--css-settings nil)

(defun ba/lit-enable-embedded ()
  "Highlight html`...` as HTML and css`...` as CSS inside `js-ts-mode'.
Captures only `string_fragment' children, so ${...} interpolations stay JS."
  (when (and (treesit-language-available-p 'html)
             (treesit-language-available-p 'css))
    (unless ba/lit--html-settings
      (setq ba/lit--html-settings (ba/lit--borrow-treesit-settings 'html-ts-mode)))
    (unless ba/lit--css-settings
      (setq ba/lit--css-settings (ba/lit--borrow-treesit-settings 'css-ts-mode)))
    ;; Tell treesit which template_string fragments are HTML / CSS.
    (setq-local
     treesit-range-settings
     (treesit-range-rules
      :embed 'html
      :host 'javascript
      '((call_expression
         function: (identifier) @_tag
         (:equal @_tag "html")
         arguments: (template_string (string_fragment) @capture)))
      :embed 'css
      :host 'javascript
      '((call_expression
         function: (identifier) @_tag
         (:equal @_tag "css")
         arguments: (template_string (string_fragment) @capture))))
     ;; Append HTML/CSS font-lock rules to the JS ones.
     treesit-font-lock-settings
     (append treesit-font-lock-settings
             (car ba/lit--html-settings)
             (car ba/lit--css-settings))
     treesit-font-lock-feature-list
     (ba/lit--merge-feature-lists
      treesit-font-lock-feature-list
      (cdr ba/lit--html-settings)
      (cdr ba/lit--css-settings)))
    ;; Make sure the embedded parsers exist for this buffer.
    (treesit-parser-create 'html)
    (treesit-parser-create 'css)
    (treesit-font-lock-recompute-features)))

;; ts-lit-plugin: Lit-aware completion, attribute / property checking,
;; and diagnostics inside the templates via tsserver.  tsserver resolves
;; the plugin via Node module resolution from :location, so we point it
;; at the global npm prefix's `lib' directory.
(defun ba/lit--ts-plugin-location ()
  (let ((prefix (string-trim
                 (shell-command-to-string "npm prefix -g 2>/dev/null"))))
    (when (and prefix (file-directory-p prefix))
      (expand-file-name "lib" prefix))))

(defun ba/lit-register-ts-plugin ()
  "Add ts-lit-plugin to `lsp-clients-typescript-plugins', replacing any old entry."
  (let ((existing (append lsp-clients-typescript-plugins nil))
        (loc (ba/lit--ts-plugin-location)))
    (setq lsp-clients-typescript-plugins
          (vconcat
           (cl-remove-if (lambda (p) (equal (plist-get p :name) "ts-lit-plugin"))
                         existing)
           (vector (list :name "ts-lit-plugin"
                         :location (or loc "")))))))

(provide 'ba-lit)

;;; ba-lit.el ends here
