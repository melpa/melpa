;;; fides.el --- Major mode for Fides files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pledge & Grow

;; Author: Pledge & Grow <https://github.com/pledgeandgrow>
;; Version: 0.1
;; Package-Requires: ((emacs "29"))
;; Keywords: languages, fid, fides
;; URL: https://github.com/pledgeandgrow/fid

;;; Commentary:

;; Fides is a self-hosted systems programming language: the compiler is
;; written in Fides itself and emits PE, ELF, WASM and bare-metal machine
;; code with no assembler or linker. See https://github.com/pledgeandgrow/fid
;; and docs/guides/for-ai-agents.md in that repository.
;;
;; This package provides `fides-mode' for `.fd' files. When the `fid'
;; executable is on PATH, `fid lsp' is started automatically through Eglot
;; (built into Emacs 29+), giving you completion, diagnostics, hover,
;; go-to-definition and more. Install `fid' first:
;;
;;     curl -fsSL https://fid-lang.org/install.sh | sh     ; Linux/macOS
;;     irm https://fid-lang.org/install.ps1 | iex          ; Windows
;;
;; To install this package from MELPA:
;;
;;     M-x package-install RET fides RET

;;; Code:

(defgroup fides nil
  "Support for the Fides programming language."
  :group 'languages)

(defcustom fides-lsp-program "fid"
  "Executable used to start the Fides language server."
  :type 'string
  :group 'fides)

(defcustom fides-lsp-arguments '("lsp")
  "Arguments passed to `fides-lsp-program' to start the language server."
  :type '(repeat string)
  :group 'fides)

(defcustom fides-keywords
  '("as" "async" "await" "backward" "break" "cap" "comptime" "const"
    "continue" "defer" "do" "dyn" "else" "ensure" "enum" "extern"
    "fn" "for" "gen" "given" "gpu" "grad" "guard" "handle" "if" "impl"
    "in" "include" "interrupt" "is" "kv_cache" "layer" "link" "loop"
    "match" "model" "module" "mut" "on" "parallel" "persist" "pub"
    "query" "region" "resume" "return" "sandbox" "scope" "select"
    "spawn" "state" "static" "struct" "system" "component" "try" "txn"
    "type" "unsafe" "use" "val" "var" "while" "with" "yield")
  "Fides keywords for `fides-mode' font-lock.")

(defvar fides--keyword-regexp
  (concat "\\_<\\(\\(?:" (mapconcat #'regexp-quote fides-keywords "\\|")
                        "\\)\\)\\_>")
  "Regexp matching Fides keywords.")

(defvar fides--types-regexp
  "\\_<\\(u8\\|u16\\|u32\\|u64\\|i8\\|i16\\|i32\\|i64\\|isize\\|usize\\|f32\\|f64\\|bool\\|str\\|void\\|never\\)\\_>"
  "Regexp matching Fides primitive type names.")

(defvar fides-font-lock-keywords
  `((,fides--keyword-regexp . font-lock-keyword-face)
    (,fides--types-regexp . font-lock-type-face)
    ("\\_<\\(fn\\|struct\\|enum\\|impl\\|cap\\|type\\)\\_>\\s-*\\_<\\sw+\\_>"
     (1 'font-lock-function-name-face t)))
  "Font-lock keywords for `fides-mode'.")

(define-derived-mode fides-mode prog-mode "Fides"
  "Major mode for editing Fides (.fd) files.

Fides is a self-hosted systems programming language. When `fid' is on
PATH, `fid lsp' is started automatically through Eglot."
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\s-+")
  (setq-local font-lock-defaults '(fides-font-lock-keywords))
  (fides--maybe-start-lsp))

(defun fides--maybe-start-lsp ()
  "Start the Fides language server through Eglot, if available."
  (when (and (fboundp 'eglot-ensure)
             (executable-find fides-lsp-program))
    (eglot-ensure)))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               `(fides-mode . (,fides-lsp-program ,@fides-lsp-arguments))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.fd\\'" . fides-mode))

(provide 'fides)
;;; fides.el ends here
