;;; civet-mode.el --- Minimal major mode for Civet (.civet) files -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Civet (https://civet.dev) compiles to TypeScript/JavaScript and is mostly a
;; superset of it, with CoffeeScript-style indentation blocks and a few extra
;; operators (`:=', `.=', `->', `unless', `until', `loop', `and'/`or'/`not').
;; No Emacs mode exists for it (2026-12-04), so this one borrows js-mode's
;; syntax table, font-lock keywords and syntax-propertize (regex literals,
;; backtick template strings with ${...}), then adds Civet's own keywords.
;;
;; It derives from `prog-mode', NOT `js-mode', on purpose: a derived mode runs
;; its parent's hooks, and the Spacemacs javascript layer hangs LSP, eslint
;; and prettier off `js-mode-hook' -- all of which would misfire on Civet.
;;
;; Indentation is deliberately simple: a new line keeps the previous line's
;; indentation, one step deeper after a line ending in an opener (`=>', `->',
;; `(', `[', `{', `then', `do', `else'); TAB on an already-indented line cycles
;; through shallower stops via `indent-relative'.
;;
;; Language server: Civet's own `civet-lsp' (npm i -g
;; @danielx/civet-language-server) is registered with lsp-mode below and
;; started by `lsp-deferred' when `civet-lsp-enable' is non-nil and the
;; command is on `exec-path'.  It brings diagnostics, completion, hover,
;; go-to-definition, rename and semantic tokens (more precise highlighting
;; than the regexes here).

;;; Code:

(require 'js)

;; lsp-mode is optional; these quiet the byte-compiler when it is absent.
(defvar lsp-language-id-configuration)
(defvar lsp-semantic-tokens-enable)
(declare-function lsp-deferred "lsp-mode")
(declare-function lsp-register-client "lsp-mode")
(declare-function make-lsp-client "lsp-mode")
(declare-function lsp-stdio-connection "lsp-mode")
(declare-function lsp-activate-on "lsp-mode")

(defgroup civet nil
  "Major mode for Civet files."
  :group 'languages)

(defcustom civet-indent-offset 2
  "Indentation step for Civet blocks."
  :type 'integer
  :group 'civet)

(defcustom civet-lsp-enable t
  "When non-nil, start lsp-mode with `civet-lsp' in Civet buffers."
  :type 'boolean
  :group 'civet)

(defcustom civet-lsp-command '("civet-lsp" "--stdio")
  "Command line that starts the Civet language server over stdio."
  :type '(repeat string)
  :group 'civet)

(defconst civet--extra-keywords
  '("unless" "until" "loop" "then" "and" "or" "not" "is" "isnt"
    "when" "own" "by" "operator")
  "Civet keywords that JavaScript does not have.")

(defconst civet--font-lock-extra
  `(;; Civet-only keywords.
    (,(regexp-opt civet--extra-keywords 'symbols) . font-lock-keyword-face)
    ;; name := value / name .= value  -- const / let declarations.
    ("^\\s-*\\(?:export\\s-+\\)?\\([[:alpha:]_$][[:alnum:]_$]*\\)\\s-*[:.]=[^=]"
     1 font-lock-variable-name-face)
    ;; name := (args) => / name := => -- function definitions.
    ("^\\s-*\\(?:export\\s-+\\)?\\([[:alpha:]_$][[:alnum:]_$]*\\)\\s-*:=\\s-*\\(?:async\\s-+\\)?\\(?:([^)\n]*)\\s-*\\)?[=-]>"
     1 font-lock-function-name-face t)
    ;; Arrows and declaration operators.
    ("\\(?:[:.]=\\|[=-]>\\)" . font-lock-builtin-face))
  "Font-lock rules added on top of js-mode's.")

(defun civet--opener-line-p ()
  "Return non-nil if the previous non-blank line opens a block."
  (save-excursion
    (forward-line -1)
    (while (and (not (bobp)) (looking-at-p "^\\s-*$"))
      (forward-line -1))
    ;; Ignore a trailing // comment when deciding.
    (if (re-search-forward "\\s-//" (line-end-position) t)
        (goto-char (match-beginning 0))
      (end-of-line))
    (skip-chars-backward " \t")
    (looking-back "\\(?:[=-]>\\|[([{]\\|\\_<\\(?:then\\|do\\|else\\)\\)"
                  (line-beginning-position))))

(defun civet--previous-indentation ()
  "Indentation of the previous non-blank line, or 0."
  (save-excursion
    (forward-line -1)
    (while (and (not (bobp)) (looking-at-p "^\\s-*$"))
      (forward-line -1))
    (current-indentation)))

(defun civet-indent-line ()
  "Indent like the previous line, deeper after an opener.
When the line is already at that column, cycle with `indent-relative'."
  (interactive)
  (let* ((target (+ (civet--previous-indentation)
                    (if (civet--opener-line-p) civet-indent-offset 0)))
         (offset (- (current-column) (current-indentation))))
    (if (and (eq last-command this-command) (= (current-indentation) target))
        (indent-line-to (max 0 (- (current-indentation) civet-indent-offset)))
      (indent-line-to target))
    (when (> offset 0) (forward-char offset))))

;;;###autoload
(define-derived-mode civet-mode prog-mode "Civet"
  "Major mode for editing Civet, highlighted with js-mode's rules plus Civet's."
  :syntax-table js-mode-syntax-table
  (setq-local font-lock-defaults
              (list (append js--font-lock-keywords-2 civet--font-lock-extra)))
  (setq-local syntax-propertize-function #'js-syntax-propertize)
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\(?://+\\|/\\*+\\)\\s *")
  (setq-local indent-line-function #'civet-indent-line)
  (setq-local indent-tabs-mode nil)
  (setq-local tab-width civet-indent-offset)
  (setq-local electric-indent-inhibit t)
  (when (and civet-lsp-enable
             (fboundp 'lsp-deferred)
             (executable-find (car civet-lsp-command)))
    ;; The server's semantic tokens understand Civet; the regexes above are
    ;; only a fallback.  Buffer-local, so other languages are unaffected.
    (setq-local lsp-semantic-tokens-enable t)
    (lsp-deferred)))

(with-eval-after-load 'lsp-mode
  (add-to-list 'lsp-language-id-configuration '(civet-mode . "civet"))
  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-stdio-connection (lambda () civet-lsp-command))
    :activation-fn (lsp-activate-on "civet")
    :major-modes '(civet-mode)
    :server-id 'civet-ls)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.civet\\'" . civet-mode))

(provide 'civet-mode)
;;; civet-mode.el ends here
