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

;;; Code:

(require 'js)

(defgroup civet nil
  "Major mode for Civet files."
  :group 'languages)

(defcustom civet-indent-offset 2
  "Indentation step for Civet blocks."
  :type 'integer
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
  (setq-local electric-indent-inhibit t))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.civet\\'" . civet-mode))

(provide 'civet-mode)
;;; civet-mode.el ends here
