;;; andy-mode.el --- Major mode for the Andy programming language -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: MIT

;; Author: Andy language contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "26.1"))
;; Keywords: languages
;; URL: https://github.com/YOUR-USERNAME/andy

;;; Commentary:

;; A lightweight major mode for Andy source files.
;;
;; Features:
;; - Syntax highlighting for Andy keywords, literals, comments, functions,
;;   and configurable built-in function names.
;; - Three-space structural indentation.
;; - // line comments, handled by Emacs' normal comment commands.
;;
;; This is an editor mode, not a parser.  Its indentation is intentionally
;; conservative and is designed around the current Andy syntax.

;;; Code:

(require 'prog-mode)
(require 'cl-lib)
(require 'subr-x)

(defgroup andy nil
  "Major mode for the Andy programming language."
  :group 'languages
  :prefix "andy-")

(defcustom andy-indent-offset 3
  "Number of spaces used for each Andy indentation level."
  :type 'integer
  :group 'andy)

(defcustom andy-builtin-functions
  '("floor" "int2float" "float2int" "setSigDigits" "setFieldSize")
  "Names of Andy built-in functions highlighted as function names."
  :type '(repeat string)
  :group 'andy)

(defconst andy--keywords
  '("program" "module" "const" "int" "float" "str" "void"
    "fun" "return" "begin" "end" "read" "write" "writeNL"
    "if" "then" "else" "while" "for" "do" "break"
    "switch" "case" "default" "and" "or" "xor"))

(defconst andy--types '("int" "float" "str" "void"))

(defconst andy--font-lock-keywords
  (let ((keyword-regexp (regexp-opt andy--keywords 'words))
        (type-regexp (regexp-opt andy--types 'words)))
    `((,keyword-regexp . font-lock-keyword-face)
      (,type-regexp . font-lock-type-face)
      ("\\_<\\(true\\|false\\)\\_>" . font-lock-constant-face)
      ("\\_<fun[ \t]+\\([[:alpha:]_][[:alnum:]_]*\\)"
       1 font-lock-function-name-face)
      ("\\_<\\([[:alpha:]_][[:alnum:]_]*\\)[ \t]*("
       1 font-lock-function-call-face)
      ("\\_<[0-9]+\\(\\.[0-9]+\\)?\\_>" . font-lock-constant-face)))
  "Font-lock rules for Andy.")

(defvar andy-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; // starts a line comment; newline ends it.
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?_ "w" table)
    table)
  "Syntax table used by `andy-mode'.")

(defun andy--line-code ()
  "Return the current line without its comment or surrounding whitespace."
  (let ((start (line-beginning-position))
        (end (line-end-position)))
    (save-excursion
      (goto-char start)
      (when (re-search-forward "//" end t)
        (unless (nth 3 (syntax-ppss (match-beginning 0)))
          (setq end (match-beginning 0))))
      (string-trim (buffer-substring-no-properties start end)))))

(defun andy--line-starts-with (regexp)
  "Return non-nil if the current line's code starts with REGEXP."
  (string-match-p (concat "\\`" regexp) (andy--line-code)))

(defun andy--scan-structure (target)
  "Scan Andy block structure before TARGET and return indentation context.
The result is a list of open block records.  Each record is
(TYPE INDENT CASE-INDENT FUNCTION-BLOCK)."
  (save-excursion
    (goto-char (point-min))
    (let ((stack nil)
          (function-header nil))
      (while (< (point) target)
        (let* ((line-start (line-beginning-position))
               (code (andy--line-code))
               (indent (save-excursion
                         (back-to-indentation)
                         (current-column))))
          (cond
           ((string-match-p "\\`fun\\_>" code)
            (setq function-header indent))
           ((string-match-p "\\`begin\\_>" code)
            (push (list 'begin indent nil
                        (and function-header t))
                  stack)
            (setq function-header nil))
           ((string-match-p "\\`switch\\_>" code)
            (push (list 'switch indent nil nil) stack))
           ((string-match-p "\\`case\\_>\\|\\`default\\_>" code)
            (let ((switch (cl-find-if (lambda (entry)
                                        (eq (car entry) 'switch))
                                      stack)))
              (when switch
                (setf (nth 2 switch) indent))))
           ((string-match-p "\\`end\\_>" code)
            (when stack
              (let ((closed (pop stack)))
                (when (nth 3 closed)
                  (setq function-header nil))))))
          (forward-line 1)))
      (list stack function-header))))

(defun andy-indent-line ()
  "Indent the current line according to Andy's block structure."
  (interactive)
  (let* ((original-column (current-column))
         (at-indentation (<= original-column (save-excursion
                                               (back-to-indentation)
                                               (current-column))))
         (context (andy--scan-structure (line-beginning-position)))
         (stack (car context))
         (function-header (cadr context))
         (code (andy--line-code))
         (switch (cl-find-if (lambda (entry) (eq (car entry) 'switch))
                             stack))
         (case-indent (and switch (nth 2 switch)))
         (top (car stack))
         (desired
          (cond
           ;; A closing end aligns with the block it closes.
           ((string-match-p "\\`end\\_>" code)
            (if top (nth 1 top) 0))
           ;; case/default labels align one level inside their switch.
           ((string-match-p "\\`\\(case\\|default\\)\\_>" code)
            (if switch (+ (nth 1 switch) andy-indent-offset) 0))
           ;; Ordinary statements inside the innermost begin/end block.
           ((and top (eq (car top) 'begin))
            (+ (nth 1 top) andy-indent-offset))
           ;; Statements directly in a case are below its label.
           ((and case-indent switch)
            (+ case-indent andy-indent-offset))
           ;; Local declarations and the opening begin of a function.
           (function-header
            (+ function-header andy-indent-offset))
           (t 0))))
    (indent-line-to desired)
    (when (and (not at-indentation)
               (> original-column (current-indentation)))
      (move-to-column (+ desired (- original-column
                                     (save-excursion
                                       (back-to-indentation)
                                       (current-column))))))))

(defun andy-indent-region (start end)
  "Indent each Andy line between START and END."
  (interactive "r")
  (save-excursion
    (goto-char start)
    (beginning-of-line)
    (while (< (point) end)
      (andy-indent-line)
      (forward-line 1))))

;;;###autoload
(define-derived-mode andy-mode prog-mode "Andy"
  "Major mode for editing Andy programs."
  :syntax-table andy-mode-syntax-table
  (setq-local font-lock-defaults '(andy--font-lock-keywords))
  (when andy-builtin-functions
    (font-lock-add-keywords
     nil
     `((,(regexp-opt andy-builtin-functions 'words)
        . font-lock-builtin-face))))
  (setq-local indent-line-function #'andy-indent-line)
  (setq-local indent-region-function #'andy-indent-region)
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "//+\\s-*")
  (setq-local tab-width andy-indent-offset)
  (setq-local indent-tabs-mode nil)
  (setq-local electric-indent-chars
              (append '(?\n) electric-indent-chars)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.andy\\'" . andy-mode))

(provide 'andy-mode)

;;; andy-mode.el ends here
