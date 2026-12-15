;;; 9s-core-mode.el --- Major mode for 9s/core  -*- lexical-binding: t; -*-

;;; Commentary:

;; 9s/core is the graded systems level of the 9s language family.  Its
;; source files have the extension .9score.  This mode gives font lock,
;; indentation and an imenu index.  The vocabulary below comes from
;; docs/reference.md and the stage-1 compiler (bootstrap/) of the 9s
;; project.

;;; Code:

(require '9s-mode-common)

;;;; The mode

;;;###autoload
(define-derived-mode 9s-core-mode prog-mode "9s/core"
  "Major mode to edit 9s/core source code.

\\{9s-core-mode-map}"
  (9s-mode-common-setup (9s-core-language)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.9score\\'" . 9s-core-mode))

;;;; The vocabulary

(defconst 9s-core-special-forms
  '("module" "provide" "provide-all" "require" "import" "foreign"
    ":" "define" "define-syntax" "syntax-rules" "data" "destructor"
    "if" "let" "seq" "match" "lambda" "loop" "tail"
    "letregion" "letregion-shared" "spawn" "receive" "kernel-host"
    "All" "->" "@" "ann" "effect" "mult" "quote" "quote-syntax")
  "The special forms of 9s/core.")

(defconst 9s-core-primitives
  '(;; Cells and regions.
    "new" "get" "set"
    ;; Arithmetic, comparison and bit operations.
    "+" "-" "*" "/" "=" "!=" "<" "<=" ">" ">=" "wrap+" "wrap-" "wrap*"
    "remainder" "and" "or" "not" "bitwise-and" "bitwise-or" "bitwise-xor"
    "bitwise-not" "shift-left" "shift-right"
    ;; Conversions and floats.
    "convert" "wrap-convert" "float-sign" "float-mantissa" "float-exponent"
    "float-abs" "float-min" "float-max" "float-nan?" "float-finite?"
    "float-infinite?" "sqrt" "floor" "ceiling" "round" "truncate"
    ;; Byte strings and builders.
    "bytes-length" "bytes-ref" "make-builder" "builder-set!"
    "builder-length" "freeze"
    ;; Arrays, vectors and SIMD vectors.
    "make-array" "array-ref" "array-set!" "array-length"
    "make-vector" "vector-ref" "vector-set!" "vector-length"
    "vec-splat" "vec-insert" "vec-extract" "vec-select" "vec-any" "vec-all"
    ;; Input, output and the runtime.
    "io-status" "read-file" "try-read-file" "write-file" "try-write-file"
    "append-file" "open-file" "close-file" "handle-read-all" "handle-write"
    "read-line" "read-stdin" "write-stdout" "write-stderr" "file-size"
    "file-mtime" "env-var" "arg" "arg-bytes" "argc" "exit" "trap"
    "clock-monotonic" "clock-realtime" "proc-spawn" "proc-wait"
    "tcp-listen" "tcp-accept" "tcp-connect" "sock-send" "sock-recv"
    "poll-wait" "thread-join" "thread-yield" "declassify")
  "The primitive operations of 9s/core.")

(defconst 9s-core-constants
  '("true" "false"
    ;; Effects.
    "Io" "Mem" "Block" "Par" "Send"
    ;; Multiplicity grades.
    "Zero" "One" "Affine" "Omega"
    ;; Security labels.
    "Public" "Secret")
  "The reserved constant names of 9s/core.")

(defconst 9s-core-definition-font-lock
  `((,(concat (9s-mode-common-head-regexp "define") "\\s-+(\\s-*"
              9s-mode-common-symbol-group-regexp)
     (2 font-lock-function-name-face))
    (,(concat (9s-mode-common-head-regexp "define-syntax\\|:") "\\s-+"
              9s-mode-common-symbol-group-regexp)
     (2 font-lock-function-name-face))
    (,(concat (9s-mode-common-head-regexp "data") "\\s-+(\\s-*"
              9s-mode-common-symbol-group-regexp)
     (2 font-lock-type-face))
    ;; A keyword argument, for example :when or a field label.
    (,(concat "\\_<:" 9s-mode-common-symbol-regexp) . font-lock-builtin-face))
  "The font-lock entries that are special to 9s/core.")

(defconst 9s-core-fallback-font-lock
  '(("\\_<[A-Z]\\(?:\\sw\\|\\s_\\)*\\_>" . font-lock-type-face))
  "The font-lock entries of 9s/core that run after the shared entries.
Capitalized names are types and constructors.  The reserved constants
and the special forms set their faces first.")

(defconst 9s-core-indentation
  '(("module" . 0)
    ("All" . 9s-core--indent-quantifier)
    ("define" . defun)
    ("define-syntax" . 1)
    ("syntax-rules" . 1)
    ("data" . 1)
    ("lambda" . 1)
    ("let" . 1)
    ("letregion" . 1)
    ("letregion-shared" . 1)
    ("loop" . 2)
    ("match" . 1)
    ("receive" . 1)
    ("kernel-host" . 1))
  "The indentation methods of the 9s/core forms.
A form that is not in this list aligns its arguments, as `if' and
`seq' do.")

(defun 9s-core--indent-quantifier (state _indent-point _normal-indent)
  "Return the indentation of a line in an `All' form.
The project layout puts the body one column after the opening
parenthesis, under the name `All'.  STATE is the `parse-partial-sexp'
state at the line."
  (save-excursion
    (goto-char (elt state 1))
    (1+ (current-column))))

(defconst 9s-core-imenu
  (let ((name 9s-mode-common-symbol-group-regexp))
    `(("Functions" ,(concat "(define\\s-+(\\s-*" name) 1)
      ("Types" ,(concat "(data\\s-+(\\s-*" name) 1)
      ("Macros" ,(concat "(define-syntax\\s-+" name) 1)))
  "The imenu index expressions of 9s/core.")

;;;; The language description

(defun 9s-core-language ()
  "Return the vocabulary of 9s/core as a `9s-language'."
  (9s-language-create
   :keywords 9s-core-special-forms
   :builtins 9s-core-primitives
   :constants 9s-core-constants
   :definitions 9s-core-definition-font-lock
   :fallbacks 9s-core-fallback-font-lock
   :indentation 9s-core-indentation
   :imenu 9s-core-imenu))

(provide '9s-core-mode)
;;; 9s-core-mode.el ends here
