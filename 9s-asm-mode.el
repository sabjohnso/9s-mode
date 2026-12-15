;;; 9s-asm-mode.el --- Major mode for 9s/asm  -*- lexical-binding: t; -*-

;;; Commentary:

;; 9s/asm is the parametric typed assembly level of the 9s language
;; family.  Its source files have the extension .9sasm.  A module holds
;; `defn' forms.  A `defn' holds `block' forms, and a block holds `let'
;; instructions and ends in a terminator (`ret', `jump', `if', `match').
;; This mode gives font lock, indentation and an imenu index.  The
;; vocabulary below comes from src/tasm/sexpr.cpp of the 9s project.

;;; Code:

(require '9s-mode-common)

;;;; The mode

;;;###autoload
(define-derived-mode 9s-asm-mode prog-mode "9s/asm"
  "Major mode to edit 9s/asm source code.

\\{9s-asm-mode-map}"
  (9s-mode-common-setup (9s-asm-language)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.9sasm\\'" . 9s-asm-mode))

;;;; The vocabulary

(defconst 9s-asm-structural-forms
  '(;; Module structure.
    "module" "defn" "extern" "extern-fn" "device" "block" "destructor"
    ;; Bindings and terminators.
    "let" "call-poly" "ret" "jump" "if" "match" "tail"
    ;; Region and resource structure.
    "region-exit" "region-unpack" "device-enter" "device-exit"
    "kernel-launch" "drop" "dup" "store"
    ;; Type formers.
    "forall" "fn" "effect" "mult" "graded" "named" "product" "sum"
    "cost" "label" "roots")
  "The structural forms of 9s/asm.
An instruction that a `let' binds gets the builtin face from the `let'
rule, so the list of instructions is not repeated here.")

(defconst 9s-asm-constants
  '("true" "false")
  "The reserved constant names of 9s/asm.")

(defconst 9s-asm-types
  '("i1" "i8" "i16" "i32" "i64" "iptr" "f32" "f64" "unit" "ptr"
    "bytes" "builder" "box" "array" "vector" "vec" "nat" "region"
    "handle" "parcel" "shared" "type" "rep")
  "The machine types and type constructors of 9s/asm.")

(defconst 9s-asm-definition-font-lock
  (let ((name 9s-mode-common-symbol-group-regexp))
    `((,(concat (9s-mode-common-head-regexp "defn\\|extern-fn\\|extern")
                "\\s-+" name)
       (2 font-lock-function-name-face))
      (,(concat (9s-mode-common-head-regexp "block") "\\s-+" name)
       (2 font-lock-constant-face))
      (,(concat (9s-mode-common-head-regexp "jump") "\\s-+(\\s-*" name)
       (2 font-lock-constant-face))
      ;; (let NAME (INSTRUCTION ...)): the bound name and the instruction.
      (,(concat (9s-mode-common-head-regexp "let") "\\s-+" name
                "\\s-+(\\s-*" name)
       (2 font-lock-variable-name-face)
       (3 font-lock-builtin-face))))
  "The font-lock entries that are special to 9s/asm.")

(defconst 9s-asm-indentation
  '(("module" . 0)
    ("defn" . 3)
    ("block" . 2))
  "The indentation methods of the 9s/asm forms.
A `defn' has three special arguments (the name, the parameters and the
result type), and a `block' has two (the label and the parameters).
The body forms of each indent by `lisp-body-indent'.")

(defconst 9s-asm-imenu
  (let ((name 9s-mode-common-symbol-group-regexp))
    `((nil ,(concat "(defn\\s-+" name) 1)
      ("Externs" ,(concat "(extern\\(?:-fn\\)?\\s-+" name) 1)))
  "The imenu index expressions of 9s/asm.")

;;;; The language description

(defun 9s-asm-language ()
  "Return the vocabulary of 9s/asm as a `9s-language'."
  (9s-language-create
   :keywords 9s-asm-structural-forms
   :constants 9s-asm-constants
   :types 9s-asm-types
   :definitions 9s-asm-definition-font-lock
   :indentation 9s-asm-indentation
   :imenu 9s-asm-imenu))

(provide '9s-asm-mode)
;;; 9s-asm-mode.el ends here
