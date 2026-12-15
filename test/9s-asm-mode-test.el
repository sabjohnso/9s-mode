;;; 9s-asm-mode-test.el --- Tests for 9s-asm-mode  -*- lexical-binding: t; -*-

;;; Commentary:

;; Behavioral tests for the major mode of 9s/asm.  The fixtures come
;; from examples/asm and lib/device_guards.9sasm of the 9s project.

;;; Code:

(require '9s-test-support)
(require '9s-asm-mode)

;;;; Fixtures

(defconst 9s-asm-test-identity
  "; The smallest useful 9s/asm module.
(module
  (defn main ((n i64)) i64
    (block entry ()
      (ret n))))
"
  "examples/asm/identity.9sasm.")

(defconst 9s-asm-test-guard
  "(module
  ;; udiv: the unsigned pair rejects only the zero divisor.
  (defn nines_udiv_guard ((d i64)) unit
    (block entry ()
      (let z (icmp-eq i64 d 0))
      (if z (zero) (fine)))
    (block zero ()
      (let t (trap i64 \"udiv: division by zero\"))
      (ret))
    (block fine ()
      (ret)))
  (defn shift ((n i64)) i64
    (block entry ((n i64))
      (let min64 (shl i64 1 63))
      (jump (done min64)))
    (block done ((m i64))
      (ret m))))
"
  "Part of lib/device_guards.9sasm.")

(defconst 9s-asm-test-fixtures
  (list 9s-asm-test-identity 9s-asm-test-guard)
  "All the canonical 9s/asm fixtures.")

;;;; Activation

(ert-deftest 9s-asm-mode/activates-for-9sasm-files ()
  (should (eq (assoc-default "lib/device_guards.9sasm" auto-mode-alist
                             #'string-match)
              '9s-asm-mode)))

(ert-deftest 9s-asm-mode/is-a-prog-mode ()
  (with-temp-buffer
    (9s-asm-mode)
    (should (derived-mode-p 'prog-mode))))

;;;; Syntax

(ert-deftest 9s-asm-mode/semicolon-starts-a-comment ()
  (should (nth 4 (9s-test-syntax-at #'9s-asm-mode
                                    9s-asm-test-identity "smallest"))))

(ert-deftest 9s-asm-mode/string-is-a-string ()
  (should (nth 3 (9s-test-syntax-at #'9s-asm-mode
                                    9s-asm-test-guard "division"))))

(ert-deftest 9s-asm-mode/hash-bar-is-a-nested-block-comment ()
  (should (nth 4 (9s-test-syntax-at #'9s-asm-mode
                                    "#| a #| b |# c |#\n(module)" " c "))))

;;;; Font lock

(ert-deftest 9s-asm-mode/structural-forms-are-keywords ()
  (dolist (form '("module" "defn" "block" "let" "if" "ret" "jump"))
    (should (9s-test-has-face-p
             'font-lock-keyword-face
             (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard
                              form)))))

(ert-deftest 9s-asm-mode/defn-name-is-a-function-name ()
  (should (9s-test-has-face-p
           'font-lock-function-name-face
           (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard "nines_udiv_guard"))))

(ert-deftest 9s-asm-mode/block-label-is-a-constant ()
  (dolist (label '("entry ()" "zero ()" "fine ()"))
    (should (9s-test-has-face-p
             'font-lock-constant-face
             (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard label)))))

(ert-deftest 9s-asm-mode/jump-target-is-a-constant ()
  (should (9s-test-has-face-p
           'font-lock-constant-face
           (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard "done min64"))))

(ert-deftest 9s-asm-mode/let-binding-is-a-variable-name ()
  (dolist (name '("z (icmp" "min64 (shl"))
    (should (9s-test-has-face-p
             'font-lock-variable-name-face
             (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard name)))))

(ert-deftest 9s-asm-mode/instruction-is-a-builtin ()
  (dolist (op '("icmp-eq" "trap" "shl"))
    (should (9s-test-has-face-p
             'font-lock-builtin-face
             (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard op)))))

(ert-deftest 9s-asm-mode/machine-types-are-types ()
  (dolist (type '("i64" "unit"))
    (should (9s-test-has-face-p
             'font-lock-type-face
             (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard type)))))

(ert-deftest 9s-asm-mode/number-is-a-number ()
  (should (9s-test-has-face-p
           'font-lock-number-face
           (9s-test-face-at #'9s-asm-mode 9s-asm-test-guard "63"))))

(ert-deftest 9s-asm-mode/type-name-inside-a-longer-name-is-plain ()
  (should-not (9s-test-has-face-p
               'font-lock-type-face
               (9s-test-face-at #'9s-asm-mode "(let i64x (add i64 a b))"
                                "i64x"))))

;;;; Externs

(defconst 9s-asm-test-externs
  "(module
  (extern-fn puts ((s bytes)) i64)
  (extern labs ((n i64)) i64))
"
  "External function declarations.")

(ert-deftest 9s-asm-mode/extern-name-is-a-function-name ()
  (dolist (name '("puts" "labs"))
    (should (9s-test-has-face-p
             'font-lock-function-name-face
             (9s-test-face-at #'9s-asm-mode 9s-asm-test-externs name)))))

(ert-deftest 9s-asm-mode/imenu-lists-externs ()
  (should (equal (9s-test-imenu-names #'9s-asm-mode 9s-asm-test-externs)
                 '("labs" "puts"))))

;;;; Indentation

(ert-deftest 9s-asm-mode/reindents-each-fixture-to-its-canonical-layout ()
  (dolist (fixture 9s-asm-test-fixtures)
    (should (equal (9s-test-reindent
                    #'9s-asm-mode (9s-test-flatten-indentation fixture))
                   fixture))))

;;;; Imenu

(ert-deftest 9s-asm-mode/imenu-lists-functions ()
  (should (equal (9s-test-imenu-names #'9s-asm-mode 9s-asm-test-guard)
                 '("nines_udiv_guard" "shift"))))

;;;; Laws over the source corpus of the 9s project

(defun 9s-asm-test-corpus ()
  "Return the 9s/asm source files of the 9s checkout, or nil."
  (9s-test-corpus "9sasm" "lib" "bootstrap" "examples/asm"))

(ert-deftest 9s-asm-mode/corpus-is-present ()
  "Make a missing checkout visible: the corpus laws skip without it."
  (skip-unless (file-directory-p 9s-test-project-directory))
  (should (> (length (9s-asm-test-corpus)) 1)))

(ert-deftest 9s-asm-mode/law-corpus-is-already-canonical ()
  "The project sources are in the canonical layout."
  (skip-unless (9s-asm-test-corpus))
  (dolist (file (9s-asm-test-corpus))
    (9s-test-law-canonical #'9s-asm-mode file)))

(ert-deftest 9s-asm-mode/law-corpus-indentation-changes-only-whitespace ()
  (skip-unless (9s-asm-test-corpus))
  (dolist (file (9s-asm-test-corpus))
    (9s-test-law-whitespace-only #'9s-asm-mode (9s-test-file-text file)
                                 (9s-test-reindented-file #'9s-asm-mode file))))

;;;; Laws over generated programs

(defun 9s-asm-test-programs ()
  "Return the generated 9s/asm programs.
The heads include each form with an indentation rule, and other names."
  (9s-test-generate-programs
   (append (mapcar #'car 9s-asm-indentation) '("let" "if" "add" "zz"))
   200))

(ert-deftest 9s-asm-mode/law-generated-indentation-is-idempotent ()
  (dolist (program (9s-asm-test-programs))
    (9s-test-law-idempotent #'9s-asm-mode program)))

(ert-deftest 9s-asm-mode/law-generated-indentation-changes-only-whitespace ()
  (dolist (program (9s-asm-test-programs))
    (9s-test-law-whitespace-only #'9s-asm-mode program)))

(ert-deftest 9s-asm-mode/law-generated-indentation-ignores-old-indentation ()
  (dolist (program (9s-asm-test-programs))
    (9s-test-law-flatten-invariant #'9s-asm-mode program)))

(provide '9s-asm-mode-test)
;;; 9s-asm-mode-test.el ends here
