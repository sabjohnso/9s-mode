;;; 9s-core-mode-test.el --- Tests for 9s-core-mode  -*- lexical-binding: t; -*-

;;; Commentary:

;; Behavioral tests for the major mode of 9s/core.  The fixtures come
;; from docs/reference.md of the 9s project, which states the canonical
;; layout of the language.

;;; Code:

(require '9s-test-support)
(require '9s-core-mode)

;;;; Fixtures

(defconst 9s-core-test-data-match
  "(module
  (data (Shape)
    (Circle [radius : Int64])
    (Rect [width : Int64] [height : Int64]))
  (: area (-> Shape Int64))
  (define (area s)
    (match s
      ((Circle :radius r) (* 3 (* r r)))
      ((Rect :width w :height h) :when (= w h) (* w w))
      ((Rect :width w :height h) (* w h))))
  (: main (-> Int64 Int64))
  (define (main n)
    (+ (area (Circle :radius n))
       (+ (area (Rect :width 4 :height 4))
          (area (Rect :width 2 :height 5))))))
"
  "Section 4 of the reference: data and match.")

(defconst 9s-core-test-loop-tail
  "(module
  (: sum-to (-> Int64 Int64))
  (define (sum-to n)
    (loop step ((i n) (acc 0))
      (if (<= i 0) acc (step (- i 1) (+ acc i)))))
  (: is-even (-> Int64 Int64))
  (define (is-even n) (if (<= n 0) 1 (tail (is-odd (- n 1)))))
  (: main (-> Int64 Int64))
  (define (main n) (+ (* 100 (sum-to n)) (is-even n))))
"
  "Section 10 of the reference: loop and tail.")

(defconst 9s-core-test-factorial
  "(module
  (: main (-> Int64 Int64))
  (define (main n)
    (if (<= n 0)
        1
        (* n (main (- n 1))))))
"
  "examples/core/factorial.9score: a multi-line `if' aligns its arms.")

(defconst 9s-core-test-regions
  "(module
  (: bump-in (All ((r : Region)) (-> (region r) Int64 Int64 (effect Mem))))
  (define (bump-in rg n)
    (let ((c (new n rg)))
      (seq (set c (+ (get c) 1))
           (get c))))
  (: main (-> Int64 Int64 (effect Mem)))
  (define (main n)
    (letregion rho (bump-in rho n))))
"
  "Section 7 of the reference: regions.")

(defconst 9s-core-test-resources
  "(module
  (data (Token) (destructor drop-token) (MkToken Int64))
  (: drop-token (-> (Token (mult One)) Int64 (effect Io Block Mem)))
  (define (drop-token t)
    (match t
      ((MkToken tag)
       (letregion r (seq (try-read-file \"/nonexistent\") 0)))))
  (: main (-> Int64 Int64 (effect Io Block Mem)))
  (define (main n)
    (seq (let ((tok (MkToken n))) 0)
         (io-status))))
"
  "Section 14 of the reference: resources and destructors.")

(defconst 9s-core-test-macro
  "(module
  (define-syntax twice
    (syntax-rules ()
      ((_ e) (seq e e))))
  (provide main))
"
  "A macro definition.")

(defconst 9s-core-test-quantified-signature
  "(module
  (: list-append (All ((r : Region) (a : Type))
                  (-> (region r) (List a) (List a) (List a) (effect Mem))))
  (provide list-append))
"
  "lib/list.9score: the body of `All' indents past its binder list.")

(defconst 9s-core-test-fixtures
  (list 9s-core-test-data-match 9s-core-test-loop-tail
        9s-core-test-factorial 9s-core-test-regions
        9s-core-test-resources 9s-core-test-macro
        9s-core-test-quantified-signature)
  "All the canonical 9s/core fixtures.")

;;;; Activation

(ert-deftest 9s-core-mode/activates-for-9score-files ()
  (should (eq (assoc-default "lib/list.9score" auto-mode-alist #'string-match)
              '9s-core-mode)))

(ert-deftest 9s-core-mode/is-a-prog-mode ()
  (with-temp-buffer
    (9s-core-mode)
    (should (derived-mode-p 'prog-mode))))

;;;; Syntax

(ert-deftest 9s-core-mode/semicolon-starts-a-comment ()
  (should (nth 4 (9s-test-syntax-at #'9s-core-mode
                                    ";; a note\n(module)" "note"))))

(ert-deftest 9s-core-mode/hash-bar-is-a-nested-block-comment ()
  (let ((text "#| outer #| inner |# still |#\n(module)"))
    (should (nth 4 (9s-test-syntax-at #'9s-core-mode text "still")))
    (should-not (nth 4 (9s-test-syntax-at #'9s-core-mode text "module")))))

(ert-deftest 9s-core-mode/square-brackets-are-parentheses ()
  (9s-test-with-buffer #'9s-core-mode "(Circle [radius : Int64])"
    (search-forward "[")
    (backward-char)
    (forward-sexp)
    (should (eq (char-before) ?\]))))

(ert-deftest 9s-core-mode/curly-braces-are-parentheses ()
  (9s-test-with-buffer #'9s-core-mode "{a b}"
    (forward-sexp)
    (should (eq (char-before) ?}))))

(ert-deftest 9s-core-mode/string-is-a-string ()
  (should (nth 3 (9s-test-syntax-at #'9s-core-mode
                                    "(bytes-length \"9s ; no comment\")"
                                    "no comment"))))

(ert-deftest 9s-core-mode/predicate-name-is-one-symbol ()
  (9s-test-with-buffer #'9s-core-mode "(small? n)"
    (search-forward "sm")
    (should (equal (thing-at-point 'symbol t) "small?"))))

(ert-deftest 9s-core-mode/comment-region-uses-double-semicolon ()
  (9s-test-with-buffer #'9s-core-mode "(module)"
    (comment-region (point-min) (point-max))
    (should (equal (buffer-string) ";; (module)"))))

(ert-deftest 9s-core-mode/single-semicolon-comment-line-indents-as-code ()
  (let ((text "(module\n  ; a note\n  (provide main))\n"))
    (should (equal (9s-test-reindent
                    #'9s-core-mode (9s-test-flatten-indentation text))
                   text))))

;;;; Font lock

(ert-deftest 9s-core-mode/special-forms-are-keywords ()
  (dolist (form '("module" "define" "data" "match" "loop" "letregion" "seq"))
    (should (9s-test-has-face-p
             'font-lock-keyword-face
             (9s-test-face-at #'9s-core-mode
                              (concat 9s-core-test-data-match
                                      9s-core-test-loop-tail
                                      9s-core-test-regions)
                              form)))))

(ert-deftest 9s-core-mode/defined-function-name-is-a-function-name ()
  (should (9s-test-has-face-p
           'font-lock-function-name-face
           (9s-test-face-at #'9s-core-mode 9s-core-test-data-match "area s)"))))

(ert-deftest 9s-core-mode/signature-name-is-a-function-name ()
  (should (9s-test-has-face-p
           'font-lock-function-name-face
           (9s-test-face-at #'9s-core-mode 9s-core-test-data-match "area (->"))))

(ert-deftest 9s-core-mode/data-name-is-a-type ()
  (should (9s-test-has-face-p
           'font-lock-type-face
           (9s-test-face-at #'9s-core-mode 9s-core-test-data-match "Shape)"))))

(ert-deftest 9s-core-mode/macro-name-is-a-function-name ()
  (should (9s-test-has-face-p
           'font-lock-function-name-face
           (9s-test-face-at #'9s-core-mode 9s-core-test-macro "twice"))))

(ert-deftest 9s-core-mode/capitalized-name-is-a-type ()
  (should (9s-test-has-face-p
           'font-lock-type-face
           (9s-test-face-at #'9s-core-mode 9s-core-test-data-match "Int64"))))

(ert-deftest 9s-core-mode/effects-and-grades-are-constants ()
  (dolist (name '("Io" "Mem" "One"))
    (should (9s-test-has-face-p
             'font-lock-constant-face
             (9s-test-face-at #'9s-core-mode 9s-core-test-resources name)))))

(ert-deftest 9s-core-mode/booleans-are-constants ()
  (should (9s-test-has-face-p
           'font-lock-constant-face
           (9s-test-face-at #'9s-core-mode "(if true 1 0)" "true"))))

(ert-deftest 9s-core-mode/keyword-argument-is-a-builtin ()
  (dolist (name '(":when" ":radius"))
    (should (9s-test-has-face-p
             'font-lock-builtin-face
             (9s-test-face-at #'9s-core-mode 9s-core-test-data-match name)))))

(ert-deftest 9s-core-mode/primitive-is-a-builtin ()
  (dolist (name '("new " "get " "set "))
    (should (9s-test-has-face-p
             'font-lock-builtin-face
             (9s-test-face-at #'9s-core-mode 9s-core-test-regions name)))))

(ert-deftest 9s-core-mode/number-is-a-number ()
  (dolist (number '("100" "2.5" "-1" "1.5e3"))
    (should (9s-test-has-face-p
             'font-lock-number-face
             (9s-test-face-at #'9s-core-mode
                              (format "(f %s)" number) number)))))

(ert-deftest 9s-core-mode/symbol-with-digits-is-not-a-number ()
  (should-not (9s-test-has-face-p
               'font-lock-number-face
               (9s-test-face-at #'9s-core-mode "(f 123abc)" "123abc"))))

(ert-deftest 9s-core-mode/keyword-in-a-comment-is-a-comment ()
  (should (9s-test-has-face-p
           'font-lock-comment-face
           (9s-test-face-at #'9s-core-mode ";; (define (f) 1)\n" "define"))))

(ert-deftest 9s-core-mode/keyword-inside-a-longer-name-is-plain ()
  (should-not (9s-test-has-face-p
               'font-lock-keyword-face
               (9s-test-face-at #'9s-core-mode "(module-name x)" "module"))))

;;;; Font lock: precedence of the rules

(ert-deftest 9s-core-mode/capitalized-special-form-keeps-the-keyword-face ()
  (should (9s-test-has-face-p
           'font-lock-keyword-face
           (9s-test-face-at #'9s-core-mode
                            9s-core-test-quantified-signature "All"))))

(ert-deftest 9s-core-mode/each-constant-keeps-the-constant-face ()
  (dolist (name 9s-core-constants)
    (should (equal (cons name (9s-test-face-at
                               #'9s-core-mode (format "(f %s)" name) name))
                   (cons name 'font-lock-constant-face)))))

(ert-deftest 9s-core-mode/law-vocabulary-lists-are-disjoint ()
  "A name has one face, so it is in at most one vocabulary list."
  (should-not (cl-intersection 9s-core-special-forms 9s-core-primitives
                               :test #'equal))
  (should-not (cl-intersection 9s-core-special-forms 9s-core-constants
                               :test #'equal))
  (should-not (cl-intersection 9s-core-primitives 9s-core-constants
                               :test #'equal)))

;;;; Indentation

(ert-deftest 9s-core-mode/reindents-each-fixture-to-its-canonical-layout ()
  (dolist (fixture 9s-core-test-fixtures)
    (should (equal (9s-test-reindent
                    #'9s-core-mode (9s-test-flatten-indentation fixture))
                   fixture))))

;;;; Indentation: point and strings

(ert-deftest 9s-core-mode/indent-line-keeps-point-in-the-same-text ()
  (9s-test-with-mode-buffer #'9s-core-mode "(module\n(provide main))"
    (search-forward "main")
    (indent-according-to-mode)
    (should (looking-at "))"))))

(ert-deftest 9s-core-mode/line-inside-a-string-keeps-its-indentation ()
  (let ((text "(module\n  (f \"one\n      two\"))\n"))
    (should (equal (9s-test-reindent #'9s-core-mode text) text))))

(ert-deftest 9s-core-mode/indentation-rules-are-local-to-the-language ()
  "The asm rule for `block' does not change the core layout, and the
reverse."
  (require '9s-asm-mode)
  (let ((text "(block a\nb\nc)\n"))
    (9s-test-reindent #'9s-asm-mode text)
    (should (equal (9s-test-reindent #'9s-core-mode text)
                   "(block a\n       b\n       c)\n"))
    (should (equal (9s-test-reindent #'9s-asm-mode text)
                   "(block a\n    b\n  c)\n"))))

;;;; Imenu

(ert-deftest 9s-core-mode/imenu-lists-functions-types-and-macros ()
  (should (equal (9s-test-imenu-names
                  #'9s-core-mode
                  (concat 9s-core-test-data-match 9s-core-test-macro))
                 '("Shape" "area" "main" "twice"))))

;;;; Imenu: definitions in comments and strings

(ert-deftest 9s-core-mode/imenu-skips-comments-and-strings ()
  "A regression guard: the definitions in a comment or a string are not
in the index."
  (should (equal (9s-test-imenu-names
                  #'9s-core-mode
                  ";; (define (ghost) 1)\n\"(define (text) 1)\"\n(define (real) 1)")
                 '("real"))))

;;;; Laws over the source corpus of the 9s project

(defun 9s-core-test-corpus ()
  "Return the 9s/core source files of the 9s checkout, or nil."
  (9s-test-corpus "9score" "lib" "bootstrap" "examples/core"))

(ert-deftest 9s-core-mode/corpus-is-present ()
  "Make a missing checkout visible: the corpus laws skip without it."
  (skip-unless (file-directory-p 9s-test-project-directory))
  (should (> (length (9s-core-test-corpus)) 10)))

;; There is no law "the corpus is already canonical" for 9s/core.  The
;; project sources mix several hand layouts.  For example, after a line
;; with `(All', the next `(->' line is one column past `(All' in 1141
;; cases, at the same column in 350 cases, and two columns past it in
;; 25 cases.  The mode uses the most frequent layout.

(ert-deftest 9s-core-mode/law-corpus-indentation-is-idempotent ()
  (skip-unless (9s-core-test-corpus))
  (dolist (file (9s-core-test-corpus))
    (9s-test-law-idempotent #'9s-core-mode (9s-test-file-text file)
                            (9s-test-reindented-file #'9s-core-mode file))))

(ert-deftest 9s-core-mode/law-corpus-indentation-changes-only-whitespace ()
  (skip-unless (9s-core-test-corpus))
  (dolist (file (9s-core-test-corpus))
    (9s-test-law-whitespace-only #'9s-core-mode (9s-test-file-text file)
                                 (9s-test-reindented-file #'9s-core-mode file))))

;;;; Laws over generated programs

(defun 9s-core-test-programs ()
  "Return the generated 9s/core programs.
The heads include each form with an indentation rule, and other names."
  (9s-test-generate-programs
   (append (mapcar #'car 9s-core-indentation) '("if" "seq" "+" "zz"))
   200))

(ert-deftest 9s-core-mode/law-generated-indentation-is-idempotent ()
  (dolist (program (9s-core-test-programs))
    (9s-test-law-idempotent #'9s-core-mode program)))

(ert-deftest 9s-core-mode/law-generated-indentation-changes-only-whitespace ()
  (dolist (program (9s-core-test-programs))
    (9s-test-law-whitespace-only #'9s-core-mode program)))

(ert-deftest 9s-core-mode/law-generated-indentation-ignores-old-indentation ()
  (dolist (program (9s-core-test-programs))
    (9s-test-law-flatten-invariant #'9s-core-mode program)))

(provide '9s-core-mode-test)
;;; 9s-core-mode-test.el ends here
