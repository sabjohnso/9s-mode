;;; 9s-test-support.el --- Shared helpers for the 9s mode tests  -*- lexical-binding: t; -*-

;;; Commentary:

;; These helpers put text in a temporary buffer in a given major mode,
;; and then read back the face or the indentation that the mode gives.
;; The tests use only the public behavior of the modes.
;;
;; The file also holds the laws of indentation, as functions that each
;; mode test applies to its corpus and to generated programs.

;;; Code:

(require 'ert)
(require 'cl-lib)

;;;; Buffers

(defmacro 9s-test-with-mode-buffer (mode text &rest body)
  "Insert TEXT in a temporary buffer in MODE, then run BODY there.
This macro does not fontify the buffer."
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (funcall ,mode)
     (setq-local case-fold-search nil)
     (goto-char (point-min))
     ,@body))

(defmacro 9s-test-with-buffer (mode text &rest body)
  "Insert TEXT in a fontified temporary buffer in MODE, then run BODY."
  (declare (indent 2))
  `(9s-test-with-mode-buffer ,mode ,text
     (font-lock-ensure)
     ,@body))

;;;; Observations

(defun 9s-test-face-at (mode text needle &optional occurrence)
  "Return the face of the first character of NEEDLE in TEXT in MODE.
OCCURRENCE selects the Nth match of NEEDLE (1 is the first)."
  (9s-test-with-buffer mode text
    (search-forward needle nil nil (or occurrence 1))
    (get-text-property (match-beginning 0) 'face)))

(defun 9s-test-has-face-p (face actual)
  "Return non-nil when ACTUAL is exactly FACE.
A list of faces does not match, so a test sees a second face that
another rule adds."
  (eq face actual))

(defun 9s-test-flatten-indentation (text)
  "Return TEXT with the leading whitespace removed from each line."
  (replace-regexp-in-string "^[ \t]+" "" text))

(defun 9s-test-reindent (mode text)
  "Return TEXT after `indent-region' in MODE."
  (9s-test-with-mode-buffer mode text
    (indent-region (point-min) (point-max))
    (buffer-string)))

(defun 9s-test-syntax-at (mode text needle)
  "Return the `syntax-ppss' state at the start of NEEDLE in TEXT in MODE."
  (9s-test-with-mode-buffer mode text
    (search-forward needle)
    (syntax-ppss (match-beginning 0))))

(defun 9s-test-imenu-names (mode text)
  "Return the sorted imenu entry names for TEXT in MODE."
  (9s-test-with-mode-buffer mode text
    (cl-labels ((names (index)
                  (cl-loop for entry in index
                           append (if (imenu--subalist-p entry)
                                      (names (cdr entry))
                                    (list (car entry))))))
      (sort (names (funcall imenu-create-index-function)) #'string<))))

;;;; The corpus of the 9s project

(defconst 9s-test-project-directory
  (expand-file-name "../../9s" (file-name-directory
                                (or load-file-name buffer-file-name)))
  "The checkout of the 9s project, when it is present.")

(defun 9s-test-corpus (extension &rest subdirectories)
  "Return the files with EXTENSION in SUBDIRECTORIES of the 9s checkout.
Return nil when the checkout is not present."
  (let ((pattern (concat "\\." extension "\\'")))
    (cl-loop for subdirectory in subdirectories
             for directory = (expand-file-name subdirectory
                                               9s-test-project-directory)
             when (file-directory-p directory)
             append (directory-files directory t pattern))))

(defun 9s-test-file-text (file)
  "Return the contents of FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defvar 9s-test--reindented (make-hash-table :test #'equal)
  "The memo of `9s-test-reindented-file', keyed by the mode and file.")

(defun 9s-test-reindented-file (mode file)
  "Return the text of FILE after one indentation pass in MODE.
The result is memoized, so the corpus laws share the first pass."
  (let ((key (cons mode file)))
    (or (gethash key 9s-test--reindented)
        (puthash key (9s-test-reindent mode (9s-test-file-text file))
                 9s-test--reindented))))

;;;; The laws of indentation

(defun 9s-test-law-canonical (mode file)
  "Check that FILE keeps its text under indentation in MODE."
  (should (equal (cons file (9s-test-reindented-file mode file))
                 (cons file (9s-test-file-text file)))))

(defun 9s-test-law-idempotent (mode text &optional once)
  "Check that a second indentation of TEXT in MODE changes nothing.
ONCE is the result of the first pass, when the caller has it."
  (let ((once (or once (9s-test-reindent mode text))))
    (should (equal (cons text (9s-test-reindent mode once))
                   (cons text once)))))

(defun 9s-test-law-whitespace-only (mode text &optional once)
  "Check that indentation of TEXT in MODE keeps the tokens and lines.
ONCE is the result of the first pass, when the caller has it."
  (let ((once (or once (9s-test-reindent mode text))))
    (should (equal (cons text (split-string once))
                   (cons text (split-string text))))
    (should (equal (cons text (length (split-string once "\n")))
                   (cons text (length (split-string text "\n")))))))

(defun 9s-test-law-flatten-invariant (mode text)
  "Check that the indentation of TEXT in MODE ignores its old indentation.
TEXT must have no line inside a string, because such a line keeps
its indentation."
  (should (equal (cons text (9s-test-reindent
                             mode (9s-test-flatten-indentation text)))
                 (cons text (9s-test-reindent mode text)))))

;;;; Generated programs

(defconst 9s-test-generator-seed "9s-mode-seed-1"
  "The seed of the generator.  A fixed seed makes each failure repeat.")

(defun 9s-test-pick (list)
  "Return a random element of LIST."
  (nth (random (length list)) list))

(defun 9s-test-generate-form (heads depth)
  "Return the text of a random form with a head from HEADS.
DEPTH limits the nesting.  The text has random line breaks and random
leading whitespace.  It has no strings, so each law applies to it."
  (if (or (<= depth 0) (zerop (random 3)))
      (9s-test-pick '("x" "y" "1" "2.5" "Int64" ":when" "foo?"))
    (let ((head (if (zerop (random 6))
                    (9s-test-generate-form heads (1- depth))
                  (9s-test-pick heads)))
          (arguments (cl-loop repeat (1+ (random 4))
                              collect (9s-test-generate-form
                                       heads (1- depth))))
          (brackets (9s-test-pick '(("(" . ")") ("(" . ")") ("[" . "]")))))
      (concat (car brackets) head
              (mapconcat (lambda (argument)
                           (concat (9s-test-generate-separator) argument))
                         arguments "")
              (cdr brackets)))))

(defun 9s-test-generate-separator ()
  "Return a random separator: a space, or a line break with indentation.
Some line breaks also put a comment line before the next argument."
  (9s-test-pick
   (list " " " " (concat "\n" (make-string (random 10) ?\s))
         (concat "\n" (make-string (random 4) ?\s) "; note\n  ")
         "\n\t")))

(defun 9s-test-generate-programs (heads count)
  "Return COUNT random programs that use HEADS, from the fixed seed."
  (random 9s-test-generator-seed)
  (cl-loop repeat count
           collect (concat (9s-test-generate-form heads 4) "\n")))

(provide '9s-test-support)
;;; 9s-test-support.el ends here
