;;; 9s-mode-common.el --- Shared parts of the major modes for 9s  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; The languages of the 9s family share one reader.  Thus they share the
;; lexical syntax (comments, strings, brackets) and the layout rules of
;; a parenthesized language.  They are different in their vocabulary.
;;
;; A language mode gives its vocabulary as a `9s-language' value.  The
;; function `9s-mode-common-setup' changes that value into the buffer
;; settings: the font-lock keywords, the indentation, and the imenu
;; index.  A new language level adds a new `9s-language' value.  It does
;; not change this file.
;;
;; The stable interface for the author of a language mode is:
;; `9s-language-create', `9s-mode-common-setup',
;; `9s-mode-common-head-regexp', `9s-mode-common-symbol-regexp' and
;; `9s-mode-common-symbol-group-regexp'.  The other names can change.

;;; Code:

(require 'cl-lib)
(require 'lisp-mode)
(require 'imenu)
(require 'so-long)

(defgroup 9s nil
  "Major modes for the languages of the 9s family."
  :group 'languages
  :prefix "9s-")

;;;; The interface: a language description

(cl-defstruct (9s-language (:constructor 9s-language-create)
                           (:copier nil))
  "The vocabulary of one language of the 9s family."
  (keywords nil :documentation
            "Names of the special forms.  They get the keyword face at
the head of a form.")
  (builtins nil :documentation
            "Names of the primitive operations.  They get the builtin face
at the head of a form.")
  (constants nil :documentation
             "Reserved names that get the constant face at each position.")
  (types nil :documentation
         "Reserved type names that get the type face at each position.")
  (definitions nil :documentation
               "Font-lock entries that the language adds before the
shared entries, for example the name that a definition binds.")
  (fallbacks nil :documentation
             "Font-lock entries that the language adds after the shared
entries.  A shared entry sets its face first, so a fallback entry
cannot change the face of a reserved name.")
  (indentation nil :documentation
               "An alist from a form name to an indentation method.  A
method is `defun', the count of special arguments, or a function, as
for the `lisp-indent-function' symbol property.  A function method gets
the arguments STATE, INDENT-POINT and NORMAL-INDENT.")
  (imenu nil :documentation
         "The value for `imenu-generic-expression'."))

;;;; Lexical syntax

(defvar 9s-mode-common-syntax-table
  (let ((table (make-syntax-table lisp-mode-syntax-table)))
    ;; The reader accepts three bracket pairs as list delimiters.
    (modify-syntax-entry ?\[ "(]  " table)
    (modify-syntax-entry ?\] ")[  " table)
    (modify-syntax-entry ?\{ "(}  " table)
    (modify-syntax-entry ?\} "){  " table)
    table)
  "The syntax table of the 9s reader.
The parent table gives `;' line comments, nested `#| |#' block
comments, strings, `|' symbol escapes, and the prefix characters.")

(defun 9s-mode-common--setup-comments ()
  "Set the comment variables for the 9s comment syntax."
  (setq-local comment-start ";")
  (setq-local comment-add 1)
  (setq-local comment-start-skip ";+ *")
  (setq-local comment-use-syntax t))

;;;; Font lock

(defconst 9s-mode-common-symbol-regexp "\\(?:\\sw\\|\\s_\\)+"
  "A regular expression that matches one symbol.")

(defconst 9s-mode-common-symbol-group-regexp
  (concat "\\(" 9s-mode-common-symbol-regexp "\\)")
  "A regular expression that matches one symbol in a group.")

(defconst 9s-mode-common-number-regexp
  "\\_<[-+]?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][-+]?[0-9]+\\)?\\_>"
  "A regular expression that matches a decimal integer or float literal.")

(defun 9s-mode-common-font-lock-keywords (language)
  "Return the font-lock keywords for LANGUAGE.
The first entry that matches a range sets its face, so the entries go
from the most specific to the most general."
  (append
   (9s-language-definitions language)
   (9s-mode-common--head-entry (9s-language-keywords language)
                               'font-lock-keyword-face)
   (9s-mode-common--head-entry (9s-language-builtins language)
                               'font-lock-builtin-face)
   (9s-mode-common--anywhere-entry (9s-language-constants language)
                                   'font-lock-constant-face)
   (9s-mode-common--anywhere-entry (9s-language-types language)
                                   'font-lock-type-face)
   `((,9s-mode-common-number-regexp . 'font-lock-number-face))
   (9s-language-fallbacks language)))

(defun 9s-mode-common-head-regexp (head)
  "Return a regular expression for a form with the head HEAD.
HEAD is a regular expression.  Group 1 matches HEAD."
  (concat "\\s(\\s-*\\_<\\(" head "\\)\\_>"))

(defun 9s-mode-common--head-entry (names face)
  "Return a font-lock entry that gives FACE to NAMES at the head of a form.
Return nil when NAMES is empty."
  (when names
    `((,(9s-mode-common-head-regexp (regexp-opt names)) 1 ',face))))

(defun 9s-mode-common--anywhere-entry (names face)
  "Return a font-lock entry that gives FACE to each symbol in NAMES.
Return nil when NAMES is empty."
  (when names
    `((,(concat "\\_<" (regexp-opt names) "\\_>") . ',face))))

;;;; Indentation

(defcustom 9s-mode-common-indent-column-limit 1000
  "The largest column to which the 9s modes indent a line.
When the rules give a larger column, the indentation commands do not
change the line.  This prevents millions of spaces in a line that is
inside a very long line, for example in generated code."
  :type 'natnum
  :group '9s)

;; `calculate-lisp-indent' binds this variable dynamically before it
;; calls `lisp-indent-function'.  The declaration makes the binding
;; visible in this file, which uses lexical binding.
(defvar calculate-lisp-indent-last-sexp)

(defun 9s-mode-common-indent-line ()
  "Indent the current line as 9s source code.
A line that starts with a comment gets the indentation of code.  Thus a
comment stays next to the code that it describes.  A line inside a
string keeps its indentation."
  (let ((column (9s-mode-common--computed-indentation)))
    (when (and column (<= column 9s-mode-common-indent-column-limit))
      (9s-mode-common--indent-line-to column))))

(defun 9s-mode-common--computed-indentation ()
  "Return the column that the rules give to the current line, or nil.
The value is nil when the line is inside a string."
  (let ((indent (save-excursion
                  (beginning-of-line)
                  (calculate-lisp-indent))))
    (if (consp indent) (car indent) indent)))

(defun 9s-mode-common--indent-line-to (column)
  "Indent the current line to COLUMN, and keep point in the same text.
When `indent-tabs-mode' is nil, a tab in the old indentation goes away.
\(The function `indent-line-to' keeps such a tab when the line must
move to the right.)"
  (let ((offset (- (current-column) (current-indentation))))
    (unless indent-tabs-mode
      (9s-mode-common--remove-indentation-tabs))
    (indent-line-to column)
    (when (> offset 0)
      (forward-char offset))))

(defun 9s-mode-common--remove-indentation-tabs ()
  "Remove the indentation of the current line if it has a tab."
  (save-excursion
    (beginning-of-line)
    (when (looking-at "[ \t]*\t[ \t]*")
      (delete-region (match-beginning 0) (match-end 0)))))

(defun 9s-mode-common-make-indent-function (methods)
  "Return a value for the variable `lisp-indent-function' with METHODS.
METHODS is an alist from a form name to an indentation method.  The
function is different from the Emacs Lisp function in one way: it reads
the methods from METHODS, and not from the symbol properties of Emacs
Lisp.  Thus the Emacs Lisp rules for `if' and `let' do not apply to 9s.
The function reads `calculate-lisp-indent-last-sexp', which the caller
binds dynamically.  The interface of the variable
`lisp-indent-function' makes this necessary."
  (lambda (indent-point state)
    (let ((normal-indent (current-column)))
      (goto-char (1+ (elt state 1)))
      (parse-partial-sexp (point) calculate-lisp-indent-last-sexp 0 t)
      (if (and (elt state 2) (not (looking-at "\\sw\\|\\s_")))
          (9s-mode-common--indent-under-first-element)
        (9s-mode-common--indent-by-method
         (alist-get (9s-mode-common--symbol-at-point) methods nil nil #'equal)
         state indent-point normal-indent)))))

(defun 9s-mode-common--symbol-at-point ()
  "Return the name of the symbol at point."
  (buffer-substring-no-properties
   (point) (save-excursion (forward-sexp 1) (point))))

(defun 9s-mode-common--indent-by-method
    (method state indent-point normal-indent)
  "Return the indentation that METHOD gives, or nil for the default.
STATE, INDENT-POINT and NORMAL-INDENT are as for `lisp-indent-specform'."
  (cond ((eq method 'defun) (lisp-indent-defform state indent-point))
        ((integerp method)
         (lisp-indent-specform method state indent-point normal-indent))
        ((functionp method)
         (funcall method state indent-point normal-indent))))

(defun 9s-mode-common--indent-under-first-element ()
  "Return the column of the first element of a form whose head is a list.
This is the same rule as that of the function `lisp-indent-function'."
  (when (<= (save-excursion (forward-line 1) (point))
            calculate-lisp-indent-last-sexp)
    (goto-char calculate-lisp-indent-last-sexp)
    (beginning-of-line)
    (parse-partial-sexp (point) calculate-lisp-indent-last-sexp 0 t))
  (backward-prefix-chars)
  (current-column))

;;;; The setup of a buffer

(defun 9s-mode-common-setup (language)
  "Set up the current buffer to edit source code in LANGUAGE.
LANGUAGE is a `9s-language'."
  (set-syntax-table 9s-mode-common-syntax-table)
  (9s-mode-common--setup-comments)
  (setq-local font-lock-defaults
              (list (9s-mode-common-font-lock-keywords language)))
  (setq-local lisp-indent-function
              (9s-mode-common-make-indent-function
               (9s-language-indentation language)))
  (setq-local indent-line-function #'9s-mode-common-indent-line)
  (setq-local indent-tabs-mode nil)
  (setq-local imenu-generic-expression (9s-language-imenu language))
  (9s-mode-common--handle-long-lines-after-the-hooks))

;;;; Buffers with long lines

;; A very long line, for example in a generated file, makes the
;; display, font lock, imenu and other features very slow.  In such a
;; buffer the mode keeps the syntax table and the comment commands, and
;; it turns off the features that scan the line.  The user option
;; `so-long-predicate' decides if a line is too long.  There are two
;; exceptions:
;; - When so-long itself controls the buffer, the action that the user
;;   selects applies, and the mode does nothing more.
;; - When the user stops so-long for the file, for example with a
;;   file-local mode and `so-long-inhibit', the mode keeps all its
;;   features, as the user selected.  It shows a warning in *Messages*.
;; The decision waits until the mode hooks and the global minor modes
;; have run.  A mode hook can change the so-long settings of the buffer,
;; for example `so-long-target-modes', and the global minor modes must
;; be on before `so-long-minor-mode' can turn them off.

(defun 9s-mode-common--handle-long-lines-after-the-hooks ()
  "Handle the long lines of the buffer at the end of the mode change.
The function `9s-mode-common--handle-long-lines' runs at the end of the
hook `after-change-major-mode-hook'.  Thus it runs after the mode
hooks, and after the global minor modes turn on."
  (add-hook 'after-change-major-mode-hook
            #'9s-mode-common--handle-long-lines :append :local))

(defun 9s-mode-common--handle-long-lines ()
  "Reduce the features of a buffer with long lines, if so-long does not.
When the user stops so-long for this file, keep all the features, but
show a warning.  This also applies when the mode is not one of
`so-long-target-modes'."
  (when (funcall so-long-predicate)
    (pcase (9s-mode-common--long-line-owner)
      ('user (9s-mode-common--warn-about-full-features))
      ;; The action that the user selected for so-long applies.
      ('so-long nil)
      ('mode (9s-mode-common--reduce-for-long-lines)))))

(defun 9s-mode-common--long-line-owner ()
  "Return the owner of the decision about the long lines of the buffer.
The value is one of these symbols:
- `user': the user stopped so-long for the file.
- `so-long': so-long controls the mode of the buffer.
- `mode': the major mode must reduce its features itself.
The order of the checks is part of the decision.  A buffer where the
user stopped so-long is never under the control of so-long."
  (cond ((9s-mode-common--so-long-inhibited-p) 'user)
        ((9s-mode-common--so-long-in-control-p) 'so-long)
        (t 'mode)))

(defun 9s-mode-common--so-long-inhibited-p ()
  "Return non-nil when the user stopped so-long for the current file.
For example, the user option `so-long-file-local-mode-function' is
`so-long-inhibit', and the file gives its mode in a file-local
variable.  The variable `so-long--inhibited' is internal to so-long,
but no public interface gives this information.  If so-long removes
it, this function returns nil."
  (and (bound-and-true-p so-long--set-auto-mode)
       (bound-and-true-p so-long--inhibited)))

(defun 9s-mode-common--warn-about-full-features ()
  "Show a warning that all features stay on in a buffer with long lines."
  (message "Warning: %s: this buffer has very long lines, but so-long \
is stopped for this file; all features stay on, and Emacs can be slow"
           major-mode))

(defun 9s-mode-common--so-long-in-control-p ()
  "Return non-nil when so-long controls the mode of the current buffer.
That is in two cases:
- So-long will act on the buffer.  So-long acts only when the function
  `set-auto-mode' selects the mode, and when the mode is one of
  `so-long-target-modes'.  So-long acts through `set-auto-mode' only
  while `global-so-long-mode' is on, so this function does not examine
  that mode.
- So-long starts the mode itself, for example when the command
  `so-long-revert' gives back the original major mode.
The caller must first examine `9s-mode-common--so-long-inhibited-p',
because this function does not.
The variables `so-long--set-auto-mode' and `so-long--calling' are
internal to so-long, but no public interface gives this information.
If so-long removes them, this function returns nil, and the mode
reduces its features itself."
  (or (bound-and-true-p so-long--calling)
      (and (bound-and-true-p so-long--set-auto-mode)
           (or (eq so-long-target-modes t)
               (derived-mode-p so-long-target-modes)))))

(defun 9s-mode-common--reduce-for-long-lines ()
  "Turn off the features of the mode that are slow on long lines."
  (9s-mode-common--turn-on-so-long-minor-mode)
  (message "%s: this buffer has very long lines, thus some features are off"
           major-mode))

(defun 9s-mode-common--turn-on-so-long-minor-mode ()
  "Turn on `so-long-minor-mode' in the current buffer, with no imenu index.
The imenu setting goes in `so-long-variable-overrides'.  Thus the
command `so-long-revert' also gives back the imenu index."
  (setq-local so-long-variable-overrides
              (cons '(imenu-create-index-function . ignore)
                    so-long-variable-overrides))
  (so-long-minor-mode 1))

(provide '9s-mode-common)
;;; 9s-mode-common.el ends here
