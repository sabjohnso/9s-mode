;;; 9s-mode-common-test.el --- Tests for the shared 9s mode parts  -*- lexical-binding: t; -*-

;;; Commentary:

;; Behavioral tests for the parts that all 9s modes share.  Each test
;; applies to each mode.  The tests here make sure that a buffer with
;; very long lines does not stop Emacs.

;;; Code:

(require '9s-test-support)
(require '9s-asm-mode)
(require '9s-core-mode)
(require 'so-long)
(require 'display-line-numbers)

(defconst 9s-common-test-modes '(9s-asm-mode 9s-core-mode)
  "The modes that share the parts under test.")

(defun 9s-common-test-deep-text ()
  "Return text whose last line is in a form far to the right.
The first line is longer than `9s-mode-common-indent-column-limit',
and the second line has two columns of indentation."
  (concat "(f " (make-string (* 2 9s-mode-common-indent-column-limit) ?x)
          " (g\n  h))\n"))

(defun 9s-common-test-long-line-text ()
  "Return text with one line longer than `so-long-threshold'."
  (concat "(module " (make-string (* 2 so-long-threshold) ?x) ")\n"))

;;;; Indentation far to the right

(ert-deftest 9s-mode-common/indentation-past-the-limit-keeps-the-line ()
  (dolist (mode 9s-common-test-modes)
    (let ((text (9s-common-test-deep-text)))
      (should (equal (cons mode (9s-test-reindent mode text))
                     (cons mode text))))))

(ert-deftest 9s-mode-common/newline-past-the-limit-adds-no-indentation ()
  (dolist (mode 9s-common-test-modes)
    (9s-test-with-mode-buffer mode (9s-common-test-deep-text)
      (search-forward "(g")
      (newline-and-indent)
      (should (equal (cons mode (current-indentation)) (cons mode 0))))))

;;;; Buffers with long lines

(ert-deftest 9s-mode-common/long-line-turns-on-so-long-minor-mode ()
  (dolist (mode 9s-common-test-modes)
    (9s-test-with-mode-buffer mode (9s-common-test-long-line-text)
      (should (equal (cons mode (bound-and-true-p so-long-minor-mode))
                     (cons mode t))))))

(ert-deftest 9s-mode-common/short-lines-keep-the-full-mode ()
  (dolist (mode 9s-common-test-modes)
    (9s-test-with-mode-buffer mode "(module\n  (f x))\n"
      (should (equal (cons mode (bound-and-true-p so-long-minor-mode))
                     (cons mode nil))))))

;; A global minor mode turns itself on in `after-change-major-mode-hook'.
;; The test uses `display-line-numbers-mode', because `font-lock-mode'
;; does not turn on in a batch session.
(ert-deftest 9s-mode-common/long-line-turns-off-a-global-minor-mode ()
  (let ((in-hook-before (memq #'display-line-numbers-mode
                              (default-value 'after-change-major-mode-hook))))
    (add-hook 'after-change-major-mode-hook #'display-line-numbers-mode)
    (unwind-protect
        (dolist (mode 9s-common-test-modes)
          (9s-test-with-mode-buffer mode (9s-common-test-long-line-text)
            (should (equal (cons mode display-line-numbers-mode)
                           (cons mode nil)))))
      (unless in-hook-before
        (remove-hook 'after-change-major-mode-hook
                     #'display-line-numbers-mode)))))

(ert-deftest 9s-mode-common/long-line-gives-an-empty-imenu-index ()
  (dolist (mode 9s-common-test-modes)
    (let ((text (concat "(defn f () i64)\n(define (g) 1)\n"
                        (9s-common-test-long-line-text))))
      (should (equal (cons mode (9s-test-imenu-names mode text))
                     (cons mode nil))))))

(ert-deftest 9s-mode-common/so-long-revert-gives-back-the-imenu-index ()
  (dolist (mode 9s-common-test-modes)
    (let ((text (concat "(defn f () i64)\n(define (g) 1)\n"
                        (9s-common-test-long-line-text))))
      (9s-test-with-mode-buffer mode text
        (so-long-revert)
        (should (equal (cons mode (null (funcall imenu-create-index-function)))
                       (cons mode nil)))))))

;;;; Long lines with `global-so-long-mode'

(defmacro 9s-common-test-with-global-so-long (&rest body)
  "Run BODY with `global-so-long-mode' on, then restore its old state.
The action of so-long also applies to a buffer that no window shows."
  (declare (indent 0))
  (let ((old-state (make-symbol "old-state")))
    `(let ((,old-state (if global-so-long-mode 1 -1)))
       (unwind-protect
           (let ((so-long-invisible-buffer-function nil))
             (global-so-long-mode 1)
             ,@body)
         (global-so-long-mode ,old-state)))))

(defmacro 9s-common-test-with-file-buffer (file text &rest body)
  "Insert TEXT in a temporary buffer for FILE, select its mode, run BODY.
The function `set-auto-mode' selects the mode, as when Emacs opens FILE."
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (setq buffer-file-name (expand-file-name ,file))
     (unwind-protect (set-auto-mode)
       (setq buffer-file-name nil))
     ,@body))

(defconst 9s-common-test-mode-cases
  '(("long.9sasm" 9s-asm-mode "9s-asm")
    ("long.9score" 9s-core-mode "9s-core"))
  "The cases for each mode under test.
Each case has a file name that selects the mode, the mode, and the
name of the mode in a file-local `mode' variable.")

(defun 9s-common-test-file-local-mode-texts (name)
  "Return texts with a long line that give the mode NAME in the file.
One text gives the mode in the first line, and the other gives it in
a `Local Variables' list at the end."
  (list (concat ";; -*- mode: " name " -*-\n"
                (9s-common-test-long-line-text))
        (concat (9s-common-test-long-line-text)
                ";; Local Variables:\n;; mode: " name "\n;; End:\n")))

(ert-deftest 9s-mode-common/global-so-long-test-keeps-the-old-state ()
  (let ((session-state (if global-so-long-mode 1 -1)))
    (unwind-protect
        (dolist (old-state '(1 -1))
          (global-so-long-mode old-state)
          (9s-common-test-with-global-so-long nil)
          (should (equal (cons old-state global-so-long-mode)
                         (cons old-state (> old-state 0)))))
      (global-so-long-mode session-state))))

;; The default `so-long-action' changes the major mode to `so-long-mode'.
;; The value t of `so-long-target-modes' selects all modes.
(ert-deftest 9s-mode-common/global-so-long-mode-applies-the-user-action ()
  (9s-common-test-with-global-so-long
    (dolist (targets (list (default-value 'so-long-target-modes) t))
      (let ((so-long-target-modes targets))
        (pcase-dolist (`(,file . ,_) 9s-common-test-mode-cases)
          (9s-common-test-with-file-buffer file (9s-common-test-long-line-text)
            (should (equal (list targets file major-mode)
                           (list targets file 'so-long-mode)))))))))

;; So-long acts only through `set-auto-mode'.  Thus a direct call of
;; the mode must reduce the features itself.
(ert-deftest 9s-mode-common/global-so-long-mode-direct-call-reduces ()
  (9s-common-test-with-global-so-long
    (dolist (mode 9s-common-test-modes)
      (9s-test-with-mode-buffer mode (9s-common-test-long-line-text)
        (should (equal (cons mode (bound-and-true-p so-long-minor-mode))
                       (cons mode t)))))))

(ert-deftest 9s-mode-common/so-long-revert-gives-back-the-full-mode ()
  (9s-common-test-with-global-so-long
    (pcase-dolist (`(,file ,mode . ,_) 9s-common-test-mode-cases)
      (9s-common-test-with-file-buffer file (9s-common-test-long-line-text)
        (so-long-revert)
        (should (equal (list file major-mode
                             (bound-and-true-p so-long-minor-mode))
                       (list file mode nil)))))))

(defun 9s-common-test-messages-marker ()
  "Return a marker at the end of the *Messages* buffer.
A marker stays at the same text when Emacs deletes old lines."
  (with-current-buffer (messages-buffer)
    (copy-marker (point-max))))

(defun 9s-common-test-messages-since (marker)
  "Return the text that the *Messages* buffer got after MARKER."
  (with-current-buffer (messages-buffer)
    (buffer-substring-no-properties marker (point-max))))

(defun 9s-common-test-warning-since-p (marker)
  "Return t when *Messages* got the long-line warning after MARKER."
  (and (string-match-p "Warning: .*very long lines"
                       (9s-common-test-messages-since marker))
       t))

;; With `so-long-inhibit', a file-local mode stops so-long.  The mode
;; then keeps all its features, as the user selected, and it shows a
;; warning in *Messages*.  This applies also when the mode is not one
;; of `so-long-target-modes'.
(ert-deftest 9s-mode-common/so-long-inhibit-keeps-the-features-with-a-warning ()
  (9s-common-test-with-global-so-long
    (let ((so-long-file-local-mode-function #'so-long-inhibit))
      (dolist (targets (list (default-value 'so-long-target-modes) nil))
        (let ((so-long-target-modes targets))
          (pcase-dolist (`(,file ,mode ,name) 9s-common-test-mode-cases)
            (dolist (text (9s-common-test-file-local-mode-texts name))
              (let ((marker (9s-common-test-messages-marker)))
                (9s-common-test-with-file-buffer file text
                  (should (equal (list targets file major-mode
                                       (bound-and-true-p so-long-minor-mode)
                                       (9s-common-test-warning-since-p marker))
                                 (list targets file mode nil t))))))))))))

;; The flag that stops so-long stays in the buffer after `set-auto-mode'.
;; A later direct call of the mode must not read it.
(ert-deftest 9s-mode-common/so-long-inhibit-then-direct-call-reduces ()
  (9s-common-test-with-global-so-long
    (let ((so-long-file-local-mode-function #'so-long-inhibit))
      (pcase-dolist (`(,file ,mode ,name) 9s-common-test-mode-cases)
        (dolist (text (9s-common-test-file-local-mode-texts name))
          (9s-common-test-with-file-buffer file text
            (should (equal (list file major-mode
                                 (bound-and-true-p so-long-minor-mode))
                           (list file mode nil)))
            (funcall major-mode)
            (should (equal (cons file (bound-and-true-p so-long-minor-mode))
                           (cons file t)))))))))

(ert-deftest 9s-mode-common/global-so-long-mode-without-target-reduces ()
  (9s-common-test-with-global-so-long
    (let ((so-long-target-modes nil))
      (pcase-dolist (`(,file ,mode . ,_) 9s-common-test-mode-cases)
        (9s-common-test-with-file-buffer file (9s-common-test-long-line-text)
          (should (equal (list file major-mode
                               (bound-and-true-p so-long-minor-mode))
                         (list file mode t))))))))

;; The manual of so-long tells the user to set `so-long-target-modes'
;; to nil in a mode hook to exclude a mode.  Mode hooks run after the
;; body of the mode.
(defun 9s-common-test-exclude-from-so-long ()
  "Exclude the mode of the current buffer from so-long."
  (setq-local so-long-target-modes nil))

(ert-deftest 9s-mode-common/mode-hook-exclusion-from-so-long-reduces ()
  (9s-common-test-with-global-so-long
    (pcase-dolist (`(,file ,mode . ,_) 9s-common-test-mode-cases)
      (let ((hook (intern (format "%s-hook" mode))))
        (add-hook hook #'9s-common-test-exclude-from-so-long)
        (unwind-protect
            (9s-common-test-with-file-buffer file
                (concat "(defn f () i64)\n(define (g) 1)\n"
                        (9s-common-test-long-line-text))
              (should (equal (list file major-mode
                                   (bound-and-true-p so-long-minor-mode)
                                   (funcall imenu-create-index-function))
                             (list file mode t nil))))
          (remove-hook hook #'9s-common-test-exclude-from-so-long))))))

(provide '9s-mode-common-test)
;;; 9s-mode-common-test.el ends here
