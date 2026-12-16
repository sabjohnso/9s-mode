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
  (add-hook 'after-change-major-mode-hook #'display-line-numbers-mode)
  (unwind-protect
      (dolist (mode 9s-common-test-modes)
        (9s-test-with-mode-buffer mode (9s-common-test-long-line-text)
          (should (equal (cons mode display-line-numbers-mode)
                         (cons mode nil)))))
    (remove-hook 'after-change-major-mode-hook #'display-line-numbers-mode)))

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

(defconst 9s-common-test-files '("long.9sasm" "long.9score")
  "File names that select each mode under test.")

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
(ert-deftest 9s-mode-common/global-so-long-mode-applies-the-user-action ()
  (9s-common-test-with-global-so-long
    (dolist (file 9s-common-test-files)
      (9s-common-test-with-file-buffer file (9s-common-test-long-line-text)
        (should (equal (cons file major-mode)
                       (cons file 'so-long-mode)))))))

(ert-deftest 9s-mode-common/global-so-long-mode-with-all-targets-applies-the-user-action ()
  (9s-common-test-with-global-so-long
    (let ((so-long-target-modes t))
      (dolist (file 9s-common-test-files)
        (9s-common-test-with-file-buffer file (9s-common-test-long-line-text)
          (should (equal (cons file major-mode)
                         (cons file 'so-long-mode))))))))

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
    (dolist (file 9s-common-test-files)
      (9s-common-test-with-file-buffer file (9s-common-test-long-line-text)
        (so-long-revert)
        (should (equal (list file (derived-mode-p '9s-asm-mode '9s-core-mode)
                             (bound-and-true-p so-long-minor-mode))
                       (list file major-mode nil)))))))

(defun 9s-common-test-messages-since (start)
  "Return the text that the *Messages* buffer got after position START."
  (with-current-buffer (messages-buffer)
    (buffer-substring-no-properties start (point-max))))

(defun 9s-common-test-messages-end ()
  "Return the end position of the *Messages* buffer."
  (with-current-buffer (messages-buffer) (point-max)))

;; With `so-long-inhibit', a file-local mode stops so-long.  The mode
;; then keeps all its features, as the user selected, and it shows a
;; warning in *Messages*.
(ert-deftest 9s-mode-common/so-long-inhibit-keeps-the-features-with-a-warning ()
  (9s-common-test-with-global-so-long
    (let ((so-long-file-local-mode-function #'so-long-inhibit))
      (dolist (case '(("long.9sasm" . "9s-asm") ("long.9score" . "9s-core")))
        (let ((start (9s-common-test-messages-end))
              (text (concat ";; -*- mode: " (cdr case) " -*-\n"
                            (9s-common-test-long-line-text))))
          (9s-common-test-with-file-buffer (car case) text
            (should (equal (list (car case)
                                 (bound-and-true-p so-long-minor-mode)
                                 (and (string-match-p
                                       "Warning: .*very long lines"
                                       (9s-common-test-messages-since start))
                                      t))
                           (list (car case) nil t)))))))))

;; The flag that stops so-long stays in the buffer after `set-auto-mode'.
;; A later direct call of the mode must not read it.
(ert-deftest 9s-mode-common/so-long-inhibit-then-direct-call-reduces ()
  (9s-common-test-with-global-so-long
    (let ((so-long-file-local-mode-function #'so-long-inhibit))
      (dolist (case '(("long.9sasm" . "9s-asm") ("long.9score" . "9s-core")))
        (let ((text (concat ";; -*- mode: " (cdr case) " -*-\n"
                            (9s-common-test-long-line-text))))
          (9s-common-test-with-file-buffer (car case) text
            (funcall major-mode)
            (should (equal (cons (car case)
                                 (bound-and-true-p so-long-minor-mode))
                           (cons (car case) t)))))))))

(ert-deftest 9s-mode-common/global-so-long-mode-without-target-reduces ()
  (9s-common-test-with-global-so-long
    (let ((so-long-target-modes nil))
      (dolist (file 9s-common-test-files)
        (9s-common-test-with-file-buffer file (9s-common-test-long-line-text)
          (should (equal (list file (derived-mode-p 'so-long-mode)
                               (bound-and-true-p so-long-minor-mode))
                         (list file nil t))))))))

(provide '9s-mode-common-test)
;;; 9s-mode-common-test.el ends here
