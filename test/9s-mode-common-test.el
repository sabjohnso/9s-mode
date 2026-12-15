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
  (dolist (mode 9s-common-test-modes)
    (let ((after-change-major-mode-hook (list #'display-line-numbers-mode)))
      (9s-test-with-mode-buffer mode (9s-common-test-long-line-text)
        (should (equal (cons mode display-line-numbers-mode)
                       (cons mode nil)))))))

(ert-deftest 9s-mode-common/long-line-gives-an-empty-imenu-index ()
  (dolist (mode 9s-common-test-modes)
    (let ((text (concat "(defn f () i64)\n(define (g) 1)\n"
                        (9s-common-test-long-line-text))))
      (should (equal (cons mode (9s-test-imenu-names mode text))
                     (cons mode nil))))))

(provide '9s-mode-common-test)
;;; 9s-mode-common-test.el ends here
