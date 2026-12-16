;;; 9s-test.el --- Tests for the 9s entry file  -*- lexical-binding: t; -*-

;;; Commentary:

;; A user requires only the feature `9s' to get the two 9s modes.  The
;; other test files load the modes themselves, so these tests start a
;; new Emacs that loads nothing but `9s'.

;;; Code:

(require 'ert)

(defconst 9s-entry-test-directory
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "The directory that holds the source files of the 9s modes.")

(defun 9s-entry-test-in-new-emacs (form)
  "Return the value of FORM in a new Emacs that only requires `9s'."
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil t nil
            "--batch" "-Q" "-L" 9s-entry-test-directory
            "--eval" "(setq load-prefer-newer t)"
            "--eval" "(require '9s)"
            "--eval" (format "(prin1 %S)" form))))
      (should (equal (list status (buffer-string))
                     (list 0 (buffer-string))))
      (car (read-from-string
            (buffer-substring (line-beginning-position) (point-max)))))))

(ert-deftest 9s-entry/require-gives-both-modes ()
  (should (equal (9s-entry-test-in-new-emacs
                  '(list (fboundp '9s-asm-mode) (fboundp '9s-core-mode)))
                 '(t t))))

(ert-deftest 9s-entry/require-selects-the-mode-of-each-file ()
  (should (equal (9s-entry-test-in-new-emacs
                  '(mapcar (lambda (file)
                             (assoc-default file auto-mode-alist
                                            #'string-match))
                           '("a.9sasm" "a.9score")))
                 '(9s-asm-mode 9s-core-mode))))

(provide '9s-test)
;;; 9s-test.el ends here
