;;; 9s.el --- Major modes for the 9s language family  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: languages

;;; Commentary:

;; This file is the entry point of the 9s modes.  Require `9s' to get
;; all the 9s major modes:
;;
;;   (require '9s)
;;
;; - `9s-asm-mode' edits 9s/asm files (extension .9sasm).
;; - `9s-core-mode' edits 9s/core files (extension .9score).

;;; Code:

(require '9s-asm-mode)
(require '9s-core-mode)

(provide '9s)
;;; 9s.el ends here
