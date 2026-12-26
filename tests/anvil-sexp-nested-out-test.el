;;; anvil-sexp-nested-out-test.el --- nested-defun-read out=  -*- lexical-binding: t; -*-

(require 'ert)
(require 'anvil-sexp)

(ert-deftest anvil-sexp-nested-read-writes-out-file ()
  (let ((in (make-temp-file "nr-in" nil ".el" "(progn\n  (defun zz (a) a))\n"))
        (out (make-temp-file "nr-out" nil ".el")))
    (unwind-protect
        (progn
          (should (string-match-p "written to" (anvil-sexp--tool-nested-read in "zz" out)))
          (should (equal (with-temp-buffer (insert-file-contents out) (buffer-string))
                         ";; -*- lexical-binding: t; -*-\n(defun zz (a) a)\n")))
      (delete-file in)
      (delete-file out))))
