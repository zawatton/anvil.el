;;; anvil-sexp-parens-test.el --- nested-parens-check reports  -*- lexical-binding: t; -*-

(require 'ert)
(require 'anvil-sexp)

(ert-deftest anvil-sexp-parens-test-extra-closer-with-unclosed-definition ()
  "A stray closer is reported although a later definition is also unclosed."
  (let ((file (make-temp-file "parens" nil ".el"
                              "(defun a ()\n  (b)))\n\n(defun c ()\n  (d\n")))
    (unwind-protect
        (let ((report (anvil-sexp--tool-nested-check file)))
          (should (string-match-p "line 2, column 7: unmatched parenthesis" report))
          (should (string-match-p "line 4, column 1: c does not end" report)))
      (delete-file file))))

;;; anvil-sexp-parens-test.el ends here
