;;; anvil-sexp-nested-ert-deftest-test.el --- ert-deftest forms -*- lexical-binding: t; -*-
(require 'ert)
(require 'anvil-sexp)

(ert-deftest anvil-sexp-nested-finds-ert-deftest ()
  (let ((dir (make-temp-file "anvil-nested" t)))
    (unwind-protect
        (let ((file (expand-file-name "x-test.el" dir)))
          (with-temp-file file
            (insert "(ert-deftest x-one ()\n  (should t))\n"))
          (should (equal (anvil-sexp--nested-file dir "x-one") file))
          (with-temp-buffer
            (insert-file-contents file)
            (with-syntax-table emacs-lisp-mode-syntax-table
              (let ((b (anvil-sexp--nested-bounds "x-one")))
                (should (string-prefix-p
                         "(ert-deftest x-one"
                         (buffer-substring-no-properties (car b) (cdr b))))))))
      (delete-directory dir t))))

(ert-deftest anvil-sexp-nested-finds-inline-quoted-defun ()
  (with-temp-buffer
    (insert "(defconst quoted '(seq (defun nested-target (x) x)))\n")
    (with-syntax-table emacs-lisp-mode-syntax-table
      (let* ((bounds (anvil-sexp--nested-bounds "nested-target"))
             (text (buffer-substring-no-properties (car bounds) (cdr bounds))))
        (should (string-prefix-p "(defun nested-target" text))
        (should (string-suffix-p "(x) x)" text))))))
