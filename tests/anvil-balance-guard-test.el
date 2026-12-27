(require 'ert)
(require 'anvil-file)
(require 'anvil-sexp)

(defun balance-test--set-file (file)
  (with-temp-file file (insert "(defun balance-target () 42)\n")))

(defun balance-test--refused-and-restored (file thunk)
  (let ((err (condition-case e (progn (funcall thunk) nil) (error e))))
    (should err)
    (should (or (string-match-p "column [0-9]+" (error-message-string err))
                (string-match-p "[0-9]+, [0-9]+" (error-message-string err))))
    (should (equal "(defun balance-target () 42)\n"
                   (with-temp-buffer (insert-file-contents file) (buffer-string))))))

(ert-deftest balance-test-file-replace-string ()
  (let ((file (make-temp-file "balance-test-" nil ".el")))
    (unwind-protect
        (progn
          (balance-test--set-file file)
          (balance-test--refused-and-restored
           file (lambda () (anvil-file--tool-replace-string file "42)" "42))" "1")))
          (anvil-file--tool-replace-string file "42)" "42))" "1" "t")
          (should (anvil-sexp--balance-error-at-file file)))
      (delete-file file))))

(ert-deftest balance-test-file-batch ()
  (let ((file (make-temp-file "balance-test-" nil ".el"))
        (ops "[{\"op\":\"append\",\"content\":\")\"}]"))
    (unwind-protect
        (progn
          (balance-test--set-file file)
          (balance-test--refused-and-restored
           file (lambda () (anvil-file--tool-batch file ops)))
          (anvil-file--tool-batch file ops "t")
          (should (anvil-sexp--balance-error-at-file file)))
      (delete-file file))))

(ert-deftest balance-test-nested-replace ()
  (let ((file (make-temp-file "balance-test-" nil ".el")))
    (unwind-protect
        (progn
          (balance-test--set-file file)
          (balance-test--refused-and-restored
           file (lambda () (anvil-sexp--tool-nested-replace
                            file "balance-target" "(defun balance-target () 42))")))
          (anvil-sexp--tool-nested-replace
           file "balance-target" "(defun balance-target () 42))" nil "t")
          (should (anvil-sexp--balance-error-at-file file)))
      (delete-file file))))

(ert-deftest anvil-balance-guard-leaves-other-files-alone ()
  "Only Lisp files are guarded: text may hold a lone parenthesis."
  (let ((file (make-temp-file "anvil-guard-" nil ".md" "item\n")))
    (unwind-protect
        (progn
          (anvil-sexp--with-balance-guard
           file nil (lambda () (write-region "1) item\n" nil file nil 'silent)))
          (should (equal "1) item\n"
                         (with-temp-buffer (insert-file-contents file) (buffer-string)))))
      (delete-file file))))
