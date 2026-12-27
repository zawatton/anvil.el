(require 'ert)
(require 'anvil-defs)

(ert-deftest anvil-defs-collect-files-accepts-comma-separated-paths ()
  (let* ((one (make-temp-file "anvil-defs-one-" t))
         (two (make-temp-file "anvil-defs-two-" t))
         (file-one (expand-file-name "one.el" one))
         (file-two (expand-file-name "two.el" two)))
    (unwind-protect
        (progn
          (with-temp-file file-one (insert "(defun one () nil)\n"))
          (with-temp-file file-two (insert "(defun two () nil)\n"))
          (let ((files (anvil-defs--collect-files (concat one "," two))))
            (should (member file-one files))
            (should (member file-two files))))
      (delete-directory one t)
      (delete-directory two t))))

(provide (quote anvil-defs-roots-test))
