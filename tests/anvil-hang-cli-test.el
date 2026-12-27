;;; anvil-hang-cli-test.el --- CLI regressions for anvil-hang -*- lexical-binding: t; -*-

(require 'ert)

(defconst anvil-hang-cli-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory load-file-name))))

(ert-deftest anvil-hang-explicit-gdb-does-not-fall-back-to-proc ()
  (let* ((script (expand-file-name "bin/anvil-hang" anvil-hang-cli-test--root))
         (python (executable-find "python3"))
         (temporary (make-temp-file "anvil-hang-test-" t))
         (proc-root (expand-file-name "proc" temporary))
         (task (expand-file-name "4242/task/4242" proc-root))
         (empty-bin (expand-file-name "empty-bin" temporary)))
    (unwind-protect
        (progn
          (make-directory task t)
          (make-directory empty-bin t)
          (with-temp-file (expand-file-name "4242/status" proc-root)
            (insert "Name: worker\nState: R (running)\n"))
          (let ((process-environment (copy-sequence process-environment)))
            (setenv "PATH" empty-bin)
            (setenv "ANVIL_PROC_ROOT" proc-root)
            (with-temp-buffer
              (let ((status (process-file
                             python nil t nil script "4242" "--method" "gdb"
                             "--interval" "0.01")))
                (should (= status 2))
                (should (string-match-p "gdb is not installed" (buffer-string)))))))
      (delete-directory temporary t))))

(provide 'anvil-hang-cli-test)
;;; anvil-hang-cli-test.el ends here
