;;; anvil-affected-test.el --- explicit native test dependencies -*- lexical-binding: t; -*-
(require 'ert)

(defconst anvil-affected-test--script
  (expand-file-name "../bin/anvil-affected"
                    (file-name-directory load-file-name)))

(ert-deftest anvil-affected-explicit-include-finds-native-row ()
  (let ((repo (make-temp-file "anvil-affected-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory repo)))
          (make-directory "lisp")
          (make-directory "test")
          (should (= 0 (process-file "git" nil nil nil "init" "-q")))
          (should (= 0 (process-file "git" nil nil nil "config" "user.name" "Anvil Test")))
          (should (= 0 (process-file "git" nil nil nil "config" "user.email" "anvil-test@example.invalid")))
          (with-temp-file "lisp/changed.el" (insert "(defun changed-owner () 1)\n"))
          (with-temp-file "test/opaque-row.el" (insert "(native-id-row 56)\n"))
          (should (= 0 (process-file "git" nil nil nil "add" "lisp/changed.el" "test/opaque-row.el")))
          (should (= 0 (process-file "git" nil nil nil "commit" "-qm" "base")))
          (with-temp-file "lisp/changed.el" (insert "(defun changed-owner () 2)\n"))
          (let ((plain (with-temp-buffer
                         (let ((status (process-file "python3" nil t nil anvil-affected-test--script
                                                     "HEAD" "test/*.el")))
                           (cons status (buffer-string))))))
            (should (= 0 (car plain)))
            (should-not (string-match-p "test/opaque-row.el" (cdr plain))))
          (let ((included (with-temp-buffer
                            (let ((status (process-file "python3" nil t nil anvil-affected-test--script
                                                        "HEAD" "test/*.el"
                                                        "--include=test/opaque-row.el")))
                              (cons status (buffer-string))))))
            (should (= 0 (car included)))
            (should (string-match-p "test/opaque-row.el.*explicit include" (cdr included)))))
      (delete-directory repo t))))
