;;; anvil-runtime-time-test.el --- Time polyfill regressions -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'cl-lib)

(defconst anvil-runtime-time-test--polyfill-file
  (expand-file-name "../scripts/anvil-runtime-polyfills.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun anvil-runtime-time-test--polyfill ()
  "Return the polyfill `seconds-to-time' as a function, without installing it."
  (with-temp-buffer
    (insert-file-contents anvil-runtime-time-test--polyfill-file)
    (goto-char (point-min))
    (search-forward "(defun seconds-to-time ")
    (goto-char (match-beginning 0))
    (let ((form (read (current-buffer))))
      (eval `(lambda ,(nth 2 form) ,@(nthcdr 4 form)) t))))

(ert-deftest anvil-runtime-time-test-seconds-to-time-matches-emacs ()
  (let ((polyfill (anvil-runtime-time-test--polyfill)))
    (dolist (seconds '(0 1 65535 65536 1798859825 1.5 1798859825.25 0.4 -1 -1.5))
      (should (equal (cons seconds (funcall polyfill seconds))
                     (cons seconds (time-convert seconds 'list)))))
    (should (equal (funcall polyfill '(27448 9777 0 0)) '(27448 9777 0 0)))
    (should (= (length (funcall polyfill nil)) 4))))

(provide 'anvil-runtime-time-test)
;;; anvil-runtime-time-test.el ends here
