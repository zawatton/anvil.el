;;; anvil-defs-dotted-test.el --- dotted data does not drop a file -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'anvil-defs)

(ert-deftest anvil-defs-dotted-form-keeps-the-file ()
  "A dotted form headed by a defining symbol leaves the file indexed."
  (let* ((dir (make-temp-file "anvil-defs-src" t))
         (anvil-defs-index-db-path (make-temp-name (expand-file-name "anvil-defs-db" temporary-file-directory)))
         (anvil-defs--db nil)
         (anvil-defs--backend nil))
    (unwind-protect
        (progn
          (write-region "(setq heads '((defvar . 1) (defun . 2)))\n(defun anvil-defs-dotted-probe () 1)\n"
                        nil (expand-file-name "probe.el" dir))
          (let ((result (anvil-defs-index-rebuild (list dir))))
            (should (null (plist-get result :failed)))
            (should (anvil-defs--select (anvil-defs--ensure-db)
                                        "SELECT 1 FROM defs WHERE name='anvil-defs-dotted-probe'"))))
      (delete-directory dir t)
      (ignore-errors (delete-file anvil-defs-index-db-path)))))

(provide 'anvil-defs-dotted-test)
;;; anvil-defs-dotted-test.el ends here
