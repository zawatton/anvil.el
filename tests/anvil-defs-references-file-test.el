;;; anvil-defs-references-file-test.el --- file filter of defs-references  -*- lexical-binding: t; -*-

(require 'ert)
(require 'anvil-defs)

(ert-deftest anvil-defs-references-file-filter ()
  "`:file' keeps only the references in matching paths."
  (let* ((root (make-temp-file "anvil-defs-ref" t))
         (anvil-defs-index-db-path (expand-file-name "index.db" root))
         (anvil-defs-paths (list root)))
    (unwind-protect
        (progn
          (dolist (name '("one.el" "two.el"))
            (with-temp-file (expand-file-name name root)
              (insert "(defun " (file-name-base name) " () (ignore))\n")))
          (anvil-defs-index-rebuild)
          (should (= 2 (length (anvil-defs-references "ignore"))))
          (let ((hits (anvil-defs-references "ignore" :file "two.el")))
            (should (= 1 (length hits)))
            (should (string-suffix-p "two.el" (plist-get (car hits) :file))))
          (should-not (anvil-defs-references "ignore" :file "three.el")))
      (delete-directory root t))))

;;; anvil-defs-references-file-test.el ends here
