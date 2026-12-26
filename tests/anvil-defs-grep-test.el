;;; anvil-defs-grep-test.el --- defs-grep -*- lexical-binding: t; -*-

(require 'ert)
(require 'anvil-defs)

(ert-deftest anvil-defs-grep-finds-a-literal-in-a-quoted-table ()
  (let* ((dir (make-temp-file "defs-grep" t))
         (anvil-defs-index-db-path (expand-file-name "index.db" dir))
         (anvil-defs--db nil)
         (anvil-defs--backend nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.el" dir)
            (insert "(defconst table\n  '((:lit \"ptr-call\") 1))\n(defun f () nil)\n"))
          (anvil-defs-index-rebuild (list dir))
          (let ((hits (anvil-defs-grep "(:lit \"ptr-call\")")))
            (should (= (length hits) 1))
            (should (= (plist-get (car hits) :line) 2))
            (should (equal (plist-get (car hits) :context) "table")))
          (should-not (anvil-defs-grep "ptr-call" :path "no-such-file")))
      (delete-directory dir t))))

;;; anvil-defs-grep-test.el ends here
