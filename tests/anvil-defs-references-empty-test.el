;;; anvil-defs-references-empty-test.el --- empty references say what is left out -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'anvil-defs)

(ert-deftest anvil-defs-references-empty-test ()
  (cl-letf (((symbol-function 'anvil-defs-references) (lambda (&rest _) nil)))
    (should (string-match-p "nested-callers"
                            (format "%s" (anvil-defs--tool-references "foo")))))
  (cl-letf (((symbol-function 'anvil-defs-references) (lambda (&rest _) '((:name "foo")))))
    (should-not (string-match-p "nested-callers"
                                (format "%s" (anvil-defs--tool-references "foo"))))))

;;; anvil-defs-references-empty-test.el ends here
