;;; Fixture: (sample "comment")
(defun sample (x)
  "Do not count (sample nil) in a string."
  x)
(defun caller ()
  (sample 1)
  '(sample 2)
  (quote (sample 3))
  (funcall #'sample 4))
