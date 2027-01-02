;;; anvil-org-body.el --- Bounds of an Org heading's own body -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 zawatton

;; This file is part of anvil.el.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; `org-end-of-meta-data' with its FULL argument also skips blank lines,
;; so under a heading without a body it stops on the next heading, and
;; whatever looks for the end of the body from there finds the end of
;; that heading's.  Tools that read or edit a body get its bounds here.

;;; Code:

(require 'org)
(require 'subr-x)

(defun anvil-org-body-bounds ()
  "Return (BEG . END) around the body of the Org heading at point.
The body is the heading's own text: what follows its planning line,
drawers, clock lines and blank lines, up to the next heading of any
level or the end of the buffer.  BEG equals END when there is none."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point))))
      (org-end-of-meta-data t)
      (cons (point) end))))

(defun anvil-org-body-open (end text)
  "Make room for TEXT under the heading without a body that ends at END.
Move point to where TEXT goes, one blank line below the heading's
planning line or drawers, and return TEXT as the lines to insert
there: no blank line before them, and a newline after the last.
Blank lines that set off the next heading stay in front of it.
If TEXT is blank, leave the buffer alone and return an empty string."
  (goto-char end)
  (if (string-blank-p text)
      ""
    (skip-chars-backward " \t\n")
    (forward-line 1)
    (unless (bolp)
      (insert "\n"))
    (insert "\n")
    (concat (string-remove-suffix
             "\n" (string-trim-left text "\\(?:[ \t]*\n\\)+"))
            "\n")))

(provide 'anvil-org-body)
;;; anvil-org-body.el ends here
