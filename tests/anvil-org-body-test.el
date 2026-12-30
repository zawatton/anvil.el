;;; anvil-org-body-test.el --- ERT for the bounds of a heading's body -*- lexical-binding: t; -*-

;;; Commentary:

;; `org-end-of-meta-data' also skips blank lines, so from a heading
;; without a body it stops on the next heading.  Every tool that looked
;; for the end of the body from there read or edited that heading, and
;; reported success for the one it was asked about.
;;
;; These tests run each tool that needs a heading's body on headings
;; without one, whatever follows them, and check the whole file.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'anvil)
(require 'anvil-org)
(require 'anvil-file)

(defconst anvil-org-body-test--drawers
  (concat "SCHEDULED: <2026-01-05 Mon>\n"
          ":PROPERTIES:\n:ID:       id-a\n:END:\n"
          ":LOGBOOK:\n- Note taken\n:END:\n")
  "Planning line and drawers of the heading under test.")

(defconst anvil-org-body-test--next
  (concat ":PROPERTIES:\n:ID:       id-b\n:END:\n"
          ":LOGBOOK:\n- Note taken\n:END:\n"
          "B body\n")
  "Text of the next heading, whose LOGBOOK holds the same line.")

(defconst anvil-org-body-test--empty-headings
  (let ((drawers anvil-org-body-test--drawers)
        (next anvil-org-body-test--next)
        (planning "SCHEDULED: <2026-01-05 Mon>\n"))
    `(("drawers, then a sibling"
       ,(concat "* A\n" drawers "* B\n" next)
       ,(concat "* A\n" drawers "\nNEW\n* B\n" next))
      ("drawers and a blank line, then a sibling"
       ,(concat "* A\n" drawers "\n* B\n" next)
       ,(concat "* A\n" drawers "\nNEW\n\n* B\n" next))
      ("drawers, then a child"
       ,(concat "* A\n" drawers "** B\n" next)
       ,(concat "* A\n" drawers "\nNEW\n** B\n" next))
      ("drawers and blank lines, then a child"
       ,(concat "* A\n" drawers "\n\n** B\n" next)
       ,(concat "* A\n" drawers "\nNEW\n\n\n** B\n" next))
      ("drawers at the end of the file"
       ,(concat "* A\n" drawers)
       ,(concat "* A\n" drawers "\nNEW\n"))
      ("drawers at the end of a file without a final newline"
       ,(concat "* A\n" (string-trim-right drawers "\n"))
       ,(concat "* A\n" drawers "\nNEW\n"))
      ("planning line, then a sibling"
       ,(concat "* A\n" planning "* B\n" next)
       ,(concat "* A\n" planning "\nNEW\n* B\n" next))
      ("heading line only, then a sibling"
       ,(concat "* A\n* B\n" next)
       ,(concat "* A\n\nNEW\n* B\n" next))
      ("heading line only, then a child"
       ,(concat "* A\n** B\n" next)
       ,(concat "* A\n\nNEW\n** B\n" next))
      ("heading line only at the end of the file"
       "* A\n"
       "* A\n\nNEW\n")
      ("heading line only at the end of a file without a final newline"
       "* A"
       "* A\n\nNEW\n")))
  "Files whose heading A has no body, as (DESCRIPTION BEFORE AFTER).
AFTER is the file once \"NEW\" is the body of A.")

(defun anvil-org-body-test--read (path)
  "Return PATH's contents without the ID drawer a tool added."
  (with-temp-buffer
    (insert-file-contents path)
    (string-replace ":PROPERTIES:\n:ID:       new-id\n:END:\n" ""
                    (buffer-string))))

(defmacro anvil-org-body-test--with-org (content &rest body)
  "Run BODY with PATH bound to a temp Org file holding CONTENT."
  (declare (indent 1) (debug (form body)))
  `(let* ((path (make-temp-file "anvil-org-body-test" nil ".org" ,content))
          (anvil-org-allowed-files (list path))
          (anvil-org-allowed-files-enabled t)
          (org-id-track-globally nil))
     (cl-letf (((symbol-function 'org-id-new) (lambda (&rest _) "new-id")))
       (unwind-protect
           (progn ,@body)
         (delete-file path)))))

(defmacro anvil-org-body-test--each-empty-heading (&rest body)
  "Run BODY for each file of `anvil-org-body-test--empty-headings'.
BODY sees the temp file as PATH and its texts as BEFORE and AFTER."
  (declare (indent 0) (debug (body)))
  `(pcase-dolist (`(,description ,before ,after)
                  anvil-org-body-test--empty-headings)
     (ignore before after)
     (ert-info (description :prefix "File: ")
       (anvil-org-body-test--with-org before
         ,@body))))

(defun anvil-org-body-test--uri (path title)
  "Return the URI of the top-level heading TITLE in PATH."
  (concat "org-headline://" path "#" title))

(defun anvil-org-body-test--edit (path old-body new-body &optional replace-all)
  "Edit the body of A in PATH through the `org-edit-body' tool.
OLD-BODY, NEW-BODY and REPLACE-ALL are the tool's arguments."
  (json-parse-string
   (anvil-org--tool-edit-body
    (anvil-org-body-test--uri path "A") old-body new-body replace-all)
   :object-type 'alist))

;;;; --- bounds -------------------------------------------------------------

(ert-deftest anvil-org-body-test-bounds-stop-at-shallower-heading ()
  "An empty heading ends where a heading of a higher level starts."
  (with-temp-buffer
    (insert "* P\n** A\n" anvil-org-body-test--drawers "\n* B\nB body\n")
    (org-mode)
    (goto-char (point-min))
    (search-forward "** A")
    (let ((start (point))
          (next (save-excursion (search-forward "* B") (match-beginning 0))))
      (should (equal (cons next next) (anvil-org-body-bounds)))
      (should (= start (point))))))

(ert-deftest anvil-org-body-test-open-keeps-heading-without-title ()
  "The space that makes a line of stars a heading stays on its line."
  (dolist (after '("" "\n" "\n* B\n"))
    (with-temp-buffer
      (insert "* " after)
      (org-mode)
      (goto-char (point-min))
      (insert (anvil-org-body-open (cdr (anvil-org-body-bounds)) "NEW"))
      (should (equal (concat "* \n\nNEW\n" (string-remove-prefix "\n" after))
                     (buffer-string))))))

;;;; --- org-edit-body ------------------------------------------------------

(ert-deftest anvil-org-body-test-tool-edit-fills-empty-heading ()
  "An empty old_body adds the text to the heading that was asked for."
  (anvil-org-body-test--each-empty-heading
    (should (eq t (alist-get 'success
                             (anvil-org-body-test--edit path "" "NEW"))))
    (should (equal after (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-tool-edit-spacing-ignores-boundary-newlines ()
  "Newlines around the new text do not add up with the blank line."
  (anvil-org-body-test--each-empty-heading
    (anvil-org-body-test--edit path "" "\n\nNEW\n")
    (should (equal after (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-tool-edit-keeps-first-line-indentation ()
  "Indentation of the text's first line is part of the text."
  (anvil-org-body-test--with-org "* A\n* B\n"
    (anvil-org-body-test--edit path "" "\n  - item\n  - item")
    (should (equal "* A\n\n  - item\n  - item\n* B\n"
                   (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-tool-edit-empty-text-changes-nothing ()
  "Adding no text to an empty heading leaves the file as it was."
  (anvil-org-body-test--each-empty-heading
    (anvil-org-body-test--edit path "" "")
    (should (equal (string-trim-right before "\n")
                   (string-trim-right (anvil-org-body-test--read path)
                                      "\n")))))

(ert-deftest anvil-org-body-test-tool-edit-refuses-old-body-on-empty-heading ()
  "A non-empty old_body never matches the text of another heading.
Both headings hold the same LOGBOOK line, as in the reported case."
  (anvil-org-body-test--each-empty-heading
    (dolist (old-body '("- Note taken\n:END:" "- Note taken" "B body"))
      (let ((err (should-error (anvil-org-body-test--edit path old-body "NEW")
                               :type 'anvil-server-tool-error)))
        (should (equal "Node has no body content" (cadr err))))
      (should (equal before (anvil-org-body-test--read path))))))

(ert-deftest anvil-org-body-test-tool-edit-refuses-empty-old-body-on-body ()
  "An empty old_body is refused where there is a body to replace."
  (anvil-org-body-test--with-org "* A\n\nA body\n* B\n"
    (let ((err (should-error (anvil-org-body-test--edit path "" "NEW")
                             :type 'anvil-server-tool-error)))
      (should (equal "Cannot use empty old_body with non-empty body"
                     (cadr err))))))

(ert-deftest anvil-org-body-test-tool-edit-keeps-next-heading-on-its-line ()
  "Replacing the end of a body with its newline spares the next heading."
  (dolist (next '("* B\n" "** B\n"))
    (dolist (replace-all '(nil t))
      (ert-info ((format "%S, replace_all %s" next replace-all))
        (anvil-org-body-test--with-org (concat "* A\nfirst\nlast\n" next)
          (anvil-org-body-test--edit path "last\n" "NEW" replace-all)
          (should (equal (concat "* A\nfirst\nNEW\n" next)
                         (anvil-org-body-test--read path)))
          (anvil-org-body-test--edit path "first\nNEW\n" "" replace-all)
          (should (equal (concat "* A\n" next)
                         (anvil-org-body-test--read path))))))))

;;;; --- anvil-file: edit, append, read -------------------------------------

(ert-deftest anvil-org-body-test-file-edit-fills-empty-heading ()
  "`anvil-org-edit-body' gives an empty heading its first body."
  (anvil-org-body-test--each-empty-heading
    (anvil-org-edit-body path '("A") "NEW")
    (should (equal after (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-file-edit-empty-text-changes-nothing ()
  "Clearing the body of an empty heading leaves the file as it was."
  (anvil-org-body-test--each-empty-heading
    (anvil-org-edit-body path '("A") "")
    (should (equal before (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-file-edit-replaces-own-body-only ()
  "`anvil-org-edit-body' replaces the body up to the next heading.
A line of stars without a space after them is text, not a heading."
  (anvil-org-body-test--with-org
      (concat "* A\n" anvil-org-body-test--drawers
              "\nA body\n**\nstill A\n** B\n" anvil-org-body-test--next)
    (anvil-org-edit-body path '("A") "NEW")
    (should (equal (concat "* A\n" anvil-org-body-test--drawers
                           "\nNEW\n** B\n" anvil-org-body-test--next)
                   (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-file-append-fills-empty-heading ()
  "`anvil-org-append-to-heading' gives an empty heading its first body."
  (anvil-org-body-test--each-empty-heading
    (let ((result (anvil-org-append-to-heading path '("A") "NEW")))
      (should (= (length "NEW\n") (plist-get result :appended-bytes))))
    (should (equal after (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-file-append-follows-own-body ()
  "`anvil-org-append-to-heading' appends before the next heading."
  (anvil-org-body-test--with-org "* A\nA body\n** B\nB body\n"
    (anvil-org-append-to-heading path '("A") "NEW")
    (should (equal "* A\nA body\nNEW\n** B\nB body\n"
                   (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-file-read-empty-heading ()
  "A heading without a body reads as empty, not as the next heading."
  (anvil-org-body-test--each-empty-heading
    (let ((data (anvil-org-read-headline path '("A"))))
      (should (equal "A" (plist-get data :title)))
      (should (equal "" (plist-get data :body)))
      (should (equal (and (string-search "** B" before) '("B"))
                     (plist-get data :children-titles))))))

(ert-deftest anvil-org-body-test-file-read-own-body-only ()
  "The body that is read stops before the next heading."
  (dolist (next '("* B\n" "** B\n"))
    (anvil-org-body-test--with-org
        (concat "* A\n" anvil-org-body-test--drawers "\nA body\n\n"
                next anvil-org-body-test--next)
      (should (equal "A body"
                     (plist-get (anvil-org-read-by-id path "id-a") :body))))))

;;;; --- org-add-todo, position "first" -------------------------------------

(defun anvil-org-body-test--add-first (path)
  "Add the heading New as the first child of A in PATH."
  (anvil-org--tool-add-todo
   "New" "TODO" (anvil-org-body-test--uri path "A") nil nil nil "first"))

(ert-deftest anvil-org-body-test-add-first-child-of-empty-heading ()
  "The first child of an empty heading goes right before the next heading."
  (anvil-org-body-test--each-empty-heading
    (anvil-org-body-test--add-first path)
    (should (equal (if (string-match "^\\*+ B" before)
                       (replace-match "** TODO New\n\\&" t nil before)
                     (concat (string-trim-right before "\n") "\n** TODO New\n"))
                   (anvil-org-body-test--read path)))))

(ert-deftest anvil-org-body-test-add-first-child-leaves-parent-its-body ()
  "The parent's body stays the parent's when it gets a first child."
  (pcase-dolist (`(,before ,after)
                 '(("* A\nA body\n** B\nB body\n"
                    "* A\nA body\n** TODO New\n** B\nB body\n")
                   ("* A\nA body\n* B\nB body\n"
                    "* A\nA body\n** TODO New\n* B\nB body\n")
                   ("* A\nA body\n"
                    "* A\nA body\n** TODO New\n")))
    (ert-info (before :prefix "File: ")
      (anvil-org-body-test--with-org before
        (anvil-org-body-test--add-first path)
        (should (equal after (anvil-org-body-test--read path)))))))

(provide 'anvil-org-body-test)
;;; anvil-org-body-test.el ends here
