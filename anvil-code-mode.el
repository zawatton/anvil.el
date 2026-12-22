;;; anvil-code-mode.el --- Confined code-mode MCP bootstrap -*- lexical-binding: t; -*-
;;; anvil-audit: tools-wrapped-at-registration
;; Only register explicitly in a lane; never load into the owner daemon.
(require 'anvil-server)
(require 'json)
(require 'cl-lib)
(defconst anvil-code-mode--server-id "anvil-code-mode")
(defconst anvil-code-mode--directory
  (expand-file-name "code-mode" (file-name-directory (or load-file-name buffer-file-name))))
(defvar anvil-code-mode-config nil "Owner-created absolute JSON policy path.")
(defun anvil-code-mode--call (name arguments)
  "Invoke the isolated supervisor with NAME and typed ARGUMENTS."
  (unless (and anvil-code-mode-config (file-name-absolute-p anvil-code-mode-config))
    (error "Set a lane-local anvil-code-mode-config first"))
  (with-temp-buffer
    (insert (json-encode `((name . ,name) (arguments . ,arguments))))
    (unless (zerop (call-process-region
                   (point-min) (point-max) "python3" t t nil
                   (expand-file-name "server.py" anvil-code-mode--directory)
                   "--server-id" anvil-code-mode--server-id
                   "--config" anvil-code-mode-config "--once"))
      (error "Code supervisor failed"))
    (let ((json-object-type 'hash-table) (json-false :json-false))
      (json-read-from-string (buffer-string)))))
(defun anvil-code-mode--run (&optional program workspace expected_revision output_bytes deadline skill handle symbol)
  "Run PROGRAM in a confined worker.
MCP Parameters:
  program - Optional Elisp expression, at most 32 KiB.
  skill - gate-summary, regexp-census, or definition-callers; exclusive with program.
  handle - Granted input handle for skill.
  symbol - Exact function name for definition-callers.
  workspace - Optional workspace capability.
  expected_revision - Optional API revision guard.
  output_bytes - Entire output cap, 512 to 16384 bytes.
  deadline - Wall deadline, 1 to 30 seconds."
  (anvil-code-mode--call
   "anvil-code-run"
   (append (when program `((program . ,program)))
           (when skill `((skill . ,skill)))
           (when handle `((handle . ,handle)))
           (when symbol `((symbol . ,symbol)))
           (when workspace `((workspace . ,workspace)))
           (when expected_revision `((expected_revision . ,expected_revision)))
           (when output_bytes `((output_bytes . ,output_bytes)))
           (when deadline `((deadline . ,deadline))))))
(defun anvil-code-mode--search (query &optional source)
  "Search QUERY in the API/skill catalog.
MCP Parameters:
  query - Name, intent or description fragment.
  source - Include helper source for acquisition."
  (anvil-code-mode--call "anvil-code-search"
                         `((query . ,query) (source . ,(if (eq source t) t :json-false)))))
(defun anvil-code-mode-enable ()
  "Register the lane-only bootstrap under the matching server id."
  (let* ((json-object-type 'alist) (json-array-type 'list) (json-false :json-false)
         (schemas (json-read-file (expand-file-name "tools.json" anvil-code-mode--directory))))
    (dolist (tool '(("anvil-code-run" . anvil-code-mode--run)))
      (anvil-server-register-tool
       (anvil-server-encode-handler (cdr tool)) :id (car tool)
       :schema (let ((schema (copy-tree (alist-get 'inputSchema (cl-find (car tool) schemas :key (lambda (s) (alist-get 'name s)) :test #'equal)))))
                 (setf (alist-get 'properties schema)
                       (mapcar (lambda (p) (cons (symbol-name (car p)) (cdr p)))
                               (alist-get 'properties schema)))
                 (setf (alist-get 'required schema) (vconcat (alist-get 'required schema)))
                 schema)
       :server-id anvil-code-mode--server-id :read-only t
       :description (alist-get 'description (cl-find (car tool) schemas :key (lambda (s) (alist-get 'name s)) :test #'equal))))))
(provide 'anvil-code-mode)
