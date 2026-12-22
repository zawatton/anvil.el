;;; tool-host.el --- Confined MCP tool host for code mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs inside the bubblewrap sandbox built by tool_host.py.  Reads one
;; request per stdin line, "ROOT JSON-RPC" where ROOT names the git root of
;; the call or is "-", and writes one JSON-RPC reply per stdout line.

;;; Code:

(require 'json)
(require 'seq)
(dolist (feature '(anvil-server anvil-server-commands anvil-file anvil-sexp
                                anvil-defs anvil-git))
  (require feature))

(defvar tool-host--indexed nil)

(defconst tool-host--tools
  '("file-read" "file-outline" "code-extract-pattern" "sexp-read-file"
    "defs-search" "defs-references" "git-log" "git-diff-names")
  "The only tools served; the enabled modules register many more.")

(defun tool-host--check-request (root method name arguments)
  "Refuse anything but a call of an approved tool with plain arguments."
  (unless (and (equal method "tools/call") (member name tool-host--tools))
    (error "tool-host: tool is not served"))
  (unless (or (equal root "-")
              (and (string-match-p "\\`[A-Za-z0-9_-]+\\'" root)
                   (file-directory-p (concat "/scratch/git/" root))))
    (error "tool-host: unknown git root"))
  (dolist (key '(from to))
    (let ((value (alist-get key arguments)))
      (when (and (stringp value) (string-prefix-p "-" value))
        (error "tool-host: revision looks like an option")))))

(defun tool-host--check-paths (arguments)
  "Refuse file ARGUMENTS that do not resolve to somewhere below /roots/.
The broker checks this too.  Here it keeps the object stores and the
scratch directory out of reach of the file tools."
  (dolist (key '(path file))
    (let ((value (alist-get key arguments)))
      (when (and value
                 (not (and (stringp value)
                           (string-prefix-p "/roots/" (file-truename value)))))
        (error "tool-host: path is outside the granted roots")))))

(defun tool-host--reply (line)
  "Return the JSON-RPC reply for request LINE."
  (unless (string-match "\\`\\([^ ]+\\) " line)
    (error "tool-host: malformed request"))
  (let* ((root (match-string 1 line))
         (json (substring line (match-end 0)))
         (request (json-parse-string json :object-type 'alist))
         (params (alist-get 'params request))
         (name (alist-get 'name params))
         (process-environment
          (if (equal root "-")
              process-environment
            (append (list (concat "GIT_DIR=/scratch/git/" root)
                          (concat "GIT_WORK_TREE=/roots/" root))
                    process-environment))))
    (tool-host--check-request root (alist-get 'method request) name
                              (alist-get 'arguments params))
    (tool-host--check-paths (alist-get 'arguments params))
    (when (and (member name '("defs-search" "defs-references"))
               (not tool-host--indexed))
      ;; This index dies with the host, so it never needs to reach the disk.
      ;; Syncing after each file took most of a 30-second run on slow disks.
      (anvil-defs--execute (anvil-defs--ensure-db) "PRAGMA synchronous = OFF")
      (anvil-defs-index-rebuild)
      (setq tool-host--indexed t))
    (anvil-server-process-jsonrpc json "emacs-eval")))

(defun tool-host-run ()
  "Serve requests until stdin closes."
  (set-language-environment "UTF-8")
  (setq shell-file-name "/bin/sh"
        anvil-defs-index-db-path "/scratch/defs.db"
        anvil-defs-paths (mapcar (lambda (name) (concat "/roots/" name))
                                 (directory-files "/roots" nil "\\`[^.]"))
        ;; Scratch copies in hidden directories would swamp the index.
        anvil-defs-exclude-patterns
        (cons "/\\.[^/]+/" anvil-defs-exclude-patterns))
  (anvil-file-enable)
  (anvil-sexp-enable)
  (anvil-defs-enable)
  (anvil-git-enable)
  (anvil-server-start)
  (princ "ready\n")
  (let (line)
    (while (setq line (ignore-errors (read-from-minibuffer "")))
      (let ((reply
             (condition-case err
                 (tool-host--reply line)
               (error
                (json-serialize
                 (list (cons 'jsonrpc "2.0")
                       (cons 'id 1)
                       (cons 'result
                             (list (cons 'isError t)
                                   (cons 'content
                                         (vector
                                          (list (cons 'type "text")
                                                (cons 'text
                                                      (error-message-string
                                                       err)))))))))))))
        (send-string-to-terminal
         (decode-coding-string (encode-coding-string reply 'utf-8) 'utf-8))
        (send-string-to-terminal "\n")))))

;;; tool-host.el ends here
