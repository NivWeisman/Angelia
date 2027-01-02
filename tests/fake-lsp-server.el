;;; -*- lexical-binding: t; -*-
;;; fake-lsp-server.el --- Tiny language server for test-lsp-mode.el

;; Started on the target as `emacs -Q --batch -l angelia-server.el -l THIS
;; -f angelia-server-main'.  LSP uses the same framing as Angelia, so the
;; Angelia server only needs a few LSP methods to pass for a language server.

(defvar fake-lsp-root nil "Workspace root URI the client sent.")

(defun fake-lsp-hash (&rest kv)
  (let ((h (make-hash-table :test #'equal)))
    (while kv (puthash (pop kv) (pop kv) h))
    h))

(angelia-server-register-method
 "initialize"
 (lambda (_conn params)
   (setq fake-lsp-root (gethash "rootUri" params))
   (fake-lsp-hash "capabilities" (fake-lsp-hash "definitionProvider" t
                                                "textDocumentSync" 1))))

(angelia-server-register-method
 "textDocument/definition"
 (lambda (_conn _params)
   (let ((pos (fake-lsp-hash "line" 0 "character" 0)))
     (fake-lsp-hash "uri" (concat fake-lsp-root "/b%20c.txt")
                    "range" (fake-lsp-hash "start" pos "end" pos)))))

;; The contents as the server sees them, and how often it was started.
(defvar fake-lsp-text nil)
(angelia-server-register-method
 "textDocument/didOpen"
 (lambda (_conn params)
   (setq fake-lsp-text (gethash "text" (gethash "textDocument" params)))))
(angelia-server-register-method
 "textDocument/didChange"
 (lambda (_conn params)
   (setq fake-lsp-text
         (gethash "text" (aref (gethash "contentChanges" params) 0)))))
(angelia-server-register-method
 "fake/state"
 (lambda (_conn _params) (fake-lsp-hash "pid" (emacs-pid) "text" fake-lsp-text)))

(angelia-server-register-method "shutdown" (lambda (&rest _) :null))
(dolist (m '("initialized" "exit" "textDocument/didClose" "textDocument/didSave"
             "workspace/didChangeConfiguration"
             "$/setTrace"))
  (angelia-server-register-method m #'ignore))

;;; fake-lsp-server.el ends here
