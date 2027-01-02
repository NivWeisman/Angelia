;;; -*- lexical-binding: t; -*-
;;; angelia-client-lsp.el --- LSP support for Angelia remote hosts

;; Provides eglot and lsp-mode integration so that language servers running
;; on a remote host can serve buffers visiting `/@angelia:HOST:/path' files.
;;
;; Each language server is a direct SSH stdio subprocess, over HOST's shared login:
;;   ssh HOST <login-wrapped lsp-command>
;; The remote command is built with `angelia-client--login-wrap' -- the same
;; wrapper Angelia uses for the server launch and every `ssh-run' -- so the
;; remote login environment (PATH, etc.) is loaded the way the host's actual
;; login shell loads it: csh/tcsh source ~/.login, zsh source ~/.zprofile, and
;; only sh/bash fall back to `bash --login'.  A hardcoded `bash --login -c'
;; (CLAUDE.md rule 5) silently fails to find the language server on PATH on
;; zsh/csh hosts -- which `brew shellenv' targets on modern macOS.
;; The language server's stdin/stdout carry Content-Length-framed LSP messages
;; directly; no Angelia JSON-RPC involvement in the data path.
;;
;; Usage example (init.el):
;;   (require 'angelia-client-lsp)
;;   (setq angelia-client-lsp-server-programs
;;         '((("user@remotehost" python-mode) . "pylsp")
;;           (("user@remotehost" rust-mode)   . "rust-analyzer")))
;;   (angelia-client-lsp-configure)

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client-files)
;; For `angelia-client--login-wrap': the language server launch must load the
;; remote login env the host's own shell way, not via a hardcoded `bash --login'.
(require 'angelia-client-deploy)

;; ---------------------------------------------------------------------------
;; URI mapping.
;;
;; Angelia path:  /@angelia:HOST:/remote/path
;; LSP URI:       file:///remote/path
;;
;; `angelia-client-files--parse' returns (HOST . REMOTE-PATH) where
;; REMOTE-PATH already has its leading slash, e.g. "/src/main.rs".
;; `angelia-client-files--make-path' reverses that.

(defun angelia-client-lsp--path-to-uri (path)
  "Convert /@angelia:HOST:/remote/path to file:///remote/path.
Returns nil when PATH is not an Angelia path (callers should fall through)."
  (when-let ((pair (angelia-client-files--parse path)))
    (let ((remote (cdr pair))
          (home (plist-get (gethash (car pair) angelia-client--host-info) :home)))
      ;; A language server cannot expand `~'.
      (when (and home (string-match-p "\\`~\\(/\\|\\'\\)" remote))
        (setq remote (concat home (substring remote 1))))
      (concat "file://"
              (replace-regexp-in-string
               "[^A-Za-z0-9/._~-]"
               (lambda (c) (mapconcat (lambda (b) (format "%%%02X" b))
                                      (encode-coding-string c 'utf-8) ""))
               remote t t)))))

(defun angelia-client-lsp--uri-to-path (host uri)
  "Convert a file:///remote/path URI to /@angelia:HOST:/remote/path.
Returns nil when URI does not start with \"file://\" (callers should fall through)."
  (when (string-prefix-p "file://" uri)
    ;; Drop "file://" (7 chars) to get "/remote/path", then undo %XX escapes.
    (angelia-client-files--make-path
     host
     (decode-coding-string
      (replace-regexp-in-string
       "%[0-9A-Fa-f][0-9A-Fa-f]"
       (lambda (m) (unibyte-string (string-to-number (substring m 1) 16)))
       (encode-coding-string (substring uri 7) 'utf-8) t t)
      'utf-8))))

;; ---------------------------------------------------------------------------
;; Process spawning.

(defun angelia-client-lsp--make-process (host lsp-command &rest args)
  "Spawn LSP-COMMAND on HOST via SSH and return the live process object.
ARGS are further `make-process' keywords and take precedence.
The remote command is built with `angelia-client--login-wrap', so HOST's own
login shell loads its login environment (PATH, etc.) before exec-ing the
language server -- the same path Angelia uses everywhere else.  LSP-COMMAND
must contain no single quotes (a csh login-wrap constraint)."
  (angelia-client--log "lsp: spawn host=%s cmd=%s" host lsp-command)
  ;; Apart from the messages: its log must not end up in the middle of one.
  (unless (plist-member args :stderr)
    (setq args (append args (list :stderr (get-buffer-create
                                           (format "*angelia-lsp-stderr<%s>*" host))))))
  (if-let ((conn (angelia-client--detached-conn host)))
      (angelia-client--make-detached-process
       conn (list "bash" "-c" lsp-command) "~"
       (append args (list :name (format "angelia-lsp<%s>" host)
                          :coding 'utf-8-emacs-unix :noquery t)))
    (angelia-client-lsp--make-ssh-process host lsp-command args)))

(defun angelia-client-lsp--make-ssh-process (host lsp-command args)
  "Run LSP-COMMAND on HOST over ssh, with ARGS as for `make-process'."
  ;; ssh is a local program: from a remote `default-directory' Emacs would ask
  ;; the file handler where to run it.
  (let ((default-directory temporary-file-directory)
        (process-adaptive-read-buffering nil)) ; or each short message waits
    (apply #'make-process
           (append
            args
            (list
             :name            (format "angelia-lsp<%s>" host)
             :command         (angelia-client--ssh-argv
                               host (angelia-client--login-wrap host lsp-command))
             :connection-type 'pipe
             ;; jsonrpc counts bytes in a multibyte buffer, so the process has to
             ;; decode; `binary' miscounts anything but ASCII.
             :coding          'utf-8-emacs-unix
             :noquery         t)))))

;; ---------------------------------------------------------------------------
;; Per-host process registry.
;;
;; Tracks live eglot LSP subprocesses per host so `angelia-client--on-shutdown'
;; can kill them when the parent Angelia connection drops.

(defvar angelia-client-lsp--processes (make-hash-table :test #'equal)
  "Hash-table: HOST string → list of live LSP subprocess process objects.")

(defun angelia-client-lsp--register-process (host proc)
  "Track PROC as an LSP subprocess owned by the Angelia connection to HOST.
A sentinel is attached that removes PROC from the registry when it exits."
  (let ((prior (gethash host angelia-client-lsp--processes))
        (existing-sentinel (process-sentinel proc)))
    (puthash host (cons proc prior) angelia-client-lsp--processes)
    (set-process-sentinel
     proc
     (lambda (p event)
       (angelia-client-lsp--deregister-process host p)
       (when (functionp existing-sentinel)
         (funcall existing-sentinel p event))))))

(defun angelia-client-lsp--deregister-process (host proc)
  "Remove PROC from the registry for HOST."
  (let ((updated (delq proc (gethash host angelia-client-lsp--processes))))
    (if updated
        (puthash host updated angelia-client-lsp--processes)
      (remhash host angelia-client-lsp--processes))))

(defun angelia-client-lsp--cleanup-host (host)
  "Kill every live LSP subprocess registered under HOST."
  (dolist (proc (gethash host angelia-client-lsp--processes))
    ;; One that stands for a process of a detached server outlives the link.
    (when (and (process-live-p proc) (not (process-get proc 'angelia-pipe)))
      (angelia-client--log "lsp: killing %s on Angelia disconnect of %s"
                           (process-name proc) host)
      (delete-process proc)))
  (remhash host angelia-client-lsp--processes))

;; ---------------------------------------------------------------------------
;; Eglot integration.

(with-eval-after-load 'eglot
  (require 'eieio)

  (defclass angelia-lsp-server (eglot-lsp-server)
    ((angelia-host
      :initarg     :angelia-host
      :accessor    angelia-lsp-server-host
      :documentation "The Angelia SSH host string for this language server."))
    :documentation
    "Eglot LSP server subclass for language servers on Angelia remote hosts.")

  ;; URI advice — `:around' wrappers that are no-ops for non-Angelia paths,
  ;; so they are safe to install globally.

  (defun angelia-client-lsp--eglot-path-to-uri (orig path &rest args)
    "Advice for `eglot--path-to-uri': translate /@angelia: paths to file:// URIs."
    (or (angelia-client-lsp--path-to-uri path) (apply orig path args)))

  (defun angelia-client-lsp--eglot-uri-to-path (orig uri)
    "Advice for `eglot--uri-to-path': restore /@angelia: prefix for file:// URIs."
    (let* ((server (ignore-errors
                     (and (fboundp 'eglot-current-server) (eglot-current-server))))
           (host   (and server
                        (eieio-object-p server)
                        (object-of-class-p server 'angelia-lsp-server)
                        (slot-value server 'angelia-host)))
           (result (and host (angelia-client-lsp--uri-to-path host uri))))
      (or result (funcall orig uri))))

  ;; Emacs 30 renamed both functions.
  (dolist (fn '(eglot--path-to-uri eglot-path-to-uri))
    (when (fboundp fn)
      (advice-add fn :around #'angelia-client-lsp--eglot-path-to-uri)))
  (dolist (fn '(eglot--uri-to-path eglot-uri-to-path))
    (when (fboundp fn)
      (advice-add fn :around #'angelia-client-lsp--eglot-uri-to-path)))

  (defun angelia-client-lsp-eglot-setup (host mode lsp-command)
    "Add an `eglot-server-programs' entry for MODE on HOST using LSP-COMMAND.
The entry uses `angelia-lsp-server' so that URI advice can recover the HOST
when translating file:// URIs back to /@angelia: paths."
    (add-to-list 'eglot-server-programs
                 `(,mode angelia-lsp-server
                         :angelia-host ,host
                         :process      ,(let ((h host) (c lsp-command))
                                          (lambda ()
                                            (let ((proc (angelia-client-lsp--make-process h c)))
                                              (angelia-client-lsp--register-process h proc)
                                              proc)))))))

;; ---------------------------------------------------------------------------
;; lsp-mode integration.
;;
;; lsp-mode accepts per-client path and URI closures, so those need no advice.
;; The client is marked remote and brings its own connection: lsp-mode's stdio
;; connection would start a local ssh "on the remote host" and look for the
;; server by probing the remote PATH.

(with-eval-after-load 'lsp-mode
  (defun angelia-client-lsp--same-host-p (orig f1 f2)
    "Advice for `lsp--files-same-host', which assumes remote means Tramp.
Compares hosts itself when F1 or F2 is an Angelia path, else calls ORIG."
    (let ((a (angelia-client-files--parse f1))
          (b (angelia-client-files--parse f2)))
      (if (or a b)
          (and a b (equal (car a) (car b)))
        (funcall orig f1 f2))))

  (when (fboundp 'lsp--files-same-host)
    (advice-add 'lsp--files-same-host :around #'angelia-client-lsp--same-host-p))

  (defun angelia-client-lsp--connection (host lsp-command)
    "Return an lsp-mode connection plist that runs LSP-COMMAND on HOST."
    (list :connect
          (lambda (filter sentinel name _environment-fn _workspace)
            (let* ((name (generate-new-buffer-name name))
                   (proc (angelia-client-lsp--make-process
                          host lsp-command
                          :name name
                          :buffer (get-buffer-create (format "*%s*" name))
                          :coding 'no-conversion
                          :filter filter
                          :sentinel sentinel
                          :stderr (get-buffer-create
                                   (format "*%s::stderr*" name)))))
              (angelia-client-lsp--register-process host proc)
              (cons proc proc)))
          ;; Whether the command exists shows when it starts; probing for it
          ;; would cost a round trip in every buffer.
          :test? (lambda () t)))

  (defun angelia-client-lsp-lsp-mode-setup (host mode lsp-command)
    "Register an lsp-mode client for MODE on HOST using LSP-COMMAND."
    (lsp-register-client
     (make-lsp-client
      :server-id      (intern (format "angelia-lsp-%s-%s" host mode))
      :new-connection (angelia-client-lsp--connection host lsp-command)
      :major-modes    (list mode)
      :remote?        t
      :priority       10
      :activation-fn  (lambda (file-name buffer-mode)
                        (and file-name
                             (equal host (car (angelia-client-files--parse file-name)))
                             (provided-mode-derived-p buffer-mode mode)))
      :path->uri-fn   (lambda (path)
                        (or (angelia-client-lsp--path-to-uri path)
                            (lsp--path-to-uri-1 path)))
      :uri->path-fn   (lambda (uri)
                        (or (angelia-client-lsp--uri-to-path host uri)
                            (lsp--uri-to-path-1 uri)))))))

;; ---------------------------------------------------------------------------
;; Top-level configuration variable and helper.

(defvar angelia-client-lsp-server-programs nil
  "Alist of ((HOST MODE) . \"lsp-command\") entries for remote LSP servers.
HOST is an SSH destination string (same as passed to `angelia-client-connect').
MODE is a major-mode symbol.  \"lsp-command\" is the language server command
string as it would be typed on the remote host's shell.

Call `angelia-client-lsp-configure' after setting this variable.  Example:

  (setq angelia-client-lsp-server-programs
        \\='(((\"user@remotehost\" python-mode) . \"pylsp\")
          ((\"user@remotehost\" rust-mode)   . \"rust-analyzer\")))
  (angelia-client-lsp-configure)")

(defun angelia-client-lsp-configure ()
  "Register all entries in `angelia-client-lsp-server-programs' with eglot and lsp-mode.
Safe to call multiple times; defers registration until the relevant package loads."
  (pcase-dolist (`((,host ,mode) . ,cmd) angelia-client-lsp-server-programs)
    (with-eval-after-load 'eglot
      (angelia-client-lsp-eglot-setup host mode cmd))
    (with-eval-after-load 'lsp-mode
      (angelia-client-lsp-lsp-mode-setup host mode cmd))))

;;;###autoload
(defun angelia-client-lsp-configure-from-server (host)
  "Configure LSP for HOST from the programs its server config declared.
Queries `server/lsp-programs' (populated by `angelia-server-register-lsp' in the
injected config) and registers each MODE -> COMMAND for this host via the same
machinery as `angelia-client-lsp-server-programs'.  The LSP processes still
launch client-side over ssh; this only carries the per-host *policy*."
  (interactive (list (angelia-client--read-host "Configure LSP from host: ")))
  (let* ((resp (angelia-client-call host 'server/lsp-programs nil))
         (programs (plist-get resp :programs))
         (added 0))
    ;; jsonrpc decodes the JSON object as a plist with keyword keys, e.g.
    ;; (:python-mode "pylsp" :rust-mode "rust-analyzer").
    (while programs
      (let* ((mode (intern (substring (symbol-name (car programs)) 1)))
             (cmd (cadr programs)))
        (when (stringp cmd)
          (setf (alist-get (list host mode) angelia-client-lsp-server-programs
                           nil nil #'equal)
                cmd)
          (cl-incf added))
        (setq programs (cddr programs))))
    (when (> added 0) (angelia-client-lsp-configure))
    (angelia-client--log "lsp: configured %d program(s) from %s" added host)
    added))

(provide 'angelia-client-lsp)
;;; angelia-client-lsp.el ends here
