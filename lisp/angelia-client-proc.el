;;; -*- lexical-binding: t; -*-
;;; angelia-client-proc.el --- Remote PTY processes over Angelia

;; Client surface for `proc/start' & friends.  A process handle wraps the
;; server-issued session id and the ON-OUTPUT / ON-EXIT callbacks registered
;; against it; everything else (send, resize, signal, close) becomes a thin
;; RPC wrapper.
;;
;; A minimal `angelia-client-term-mode' buffer adapter is included so
;; `M-x angelia-client-term' works for interactive smoke-testing.  It is
;; deliberately small -- output is appended raw (no ANSI emulation), keys
;; are forwarded one-event-at-a-time.  Users who want full PTY behaviour
;; (colors, cursor addressing, alternate screens, arrow keys for line
;; editing) can write their own adapter on top of the API below.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client)
(require 'angelia-client-env)

;; ---------------------------------------------------------------------------
;; Process handle.

(cl-defstruct (angelia-client-proc
               (:constructor angelia-client-proc--create))
  "Bookkeeping for one remote process session."
  host session pid on-output on-exit buffer
  (exited nil))

(defun angelia-client-proc-live-p (handle)
  "Return non-nil if HANDLE's remote process hasn't reported `exit' yet."
  (and (angelia-client-proc-p handle)
       (not (angelia-client-proc-exited handle))))

(defun angelia-client-proc--register (conn handle)
  "Register session callbacks for HANDLE on CONN (replaying queued events).
Shared by `angelia-client-proc-start' and `angelia-client-proc-reattach':
`output' chunks are base64-decoded into ON-OUTPUT, the terminal `exit'
event becomes the ON-EXIT plist, and `end' (which also covers a transport
drop closed on our side) marks the handle dead."
  (let ((session (angelia-client-proc-session handle)))
    (angelia-client-register-session
     conn session
     (lambda (kind p)
       (pcase kind
         ("output"
          (when (angelia-client-proc-on-output handle)
            (condition-case err
                (funcall (angelia-client-proc-on-output handle)
                         (base64-decode-string (plist-get p :data)))
              (error
               (angelia-client--log-error
                (format "proc on-output session=%s" session) err)))))
         ("exit"
          (setf (angelia-client-proc-exited handle) t)
          (when (angelia-client-proc-on-exit handle)
            (condition-case err
                (funcall (angelia-client-proc-on-exit handle)
                         (list :code (plist-get p :code)
                               :signal (plist-get p :signal)
                               :event (plist-get p :event)))
              (error
               (angelia-client--log-error
                (format "proc on-exit session=%s" session) err)))))))
     (lambda (_p)
       (setf (angelia-client-proc-exited handle) t)))))

;; ---------------------------------------------------------------------------
;; Lifecycle.

(defcustom angelia-client-default-persistence-backend 'dtach
  "Default backend symbol used when `angelia-client-proc-start' is called
with `:persist' but no `:backend'.  One of `dtach', `tmux', `screen'."
  :type '(choice (const dtach) (const tmux) (const screen))
  :group 'angelia)

(defun angelia-client-proc--backend-string (backend)
  "Normalise BACKEND (symbol or string) to its wire-format string form."
  (cond ((null backend) nil)
        ((symbolp backend) (symbol-name backend))
        ((stringp backend) backend)
        (t (error "angelia: unknown backend value %S" backend))))

(cl-defun angelia-client-proc-start (host argv
                                          &key cwd env rows cols
                                          persist backend
                                          on-output on-exit buffer)
  "Spawn a PTY-backed process on HOST running ARGV; return a handle.
ON-OUTPUT, when non-nil, is called with each chunk of bytes received
from the remote PTY (as a unibyte string).  ON-EXIT, when non-nil, is
called once with `(:code N|nil :signal STR|nil :event STR)' on
termination.  CWD / ENV / ROWS / COLS are optional spawn parameters.

PERSIST, when set, names a persisted session that survives the SSH
connection: the remote spawns the process under a wrapper backend
(dtach/tmux/screen).  BACKEND selects which wrapper -- defaults to
`angelia-client-default-persistence-backend' (`dtach' out of the box).
When PERSIST is nil, BACKEND is ignored."
  (let* ((conn (angelia-client-connection host))
         (params (make-hash-table :test #'equal)))
    (puthash "argv" (vconcat argv) params)
    (when cwd  (puthash "cwd"  cwd  params))
    (when env
      (let ((h (make-hash-table :test #'equal)))
        (cl-loop for (k v) on env by #'cddr
                 do (puthash (if (keywordp k) (substring (symbol-name k) 1) k)
                             v h))
        (puthash "env" h params)))
    (when rows (puthash "rows" rows params))
    (when cols (puthash "cols" cols params))
    (when persist
      (puthash "persist" persist params)
      (puthash "backend"
               (angelia-client-proc--backend-string
                (or backend angelia-client-default-persistence-backend))
               params))
    (let* ((result (angelia-client--request conn 'proc/start params))
           (session (plist-get result :session))
           (pid (plist-get result :pid)))
      (unless (stringp session)
        (signal 'angelia-client-session-error
                (list :host host :method 'proc/start :result result)))
      (let ((handle (angelia-client-proc--create
                     :host host :session session :pid pid
                     :on-output on-output :on-exit on-exit
                     :buffer buffer)))
        (angelia-client-proc--register conn handle)
        (angelia-client--log
         "proc started: host=%s session=%s pid=%s argv=%S"
         host session pid argv)
        handle))))

(defun angelia-client-proc--params-for (handle)
  "Return a fresh params hash carrying just the session id from HANDLE."
  (let ((p (make-hash-table :test #'equal)))
    (puthash "session" (angelia-client-proc-session handle) p)
    p))

(defun angelia-client-proc-send (handle data)
  "Send DATA (a string of bytes) to the PTY stdin of HANDLE.
DATA may be unibyte or multibyte; multibyte is encoded as UTF-8."
  (let ((bytes (if (multibyte-string-p data)
                   (encode-coding-string data 'utf-8 t)
                 data))
        (p (angelia-client-proc--params-for handle)))
    (puthash "data" (base64-encode-string bytes t) p)
    (angelia-client-call (angelia-client-proc-host handle) 'proc/input p)))

(defun angelia-client-proc-resize (handle rows cols)
  "Resize the remote PTY for HANDLE to ROWS by COLS."
  (let ((p (angelia-client-proc--params-for handle)))
    (puthash "rows" rows p)
    (puthash "cols" cols p)
    (angelia-client-call (angelia-client-proc-host handle) 'proc/resize p)))

(defun angelia-client-proc-signal (handle signal)
  "Send SIGNAL (string like \"TERM\") to the remote process of HANDLE."
  (let ((p (angelia-client-proc--params-for handle)))
    (puthash "signal" signal p)
    (angelia-client-call (angelia-client-proc-host handle) 'proc/signal p)))

(defun angelia-client-proc-close (handle)
  "Close HANDLE's session.  Kills the remote process via session cleanup."
  (let ((host (angelia-client-proc-host handle))
        (session (angelia-client-proc-session handle)))
    (when (and host session)
      (angelia-client-close-session host session))
    (setf (angelia-client-proc-exited handle) t)))

;; ---------------------------------------------------------------------------
;; Minimal term-mode-like buffer adapter.
;;
;; Output is appended raw (no ANSI emulation, no cursor addressing).  Each
;; self-inserting key sends its character.  RET sends "\n"; backspace sends
;; `\x7f' (DEL).  C-c is bound to send SIGINT; C-d sends EOT.

(defvar-local angelia-client-term--handle nil
  "The `angelia-client-proc' handle backing the current term buffer.")

(defun angelia-client-term--send-keys ()
  "Forward `this-command-keys' to the buffer's `angelia-client-proc' handle."
  (interactive)
  (when angelia-client-term--handle
    (let* ((keys (this-command-keys))
           (str (cond
                 ((stringp keys) keys)
                 ((vectorp keys)
                  (mapconcat (lambda (k)
                               (cond ((characterp k) (string k))
                                     ((eq k 'return) "\r")
                                     ((eq k 'tab) "\t")
                                     ((eq k 'backspace) "\x7f")
                                     (t "")))
                             keys ""))
                 (t ""))))
      (when (> (length str) 0)
        (angelia-client-proc-send angelia-client-term--handle str)))))

(defun angelia-client-term-send-interrupt ()
  "Send SIGINT to the term buffer's remote process."
  (interactive)
  (when angelia-client-term--handle
    (angelia-client-proc-signal angelia-client-term--handle "INT")))

(defvar angelia-client-term-mode-map
  (let ((m (make-keymap)))
    (suppress-keymap m)
    (dotimes (k 128)
      (when (>= k 32)                            ; printable ASCII
        (define-key m (vector k) #'angelia-client-term--send-keys)))
    (define-key m (kbd "RET") #'angelia-client-term--send-keys)
    (define-key m (kbd "TAB") #'angelia-client-term--send-keys)
    (define-key m (kbd "DEL") #'angelia-client-term--send-keys)
    (define-key m (kbd "C-c C-c") #'angelia-client-term-send-interrupt)
    (define-key m (kbd "C-c C-d") (lambda () (interactive)
                                    (angelia-client-proc-send
                                     angelia-client-term--handle "\x04")))
    m)
  "Keymap for `angelia-client-term-mode'.")

(define-derived-mode angelia-client-term-mode fundamental-mode "AngeliaTerm"
  "Minimal append-only terminal-like buffer backed by a remote angelia process.
No ANSI emulation; users who want a real terminal should write a richer
adapter on top of `angelia-client-proc-start'."
  (setq buffer-read-only nil
        truncate-lines t))

;;;###autoload
(defun angelia-client-term (host argv)
  "Open an `angelia-client-term-mode' buffer running ARGV on HOST.
ARGV is a list of strings (e.g. `(\"bash\")' or `(\"top\" \"-n\" \"1\")')."
  (interactive
   (list (read-string "Host: " "localhost")
         (split-string-and-unquote (read-string "Command: " "bash"))))
  (let* ((buf (generate-new-buffer
               (format "*angelia-term:%s:%s*" host (car argv))))
         handle)
    (with-current-buffer buf (angelia-client-term-mode))
    (setq handle
          (angelia-client-proc-start
           host argv
           :buffer buf
           :on-output
           (lambda (bytes)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (save-excursion
                   (goto-char (point-max))
                   (let ((inhibit-read-only t))
                     (insert (decode-coding-string bytes 'utf-8 t)))))))
           :on-exit
           (lambda (info)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (let ((inhibit-read-only t))
                   (goto-char (point-max))
                   (insert (format
                            "\n[angelia: process exited code=%S signal=%S]\n"
                            (plist-get info :code)
                            (plist-get info :signal)))))))))
    (with-current-buffer buf
      (setq-local angelia-client-term--handle handle))
    (switch-to-buffer buf)
    handle))

;; ---------------------------------------------------------------------------
;; Persistence: list / reattach / detach / kill.

(defun angelia-client-proc-list-persisted (host &optional backend)
  "Return the persisted sessions on HOST as a list of plists.
Each element is `(:name STR :backend STR :alive BOOL)'.  When BACKEND is
non-nil, the server restricts the listing to that backend."
  (let ((p (make-hash-table :test #'equal)))
    (when backend
      (puthash "backend"
               (angelia-client-proc--backend-string backend) p))
    (let* ((result (angelia-client-call host 'proc/list-persisted p))
           (sessions (plist-get result :sessions)))
      (mapcar (lambda (s)
                (list :name (plist-get s :name)
                      :backend (plist-get s :backend)
                      :alive (eq (plist-get s :alive) t)))
              (append sessions nil)))))

(cl-defun angelia-client-proc-reattach (host name backend
                                             &key on-output on-exit buffer)
  "Open a fresh PTY session re-entering persisted NAME under BACKEND on HOST.
BACKEND may be nil, in which case the server picks its first available
backend (dtach > tmux > screen), mirroring `angelia-client-proc-start's
persist defaulting.  Callbacks behave exactly as `angelia-client-proc-start'.
Returns a handle."
  (let* ((conn (angelia-client-connection host))
         (params (make-hash-table :test #'equal)))
    (puthash "name" name params)
    (when backend
      (puthash "backend" (angelia-client-proc--backend-string backend) params))
    (let* ((result (angelia-client--request conn 'proc/reattach params))
           (session (plist-get result :session))
           (pid (plist-get result :pid)))
      (unless (stringp session)
        (signal 'angelia-client-session-error
                (list :host host :method 'proc/reattach :result result)))
      (let ((handle (angelia-client-proc--create
                     :host host :session session :pid pid
                     :on-output on-output :on-exit on-exit
                     :buffer buffer)))
        (angelia-client-proc--register conn handle)
        (angelia-client--log
         "proc reattached: host=%s session=%s pid=%s name=%s backend=%s"
         host session pid name backend)
        handle))))

(defun angelia-client-proc-detach (handle)
  "Close HANDLE's local PTY session but leave the persisted process running.
Functionally identical to `angelia-client-proc-close' for non-persisted
processes (i.e. it ends the wrapped connector, and the backend keeps the
underlying CMD alive only when there is one)."
  (let ((p (make-hash-table :test #'equal)))
    (puthash "session" (angelia-client-proc-session handle) p)
    (when-let ((conn (gethash (angelia-client-proc-host handle)
                              angelia-client--connections)))
      (angelia-client-deregister-session
       conn (angelia-client-proc-session handle)))
    (condition-case err
        (angelia-client-call (angelia-client-proc-host handle) 'proc/detach p 5)
      (error
       (angelia-client--log-error
        (format "proc/detach session=%s"
                (angelia-client-proc-session handle))
        err)))
    (setf (angelia-client-proc-exited handle) t)))

(defun angelia-client-proc-kill-persisted (host name backend)
  "Tear down persisted NAME on BACKEND on HOST via the backend's kill hook."
  (let ((p (make-hash-table :test #'equal)))
    (puthash "name" name p)
    (puthash "backend" (angelia-client-proc--backend-string backend) p)
    (angelia-client-call host 'proc/kill-persisted p)
    nil))

;; ---------------------------------------------------------------------------
;; Non-PTY one-shot exec (sync + async).  Used by process-file /
;; start-file-process / insert-directory in `angelia-client-files.el'.

(defcustom angelia-client-exec-timeout 600
  "Seconds before a synchronous `angelia-client--exec' gives up waiting."
  :type 'integer
  :group 'angelia)

(cl-defun angelia-client--exec (host argv &key cwd env stdin timeout)
  "Run ARGV on HOST without a PTY; return a plist (:exit N :stdout S :stderr S).
ARGV is a list of strings.  CWD is the remote working directory.  ENV is a
plist or alist of extra variables.  STDIN, when non-nil, is a string of
bytes piped to the process's stdin.  Output is buffered and returned as
unibyte strings; for unbounded output use the async path instead."
  (let* ((conn (angelia-client-connection host))
         (params (make-hash-table :test #'equal))
         (stdout-acc '())
         (stderr-acc '())
         (exit-info nil))
    (puthash "argv" (vconcat argv) params)
    (when cwd (puthash "cwd" cwd params))
    (when-let ((mode (and cwd (angelia-client-env--mode))))
      (puthash "project-env" mode params))
    (when env
      (let ((h (make-hash-table :test #'equal)))
        (cl-loop for (k v) on env by #'cddr
                 do (puthash (if (keywordp k) (substring (symbol-name k) 1) k)
                             v h))
        (puthash "env" h params)))
    (when stdin
      (let ((bytes (if (multibyte-string-p stdin)
                       (encode-coding-string stdin 'utf-8 t)
                     stdin)))
        (puthash "stdin" (base64-encode-string bytes t) params)))
    (let* ((result (angelia-client--request conn 'proc/exec params))
           (session (plist-get result :session)))
      (unless (stringp session)
        (signal 'angelia-client-session-error
                (list :host host :method 'proc/exec :result result)))
      (angelia-client-register-session
       conn session
       (lambda (kind p)
         (pcase kind
           ("env" (angelia-client-env--event host p))
           ("stdout"
            (push (base64-decode-string (plist-get p :data))
                  stdout-acc))
           ("stderr"
            (push (base64-decode-string (plist-get p :data))
                  stderr-acc))
           ("exit"
            (setq exit-info
                  (list :code (plist-get p :code)
                        :signal (plist-get p :signal)
                        :event (plist-get p :event))))))
       (lambda (_p)
         (unless exit-info
           (setq exit-info '(:code nil :signal nil)))))
      (angelia-client--await-session
       conn (lambda () exit-info) (or timeout angelia-client-exec-timeout)
       (format "proc/exec %S" argv)
       (lambda () (angelia-client-close-session host session)))
      ;; The command may have changed files after the request was answered.
      (unless angelia-client--read-only (angelia-client--note-change))
      (let ((stdout (apply #'concat (nreverse stdout-acc)))
            (stderr (apply #'concat (nreverse stderr-acc)))
            (code (plist-get exit-info :code)))
        (list :exit (cond ((integerp code) code)
                          ((plist-get exit-info :signal) -1)
                          (t -1))
              :signal (plist-get exit-info :signal)
              :stdout stdout
              :stderr stderr)))))

(defun angelia-client--finish-process (proc info)
  "End PROC, which stands for a remote process, as INFO, its exit event, says.
Its sentinel gets the message it would get for a local process."
  (let* ((code (plist-get info :code))
         (sig (plist-get info :signal))
         (s (process-sentinel proc))
         (event (cond ((and sig (not (eq sig :null))) (format "signal %s\n" sig))
                      ((and (integerp code) (zerop code)) "finished\n")
                      (t (format "exited abnormally with code %S\n" code)))))
    (process-put proc 'angelia-exit-code (and (integerp code) code))
    (process-put proc 'angelia-signal sig)
    ;; Or the sentinel would run twice.
    (set-process-sentinel proc #'ignore)
    (when (process-live-p proc)
      (ignore-errors (delete-process proc)))
    (set-process-sentinel proc s)
    (when s
      (condition-case err
          (funcall s proc event)
        (error (angelia-client--log-error "remote process sentinel" err))))))

(cl-defun angelia-client--exec-async (host argv buffer name
                                           &key cwd env filter sentinel
                                           coding)
  "Spawn ARGV on HOST asynchronously; return a process-like handle.
The handle is a real `make-pipe-process' whose data is fed from remote
session events.  FILTER and SENTINEL are wired exactly as on a local
process: when bytes arrive we call FILTER (or the default inserter into
BUFFER); on `exit' we call SENTINEL with a TRAMP/Emacs-shaped event
string and delete the pipe (so `process-status' flips to closed and
`process-exit-status' on it is meaningful)."
  (let* ((conn (angelia-client-connection host))
         (proc (make-pipe-process
                :name name
                :buffer buffer
                :noquery t
                :coding (or coding 'binary)))
         (params (make-hash-table :test #'equal)))
    (when filter (set-process-filter proc filter))
    (when sentinel (set-process-sentinel proc sentinel))
    (puthash "argv" (vconcat argv) params)
    (when cwd (puthash "cwd" cwd params))
    (when-let ((mode (and cwd (angelia-client-env--mode))))
      (puthash "project-env" mode params))
    (when env
      (let ((h (make-hash-table :test #'equal)))
        (cl-loop for (k v) on env by #'cddr
                 do (puthash (if (keywordp k) (substring (symbol-name k) 1) k)
                             v h))
        (puthash "env" h params)))
    (let* ((result (angelia-client--request conn 'proc/exec params))
           (session (plist-get result :session))
           (pid (plist-get result :pid)))
      (unless (stringp session)
        (signal 'angelia-client-session-error
                (list :host host :method 'proc/exec :result result)))
      (process-put proc 'angelia-host host)
      (process-put proc 'angelia-session session)
      (process-put proc 'angelia-pid pid)
      ;; Deferred: callers set the sentinel or filter after this returns, and
      ;; the output and exit of a fast command may have arrived already.  Until
      ;; it is registered, the session's events stay queued.
      (angelia-client--defer
       #'angelia-client-register-session
       conn session
       (lambda (kind p)
         (pcase kind
           ("env" (angelia-client-env--event host p))
           ((or "stdout" "stderr")
                          (let ((bytes (base64-decode-string
                                        (plist-get p :data)))
                                (f (process-filter proc)))
                            (if f
                                (condition-case err
                                    (funcall f proc bytes)
                                  (error
                                   (angelia-client--log-error
                                    "exec-async filter" err)))
                              (let ((buf (process-buffer proc)))
                                (when (buffer-live-p buf)
                                  (with-current-buffer buf
                                    (let ((m (process-mark proc)))
                                      (save-excursion
                                        (goto-char (or (marker-position m)
                                                       (point-max)))
                                        (insert bytes)
                                        (set-marker m (point))))))))))
                         ("exit"
                          (angelia-client--finish-process proc p))))
       (lambda (_p) nil))
      proc)))

(defun angelia-client--exec-process-exit-status (proc)
  "Return PROC's effective exit status (the one our sentinel recorded)."
  (or (process-get proc 'angelia-exit-code) -1))

;; ---------------------------------------------------------------------------
;; Terminals for other packages.
;;
;; vterm, eat and others want a process object from `make-process' that behaves
;; like a local one on a pty: Emacs primitives send its input and set its window
;; size.  There are two ways to provide one:
;;
;; - Normally it is ssh itself on a local pty, with a pty on the host (`ssh -tt').
;;   It ends with the connection, like everything else then.
;; - With a detached server it must outlive ssh.  The program then runs on a pty of
;;   that server, and the local process only stands for it: `cat' on a raw pty,
;;   which hands what is typed back to us.  Output goes straight to its filter.

(defun angelia-client--tty-command (dir command)
  "Return the sh command that runs COMMAND, a list, in the remote DIR on a pty.
Environment variables that the caller has bound locally are passed on, as
`process-environment' would do for a local process.  Contains no single quotes."
  (let ((global (default-toplevel-value 'process-environment))
        seen env)
    (dolist (entry process-environment)
      (when (string-match "\\`\\([A-Za-z_][A-Za-z0-9_]*\\)\\(=\\(\\(?:.\\|\n\\)*\\)\\)?\\'"
                          entry)
        (let ((name (match-string 1 entry))
              (value (and (match-beginning 2) (match-string 3 entry))))
          (unless (or (member name seen)
                      (member entry global)
                      ;; What these say is about this machine.
                      (member name '("PATH" "HOME" "PWD" "SHELL" "TMPDIR")))
            (push (if value
                      (format "export %s=%s; " name (angelia-client--quote-arg value))
                    (format "unset %s; " name))
                  env))
          (push name seen))))
    (concat
     ;; As Emacs sets up a local pty.
     "stty -echo -onlcr 2>/dev/null; "
     (apply #'concat (nreverse env))
     (format "cd %s && exec %s" (angelia-client--quote-dir dir)
             (mapconcat #'angelia-client--quote-arg command " ")))))

(defun angelia-client--quote-arg (arg)
  "Quote ARG for sh without using single quotes; see `angelia-client--login-wrap'."
  (replace-regexp-in-string "\\\\?'" "\"$(printf \"\\\\047\")\""
                            (shell-quote-argument arg) t t))

(defun angelia-client--quote-dir (dir)
  "Quote the remote directory DIR for sh, leaving a leading ~ to it."
  (if (string-match "\\`\\(~[^/]*\\)\\(\\(?:.\\|\n\\)*\\)" dir)
      (let ((home (match-string 1 dir))
            (rest (match-string 2 dir)))
        (concat home (and (not (equal rest "")) (angelia-client--quote-arg rest))))
    (angelia-client--quote-arg dir)))

(defun angelia-client--make-tty-process (host dir args)
  "Implement `make-process' with ARGS, its plist, on a pty in DIR on HOST."
  (let* ((command (angelia-client--tty-command dir (plist-get args :command)))
         (default-directory temporary-file-directory)
         (args (copy-sequence args))
         (conn (or (angelia-client--existing-live-connection host)
                   (and angelia-client-persistent-server
                        (angelia-client--ready host)))))
    (setq args (plist-put args :file-handler nil))
    (setq args (plist-put args :connection-type 'pty))
    (if (and conn (angelia-client--conn-server-id conn))
        (angelia-client--make-detached-tty conn command args)
      (setq args (plist-put args :command
                            (angelia-client--ssh-argv
                             host (angelia-client--login-wrap-any host command) t)))
      (let ((proc (apply #'make-process args)))
        (process-put proc 'angelia-resize
                     ;; ssh passes the size on by itself, but may do so before the
                     ;; program has set its own; this makes it do so again.
                     (lambda (_rows _cols again)
                       (when (and again (process-live-p proc))
                         (signal-process proc 'SIGWINCH))))
        (letrec ((first (lambda (p &rest _)
                          (remove-function (process-filter p) first)
                          (angelia-client--tty-send-size p))))
          (add-function :before (process-filter proc) first))
        proc))))

(defun angelia-client--tty-send-size (proc)
  "Tell the terminal behind PROC the size Emacs last gave PROC, if any."
  (when-let ((size (process-get proc 'angelia-size)))
    (funcall (process-get proc 'angelia-resize) (car size) (cdr size) t)))

(defun angelia-client--note-window-size (proc rows cols)
  "Pass on that PROC, if it is a remote terminal, now has ROWS and COLS."
  (when-let ((resize (and (processp proc) (process-get proc 'angelia-resize))))
    (process-put proc 'angelia-size (cons rows cols))
    (funcall resize rows cols nil)))

(advice-add 'set-process-window-size :after #'angelia-client--note-window-size)

(defun angelia-client--make-detached-tty (conn command args)
  "Run COMMAND on a pty of the detached server behind CONN.
Return a local process that stands for it, made with ARGS."
  (let* ((host (angelia-client--conn-host conn))
         (name (plist-get args :name))
         (params (make-hash-table :test #'equal))
         session started ended
         (typed (make-pipe-process
                 :name (format "%s input" name) :noquery t :coding 'binary
                 :buffer nil
                 :filter (lambda (_p bytes)
                           (when session
                             (angelia-client--tty-input host session bytes)))
                 :sentinel (lambda (_p _event)
                             (when (and session (not ended)) ; killed here
                               (setq ended t)
                               (angelia-client--tty-close host conn session)))))
         (proc (progn
                 (setq args (plist-put args :stderr typed))
                 (setq args (plist-put args :command
                                       '("/bin/sh" "-c" "stty raw -echo; exec cat >&2")))
                 (apply #'make-process args))))
    (condition-case err
        (progn
          (puthash "argv" (vector "/bin/sh" "-c" command) params)
          (setq session (plist-get (angelia-client--request conn 'proc/start params)
                                   :session)))
      ((error quit)
       (set-process-sentinel proc #'ignore)
       (delete-process proc)
       (signal (car err) (cdr err))))
    (process-put proc 'angelia-host host)
    (process-put proc 'angelia-session session)
    (process-put proc 'angelia-resize
                 (lambda (rows cols _again)
                   (let ((p (make-hash-table :test #'equal)))
                     (puthash "session" session p)
                     (puthash "rows" rows p)
                     (puthash "cols" cols p)
                     (angelia-client--tty-request host 'proc/resize p))))
    ;; Deferred: callers set the terminal up after this returns.
    (angelia-client--defer
     #'angelia-client-register-session conn session
     (lambda (kind p)
       (pcase kind
         ("output"
          (angelia-client--tty-output proc (base64-decode-string (plist-get p :data)))
          (unless started
            (setq started t)
            (angelia-client--tty-send-size proc)))
         ("exit"
          (setq ended t)
          (if (process-get proc 'angelia-hold)
              (process-put proc 'angelia-held-exit p)
            (angelia-client--finish-process proc p)))))
     #'ignore)
    (angelia-client--log "terminal: host=%s session=%s" host session)
    proc))

(defun angelia-client--tty-output (proc bytes)
  "Give BYTES, output of a remote terminal, to the filter of PROC.
They are decoded as PROC's coding system says; a UTF-8 character that is cut in
two waits for its second half.  Nothing is delivered while output is on hold."
  (if (process-get proc 'angelia-hold)
      (process-put proc 'angelia-held (cons bytes (process-get proc 'angelia-held)))
    (let ((coding (or (car (process-coding-system proc)) 'binary)))
      (setq bytes (concat (process-get proc 'angelia-partial) bytes))
      (process-put proc 'angelia-partial nil)
      (when (and (eq 'utf-8 (coding-system-type coding))
                 (string-match "[\xc0-\xff][\x80-\xbf]*\\'" bytes))
        (let* ((at (match-beginning 0))
               (lead (aref bytes at)))
          (when (< (- (length bytes) at)
                   (cond ((>= lead #xf0) 4) ((>= lead #xe0) 3) (t 2)))
            (process-put proc 'angelia-partial (substring bytes at))
            (setq bytes (substring bytes 0 at)))))
      (when (process-live-p proc)
        (funcall (or (process-filter proc) #'internal-default-process-filter)
                 proc (decode-coding-string bytes coding t))))))

(defun angelia-client--tty-hold (proc hold)
  "Stop delivering the output of the remote terminal PROC, or go on if HOLD is nil."
  (process-put proc 'angelia-hold hold)
  (unless hold
    (let ((held (nreverse (process-get proc 'angelia-held)))
          (info (process-get proc 'angelia-held-exit)))
      (process-put proc 'angelia-held nil)
      (process-put proc 'angelia-held-exit nil)
      (when held (angelia-client--tty-output proc (apply #'concat held)))
      (when info (angelia-client--finish-process proc info)))))

(defun angelia-client--tty-request (host method params)
  "Send METHOD with PARAMS to HOST without waiting; return nil if it is away."
  (when-let ((conn (angelia-client--existing-live-connection host)))
    ;; An answer is due, so check the link if none comes.
    (unless (angelia-client--conn-asked conn)
      (setf (angelia-client--conn-asked conn) (float-time)))
    (angelia-client-async host method params nil #'ignore)
    t))

(defun angelia-client--tty-input (host session bytes)
  "Send BYTES, typed in a terminal, to SESSION on HOST.
While HOST is away they are dropped: nobody wants a command to run minutes after
it was typed."
  (let ((p (make-hash-table :test #'equal)))
    (puthash "session" session p)
    (puthash "data" (base64-encode-string bytes t) p)
    (unless (angelia-client--tty-request host 'proc/input p)
      (angelia-client--retry host)
      (message "angelia: no connection to %s; your typing was not sent" host))))

(defun angelia-client--tty-close (host conn session)
  "End SESSION on HOST, whose local process is gone.  CONN is where it began."
  (let ((now (angelia-client--existing-live-connection host))
        (link (gethash host angelia-client--links))
        (p (make-hash-table :test #'equal)))
    ;; A server we return to ends the sessions that we no longer know.
    (dolist (c (delq nil (list conn now (and link (angelia-client--link-prior link)))))
      (angelia-client-deregister-session c session))
    (puthash "session" session p)
    (angelia-client--tty-request host 'session/close p)))

(defun angelia-client--tty-resend-sizes (host)
  "Tell the terminals on HOST, which has come back, their sizes."
  (dolist (proc (process-list))
    (when (and (process-live-p proc)
               (process-get proc 'angelia-session)
               (equal host (process-get proc 'angelia-host))
               (process-get proc 'angelia-resize))
      (angelia-client--tty-send-size proc))))

(add-hook 'angelia-client-rejoin-functions #'angelia-client--tty-resend-sizes)

;; ---------------------------------------------------------------------------
;; M-x angelia-client-list-persisted -- tabulated browser.

(defvar-local angelia-client--lp-host nil
  "Host the current `angelia-client-list-persisted' buffer was opened against.")

(defun angelia-client--lp-current-row ()
  "Return (BACKEND-STR NAME-STR) for the row at point, or nil."
  (let ((entry (tabulated-list-get-entry)))
    (when entry
      (cons (aref entry 0) (aref entry 1)))))

(defun angelia-client-list-persisted-reattach ()
  "Reattach to the persisted session at point.  Spawns an `angelia-client-term'
buffer for the new PTY."
  (interactive)
  (let* ((row (angelia-client--lp-current-row))
         (backend (car row))
         (name (cdr row))
         (host angelia-client--lp-host)
         (buf (generate-new-buffer
               (format "*angelia-term:%s:%s/%s*" host backend name))))
    (with-current-buffer buf (angelia-client-term-mode))
    (let ((handle (angelia-client-proc-reattach
                   host name (intern backend)
                   :on-output
                   (lambda (bytes)
                     (when (buffer-live-p buf)
                       (with-current-buffer buf
                         (save-excursion
                           (goto-char (point-max))
                           (let ((inhibit-read-only t))
                             (insert (decode-coding-string bytes 'utf-8 t)))))))
                   :on-exit
                   (lambda (info)
                     (when (buffer-live-p buf)
                       (with-current-buffer buf
                         (let ((inhibit-read-only t))
                           (goto-char (point-max))
                           (insert
                            (format
                             "\n[angelia: reattached process exited code=%S signal=%S]\n"
                             (plist-get info :code)
                             (plist-get info :signal))))))))))
      (with-current-buffer buf
        (setq-local angelia-client-term--handle handle))
      (switch-to-buffer buf))))

(defun angelia-client-list-persisted-kill ()
  "Kill the persisted session at point via its backend's kill callback."
  (interactive)
  (let* ((row (angelia-client--lp-current-row))
         (backend (car row))
         (name (cdr row)))
    (when (yes-or-no-p (format "Kill persisted %s/%s on %s? "
                               backend name angelia-client--lp-host))
      (angelia-client-proc-kill-persisted
       angelia-client--lp-host name (intern backend))
      (angelia-client-list-persisted-refresh))))

(defun angelia-client-list-persisted-refresh ()
  "Re-fetch the persistence list and redraw the current buffer."
  (interactive)
  (when angelia-client--lp-host
    (let ((rows (mapcar (lambda (s)
                          (list nil
                                (vector (plist-get s :backend)
                                        (plist-get s :name)
                                        (if (plist-get s :alive)
                                            "alive" "dead"))))
                        (angelia-client-proc-list-persisted
                         angelia-client--lp-host))))
      (setq tabulated-list-entries rows)
      (tabulated-list-print t))))

(defvar angelia-client-list-persisted-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "RET") #'angelia-client-list-persisted-reattach)
    (define-key m (kbd "d")   #'angelia-client-list-persisted-kill)
    (define-key m (kbd "g")   #'angelia-client-list-persisted-refresh)
    m)
  "Keymap for `angelia-client-list-persisted-mode'.")

(define-derived-mode angelia-client-list-persisted-mode tabulated-list-mode
  "Angelia-Persisted"
  "Browse persisted angelia sessions across all backends."
  (setq tabulated-list-format
        [("Backend" 10 t) ("Name" 24 t) ("Status" 8 t)])
  (tabulated-list-init-header))

;;;###autoload
(defun angelia-client-list-persisted (host)
  "Open a buffer listing the persisted sessions on HOST across all backends.
Bindings: RET reattaches, `d' kills, `g' refreshes."
  (interactive (list (read-string "Host: " "localhost")))
  (let ((buf (get-buffer-create (format "*angelia-persisted:%s*" host))))
    (with-current-buffer buf
      (angelia-client-list-persisted-mode)
      (setq angelia-client--lp-host host)
      (angelia-client-list-persisted-refresh))
    (switch-to-buffer buf)))

(provide 'angelia-client-proc)
;;; angelia-client-proc.el ends here
