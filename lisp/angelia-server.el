;;; -*- lexical-binding: t; -*-
;;; angelia-server.el --- Headless remote half of Angelia Emacs Remote-SSH

;; This file is deployed by `angelia-client-deploy' to ~/.cache/angelia/server.el
;; on the remote host and executed via:
;;
;;   emacs --batch -l server.el -f angelia-server-main
;;
;; Wire protocol: JSON-RPC 2.0 with HTTP-style `Content-Length' framing over
;; stdin/stdout.  Stdout is sacred -- only protocol bytes ever go there.  Every
;; log line, warning, error, and backtrace is written to stderr via
;; `external-debugging-output'.  See CLAUDE.md in the repo root for the
;; non-negotiable invariants this file must respect.

(require 'cl-lib)
(require 'subr-x)
;; `filenotify' backs `file/watch': the server watches real paths with the
;; host's native notification backend (inotify on Linux) and streams changes.
(require 'filenotify)

;; ---------------------------------------------------------------------------
;; Forward declarations.  Hoisted here so byte-compilation accepts closures
;; that mutate these from inside `angelia-server--make-filter' etc.

(defvar angelia-server--methods (make-hash-table :test #'equal)
  "Map JSON-RPC method name (string) -> handler (function of CONN PARAMS).")

(defvar angelia-server--inbuf (unibyte-string)
  "Accumulated unibyte stdin bytes not yet consumed into a complete frame.")

(defvar angelia-server--quit-flag nil
  "When non-nil, the main event loop should exit cleanly.")

(defvar angelia-server--source-sha1 nil
  "SHA1 of this server file's bytes, populated at load time.")

(defvar angelia-server--start-time nil
  "Wall-clock time at which the server entered `angelia-server-main'.")

(defvar angelia-server--response-delay-ms 0
  "Artificial per-response delay in milliseconds, for simulating a slow link.
Set from the ANGELIA_DELAY_MS env var in `angelia-server-main'; 0 disables.
Purely a testing aid -- it lets a localhost connection mimic real latency so
Tempus round-trip numbers look like a remote host.")

(defvar angelia-server--sessions (make-hash-table :test #'equal)
  "Server-global session registry: session-id (string) -> state plist.
Long-lived streaming methods (chunked file I/O, PTY, ...) allocate a row
here and key all subsequent events on the returned id.  Per-feature state
lives in the plist (e.g. (:kind read-stream :offset N :total M)).")

(defvar angelia-server--proc-backends nil
  "Alist of (NAME . `angelia-server--proc-backend' struct) for installed
persistence backends.  Populated lazily by
`angelia-server--init-proc-backends'; hoisted here so functions earlier
in the file (e.g. `server/info') can reference it without a byte-compile
warning.")

(defvar angelia-server--source-file (or load-file-name buffer-file-name)
  "This file, for starting a detached server from it.")

(define-error 'angelia-server-protocol-error "Angelia server protocol error")

;; ---------------------------------------------------------------------------
;; Debug logging -- stderr only, never stdout.

(defsubst angelia-server--ts ()
  "Return a millisecond-resolution timestamp for log lines."
  (format-time-string "%H:%M:%S.%3N"))

(defun angelia-server--log (fmt &rest args)
  "Write a debug line to stderr.  Never call `message' or `princ' to stdout."
  (princ (format "[SERVER %s] %s\n" (angelia-server--ts)
                 (apply #'format fmt args))
         #'external-debugging-output))

(defun angelia-server--log-error (err)
  "Log error ERR (a `condition-case' object) and a backtrace to stderr.
`with-output-to-string' already binds `standard-output' to its own hidden
buffer; `backtrace' prints there.  (Re-binding `standard-output' to
`(current-buffer)' inside it -- a past bug -- yielded an empty string AND
dumped the backtrace into whatever buffer was current.)"
  (angelia-server--log "ERROR %S: %s" (car err) (error-message-string err))
  (let ((bt (with-output-to-string (backtrace))))
    (when (> (length bt) 0)
      (angelia-server--log "Backtrace:\n%s" bt))))

(defun angelia-server--truncate (s n)
  "Return S clipped to at most N characters, with an ellipsis when clipped."
  (if (<= (length s) n) s (concat (substring s 0 n) "…")))

;; ---------------------------------------------------------------------------
;; Tempus -- debug-gated timing.  Inlined copy of lisp/tempus.el: the server is
;; deployed as a single file (one SHA1 handshake), so we cannot `require' the
;; standalone package on the remote.  Keep this in sync with lisp/tempus.el.
;; `tempus-debug' is wired from ANGELIA_DEBUG and `tempus-log-function' to
;; `angelia-server--log' in `angelia-server-main'.

(defvar tempus-debug nil
  "When non-nil, `tempus-measure' logs elapsed timings; otherwise zero overhead.")

(defvar tempus-log-function #'ignore
  "Function emitting one timing line.
Called as (apply tempus-log-function FMT ARGS).")

(defun tempus-log-since (label start)
  "Log the elapsed ms since START (a time value) under LABEL, if `tempus-debug'."
  (when tempus-debug
    (apply tempus-log-function
           "tempus %s | %.1f ms"
           (list label
                 (* 1000 (float-time (time-subtract (current-time) start)))))))

(defmacro tempus-measure (label &rest body)
  "Evaluate BODY once and return its value.
When `tempus-debug' is non-nil, log the time BODY took (ms) via
`tempus-log-function', keyed by LABEL.  Recorded even on non-local exit."
  (declare (indent 1) (debug (form body)))
  (let ((t0 (gensym "t0-"))
        (lbl (gensym "lbl-")))
    `(let ((,t0 (current-time))
           (,lbl ,label))
       (unwind-protect
           (progn ,@body)
         (tempus-log-since ,lbl ,t0)))))

;; ---------------------------------------------------------------------------
;; Connection context + method registry.
;;
;; CONN is passed to every handler so future handlers can send unsolicited
;; notifications or stream output.  Today the field is unused; the shape is
;; what makes streaming additions cost-free later.

(cl-defstruct (angelia-server--conn
               (:constructor angelia-server--conn-create))
  "Per-server context handed to each method handler."
  proc)

(defun angelia-server-register-method (name handler)
  "Register HANDLER as the implementation of method NAME.
HANDLER is called as (funcall HANDLER CONN PARAMS) and must either return a
JSON-serializable value (sent as the JSON-RPC result) or signal `error' (sent
as a JSON-RPC -32603 error)."
  (puthash name handler angelia-server--methods))

(defun angelia-server-unregister-method (name)
  "Remove the handler registered under method NAME, if any."
  (remhash name angelia-server--methods))

;; ---------------------------------------------------------------------------
;; Detached server: sending.
;;
;; Normally the server ends with its ssh connection.  When the client asks for a
;; server that survives a lost link, the process behind ssh is only a relay to a
;; detached server on a local socket; see `angelia-server-relay-main'.  One
;; client is attached to that server at a time, or none.
;;
;; Events are numbered and kept until the client has confirmed them, so that
;; those it missed can be sent again when it comes back.

(defconst angelia-server--event-window (* 4 1024 1024)
  "Bytes of events that may be under way to the client unconfirmed.")

(defconst angelia-server--event-limit (* 8 1024 1024)
  "Bytes of kept events at which the processes that produce them are stopped.")

(defvar angelia-server--detached nil "Non-nil in a detached server.")
(defvar angelia-server--client nil "The attached client's socket process, if any.")
(defvar angelia-server--client-active nil
  "Non-nil when events may be sent.  Not before a returning client told what it has.")
(defvar angelia-server--reply-to nil
  "The client whose request is being handled; its reply is for nobody else.")
(defvar angelia-server--last-input nil
  "Time a client last sent something or left; nil before the first one came.")

(defvar angelia-server--event-seq 0 "Number of the latest event.")
(defvar angelia-server--events nil "Unconfirmed events (SEQ . FRAME), oldest first.")
(defvar angelia-server--events-tail nil "Last cons of `angelia-server--events'.")
(defvar angelia-server--events-unsent nil
  "The part of `angelia-server--events' not sent to the present client yet.")
(defvar angelia-server--event-bytes 0 "Size of all frames in `angelia-server--events'.")
(defvar angelia-server--event-unsent-bytes 0 "Size of those not sent yet.")
(defvar angelia-server--pumping nil "Non-nil while events are being sent.")
(defvar angelia-server--paused nil "Sessions whose processes are stopped.")

(defun angelia-server--send-to-client (client bytes)
  "Send BYTES to CLIENT unless it has left or was replaced."
  (if (and client (eq client angelia-server--client) (process-live-p client))
      (condition-case err
          (process-send-string client bytes)
        (error (angelia-server--log "send failed: %s" (error-message-string err))))
    (angelia-server--log "client is gone; dropped %d bytes" (length bytes))))

(defun angelia-server--keep-event (session params)
  "Number the event PARAMS of SESSION, keep it, and send it when possible."
  (if (and (>= angelia-server--event-bytes angelia-server--event-limit)
           (equal (gethash "kind" params) "fsevent"))
      ;; Nothing can hold back a file watch.
      (angelia-server--log "too many events kept; dropped one of %s" session)
    (puthash "seq" (cl-incf angelia-server--event-seq) params)
    (let* ((env (make-hash-table :test #'equal))
           (body (progn (puthash "jsonrpc" "2.0" env)
                        (puthash "method" "session/event" env)
                        (puthash "params" params env)
                        (encode-coding-string (json-serialize env) 'utf-8 t)))
           (frame (concat (encode-coding-string
                           (format "Content-Length: %d\r\n\r\n" (length body))
                           'utf-8 t)
                          body))
           (cell (list (cons angelia-server--event-seq frame))))
      (angelia-server--log "event: %s" (angelia-server--truncate body 500))
      (if angelia-server--events
          (setcdr angelia-server--events-tail cell)
        (setq angelia-server--events cell))
      (setq angelia-server--events-tail cell)
      (unless angelia-server--events-unsent
        (setq angelia-server--events-unsent cell))
      (cl-incf angelia-server--event-bytes (length frame))
      (cl-incf angelia-server--event-unsent-bytes (length frame)))
    (when (>= angelia-server--event-bytes angelia-server--event-limit)
      (angelia-server--pause-session session))
    (angelia-server--pump-events)))

(defun angelia-server--pump-events ()
  "Send kept events to the client as far as the window allows."
  (unless angelia-server--pumping       ; sending may wait and run timers
    (let ((angelia-server--pumping t))
      (while (and angelia-server--events-unsent
                  angelia-server--client-active
                  (process-live-p angelia-server--client)
                  (< (- angelia-server--event-bytes angelia-server--event-unsent-bytes)
                     angelia-server--event-window))
        (let ((frame (cdr (pop angelia-server--events-unsent))))
          (cl-decf angelia-server--event-unsent-bytes (length frame))
          (angelia-server--send-to-client angelia-server--client frame))))))

(defun angelia-server--confirm-events (seq)
  "Forget the events up to number SEQ, which the client has."
  (while (and angelia-server--events
              (<= (caar angelia-server--events) seq))
    (when (eq angelia-server--events angelia-server--events-unsent)
      (pop angelia-server--events-unsent)
      (cl-decf angelia-server--event-unsent-bytes
               (length (cdar angelia-server--events))))
    (cl-decf angelia-server--event-bytes (length (cdr (pop angelia-server--events)))))
  (when (and angelia-server--paused
             (< angelia-server--event-bytes (/ angelia-server--event-limit 2)))
    (mapc #'angelia-server--resume-session
          (prog1 angelia-server--paused (setq angelia-server--paused nil)))))

(defun angelia-server--session-processes (session)
  "Return the live processes that produce the output of SESSION."
  (let ((state (gethash session angelia-server--sessions)))
    (cl-remove-if-not (lambda (p) (and p (process-live-p p)))
                      (list (plist-get state :process)
                            (plist-get state :stderr-pipe)))))

(defun angelia-server--pause-session (session)
  "Stop reading the output of SESSION, and stop the process itself.
Emacs would throw away the rest of the output if the process ended meanwhile."
  (when-let ((procs (and (not (member session angelia-server--paused))
                         (angelia-server--session-processes session))))
    (angelia-server--log "pause: session=%s" session)
    (push session angelia-server--paused)
    (dolist (p procs)
      (process-put p 'angelia-filter (process-filter p))
      (when (process-id p) (signal-process (process-id p) 'SIGSTOP))
      (set-process-filter p t))))

(defun angelia-server--resume-session (session)
  "Undo `angelia-server--pause-session' for SESSION."
  (angelia-server--log "resume: session=%s" session)
  (dolist (p (angelia-server--session-processes session))
    (when-let ((filter (process-get p 'angelia-filter)))
      (set-process-filter p filter)
      (when (process-id p) (signal-process (process-id p) 'SIGCONT)))))

(defun angelia-server--held-back-p ()
  "Return non-nil when a stream should wait for the client to catch up."
  (and angelia-server--detached
       (>= angelia-server--event-bytes angelia-server--event-window)))

;; ---------------------------------------------------------------------------
;; Content-Length framing.

(defun angelia-server--frame-bytes (buf)
  "Try to peel one frame off the front of BUF (a unibyte string).
Return (BODY-BYTES . REMAINING-BUF) when a complete frame is available, nil
otherwise.  Signal `angelia-server-protocol-error' if BUF contains a header
section that lacks a Content-Length line."
  (let ((sep (string-match "\r\n\r\n" buf)))
    (when sep
      (let* ((headers (substring buf 0 sep))
             (body-start (+ sep 4))
             (len (when (string-match "Content-Length:[ \t]*\\([0-9]+\\)" headers)
                    (string-to-number (match-string 1 headers)))))
        (unless len
          (signal 'angelia-server-protocol-error
                  (list "Missing Content-Length header" headers)))
        (when (>= (- (length buf) body-start) len)
          (cons (substring buf body-start (+ body-start len))
                (substring buf (+ body-start len))))))))

(defun angelia-server--write-frame (payload)
  "Serialize PAYLOAD (hash-table or alist) and write it framed to stdout.
PAYLOAD must be a value `json-serialize' accepts.  After writing the bytes,
`send-string-to-terminal' calls `fflush(stdout)' so the local client never
hangs waiting on a buffered response.  A detached server writes to its client's
socket instead; see `angelia-server-relay-main'."
  (let* ((body (json-serialize payload))
         (body-bytes (encode-coding-string body 'utf-8 t))
         (header-bytes (encode-coding-string
                        (format "Content-Length: %d\r\n\r\n" (length body-bytes))
                        'utf-8 t))
         (frame (concat header-bytes body-bytes)))
    (angelia-server--log "stdout: %s" (angelia-server--truncate body 500))
    (if angelia-server--detached
        (angelia-server--send-to-client angelia-server--reply-to frame)
      (send-string-to-terminal frame))
    (angelia-server--log "flushed %d bytes" (length frame))))

;; ---------------------------------------------------------------------------
;; JSON-RPC envelope helpers.

(defun angelia-server--has-id-p (id)
  "Return non-nil when ID denotes a real JSON-RPC request id (not a notification).
The wire absence of `id' surfaces here as nil; an explicit JSON null becomes
the `:null' keyword.  Both mean \"no response expected\"."
  (and id (not (eq id :null))))

(defun angelia-server--make-error (id code message &optional data)
  "Build a JSON-RPC error response hash-table for ID with CODE/MESSAGE/DATA."
  (let ((err (make-hash-table :test #'equal))
        (resp (make-hash-table :test #'equal)))
    (puthash "code" code err)
    (puthash "message" message err)
    (when data (puthash "data" data err))
    (puthash "jsonrpc" "2.0" resp)
    (puthash "id" (or id :null) resp)
    (puthash "error" err resp)
    resp))

(defun angelia-server--make-result (id result)
  "Build a JSON-RPC success response hash-table for ID carrying RESULT."
  (let ((resp (make-hash-table :test #'equal)))
    (puthash "jsonrpc" "2.0" resp)
    (puthash "id" id resp)
    (puthash "result" result resp)
    resp))

;; ---------------------------------------------------------------------------
;; Sessions.
;;
;; A session is a server-generated opaque string returned by methods that open
;; a stream (chunked file ops, PTYs, ...).  The client registers a callback
;; against the id; the server pushes `session/event' notifications carrying
;; `{session, kind, ...}'.  A terminal event with `kind: "end"' tears the
;; session down on both sides.

(defun angelia-server--make-session-id ()
  "Return a fresh, never-before-seen session id of the form `s-<16-hex>'."
  (let (id)
    (while (or (null id) (gethash id angelia-server--sessions))
      (setq id (format "s-%016x" (random (expt 2 64)))))
    id))

(defun angelia-server--send-notification (_conn method params)
  "Write a JSON-RPC notification (no `id') with METHOD and PARAMS to stdout.
PARAMS may be a hash-table, a JSON-serialisable list, or nil."
  (let ((env (make-hash-table :test #'equal)))
    (puthash "jsonrpc" "2.0" env)
    (puthash "method" method env)
    (when params (puthash "params" params env))
    (angelia-server--write-frame env)))

(defun angelia-server--send-session-event (conn session kind &optional payload)
  "Push a `session/event' notification for SESSION carrying KIND.
PAYLOAD, when non-nil, is a hash-table of additional fields to merge into
the notification params (e.g. {data: STR-base64} for chunk events)."
  (let ((params (make-hash-table :test #'equal)))
    (puthash "session" session params)
    (puthash "kind" kind params)
    (when (hash-table-p payload)
      (maphash (lambda (k v) (puthash k v params)) payload))
    (if angelia-server--detached
        (angelia-server--keep-event session params)
      (angelia-server--send-notification conn "session/event" params))))

(defun angelia-server--cleanup-session (state)
  "Run kind-specific resource cleanup for STATE.
Called from `angelia-server--end-session' before the row is removed."
  (pcase (plist-get state :kind)
    ('file-write
     (let ((tmp (plist-get state :tmp)))
       (when (and tmp (file-exists-p tmp))
         (ignore-errors (delete-file tmp)))))
    ('proc
     (let ((proc (plist-get state :process)))
       (when (and proc (process-live-p proc))
         (ignore-errors (delete-process proc)))))
    ('proc-exec
     (let ((proc (plist-get state :process))
           (stderr-pipe (plist-get state :stderr-pipe)))
       (when (and proc (process-live-p proc))
         (ignore-errors (delete-process proc)))
       (when (and stderr-pipe (process-live-p stderr-pipe))
         (ignore-errors (delete-process stderr-pipe)))))
    ('file-watch
     (let ((desc (plist-get state :descriptor))
           (timer (plist-get state :timer)))
       (when desc (ignore-errors (file-notify-rm-watch desc)))
       (when timer (cancel-timer timer))))))

(defun angelia-server--end-session (conn session)
  "Emit a terminal `kind: \"end\"' event for SESSION and drop its state row.
Runs per-kind resource cleanup (see `angelia-server--cleanup-session') first
so abandoned streams release temp files / processes / etc. before the row
disappears.  Safe to call on already-dead sessions; in that case it is a
no-op."
  (when-let ((state (gethash session angelia-server--sessions)))
    (angelia-server--cleanup-session state)
    (angelia-server--send-session-event conn session "end" nil)
    (remhash session angelia-server--sessions)))

(defun angelia-server--register-session (session state)
  "Add a row for SESSION in the registry with STATE (a plist)."
  (puthash session state angelia-server--sessions))

;; ---------------------------------------------------------------------------
;; Dispatch.

(defun angelia-server--parse-delay-ms (s)
  "Parse env string S into a non-negative response delay in ms.
Returns 0 when S is nil, blank, or not a positive number."
  (let ((n (and s (string-to-number s))))
    (if (and n (> n 0)) n 0)))

(defun angelia-server--simulate-delay ()
  "Block for `angelia-server--response-delay-ms' ms to mimic connection latency.
No-op when the delay is 0.  Called once per request in
`angelia-server--dispatch', so every response is held back as on a slow link."
  (when (> angelia-server--response-delay-ms 0)
    (sleep-for (/ angelia-server--response-delay-ms 1000.0))))

(defun angelia-server--dispatch (conn frame)
  "Dispatch FRAME (a parsed JSON-RPC envelope) through the method registry.
CONN is the connection context, passed verbatim to every handler."
  (let* ((id (gethash "id" frame))
         (method (gethash "method" frame))
         (params (gethash "params" frame))
         (handler (and method (gethash method angelia-server--methods))))
    (angelia-server--log "dispatch: method=%S id=%S handler=%S"
                         method id (and handler t))
    ;; Simulate connection latency before any response is produced.  Sits
    ;; outside the handler's `tempus-measure' below, so server-side handler
    ;; timing stays honest while the client's round-trip reflects the delay.
    (angelia-server--simulate-delay)
    (cond
     ((not (stringp method))
      (when (angelia-server--has-id-p id)
        (angelia-server--write-frame
         (angelia-server--make-error id -32600
                                     "Invalid Request: missing or non-string method"))))
     ((null handler)
      (when (angelia-server--has-id-p id)
        (angelia-server--write-frame
         (angelia-server--make-error id -32601
                                     (format "Method not found: %s" method)))))
     (t
      (condition-case err
          (let ((result (tempus-measure method
                          (funcall handler conn params))))
            (when (angelia-server--has-id-p id)
              (angelia-server--write-frame
               (angelia-server--make-result id result))))
        (error
         (angelia-server--log-error err)
         (when (angelia-server--has-id-p id)
           ;; The error symbol lets the client tell "no such file" from other
           ;; failures without parsing the message.
           (let ((data (make-hash-table :test #'equal)))
             (puthash "kind" (symbol-name (car err)) data)
             (angelia-server--write-frame
              (angelia-server--make-error id -32603
                                          (error-message-string err) data))))))))))

;; ---------------------------------------------------------------------------
;; Process filter (binds stdin bytes -> dispatch).

(defun angelia-server--hide-typing (output)
  "Return OUTPUT, raw input, without what was typed in terminals, for the log.
People type passwords there."
  (if (string-match-p "\"proc/input\"" output)
      (replace-regexp-in-string "\"data\":\"[^\"]*" "\"data\":\"(hidden)"
                                output t t)
    output))

(defun angelia-server--make-filter (conn)
  "Return a process filter that consumes stdin bytes for CONN."
  (lambda (proc output)
    (angelia-server--log "stdin: %s" (angelia-server--truncate
                                      (angelia-server--hide-typing output) 500))
    (setq angelia-server--inbuf (concat angelia-server--inbuf output))
    (let (extracted)
      (condition-case err
          ;; A handler may wait, and another client take over meanwhile.
          (while (and (or (not angelia-server--detached)
                          (eq proc angelia-server--client))
                      (setq extracted
                            (angelia-server--frame-bytes angelia-server--inbuf)))
            (setq angelia-server--inbuf (cdr extracted))
            (condition-case parse-err
                (let ((parsed (json-parse-string
                               (decode-coding-string (car extracted) 'utf-8 t)
                               :object-type 'hash-table
                               :null-object :null
                               :false-object :false)))
                  (angelia-server--dispatch conn parsed))
              (json-parse-error
               (angelia-server--log-error parse-err)
               (angelia-server--write-frame
                (angelia-server--make-error nil -32700
                                            (format "Parse error: %s"
                                                    (error-message-string parse-err)))))))
        (angelia-server-protocol-error
         (angelia-server--log-error err)
         (setq angelia-server--inbuf (unibyte-string))
         (setq angelia-server--quit-flag t))))))

(defun angelia-server--make-sentinel ()
  "Return a sentinel that flips the quit flag when stdin closes."
  (lambda (_proc event)
    (angelia-server--log "stdin reader sentinel: %s" (string-trim event))
    (when (or (string-prefix-p "finished" event)
              (string-prefix-p "exited" event)
              (string-prefix-p "deleted" event)
              (string-prefix-p "broken" event)
              (string-prefix-p "killed" event))
      (setq angelia-server--quit-flag t))))

;; ---------------------------------------------------------------------------
;; Source SHA1 (used for the version handshake).

(let ((path (or load-file-name buffer-file-name)))
  (when (and path (file-readable-p path))
    (setq angelia-server--source-sha1
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally path)
            (secure-hash 'sha1 (current-buffer))))))

;; ---------------------------------------------------------------------------
;; Project environments.
;;
;; A project can choose its tools and variables with direnv (.envrc), mise
;; (mise.toml, .tool-versions) or asdf (.tool-versions).  Shells load these through
;; their hooks; here the programs we start get the same.  direnv and mise only load
;; files the user has allowed, and that stays their decision.
;;
;; Loading can take long (direnv with nix), so it never blocks the server: whoever
;; needs the environment passes a function to `angelia-server--with-env'.

(defconst angelia-server--env-script
  "angelia_env() { local d=$PWD a= e= m= r=0 f s; while :; do \
[ -e \"$d/.envrc\" ] && e=1; [ -e \"$d/.tool-versions\" ] && a=1; \
for f in mise.toml .mise.toml mise.local.toml .mise.local.toml mise/config.toml .mise/config.toml .config/mise.toml .config/mise/config.toml; do \
[ -e \"$d/$f\" ] && m=1; done; \
[ -n \"$d\" ] || break; d=${d%/*}; done; \
if [ -n \"$a\" ]; then s=${ASDF_DATA_DIR:-$HOME/.asdf}/shims; f=${ASDF_DIR:-$HOME/.asdf}/bin; \
if [ -d \"$s\" ]; then case \":$PATH:\" in *\":$s:\"*) ;; *) PATH=$s:$PATH;; esac; \
command -v asdf >/dev/null || PATH=$PATH:$f; export PATH; fi; fi; \
if [ -n \"$a$m\" ]; then f=$(command -v mise || command -v \"$HOME/.local/bin/mise\"); \
if [ -n \"$f\" ]; then s=$(\"$f\" env -s bash) || r=1; eval \"$s\"; fi; fi; \
if [ -n \"$e\" ] && command -v direnv >/dev/null; then s=$(direnv export bash) || r=1; eval \"$s\"; fi; \
return $r; }"
  "Shell function that loads the environment of the project around $PWD.
Returns non-zero if a tool failed.  The client has the same text, for programs that
it starts through ssh: edit both together.  Like every command that goes through
a login shell, it has no single quotes, newlines or exclamation marks (csh).")

(defconst angelia-server--env-markers
  '(".envrc" ".tool-versions" "mise.toml" ".mise.toml" "mise.local.toml"
    ".mise.local.toml" "mise/config.toml" ".mise/config.toml" ".config/mise.toml"
    ".config/mise/config.toml")
  "Files that define a project environment, as in `angelia-server--env-script'.")

(defconst angelia-server--env-retry-seconds 10
  "Seconds before an environment that failed to load is tried again.")

(defconst angelia-server--env-limit-seconds 600
  "Seconds after which loading an environment is given up.")

(cl-defstruct (angelia-server--env (:constructor angelia-server--env-create))
  "The environment of the project in directory ROOT."
  root
  base                          ; `process-environment' it was made from
  markers                       ; alist of marker files and their stamps
  watches                       ; the same for other files it depends on
  environment                   ; what programs get, or nil before the first load
  error                         ; what went wrong, or nil
  time                          ; when it was loaded
  process                       ; while loading
  waiters)                      ; functions to call then, last one first

(defvar angelia-server--envs (make-hash-table :test #'equal)
  "Map the root directory of a project to its `angelia-server--env'.")

(defun angelia-server--env-stamp (file)
  "Return (FILE . STAMP), where STAMP changes whenever the contents of FILE do."
  (let ((attrs (file-attributes (file-truename file))))
    (list file (file-attribute-modification-time attrs)
          (file-attribute-size attrs)
          (file-attribute-inode-number attrs))))

(defun angelia-server--env-find-markers (dir)
  "Return the stamps of all marker files in DIR and above, nearest first."
  (let ((dir (file-name-as-directory (expand-file-name dir)))
        found parent)
    (while dir
      (dolist (name angelia-server--env-markers)
        (let ((file (concat dir name)))
          (when (file-exists-p file)
            (push (cons dir (angelia-server--env-stamp file)) found))))
      (setq parent (file-name-directory (directory-file-name dir))
            dir (and (not (equal parent dir)) parent)))
    (nreverse found)))

(defun angelia-server--env-fresh-p (env markers)
  "Return non-nil when ENV is loaded and still right, given MARKERS."
  (and (angelia-server--env-time env)
       (equal markers (angelia-server--env-markers env))
       (equal process-environment (angelia-server--env-base env))
       (or (null (angelia-server--env-error env))
           (< (- (float-time) (angelia-server--env-time env))
              angelia-server--env-retry-seconds))
       (cl-every (lambda (w) (equal w (angelia-server--env-stamp (car w))))
                 (angelia-server--env-watches env))))

(defun angelia-server--env-direnv-watches (environment)
  "Return the files that direnv watches according to ENVIRONMENT.
They are in DIRENV_WATCHES: JSON, compressed, in URL-safe base64."
  (ignore-errors
    (let* ((process-environment environment)
           (value (getenv "DIRENV_WATCHES")))
      (when (and value (fboundp 'zlib-available-p) (zlib-available-p))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert (base64-decode-string (string-trim-right value "=+") t))
          (when (zlib-decompress-region (point-min) (point-max))
            (delq nil (mapcar (lambda (w) (or (gethash "path" w) (gethash "Path" w)))
                              (json-parse-string (buffer-string))))))))))

(defun angelia-server--env-mise-directories (environment)
  "Return the directories that change when mise installs a tool in ENVIRONMENT.
It leaves out tools that are not installed yet."
  (let* ((process-environment environment)
         (dir (expand-file-name
               "installs" (or (getenv "MISE_DATA_DIR")
                              (expand-file-name "mise" (or (getenv "XDG_DATA_HOME")
                                                           "~/.local/share"))))))
    (cons dir (ignore-errors
                (directory-files dir t directory-files-no-dot-files-regexp)))))

(defun angelia-server--env-parse (bytes base)
  "Return the environment in BYTES, NAME=VALUE entries that end in a null byte.
Exported shell functions are not among them; take those from BASE."
  (append
   (cl-remove-if (lambda (entry)
                   (string-match-p "\\`\\(_\\|SHLVL\\|PWD\\|OLDPWD\\)=" entry))
                 (split-string bytes "\0" t))
   (cl-remove-if-not (lambda (entry) (string-prefix-p "BASH_FUNC_" entry)) base)))

(defun angelia-server--env-loaded (env bytes ok errors)
  "Store the outcome of loading ENV and go on with what waits for it.
BYTES is the environment, OK whether all tools succeeded and ERRORS what they
printed."
  (let ((new (angelia-server--env-parse bytes (angelia-server--env-base env)))
        (waiters (nreverse (angelia-server--env-waiters env))))
    (setf (angelia-server--env-environment env)
          (or new (angelia-server--env-base env))
          (angelia-server--env-watches env)
          (mapcar #'angelia-server--env-stamp
                  (append (mapcar (lambda (m)
                                    (concat (file-name-directory (car m)) ".env"))
                                  (angelia-server--env-markers env))
                          (angelia-server--env-mise-directories new)
                          (angelia-server--env-direnv-watches new)))
          (angelia-server--env-error env)
          (unless ok
            ;; direnv colours its messages.
            (let ((text (string-trim
                         (replace-regexp-in-string "\e\\[[0-9;]*m" "" errors))))
              (if (string-empty-p text) "loading failed" text)))
          (angelia-server--env-time env) (float-time)
          (angelia-server--env-process env) nil
          (angelia-server--env-waiters env) nil)
    (angelia-server--log "env: root=%s ok=%s stderr=%s"
                         (angelia-server--env-root env) ok
                         (angelia-server--truncate errors 500))
    (dolist (fn waiters)
      (condition-case err (funcall fn env)
        (error (angelia-server--log-error err))))))

(defun angelia-server--env-load (env markers)
  "Start loading ENV, whose marker files are MARKERS."
  (let* ((root (angelia-server--env-root env))
         (start (current-time))
         (default-directory root)
         (out '()) (err '())
         (stderr (make-pipe-process
                  :name "angelia-env-stderr" :noquery t :coding 'utf-8
                  :filter (lambda (_p text) (push text err))
                  :sentinel #'ignore)))
    (angelia-server--log "env: loading root=%s" root)
    (setf (angelia-server--env-base env) (copy-sequence process-environment)
          (angelia-server--env-markers env) markers)
    (condition-case failure
        (let (timer)
          (setf (angelia-server--env-process env)
                (make-process
                 :name "angelia-env" :noquery t :coding 'binary
                 :connection-type 'pipe :stderr stderr
                 :command
                 (list "bash" "-c"
                       (concat angelia-server--env-script
                               "; angelia_env </dev/null >&2; r=$?; "
                               "for n in $(compgen -e); do "
                               "printf \"%s=%s\\0\" \"$n\" \"${!n}\"; done; exit $r"))
                 :filter (lambda (_p bytes) (push bytes out))
                 :sentinel
                 (lambda (p _event)
                   (unless (process-live-p p)
                     (cancel-timer timer)
                     (while (accept-process-output stderr 0 nil t))
                     (delete-process stderr)
                     (tempus-log-since "env/load" start)
                     (angelia-server--env-loaded
                      env (apply #'concat (nreverse out))
                      (and (eq (process-status p) 'exit) (eql (process-exit-status p) 0))
                      (apply #'concat (nreverse err)))))))
          (setq timer (run-at-time angelia-server--env-limit-seconds nil
                                   #'delete-process
                                   (angelia-server--env-process env))))
      (error
       (delete-process stderr)
       (angelia-server--env-loaded env "" nil (error-message-string failure))))))

(defun angelia-server--with-env (mode dir fn)
  "Call FN with the `angelia-server--env' of the project around DIR.
It is nil if there is none, or if MODE, sent by the client, is not \"wait\" or
\"ready\".  With \"ready\" FN gets nil, too, when the environment is not loaded yet;
with \"wait\" FN is called later then.  Return non-nil if FN has been called."
  (let* ((markers (and (member mode '("wait" "ready"))
                       (angelia-server--env-find-markers dir)))
         (root (caar markers))
         (stamps (mapcar #'cdr markers)))
    (if (null root)
        (progn (funcall fn nil) t)
      (let ((env (or (gethash root angelia-server--envs)
                     (puthash root (angelia-server--env-create :root root)
                              angelia-server--envs))))
        (unless (or (angelia-server--env-process env)
                    (angelia-server--env-fresh-p env stamps))
          (angelia-server--env-load env stamps))
        (cond ((null (angelia-server--env-process env)) (funcall fn env) t)
              ((equal mode "ready") (funcall fn nil) t)
              (t (push fn (angelia-server--env-waiters env)) nil))))))

(defmacro angelia-server--in-env (env &rest body)
  "Run BODY so that the processes it starts get ENV, or our own environment if nil."
  (declare (indent 1))
  `(let* ((process-environment (if ,env (angelia-server--env-environment ,env)
                                 process-environment))
          ;; `make-process' looks for programs here, not in PATH.
          (exec-path (if ,env (append (parse-colon-path (getenv "PATH"))
                                      (list exec-directory))
                       exec-path)))
     ,@body))

(defun angelia-server--send-env-event (conn session state dir &optional text)
  "Tell the client that waits for SESSION that the environment of DIR is in STATE.
STATE is \"loading\" or \"error\", and TEXT the error."
  (let ((p (make-hash-table :test #'equal)))
    (puthash "state" state p)
    (puthash "dir" dir p)
    (when text (puthash "text" (decode-coding-string text 'utf-8 t) p))
    (angelia-server--send-session-event conn session "env" p)))

(defun angelia-server--send-env-error (conn session env)
  "Report on SESSION if ENV, which may be nil, did not load properly."
  (when (and env (angelia-server--env-error env))
    (angelia-server--send-env-event conn session "error" (angelia-server--env-root env)
                                    (angelia-server--env-error env))))

(defun angelia-server--env-reload (_conn _params)
  "Forget all project environments, so that they are loaded again when needed."
  (let (loading)
    (maphash (lambda (root env)
               (when (angelia-server--env-process env) (push (cons root env) loading)))
             angelia-server--envs)
    (clrhash angelia-server--envs)
    ;; These are as good as new, and have others waiting.
    (pcase-dolist (`(,root . ,env) loading) (puthash root env angelia-server--envs)))
  t)

(angelia-server-register-method "env/reload" #'angelia-server--env-reload)

;; ---------------------------------------------------------------------------
;; Built-in handlers.

(defun angelia-server--builtin-ping (_conn _params)
  "Reply with a `pong' marker and current timestamp."
  (let ((h (make-hash-table :test #'equal)))
    (puthash "pong" t h)
    (puthash "timestamp" (format-time-string "%FT%T.%3N%z") h)
    h))

(defun angelia-server--builtin-version (_conn _params)
  "Reply with the server source SHA1, Emacs version, PID, shell, home and host name."
  (let ((h (make-hash-table :test #'equal)))
    (puthash "sha1" (or angelia-server--source-sha1 :null) h)
    (puthash "emacs_version" emacs-version h)
    (puthash "pid" (emacs-pid) h)
    (puthash "shell" (or (getenv "SHELL") "") h)
    (puthash "home" (expand-file-name "~") h)
    (puthash "hostname" (or (system-name) "") h)
    h))

(defun angelia-server--path-directories ()
  "Return the directories in PATH, absolute and without duplicates."
  (delete-dups
   (delq nil
         (mapcar (lambda (d)
                   (and (file-name-absolute-p d)
                        (directory-file-name (expand-file-name d))))
                 (split-string (or (getenv "PATH") "") path-separator t)))))

(defun angelia-server--path-index (env known)
  "Return PATH in ENV and the executables in it, see `builtin-path-index'.
With KNOWN leave out the directories that are in PATH without ENV."
  (let* ((dirs (make-hash-table :test #'equal))
         (result (make-hash-table :test #'equal))
         (usual (and known (angelia-server--path-directories)))
         (path (angelia-server--in-env env (angelia-server--path-directories))))
    (dolist (dir (cl-set-difference path usual :test #'equal))
      (puthash dir
               (vconcat
                (let ((default-directory (file-name-as-directory dir)))
                  (cl-remove-if-not
                   (lambda (n) (and (file-executable-p n)
                                    (not (file-directory-p n))))
                   (ignore-errors (directory-files dir nil nil t)))))
               dirs))
    (puthash "path" (vconcat path) result)
    (puthash "dirs" dirs result)
    result))

(defun angelia-server--builtin-path-index (conn params)
  "Reply with PATH and the executables in it, so the client need not probe.
Returns {path: [DIR...], dirs: {DIR: [NAME...]}}.  Optional PARAMS:
  cwd, project-env  use the environment of the project there; see `proc/exec'.
  known             the client knows the directories that are in PATH anyway.
If that environment has to be loaded first, returns {session} instead, a session
that ends when it is there."
  (let* ((params (if (hash-table-p params) params (make-hash-table)))
         (dir (or (gethash "cwd" params) "~"))
         (known (eq t (gethash "known" params)))
         result session)
    (unless (angelia-server--with-env
             (gethash "project-env" params) dir
             (lambda (env)
               (if (null session)
                   (setq result (angelia-server--path-index env known))
                 (when (gethash session angelia-server--sessions)
                   (angelia-server--send-env-error conn session env)
                   (angelia-server--end-session conn session)))))
      (setq session (angelia-server--make-session-id)
            result (make-hash-table :test #'equal))
      (angelia-server--register-session session (list :kind 'env))
      (angelia-server--send-env-event conn session "loading" dir)
      (puthash "session" session result))
    result))

(defun angelia-server--builtin-info (_conn _params)
  "Reply with version + uptime + PID + hostname + available backends."
  (angelia-server--init-proc-backends)
  (let ((h (make-hash-table :test #'equal)))
    (puthash "sha1" (or angelia-server--source-sha1 :null) h)
    (puthash "emacs_version" emacs-version h)
    (puthash "pid" (emacs-pid) h)
    (puthash "hostname" (or (system-name) "") h)
    (puthash "uptime_ms"
             (if angelia-server--start-time
                 (round (* 1000 (float-time
                                 (time-subtract (current-time)
                                                angelia-server--start-time))))
               0)
             h)
    (puthash "persistent" (if angelia-server--detached t :false) h)
    (puthash "available_backends"
             (vconcat (mapcar #'car angelia-server--proc-backends))
             h)
    h))

(defun angelia-server--builtin-session-close (conn params)
  "Client-initiated close of the session named in PARAMS.
Tears down both server-side state and any per-feature resources (write-stream
temp file cleanup hooks etc. -- not yet wired) and emits the terminal `end'
event.  Returns t."
  (let ((session (and (hash-table-p params) (gethash "session" params))))
    (unless (stringp session)
      (error "session/close: missing or non-string `session' parameter"))
    (angelia-server--end-session conn session)
    t))

(defun angelia-server--builtin-session-echo (conn params)
  "Open a session and emit COUNT events with PAYLOAD, then end.
This is the canonical test driver for the session machinery -- not part of
the user-facing API, but kept always registered because it costs nothing
and lets the ERT suite cover the streaming path without a stand-in.

PARAMS keys (all optional):
  count            integer, number of `echo' events to emit (default 1)
  payload          string, copied verbatim into each event (default \"\")
  end-immediately  boolean, when true emit `end' with no `echo' events

Events emitted are deferred via `run-at-time' so the JSON-RPC response
carrying the new session id reaches the client BEFORE the events do --
otherwise the client would receive events for a session it hasn't
registered a callback for yet, and drop them."
  (let* ((session (angelia-server--make-session-id))
         (count (or (and (hash-table-p params) (gethash "count" params)) 1))
         (payload (or (and (hash-table-p params) (gethash "payload" params)) ""))
         (end-now (and (hash-table-p params)
                       (let ((v (gethash "end-immediately" params)))
                         (and v (not (eq v :false))))))
         (result (make-hash-table :test #'equal)))
    (angelia-server--register-session session (list :kind 'echo))
    (puthash "session" session result)
    (run-at-time
     0.005 nil
     (lambda ()
       (unless end-now
         (dotimes (i count)
           (let ((ev (make-hash-table :test #'equal)))
             (puthash "index" i ev)
             (puthash "payload" payload ev)
             (angelia-server--send-session-event conn session "echo" ev))))
       (angelia-server--end-session conn session)))
    result))

;; ---------------------------------------------------------------------------
;; Server-side config injection.
;;
;; The client may push a dedicated elisp config file (NOT the user's init.el)
;; that runs here, in the `--batch -Q' backend.  It is a place to register
;; custom RPC methods (`angelia-server-register-method'), set up projects/env,
;; and declare which LSP servers this host offers (`angelia-server-register-lsp',
;; which the client reads back to configure eglot -- the LSP processes still
;; launch client-side).  The server is fresh on every (re)connect, so the client
;; re-applies the config each time.

(defvar angelia-server-lsp-programs nil
  "Alist (MODE-STRING . COMMAND-STRING) of LSP servers this host offers.
Populated by the loaded config via `angelia-server-register-lsp'; the client
reads it via `server/lsp-programs' to configure eglot/lsp-mode for this host.")

(defun angelia-server-register-lsp (mode command)
  "Declare that MODE (a symbol or string) uses the LSP COMMAND on this host.
Called from the injected config file; read back by the client."
  (let ((m (if (symbolp mode) (symbol-name mode) mode)))
    (setf (alist-get m angelia-server-lsp-programs nil nil #'equal) command)))

(defun angelia-server--lsp-programs-hash ()
  "Return `angelia-server-lsp-programs' as a hash-table for serialization."
  (let ((h (make-hash-table :test #'equal)))
    (dolist (pair angelia-server-lsp-programs) (puthash (car pair) (cdr pair) h))
    h))

(defun angelia-server--builtin-load-config (_conn params)
  "Load the elisp config in PARAMS->content (base64) into this server.
Stdout is guarded for the whole load: any `princ'/`print' the config emits is
captured and relogged to stderr, NEVER written to the JSON-RPC stream (hard rule
1).  Returns {ok, error, methods, lsp}: the registered method names and declared
LSP programs after the load, so the client can confirm what was applied."
  (let* ((b64 (and (hash-table-p params) (gethash "content" params)))
         (result (make-hash-table :test #'equal)))
    (unless (stringp b64) (error "server/load-config: missing string `content'"))
    (let ((code (decode-coding-string (base64-decode-string b64) 'utf-8 t))
          (tmp (make-temp-file "angelia-config-" nil ".el")))
      (unwind-protect
          (condition-case err
              (progn
                (let ((coding-system-for-write 'utf-8))
                  (with-temp-file tmp (insert code)))
                ;; Capture anything the config writes to `standard-output' so it
                ;; cannot corrupt stdout; relog it to stderr for visibility.
                (with-temp-buffer
                  (let ((standard-output (current-buffer)))
                    (load tmp nil t t))   ; NOERROR=nil NOMESSAGE=t NOSUFFIX=t
                  (when (> (buffer-size) 0)
                    (angelia-server--log
                     "load-config stdout (suppressed): %s"
                     (angelia-server--truncate (buffer-string) 500))))
                (puthash "ok" t result)
                (puthash "methods"
                         (vconcat (sort (hash-table-keys angelia-server--methods)
                                        #'string<))
                         result)
                (puthash "lsp" (angelia-server--lsp-programs-hash) result))
            (error
             (angelia-server--log-error err)
             (puthash "ok" :false result)
             (puthash "error" (error-message-string err) result)))
        (ignore-errors (delete-file tmp))))
    result))

(defun angelia-server--builtin-lsp-programs (_conn _params)
  "Return {programs: {MODE: COMMAND, ...}} declared by the loaded config."
  (let ((result (make-hash-table :test #'equal)))
    (puthash "programs" (angelia-server--lsp-programs-hash) result)
    result))

(angelia-server-register-method "server/ping"    #'angelia-server--builtin-ping)
(angelia-server-register-method "server/version" #'angelia-server--builtin-version)
(angelia-server-register-method "server/info"    #'angelia-server--builtin-info)
(angelia-server-register-method "server/path-index" #'angelia-server--builtin-path-index)
(angelia-server-register-method "server/load-config" #'angelia-server--builtin-load-config)
(angelia-server-register-method "server/lsp-programs" #'angelia-server--builtin-lsp-programs)
(angelia-server-register-method "session/close"  #'angelia-server--builtin-session-close)
(angelia-server-register-method "session/echo"   #'angelia-server--builtin-session-echo)

;; ---------------------------------------------------------------------------
;; File operation handlers.

(defun angelia-server--require-string-path (method params)
  "Extract and validate the \"path\" entry of PARAMS as a string.
METHOD is the calling method name (for error reporting only)."
  (let ((path (and (hash-table-p params) (gethash "path" params))))
    (unless (stringp path)
      (error "%s: missing or non-string `path' parameter" method))
    (expand-file-name path)))

(defun angelia-server--attr-type (attrs)
  "Return \"file\", \"directory\", or \"symlink\" given Emacs ATTRS."
  (let ((t0 (car attrs)))
    (cond ((stringp t0) "symlink")
          (t0           "directory")
          (t            "file"))))

(defun angelia-server--attrs-hash (attrs)
  "Return a hash-table view of the relevant fields of ATTRS."
  (let ((h (make-hash-table :test #'equal)))
    (puthash "type"  (angelia-server--attr-type attrs) h)
    (puthash "size"  (file-attribute-size attrs) h)
    (puthash "mtime" (format-time-string "%FT%T.%3N%z"
                                         (file-attribute-modification-time attrs))
             h)
    (puthash "mode"  (file-attribute-modes attrs) h)
    ;; `mtime' is for people; these keep the full precision, which is what
    ;; detects two edits within one millisecond or second.
    (puthash "mtime_ns" (angelia-server--time-ns
                         (file-attribute-modification-time attrs)) h)
    (puthash "ctime_ns" (angelia-server--time-ns
                         (file-attribute-status-change-time attrs)) h)
    (puthash "nlink" (file-attribute-link-number attrs) h)
    ;; Strings, because JSON numbers may be too small for them.
    (puthash "inode" (format "%S" (file-attribute-inode-number attrs)) h)
    (puthash "device" (format "%S" (file-attribute-device-number attrs)) h)
    (puthash "uid" (file-attribute-user-id attrs) h)
    (puthash "gid" (file-attribute-group-id attrs) h)
    (when (stringp (car attrs)) (puthash "target" (car attrs) h))
    h))

(defun angelia-server--time-ns (time)
  "Return TIME as integer nanoseconds since the epoch."
  (car (time-convert time 1000000000)))

(defun angelia-server--stat-hash (path)
  "Answer every existence and permission question about PATH at once.
Returns booleans plus `attrs' (null when the file does not exist).  `attrs'
describes the link itself for a symlink; the booleans and `content_mtime_ns',
the mtime a buffer visiting the file has to match, follow it."
  (let* ((attrs (file-attributes path 'string))
         (ids (and attrs (file-attributes path 'integer)))
         (h (make-hash-table :test #'equal)))
    (dolist (probe '(("exists" . file-exists-p)
                     ("directory" . file-directory-p)
                     ("accessible_directory" . file-accessible-directory-p)
                     ("regular" . file-regular-p)
                     ("readable" . file-readable-p)
                     ("writable" . file-writable-p)
                     ("executable" . file-executable-p)))
      (puthash (car probe) (if (funcall (cdr probe) path) t :false) h))
    (when (file-exists-p path)
      (puthash "content_mtime_ns"
               (angelia-server--time-ns
                (file-attribute-modification-time
                 (if (stringp (car attrs))
                     (file-attributes (file-truename path))
                   attrs)))
               h))
    (let ((a (and attrs (angelia-server--attrs-hash attrs))))
      (when a
        (puthash "uid_number" (file-attribute-user-id ids) a)
        (puthash "gid_number" (file-attribute-group-id ids) a))
      (puthash "attrs" (or a :null) h))
    h))

(defconst angelia-server--near-max-names 500
  "Directories with more matching names than this are reported without them.")

(defun angelia-server--add-near (params result)
  "Add what PARAMS->near asks about other files to RESULT, and return RESULT.
Opening a file makes Emacs ask about many files around it, which would each be a
round trip.  The request is {dirs, regexp, names}.  For each of the directories
DIRS, RESULT->near gets {dir, stat, names, stats}: its own status, the names in
it that match REGEXP (absent when it cannot be listed), and the status of those
that are among NAMES."
  (when-let ((near (gethash "near" params)))
    (let ((regexp (gethash "regexp" near))
          (wanted (append (gethash "names" near) nil)))
      (puthash
       "near"
       (vconcat
        (mapcar
         (lambda (dir)
           (let* ((h (make-hash-table :test #'equal))
                  (full (expand-file-name dir))
                  (names (if regexp
                             (condition-case nil
                                 (directory-files full nil regexp t)
                               (error 'unknown))
                           'unknown)))
             (puthash "dir" dir h)
             (puthash "stat" (angelia-server--stat-hash full) h)
             (when (and (listp names)
                        (<= (length names) angelia-server--near-max-names))
               (let ((stats (make-hash-table :test #'equal)))
                 (dolist (name names)
                   (when (member name wanted)
                     (puthash name (angelia-server--stat-hash
                                    (expand-file-name name full))
                              stats)))
                 (puthash "names" (vconcat names) h)
                 (puthash "stats" stats h)))
             h))
         (gethash "dirs" near)))
       result)))
  result)

(defun angelia-server--file-stat (_conn params)
  "Return the status of PARAMS->path; see `angelia-server--stat-hash'.
PARAMS->near is as for `angelia-server--add-near'."
  (angelia-server--add-near
   params (angelia-server--stat-hash
           (angelia-server--require-string-path "file/stat" params))))

(defconst angelia-server--default-chunk-size (* 64 1024)
  "Default chunk size in bytes for streaming reads and writes.")

(defun angelia-server--file-read (conn params)
  "Streamed read.  Returns `{session, size}'; the file bytes follow as a
sequence of `session/event {kind: \"chunk\", data: STR-base64}'
notifications terminated by `kind: \"end\"'.  Optional `chunk-size'
overrides `angelia-server--default-chunk-size', and `limit' stops after that
many bytes.  `attrs' in the reply are those of the file that is being read.
PARAMS->near is as for `angelia-server--add-near'.

Emission is deferred via `run-at-time' so the JSON-RPC response reaches
the client BEFORE its chunks do; otherwise the client would receive
events for a session it has not yet registered a callback for."
  (let* ((path (angelia-server--require-string-path "file/read" params))
         (chunk-size (or (and (hash-table-p params)
                              (gethash "chunk-size" params))
                         angelia-server--default-chunk-size))
         (limit (and (hash-table-p params) (gethash "limit" params)))
         ;; Follow symlinks: a link's own size is the length of its target name.
         (attrs (file-attributes (file-truename path) 'string))
         (size (and attrs (file-attribute-size attrs))))
    (unless attrs
      (signal 'file-missing (list (format "file/read: not found: %s" path))))
    (when (eq t (file-attribute-type attrs))
      (signal 'file-error (list (format "file/read: is a directory: %s" path))))
    (unless (file-readable-p path)
      (signal 'permission-denied
              (list (format "file/read: permission denied: %s" path))))
    (when (integerp limit) (setq size (min size limit)))
    (let ((session (angelia-server--make-session-id))
          (result (make-hash-table :test #'equal)))
      (angelia-server--register-session
       session (list :kind 'file-read :path path :size size))
      (puthash "session" session result)
      (puthash "size" size result)
      (puthash "attrs" (angelia-server--attrs-hash attrs) result)
      (angelia-server--add-near params result)
      (let ((offset 0))
        (cl-labels
            ((step ()
               ;; A vanished registry row means the client closed the
               ;; session between chunks (session/close): stop streaming.
               (when (gethash session angelia-server--sessions)
                 (condition-case err
                     (cond
                      ((>= offset size)
                       (angelia-server--end-session conn session))
                      ((angelia-server--held-back-p)
                       (run-at-time 0.02 nil #'step))
                      (t
                       (let* ((end (min size (+ offset chunk-size)))
                              (bytes (with-temp-buffer
                                       (set-buffer-multibyte nil)
                                       (insert-file-contents-literally
                                        path nil offset end)
                                       (buffer-string)))
                              (payload (make-hash-table :test #'equal)))
                         (puthash "data" (base64-encode-string bytes t)
                                  payload)
                         (angelia-server--send-session-event
                          conn session "chunk" payload)
                         (setq offset end)
                         ;; Re-arm instead of looping: one chunk per timer
                         ;; firing yields to the event loop, so other
                         ;; requests (notably a cancelling session/close)
                         ;; interleave with a large read instead of being
                         ;; starved until the whole file has streamed.
                         (run-at-time 0 nil #'step))))
                   (error
                    (angelia-server--log-error err)
                    (let ((p (make-hash-table :test #'equal)))
                      (puthash "message" (error-message-string err) p)
                      (angelia-server--send-session-event
                       conn session "error" p))
                    (angelia-server--end-session conn session))))))
          (run-at-time 0 nil #'step)))
      result)))

(defconst angelia-server--upload-prefix ".angelia-write-"
  "Name prefix of the temporary files uploads are collected in.")

(defun angelia-server--upload-file-p (file)
  "Return nil unless FILE is one of our upload files.
The value is `new' when the save creates its target, `old' when it replaces it."
  (let ((name (file-name-nondirectory (or file ""))))
    (cond ((string-prefix-p (concat angelia-server--upload-prefix "new-") name) 'new)
          ((string-prefix-p angelia-server--upload-prefix name) 'old))))

(defun angelia-server--begin-write (method params)
  "Prepare a write to PARAMS->path; return a plist (:path :tmp :in-place).
Symlinks are followed, so the save changes the file and not the link.  With
PARAMS->append the temp file starts out as a copy of the current contents.
METHOD is the calling method name, for errors."
  (let* ((path (file-truename (angelia-server--require-string-path method params)))
         (append (eq t (gethash "append" params)))
         (dir (file-name-directory path))
         (attrs (file-attributes path 'integer)))
    (unless (file-directory-p dir)
      (signal 'file-missing
              (list (format "%s: parent directory does not exist: %s" method dir))))
    (when (eq t (file-attribute-type attrs))
      (signal 'file-error (list (format "%s: is a directory: %s" method path))))
    (unless (file-writable-p path)
      (signal 'permission-denied
              (list (format "%s: permission denied: %s" method path))))
    (let* ((dir-ok (file-writable-p dir))
           (tmp (make-temp-file
                 (expand-file-name
                  (concat angelia-server--upload-prefix (unless attrs "new-"))
                  (if dir-ok dir temporary-file-directory))))
           (tmp-gid (file-attribute-group-id (file-attributes tmp 'integer))))
      (when (and append attrs)
        (copy-file path tmp t))
      (list :path path :tmp tmp
            ;; A rename gives the target a new inode.  Where that would lose
            ;; hard links or the owner, overwrite the contents instead.
            :in-place (and attrs
                           (or (not dir-ok)
                               (> (file-attribute-link-number attrs) 1)
                               (/= (file-attribute-user-id attrs) (user-uid))
                               (/= (file-attribute-group-id attrs) tmp-gid)))))))

(defun angelia-server--append-bytes (bytes file)
  "Append the unibyte string BYTES to FILE unchanged."
  (let ((coding-system-for-write 'no-conversion))
    (write-region bytes nil file t 'silent)))

(defun angelia-server--commit-write (write)
  "Move the temp file of WRITE, from `--begin-write', onto its target.
Keeps the permissions of an existing target; a new file gets the default ones.
Returns the target's new attributes as a hash."
  (let ((path (plist-get write :path))
        (tmp (plist-get write :tmp)))
    (cond
     ((plist-get write :in-place)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally tmp)
        (let ((coding-system-for-write 'no-conversion))
          (write-region (point-min) (point-max) path nil 'silent)))
      (delete-file tmp))
     (t
      (if (file-exists-p path)
          (progn
            (ignore-errors
              (set-file-extended-attributes tmp (file-extended-attributes path)))
            (set-file-modes tmp (file-modes path)))
        (set-file-modes tmp (logand #o666 (default-file-modes))))
      (rename-file tmp path t)))
    (angelia-server--attrs-hash (file-attributes path 'string))))

(defun angelia-server--file-write (_conn params)
  "Write PARAMS->data (base64) to PARAMS->path in one request.
For contents that fit one chunk; larger ones use the `file/write-open' flow.
Returns {written, attrs, stat}."
  (let* ((bytes (base64-decode-string (gethash "data" params)))
         (write (angelia-server--begin-write "file/write" params))
         (h (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (angelia-server--append-bytes bytes (plist-get write :tmp))
          (puthash "attrs" (angelia-server--commit-write write) h)
          (puthash "stat" (angelia-server--stat-hash (plist-get write :path)) h)
          (puthash "written" (length bytes) h))
      (ignore-errors (delete-file (plist-get write :tmp))))
    h))

(defun angelia-server--file-write-open (_conn params)
  "Open an atomic chunked write to PARAMS->path of declared PARAMS->size bytes.
Returns `{session}'.  Bytes are buffered into a temp file;
`file/write-finish' puts it into place.  If the session is closed without
finishing, `--cleanup-session' deletes the temp file."
  (let ((size (and (hash-table-p params) (gethash "size" params))))
    (angelia-server--require-string-path "file/write-open" params)
    (unless (integerp size)
      (error "file/write-open: missing integer `size' parameter"))
    (let ((write (angelia-server--begin-write "file/write-open" params))
          (session (angelia-server--make-session-id))
          (result (make-hash-table :test #'equal)))
      (angelia-server--register-session
       session
       (append (list :kind 'file-write :expected-size size :written-so-far 0)
               write))
      (puthash "session" session result)
      result)))

(defun angelia-server--file-write-chunk (_conn params)
  "Append PARAMS->data (base64) to the open write session PARAMS->session.
Returns `{accepted: N}' where N is the running byte count."
  (let* ((session (and (hash-table-p params) (gethash "session" params)))
         (b64 (and (hash-table-p params) (gethash "data" params)))
         (state (and session (gethash session angelia-server--sessions))))
    (unless (and (stringp session) state
                 (eq (plist-get state :kind) 'file-write))
      (error "file/write-chunk: unknown or wrong-kind session: %S" session))
    (unless (stringp b64)
      (error "file/write-chunk: missing string `data' parameter"))
    (let* ((bytes (base64-decode-string b64))
           (tmp (plist-get state :tmp))
           (running (+ (plist-get state :written-so-far) (length bytes))))
      (angelia-server--append-bytes bytes tmp)
      ;; plist-put mutates in place for existing keys, but we re-store the
      ;; (possibly new) head defensively.
      (puthash session
               (plist-put state :written-so-far running)
               angelia-server--sessions)
      (let ((h (make-hash-table :test #'equal)))
        (puthash "accepted" running h)
        h))))

(defun angelia-server--file-write-finish (conn params)
  "Put the tmp file for PARAMS->session into place at its target path.
Ends the session (emitting `kind: \"end\"') and returns `{written, attrs, stat}'.
If the running byte count differs from the declared size, signals an
error and leaves the tmp file in place for `--cleanup-session' to drop."
  (let* ((session (and (hash-table-p params) (gethash "session" params)))
         (state (and session (gethash session angelia-server--sessions))))
    (unless (and (stringp session) state
                 (eq (plist-get state :kind) 'file-write))
      (error "file/write-finish: unknown or wrong-kind session: %S" session))
    (let ((expected (plist-get state :expected-size))
          (written (plist-get state :written-so-far))
          (h (make-hash-table :test #'equal)))
      (unless (equal expected written)
        (error "file/write-finish: size mismatch (declared=%S written=%S)"
               expected written))
      (puthash "attrs" (angelia-server--commit-write state) h)
      (puthash "stat" (angelia-server--stat-hash (plist-get state :path)) h)
      (puthash "written" written h)
      ;; tmp is gone; clear it from state so cleanup doesn't try to delete
      ;; the now-renamed target file.
      (puthash session
               (plist-put state :tmp nil)
               angelia-server--sessions)
      (angelia-server--end-session conn session)
      h)))

(defun angelia-server--file-exists (_conn params)
  "Return t when PARAMS->path exists, nil otherwise."
  (let ((path (angelia-server--require-string-path "file/exists" params)))
    (if (file-exists-p path) t nil)))

(defun angelia-server--file-directory-p (_conn params)
  "Return t when PARAMS->path is a directory, nil otherwise."
  (let ((path (angelia-server--require-string-path "file/directory-p" params)))
    (if (file-directory-p path) t nil)))

(defun angelia-server--file-attributes (_conn params)
  "Return a hash of stat info for PARAMS->path."
  (let* ((path (angelia-server--require-string-path "file/attributes" params))
         (attrs (file-attributes path 'string)))
    (unless attrs
      (signal 'file-missing (list (format "file/attributes: not found: %s" path))))
    (angelia-server--attrs-hash attrs)))

(defun angelia-server--file-list-dir (_conn params)
  "List PARAMS->path.  Returns {entries: [{name,type,size}...]}."
  (let* ((path (angelia-server--require-string-path "file/list-dir" params))
         (names (directory-files path nil nil 'nosort))
         (entries
          (mapcar
           (lambda (name)
             (let* ((full (expand-file-name name path))
                    (attrs (file-attributes full))
                    (h (make-hash-table :test #'equal)))
               (puthash "name" name h)
               (puthash "type"
                        (if attrs (angelia-server--attr-type attrs) "file")
                        h)
               (when (and attrs (file-attribute-size attrs))
                 (puthash "size" (file-attribute-size attrs) h))
               h))
           names))
         (result (make-hash-table :test #'equal)))
    (puthash "entries" (vconcat entries) result)
    result))

(defun angelia-server--file-mkdir (_conn params)
  "Create the directory PARAMS->path.
When PARAMS->parents is non-nil, create intermediate directories too.
Returns t."
  (let ((path (angelia-server--require-string-path "file/mkdir" params))
        (parents (and (hash-table-p params) (gethash "parents" params))))
    (make-directory path (and parents (not (eq parents :json-false))))
    t))

(defun angelia-server--file-delete (_conn params)
  "Delete the file PARAMS->path.  Returns t."
  (let ((path (angelia-server--require-string-path "file/delete" params)))
    (delete-file path)
    t))

(defun angelia-server--file-delete-directory (_conn params)
  "Delete the directory PARAMS->path.
When PARAMS->recursive is non-nil and not `:false', also delete contents.
Returns t."
  (let ((path (angelia-server--require-string-path "file/delete-directory" params))
        (recursive (and (hash-table-p params) (gethash "recursive" params))))
    (delete-directory path (and recursive (not (eq recursive :false))))
    t))

(defun angelia-server--file-copy (_conn params)
  "Copy PARAMS->from to PARAMS->to.
PARAMS->ok-if-exists controls overwrite (default nil).  Returns t."
  (let ((from (and (hash-table-p params) (gethash "from" params)))
        (to (and (hash-table-p params) (gethash "to" params)))
        (ok (and (hash-table-p params) (gethash "ok-if-exists" params))))
    (unless (stringp from) (error "file/copy: missing string `from'"))
    (unless (stringp to)   (error "file/copy: missing string `to'"))
    (copy-file (expand-file-name from) (expand-file-name to)
               (and ok (not (eq ok :false)))
               t t t)
    t))

(defun angelia-server--file-rename (_conn params)
  "Rename PARAMS->from to PARAMS->to.
PARAMS->ok-if-exists controls overwrite (default nil).  Returns t."
  (let ((from (and (hash-table-p params) (gethash "from" params)))
        (to (and (hash-table-p params) (gethash "to" params)))
        (ok (and (hash-table-p params) (gethash "ok-if-exists" params))))
    (unless (stringp from) (error "file/rename: missing string `from'"))
    (unless (stringp to)   (error "file/rename: missing string `to'"))
    (rename-file (expand-file-name from) (expand-file-name to)
                 (and ok (not (eq ok :false))))
    t))

(defun angelia-server--file-symlink-target (_conn params)
  "Return the link target of PARAMS->path, or :null if PATH isn't a symlink."
  (let* ((path (angelia-server--require-string-path "file/symlink-target" params))
         (target (file-symlink-p path)))
    (if (stringp target) target :null)))

(defun angelia-server--file-make-symlink (_conn params)
  "Create symlink at PARAMS->linkpath pointing to PARAMS->target.  Returns t."
  (let ((target (and (hash-table-p params) (gethash "target" params)))
        (linkpath (and (hash-table-p params) (gethash "linkpath" params)))
        (ok (and (hash-table-p params) (gethash "ok-if-exists" params))))
    (unless (and (stringp target) (stringp linkpath))
      (error "file/symlink: missing string `target' or `linkpath'"))
    (make-symbolic-link target (expand-file-name linkpath)
                        (and ok (not (eq ok :false))))
    t))

(defun angelia-server--file-set-modes (_conn params)
  "Set the file modes of PARAMS->path to PARAMS->mode (integer).  Returns t."
  (let ((path (angelia-server--require-string-path "file/set-modes" params))
        (mode (and (hash-table-p params) (gethash "mode" params))))
    (unless (integerp mode)
      (error "file/set-modes: missing integer `mode'"))
    (set-file-modes path mode)
    t))

(defun angelia-server--file-set-times (_conn params)
  "Set the mtime of PARAMS->path to PARAMS->time (seconds since epoch).
nil time means now.  Returns t."
  (let* ((path (angelia-server--require-string-path "file/set-times" params))
         (time (and (hash-table-p params) (gethash "time" params)))
         (time-val (cond ((or (null time) (eq time :null)) nil)
                         ((numberp time) (seconds-to-time time))
                         (t (error "file/set-times: time must be a number")))))
    (set-file-times path time-val)
    t))

(defun angelia-server--file-writable-p (_conn params)
  "Return t if PARAMS->path is writable (real `access(W_OK)' check)."
  (let ((path (angelia-server--require-string-path "file/writable-p" params)))
    (if (file-writable-p path) t nil)))

(defun angelia-server--file-executable-p (_conn params)
  "Return t if PARAMS->path is executable."
  (let ((path (angelia-server--require-string-path "file/executable-p" params)))
    (if (file-executable-p path) t nil)))

(defun angelia-server--file-list-dir-attrs (_conn params)
  "List PARAMS->path with full attributes per entry.
Returns {entries: [{name, type, size, mode, mtime, ...}, ...]}."
  (let* ((path (angelia-server--require-string-path "file/list-dir-attrs" params))
         (entries (directory-files-and-attributes path nil nil 'nosort 'string))
         (result-entries
          (mapcar
           (lambda (e)
             (let* ((name (car e))
                    (h (angelia-server--attrs-hash (cdr e))))
               (puthash "name" name h)
               h))
           entries))
         (result (make-hash-table :test #'equal)))
    (puthash "entries" (vconcat result-entries) result)
    result))

(defun angelia-server--file-completions (_conn params)
  "Return `{names: [...]}' completion candidates against PARAMS->path.
PARAMS->file is the prefix being completed (default \"\")."
  (let* ((path (angelia-server--require-string-path "file/completions" params))
         (file (or (and (hash-table-p params) (gethash "file" params)) ""))
         (matches (file-name-all-completions
                   file (file-name-as-directory path)))
         (result (make-hash-table :test #'equal)))
    (puthash "names" (vconcat matches) result)
    result))

(defun angelia-server--watch-flags (flag-strs)
  "Map FLAG-STRS (a vector/list of strings) to `file-notify-add-watch' flags.
Recognises \"change\" and \"attribute-change\"; defaults to (change)."
  (let ((flags '()))
    (when (or (vectorp flag-strs) (listp flag-strs))
      (mapc (lambda (s)
              (cond ((equal s "change") (push 'change flags))
                    ((equal s "attribute-change") (push 'attribute-change flags))))
            (append flag-strs nil)))
    (or flags '(change))))

(defun angelia-server--emit-fsevent (conn session action file)
  "Push an `fsevent' session event: ACTION (a string) on FILE's basename."
  (let ((payload (make-hash-table :test #'equal)))
    (puthash "action" action payload)
    (puthash "file" (file-name-nondirectory (or file "")) payload)
    (angelia-server--send-session-event conn session "fsevent" payload)))

(defun angelia-server--make-watch-callback (conn session)
  "Return a `file-notify' callback forwarding events on SESSION to CONN.
Each event becomes a `kind: \"fsevent\"' carrying the basename of the changed
file and the action string.  `renamed' is split into a `deleted' of the old
name plus a `created' of the new, so the client's `file-notify-callback' (which
drops a bare `renamed') still sees both halves.  `stopped' ends the session."
  (lambda (event)
    ;; EVENT = (DESCRIPTOR ACTION FILE [FILE1]).
    (let* ((action (nth 1 event))
           (file   (nth 2 event))
           (file1  (nth 3 event))
           (upload (angelia-server--upload-file-p file)))
      (condition-case err
          (pcase action
            ('stopped (angelia-server--end-session conn session))
            ;; Our own upload file is an implementation detail: report the save
            ;; it is renamed into, and nothing else about it.
            ((and 'renamed (guard upload))
             (when file1
               (angelia-server--emit-fsevent
                conn session (if (eq upload 'new) "created" "changed") file1)))
            ((guard upload) nil)
            ('renamed
             (angelia-server--emit-fsevent conn session "deleted" file)
             (when file1
               (angelia-server--emit-fsevent conn session "created" file1)))
            (_ (angelia-server--emit-fsevent
                conn session (symbol-name action) file)))
        (error (angelia-server--log-error err))))))

(defvar angelia-server--native-watch (featurep 'dbusbind)
  "Non-nil when this Emacs can deliver file-notify events in batch mode.
Only builds with D-Bus support read the event queue there; the others would
read stdin instead, so directories are polled on them.")

(defconst angelia-server--poll-interval 2
  "Seconds between looks at a directory that has to be polled.")

(defun angelia-server--directory-snapshot (dir)
  "Return a hash of NAME -> (MTIME SIZE INODE) for the entries of DIR."
  (let ((h (make-hash-table :test #'equal)))
    (dolist (e (ignore-errors
                 (directory-files-and-attributes
                  dir nil directory-files-no-dot-files-regexp t)))
      (puthash (car e)
               (list (file-attribute-modification-time (cdr e))
                     (file-attribute-size (cdr e))
                     (file-attribute-inode-number (cdr e)))
               h))
    h))

(defun angelia-server--poll-directory (dir callback)
  "Call CALLBACK with file-notify style events for changes in DIR.
Returns the polling timer."
  (let ((old (angelia-server--directory-snapshot dir)))
    (run-at-time
     angelia-server--poll-interval angelia-server--poll-interval
     (lambda ()
       (let ((new (angelia-server--directory-snapshot dir)))
         (cl-flet ((emit (action name)
                     (funcall callback (list nil action (expand-file-name name dir)))))
           (maphash (lambda (name sig)
                      (let ((was (gethash name old)))
                        (cond ((null was) (emit 'created name))
                              ((not (equal was sig)) (emit 'changed name)))))
                    new)
           (maphash (lambda (name _) (unless (gethash name new) (emit 'deleted name)))
                    old))
         (setq old new))))))

(defun angelia-server--file-watch (conn params)
  "Watch PARAMS->path (a directory) and stream changes as session events.
Returns {session}.  PARAMS->flags is an array of strings (\"change\",
\"attribute-change\"); defaults to (\"change\").  The client always passes a
directory (filenotify reduces a file watch to its parent) and filters by
basename on its side, so this watches the whole directory."
  (let* ((path (angelia-server--require-string-path "file/watch" params))
         (flag-strs (and (hash-table-p params) (gethash "flags" params)))
         (flags (angelia-server--watch-flags flag-strs))
         (session (angelia-server--make-session-id))
         (result (make-hash-table :test #'equal))
         (callback (angelia-server--make-watch-callback conn session)))
    (angelia-server--register-session
     session
     (append (list :kind 'file-watch :path path)
             (if angelia-server--native-watch
                 (list :descriptor (file-notify-add-watch path flags callback))
               (list :timer (angelia-server--poll-directory path callback)))))
    (angelia-server--log "file/watch: session=%s path=%s flags=%S"
                         session path flags)
    (puthash "session" session result)
    result))

(defun angelia-server--file-unwatch (conn params)
  "Stop the watch identified by PARAMS->session.  Returns t.
`angelia-server--end-session' runs the `file-watch' cleanup (rm-watch) and
emits the terminal `end' event."
  (let ((session (and (hash-table-p params) (gethash "session" params))))
    (unless (stringp session) (error "file/unwatch: missing string `session'"))
    (angelia-server--end-session conn session)
    t))

(defun angelia-server--search-argv (regexp dir)
  "Return the search command line for REGEXP under DIR.
Prefers `rg --vimgrep' (file:line:col:text); falls back to `grep -rnH'
\(file:line:text).  DIR is passed absolute so emitted paths are absolute."
  (if (executable-find "rg")
      (list "rg" "--vimgrep" "--no-heading" "--color=never" "--" regexp dir)
    (list "grep" "-rnH" "--" regexp dir)))

(defun angelia-server--emit-search-line (conn session line)
  "Parse one vimgrep/grep LINE and emit a `match' event; non-nil if emitted.
Handles both `file:line:col:text' (rg) and `file:line:text' (grep, col 0)."
  (when (string-match
         "\\`\\(.+?\\):\\([0-9]+\\):\\(?:\\([0-9]+\\):\\)?\\(.*\\)\\'" line)
    (let ((payload (make-hash-table :test #'equal)))
      (puthash "file" (match-string 1 line) payload)
      (puthash "line" (string-to-number (match-string 2 line)) payload)
      (puthash "col" (if (match-string 3 line)
                         (string-to-number (match-string 3 line)) 0)
               payload)
      (puthash "text" (match-string 4 line) payload)
      (angelia-server--send-session-event conn session "match" payload)
      t)))

(defun angelia-server--file-search (conn params)
  "Stream search hits under PARAMS->path matching PARAMS->regexp.
Returns {session}.  Emits `session/event {kind:\"match\", file, line, col, text}'
per hit and a terminal `kind:\"end\"' when the search process exits.
PARAMS->max (>0) caps emitted matches; the process is killed once the cap is
reached.  The session is `:kind proc' so the standard cleanup kills the process
if the client abandons it."
  (let* ((dir (angelia-server--require-string-path "file/search" params))
         (regexp (and (hash-table-p params) (gethash "regexp" params)))
         (max (and (hash-table-p params) (gethash "max" params)))
         (cap (if (and (integerp max) (> max 0)) max 0)))
    (unless (stringp regexp) (error "file/search: missing string `regexp'"))
    (let* ((session (angelia-server--make-session-id))
           (count 0)
           (buffer "")
           (proc nil))
      (setq proc
            (make-process
             :name (format "angelia-search-%s" session)
             :command (angelia-server--search-argv regexp dir)
             :coding 'utf-8
             :connection-type 'pipe
             :noquery t
             :filter
             (lambda (_p chunk)
               (setq buffer (concat buffer chunk))
               (let (nl)
                 (while (setq nl (string-match "\n" buffer))
                   (let ((line (substring buffer 0 nl)))
                     (setq buffer (substring buffer (1+ nl)))
                     (when (and (> (length line) 0)
                                (or (= cap 0) (< count cap))
                                (angelia-server--emit-search-line
                                 conn session line))
                       (setq count (1+ count))
                       (when (and (> cap 0) (>= count cap) (process-live-p proc))
                         (ignore-errors (delete-process proc))))))))
             :sentinel
             (lambda (p _event)
               (when (memq (process-status p)
                           '(exit signal failed closed))
                 (angelia-server--end-session conn session)))))
      (angelia-server--register-session
       session (list :kind 'proc :process proc))
      (angelia-server--log "file/search: session=%s dir=%s cap=%d" session dir cap)
      (let ((result (make-hash-table :test #'equal)))
        (puthash "session" session result)
        result))))

(defun angelia-server--file-system-info (_conn params)
  "Return {total, free, avail} bytes for PARAMS->path's filesystem.
The server runs on the remote host, so its own `file-system-info' already
reports the right device; empty hash when the platform can't answer."
  (let* ((path (angelia-server--require-string-path "file/fs-info" params))
         (info (file-system-info path))
         (h (make-hash-table :test #'equal)))
    (when info
      (puthash "total" (nth 0 info) h)
      (puthash "free"  (nth 1 info) h)
      (puthash "avail" (nth 2 info) h))
    h))

(defun angelia-server--lockfile (path)
  "Return the Emacs-style lock path (`.#NAME') beside PATH."
  (let* ((abs (expand-file-name path))
         (dir (file-name-directory abs))
         (base (file-name-nondirectory (directory-file-name abs))))
    (concat dir ".#" base)))

(defun angelia-server--file-lock (_conn params)
  "Create PATH's lock symlink (`.#NAME' -> PARAMS->owner), stealing any prior.
Matches Emacs's own lock convention (a dangling symlink whose target is the
owner string), so a local Emacs editing the same file interoperates.  Returns t."
  (let ((path (angelia-server--require-string-path "file/lock" params))
        (owner (and (hash-table-p params) (gethash "owner" params))))
    (unless (stringp owner) (error "file/lock: missing string `owner'"))
    (let ((lock (angelia-server--lockfile path)))
      (ignore-errors (delete-file lock))
      (make-symbolic-link owner lock t))
    t))

(defun angelia-server--file-unlock (_conn params)
  "Remove PATH's lock symlink when it is owned by PARAMS->owner (or owner nil).
Returns t."
  (let* ((path (angelia-server--require-string-path "file/unlock" params))
         (owner (and (hash-table-p params) (gethash "owner" params)))
         (lock (angelia-server--lockfile path))
         (target (file-symlink-p lock)))
    (when (and target (or (null owner) (equal target owner)))
      (ignore-errors (delete-file lock)))
    t))

(defun angelia-server--file-locked-p (_conn params)
  "Return {owner: <lock owner string> | :null} for PARAMS->path."
  (let* ((path (angelia-server--require-string-path "file/locked-p" params))
         (lock (angelia-server--lockfile path))
         (target (file-symlink-p lock))
         (h (make-hash-table :test #'equal)))
    (puthash "owner" (if (stringp target) target :null) h)
    h))

(angelia-server-register-method "file/read"             #'angelia-server--file-read)
(angelia-server-register-method "file/stat"             #'angelia-server--file-stat)
(angelia-server-register-method "file/write"            #'angelia-server--file-write)
(angelia-server-register-method "file/write-open"       #'angelia-server--file-write-open)
(angelia-server-register-method "file/write-chunk"      #'angelia-server--file-write-chunk)
(angelia-server-register-method "file/write-finish"     #'angelia-server--file-write-finish)
(angelia-server-register-method "file/exists"           #'angelia-server--file-exists)
(angelia-server-register-method "file/directory-p"      #'angelia-server--file-directory-p)
(angelia-server-register-method "file/attributes"       #'angelia-server--file-attributes)
(angelia-server-register-method "file/list-dir"         #'angelia-server--file-list-dir)
(angelia-server-register-method "file/list-dir-attrs"   #'angelia-server--file-list-dir-attrs)
(angelia-server-register-method "file/mkdir"            #'angelia-server--file-mkdir)
(angelia-server-register-method "file/delete"           #'angelia-server--file-delete)
(angelia-server-register-method "file/delete-directory" #'angelia-server--file-delete-directory)
(angelia-server-register-method "file/copy"             #'angelia-server--file-copy)
(angelia-server-register-method "file/rename"           #'angelia-server--file-rename)
(angelia-server-register-method "file/symlink-target"   #'angelia-server--file-symlink-target)
(angelia-server-register-method "file/symlink"          #'angelia-server--file-make-symlink)
(angelia-server-register-method "file/set-modes"        #'angelia-server--file-set-modes)
(angelia-server-register-method "file/set-times"        #'angelia-server--file-set-times)
(angelia-server-register-method "file/writable-p"       #'angelia-server--file-writable-p)
(angelia-server-register-method "file/executable-p"     #'angelia-server--file-executable-p)
(angelia-server-register-method "file/completions"      #'angelia-server--file-completions)
(angelia-server-register-method "file/watch"            #'angelia-server--file-watch)
(angelia-server-register-method "file/unwatch"          #'angelia-server--file-unwatch)
(angelia-server-register-method "file/search"           #'angelia-server--file-search)
(angelia-server-register-method "file/fs-info"          #'angelia-server--file-system-info)
(angelia-server-register-method "file/lock"             #'angelia-server--file-lock)
(angelia-server-register-method "file/unlock"           #'angelia-server--file-unlock)
(angelia-server-register-method "file/locked-p"         #'angelia-server--file-locked-p)

;; ---------------------------------------------------------------------------
;; Remote process / PTY handlers.

(defconst angelia-server--proc-allowed-signals
  '("TERM" "KILL" "INT" "HUP" "QUIT")
  "Signal names the wire protocol accepts; mapped to SIGTERM/SIGKILL/etc.")

(defun angelia-server--proc-require-session (method params)
  "Look up PARAMS->session as a `proc' session.  Signal error if not present."
  (let* ((session (and (hash-table-p params) (gethash "session" params)))
         (state (and session (gethash session angelia-server--sessions))))
    (unless (and state (eq (plist-get state :kind) 'proc))
      (error "%s: unknown or wrong-kind session: %S" method session))
    (cons session state)))

(defun angelia-server--proc-make-filter (conn session)
  "Return a process filter that forwards bytes as session/event kind=output."
  (lambda (_proc bytes)
    (let ((p (make-hash-table :test #'equal)))
      (puthash "data" (base64-encode-string bytes t) p)
      (angelia-server--send-session-event conn session "output" p))))

(defun angelia-server--proc-extract-signal-name (event)
  "Parse the signal name out of EVENT (a sentinel event string).
Recognises both the C-style upper-case forms (`SIGTERM', `TERM',
`\"killed by signal SIGTERM\"') AND Emacs's own lower-case sentinel
strings (`interrupt', `terminated', `hangup', ...) -- the lower-case
forms are what Emacs actually emits in batch mode for most signals,
so without these branches `:signal' came back as nil and clients had
to substring-match the event field for hints."
  (let ((e (string-trim event)))
    (cond
     ((string-match "killed by signal[^A-Z]*\\([A-Z]+\\)" e)
      (let ((s (match-string 1 e)))
        (if (string-prefix-p "SIG" s) (substring s 3) s)))
     ((string-match "\\bSIG\\([A-Z]+\\)\\b" e)
      (match-string 1 e))
     ((string-match "\\b\\(TERM\\|KILL\\|INT\\|HUP\\|QUIT\\|PIPE\\)\\b" e)
      (match-string 1 e))
     ;; Emacs's own lower-case sentinel phrasing.
     ((string-match-p "\\`interrupt" e)   "INT")
     ((string-match-p "\\`terminated" e)  "TERM")
     ((string-match-p "\\`killed" e)      "KILL")
     ((string-match-p "\\`hangup" e)      "HUP")
     ((string-match-p "\\`quit" e)        "QUIT")
     ((string-match-p "broken pipe" e)    "PIPE"))))

(defun angelia-server--proc-make-sentinel (conn session)
  "Return a sentinel that emits kind=exit then ends the session on death."
  (lambda (proc event)
    (let ((status (process-status proc)))
      (when (memq status '(exit signal failed closed))
        (let* ((exit-code (process-exit-status proc))
               (signal-name (angelia-server--proc-extract-signal-name event))
               (p (make-hash-table :test #'equal)))
          (puthash "code" (if (eq status 'exit) exit-code :null) p)
          (puthash "signal" (or signal-name :null) p)
          (puthash "event" (string-trim event) p)
          (angelia-server--send-session-event conn session "exit" p))
        (angelia-server--end-session conn session)))))

(defun angelia-server--proc-start (conn params)
  "Spawn a PTY-backed remote process and stream its output as session events.
Returns `{session, pid}'.  Recognised params:
  argv  vector of strings -- argv[0] is the program, rest are args.
  cwd   optional working directory.
  env   optional hash-table merged into `process-environment'.
  rows  optional initial PTY rows.
  cols  optional initial PTY columns."
  (let* ((argv (and (hash-table-p params) (gethash "argv" params)))
         (cwd  (and (hash-table-p params) (gethash "cwd" params)))
         (env  (and (hash-table-p params) (gethash "env" params)))
         (rows (and (hash-table-p params) (gethash "rows" params)))
         (cols (and (hash-table-p params) (gethash "cols" params)))
         (persist (and (hash-table-p params) (gethash "persist" params)))
         (backend-name (and (hash-table-p params) (gethash "backend" params)))
         (raw-argv (append argv nil))
         (effective-backend nil))
    (unless (and (vectorp argv) (> (length argv) 0)
                 (cl-every #'stringp raw-argv))
      (error "proc/start: `argv' must be a non-empty vector of strings"))
    ;; If persistence was requested, swap argv for the backend-wrapped form.
    (when (stringp persist)
      (let* ((chosen-name (or backend-name
                              (angelia-server--default-backend-name)))
             (backend (and chosen-name
                           (angelia-server--backend-by-name chosen-name))))
        (unless backend
          (error "proc/start: no persistence backend available (requested=%S, installed=%S)"
                 backend-name
                 (mapcar #'car (or angelia-server--proc-backends
                                   (progn (angelia-server--init-proc-backends)
                                          angelia-server--proc-backends)))))
        (setq raw-argv (funcall (angelia-server--proc-backend-wrap-argv backend)
                                raw-argv persist)
              effective-backend chosen-name)))
    (let* ((session (angelia-server--make-session-id))
           (process-environment
            (if (hash-table-p env)
                (let ((envs (copy-sequence process-environment)))
                  (maphash (lambda (k v)
                             (push (format "%s=%s" k v) envs))
                           env)
                  envs)
              process-environment))
           (default-directory (or (and (stringp cwd) (file-name-as-directory cwd))
                                  default-directory))
           (proc (make-process
                  :name (format "angelia-pty-%s" session)
                  :command raw-argv
                  :coding 'binary
                  :connection-type 'pty
                  :noquery t
                  :filter (angelia-server--proc-make-filter conn session)
                  :sentinel (angelia-server--proc-make-sentinel conn session))))
      (when (and (integerp rows) (integerp cols))
        (ignore-errors (set-process-window-size proc rows cols)))
      (angelia-server--register-session
       session (list :kind 'proc :process proc
                     :persist persist :backend effective-backend))
      (let ((result (make-hash-table :test #'equal)))
        (puthash "session" session result)
        (puthash "pid" (process-id proc) result)
        (when effective-backend
          (puthash "backend" effective-backend result))
        result))))

(defun angelia-server--proc-input (_conn params)
  "Decode PARAMS->data (base64) and write it to the PTY's stdin.
Returns `{accepted: N}'."
  (let* ((cell (angelia-server--proc-require-session "proc/input" params))
         (state (cdr cell))
         (b64 (and (hash-table-p params) (gethash "data" params))))
    (unless (stringp b64)
      (error "proc/input: missing string `data'"))
    (let* ((bytes (base64-decode-string b64))
           (proc (plist-get state :process)))
      (process-send-string proc bytes)
      (let ((h (make-hash-table :test #'equal)))
        (puthash "accepted" (length bytes) h)
        h))))

(defun angelia-server--proc-resize (_conn params)
  "Resize the PTY for PARAMS->session to PARAMS->rows by PARAMS->cols."
  (let* ((cell (angelia-server--proc-require-session "proc/resize" params))
         (state (cdr cell))
         (rows (and (hash-table-p params) (gethash "rows" params)))
         (cols (and (hash-table-p params) (gethash "cols" params))))
    (unless (and (integerp rows) (integerp cols))
      (error "proc/resize: rows/cols must be integers"))
    (set-process-window-size (plist-get state :process) rows cols)
    (make-hash-table :test #'equal)))

(defun angelia-server--proc-signal (_conn params)
  "Send PARAMS->signal (a short name like \"TERM\") to PARAMS->session's PID."
  (let* ((cell (angelia-server--proc-require-session "proc/signal" params))
         (state (cdr cell))
         (sig (and (hash-table-p params) (gethash "signal" params))))
    (unless (member sig angelia-server--proc-allowed-signals)
      (error "proc/signal: signal must be one of %S, got %S"
             angelia-server--proc-allowed-signals sig))
    (signal-process (process-id (plist-get state :process)) (intern sig))
    (make-hash-table :test #'equal)))

(defun angelia-server--proc-list-persisted (_conn params)
  "Return `{sessions: [{name, backend, alive}, ...]}' across one/all backends."
  (angelia-server--init-proc-backends)
  (let* ((requested (and (hash-table-p params) (gethash "backend" params)))
         (backends (if requested
                       (let ((b (assoc requested angelia-server--proc-backends)))
                         (and b (list b)))
                     angelia-server--proc-backends))
         (rows '()))
    (dolist (entry backends)
      (let ((name (car entry))
            (b (cdr entry)))
        (dolist (item (or (ignore-errors
                            (funcall (angelia-server--proc-backend-list-fn b)))
                          '()))
          (let ((h (make-hash-table :test #'equal)))
            (puthash "name" (car item) h)
            (puthash "backend" name h)
            (puthash "alive" (if (cadr item) t :false) h)
            (push h rows)))))
    (let ((result (make-hash-table :test #'equal)))
      (puthash "sessions" (vconcat (nreverse rows)) result)
      result)))

(defun angelia-server--proc-reattach (conn params)
  "Open a fresh PTY session re-entering the persisted PARAMS->name on BACKEND.
PARAMS->backend is optional and defaults to the first available backend
\(dtach > tmux > screen), mirroring `proc/start's persist defaulting."
  (let* ((name (and (hash-table-p params) (gethash "name" params)))
         (backend-name (or (and (hash-table-p params) (gethash "backend" params))
                           (angelia-server--default-backend-name)))
         (backend (and backend-name
                       (angelia-server--backend-by-name backend-name))))
    (unless (stringp name)
      (error "proc/reattach: missing string `name'"))
    (unless backend
      (error "proc/reattach: unknown backend: %S (installed: %S)"
             backend-name (mapcar #'car angelia-server--proc-backends)))
    (let* ((argv (funcall (angelia-server--proc-backend-reattach backend) name))
           ;; Synthesize a `params' for proc/start that runs the reattach argv
           ;; directly (already wrapped; do NOT re-wrap via persist).
           (sub-params (make-hash-table :test #'equal)))
      (puthash "argv" (vconcat argv) sub-params)
      (let ((result (angelia-server--proc-start conn sub-params)))
        ;; Annotate the response with the backend + persist name so the
        ;; client can re-detach it later without remembering the original
        ;; call.
        (puthash "backend" backend-name result)
        (puthash "persist" name result)
        ;; Update the session row so cleanup/detach semantics behave
        ;; like a persisted spawn.
        (let* ((sid (gethash "session" result))
               (state (gethash sid angelia-server--sessions)))
          (when state
            (puthash sid
                     (plist-put (plist-put state :persist name)
                                :backend backend-name)
                     angelia-server--sessions)))
        result))))

(defun angelia-server--proc-detach (conn params)
  "Close the local-side PTY session PARAMS->session, leaving the persisted
process running.  Functionally identical to `session/close' -- the
connector (dtach/tmux/screen client) dies; the wrapped program survives
because it has been daemonised by its backend."
  (angelia-server--builtin-session-close conn params))

(defun angelia-server--proc-kill-persisted (_conn params)
  "Tear down persisted PARAMS->name in PARAMS->backend (calls backend kill-fn)."
  (let* ((name (and (hash-table-p params) (gethash "name" params)))
         (backend-name (and (hash-table-p params) (gethash "backend" params)))
         (backend (and backend-name
                       (angelia-server--backend-by-name backend-name))))
    (unless (stringp name)
      (error "proc/kill-persisted: missing string `name'"))
    (unless backend
      (error "proc/kill-persisted: unknown backend: %S" backend-name))
    (funcall (angelia-server--proc-backend-kill-fn backend) name)
    (make-hash-table :test #'equal)))

(defun angelia-server--proc-exec (conn params)
  "Spawn a non-PTY one-shot command on the remote and stream its output.
PARAMS keys (all but `argv' optional):
  argv   vector of strings -- argv[0] is the program, rest are args.
  cwd    working directory.
  env    hash-table of extra environment variables.
  stdin  base64-encoded bytes written to the process's stdin and EOF'd.
  project-env  \"wait\" to run in the environment of the project around `cwd',
         \"ready\" to do so only if it is loaded already.

Returns `{session, pid}'; pid is null if the environment is being loaded, and the
command starts when that is done.  Emits these `session/event' notifications:
  kind=env    {state: \"loading\"|\"error\", dir: STR, text: STR}
  kind=stdout {data: BASE64}
  kind=stderr {data: BASE64}
  kind=exit   {code: N|null, signal: STR|null, event: STR}
and finally the terminal `kind=end' from `--end-session'.

Modelled on `proc/start' but with `:connection-type 'pipe' so no PTY is
allocated; stderr is captured via a `make-pipe-process' stderr sink so
the two streams can be reported separately."
  (let* ((argv (and (hash-table-p params) (gethash "argv" params)))
         (cwd  (and (hash-table-p params) (gethash "cwd" params)))
         (env  (and (hash-table-p params) (gethash "env" params)))
         (stdin-b64 (and (hash-table-p params) (gethash "stdin" params)))
         (raw-argv (append argv nil)))
    (unless (and (vectorp argv) (> (length argv) 0)
                 (cl-every #'stringp raw-argv))
      (error "proc/exec: `argv' must be a non-empty vector of strings"))
    (let* ((session (angelia-server--make-session-id))
           (dir (if (stringp cwd) (file-name-as-directory cwd) default-directory))
           (mode (and (hash-table-p params) (gethash "project-env" params)))
           (result (make-hash-table :test #'equal))
           (late nil))
      (puthash "session" session result)
      (puthash "pid" :null result)
      (unless (angelia-server--with-env
               mode dir
               (lambda (project)
                 (if (not late)
                     (puthash "pid"
                              (angelia-server--exec-start
                               conn session raw-argv dir project env stdin-b64)
                              result)
                   (angelia-server--exec-start-late
                    conn session raw-argv dir project env stdin-b64))))
        (setq late t)
        (angelia-server--register-session session (list :kind 'proc-exec :waiting t))
        (angelia-server--send-env-event conn session "loading" dir))
      result)))

(defun angelia-server--exec-start-late (conn session argv dir project env stdin)
  "Do `angelia-server--exec-start' for SESSION, which the client already knows.
Then pass on the input that has arrived meanwhile."
  (when-let ((state (gethash session angelia-server--sessions)))
    (condition-case err
        (progn
          (angelia-server--exec-start conn session argv dir project env stdin)
          (dolist (params (reverse (plist-get state :input)))
            (angelia-server--proc-exec-stdin conn params)))
      (error
       ;; Too late for an error reply.  This is what a shell would do.
       (angelia-server--log-error err)
       (let ((p (make-hash-table :test #'equal)))
         (puthash "data" (base64-encode-string
                          (encode-coding-string
                           (concat (error-message-string err) "\n") 'utf-8 t)
                          t)
                  p)
         (angelia-server--send-session-event conn session "stderr" p))
       (let ((p (make-hash-table :test #'equal)))
         (puthash "code" 127 p)
         (puthash "signal" :null p)
         (puthash "event" "exited abnormally with code 127" p)
         (angelia-server--send-session-event conn session "exit" p))
       (angelia-server--end-session conn session)))))

(defun angelia-server--exec-start (conn session argv dir project env stdin-b64)
  "Start ARGV in DIR for `proc/exec' as SESSION of CONN; return its PID.
PROJECT is the project environment or nil, ENV a hash table of variables that are
set on top of it, and STDIN-B64 the input, if all of it is known."
  (angelia-server--send-env-error conn session project)
  (angelia-server--in-env project
    (let* ((process-environment
            (if (hash-table-p env)
                (let ((envs (copy-sequence process-environment)))
                  (maphash (lambda (k v)
                             (push (format "%s=%s" k v) envs))
                           env)
                  envs)
              process-environment))
           (default-directory dir)
           (stderr-pipe
            (make-pipe-process
             :name (format "angelia-exec-stderr-%s" session)
             :noquery t
             :coding 'binary
             :filter
             (lambda (_p bytes)
               (let ((p (make-hash-table :test #'equal)))
                 (puthash "data" (base64-encode-string bytes t) p)
                 (angelia-server--send-session-event
                  conn session "stderr" p)))))
           (proc
            (make-process
             :name (format "angelia-exec-%s" session)
             :command argv
             :coding 'binary
             :connection-type 'pipe
             :noquery t
             :stderr stderr-pipe
             :filter
             (lambda (_p bytes)
               (let ((p (make-hash-table :test #'equal)))
                 (puthash "data" (base64-encode-string bytes t) p)
                 (angelia-server--send-session-event
                  conn session "stdout" p)))
             :sentinel
             (lambda (p event)
               (let ((status (process-status p)))
                 (when (memq status '(exit signal failed closed))
                   ;; Drain pending stderr BEFORE reporting exit.  Emacs only
                   ;; guarantees pending-output-before-sentinel for the
                   ;; exiting process itself; the stderr sink is a separate
                   ;; pipe process, so without this drain `--end-session'
                   ;; would delete it with bytes still undelivered -- a
                   ;; fast-exiting command lost part or all of its stderr.
                   ;; JUST-THIS-ONE keeps the drain from re-entering the
                   ;; stdin dispatcher.
                   (when (process-live-p stderr-pipe)
                     (while (accept-process-output stderr-pipe 0 nil t)))
                   (let* ((exit-code (process-exit-status p))
                          (signal-name
                           (angelia-server--proc-extract-signal-name event))
                          (payload (make-hash-table :test #'equal)))
                     (puthash "code"
                              (if (eq status 'exit) exit-code :null)
                              payload)
                     (puthash "signal" (or signal-name :null) payload)
                     (puthash "event" (string-trim event) payload)
                     (angelia-server--send-session-event
                      conn session "exit" payload))
                   (angelia-server--end-session conn session)))))))
      (angelia-server--register-session
       session (list :kind 'proc-exec
                     :process proc
                     :stderr-pipe stderr-pipe))
      (when (stringp stdin-b64)
        (let ((bytes (base64-decode-string stdin-b64)))
          (when (> (length bytes) 0)
            (process-send-string proc bytes)))
        (process-send-eof proc))
      (process-id proc))))

(defun angelia-server--proc-exec-stdin (_conn params)
  "Write PARAMS->data (base64) to the stdin of PARAMS->session.
Optional PARAMS->eof, when non-nil and not :false, sends EOF after the bytes.
Returns `{accepted: N}'."
  (let* ((session (and (hash-table-p params) (gethash "session" params)))
         (state (and session (gethash session angelia-server--sessions)))
         (b64 (and (hash-table-p params) (gethash "data" params)))
         (eof (and (hash-table-p params) (gethash "eof" params))))
    (unless (and state (eq (plist-get state :kind) 'proc-exec))
      (error "proc/exec-stdin: unknown or wrong-kind session: %S" session))
    (let ((proc (plist-get state :process))
          (n 0))
      (if (plist-get state :waiting)
          ;; Not started yet; see `angelia-server--exec-start-late'.
          (puthash session (plist-put state :input (cons params (plist-get state :input)))
                   angelia-server--sessions)
        (when (stringp b64)
          (let ((bytes (base64-decode-string b64)))
            (when (> (length bytes) 0)
              (process-send-string proc bytes))
            (setq n (length bytes))))
        (when (and eof (not (eq eof :false)))
          (process-send-eof proc)))
      (let ((h (make-hash-table :test #'equal)))
        (puthash "accepted" n h)
        h))))

(angelia-server-register-method "proc/start"          #'angelia-server--proc-start)
(angelia-server-register-method "proc/exec"           #'angelia-server--proc-exec)
(angelia-server-register-method "proc/exec-stdin"     #'angelia-server--proc-exec-stdin)
(angelia-server-register-method "proc/input"          #'angelia-server--proc-input)
(angelia-server-register-method "proc/resize"         #'angelia-server--proc-resize)
(angelia-server-register-method "proc/signal"         #'angelia-server--proc-signal)
(angelia-server-register-method "proc/list-persisted" #'angelia-server--proc-list-persisted)
(angelia-server-register-method "proc/reattach"       #'angelia-server--proc-reattach)
(angelia-server-register-method "proc/detach"         #'angelia-server--proc-detach)
(angelia-server-register-method "proc/kill-persisted" #'angelia-server--proc-kill-persisted)

;; ---------------------------------------------------------------------------
;; Process persistence -- pluggable dtach / tmux / screen backends.

(cl-defstruct (angelia-server--proc-backend
               (:constructor angelia-server--proc-backend-create))
  "Pluggable interface for one persistence backend (dtach / tmux / screen).
Each backend supplies a small set of pure-functional callbacks; the
session-level code in `proc/start' calls `wrap-argv' to obtain the
process command line, while `proc/list-persisted' / `proc/reattach' /
`proc/kill-persisted' route through the other slots."
  name              ; "dtach" / "tmux" / "screen"
  binary            ; "dtach" / "tmux" / "screen"
  wrap-argv         ; (lambda (argv name) -> wrapped argv list)
  reattach          ; (lambda (name) -> argv list that re-enters)
  list-fn           ; (lambda () -> list of (name alive-bool))
  kill-fn)          ; (lambda (name) -> ignored)

(defconst angelia-server--dtach-sock-dir
  (expand-file-name "~/.cache/angelia/dtach")
  "Directory holding the per-session dtach socket files.")

(defun angelia-server--dtach-sock (name)
  "Return the dtach socket path for persisted session NAME."
  (expand-file-name (concat name ".sock") angelia-server--dtach-sock-dir))

(defun angelia-server--dtach-socket-alive-p (sock)
  "Return non-nil when a dtach master is actually listening on SOCK.
A socket file can outlive its daemon (crash, host reboot), so listing by
file existence alone reports stale sessions as alive.  Probe with a real
local-domain connect: refused/failed means stale.  The dtach master treats
a client that connects and immediately disconnects as a no-op, so the
probe is side-effect-free."
  (when (file-exists-p sock)
    (let ((probe nil))
      (unwind-protect
          (condition-case nil
              (progn
                (setq probe (make-network-process
                             :name "angelia-dtach-probe"
                             :family 'local
                             :service sock
                             :noquery t))
                t)
            (error nil))
        (when (and probe (process-live-p probe))
          (delete-process probe))))))

(defun angelia-server--ere-quote (s)
  "Quote S for use as a literal inside a POSIX extended regexp.
`regexp-quote' escapes for EMACS regexp syntax, which differs from the ERE
that pkill/pgrep consume (e.g. Emacs leaves `+', `?', `{', `(' bare because
they are literals unless backslashed -- in ERE they are operators)."
  (replace-regexp-in-string "[][.^$*+?(){}|\\]" "\\\\\\&" s))

(defun angelia-server--make-backend-dtach ()
  "Return the dtach backend struct."
  (angelia-server--proc-backend-create
   :name "dtach"
   :binary "dtach"
   :wrap-argv
   (lambda (argv name)
     (make-directory angelia-server--dtach-sock-dir t)
     (append (list "dtach" "-A" (angelia-server--dtach-sock name)
                   "-z" "-E" "-r" "winch")
             argv))
   :reattach
   (lambda (name)
     (list "dtach" "-a" (angelia-server--dtach-sock name) "-r" "winch"))
   :list-fn
   (lambda ()
     (when (file-directory-p angelia-server--dtach-sock-dir)
       (let (result)
         (dolist (f (directory-files angelia-server--dtach-sock-dir
                                     nil "\\.sock\\'"))
           (push (list (file-name-sans-extension f)
                       (and (angelia-server--dtach-socket-alive-p
                             (expand-file-name
                              f angelia-server--dtach-sock-dir))
                            t))
                 result))
         result)))
   :kill-fn
   (lambda (name)
     (let ((sock (angelia-server--dtach-sock name)))
       ;; dtach has no built-in "kill session"; find the daemon that owns
       ;; the socket by matching the command line, SIGTERM it, then remove
       ;; the socket file.  pkill is on every POSIX-ish system we care
       ;; about; if it isn't, the caller sees a non-zero exit and can
       ;; clean up manually.
       (when (file-exists-p sock)
         (call-process "pkill" nil nil nil "-f"
                       (angelia-server--ere-quote sock))
         (ignore-errors (delete-file sock)))
       t))))

(defconst angelia-server--usable-term
  "case \"$TERM\" in \"\"|dumb) TERM=xterm-256color;; esac; export TERM; "
  "Shell snippet that replaces a missing or `dumb' TERM.")

(defun angelia-server--tmux-session-name (name)
  "Return the tmux session name reserved for persisted NAME."
  (concat "angelia-" name))

(defun angelia-server--make-backend-tmux ()
  "Return the tmux backend struct.
The wrapper forces `TERM' to a known-good value: Emacs gives its child processes
TERM=dumb, and tmux refuses to attach to a terminal it cannot clear."
  (angelia-server--proc-backend-create
   :name "tmux"
   :binary "tmux"
   :wrap-argv
   (lambda (argv name)
     (let ((sess (angelia-server--tmux-session-name name))
           (cmd-str (mapconcat #'shell-quote-argument argv " ")))
       (list "sh" "-c"
             (format
              (concat angelia-server--usable-term "tmux has-session -t %s 2>/dev/null || tmux new-session -d -s %s %s; exec tmux attach -t %s")
              (shell-quote-argument sess)
              (shell-quote-argument sess)
              cmd-str
              (shell-quote-argument sess)))))
   :reattach
   (lambda (name)
     (list "sh" "-c"
           (format (concat angelia-server--usable-term "exec tmux attach -t %s")
                   (shell-quote-argument
                    (angelia-server--tmux-session-name name)))))
   :list-fn
   (lambda ()
     (let (result)
       (with-temp-buffer
         (when (zerop (call-process
                       "tmux" nil t nil
                       ;; One name per line.  tmux prints control characters
                       ;; such as TAB as `_' unless the locale is UTF-8.
                       "list-sessions" "-F" "#{session_name}"))
           (goto-char (point-min))
           (while (re-search-forward "^angelia-\\(.+\\)$" nil t)
             (push (list (match-string 1) t) result))))
       result))
   :kill-fn
   (lambda (name)
     (call-process "tmux" nil nil nil "kill-session" "-t"
                   (angelia-server--tmux-session-name name)))))

(defun angelia-server--screen-session-name (name)
  "Return the screen session base name reserved for persisted NAME."
  (concat "angelia-" name))

(defun angelia-server--make-backend-screen ()
  "Return the GNU screen backend struct.
The wrapper forces `TERM' to a known-good value: Emacs gives its child
processes TERM=dumb, which screen cannot drive."
  (angelia-server--proc-backend-create
   :name "screen"
   :binary "screen"
   :wrap-argv
   (lambda (argv name)
     (let ((sess (angelia-server--screen-session-name name))
           (cmd-str (mapconcat #'shell-quote-argument argv " ")))
       (list "sh" "-c"
             (format
              (concat angelia-server--usable-term "screen -ls %s >/dev/null 2>&1 || screen -dmS %s %s; exec screen -x %s")
              (shell-quote-argument sess)
              (shell-quote-argument sess)
              cmd-str
              (shell-quote-argument sess)))))
   :reattach
   (lambda (name)
     (list "sh" "-c"
           (format (concat angelia-server--usable-term "exec screen -x %s")
                   (shell-quote-argument
                    (angelia-server--screen-session-name name)))))
   :list-fn
   (lambda ()
     (let (result)
       (with-temp-buffer
         (call-process "screen" nil t nil "-ls")
         (goto-char (point-min))
         (while (re-search-forward
                 "^[\t ]*\\(?:[0-9]+\\.\\)?angelia-\\([^[:space:]]+\\)"
                 nil t)
           (push (list (match-string 1) t) result)))
       result))
   :kill-fn
   (lambda (name)
     (call-process "screen" nil nil nil
                   "-S" (angelia-server--screen-session-name name)
                   "-X" "quit"))))

(defun angelia-server--init-proc-backends ()
  "Probe for dtach / tmux / screen and populate `angelia-server--proc-backends'.
Idempotent; safe to call repeatedly."
  (unless angelia-server--proc-backends
    (dolist (mk (list (cons "dtach"  #'angelia-server--make-backend-dtach)
                      (cons "tmux"   #'angelia-server--make-backend-tmux)
                      (cons "screen" #'angelia-server--make-backend-screen)))
      (let* ((name (car mk))
             (b (funcall (cdr mk))))
        (when (executable-find (angelia-server--proc-backend-binary b))
          (push (cons name b) angelia-server--proc-backends))))
    (setq angelia-server--proc-backends
          (nreverse angelia-server--proc-backends))))

(defun angelia-server--backend-by-name (name)
  "Return the backend struct registered under NAME (a string), or nil."
  (angelia-server--init-proc-backends)
  (cdr (assoc name angelia-server--proc-backends)))

(defun angelia-server--default-backend-name ()
  "Return the name of the first available backend, dtach > tmux > screen."
  (angelia-server--init-proc-backends)
  (cl-some (lambda (n)
             (and (assoc n angelia-server--proc-backends) n))
           '("dtach" "tmux" "screen")))

;; ---------------------------------------------------------------------------
;; Entry point.

(defun angelia-server--stdin-path ()
  "Return a path that `cat' can open to read this server process's stdin.
Checks ANGELIA_STDIN_FIFO first (set by the client's shell wrapper for macOS
and other non-Linux hosts), then falls back to /proc/PID/fd/0 on Linux."
  (or (getenv "ANGELIA_STDIN_FIFO")
      (format "/proc/%d/fd/0" (emacs-pid))))

(defun angelia-server--streaming-p ()
  "Return non-nil while a file is being streamed to the client.
Every chunk re-arms a timer, and a timer does not end the wait of the main loop:
at its normal interval, a large read would stall 0.1 s between chunks."
  (and
   (not (angelia-server--held-back-p))
   (cl-loop for state being the hash-values of angelia-server--sessions
            thereis (eq (plist-get state :kind) 'file-read))))

(defun angelia-server--read-notifications ()
  "Deliver pending file-notify events to their callbacks.
They sit in the input queue, which `accept-process-output' never reads.  Without
D-Bus support `read-event' would read stdin in batch mode instead of that queue,
so such builds poll; see `angelia-server--file-watch'."
  (when (and angelia-server--native-watch
             (cl-loop for state being the hash-values of angelia-server--sessions
                      thereis (plist-get state :descriptor)))
    (while (read-event nil nil 0.001))))

(defun angelia-server--init ()
  "Set up what every kind of server needs."
  (setq create-lockfiles nil            ; lock files of our own uploads are noise
        read-process-output-max (* 1024 1024) ; the default is 4 KB per read
        ;; Or Emacs waits 10 ms and more after every read that is not full, which
        ;; with this size and a terminal (4 KB at a time) is every read.
        process-adaptive-read-buffering nil
        angelia-server--start-time (current-time)
        angelia-server--inbuf (unibyte-string)
        angelia-server--quit-flag nil
        tempus-debug (and (getenv "ANGELIA_DEBUG") t)
        tempus-log-function #'angelia-server--log
        angelia-server--response-delay-ms
        (angelia-server--parse-delay-ms (getenv "ANGELIA_DELAY_MS")))
  (angelia-server--log "startup: pid=%d sha1=%s emacs=%s host=%s debug=%s delay=%dms"
                       (emacs-pid)
                       (or angelia-server--source-sha1 "<unknown>")
                       emacs-version
                       (or (system-name) "?")
                       tempus-debug
                       angelia-server--response-delay-ms))

(defun angelia-server-main ()
  "Entry point invoked from `emacs --batch -l server.el -f angelia-server-main'.
Spawns a `cat' subprocess reading our stdin (via ANGELIA_STDIN_FIFO on macOS,
/proc/PID/fd/0 on Linux) so we can drive an async event loop with
`accept-process-output'.  Returns when stdin closes or `angelia-server--quit-flag'
is set."
  (angelia-server--init)
  (let* ((conn (angelia-server--conn-create))
         (proc (make-process
                :name "angelia-stdin"
                :command (list "cat" (angelia-server--stdin-path))
                :coding 'binary
                :connection-type 'pipe
                :noquery t
                :filter (angelia-server--make-filter conn)
                :sentinel (angelia-server--make-sentinel))))
    (setf (angelia-server--conn-proc conn) proc)
    (unwind-protect
        (while (and (not angelia-server--quit-flag)
                    (process-live-p proc))
          (accept-process-output proc (if (angelia-server--streaming-p) 0.001 0.1))
          (angelia-server--read-notifications))
      (when (process-live-p proc)
        (delete-process proc))
      (angelia-server--log "shutdown"))))

;; ---------------------------------------------------------------------------
;; Detached server: processes.
;;
;; ssh starts `angelia-server-relay-main', which copies bytes between ssh and
;; the socket of the server named by ANGELIA_SERVER_ID.  It starts that server if
;; the client is new, and exits with status 98 if a returning client's server is
;; gone (ANGELIA_REJOIN).  The server ends on `server/shutdown', or when no
;; client has been there for ANGELIA_IDLE_SECONDS.

(defun angelia-server--socket-dir ()
  "Return the directory for sockets and logs, private to this user.
Not in the home directory: the path of a socket is limited to about 100 bytes,
and a home on a network file system may not support sockets."
  (let ((dir (format "/tmp/angelia-%d" (user-uid))))
    (unless (file-directory-p dir)
      (ignore-errors (with-file-modes #o700 (make-directory dir))))
    ;; Anybody can create it first; what counts is whose it is now.
    (let ((attrs (file-attributes dir)))
      (unless (and attrs
                   (eq t (file-attribute-type attrs))
                   (eql (user-uid) (file-attribute-user-id attrs))
                   (string-suffix-p "------" (file-attribute-modes attrs)))
        (error "%s is not a private directory of this user" dir)))
    dir))

(defun angelia-server--socket-file ()
  "Return the socket of the server named by ANGELIA_SERVER_ID."
  (let ((id (or (getenv "ANGELIA_SERVER_ID") "")))
    (unless (string-match-p "\\`[0-9a-f]+\\'" id)
      (error "Bad ANGELIA_SERVER_ID: %S" id))
    (expand-file-name id (angelia-server--socket-dir))))

(defun angelia-server--spawn-detached (socket)
  "Start the server for SOCKET so that it outlives this process and ssh.
Emacs in batch mode would die of SIGPIPE when it writes to a client that has just
left.  Emacs restores the default for the programs it starts itself."
  (let ((default-directory "~/"))
    (call-process "sh" nil 0 nil "-c"
                  (format "trap '' PIPE; exec %s -Q --batch -l %s -f angelia-server-detached-main </dev/null >/dev/null 2>>%s"
                          (shell-quote-argument
                           (expand-file-name invocation-name invocation-directory))
                          (shell-quote-argument angelia-server--source-file)
                          (shell-quote-argument (concat socket ".log"))))))

(defun angelia-server--connect-socket (socket)
  "Connect to the server listening on SOCKET, or return nil."
  (condition-case nil
      (make-network-process :name "angelia-relay" :family 'local :service socket
                            :coding 'binary :noquery t
                            :filter (lambda (_p bytes) (send-string-to-terminal bytes)))
    (file-error nil)))

(defun angelia-server-relay-main ()
  "Connect ssh with the detached server that ANGELIA_SERVER_ID names."
  (setq read-process-output-max (* 1024 1024))
  (let* ((socket (angelia-server--socket-file))
         (deadline (+ (float-time) 10))
         (server (angelia-server--connect-socket socket))
         input)
    (unless server
      (when (getenv "ANGELIA_REJOIN")
        (angelia-server--log "relay: no server at %s" socket)
        (kill-emacs 98))
      (angelia-server--spawn-detached socket)
      (while (not (or (setq server (angelia-server--connect-socket socket))
                      (> (float-time) deadline)))
        (sleep-for 0.02)))
    (unless server
      (angelia-server--log "relay: the detached server did not start:\n%s"
                           (with-temp-buffer
                             (ignore-errors
                               (insert-file-contents (concat socket ".log")))
                             (buffer-string)))
      (kill-emacs 1))
    (angelia-server--log "relay: pid=%d; the server's log is %s.log on this host"
                         (emacs-pid) socket)
    (setq input (make-process
                 :name "angelia-stdin"
                 :command (list "cat" (angelia-server--stdin-path))
                 :coding 'binary
                 :connection-type 'pipe
                 :noquery t
                 :sentinel #'ignore
                 :filter (lambda (_p bytes)
                           (ignore-errors (process-send-string server bytes)))))
    (while (and (process-live-p input) (process-live-p server))
      (accept-process-output nil 1))
    (angelia-server--log "relay: end")))

(defun angelia-server--attach (client)
  "Make CLIENT, a new connection to our socket, the one we serve."
  (let ((old angelia-server--client))
    (setq angelia-server--client-active (null angelia-server--last-input)
          angelia-server--client client
          angelia-server--last-input (float-time)
          angelia-server--inbuf (unibyte-string))
    (angelia-server--log "attached%s" (if old "; replaces the previous client" ""))
    (when (and old (process-live-p old)) (delete-process old))))

(defun angelia-server--client-sentinel (proc event)
  "Note that PROC, a client, has left, as EVENT says."
  (when (and (eq proc angelia-server--client) (not (process-live-p proc)))
    (angelia-server--log "detached: %s" (string-trim event))
    (setq angelia-server--client nil
          angelia-server--client-active nil
          angelia-server--last-input (float-time))))

(defun angelia-server--builtin-session-ack (_conn params)
  "Forget the events up to PARAMS->seq, which have arrived."
  (angelia-server--confirm-events (gethash "seq" params))
  (angelia-server--pump-events)
  t)

(defun angelia-server--builtin-rejoin (_conn params)
  "Continue with a client that has come back.
PARAMS->seq is the last event it has, and PARAMS->sessions are the sessions it
knows; others were opened by requests whose answer it never got."
  (let ((known (append (gethash "sessions" params) nil)))
    (dolist (session (hash-table-keys angelia-server--sessions))
      (unless (member session known)
        (angelia-server--log "rejoin: ending unknown session %s" session)
        (let ((state (gethash session angelia-server--sessions)))
          ;; First, so that the sentinels of its processes have nothing to end.
          (remhash session angelia-server--sessions)
          (angelia-server--cleanup-session state)))))
  (setq angelia-server--events-unsent angelia-server--events
        angelia-server--event-unsent-bytes angelia-server--event-bytes)
  (angelia-server--confirm-events (gethash "seq" params))
  (let ((client angelia-server--reply-to))
    (run-at-time 0 nil (lambda ()       ; after the reply
                         (when (eq client angelia-server--client)
                           (setq angelia-server--client-active t)
                           (angelia-server--pump-events)))))
  t)

(defun angelia-server--builtin-shutdown (_conn _params)
  "End this server once the reply is out."
  (setq angelia-server--quit-flag t))

(defun angelia-server--trim-logs (log)
  "Keep LOG small and remove what servers that crashed left behind."
  (when (> (or (file-attribute-size (file-attributes log)) 0) (* 5 1024 1024))
    (write-region "" nil log nil 'silent)) ; we append, so this is safe
  (dolist (file (ignore-errors
                  (directory-files (file-name-directory log) t "\\`[0-9a-f]+\\.log\\'")))
    (when (time-less-p (* 7 24 3600)
                       (time-since (file-attribute-modification-time
                                    (file-attributes file))))
      (ignore-errors (delete-file file))
      (ignore-errors (delete-file (file-name-sans-extension file))))))

(defun angelia-server-detached-main ()
  "Serve one client after the other on the socket named by ANGELIA_SERVER_ID."
  (angelia-server--init)
  (setq angelia-server--detached t
        angelia-server--last-input nil)
  (angelia-server-register-method "session/ack" #'angelia-server--builtin-session-ack)
  (angelia-server-register-method "server/rejoin" #'angelia-server--builtin-rejoin)
  (angelia-server-register-method "server/shutdown" #'angelia-server--builtin-shutdown)
  (let* ((socket (angelia-server--socket-file))
         (log (concat socket ".log"))
         (idle (max 1 (string-to-number (or (getenv "ANGELIA_IDLE_SECONDS") "600"))))
         (started (float-time))
         (next-trim 0)
         (dispatch (angelia-server--make-filter (angelia-server--conn-create)))
         (listener (make-network-process
                    :name "angelia-listener" :server t :family 'local
                    :service socket :coding 'binary :noquery t
                    :log (lambda (_server client _msg) (angelia-server--attach client))
                    :sentinel #'angelia-server--client-sentinel
                    :filter (lambda (proc bytes)
                              (when (eq proc angelia-server--client)
                                (setq angelia-server--last-input (float-time))
                                (let ((angelia-server--reply-to proc))
                                  (funcall dispatch proc bytes)))))))
    ;; Programs started from here must not think that they are the server.
    (dolist (v '("ANGELIA_SERVER_ID" "ANGELIA_REJOIN" "ANGELIA_STDIN_FIFO"
                 "ANGELIA_IDLE_SECONDS"))
      (setenv v nil))
    (unwind-protect
        (while (not (or angelia-server--quit-flag
                        ;; A dead link can look alive from here.  A client that
                        ;; is there says something every minute.
                        (and (> (- (float-time) (or angelia-server--last-input started))
                                (if angelia-server--client (max 300 (* 6 idle)) idle))
                             (progn (angelia-server--log "idle for too long") t))))
          (accept-process-output nil (if (angelia-server--streaming-p) 0.001 0.1))
          (angelia-server--read-notifications)
          (when (> (float-time) next-trim)
            (setq next-trim (+ (float-time) 60))
            (angelia-server--trim-logs log)))
      (angelia-server--log "shutdown")
      (setq angelia-server--client-active nil)
      (maphash (lambda (_id state) (angelia-server--cleanup-session state))
               (copy-hash-table angelia-server--sessions))
      (when (process-live-p listener) (delete-process listener))
      (when (and angelia-server--client (process-live-p angelia-server--client))
        (delete-process angelia-server--client))
      (ignore-errors (delete-file socket))
      (ignore-errors (delete-file log)))))

(provide 'angelia-server)
;;; angelia-server.el ends here
