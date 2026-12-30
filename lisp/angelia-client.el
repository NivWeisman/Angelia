;;; -*- lexical-binding: t; -*-
;;; angelia-client.el --- Local client lifecycle for Angelia

;; The local entry point: spawn ssh, wrap its pipes with
;; `jsonrpc-process-connection', handshake against the deployed remote server,
;; and expose a tiny sync/async RPC surface plus the interactive commands
;; (`angelia-client-send-ping' etc.).  File operations live in
;; `angelia-client-files.el' (Step 7).
;;
;; Connections are keyed by HOST string and stored in
;; `angelia-client--connections'.  HOST is whatever you'd pass to `ssh' on the
;; command line -- jump hosts, port specs, `~/.ssh/config' aliases all work
;; transparently because we never parse the string locally.

(require 'cl-lib)
(require 'subr-x)
(require 'jsonrpc)
(require 'angelia-client-deploy)

;; ---------------------------------------------------------------------------
;; Errors + connection record.

(define-error 'angelia-client-version-mismatch
  "Angelia server SHA1 does not match the bundled client copy")

(define-error 'angelia-client-not-connected
  "No active Angelia connection for the requested host")

(define-error 'angelia-client-session-error
  "Angelia session error (missing id or unknown session)")

;; Both are `jsonrpc-error's, so callers that only care that a request failed can
;; keep catching that.  Callers that must not mistake a dead link for an answer
;; -- "does this file exist?" -- catch these first.
(define-error 'angelia-client-connection-lost
  "Angelia connection lost" 'jsonrpc-error)

(define-error 'angelia-client-timeout
  "Angelia request timed out" 'jsonrpc-error)

(cl-defstruct (angelia-client--conn
               (:constructor angelia-client--conn-create))
  "Bookkeeping for one live host connection.
The `sessions' slot is a hash from server-issued session id (string) to a
plist `(:on-event FN :on-end FN)' registered by `angelia-client-open-session'.
The notification dispatcher in `angelia-client-connect' uses it to route
`session/event' notifications back to the caller that opened them.

`pending-events' buffers events that arrive for a session BEFORE its
callbacks are registered: jsonrpc.el's process filter dispatches every
complete message in one pass, so a response and its first notifications can
both be processed before the synchronous requester regains control to
register.  `angelia-client-register-session' replays the queue.

`busy-sessions' maps a session whose callback is running to the events that
arrived meanwhile, newest first: a callback may wait for another request, and
its session's later events must not overtake it.

`closed-sessions' holds tombstones (session id -> close time) for sessions
this side closed on purpose, so their late events are dropped instead of
queued."
  host process jsonrpc stderr-buffer
  (sessions (make-hash-table :test #'equal))
  (pending-events (make-hash-table :test #'equal))
  (busy-sessions (make-hash-table :test #'equal))
  (closed-sessions (make-hash-table :test #'equal)))

(defvar angelia-client--connections (make-hash-table :test #'equal)
  "Map HOST (string) -> live `angelia-client--conn'.")

(defcustom angelia-client-auto-reconnect t
  "When non-nil, transparently re-establish a connection that dropped unexpectedly.
An explicit `angelia-client-disconnect' is never auto-reconnected.  Two paths use
this: the next `angelia-client-call' reconnects on demand, and the shutdown
sentinel schedules a background reconnect with backoff."
  :type 'boolean
  :group 'angelia)

(defcustom angelia-client-reconnect-max-attempts 5
  "Maximum background reconnect attempts after an unexpected drop (0 disables).
Each attempt waits `angelia-client-reconnect-base-delay' doubled per try."
  :type 'integer
  :group 'angelia)

(defcustom angelia-client-reconnect-base-delay 1.0
  "Seconds before the first background reconnect attempt; doubles each retry."
  :type 'number
  :group 'angelia)

(defvar angelia-client-after-connect-functions nil
  "Abnormal hook run with one argument HOST after a successful (re)connect.
`angelia-client-files' uses it to re-register live file-notify watches once a
dropped connection comes back.  Runs on the initial connect too (a no-op when
the host has no prior state).")

(defvar angelia-client--disconnecting (make-hash-table :test #'equal)
  "Set of hosts (string -> t) currently being torn down on purpose.
The shutdown sentinel consults it so an explicit `angelia-client-disconnect'
is not mistaken for an unexpected drop and auto-reconnected.")

(defvar angelia-client--reconnecting (make-hash-table :test #'equal)
  "Set of hosts (string -> t) with a background reconnect already in flight,
so overlapping shutdown events don't stack multiple reconnect loops.")

(defvar angelia-client--connecting (make-hash-table :test #'equal)
  "Set of hosts (string -> t) whose connect is in progress.
A file operation that arrives meanwhile fails instead of connecting again.")

(defvar angelia-client--host-info (make-hash-table :test #'equal)
  "Map HOST to the plist its server returned from `server/version'.")

(defvar angelia-client--exiting nil
  "Non-nil once Emacs is exiting: nothing may connect or wait any more.")

(defvar angelia-client-before-exit-functions nil
  "Functions of no arguments run on exit while connections still work.")

(defun angelia-client--on-kill-emacs ()
  "Release remote state, then forbid any further remote request.
Emacs kills ssh before it unlocks modified buffers, so an unlock request made
from there would wait for a reply that cannot come."
  (unless angelia-client--exiting
    (run-hook-wrapped 'angelia-client-before-exit-functions
                      (lambda (fn) (ignore-errors (funcall fn)) nil))
    (setq angelia-client--exiting t)))

;; Last on the hook, so other exit functions can still save remote files.
(add-hook 'kill-emacs-hook #'angelia-client--on-kill-emacs 100)

;; ---------------------------------------------------------------------------
;; Deferred callbacks.
;;
;; User callbacks never run inside jsonrpc's process filter.  A callback that
;; makes a request of its own would wait there for a reply which that same,
;; still-running filter has to parse.  Callbacks are queued instead, and run
;; from a timer or from whichever Angelia wait loop comes first.

(defvar angelia-client--deferred nil "Queued callbacks, oldest first.")
(defvar angelia-client--deferred-tail nil "Last cons of `angelia-client--deferred'.")
(defvar angelia-client--deferred-timer nil "Non-nil while a drain is scheduled.")

(defun angelia-client--schedule-drain ()
  "Make sure a timer will drain the deferred callbacks."
  (unless angelia-client--deferred-timer
    (setq angelia-client--deferred-timer
          (run-at-time 0 nil (lambda ()
                               (setq angelia-client--deferred-timer nil)
                               (angelia-client--drain))))))

(defun angelia-client--defer (fn &rest args)
  "Queue a call of FN with ARGS, to run in order outside the process filter."
  (let ((cell (list (cons fn args))))
    (if angelia-client--deferred
        (setcdr angelia-client--deferred-tail cell)
      (setq angelia-client--deferred cell))
    (setq angelia-client--deferred-tail cell))
  (angelia-client--schedule-drain))

(defun angelia-client--drain ()
  "Run the queued callbacks in order.
A callback may wait for a later one, so while one runs the rest stay reachable
through the timer and through nested wait loops."
  (while angelia-client--deferred
    (let ((call (pop angelia-client--deferred)))
      (when angelia-client--deferred (angelia-client--schedule-drain))
      (condition-case err
          (apply (car call) (cdr call))
        (error (angelia-client--log-error "deferred callback" err))))))

(defconst angelia-client--read-size (* 1024 1024)
  "`read-process-output-max' for Angelia connections.
Emacs's default of 4 KB hands a 64 KB file chunk over in over twenty pieces.")

(defun angelia-client--wait-until (pred timeout proc)
  "Process input until PRED returns non-nil or TIMEOUT seconds pass.
PROC is the connection process the answer comes from; naming it makes Emacs
return as soon as it has read something, instead of when the interval is over.
Returns PRED's last value.  Safe to nest: an outer wait picks up its own answer
after the inner one returns, whichever arrived first."
  (let ((deadline (+ (float-time) timeout))
        (read-process-output-max angelia-client--read-size)
        value)
    ;; PRED goes first: events that came with an answer must stay queued until
    ;; the caller has seen that answer and registered for them.
    (while (not (or (setq value (funcall pred))
                    (progn (angelia-client--drain)
                           (setq value (funcall pred)))
                    (> (float-time) deadline)))
      ;; Emacs 30's jsonrpc hands messages over from timers; the second call
      ;; runs those right after input arrived rather than one interval later.
      (when (accept-process-output proc 0.05)
        (accept-process-output nil 0)))
    value))

;; ---------------------------------------------------------------------------
;; Helpers.

(defun angelia-client--ssh-args (host remote-path)
  "Build the argv list that launches the remote server on HOST.
Exits with 96 when HOST has no Emacs, and with 97 when REMOTE-PATH is missing
or is not the server this client embeds; see `angelia-client--launch'.

Creates a named FIFO on the remote, copies SSH stdin into it via a
background `cat', then starts emacs reading from the FIFO via
ANGELIA_STDIN_FIFO.  This avoids the Linux-only /proc/PID/fd/0 trick
and works on macOS (and any POSIX host with mktemp + mkfifo).
The whole script runs under the remote login environment regardless of the
default login shell (csh/tcsh included); see `angelia-client--login-wrap'."
  (let* ((emacs-cmd (concat (if angelia-client-debug "ANGELIA_DEBUG=1 " "")
                            (if (> angelia-client-simulated-delay-ms 0)
                                (format "ANGELIA_DELAY_MS=%d "
                                        angelia-client-simulated-delay-ms)
                              "")
                            "ANGELIA_STDIN_FIFO=\"$f\" "
                            "emacs -Q --batch -l "
                            remote-path   ; tilde path: must remain unquoted for bash expansion
                            ;; The server reads the FIFO.  Its own stdin must
                            ;; not compete for the bytes `cat' is copying.
                            " -f angelia-server-main </dev/null"))
         ;; exec 3<&0 saves SSH stdin before bash nullifies it for background jobs.
         ;; <&3 in the cat invocation is an explicit redirect that overrides the
         ;; implicit /dev/null redirection bash applies to async commands.
         (check     (format (concat "command -v emacs >/dev/null 2>&1 || exit 96; "
                                    "case \"$(cat %s 2>/dev/null | %s)\" in "
                                    "%s*) ;; *) exit 97;; esac; ")
                            remote-path angelia-client--sha1-of-stdin
                            angelia-client--server-sha1))
         (script    (concat check "exec 3<&0; f=$(mktemp -u) && mkfifo -m 0600 \"$f\" && "
                            "{ cat <&3 > \"$f\" 3<&- & } && exec 3<&- && "
                            emacs-cmd "; rm -f \"$f\"")))
    (append
     (list angelia-client-ssh-program)
     ;; Keepalive so a dropped link is detected promptly instead of hanging on
     ;; a half-open socket; this is what lets auto-reconnect kick in.
     (when (> angelia-client-keepalive-interval 0)
       (list "-o" (format "ServerAliveInterval=%d" angelia-client-keepalive-interval)
             "-o" (format "ServerAliveCountMax=%d" angelia-client-keepalive-count)))
     (list host (angelia-client--login-wrap-any host script)))))

(defun angelia-client--stderr-buffer-name (host)
  "Return the buffer name that captures the remote process's stderr for HOST."
  (format "*angelia-stderr<%s>*" host))

(defun angelia-client--make-stderr-buffer (host)
  "Return (creating as needed) the stderr capture buffer for HOST."
  (let ((buf (get-buffer-create (angelia-client--stderr-buffer-name host))))
    (with-current-buffer buf
      (unless (eq major-mode 'fundamental-mode) (fundamental-mode))
      (setq buffer-read-only nil
            truncate-lines t))
    buf))

(defun angelia-client--existing-live-connection (host)
  "Return the connection registered for HOST iff its process is still alive."
  (when-let ((conn (gethash host angelia-client--connections)))
    (let ((proc (angelia-client--conn-process conn)))
      (when (and proc (process-live-p proc))
        conn))))

(defun angelia-client--read-host (&optional prompt)
  "Read a host string from the minibuffer, completing against active hosts."
  (let ((hosts (hash-table-keys angelia-client--connections)))
    (if hosts
        (completing-read (or prompt "Host: ") hosts nil nil nil nil (car hosts))
      (read-string (or prompt "Host: ")))))

(defun angelia-client--on-shutdown (host &optional proc)
  "Run when the jsonrpc connection for HOST shuts down.  Drops it from the map.
PROC, when given, is the process this shutdown belongs to; if the host is now
registered under a DIFFERENT process (a newer connection already took its
place), this is a stale shutdown and we do nothing -- otherwise it would tear
down the live replacement.  If the drop was unexpected (not an explicit
`angelia-client-disconnect') and `angelia-client-auto-reconnect' is on, schedule
a background reconnect."
  (let ((conn (gethash host angelia-client--connections)))
    (if (and proc (or (null conn)
                      (not (eq (angelia-client--conn-process conn) proc))))
        ;; Superseded, or it never finished connecting (connect reports that).
        (angelia-client--log "stale shutdown for host=%s; ignoring" host)
      (angelia-client--log "shutdown callback fired for host=%s" host)
      (when (fboundp 'angelia-client-lsp--cleanup-host)
        (angelia-client-lsp--cleanup-host host))
      (when (and conn (process-live-p (angelia-client--conn-process conn)))
        (delete-process (angelia-client--conn-process conn)))
      (remhash host angelia-client--connections)
      (when (and angelia-client-auto-reconnect
                 (not angelia-client--exiting)
                 (> angelia-client-reconnect-max-attempts 0)
                 (not (gethash host angelia-client--disconnecting))
                 (not (gethash host angelia-client--reconnecting)))
        (puthash host t angelia-client--reconnecting)
        (angelia-client--log "scheduling auto-reconnect for host=%s" host)
        (run-at-time angelia-client-reconnect-base-delay nil
                     #'angelia-client--attempt-reconnect host 1)))))

(defun angelia-client--attempt-reconnect (host attempt)
  "Try to reconnect to HOST (ATTEMPT-th try); retry with backoff or give up.
On success runs `angelia-client-after-connect-functions' (already triggered by
`angelia-client-connect') and clears the in-flight flag."
  ;; A live connection may have been re-established meanwhile (e.g. a call-time
  ;; reconnect); if so we are done.
  (if (angelia-client--existing-live-connection host)
      (remhash host angelia-client--reconnecting)
    (condition-case err
        (progn
          (angelia-client--log "auto-reconnect attempt %d for host=%s" attempt host)
          (angelia-client-connect host)
          (remhash host angelia-client--reconnecting)
          (angelia-client--log "auto-reconnect ok for host=%s" host))
      (error
       (angelia-client--log-error
        (format "auto-reconnect attempt %d host=%s" attempt host) err)
       (if (< attempt angelia-client-reconnect-max-attempts)
           (run-at-time (* angelia-client-reconnect-base-delay (expt 2 attempt)) nil
                        #'angelia-client--attempt-reconnect host (1+ attempt))
         (remhash host angelia-client--reconnecting)
         (angelia-client--log "auto-reconnect gave up for host=%s" host))))))

;; ---------------------------------------------------------------------------
;; Connect / disconnect.

(define-error 'angelia-client--needs-deploy "Remote server file is missing or stale")

(defun angelia-client--no-events-args ()
  "Return the initargs that turn off jsonrpc's events buffer in this Emacs."
  (if (boundp 'jsonrpc-event-hook)      ; new in the jsonrpc of Emacs 30
      '(:events-buffer-config (:size 0))
    '(:events-buffer-scrollback-size 0)))

(defun angelia-client--launch (host)
  "Start the server on HOST over one ssh login and return the connection.
Signals `angelia-client--needs-deploy' when the file on HOST is not the server
this client embeds, `angelia-client-version-mismatch' when the server that came
up reports another SHA1, and `angelia-client-deploy-error' when none came up."
  (let* ((read-process-output-max angelia-client--read-size)
         (stderr-buf (angelia-client--make-stderr-buffer host))
         (cmd (angelia-client--ssh-args host angelia-client--remote-server-path))
         proc conn ok)
    (angelia-client--log "connect: ssh cmd=%S" cmd)
    (unwind-protect
        (progn
          (setq proc (make-process
                      :name (format "angelia-ssh<%s>" host)
                      :command cmd
                      ;; jsonrpc counts bytes in a multibyte buffer, so the pipe
                      ;; has to decode; `binary' miscounts non-ASCII replies.
                      :coding 'utf-8-emacs-unix
                      :connection-type 'pipe
                      :noquery t
                      :stderr stderr-buf))
          (angelia-client--log "connect: pid=%s" (process-id proc))
          (setq conn
                (angelia-client--conn-create
                 :host host
                 :process proc
                 :stderr-buffer stderr-buf
                 :jsonrpc
                 (apply
                  #'make-instance
                  'jsonrpc-process-connection
                  :name (format "angelia<%s>" host)
                  :process proc
                  :notification-dispatcher
                  (lambda (_c method params)
                    (angelia-client--defer
                     #'angelia-client--dispatch-notification
                     host method params))
                  :request-dispatcher
                  (lambda (_c method _params)
                    (angelia-client--log
                     "unexpected server request: %s" method)
                    (signal 'jsonrpc-error
                            `((jsonrpc-error-code . -32601)
                              (jsonrpc-error-message
                               . ,(format "Client does not handle %s" method)))))
                  :on-shutdown
                  (lambda (_c) (angelia-client--on-shutdown host proc))
                  ;; We keep our own, clipped log.  jsonrpc's pretty-prints
                  ;; every message in full, file contents included.
                  (angelia-client--no-events-args))))
          (let* ((resp (condition-case err
                           (tempus-measure
                               (format "client handshake server/version on %s" host)
                             (angelia-client--request conn 'server/version nil 30))
                         (angelia-client-connection-lost
                          (angelia-client--launch-failed host proc stderr-buf err))))
                 (remote-sha (plist-get resp :sha1)))
            (angelia-client--log "handshake: remote-sha=%s embedded-sha=%s"
                                 remote-sha angelia-client--server-sha1)
            (unless (equal remote-sha angelia-client--server-sha1)
              (signal 'angelia-client-version-mismatch
                      (list :host host
                            :expected angelia-client--server-sha1
                            :got remote-sha)))
            (angelia-client--remember-shell host (plist-get resp :shell))
            (puthash host resp angelia-client--host-info))
          (setq ok t)
          conn)
      (when (and proc (not ok) (process-live-p proc))
        (delete-process proc)))))

(defun angelia-client--launch-failed (host proc stderr-buf err)
  "Signal why PROC, the ssh that should run HOST's server, ended early.
STDERR-BUF holds what it printed; ERR is the original error."
  (let ((status (process-exit-status proc)))
    (accept-process-output nil 0.05)    ; stderr has its own pipe
    (cond
     ((eql status 97) (signal 'angelia-client--needs-deploy (list host)))
     ((eql status 96)
      (signal 'angelia-client-deploy-error
              (list "Cannot run emacs on remote host" :host host :exit status)))
     (t
      (signal 'angelia-client-deploy-error
              (list "Could not start the remote server" :host host :exit status
                    :stderr (with-current-buffer stderr-buf
                              (string-trim
                               (buffer-substring-no-properties
                                (max (point-min) (- (point-max) 400))
                                (point-max))))
                    :cause (error-message-string err)))))))

(defun angelia-client-connect (host)
  "Connect to HOST (an `ssh' destination string).  Returns the connection.
Idempotent: a live connection for HOST is returned unchanged.  Costs one ssh
login when the server file on HOST is current; otherwise the file is uploaded
first.  Verifies that the server's SHA1 matches the bundled client copy and
signals `angelia-client-version-mismatch' if it still differs after a fresh
upload; signals other errors on transport / handshake failure."
  (interactive (list (read-string "Host: " "localhost")))
  (or (angelia-client--existing-live-connection host)
      (let (conn)
        (when angelia-client--exiting
          (signal 'angelia-client-not-connected (list :host host :reason "exiting")))
        (when (gethash host angelia-client--connecting)
          (signal 'angelia-client-not-connected
                  (list :host host :reason "connect in progress")))
        (angelia-client--log "connect: starting host=%s" host)
        (puthash host t angelia-client--connecting)
        (unwind-protect
            ;; The current buffer may live on HOST itself; starting ssh from
            ;; such a directory would ask the file handler to connect first.
            (let ((default-directory temporary-file-directory))
              (condition-case err
                  (setq conn
                        (condition-case nil
                            (angelia-client--launch host)
                          (angelia-client--needs-deploy
                           (angelia-client-deploy host)
                           (angelia-client--launch host))
                          (angelia-client-version-mismatch
                           (angelia-client-deploy host 'force)
                           (angelia-client--launch host))))
                (error
                 (angelia-client--log-error "connect" err)
                 (signal (car err) (cdr err))))
              (puthash host conn angelia-client--connections))
          (remhash host angelia-client--connecting))
        (angelia-client--note-change)
        (angelia-client--log "connect: ok host=%s" host)
        ;; Let dependents (e.g. file-notify watch re-registration) react to a
        ;; fresh connection.  This variable is a public extension point, so
        ;; errors are contained per function: a broken hook neither fails the
        ;; healthy connection nor skips the other hooks.
        (run-hook-wrapped
         'angelia-client-after-connect-functions
         (lambda (fn)
           (condition-case hook-err
               (funcall fn host)
             (error (angelia-client--log-error "after-connect hook" hook-err)))
           nil))
        conn)))

(defun angelia-client-disconnect (host)
  "Tear down the live connection to HOST, if any.
Marks HOST as intentionally disconnecting so the shutdown sentinel does not
auto-reconnect it."
  (interactive (list (angelia-client--read-host "Disconnect host: ")))
  (when-let ((conn (gethash host angelia-client--connections)))
    (angelia-client--log "disconnect: host=%s" host)
    (puthash host t angelia-client--disconnecting)
    (unwind-protect
        (progn
          (condition-case err
              (jsonrpc-shutdown (angelia-client--conn-jsonrpc conn))
            (error (angelia-client--log-error "disconnect/jsonrpc-shutdown" err)))
          (when (process-live-p (angelia-client--conn-process conn))
            (delete-process (angelia-client--conn-process conn)))
          (remhash host angelia-client--connections))
      (remhash host angelia-client--disconnecting))))

(defun angelia-client-reconnect (host)
  "Disconnect from HOST (if connected) then establish a fresh connection.
Returns the new connection.  Useful when the SSH pipe has dropped or the
remote server is unresponsive."
  (interactive (list (angelia-client--read-host "Reconnect host: ")))
  (angelia-client-disconnect host)
  (angelia-client-connect host))

(defun angelia-client-restart-server (host)
  "Reconnect to HOST, forcing a re-upload of the server source first.
Unlike `angelia-client-reconnect', the SHA1 check is bypassed so the
embedded server.el is always re-deployed before the new connection starts.
Use this to pick up local changes to the server source without incrementing
the SHA1 manually, or to recover a host with a corrupted remote copy."
  (interactive (list (angelia-client--read-host "Restart server on host: ")))
  (angelia-client-disconnect host)
  (angelia-client-deploy host 'force)
  (angelia-client-connect host))

(defun angelia-client-connection (host)
  "Return the live connection for HOST or signal `angelia-client-not-connected'."
  (or (angelia-client--existing-live-connection host)
      (signal 'angelia-client-not-connected (list :host host))))

;; ---------------------------------------------------------------------------
;; Sessions.
;;
;; A `session' is a server-issued opaque string returned by methods that open
;; a stream (chunked file ops, PTY, ...).  The client registers per-session
;; callbacks here; the notification dispatcher below routes incoming
;; `session/event' notifications to them.  The terminal `kind: "end"' event
;; tears the registration down on the client side.

(defun angelia-client--dispatch-notification (host method params)
  "Route incoming notification METHOD/PARAMS for HOST.
Currently only `session/event' is meaningful; everything else is logged."
  (let ((method-str (if (symbolp method) (symbol-name method) method)))
    (angelia-client--log "notification[%s]: %s %s" host method-str
                         (angelia-client--brief params 300))
    (cond
     ((equal method-str "session/event")
      (angelia-client--handle-session-event host params))
     (t
      ;; Already logged above; nothing else to do.
      nil))))

(defconst angelia-client--pending-events-ttl 30
  "Seconds queued events for a never-registered session are kept before pruning.")

(defconst angelia-client--pending-events-max 4096
  "Cap on queued events per unregistered session; overflow events are dropped.")

(defun angelia-client--prune-session-table (table)
  "Drop entries of TABLE (id -> (TIME . _)) older than the pending-events TTL.
Used for both the pending-event queues and the closed-session tombstones."
  (let (stale)
    (maphash (lambda (sid cell)
               (let ((ts (if (consp cell) (car cell) cell)))
                 (when (> (float-time (time-subtract (current-time) ts))
                          angelia-client--pending-events-ttl)
                   (push sid stale))))
             table)
    (dolist (sid stale) (remhash sid table))))

(defun angelia-client--queue-pending-event (conn session params)
  "Buffer PARAMS for SESSION on CONN until its callbacks are registered.
The race this covers: jsonrpc.el dispatches every complete message in one
process-filter pass, so the events following a method response can arrive
before the requester has registered the session id the response carries.
Dropping them loses chunks / exit events; queueing + replay on registration
makes the stream lossless.  Queues are pruned after
`angelia-client--pending-events-ttl' so an opener that never registers
\(or events for a genuinely unknown session) cannot leak memory."
  (let ((pending (angelia-client--conn-pending-events conn)))
    (angelia-client--prune-session-table pending)
    (let ((cell (or (gethash session pending)
                    (puthash session (cons (current-time) nil) pending))))
      (if (>= (length (cdr cell)) angelia-client--pending-events-max)
          (angelia-client--log
           "session/event overflow for unregistered session=%s (dropped)" session)
        (setcdr cell (cons params (cdr cell)))))))

(defun angelia-client--handle-session-event (host params)
  "Look up the callback for PARAMS->session on HOST and dispatch it.
Events for a session with no registered callback are queued for replay
\(see `angelia-client--queue-pending-event') unless the session was closed
on purpose (tombstoned), in which case they are dropped."
  (let* ((conn (gethash host angelia-client--connections))
         (sessions (and conn (angelia-client--conn-sessions conn)))
         (session (plist-get params :session))
         (kind (plist-get params :kind))
         (entry (and sessions session (gethash session sessions))))
    (cond
     ((null entry)
      (cond
       ((or (null conn) (not (stringp session)))
        (angelia-client--log
         "session/event for unknown session=%s kind=%s (dropped)" session kind))
       ((gethash session (angelia-client--conn-closed-sessions conn))
        (angelia-client--log
         "session/event for closed session=%s kind=%s (dropped)" session kind))
       (t
        (angelia-client--log
         "session/event for unregistered session=%s kind=%s (queued)" session kind)
        (angelia-client--queue-pending-event conn session params))))
     ((let ((busy (gethash session (angelia-client--conn-busy-sessions conn) 'no)))
        (unless (eq busy 'no)
          (puthash session (cons params busy)
                   (angelia-client--conn-busy-sessions conn))
          t)))
     (t
      (let ((busy (angelia-client--conn-busy-sessions conn))
            later)
        (puthash session nil busy)
        (unwind-protect
            (angelia-client--run-session-callback sessions session kind entry params)
          (setq later (nreverse (gethash session busy)))
          (remhash session busy))
        (dolist (p later) (angelia-client--handle-session-event host p)))))))

(defun angelia-client--run-session-callback (sessions session kind entry params)
  "Call the callback in ENTRY for the event PARAMS of KIND on SESSION.
An `end' event also removes the entry from SESSIONS."
    (cond
     ((equal kind "end")
      (let ((on-end (plist-get entry :on-end)))
        (remhash session sessions)
        (when on-end
          (condition-case err (funcall on-end params)
            (error
             (angelia-client--log-error
              (format "session=%s on-end" session) err))))))
     (t
      (let ((on-event (plist-get entry :on-event)))
        (when on-event
          (condition-case err (funcall on-event kind params)
            (error
             (angelia-client--log-error
              (format "session=%s on-event kind=%s" session kind) err))))))))

(defun angelia-client-register-session (conn session on-event on-end)
  "Register ON-EVENT / ON-END for SESSION on CONN; replay queued events.
This is THE registration point for session callbacks -- every opener
\(`angelia-client-open-session', the proc/exec wrappers, ...) must go
through it, because it also drains the pending-event queue: events that
were dispatched before the opener regained control (response + first
notifications processed in one jsonrpc filter pass) are replayed here in
arrival order, so the stream is lossless.  Returns SESSION."
  (puthash session
           (list :on-event on-event :on-end on-end)
           (angelia-client--conn-sessions conn))
  (let* ((pending (angelia-client--conn-pending-events conn))
         (cell (gethash session pending)))
    (when cell
      (remhash session pending)
      (let ((events (nreverse (cdr cell))))
        (angelia-client--log "session=%s replaying %d queued event(s)"
                             session (length events))
        (dolist (params events)
          (angelia-client--handle-session-event
           (angelia-client--conn-host conn) params)))))
  session)

(defun angelia-client-deregister-session (conn session)
  "Drop SESSION's callbacks from CONN and tombstone it.
The tombstone makes late events for the deliberately-closed session drop
instead of queueing for replay.  Tombstones are pruned on the same TTL as
the pending queues."
  (remhash session (angelia-client--conn-sessions conn))
  (remhash session (angelia-client--conn-pending-events conn))
  (let ((closed (angelia-client--conn-closed-sessions conn)))
    (angelia-client--prune-session-table closed)
    (puthash session (current-time) closed)))

(cl-defun angelia-client-open-session (host method params on-event
                                            &key on-end timeout)
  "Call METHOD on HOST with PARAMS and treat its result.session as a session id.
Register ON-EVENT (called as (KIND PARAMS-PLIST) for each non-terminal
event) and the optional ON-END (called once with the terminal PARAMS-PLIST).
Returns the session id (a string).  Signals `angelia-client-session-error'
if the server's response lacks a session id."
  (let* ((conn (angelia-client-connection host))
         (result (angelia-client--request conn method params timeout))
         (session (plist-get result :session)))
    (unless (stringp session)
      (signal 'angelia-client-session-error
              (list :host host :method method :result result)))
    (angelia-client-register-session conn session on-event on-end)
    (angelia-client--log "session opened: host=%s session=%s method=%s"
                         host session method)
    session))

(defun angelia-client--await-session (conn pred timeout what &optional on-timeout)
  "Wait until PRED holds for a stream on CONN; signal if it cannot any more.
WHAT names the operation in errors.  After TIMEOUT seconds ON-TIMEOUT is called
and `angelia-client-timeout' signalled.  A dropped connection is reported at
once: its events will never come."
  (let ((proc (angelia-client--conn-process conn)))
    (unless (angelia-client--wait-until
             (lambda () (or (funcall pred) (not (process-live-p proc))))
             timeout proc)
      (when on-timeout (funcall on-timeout))
      (signal 'angelia-client-timeout (list (concat what ": timed out"))))
    (unless (funcall pred)
      (signal 'angelia-client-connection-lost
              (list (concat what ": connection lost"))))))

(defun angelia-client-send-to-session (host session method params &optional timeout)
  "Call METHOD on HOST with a fresh hash of PARAMS keys plus `session' = SESSION."
  (let ((p (make-hash-table :test #'equal)))
    (when (hash-table-p params)
      (maphash (lambda (k v) (puthash k v p)) params))
    (puthash "session" session p)
    (angelia-client-call host method p timeout)))

(defun angelia-client-close-session (host session)
  "Request the server end SESSION, then drop the local callback unconditionally."
  (when-let ((conn (gethash host angelia-client--connections)))
    (angelia-client-deregister-session conn session))
  (let ((p (make-hash-table :test #'equal)))
    (puthash "session" session p)
    (condition-case err
        (angelia-client-call host 'session/close p 5)
      (error
       (angelia-client--log-error
        (format "close-session host=%s session=%s" host session) err)))))

;; ---------------------------------------------------------------------------
;; RPC surface.

(defvar angelia-client--idempotent-methods)   ; defined below

(defvar angelia-client--generation 0
  "Counts events that may have changed remote files.
Answers cached under an older generation are stale.")

(defun angelia-client--note-change ()
  "Record that remote files may have changed, which invalidates cached answers."
  (cl-incf angelia-client--generation))

(defun angelia-client--request (conn method params &optional timeout)
  "Send METHOD with PARAMS over CONN and return the result.
TIMEOUT is in seconds (default 30).  `jsonrpc-request' is not used on purpose:
it waits with `catch'/`throw', so a request made while another one is waiting
can unwind past a reply, or past events that arrived behind it, and lose them.

Signals `angelia-client-connection-lost' or `angelia-client-timeout' when no
answer came, and a plain `jsonrpc-error' when the server answered with one."
  (when angelia-client--exiting
    (signal 'angelia-client-connection-lost (list "Emacs is exiting")))
  (let* ((proc (angelia-client--conn-process conn))
         (mutates (not (memq (if (stringp method) (intern method) method)
                             angelia-client--idempotent-methods)))
         (state nil) (value nil))
    (when mutates (angelia-client--note-change))
    (jsonrpc-async-request
     (angelia-client--conn-jsonrpc conn) method params
     :timeout nil
     :success-fn (lambda (result) (setq value result state 'ok))
     :error-fn (lambda (err) (setq value err state 'error)))
    (angelia-client--wait-until
     (lambda () (or state (not (process-live-p proc))))
     (or timeout 30) proc)
    (when mutates (angelia-client--note-change))
    (cond
     ((eq state 'ok) value)
     ((not (process-live-p proc))
      (signal 'angelia-client-connection-lost
              (list (format "%s: connection to %s lost"
                            method (angelia-client--conn-host conn)))))
     ((null state)
      (signal 'angelia-client-timeout
              (list (format "%s on %s: no answer in %s s"
                            method (angelia-client--conn-host conn)
                            (or timeout 30)))))
     (t
      (signal 'jsonrpc-error
              `(,(format "%s failed: %s" method (plist-get value :message))
                (jsonrpc-error-code . ,(plist-get value :code))
                (jsonrpc-error-message . ,(plist-get value :message))
                (jsonrpc-error-data . ,(plist-get value :data))))))))

(defun angelia-client--call-once (host method params timeout)
  "Issue one METHOD request to HOST with PARAMS; return the result."
  (let* ((conn (angelia-client-connection host))
         (id-buf (angelia-client--brief params 200)))
    (angelia-client--log "call %s on %s params=%s" method host id-buf)
    (let ((resp (tempus-measure (format "client call %s on %s" method host)
                  (angelia-client--request conn method params timeout))))
      (angelia-client--log "call %s on %s ok result=%s"
                           method host (angelia-client--brief resp 200))
      resp)))

(defconst angelia-client--idempotent-methods
  '(server/ping server/version server/info server/lsp-programs
    server/path-index
    file/read file/exists file/directory-p file/attributes file/stat
    file/list-dir file/list-dir-attrs file/completions file/fs-info
    file/symlink-target file/writable-p file/executable-p file/locked-p
    file/search file/watch proc/list-persisted)
  "Methods safe to re-issue after a MID-FLIGHT connection drop.
When the link dies while a request is pending, the request can have
EXECUTED on the server even though its response never arrived, so only
side-effect-free reads -- or session openers, whose pre-drop session died
with the old server anyway -- may be silently replayed.  Mutations
\(`file/delete', `file/rename', `file/write-finish', ...) would run twice;
their error is re-signalled and the caller decides.

This gate does NOT apply when the connection was already known-dead before
the call (`angelia-client-not-connected'): such a request was never sent,
so replaying any method after the reconnect is safe.")

(defun angelia-client-call (host method &optional params timeout)
  "Synchronously call METHOD on HOST with PARAMS.  Returns the result.
TIMEOUT is seconds (default 30).  If the connection has dropped and
`angelia-client-auto-reconnect' is on, reconnect and retry transparently --
with one safety gate: a request that was already IN FLIGHT when the link
died (`jsonrpc-error' & friends) may have executed on the server, so it is
replayed only when METHOD is in `angelia-client--idempotent-methods';
replaying a mutation could perform it twice.  A request that was never sent
\(the connection was already known-dead: `angelia-client-not-connected') is
safe to issue after the reconnect whatever the method.  Genuine method
errors (file not found, etc.) on a live connection are re-signalled
untouched."
  (condition-case err
      (angelia-client--call-once host method params timeout)
    ((angelia-client-not-connected jsonrpc-error error)
     (if (and angelia-client-auto-reconnect
              (not angelia-client--exiting)
              (not (gethash host angelia-client--connecting))
              (not (angelia-client--existing-live-connection host)))
         (progn
           (angelia-client--log
            "call %s on %s: connection down (%s), reconnecting"
            method host (error-message-string err))
           (ignore-errors (angelia-client-disconnect host))
           (angelia-client-connect host)
           (if (or (eq (car err) 'angelia-client-not-connected)
                   (memq (if (stringp method) (intern method) method)
                         angelia-client--idempotent-methods))
               (angelia-client--call-once host method params timeout)
             (angelia-client--log
              "call %s on %s: in-flight at drop and not idempotent, not replayed"
              method host)
             (signal (car err) (cdr err))))
       (signal (car err) (cdr err))))))

(defun angelia-client-async (host method params success-fn &optional error-fn)
  "Asynchronously call METHOD on HOST with PARAMS.
SUCCESS-FN is called with the result; optional ERROR-FN with the error plist.
The round-trip is timed via Tempus (the call returns immediately, so timing is
logged from the wrapping callbacks rather than a body wrap)."
  (let ((conn (angelia-client-connection host))
        (t0 (current-time))
        (label (format "client async %s on %s" method host)))
    (angelia-client--log "async-call %s on %s" method host)
    (jsonrpc-async-request
     (angelia-client--conn-jsonrpc conn)
     method params
     :success-fn (lambda (result)
                   (tempus-log-since label t0)
                   (when success-fn (angelia-client--defer success-fn result)))
     :error-fn (lambda (err)
                 (tempus-log-since label t0)
                 (when error-fn (angelia-client--defer error-fn err))))))

;; ---------------------------------------------------------------------------
;; Interactive commands.

(defun angelia-client-send-ping (host)
  "Round-trip a `server/ping' to HOST and report milliseconds."
  (interactive (list (angelia-client--read-host "Ping host: ")))
  (let* ((t0 (current-time))
         (resp (angelia-client-call host 'server/ping nil))
         (elapsed (* 1000 (float-time (time-subtract (current-time) t0)))))
    (message "angelia-ping[%s] %s in %.1f ms"
             host
             (if (eq (plist-get resp :pong) t) "ok" "FAIL")
             elapsed)))

(defun angelia-client-server-info (host)
  "Display the server's version/uptime/PID for HOST."
  (interactive (list (angelia-client--read-host "Info for host: ")))
  (let ((info (angelia-client-call host 'server/info nil)))
    (message "angelia@%s emacs=%s pid=%s uptime=%dms sha1=%s host=%s"
             host
             (plist-get info :emacs_version)
             (plist-get info :pid)
             (plist-get info :uptime_ms)
             (substring (plist-get info :sha1) 0 8)
             (plist-get info :hostname))))

(defun angelia-client-show-debug-log ()
  "Switch to the `*angelia-client-debug*' buffer."
  (interactive)
  (switch-to-buffer (angelia-client--debug-buffer)))

(defun angelia-client-clear-debug-log ()
  "Clear the `*angelia-client-debug*' buffer."
  (interactive)
  (with-current-buffer (angelia-client--debug-buffer)
    (let ((inhibit-read-only t)) (erase-buffer))))

(provide 'angelia-client)

;; Load the file-name-handler after provide to avoid a circular dependency:
;; angelia-client-files requires angelia-client, so angelia-client must be in
;; `features' before the sub-file is loaded.
(require 'angelia-client-files)

;;; angelia-client.el ends here
