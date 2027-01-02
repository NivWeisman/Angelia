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

;; The host cannot be used at the moment; nothing was sent.
(define-error 'angelia-client-unreachable
  "Angelia host unreachable" 'jsonrpc-error)

(define-error 'angelia-client-login-needed
  "This host wants a password; use M-x angelia-client-reconnect for")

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
  host process jsonrpc stderr-buffer installed
  ;; Signs of life: see `angelia-client--check-health'.
  echo (last-input (float-time)) asked probed (checks 0) silent
  ;; A detached server and the last event received from it; see
  ;; `angelia-client--receive-notification'.
  server-id (seq 0) (acked 0) (unacked-bytes 0) (told 0) early
  (started (current-time))
  (sessions (make-hash-table :test #'equal))
  (pending-events (make-hash-table :test #'equal))
  (busy-sessions (make-hash-table :test #'equal))
  (closed-sessions (make-hash-table :test #'equal)))

(defvar angelia-client--connections (make-hash-table :test #'equal)
  "Map HOST (string) -> live `angelia-client--conn'.")

(defcustom angelia-client-auto-reconnect t
  "When non-nil, transparently re-establish a connection that dropped unexpectedly.
An explicit `angelia-client-disconnect' is never auto-reconnected.  Reconnecting
happens in the background; meanwhile requests to the host fail quickly."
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

(defcustom angelia-client-recovery-wait 3
  "Seconds one request waits for a lost connection to come back.
Further requests fail at once until the host is back."
  :type 'number
  :group 'angelia)

(defcustom angelia-client-persistent-server nil
  "When non-nil, the server keeps running on the host when the link is lost.
Reconnecting then finds terminals, processes, language servers and file watches as
they were, with what they did meanwhile.  Each Emacs has a server of its own on
each host.  It ends when Emacs disconnects or exits, or
`angelia-client-persistent-server-idle-minutes' after the link was lost.  Takes effect on the next `angelia-client-reconnect'."
  :type 'boolean
  :group 'angelia)

(defcustom angelia-client-persistent-server-idle-minutes 10
  "Minutes a server waits on the host for its Emacs to come back."
  :type 'number
  :group 'angelia)

(defvar angelia-client-after-connect-functions nil
  "Abnormal hook run with one argument HOST after a successful (re)connect.
`angelia-client-files' uses it to re-register live file-notify watches once a
dropped connection comes back.  Runs on the initial connect too (a no-op when
the host has no prior state), but not when we rejoined a server that kept
running; see `angelia-client-persistent-server'.")

(defvar angelia-client-rejoin-functions nil
  "Functions called with HOST after returning to a server that kept running.")

(defvar angelia-client--links)          ; see "Trouble with a host"

(defvar angelia-client--disconnecting (make-hash-table :test #'equal)
  "Set of hosts (string -> t) currently being torn down on purpose.
The shutdown sentinel consults it so an explicit `angelia-client-disconnect'
is not mistaken for an unexpected drop and auto-reconnected.")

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
    (setq angelia-client--exiting t)
    (angelia-client--close-all-masters)))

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

(defun angelia-client--server-command (server-id rejoin)
  "Return the bash script that starts, or rejoins, the remote server.
It exits with 96 when the host has no Emacs, and with 97 when the deployed file
is missing or is not the server this client embeds.

It creates a named FIFO on the remote, copies SSH stdin into it via a
background `cat', then starts emacs reading from the FIFO via
ANGELIA_STDIN_FIFO.  This avoids the Linux-only /proc/PID/fd/0 trick
and works on macOS (and any POSIX host with mktemp + mkfifo).

With SERVER-ID, Emacs only relays to a detached server of that name.  REJOIN
says that the server must be running already; the script exits with 98 if not."
  (let* ((path angelia-client--remote-server-path) ; tilde path: must stay unquoted
         (emacs-cmd (concat (if angelia-client-debug "ANGELIA_DEBUG=1 " "")
                            (if (> angelia-client-simulated-delay-ms 0)
                                (format "ANGELIA_DELAY_MS=%d "
                                        angelia-client-simulated-delay-ms)
                              "")
                            (if server-id
                                (format "ANGELIA_SERVER_ID=%s ANGELIA_IDLE_SECONDS=%d %s"
                                        server-id
                                        (round (* 60 angelia-client-persistent-server-idle-minutes))
                                        (if rejoin "ANGELIA_REJOIN=1 " ""))
                              "")
                            "ANGELIA_STDIN_FIFO=\"$f\" "
                            "emacs -Q --batch -l " path
                            ;; The server reads the FIFO.  Its own stdin must
                            ;; not compete for the bytes `cat' is copying.
                            " -f " (if server-id "angelia-server-relay-main"
                                     "angelia-server-main")
                            " </dev/null")))
    (concat (format (concat "command -v emacs >/dev/null 2>&1 || exit 96; "
                            "case \"$(cat %s 2>/dev/null | %s)\" in "
                            "%s*) ;; *) exit 97;; esac; ")
                    path angelia-client--sha1-of-stdin angelia-client--server-sha1)
            ;; exec 3<&0 saves SSH stdin before bash nullifies it for background
            ;; jobs.  <&3 in the cat invocation is an explicit redirect that
            ;; overrides the implicit /dev/null of async commands.
            ;; When the link dies while Emacs writes, it must still get to clean up.
            "trap \"\" PIPE; "
            "exec 3<&0; f=$(mktemp -u) && mkfifo -m 0600 \"$f\" && "
            ;; `cat' must not outlive Emacs: sshd keeps the session open while a
            ;; process still holds its stderr, and we would not learn of the end.
            "{ cat <&3 > \"$f\" 3<&- 2>/dev/null & } && c=$! && exec 3<&- && "
            emacs-cmd "; s=$?; kill $c 2>/dev/null; rm -f \"$f\"; exit $s")))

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

(defun angelia-client--conn-usable-p (conn)
  "Return non-nil when a request over CONN can be expected to get an answer."
  (let ((proc (and conn (angelia-client--conn-process conn))))
    (and proc (process-live-p proc)
         (not (angelia-client--conn-silent conn)))))

(defun angelia-client--existing-live-connection (host)
  "Return HOST's connection iff its process is alive and the host answers."
  (let ((conn (gethash host angelia-client--connections)))
    (and (angelia-client--conn-usable-p conn) conn)))

(defun angelia-client--read-host (&optional prompt)
  "Read a host string from the minibuffer, completing against active hosts."
  (let ((hosts (delete-dups (append (hash-table-keys angelia-client--connections)
                                    (hash-table-keys angelia-client--links)))))
    (if hosts
        (completing-read (or prompt "Host: ") hosts nil nil nil nil (car hosts))
      (read-string (or prompt "Host: ")))))

;; ---------------------------------------------------------------------------
;; Trouble with a host.
;;
;; A host without an entry here is either connected and answering, or was never
;; used.  An entry means that something is wrong.  File operations then fail
;; quickly instead of waiting, and a new connection is attempted from timers.

(cl-defstruct (angelia-client--link
               (:constructor angelia-client--link-create))
  "What is known about a host that cannot be used right now.
STATE is `silent' (the connection is up but nothing comes back), `reconnecting',
`login' (only the user can log in) or `down' (gave up for now).
TRIES counts failed attempts and TIMER starts the next.  ATTEMPT is the running
one.  WAITED means that a request has already waited for the host to come back,
so further ones need not.  PRIOR is the connection that was lost.  FAILED-AT and
REASON describe the last failure."
  state (tries 0) timer attempt waited prior failed-at reason)

(defvar angelia-client--links (make-hash-table :test #'equal)
  "Map HOST to its `angelia-client--link' while there is trouble with it.")

(defun angelia-client--set-link-state (host state)
  "Set HOST's trouble STATE, or clear it when STATE is nil; tell the user."
  (let* ((link (gethash host angelia-client--links))
         (old (and link (angelia-client--link-state link))))
    (cond
     (state
      (unless link
        (setq link (puthash host (angelia-client--link-create)
                            angelia-client--links)))
      (setf (angelia-client--link-state link) state))
     (link
      (when (timerp (angelia-client--link-timer link))
        (cancel-timer (angelia-client--link-timer link)))
      (remhash host angelia-client--links)))
    (unless (eq old state)
      (angelia-client--log "link: host=%s %s -> %s" host (or old 'ok) (or state 'ok))
      (unless noninteractive
        (message
         (pcase state
           ('silent "Angelia: %s is not answering; trying to reconnect")
           ('reconnecting "Angelia: lost the connection to %s; reconnecting")
           ('login "Angelia: %s wants a login; use M-x angelia-client-reconnect")
           ('down "Angelia: cannot reach %s for now")
           (_ "Angelia: %s is back"))
         host))
      (force-mode-line-update t))
    link))

(defun angelia-client-mode-line ()
  "Return a warning for the mode line when this buffer's host has trouble."
  (when-let ((host (and (stringp default-directory)
                        (string-match "\\`/@angelia:\\(.+?\\):[/~]" default-directory)
                        (match-string 1 default-directory)))
             (link (gethash host angelia-client--links)))
    (propertize (format " [%s: %s] " host
                        (pcase (angelia-client--link-state link)
                          ('silent "not answering")
                          ('login "login needed")
                          ('down "disconnected")
                          (_ "reconnecting")))
                'face 'warning)))

(add-to-list 'mode-line-misc-info '(:eval (angelia-client-mode-line)) t)

(defun angelia-client--signal-unreachable (host)
  "Signal that HOST cannot be used now, saying why."
  (let ((link (gethash host angelia-client--links)))
    (signal 'angelia-client-unreachable
            (list (pcase (and link (angelia-client--link-state link))
                    ('silent (format "%s is not answering" host))
                    ('login (format "%s wants a login; use M-x angelia-client-reconnect"
                                    host))
                    ('down (format "%s cannot be reached: %s" host
                                   (or (angelia-client--link-reason link) "?")))
                    (_ (format "%s is reconnecting" host)))))))

(defun angelia-client--recover (host state &optional prior)
  "Start getting HOST back after trouble described by STATE.
PRIOR is the connection that was lost or stopped answering."
  (unless angelia-client--exiting
    (let* ((known (gethash host angelia-client--links))
           (link (angelia-client--set-link-state host state)))
      (when prior (setf (angelia-client--link-prior link) prior))
      (cond
       ((not (and angelia-client-auto-reconnect
                  (> angelia-client-reconnect-max-attempts 0)))
        (unless (eq state 'silent) (angelia-client--set-link-state host 'down)))
       ;; When a silent connection finally dies, its replacement is on the way.
       ((and known (or (angelia-client--link-attempt link)
                       (angelia-client--link-timer link))))
       (t (angelia-client--schedule-attempt
           host (if (eq state 'silent) 0 angelia-client-reconnect-base-delay)))))))

(defun angelia-client--schedule-attempt (host delay)
  "Try to reconnect to HOST in the background after DELAY seconds."
  (when-let ((link (gethash host angelia-client--links)))
    (when (timerp (angelia-client--link-timer link))
      (cancel-timer (angelia-client--link-timer link)))
    (setf (angelia-client--link-timer link)
          (run-at-time delay nil #'angelia-client--background-attempt host))))

(defun angelia-client--background-attempt (host)
  "Start an attempt to reconnect to HOST that proceeds from timers."
  (when-let ((link (gethash host angelia-client--links)))
    (setf (angelia-client--link-timer link) nil)
    (unless (or (angelia-client--link-attempt link)
                (gethash host angelia-client--connecting)
                angelia-client--exiting)
      (angelia-client--log "auto-reconnect attempt %d for host=%s"
                           (1+ (angelia-client--link-tries link)) host)
      (let ((attempt (angelia-client--attempt-create
                      :host host
                      :prior (angelia-client--link-prior link)
                      :new-login (or (eq (angelia-client--link-state link) 'silent)
                                     (> (angelia-client--link-tries link) 0)))))
        (setf (angelia-client--link-attempt link) attempt)
        (angelia-client--background-step attempt)))))

(defun angelia-client--background-step (attempt)
  "Advance ATTEMPT and come back shortly unless it is over."
  (let* ((host (angelia-client--attempt-host attempt))
         (link (gethash host angelia-client--links)))
    (when (and link (eq attempt (angelia-client--link-attempt link)))
      (if (not (angelia-client--step attempt))
          (run-at-time 0.1 nil #'angelia-client--background-step attempt)
        (setf (angelia-client--link-attempt link) nil)
        (if (eq (angelia-client--attempt-phase attempt) 'done)
            (progn (angelia-client--install attempt)
                   (angelia-client--log "auto-reconnect ok for host=%s" host))
          (angelia-client--attempt-failed host link attempt))))))

(defun angelia-client--attempt-failed (host link attempt)
  "Decide how HOST, described by LINK, goes on after ATTEMPT failed."
  (let ((err (angelia-client--attempt-error attempt))
        (tries (cl-incf (angelia-client--link-tries link))))
    (angelia-client--log-error (format "auto-reconnect attempt %d host=%s" tries host)
                               err)
    (setf (angelia-client--link-failed-at link) (float-time)
          (angelia-client--link-reason link) (error-message-string err))
    (cond
     ((eq (car err) 'angelia-client-login-needed)
      (angelia-client--set-link-state host 'login))
     ((< tries angelia-client-reconnect-max-attempts)
      (angelia-client--schedule-attempt
       host (* angelia-client-reconnect-base-delay (expt 2 tries))))
     (t
      (angelia-client--log "auto-reconnect gave up for host=%s" host)
      (angelia-client--set-link-state host 'down)))))

(defun angelia-client--cancel-attempt (host)
  "Abandon the background attempt to reconnect to HOST, if one is running."
  (when-let* ((link (gethash host angelia-client--links)))
    (when (timerp (angelia-client--link-timer link))
      (cancel-timer (angelia-client--link-timer link))
      (setf (angelia-client--link-timer link) nil))
    (when-let ((attempt (angelia-client--link-attempt link)))
      (setf (angelia-client--link-attempt link) nil)
      (angelia-client--abandon attempt))))

(defun angelia-client--ready (host)
  "Return a usable connection to HOST, or signal soon that there is none.
Connects when HOST has not been used yet.  While a lost connection is being
restored, one request waits `angelia-client-recovery-wait' seconds for it, which
hides a short interruption; after that, requests fail at once."
  (let ((link (gethash host angelia-client--links)))
    (cond
     ((angelia-client--existing-live-connection host))
     (angelia-client--exiting
      (signal 'angelia-client-not-connected (list :host host :reason "exiting")))
     ((gethash host angelia-client--connecting)
      (signal 'angelia-client-not-connected
              (list :host host :reason "connect in progress")))
     ((null link)
      (condition-case err
          (angelia-client-connect host)
        (error
         ;; Packages ask many questions in a row.  Do not try that often.
         (unless (gethash host angelia-client--links)
           (puthash host (angelia-client--link-create
                          :state 'down :waited t :failed-at (float-time)
                          :reason (error-message-string err))
                    angelia-client--links))
         (signal (car err) (cdr err)))))
     ((eq (angelia-client--link-state link) 'login)
      (angelia-client--signal-unreachable host))
     ((eq (angelia-client--link-state link) 'down)
      (cond
       ((< (- (float-time) (or (angelia-client--link-failed-at link) 0)) 5)
        (angelia-client--signal-unreachable host))
       ((or (null (angelia-client--link-prior link)) ; never was connected
            (not angelia-client-auto-reconnect)
            (<= angelia-client-reconnect-max-attempts 0))
        (condition-case err
            (angelia-client-connect host)
          (error
           (setf (angelia-client--link-failed-at link) (float-time)
                 (angelia-client--link-reason link) (error-message-string err))
           (signal (car err) (cdr err)))))
       (t
        (setf (angelia-client--link-tries link) 0
              (angelia-client--link-waited link) nil)
        (angelia-client--set-link-state host 'reconnecting)
        (angelia-client--await-recovery host link))))
     (t (angelia-client--await-recovery host link)))))

(defun angelia-client--await-recovery (host link)
  "Wait briefly, once per LINK, for HOST to come back; return its connection."
  (unless (angelia-client--link-waited link)
    (setf (angelia-client--link-waited link) t)
    (when (and angelia-client-auto-reconnect
               (null (angelia-client--link-attempt link)))
      (angelia-client--schedule-attempt host 0))
    (angelia-client--wait-until
     (lambda () (or (angelia-client--existing-live-connection host)
                    (memq (angelia-client--link-state link) '(login down))))
     angelia-client-recovery-wait nil))
  (or (angelia-client--existing-live-connection host)
      (angelia-client--signal-unreachable host)))

(defun angelia-client--on-shutdown (host &optional proc)
  "Run when the jsonrpc connection for HOST shuts down.  Drops it from the map.
PROC, when given, is the process this shutdown belongs to; if the host is now
registered under a DIFFERENT process (a newer connection already took its
place), this is a stale shutdown and we do nothing -- otherwise it would tear
down the live replacement.  If the drop was unexpected (not an explicit
`angelia-client-disconnect'), start getting the host back."
  (let ((conn (gethash host angelia-client--connections)))
    (if (and proc (or (null conn)
                      (not (eq (angelia-client--conn-process conn) proc))))
        ;; Superseded, or it never finished connecting (connect reports that).
        (angelia-client--log "stale shutdown for host=%s; ignoring" host)
      (angelia-client--log "shutdown callback fired for host=%s" host)
      (when (fboundp 'angelia-client-lsp--cleanup-host)
        (angelia-client-lsp--cleanup-host host))
      (when conn (angelia-client--close-conn conn))
      (remhash host angelia-client--connections)
      (unless (gethash host angelia-client--disconnecting)
        (angelia-client--recover host 'reconnecting conn)))))

(defun angelia-client--close-conn (conn)
  "End the local processes that belong to CONN."
  (dolist (proc (list (angelia-client--conn-echo conn)
                      (angelia-client--conn-process conn)))
    (when (and proc (process-live-p proc))
      (delete-process proc))))

;; ---------------------------------------------------------------------------
;; Does the host still answer?
;;
;; The server handles one request at a time, so a request that takes long says
;; nothing about the link.  Next to the server, `cat' runs in an ssh session of
;; its own: a byte sent there comes back at once if, and only if, the link works.
;; Anything the server sends counts as well.  Without a shared login that session
;; would cost a second one, so then ssh's own keepalive has to do.

(defcustom angelia-client-silence-limit 5
  "Seconds without any sign of life after which a host counts as not answering.
Requests to it then fail at once, and Angelia looks for a new connection while
it keeps the old one in case it recovers.  Checked only with
`angelia-client-share-ssh'.  0 turns this off."
  :type 'number
  :group 'angelia)

(defconst angelia-client--idle-check-seconds 5
  "Seconds of silence on an idle connection before it is checked.")

(defvar angelia-client--health-timer nil
  "The one-shot timer behind `angelia-client--check-health'.")

(defun angelia-client--note-input (conn)
  "Record that something arrived over CONN."
  (setf (angelia-client--conn-last-input conn) (float-time)
        (angelia-client--conn-asked conn) nil))

(defun angelia-client--start-echo (conn)
  "Start the session that shows whether CONN's link works."
  (when (and (> angelia-client-silence-limit 0)
             (angelia-client--master-live-p
              (gethash (angelia-client--conn-host conn) angelia-client--masters)))
    (let ((default-directory temporary-file-directory)
          (host (angelia-client--conn-host conn)))
      (setf (angelia-client--conn-echo conn)
            (make-process
             :name (format "angelia-echo<%s>" host)
             :command (angelia-client--ssh-argv host "exec cat")
             :connection-type 'pipe
             :coding 'binary
             :noquery t
             :stderr (angelia-client--make-stderr-buffer host)
             :sentinel #'ignore
             :filter (lambda (p _s)
                       (process-put p 'angelia-verified t)
                       (angelia-client--note-input conn))))
      (process-send-string (angelia-client--conn-echo conn) "\n"))))

(defun angelia-client--schedule-health ()
  "Check the health of all connections one second from now.
A repeating timer would fire many times in a row after Emacs was busy, before
any input is read, and mistake that for silence."
  (unless (timerp angelia-client--health-timer)
    (setq angelia-client--health-timer
          (run-at-time 1 nil #'angelia-client--check-health))))

(defun angelia-client--check-health ()
  "Look for signs of life on every connection."
  (setq angelia-client--health-timer nil)
  (unless angelia-client--exiting
    (dolist (conn (hash-table-values angelia-client--connections))
      (condition-case err
          (angelia-client--check-conn conn)
        (error (angelia-client--log-error "health" err))))
    (when (> (hash-table-count angelia-client--connections) 0)
      (angelia-client--schedule-health))))

(defun angelia-client--check-conn (conn)
  "Send a probe over CONN when it is quiet, and judge an unanswered one."
  (angelia-client--maybe-ack conn)
  (let* ((host (angelia-client--conn-host conn))
         (echo (angelia-client--conn-echo conn))
         (last (or (angelia-client--conn-last-input conn) 0))
         (probed (angelia-client--conn-probed conn))
         (now (float-time)))
    (cond
     ((not (process-live-p (angelia-client--conn-process conn))))
     ;; Input since the probe: the link works.
     ((and probed (> last probed))
      (setf (angelia-client--conn-probed conn) nil)
      (when (angelia-client--conn-silent conn)
        (setf (angelia-client--conn-silent conn) nil)
        (angelia-client--cancel-attempt host)
        (angelia-client--set-link-state host nil)
        (run-hook-with-args 'angelia-client-rejoin-functions host)))
     ((angelia-client--conn-silent conn))
     (probed
      ;; Count the checks, too: time also passes while Emacs reads no input.
      (when (and (>= (cl-incf (angelia-client--conn-checks conn))
                     (min 3 angelia-client-silence-limit))
                 (>= (- now probed) angelia-client-silence-limit))
        (angelia-client--log "host=%s has not answered for %.0f s" host (- now last))
        (setf (angelia-client--conn-silent conn) t)
        (angelia-client--recover host 'silent conn)))
     ((and echo (process-live-p echo) (process-get echo 'angelia-verified)
           (or (> (- now last) angelia-client--idle-check-seconds)
               (let ((asked (angelia-client--conn-asked conn)))
                 (and asked (> (- now asked) 1)))))
      (setf (angelia-client--conn-probed conn) now
            (angelia-client--conn-checks conn) 0)
      (process-send-string echo "\n")))))

;; ---------------------------------------------------------------------------
;; Connect / disconnect.
;;
;; Connecting is a small state machine that never waits, so the same code serves
;; `angelia-client-connect', which drives it from a wait loop, and reconnecting
;; in the background, which drives it from a timer.

(cl-defstruct (angelia-client--attempt
               (:constructor angelia-client--attempt-create))
  "One attempt to connect to HOST.
PHASE is nil, `login' (waiting for ssh to log in), `handshake', `rejoin', and in
the end `done' or `failed'.  INTERACTIVE allows asking the user for a password.
PRIOR is the connection this one replaces; NEW-LOGIN says not to trust its ssh
login.  MASTER is a login started here, OLD-MASTER the one it replaces.  CONN is
the new connection and REPLY the outcome of its latest request.  REJOINED is
non-nil when the server is the one PRIOR was connected to."
  host phase interactive prior new-login master old-master conn reply deadline
  deployed gone rejoined error stepping)

(define-error 'angelia-client--needs-deploy "Remote server file is missing or stale")

(defun angelia-client--no-events-args ()
  "Return the initargs that turn off jsonrpc's events buffer in this Emacs."
  (if (boundp 'jsonrpc-event-hook)      ; new in the jsonrpc of Emacs 30
      '(:events-buffer-config (:size 0))
    '(:events-buffer-scrollback-size 0)))

(defvar jsonrpc--in-process-filter)     ; gone in Emacs 30

(defun angelia-client--filter (filter proc string)
  "Call FILTER, jsonrpc's process filter, with STRING, which came from PROC.
In Emacs 28 and 29 it does nothing while it is running for any connection.  When
eglot handles a message and asks for a remote file meanwhile, the answer would
never be read.  Only calls for the same connection may not overlap."
  (process-put proc 'angelia-input
               (nconc (process-get proc 'angelia-input) (list string)))
  (unless (process-get proc 'angelia-reading)
    (process-put proc 'angelia-reading t)
    (unwind-protect
        (let ((jsonrpc--in-process-filter nil)
              input)
          (while (setq input (process-get proc 'angelia-input))
            (process-put proc 'angelia-input (cdr input))
            (funcall filter proc (car input))))
      (process-put proc 'angelia-reading nil))))

(defun angelia-client--open-conn (host &optional server-id rejoin)
  "Start ssh for the server on HOST and return the connection, unverified.
SERVER-ID and REJOIN are as for `angelia-client--server-command'."
  (let* ((read-process-output-max angelia-client--read-size)
         (process-adaptive-read-buffering nil) ; or each short answer waits
         (stderr-buf (angelia-client--make-stderr-buffer host))
         (cmd (angelia-client--ssh-argv
               host (angelia-client--login-wrap-any
                     host (angelia-client--server-command server-id rejoin))))
         (conn (angelia-client--conn-create
                :host host :stderr-buffer stderr-buf :server-id server-id))
         proc)
    (angelia-client--log "connect: ssh cmd=%S" cmd)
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
    (setf (angelia-client--conn-process conn) proc
          (angelia-client--conn-jsonrpc conn)
          (apply
           #'make-instance
           'jsonrpc-process-connection
           :name (format "angelia<%s>" host)
           :process proc
           :notification-dispatcher
           (lambda (_c method params)
             (angelia-client--receive-notification conn method params))
           :request-dispatcher
           (lambda (_c method _params)
             (angelia-client--log "unexpected server request: %s" method)
             (signal 'jsonrpc-error
                     `((jsonrpc-error-code . -32601)
                       (jsonrpc-error-message
                        . ,(format "Client does not handle %s" method)))))
           :on-shutdown
           (lambda (_c) (angelia-client--on-shutdown host proc))
           ;; We keep our own, clipped log.  jsonrpc's pretty-prints
           ;; every message in full, file contents included.
           (angelia-client--no-events-args)))
    (add-function :around (process-filter proc)
                  (lambda (filter p string)
                    (angelia-client--note-input conn)
                    (angelia-client--filter filter p string)))
    conn))

(defun angelia-client--step (attempt)
  "Advance ATTEMPT without waiting.  Return non-nil when it is over."
  ;; Asking for a password runs timers, which may come back here.
  (unless (angelia-client--attempt-stepping attempt)
    (setf (angelia-client--attempt-stepping attempt) t)
    (unwind-protect
        ;; The current buffer may live on the host itself; starting ssh from
        ;; such a directory would ask the file handler to connect first.
        (let ((default-directory temporary-file-directory))
          (condition-case err
              (pcase (angelia-client--attempt-phase attempt)
                ('nil (angelia-client--step-start attempt))
                ('login (angelia-client--step-login attempt))
                ('handshake (angelia-client--step-handshake attempt))
                ('rejoin (angelia-client--step-rejoin attempt)))
            (error
             (setf (angelia-client--attempt-error attempt) err)
             (angelia-client--abandon attempt)))
          (memq (angelia-client--attempt-phase attempt) '(done failed)))
      (setf (angelia-client--attempt-stepping attempt) nil))))

(defun angelia-client--abandon (attempt)
  "End ATTEMPT without a connection and clean up after it."
  (let ((host (angelia-client--attempt-host attempt))
        (master (angelia-client--attempt-master attempt))
        (old (angelia-client--attempt-old-master attempt)))
    (setf (angelia-client--attempt-phase attempt) 'failed)
    (when-let ((conn (angelia-client--attempt-conn attempt)))
      (angelia-client--close-conn conn))
    (when master
      (angelia-client--close-master master)
      (when (eq master (gethash host angelia-client--masters))
        (if (angelia-client--master-live-p old)
            (puthash host old angelia-client--masters)
          (remhash host angelia-client--masters))))))

(defun angelia-client--set-deadline (attempt seconds)
  "Give the current phase of ATTEMPT SECONDS to finish."
  (setf (angelia-client--attempt-deadline attempt) (+ (float-time) seconds)))

(defun angelia-client--check-deadline (attempt what)
  "Signal when the time for WHAT, the current phase of ATTEMPT, is over."
  (when (> (float-time) (angelia-client--attempt-deadline attempt))
    (signal 'angelia-client-timeout
            (list (format "%s: timed out %s" (angelia-client--attempt-host attempt)
                          what)))))

(defun angelia-client--step-start (attempt)
  "Begin ATTEMPT: log in, or use a login that already exists."
  (let* ((host (angelia-client--attempt-host attempt))
         (master (gethash host angelia-client--masters)))
    (cond
     ((not angelia-client-share-ssh)
      (angelia-client--forget-master host)
      (angelia-client--step-launch attempt))
     ((and (angelia-client--master-live-p master)
           ;; A login of the user's own may be as dead as our connection was.
           (or (null (angelia-client--attempt-prior attempt))
               (angelia-client--master-process master))
           (not (angelia-client--attempt-new-login attempt)))
      (angelia-client--step-launch attempt))
     ((and (null (angelia-client--attempt-prior attempt))
           (angelia-client--user-master-p host))
      (angelia-client--log "connect: using the shared login of the ssh config")
      (puthash host (angelia-client--master-create :host host) angelia-client--masters)
      (angelia-client--step-launch attempt))
     (t
      (setf (angelia-client--attempt-old-master attempt) master
            (angelia-client--attempt-master attempt) (angelia-client--start-master host)
            (angelia-client--attempt-phase attempt) 'login)
      (angelia-client--set-deadline attempt 30)))))

(defun angelia-client--step-login (attempt)
  "Go on once ssh is logged in for ATTEMPT."
  (let* ((master (angelia-client--attempt-master attempt))
         (host (angelia-client--attempt-host attempt)))
    (cond
     ((angelia-client--master-ready-p master)
      (puthash host master angelia-client--masters)
      (angelia-client--step-launch attempt))
     ((not (process-live-p (angelia-client--master-process master)))
      (signal 'angelia-client-deploy-error
              (list (format "ssh could not log in to %s: %s" host
                            (string-trim (angelia-client--master-output master)))
                    :host host)))
     ((angelia-client--master-prompt master)
      (unless (angelia-client--attempt-interactive attempt)
        (signal 'angelia-client-login-needed (list host)))
      (angelia-client--answer-prompt master)
      (angelia-client--set-deadline attempt 30))
     (t (angelia-client--check-deadline attempt "logging in")))))

(defun angelia-client--step-launch (attempt)
  "Start the server for ATTEMPT, or rejoin the one it was connected to."
  (let* ((prior (angelia-client--attempt-prior attempt))
         (old-id (and prior
                      (not (angelia-client--attempt-gone attempt))
                      (angelia-client--conn-server-id prior)))
         (id (or old-id
                 (and angelia-client-persistent-server
                      (angelia-client--new-server-id))))
         (conn (angelia-client--open-conn (angelia-client--attempt-host attempt)
                                          id (and old-id t))))
    (setf (angelia-client--attempt-conn attempt) conn
          (angelia-client--attempt-rejoined attempt) (and old-id t)
          (angelia-client--attempt-phase attempt) 'handshake)
    (angelia-client--attempt-request attempt 'server/version nil)))

(defun angelia-client--new-server-id ()
  "Return a name for a detached server that no other Emacs uses."
  (substring (secure-hash 'sha256 (format "%s %s %s %s" (emacs-pid) (system-name)
                                          (float-time) (random)))
             0 16))

(defun angelia-client--attempt-request (attempt method params)
  "Send METHOD with PARAMS for ATTEMPT; its reply slot gets (ok . RESULT)."
  (setf (angelia-client--attempt-reply attempt) nil)
  (angelia-client--set-deadline attempt 30)
  (jsonrpc-async-request
   (angelia-client--conn-jsonrpc (angelia-client--attempt-conn attempt))
   method (or params (make-hash-table))
   :timeout nil
   :success-fn (lambda (r) (setf (angelia-client--attempt-reply attempt) (cons 'ok r)))
   :error-fn (lambda (e) (setf (angelia-client--attempt-reply attempt) (cons 'error e)))))

(defun angelia-client--redeploy (attempt force)
  "Upload the server for ATTEMPT, once, and start over.
FORCE is as for `angelia-client-deploy'."
  (when (angelia-client--attempt-deployed attempt)
    (signal 'angelia-client-version-mismatch
            (list :host (angelia-client--attempt-host attempt)
                  :expected angelia-client--server-sha1)))
  (setf (angelia-client--attempt-deployed attempt) t)
  (angelia-client--close-conn (angelia-client--attempt-conn attempt))
  (angelia-client-deploy (angelia-client--attempt-host attempt) force)
  (angelia-client--step-launch attempt))

(defun angelia-client--step-handshake (attempt)
  "Check who answered ATTEMPT."
  (let* ((host (angelia-client--attempt-host attempt))
         (conn (angelia-client--attempt-conn attempt))
         (proc (angelia-client--conn-process conn))
         (reply (angelia-client--attempt-reply attempt)))
    (pcase (car reply)
      ('ok
       (let* ((resp (cdr reply))
              (sha (plist-get resp :sha1)))
         (tempus-log-since (format "client handshake server/version on %s" host)
                           (angelia-client--conn-started conn))
         (angelia-client--log "handshake: remote-sha=%s embedded-sha=%s"
                              sha angelia-client--server-sha1)
         (cond
          ((and (not (equal sha angelia-client--server-sha1))
                (angelia-client--attempt-rejoined attempt))
           ;; A detached server from before this client was updated.
           (setf (angelia-client--attempt-gone attempt) t)
           (angelia-client--close-conn conn)
           (angelia-client--step-launch attempt))
          ((not (equal sha angelia-client--server-sha1))
           (angelia-client--redeploy attempt 'force))
          (t
           (angelia-client--remember-shell host (plist-get resp :shell))
           (puthash host resp angelia-client--host-info)
           (if (angelia-client--attempt-rejoined attempt)
               (angelia-client--start-rejoin attempt)
             (setf (angelia-client--attempt-phase attempt) 'done))))))
      ('error
       (if (process-live-p proc)
           (signal 'angelia-client-deploy-error
                   (list (format "%s: handshake failed: %S" host (cdr reply))))
         (angelia-client--launch-failed attempt (process-exit-status proc))))
      (_ (if (process-live-p proc)
             (angelia-client--check-deadline attempt "starting the server")
           (angelia-client--launch-failed attempt (process-exit-status proc)))))))

(defun angelia-client--launch-failed (attempt status)
  "Continue ATTEMPT after its ssh ended early with STATUS, or signal why it did."
  (let ((host (angelia-client--attempt-host attempt)))
    (pcase status
      (97 (angelia-client--redeploy attempt nil))
      (98 (angelia-client--log "connect: detached server on %s is gone" host)
          (setf (angelia-client--attempt-gone attempt) t)
          (angelia-client--step-launch attempt))
      (96 (signal 'angelia-client-deploy-error
                  (list "Cannot run emacs on remote host" :host host :exit status)))
      (_
       (accept-process-output nil 0.05)  ; stderr has its own pipe
       (signal 'angelia-client-deploy-error
               (list "Could not start the remote server" :host host :exit status
                     :stderr (with-current-buffer
                                 (angelia-client--conn-stderr-buffer
                                  (angelia-client--attempt-conn attempt))
                               (string-trim
                                (buffer-substring-no-properties
                                 (max (point-min) (- (point-max) 400))
                                 (point-max))))))))))

(defun angelia-client--start-rejoin (attempt)
  "Take over the sessions of the connection ATTEMPT replaces.
The server sends again what we have not received, and ends the sessions we do
not know: requests that were under way when the link failed opened those."
  ;; Sessions are registered from deferred calls; let those that are due run.
  (angelia-client--drain)
  (let* ((prior (angelia-client--attempt-prior attempt))
         (conn (angelia-client--attempt-conn attempt))
         (params (make-hash-table :test #'equal)))
    (setf (angelia-client--conn-sessions conn) (angelia-client--conn-sessions prior)
          (angelia-client--conn-pending-events conn)
          (angelia-client--conn-pending-events prior)
          (angelia-client--conn-busy-sessions conn)
          (angelia-client--conn-busy-sessions prior)
          (angelia-client--conn-closed-sessions conn)
          (angelia-client--conn-closed-sessions prior)
          (angelia-client--conn-seq conn) (angelia-client--conn-seq prior)
          (angelia-client--conn-acked conn) (angelia-client--conn-seq prior))
    (puthash "seq" (angelia-client--conn-seq conn) params)
    (puthash "sessions"
             (vconcat (hash-table-keys (angelia-client--conn-sessions conn))
                      (hash-table-keys (angelia-client--conn-pending-events conn)))
             params)
    (setf (angelia-client--attempt-phase attempt) 'rejoin)
    (angelia-client--attempt-request attempt 'server/rejoin params)))

(defun angelia-client--step-rejoin (attempt)
  "Finish ATTEMPT once the server has accepted us again."
  (pcase (car (angelia-client--attempt-reply attempt))
    ('ok (setf (angelia-client--attempt-phase attempt) 'done))
    ('nil (unless (process-live-p (angelia-client--conn-process
                                   (angelia-client--attempt-conn attempt)))
            (signal 'angelia-client-connection-lost (list "lost while rejoining")))
          (angelia-client--check-deadline attempt "rejoining the server"))
    (_ (signal 'angelia-client-deploy-error
               (list (format "rejoin failed: %S"
                             (cdr (angelia-client--attempt-reply attempt))))))))

(defun angelia-client--install (attempt)
  "Make the connection of the finished ATTEMPT the one its host uses."
  (let* ((host (angelia-client--attempt-host attempt))
         (conn (angelia-client--attempt-conn attempt))
         (prior (angelia-client--attempt-prior attempt))
         (old (gethash host angelia-client--connections))
         (rejoined (angelia-client--attempt-rejoined attempt)))
    ;; First, so that closing OLD below is recognized as stale.
    (puthash host conn angelia-client--connections)
    (setf (angelia-client--conn-installed conn) t)
    (when old
      (when (fboundp 'angelia-client-lsp--cleanup-host)
        (angelia-client-lsp--cleanup-host host))
      (angelia-client--close-conn old))
    (when (angelia-client--attempt-master attempt)
      (angelia-client--close-master (angelia-client--attempt-old-master attempt)))
    (angelia-client--note-change)
    (angelia-client--set-link-state host nil)
    (angelia-client--start-echo conn)
    (angelia-client--schedule-health)
    (angelia-client--log "connect: ok host=%s%s" host
                         (if rejoined " (rejoined the running server)" ""))
    (dolist (n (nreverse (angelia-client--conn-early conn)))
      (angelia-client--defer #'angelia-client--dispatch-notification
                             host (car n) (cdr n)))
    (setf (angelia-client--conn-early conn) nil)
    (when (and prior (not rejoined))
      (angelia-client--end-lost-sessions prior))
    (when rejoined (run-hook-with-args 'angelia-client-rejoin-functions host))
    ;; Let dependents (e.g. file-notify watch re-registration) react to a fresh
    ;; server.  One that we rejoined still has everything.  This variable is a
    ;; public extension point, so errors are contained per function: a broken
    ;; hook neither fails the healthy connection nor skips the other hooks.
    (unless rejoined
      (run-hook-wrapped
       'angelia-client-after-connect-functions
       (lambda (fn)
         (condition-case hook-err
             (funcall fn host)
           (error (angelia-client--log-error "after-connect hook" hook-err)))
         nil)))
    conn))

(defun angelia-client--end-lost-sessions (conn)
  "Report the end of the processes that ended with the server behind CONN.
Watches ignore this event; they are opened again on the new server."
  (dolist (entry (hash-table-values (angelia-client--conn-sessions conn)))
    (when-let ((on-event (plist-get entry :on-event)))
      (angelia-client--defer
       on-event "exit"
       (list :kind "exit" :code nil :signal "HUP" :event "connection lost\n"))))
  (clrhash (angelia-client--conn-sessions conn)))

(defun angelia-client-connect (host)
  "Connect to HOST (an `ssh' destination string).  Returns the connection.
Idempotent: a connection that works is returned unchanged.  Costs one ssh
login when the server file on HOST is current; otherwise the file is uploaded
first.  ssh may ask for a password.  Verifies that the server's SHA1 matches the
bundled client copy and signals `angelia-client-version-mismatch' if it still
differs after a fresh upload; signals other errors on transport / handshake
failure.  Takes over from reconnecting in the background."
  (interactive (list (read-string "Host: " "localhost")))
  (or (angelia-client--existing-live-connection host)
      (let* ((link (gethash host angelia-client--links))
             (attempt (angelia-client--attempt-create
                       :host host
                       :interactive (not noninteractive)
                       :prior (or (and link (angelia-client--link-prior link))
                                  (gethash host angelia-client--connections))
                       :new-login (and link (eq (angelia-client--link-state link)
                                                'silent))))
             finished)
        (when angelia-client--exiting
          (signal 'angelia-client-not-connected (list :host host :reason "exiting")))
        (when (gethash host angelia-client--connecting)
          (signal 'angelia-client-not-connected
                  (list :host host :reason "connect in progress")))
        (angelia-client--log "connect: starting host=%s" host)
        (angelia-client--cancel-attempt host)
        (puthash host t angelia-client--connecting)
        (unwind-protect
            ;; Every phase has a deadline of its own.
            (while (not (setq finished
                              (angelia-client--wait-until
                               (lambda () (angelia-client--step attempt)) 60 nil))))
          (remhash host angelia-client--connecting)
          (unless finished (angelia-client--abandon attempt)) ; C-g
          (unless (and finished
                       (eq (angelia-client--attempt-phase attempt) 'done))
            ;; We took over from the background, so hand back to it.
            (when (and link (memq (angelia-client--link-state link)
                                  '(silent reconnecting))
                       (eq link (gethash host angelia-client--links)))
              (angelia-client--schedule-attempt
               host angelia-client-reconnect-base-delay))))
        (when (eq (angelia-client--attempt-phase attempt) 'failed)
          (let ((err (angelia-client--attempt-error attempt)))
            (angelia-client--log-error "connect" err)
            (signal (car err) (cdr err))))
        (angelia-client--install attempt))))

(defun angelia-client-disconnect (host)
  "Tear down the live connection to HOST, if any, and stop reconnecting to it.
Also ends a server that would outlive the connection."
  (interactive (list (angelia-client--read-host "Disconnect host: ")))
  (angelia-client--cancel-attempt host)
  (let ((conn (gethash host angelia-client--connections)))
    (puthash host t angelia-client--disconnecting)
    (unwind-protect
        (when conn
          (angelia-client--log "disconnect: host=%s" host)
          (angelia-client--shut-down-server conn)
          (condition-case err
              (jsonrpc-shutdown (angelia-client--conn-jsonrpc conn))
            (error (angelia-client--log-error "disconnect/jsonrpc-shutdown" err)))
          (angelia-client--close-conn conn)
          (remhash host angelia-client--connections))
      ;; While there is trouble with the host, they belong to the lost connection.
      (let* ((link (gethash host angelia-client--links))
             (last (or conn (and link (angelia-client--link-prior link)))))
        (when last (angelia-client--end-lost-sessions last)))
      (angelia-client--forget-master host)
      (remhash host angelia-client--disconnecting)
      ;; Not through `--set-link-state', which would say the host is back.
      (remhash host angelia-client--links)
      (force-mode-line-update t))))

(defun angelia-client--shut-down-server (conn)
  "Ask the detached server behind CONN, if it is one, to end now."
  (when (and (angelia-client--conn-server-id conn)
             (angelia-client--conn-usable-p conn))
    (ignore-errors (angelia-client--request conn 'server/shutdown nil 1))))

(defun angelia-client--shut-down-servers ()
  "End the detached servers of this Emacs, which is exiting."
  (mapc #'angelia-client--shut-down-server
        (hash-table-values angelia-client--connections)))

;; After the functions that still need the server, such as releasing locks.
(add-hook 'angelia-client-before-exit-functions
          #'angelia-client--shut-down-servers 90)

(defun angelia-client-reconnect (host)
  "Connect to HOST again, now.
When its connection was lost or does not answer, this is the attempt that
otherwise runs in the background, except that ssh may ask for a password.  A
connection that works is closed and replaced by a fresh one."
  (interactive (list (angelia-client--read-host "Reconnect host: ")))
  (when (angelia-client--existing-live-connection host)
    (angelia-client-disconnect host))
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
  "Return the live connection for HOST or signal that there is none."
  (or (angelia-client--existing-live-connection host)
      (if (gethash host angelia-client--links)
          (angelia-client--signal-unreachable host)
        (signal 'angelia-client-not-connected (list :host host)))))

;; ---------------------------------------------------------------------------
;; Receiving.

(defconst angelia-client--ack-bytes (* 256 1024)
  "Bytes of event data after which a detached server is told they arrived.
It sends at most a few MB ahead, so this must not wait for the next timer.")

(defun angelia-client--receive-notification (conn method params)
  "Queue the notification METHOD with PARAMS that arrived over CONN.
Events of a detached server are numbered.  Those we have seen already come again
after a reconnect and are dropped."
  (let ((seq (and (listp params) (plist-get params :seq))))
    (unless (and seq (<= seq (angelia-client--conn-seq conn)))
      (when seq
        (setf (angelia-client--conn-seq conn) seq)
        (when (> (cl-incf (angelia-client--conn-unacked-bytes conn)
                          (+ 200 (length (plist-get params :data))))
                 angelia-client--ack-bytes)
          (angelia-client--ack conn)))
      (if (angelia-client--conn-installed conn)
          (angelia-client--defer #'angelia-client--dispatch-notification
                                 (angelia-client--conn-host conn) method params)
        (push (cons method params) (angelia-client--conn-early conn))))))

(defun angelia-client--ack (conn)
  "Tell the detached server behind CONN which events have arrived.
It keeps events until then, to send them again if the link fails."
  (let ((seq (angelia-client--conn-seq conn))
        (p (make-hash-table :test #'equal)))
    (setf (angelia-client--conn-acked conn) seq
          (angelia-client--conn-unacked-bytes conn) 0
          (angelia-client--conn-told conn) (float-time))
    (puthash "seq" seq p)
    (jsonrpc-notify (angelia-client--conn-jsonrpc conn) 'session/ack p)))

(defun angelia-client--maybe-ack (conn)
  "Confirm what arrived over CONN, or else show once a minute that we are here.
A detached server ends when it does not hear from its client for long."
  (when (and (angelia-client--conn-server-id conn)
             (angelia-client--conn-usable-p conn)
             (or (> (angelia-client--conn-seq conn) (angelia-client--conn-acked conn))
                 (> (- (float-time) (angelia-client--conn-told conn)) 60)))
    (angelia-client--ack conn)))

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
  (let* ((link (gethash host angelia-client--links))
         ;; What arrived before the link was lost still counts.
         (conn (or (gethash host angelia-client--connections)
                   (and link (angelia-client--link-prior link))))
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

(defun angelia-client--follow (conn)
  "Return the connection on which the sessions of the lost CONN go on, or nil.
Waits for the host as any other request does."
  (when (and angelia-client-auto-reconnect (not angelia-client--exiting))
    (let* ((host (angelia-client--conn-host conn))
           (new (ignore-errors (angelia-client--ready host)
                               (angelia-client-connection host)))
           (id (angelia-client--conn-server-id conn)))
      (and new
           (or (eq new conn)            ; was only silent for a while
               (and id (equal id (angelia-client--conn-server-id new))))
           new))))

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

(defun angelia-client--await-session (conn pred timeout what
                                           &optional on-timeout no-follow)
  "Wait until PRED holds for a stream on CONN; signal if it cannot any more.
WHAT names the operation in errors.  After TIMEOUT seconds ON-TIMEOUT is called
and `angelia-client-timeout' signalled.  When the connection is lost, go on if the
host comes back soon and its server kept running, unless NO-FOLLOW; otherwise
report it at once, because the events will never come."
  (let ((deadline (+ (float-time) timeout))
        done)
    (while (not done)
      (unless (angelia-client--conn-asked conn)
        (setf (angelia-client--conn-asked conn) (float-time)))
      (unless (angelia-client--wait-until
               (lambda () (or (funcall pred) (not (angelia-client--conn-usable-p conn))))
               (- deadline (float-time)) (angelia-client--conn-process conn))
        (when on-timeout (funcall on-timeout))
        (signal 'angelia-client-timeout (list (concat what ": timed out"))))
      (or (setq done (funcall pred))
          (setq conn (and (not no-follow) (angelia-client--follow conn)))
          (signal 'angelia-client-connection-lost
                  (list (concat what ": connection lost")))))))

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

(defvar angelia-client--read-only nil
  "Non-nil while requests are made for a command that changes no files.")

(defun angelia-client--note-change ()
  "Record that remote files may have changed, which invalidates cached answers."
  (cl-incf angelia-client--generation))

(defun angelia-client--send (conn method params success-fn error-fn)
  "Send METHOD with PARAMS over CONN, for SUCCESS-FN or ERROR-FN to get the reply.
Signal `angelia-client-connection-lost' if the connection is gone."
  (condition-case err
      (jsonrpc-async-request (angelia-client--conn-jsonrpc conn) method params
                             :timeout nil
                             :success-fn success-fn :error-fn error-fn)
    (error
     (if (process-live-p (angelia-client--conn-process conn))
         (signal (car err) (cdr err))
       (signal 'angelia-client-connection-lost
               (list (format "%s: connection to %s lost"
                             method (angelia-client--conn-host conn))))))))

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
         (mutates (not (or angelia-client--read-only
                           (memq (if (stringp method) (intern method) method)
                                 angelia-client--idempotent-methods))))
         (state nil) (value nil))
    (when mutates (angelia-client--note-change))
    (unless (angelia-client--conn-asked conn)
      (setf (angelia-client--conn-asked conn) (float-time)))
    (angelia-client--send
     conn method params
     (lambda (result) (setq value result state 'ok))
     (lambda (err) (setq value err state 'error)))
    (angelia-client--wait-until
     (lambda () (or state (not (angelia-client--conn-usable-p conn))))
     (or timeout 30) proc)
    (when mutates (angelia-client--note-change))
    (cond
     ((eq state 'ok) value)
     ((not (process-live-p proc))
      (signal 'angelia-client-connection-lost
              (list (format "%s: connection to %s lost"
                            method (angelia-client--conn-host conn)))))
     ((and (null state) (angelia-client--conn-silent conn))
      (signal 'angelia-client-connection-lost
              (list (format "%s: %s stopped answering"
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
    server/path-index server/outcome
    file/read file/exists file/directory-p file/attributes file/stat
    file/list-dir file/list-dir-attrs file/completions file/fs-info
    file/symlink-target file/writable-p file/executable-p file/locked-p
    file/search file/watch proc/list-persisted)
  "Methods that may simply be sent again when the link died meanwhile.
The request can have EXECUTED on the server even though its response never
arrived, so these are side-effect-free reads, or session openers, whose session
died with the old server anyway.  For methods that change something, see
`angelia-client--once-methods'.")

(defconst angelia-client--once-methods
  '(file/write file/write-finish file/mkdir file/delete file/delete-directory
    file/copy file/rename file/symlink file/set-modes file/set-times
    file/lock file/unlock proc/kill-persisted)
  "Methods that change something, and are sent with a key.
The server carries out a request with the same key only once and then repeats its
reply, so these can be sent again, too; see `angelia-server--run'.")

(defvar angelia-client--answered-keys (make-hash-table :test #'equal)
  "Map HOST to keys the server need not remember any longer.
Not those of requests sent twice: the first one may still arrive.")

(defun angelia-client--new-key ()
  "Return a key for a request that must not run twice."
  (substring (secure-hash 'sha256 (format "%s %s %s %s" (emacs-pid) (system-name)
                                          (float-time) (random)))
             0 24))

(defun angelia-client--add-key (host params)
  "Return a copy of PARAMS, for a request to HOST, that carries a key."
  (let ((params (if (hash-table-p params) (copy-hash-table params)
                  (make-hash-table :test #'equal))))
    (unless (gethash "once" params)
      (puthash "once" (angelia-client--new-key) params))
    (when-let ((answered (gethash host angelia-client--answered-keys)))
      (puthash "forget" (vconcat answered) params)
      (remhash host angelia-client--answered-keys))
    params))

(defun angelia-client-call (host method &optional params timeout)
  "Synchronously call METHOD on HOST with PARAMS.  Returns the result.
TIMEOUT is seconds (default 30).  Connects first when HOST is not connected.
While a lost connection is being restored this waits
`angelia-client-recovery-wait' seconds at most, and then signals
`angelia-client-unreachable' without having sent anything.

A request that was under way when the link died may have run on the server.  It is
sent again if it is in `angelia-client--idempotent-methods', or in
`angelia-client--once-methods', of which the server runs no request twice.  For
others the error is signalled, and so are errors reported by the server."
  (let* ((name (if (stringp method) (intern method) method))
         (once (memq name angelia-client--once-methods)))
    (when angelia-client-auto-reconnect
      (angelia-client--ready host))
    (when once (setq params (angelia-client--add-key host params)))
    (condition-case err
        (prog1 (angelia-client--call-once host method params timeout)
          (when once
            (push (gethash "once" params)
                  (gethash host angelia-client--answered-keys))))
      (error
       (when (or (not angelia-client-auto-reconnect)
                 angelia-client--exiting
                 (angelia-client--existing-live-connection host))
         (when (and once (eq (car err) 'jsonrpc-error))
           (push (gethash "once" params)
                 (gethash host angelia-client--answered-keys)))
         (signal (car err) (cdr err)))
       (angelia-client--log "call %s on %s: connection down (%s)"
                            method host (error-message-string err))
       (unless (or once (memq name angelia-client--idempotent-methods))
         (angelia-client--log "call %s on %s: may have run, not sent again"
                              method host)
         (signal (car err) (cdr err)))
       (condition-case err
           (angelia-client--ready host)
         (error
          (if once
              (signal (car err)
                      (list (format "%s; %s may or may not have been carried out"
                                    (cadr err) method)))
            (signal (car err) (cdr err)))))
       (angelia-client--log "call %s on %s: sending again" method host)
       (angelia-client--call-once host method params timeout)))))

(defun angelia-client--call-again (host fn)
  "Return what FN returns, calling it twice if the link to HOST dies meanwhile.
FN must not change anything."
  (condition-case err
      (funcall fn)
    (angelia-client-connection-lost
     (when (or (not angelia-client-auto-reconnect)
               angelia-client--exiting
               (angelia-client--existing-live-connection host))
       (signal (car err) (cdr err)))
     (angelia-client--ready host)
     (funcall fn))))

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
    (message "angelia@%s emacs=%s pid=%s uptime=%dms sha1=%s host=%s persistent=%s"
             host
             (plist-get info :emacs_version)
             (plist-get info :pid)
             (plist-get info :uptime_ms)
             (substring (plist-get info :sha1) 0 8)
             (plist-get info :hostname)
             (if (eq t (plist-get info :persistent)) "yes" "no"))))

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
(require 'angelia-client-pipe)

;;; angelia-client.el ends here
