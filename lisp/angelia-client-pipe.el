;;; -*- lexical-binding: t; -*-
;;; angelia-client-pipe.el --- Remote processes that outlive a lost link

;; With `angelia-client-persistent-server', programs that other packages start with
;; `make-process', language servers above all, run as children of the detached
;; server.  What the package gets is a local process that stands for the remote one
;; and stays when the link is lost:
;;
;; - Its input is copied back to us through its stderr.  Each piece is kept, with
;;   its offset in the stream, until the server has confirmed it, and sent again on
;;   a new connection.  The server skips what it has already.
;; - Output comes as session events, which the server keeps in the same way, and
;;   goes straight to the filter.
;; - When the remote program ends, the local process is made to end in the same
;;   way, so its status is right and Emacs runs its sentinel.
;;
;; When a language client asks something while the link is down, it gets an error
;; for an answer at once.  Otherwise Emacs would wait for the reply.  Everything
;; else it says, such as what was edited, is delivered later.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client)

(cl-defstruct (angelia-client--pipe
               (:constructor angelia-client--pipe-create))
  "State of a local process PROC that stands for SESSION on HOST.
QUEUE has the input (OFFSET . BYTES) that is not confirmed, oldest first; END is
the offset behind it.  SENT is the offset up to which it went out on SENT-CONN.
EOF is non-nil once the input is over, and `sent' when the server was told.
OUTPUT has what the filter has not got yet, and at the end the exit event.
STATUS-FILE tells the local process how to end, once READY says that it listens.
TYPED and SAID follow the messages in the two streams; see `--split-messages'."
  proc host session stderr
  queue (end 0) (sent 0) sent-conn eof
  output partial status-file ready ended
  (typed (list 0)) (said (list 0)))

(defconst angelia-client--pipe-limit (* 16 1024 1024)
  "Bytes of input kept for a remote process while its host is away.
A process that gets more is given up.")

(defconst angelia-client--pipe-script
  ;; The first byte on stderr says that the trap is set.  Copying runs in the
  ;; background, because a shell runs a trap only between commands or in `wait'.
  "exec 3<&0
trap 'read s <\"$1\"; rm -f \"$1\"; kill $c $w; case $s in [A-Z]*) trap - USR1; kill -$s $$;; esac; exit $s' USR1
w=
cat <&3 >&2 3<&- &
c=$!
printf r >&2
exec 2>/dev/null 3<&-
while kill -0 $PPID; do wait $c; sleep 5 >/dev/null & w=$!; wait $w; done"
  "What the local process runs; $1 is its status file.")

(defun angelia-client--detached-conn (host)
  "Return the connection to HOST if its server outlives a lost link, else nil."
  (let ((conn (or (angelia-client--existing-live-connection host)
                  (and angelia-client-persistent-server
                       (angelia-client--ready host)))))
    (and conn (angelia-client--conn-server-id conn) conn)))

(defun angelia-client--make-detached-process (conn command dir args)
  "Run COMMAND, a list, in DIR under the detached server behind CONN.
Return a local process that stands for it, made with ARGS, a `make-process' plist."
  (let* ((host (angelia-client--conn-host conn))
         (default-directory temporary-file-directory)
         ;; Or Emacs waits before it reads what was typed.
         (process-adaptive-read-buffering nil)
         (args (copy-sequence args))
         (pipe (angelia-client--pipe-create
                :host host :stderr (plist-get args :stderr)
                :status-file (make-temp-file
                              (expand-file-name "angelia-" temporary-file-directory))))
         (typed (make-pipe-process
                 :name (format "%s input" (plist-get args :name))
                 :noquery t :coding 'binary :buffer nil
                 :filter (lambda (_p bytes) (angelia-client--pipe-input pipe bytes))
                 :sentinel (lambda (_p _event)
                             ;; Emacs may learn of the process's end after this.
                             (run-at-time 0.05 nil #'angelia-client--pipe-closed pipe))))
         (params (make-hash-table :test #'equal))
         result)
    (setq args (plist-put args :file-handler nil)
          args (plist-put args :connection-type 'pipe)
          args (plist-put args :stderr typed)
          args (plist-put args :command
                          (list "/bin/sh" "-c" angelia-client--pipe-script "angelia"
                                (angelia-client--pipe-status-file pipe))))
    (puthash "argv" (vconcat command) params)
    (when dir (puthash "cwd" dir params))
    (condition-case err
        (setq result (angelia-client--request conn 'proc/exec params))
      ((error quit)
       (set-process-sentinel typed #'ignore)
       (delete-process typed)
       (ignore-errors (delete-file (angelia-client--pipe-status-file pipe)))
       (signal (car err) (cdr err))))
    (setf (angelia-client--pipe-session pipe) (plist-get result :session)
          (angelia-client--pipe-proc pipe) (apply #'make-process args))
    (let ((proc (angelia-client--pipe-proc pipe)))
      (process-put proc 'angelia-pipe pipe)
      (process-put proc 'angelia-host host)
      (process-put proc 'remote-pid (plist-get result :pid))
      (process-put proc 'remote-command command)
      ;; Deferred: callers set the filter and sentinel after this returns.
      (angelia-client--defer
       #'angelia-client-register-session conn (angelia-client--pipe-session pipe)
       (lambda (kind p)
         (pcase kind
           ("stdout"
            (angelia-client--pipe-receive
             pipe (base64-decode-string (plist-get p :data))))
           ("stderr"
            (angelia-client--pipe-stderr-output
             pipe (base64-decode-string (plist-get p :data))))
           ("exit" (angelia-client--pipe-receive pipe p))))
       #'ignore)
      (angelia-client--log "process: host=%s session=%s command=%S" host
                           (angelia-client--pipe-session pipe) command)
      proc)))

;; ---------------------------------------------------------------------------
;; Input.

(defun angelia-client--pipe-input (pipe bytes)
  "Handle BYTES, which Emacs sent to the local process of PIPE."
  (unless (angelia-client--pipe-ready pipe)
    (setf (angelia-client--pipe-ready pipe) t)
    (setq bytes (substring bytes 1))
    (when (angelia-client--pipe-ended pipe)
      (angelia-client--pipe-finish pipe)))
  (unless (or (equal bytes "") (angelia-client--pipe-ended pipe))
    (let ((messages (angelia-client--split-messages
                     (angelia-client--pipe-typed pipe) bytes)))
      (if (angelia-client--existing-live-connection (angelia-client--pipe-host pipe))
          (angelia-client--pipe-enqueue pipe bytes)
        (dolist (m messages)
          (unless (angelia-client--pipe-refuse pipe (cdr m))
            (angelia-client--pipe-enqueue pipe (car m))))
        (when (> (- (angelia-client--pipe-end pipe)
                    (or (caar (angelia-client--pipe-queue pipe)) 0))
                 angelia-client--pipe-limit)
          (angelia-client--log "process: too much input kept for session=%s"
                               (angelia-client--pipe-session pipe))
          (angelia-client--pipe-receive
           pipe (list :signal "HUP" :event "connection lost\n"))))
      (angelia-client--pipe-flush pipe))))

(defun angelia-client--pipe-enqueue (pipe bytes)
  "Add BYTES to the input of PIPE."
  (setf (angelia-client--pipe-queue pipe)
        (nconc (angelia-client--pipe-queue pipe)
               (list (cons (angelia-client--pipe-end pipe) bytes))))
  (cl-incf (angelia-client--pipe-end pipe) (length bytes)))

(defun angelia-client--pipe-flush (pipe)
  "Send the input of PIPE that its host does not have, if that is there."
  (when-let ((conn (and (not (angelia-client--pipe-ended pipe))
                        (angelia-client--existing-live-connection
                         (angelia-client--pipe-host pipe)))))
    (unless (eq conn (angelia-client--pipe-sent-conn pipe))
      (setf (angelia-client--pipe-sent-conn pipe) conn
            (angelia-client--pipe-sent pipe)
            (or (caar (angelia-client--pipe-queue pipe))
                (angelia-client--pipe-end pipe)))
      (when (angelia-client--pipe-eof pipe)
        (setf (angelia-client--pipe-eof pipe) t)))
    (condition-case err
        (progn
          (dolist (piece (angelia-client--pipe-queue pipe))
            (when (>= (car piece) (angelia-client--pipe-sent pipe))
              ;; First: sending may wait, and come back here.
              (setf (angelia-client--pipe-sent pipe)
                    (+ (car piece) (length (cdr piece))))
              (angelia-client--pipe-send pipe conn (car piece) (cdr piece))))
          (when (eq t (angelia-client--pipe-eof pipe))
            (setf (angelia-client--pipe-eof pipe) 'sent)
            (angelia-client--pipe-send pipe conn (angelia-client--pipe-end pipe) nil)))
      ;; The link has just died.  The next connection gets it all again.
      (angelia-client-connection-lost
       (angelia-client--log-error "process input" err)))))

(defun angelia-client--pipe-send (pipe conn offset bytes)
  "Send BYTES, which belong at OFFSET, over CONN; nil means end of file."
  (let ((p (make-hash-table :test #'equal)))
    (puthash "session" (angelia-client--pipe-session pipe) p)
    (puthash "at" offset p)
    (if bytes
        (puthash "data" (base64-encode-string bytes t) p)
      (puthash "eof" t p))
    ;; An answer is due, so check the link if none comes.
    (unless (angelia-client--conn-asked conn)
      (setf (angelia-client--conn-asked conn) (float-time)))
    (angelia-client--send
     conn 'proc/exec-stdin p
     (lambda (reply)
       (let ((have (plist-get reply :accepted)))
         (while (and (angelia-client--pipe-queue pipe)
                     (let ((piece (car (angelia-client--pipe-queue pipe))))
                       (<= (+ (car piece) (length (cdr piece))) have)))
           (pop (angelia-client--pipe-queue pipe)))))
     #'ignore)))

(defun angelia-client--pipe-closed (pipe)
  "Find out why the local process of PIPE has closed its input."
  (cond
   ((process-live-p (angelia-client--pipe-proc pipe))
    (unless (or (angelia-client--pipe-eof pipe) (angelia-client--pipe-ended pipe))
      (setf (angelia-client--pipe-eof pipe) t)
      (angelia-client--pipe-flush pipe))
    ;; Nothing will tell us when somebody kills it now.
    (run-at-time 1 nil #'angelia-client--pipe-closed pipe))
   (t
    (ignore-errors (delete-file (angelia-client--pipe-status-file pipe)))
    (unless (angelia-client--pipe-ended pipe)
      (setf (angelia-client--pipe-ended pipe) t)
      (angelia-client--pipe-kill pipe)))))

(defun angelia-client--pipe-kill (pipe)
  "End the remote process of PIPE, or see to it that it ends with the outage."
  (let* ((host (angelia-client--pipe-host pipe))
         (session (angelia-client--pipe-session pipe))
         (conn (angelia-client--existing-live-connection host))
         (link (gethash host angelia-client--links))
         (p (make-hash-table :test #'equal)))
    ;; A server we return to ends the sessions that we no longer know.
    (dolist (c (delq nil (list (gethash host angelia-client--connections)
                               (and link (angelia-client--link-prior link)))))
      (angelia-client-deregister-session c session))
    (when conn
      (puthash "session" session p)
      (ignore-errors
        (angelia-client--send conn 'session/close p #'ignore #'ignore)))))

;; ---------------------------------------------------------------------------
;; Output.

(defun angelia-client--pipe-receive (pipe item)
  "Queue ITEM, output bytes or the exit event, for the filter of PIPE.
The filter may itself wait for more output, so it does not run from here, where
later events of the session would have to wait for it."
  (setf (angelia-client--pipe-output pipe)
        (nconc (angelia-client--pipe-output pipe) (list item)))
  (angelia-client--defer #'angelia-client--pipe-deliver pipe))

(defun angelia-client--pipe-deliver (pipe)
  "Hand the output of PIPE that has arrived to its filter."
  (let ((proc (angelia-client--pipe-proc pipe)))
    (while (and (angelia-client--pipe-output pipe)
                (not (eq t (process-filter proc))))
      (let ((item (pop (angelia-client--pipe-output pipe))))
        (cond
         ((angelia-client--pipe-ended pipe))
         ((stringp item)
          (angelia-client--split-messages (angelia-client--pipe-said pipe) item)
          (angelia-client--pipe-filter pipe item))
         (t
          (setf (angelia-client--pipe-ended pipe) item)
          (when (angelia-client--pipe-ready pipe)
            (angelia-client--pipe-finish pipe))))))
    ;; A filter of t means that the owner wants no output for now.
    (when (and (angelia-client--pipe-output pipe) (process-live-p proc))
      (run-at-time 0.1 nil #'angelia-client--pipe-deliver pipe))))

(defun angelia-client--pipe-filter (pipe bytes)
  "Call the filter of PIPE with BYTES, decoded as its coding system says.
A UTF-8 character that is cut in two waits for its second half."
  (let* ((proc (angelia-client--pipe-proc pipe))
         (coding (or (car (process-coding-system proc)) 'binary)))
    (setq bytes (concat (angelia-client--pipe-partial pipe) bytes))
    (setf (angelia-client--pipe-partial pipe) nil)
    (when (and (eq 'utf-8 (coding-system-type coding))
               (string-match "[\xc0-\xff][\x80-\xbf]\\{0,2\\}\\'" bytes))
      (let* ((at (match-beginning 0))
             (lead (aref bytes at)))
        (when (< (- (length bytes) at)
                 (cond ((>= lead #xf0) 4) ((>= lead #xe0) 3) (t 2)))
          (setf (angelia-client--pipe-partial pipe) (substring bytes at))
          (setq bytes (substring bytes 0 at)))))
    (when (and (process-live-p proc) (not (equal bytes "")))
      (funcall (or (process-filter proc) #'internal-default-process-filter)
               proc (decode-coding-string bytes coding t)))))

(defun angelia-client--pipe-stderr-output (pipe bytes)
  "Put BYTES, which the remote process of PIPE wrote to stderr, where they belong."
  (let ((to (angelia-client--pipe-stderr pipe)))
    (cond
     ((null to) (angelia-client--pipe-receive pipe bytes))
     ((processp to)
      (when (process-live-p to)
        (angelia-client--defer (process-filter to) to bytes)))
     (t
      (with-current-buffer (get-buffer-create to)
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char (point-max))
            (insert (decode-coding-string bytes 'utf-8 t)))))))))

(defun angelia-client--pipe-finish (pipe)
  "Make the local process of PIPE end as the remote one did."
  (let* ((proc (angelia-client--pipe-proc pipe))
         (info (angelia-client--pipe-ended pipe))
         (code (and (listp info) (plist-get info :code)))
         (sig (and (listp info) (plist-get info :signal))))
    (when (process-live-p proc)
      (let ((coding-system-for-write 'no-conversion))
        (write-region (cond ((integerp code) (format "%d\n" code))
                            ((stringp sig) (concat sig "\n"))
                            (t "HUP\n"))
                      nil (angelia-client--pipe-status-file pipe) nil 'silent))
      (signal-process proc 'SIGUSR1))))

;; ---------------------------------------------------------------------------
;; Language servers.

(defun angelia-client--split-messages (state bytes)
  "Cut BYTES, a part of a stream of LSP messages, into pieces.
Return a list of (PIECE . BODY), where BODY is non-nil if PIECE is one complete
message.  STATE is a list whose car counts the bytes missing from the last
message; it becomes nil for good if the stream holds something else."
  (let ((pos 0) (len (length bytes)) pieces)
    (while (and (car state) (< pos len))
      (if (> (car state) 0)
          (let ((end (min len (+ pos (car state)))))
            (push (list (substring bytes pos end)) pieces)
            (cl-decf (car state) (- end pos))
            (setq pos end))
        (if (not (and (string-match
                       "\\(?:[A-Za-z-]+: [^\r\n]*\r\n\\)*?Content-Length: *\\([0-9]+\\)\r\n\\(?:[A-Za-z-]+: [^\r\n]*\r\n\\)*\r\n"
                       bytes pos)
                      (= pos (match-beginning 0))))
            (setcar state nil)
          (let* ((body (match-end 0))
                 (end (+ body (string-to-number (match-string 1 bytes)))))
            (if (<= end len)
                (push (cons (substring bytes pos end) (substring bytes body end)) pieces)
              (push (list (substring bytes pos)) pieces)
              (setcar state (- end len)))
            (setq pos (min end len))))))
    (when (< pos len) (push (list (substring bytes pos)) pieces))
    (nreverse pieces)))

(defun angelia-client--pipe-refuse (pipe body)
  "Answer the LSP message BODY with an error if it is a request.
Return nil if it is not, or if PIPE cannot answer in the middle of a message from
the server; then it has to be sent later."
  (when-let* ((message (and body
                            (eq 0 (car (angelia-client--pipe-said pipe)))
                            (null (angelia-client--pipe-output pipe))
                            (string-match-p "\"id\"" body)
                            (ignore-errors
                              (json-parse-string (decode-coding-string body 'utf-8 t)))))
              (id (and (hash-table-p message) (gethash "id" message)))
              (method (gethash "method" message)))
    (unless (equal method "initialize")
      (let* ((text (json-serialize
                    (list :jsonrpc "2.0" :id id
                          :error (list :code -32801 ; what clients take calmly
                                       :message (format "%s is not reachable"
                                                        (angelia-client--pipe-host pipe))))))
             (bytes (encode-coding-string text 'utf-8 t)))
        (angelia-client--log "process: refused %s while %s is away" method
                             (angelia-client--pipe-host pipe))
        (angelia-client--pipe-receive
         pipe (concat (format "Content-Length: %d\r\n\r\n" (length bytes)) bytes))
        t))))

;; ---------------------------------------------------------------------------
;; All of them.

(defun angelia-client--pipes ()
  "Return the state of every live process that stands for a remote one."
  (delq nil (mapcar (lambda (p) (and (process-live-p p) (process-get p 'angelia-pipe)))
                    (process-list))))

(defun angelia-client--pipes-resume (host)
  "Send the processes on HOST, which has come back, what was meant for them."
  (dolist (pipe (angelia-client--pipes))
    (when (equal host (angelia-client--pipe-host pipe))
      (angelia-client--pipe-flush pipe))))

(add-hook 'angelia-client-rejoin-functions #'angelia-client--pipes-resume)

(defun angelia-client--pipes-forget ()
  "Remove the files of all processes; Emacs is exiting."
  (dolist (pipe (angelia-client--pipes))
    (ignore-errors (delete-file (angelia-client--pipe-status-file pipe)))))

(add-hook 'angelia-client-before-exit-functions #'angelia-client--pipes-forget)

(provide 'angelia-client-pipe)
;;; angelia-client-pipe.el ends here
