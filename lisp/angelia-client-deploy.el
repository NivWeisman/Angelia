;;; -*- lexical-binding: t; -*-
;;; angelia-client-deploy.el --- Remote bootstrap for Angelia

;; Handles the "zero-install" half of the package: SSH to a remote host,
;; verify it has Emacs >= 27, ensure ~/.cache/angelia/ exists, compare the
;; SHA1 of the cached server source against the SHA1 of our bundled copy, and
;; stream the source up if the cache is missing or stale.  Deploys are
;; idempotent -- when SHA1s match we short-circuit and return the remote
;; path immediately.
;;
;; Logging utilities live here because this is the first client-side file in
;; the build order.  `angelia-client.el' (Step 4) `require's this file, so
;; the symbols are available throughout the client surface.

(require 'cl-lib)
(require 'subr-x)
(require 'tempus)

;; ---------------------------------------------------------------------------
;; Forward declarations.

(defvar angelia-client--lisp-dir nil)
(defvar angelia-client--server-source-path nil)
(defvar angelia-client--server-source nil
  "Cached raw bytes of the local angelia-server.el file.")
(defvar angelia-client--server-sha1 nil
  "SHA1 of `angelia-client--server-source', set at load time.")

(define-error 'angelia-client-deploy-error "Angelia client deploy error")

;; ---------------------------------------------------------------------------
;; Debug logging — append-only buffer, never stderr.

(defconst angelia-client--debug-buffer-name "*angelia-client-debug*"
  "Name of the buffer that holds client-side debug output.")

(defun angelia-client--debug-buffer ()
  "Return (creating as needed) the debug buffer, with a fundamental-mode setup."
  (let ((buf (get-buffer-create angelia-client--debug-buffer-name)))
    (with-current-buffer buf
      (unless (eq major-mode 'fundamental-mode)
        (fundamental-mode))
      (setq buffer-read-only nil
            truncate-lines t))
    buf))

(defun angelia-client--log (fmt &rest args)
  "Append a timestamped debug line built from FMT/ARGS to the debug buffer."
  (let ((line (apply #'format fmt args))
        (ts (format-time-string "%H:%M:%S.%3N")))
    (with-current-buffer (angelia-client--debug-buffer)
      (save-excursion
        (goto-char (point-max))
        (insert (format "[%s] %s\n" ts line))))))

(defun angelia-client--log-error (where err)
  "Log a `condition-case' error ERR from context string WHERE."
  (angelia-client--log "%s ERROR %S: %s"
                       where (car err) (error-message-string err)))

;; Route Tempus timing lines into the client debug buffer.
(setq tempus-log-function #'angelia-client--log)

(defun angelia-client--truncate (s n)
  "Return S truncated to N characters with an ellipsis when clipped."
  (if (<= (length s) n) s (concat (substring s 0 n) "…")))

(defun angelia-client--brief (value n)
  "Return VALUE printed for the log in at most N characters.
Long strings (file chunks) are clipped before printing, so logging a large
payload does not cost a full copy of it."
  (cl-flet ((clip (x) (if (stringp x) (angelia-client--truncate x n) x)))
    (angelia-client--truncate
     (format "%S" (cond
                   ((hash-table-p value)
                    (let (kv)
                      (maphash (lambda (k v) (push (cons k (clip v)) kv)) value)
                      (nreverse kv)))
                   ((and (consp value) (proper-list-p value))
                    (mapcar #'clip value))
                   (t (clip value))))
     n)))

;; ---------------------------------------------------------------------------
;; Local server source location + SHA1.

(setq angelia-client--lisp-dir
      (or (and load-file-name (file-name-directory load-file-name))
          (and buffer-file-name (file-name-directory buffer-file-name))
          default-directory))

(setq angelia-client--server-source-path
      (expand-file-name "angelia-server.el" angelia-client--lisp-dir))

(defun angelia-client-reload-server-source ()
  "Re-read the bundled angelia-server.el from disk and refresh its SHA1.
Call this after editing the server source during development; otherwise the
in-memory copy + hash diverge from the on-disk file."
  (interactive)
  (unless (file-readable-p angelia-client--server-source-path)
    (error "Cannot read server source: %s"
           angelia-client--server-source-path))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally angelia-client--server-source-path)
    (setq angelia-client--server-source (buffer-string)
          angelia-client--server-sha1   (secure-hash 'sha1 (current-buffer))))
  (angelia-client--log "loaded server source: %s bytes=%d sha1=%s"
                       angelia-client--server-source-path
                       (length angelia-client--server-source)
                       angelia-client--server-sha1)
  angelia-client--server-sha1)

(angelia-client-reload-server-source)

;; ---------------------------------------------------------------------------
;; Remote paths.  Hardcoded constants -- no user input here, so we leave the
;; tilde unquoted and let the remote shell expand it.

(defconst angelia-client--remote-cache-dir "~/.cache/angelia"
  "Per-user cache directory on remote hosts where the server source lives.")

(defconst angelia-client--remote-server-path "~/.cache/angelia/server.el"
  "Path on the remote host where the deployed server source is stored.")

;; ---------------------------------------------------------------------------
;; SSH client program and POSIX quoting.

(defcustom angelia-client-ssh-program "ssh"
  "SSH client executable used for all Angelia connections.
Override with an absolute path or alternate name (e.g. \"plink\") if the
system `ssh' is not on PATH or a different client is preferred."
  :type 'string
  :group 'angelia)

(defcustom angelia-client-debug nil
  "When non-nil, Angelia logs per-task timings (via Tempus) locally and remotely.
Setting this drives `tempus-debug' locally and propagates ANGELIA_DEBUG=1 to the
remote server (see `angelia-client--ssh-args'), so its handlers time too."
  :type 'boolean
  :group 'angelia
  :set (lambda (sym val) (set-default sym val) (setq tempus-debug val)))

;; `make-nearby-temp-file' and others bind `temporary-file-directory' to a remote
;; directory around code that ends up here.
(defun angelia-client--local-temp-dir ()
  "Return this machine's temporary directory."
  (if (file-remote-p temporary-file-directory)
      (default-toplevel-value 'temporary-file-directory)
    temporary-file-directory))

(defcustom angelia-client-simulated-delay-ms 0
  "Artificial per-response delay (ms) to request from the remote server.
A testing aid: when >0 the client launches the server with ANGELIA_DELAY_MS set,
so even a localhost connection mimics real network latency (visible in Tempus
round-trip timings).  0 disables.  Takes effect on the next connect."
  :type 'integer
  :group 'angelia)

(defcustom angelia-client-keepalive-interval 15
  "Seconds for ssh `ServerAliveInterval' on every Angelia connection.
ssh sends a keepalive probe after this much silence; combined with
`angelia-client-keepalive-count' it tears a dead link down promptly (so the
client notices and -- if enabled -- auto-reconnects) instead of hanging on a
half-open TCP connection.  0 omits the option (use ssh's own default)."
  :type 'integer
  :group 'angelia)

(defcustom angelia-client-keepalive-count 3
  "ssh `ServerAliveCountMax' for Angelia connections.
ssh drops the link after this many unanswered keepalive probes.  Ignored when
`angelia-client-keepalive-interval' is 0."
  :type 'integer
  :group 'angelia)

;; Keep `tempus-debug' in sync for callers that `setq' the flag directly.
(setq tempus-debug angelia-client-debug)

(defun angelia-client--unix-quote (s)
  "Return S quoted for a POSIX remote shell, regardless of the local OS.
Uses single-quote form so metacharacters like $, &, (, ) are never expanded
before the remote bash receives the command.  Use this instead of
`shell-quote-argument' for any string destined for a Unix remote host."
  (if (string-match-p "[^a-zA-Z0-9_./-]" s)
      (concat "'" (replace-regexp-in-string "'" "'\\''" s t t) "'")
    s))

;; ---------------------------------------------------------------------------
;; Synchronous SSH plumbing.
;;
;; HOST is passed straight to `ssh' as a single argument so ~/.ssh/config
;; aliases, jump hosts, custom ports, and key files all work transparently.
;;
;; `ssh HOST CMD' runs CMD under the remote user's *default* login shell (its
;; `-c').  We need a bash-loaded *login* environment (so PATH finds emacs, etc.)
;; but our scripts are bash-specific, so the default shell must first source its
;; own login files and then hand off to bash -- see `angelia-client--login-wrap'.

(declare-function angelia-client--ssh-argv "angelia-client-ssh" (host command))

(defvar angelia-client--remote-shell-family (make-hash-table :test #'equal)
  "Cache of HOST -> remote default-shell family symbol (`csh' or `sh').")

(defun angelia-client--ssh-run-raw (host command &optional stdin)
  "Run COMMAND on HOST via ssh with NO login-shell wrapping.
COMMAND is a single string handed to the remote default shell (its `-c'),
optionally fed STDIN bytes.  Returns a plist (:exit N :stdout S :stderr S);
captures stderr to a temp file so we can read it back as a string."
  (angelia-client--log "ssh %s: %s%s"
                       host command
                       (if stdin (format " (+%d bytes stdin)" (length stdin)) ""))
  ;; `call-process' asks the file handler about `default-directory'.  When that
  ;; is an Angelia URL, the question would re-enter connect without end.
  (let* ((default-directory (angelia-client--local-temp-dir))
         (stderr-file (make-temp-file (expand-file-name "angelia-ssh-stderr-" default-directory)))
         (coding-system-for-write 'binary)
         (coding-system-for-read  'binary))
    (unwind-protect
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (let ((exit (let ((argv (angelia-client--ssh-argv host command)))
                        (apply #'call-process-region
                               (or stdin "") nil (car argv) nil
                               (list (current-buffer) stderr-file) nil
                               (cdr argv)))))
            (let ((stdout (buffer-string))
                  (stderr (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (when (file-exists-p stderr-file)
                              (insert-file-contents-literally stderr-file))
                            (buffer-string))))
              (angelia-client--log
               "ssh %s -> exit=%s stdout=%s stderr=%s"
               host exit
               (angelia-client--truncate stdout 200)
               (angelia-client--truncate stderr 200))
              (list :exit exit :stdout stdout :stderr stderr))))
      (when (file-exists-p stderr-file) (delete-file stderr-file)))))

(defun angelia-client--detect-shell-family (host)
  "Return HOST's remote default-shell family: `csh', `zsh', or `sh' (cached per HOST).
Probes $SHELL with a bare command that needs no login environment, so it works
even before PATH is set up.  A basename ending in `csh' (csh, tcsh) is csh-family;
one ending in `zsh' is zsh-family; everything else (bash, ksh, sh, ...) is sh."
  (or (gethash host angelia-client--remote-shell-family)
      (let* ((res (angelia-client--ssh-run-raw host "echo \"$SHELL\""))
             (out (string-trim (or (plist-get res :stdout) "")))
             (family (cond ((string-match-p "csh\\'" out) 'csh)
                           ((string-match-p "zsh\\'" out) 'zsh)
                           (t 'sh))))
        (angelia-client--log "shell: host=%s $SHELL=%S family=%s" host out family)
        (puthash host family angelia-client--remote-shell-family)
        family)))

(defun angelia-client--login-wrap (host bash-command)
  "Return the remote command string that runs BASH-COMMAND under HOST's login env.
The remote default shell first loads the *login* environment its own way (so PATH
matches an interactive login and finds emacs, etc.), then execs bash to run
BASH-COMMAND.  Per family:

  csh/tcsh : source /etc/csh.login + ~/.login, then exec bash.  /etc/csh.login is
             where macOS path_helper populates PATH.
  zsh      : source /etc/zprofile + ~/.zprofile, then exec bash.  Modern macOS
             defaults to zsh, and /opt/homebrew/bin reaches PATH only via the
             `brew shellenv' line in ~/.zprofile -- which `bash --login' never
             sources.  /etc/zprofile is where macOS path_helper runs for zsh.
  sh/bash  : rely on bash's own `--login' (sources /etc/profile + ~/.bash_profile).

Every login-file `source' redirects its own stdout/stderr to /dev/null so a noisy
profile can't corrupt the JSON-RPC stream on stdout.  BASH-COMMAND must contain no
single quotes (csh single-quoting is literal and cannot embed them); that
invariant is asserted here rather than trusted, because a violating command
\(e.g. a user-supplied LSP launch string) would otherwise fail in
shell-family-dependent, hard-to-diagnose ways."
  (when (string-match-p "'" bash-command)
    (error "angelia: remote command must not contain single quotes: %s"
           bash-command))
  (pcase (angelia-client--detect-shell-family host)
    ('csh
     (concat
      "if ( -e /etc/csh.login ) source /etc/csh.login >& /dev/null; "
      "if ( -e ~/.login ) source ~/.login >& /dev/null; "
      "exec bash -c " (angelia-client--unix-quote bash-command)))
    ('zsh
     (concat
      "[ -f /etc/zprofile ] && source /etc/zprofile >/dev/null 2>&1; "
      "[ -f ~/.zprofile ] && source ~/.zprofile >/dev/null 2>&1; "
      "exec bash -c " (angelia-client--unix-quote bash-command)))
    (_
     (concat "bash --login -c " (angelia-client--unix-quote bash-command)))))

(defun angelia-client--login-wrap-any (host bash-command)
  "Like `angelia-client--login-wrap', but never probes HOST first.
Once the shell family is known this is exactly `login-wrap'.  Before that, the
family is decided on the remote side: a tiny sh script, valid under every
default shell, looks at $SHELL and loads the login environment the same way.
That saves the separate ssh login the probe would cost on a first connect."
  (if (gethash host angelia-client--remote-shell-family)
      (angelia-client--login-wrap host bash-command)
    (when (string-match-p "'" bash-command)
      (error "angelia: remote command must not contain single quotes: %s"
             bash-command))
    (mapconcat
     #'identity
     (list
      "exec /bin/sh -c"
      (concat "'ANGELIA_CMD=$1; export ANGELIA_CMD; case \"$SHELL\" in "
              "*csh) exec \"$SHELL\" -c \"$2\";; "
              "*zsh) exec \"$SHELL\" -c \"$3\";; "
              "*) exec bash --login -c \"$1\";; esac'")
      "angelia"
      (angelia-client--unix-quote (concat "unset ANGELIA_CMD; " bash-command))
      (concat "'if ( -e /etc/csh.login ) source /etc/csh.login >& /dev/null; "
              "if ( -e ~/.login ) source ~/.login >& /dev/null; "
              "exec bash -c \"$ANGELIA_CMD\"'")
      (concat "'[ -f /etc/zprofile ] && source /etc/zprofile >/dev/null 2>&1; "
              "[ -f ~/.zprofile ] && source ~/.zprofile >/dev/null 2>&1; "
              "exec bash -c \"$ANGELIA_CMD\"'"))
     " ")))

(defun angelia-client--remember-shell (host shell)
  "Record the family of SHELL (HOST's $SHELL), as the server reported it."
  (when (and (stringp shell) (not (string-empty-p shell)))
    (puthash host
             (cond ((string-suffix-p "csh" shell) 'csh)
                   ((string-suffix-p "zsh" shell) 'zsh)
                   (t 'sh))
             angelia-client--remote-shell-family)))

(defun angelia-client--ssh-run (host args &optional stdin)
  "Run ARGS (joined into one command) on HOST under its remote LOGIN environment.
The remote login shell sources its profile (so PATH etc. match an interactive
login) before bash executes the command; see `angelia-client--login-wrap'.
Optionally feeds STDIN bytes.  Returns a plist (:exit N :stdout S :stderr S)."
  (angelia-client--ssh-run-raw
   host
   (angelia-client--login-wrap-any host (string-join args " "))
   stdin))

(defun angelia-client--deploy-error (msg host res &rest extra)
  "Signal a deploy error with MSG, HOST, the result plist RES, and EXTRA fields."
  (signal 'angelia-client-deploy-error
          (append (list msg :host host
                        :exit (plist-get res :exit)
                        :stderr (plist-get res :stderr))
                  extra)))

;; ---------------------------------------------------------------------------
;; The deploy itself.

(defconst angelia-client--sha1-of-stdin
  "(if command -v sha1sum >/dev/null 2>&1; then sha1sum; else shasum; fi)"
  "Shell snippet that prints the SHA1 of its stdin on Linux and macOS alike.")

(defun angelia-client--parse-sha1 (out)
  "Return the last SHA1 printed in OUT, or nil.
The SHA1 of empty input means \"no real file there\" and also yields nil."
  (let ((start 0) sha)
    (while (string-match "\\b[0-9a-f]\\{40\\}\\b" out start)
      (setq sha (match-string 0 out) start (match-end 0)))
    (unless (equal sha "da39a3ee5e6b4b0d3255bfef95601890afd80709")
      sha)))

(defun angelia-client--probe-remote (host)
  "Check HOST in one ssh login; return the SHA1 of its server file, or nil.
Signals `angelia-client-deploy-error' when Emacs is missing or older than 27."
  (let* ((res (angelia-client--ssh-run
               host
               (list (format "emacs --version && { cat %s 2>/dev/null | %s; }"
                             angelia-client--remote-server-path
                             angelia-client--sha1-of-stdin))))
         (out (plist-get res :stdout)))
    (unless (zerop (plist-get res :exit))
      (angelia-client--deploy-error
       "Cannot run emacs on remote host" host res :stdout out))
    (let ((ver (when (string-match "GNU Emacs \\([0-9]+\\)" out)
                 (string-to-number (match-string 1 out)))))
      (unless (and ver (>= ver 27))
        (signal 'angelia-client-deploy-error
                (list "Remote Emacs is older than 27"
                      :host host :version ver :stdout out))))
    (angelia-client--parse-sha1 out)))

(defun angelia-client--upload-server (host)
  "Stream the server source to HOST and verify it, in one ssh login.
The bytes land in a sibling file that is renamed into place, so another client
connecting meanwhile never loads half a server.  Signals
`angelia-client-deploy-error' on failure or on a SHA1 mismatch."
  (angelia-client--log "deploy: uploading %d bytes to %s:%s"
                       (length angelia-client--server-source)
                       host angelia-client--remote-server-path)
  (let* ((path angelia-client--remote-server-path)
         (res (angelia-client--ssh-run
               host
               (list (format "mkdir -p %s && cat > %s.$$ && mv -f %s.$$ %s && %s < %s"
                             angelia-client--remote-cache-dir
                             path path path
                             angelia-client--sha1-of-stdin path))
               angelia-client--server-source))
         (after (angelia-client--parse-sha1 (plist-get res :stdout))))
    (unless (zerop (plist-get res :exit))
      (angelia-client--deploy-error
       "Failed to upload server source" host res))
    (unless (equal after angelia-client--server-sha1)
      (signal 'angelia-client-deploy-error
              (list "Post-upload SHA1 mismatch"
                    :host host
                    :expected angelia-client--server-sha1
                    :got after)))
    (angelia-client--log "deploy: upload verified, sha1=%s" after)))

(defun angelia-client-deploy (host &optional force)
  "Ensure HOST has a current angelia-server.el deployed.
Returns the remote path to the server source.  Idempotent: when the remote
SHA1 matches the embedded one, nothing is uploaded.  When FORCE is non-nil the
source is always re-uploaded; use this to reload the server after source
changes.  Signals `angelia-client-deploy-error' on any failure.

A normal connect does not call this: the launch command checks the SHA1 itself
and only reports back when the file is missing or stale."
  (interactive "sHost: ")
  (angelia-client--log "deploy: starting host=%s embedded-sha1=%s force=%s"
                       host angelia-client--server-sha1 (and force t))
  (let ((remote-sha (angelia-client--probe-remote host)))
    (angelia-client--log "deploy: remote sha1=%s" (or remote-sha "<missing>"))
    (if (and (not force) (equal remote-sha angelia-client--server-sha1))
        (angelia-client--log "deploy: sha1 match -> skip upload")
      (angelia-client--upload-server host))
    angelia-client--remote-server-path))

;; Last, because it builds on this file.
(provide 'angelia-client-deploy)
(require 'angelia-client-ssh)
;;; angelia-client-deploy.el ends here
