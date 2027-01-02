;;; -*- lexical-binding: t; -*-
;;; angelia-client-ssh.el --- One shared ssh login per host

;; Everything Angelia runs on a host (the server, language servers, uploads)
;; goes through one ssh login: a background "master" that other ssh processes
;; reuse through a control socket.  They then start without a new login, and the
;; master is the one place where ssh may ask for a password.
;;
;; Each Emacs has its own masters, in a private directory, so several Emacs
;; instances can use one host without depending on each other.  When the user's
;; ssh configuration already keeps a shared connection open, that is used.
;;
;; ssh falls back to a login of its own when a master is gone or has no room for
;; another session (sshd's MaxSessions), so nothing here is a hard dependency.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client-deploy)

(defcustom angelia-client-share-ssh (not (eq system-type 'windows-nt))
  "When non-nil, run everything on a host through one shared ssh login.
ssh on Windows cannot share connections.  Takes effect on the next connect."
  :type 'boolean
  :group 'angelia)

(defcustom angelia-client-connect-timeout 10
  "Seconds ssh may take to reach a host (`ConnectTimeout'); 0 for ssh's default."
  :type 'integer
  :group 'angelia)

(cl-defstruct (angelia-client--master
               (:constructor angelia-client--master-create))
  "A shared ssh login.  PROCESS and SOCKET are nil for one the user's own ssh
configuration provides: ssh finds that by itself, and we never close it."
  host process socket)

(defvar angelia-client--masters (make-hash-table :test #'equal)
  "Map HOST to the `angelia-client--master' that new ssh processes reuse.")

(defvar angelia-client--master-dir nil
  "Private directory of this Emacs's control sockets.")

(defvar angelia-client--master-counter 0)

(defun angelia-client--new-socket ()
  "Return a fresh control socket path.
Short, because a socket path is limited to about 100 bytes, of which ssh needs
17 for a temporary suffix."
  (let ((file-name-handler-alist nil))
    (unless (and angelia-client--master-dir
                 (file-directory-p angelia-client--master-dir))
      (setq angelia-client--master-dir
            (let ((dir (make-temp-file
                        (expand-file-name "ang" (angelia-client--local-temp-dir)) t)))
              (if (< (string-bytes dir) 75)
                  dir
                (delete-directory dir)
                (let ((temporary-file-directory "/tmp/"))
                  (make-temp-file "ang" t))))))
    (expand-file-name (number-to-string (cl-incf angelia-client--master-counter))
                      angelia-client--master-dir)))

(defun angelia-client--ssh-options ()
  "Return the ssh options that every Angelia ssh process carries.
Keepalive makes ssh notice a dead link instead of waiting on it for ever."
  (append
   (when (> angelia-client-keepalive-interval 0)
     (list "-o" (format "ServerAliveInterval=%d" angelia-client-keepalive-interval)
           "-o" (format "ServerAliveCountMax=%d" angelia-client-keepalive-count)))
   (when (> angelia-client-connect-timeout 0)
     (list "-o" (format "ConnectTimeout=%d" angelia-client-connect-timeout)))))

(defun angelia-client--master-live-p (master)
  "Return non-nil when MASTER can be used by new ssh processes."
  (and master
       (or (null (angelia-client--master-process master))
           (process-live-p (angelia-client--master-process master)))))

(defun angelia-client--ssh-argv (host command &optional tty)
  "Return the argv that runs COMMAND, a string for the remote shell, on HOST.
Reuses HOST's shared login when there is one.  With TTY, COMMAND gets a terminal
on HOST that takes its size from the local one ssh runs on."
  (let ((master (gethash host angelia-client--masters)))
    (append (list angelia-client-ssh-program)
            (angelia-client--ssh-options)
            ;; No escape character, or ssh would keep a `~' typed at the start of
            ;; a line.  At LogLevel INFO it says goodbye in the terminal.
            (when tty (list "-tt" "-e" "none" "-o" "LogLevel=ERROR"))
            (when (and (angelia-client--master-live-p master)
                       (angelia-client--master-socket-of master))
              (list "-o" "ControlMaster=no"
                    "-o" (concat "ControlPath="
                                 (angelia-client--master-socket-of master))))
            (list host command))))

(defun angelia-client--master-socket-of (master)
  "Return MASTER's control socket path in the form ssh's options need."
  (when-let ((socket (angelia-client--master-socket master)))
    (replace-regexp-in-string "%" "%%" socket t t)))

(defun angelia-client--user-master-p (host)
  "Return non-nil when the user's own ssh setup shares a live login to HOST."
  (let ((default-directory (angelia-client--local-temp-dir))
        (run (lambda (&rest args)
               (with-temp-buffer
                 (and (eql 0 (apply #'call-process angelia-client-ssh-program
                                    nil '(t nil) nil args))
                      (buffer-string))))))
    (ignore-errors
      (let ((config (funcall run "-G" host)))
        (and config
             (string-match "^controlpath \\(.+\\)$" config)
             (not (equal "none" (match-string 1 config)))
             (funcall run "-O" "check" host)
             t)))))

(defun angelia-client--start-master (host)
  "Start logging in to HOST and return the new master at once.
It is ready when `angelia-client--master-ready-p' says so.  It runs on a pty, so
that ssh can ask for a password; see `angelia-client--master-prompt'."
  (let* ((socket (angelia-client--new-socket))
         (default-directory (angelia-client--local-temp-dir))
         (process-environment (cons "LC_ALL=C" process-environment))
         (command (append (list angelia-client-ssh-program)
                          (angelia-client--ssh-options)
                          (list "-M" "-N" "-o" "ControlPersist=no"
                                "-o" (concat "ControlPath="
                                             (replace-regexp-in-string
                                              "%" "%%" socket t t))
                                host))))
    (angelia-client--log "ssh login: %S" command)
    (angelia-client--master-create
     :host host :socket socket
     :process (make-process
               :name (format "angelia-login<%s>" host)
               :command command
               :connection-type 'pty
               :coding 'utf-8
               :noquery t
               :filter (lambda (p s)
                         (process-put p 'angelia-output
                                      (concat (process-get p 'angelia-output) s)))
               :sentinel (lambda (_p event)
                           (angelia-client--log "ssh login on %s: %s"
                                                host (string-trim event)))))))

(defun angelia-client--master-ready-p (master)
  "Return non-nil once MASTER is logged in and accepts sessions."
  (or (null (angelia-client--master-process master))
      (and (process-live-p (angelia-client--master-process master))
           (let ((file-name-handler-alist nil))
             (file-exists-p (angelia-client--master-socket master))))))

(defun angelia-client--master-output (master)
  "Return what ssh printed while MASTER logged in, without carriage returns."
  (replace-regexp-in-string
   "\r" "" (or (process-get (angelia-client--master-process master)
                            'angelia-output)
               "")))

(defun angelia-client--master-prompt (master)
  "Return the question ssh is waiting on in MASTER, or nil.
That is an unfinished last line ending in a colon or question mark."
  (let ((line (car (last (split-string (angelia-client--master-output master)
                                       "\n")))))
    (and (string-match-p "[:?][ \t]*\\'" line) line)))

(defun angelia-client--answer-prompt (master)
  "Ask the user the question ssh is waiting on in MASTER and pass the answer on.
Neither the answer nor anything derived from it is logged."
  (let* ((prompt (angelia-client--master-prompt master))
         (proc (angelia-client--master-process master))
         ;; Host key questions come with several lines of explanation.
         (text (string-trim-left (angelia-client--master-output master)))
         (answer (if (string-match-p "yes/no" prompt)
                     (read-string text)
                   (read-passwd
                    (format "[%s] %s" (angelia-client--master-host master) prompt)))))
    (process-put proc 'angelia-output nil)
    (when (process-live-p proc)
      (process-send-string proc (concat answer "\n")))
    (clear-string answer)))

(defun angelia-client--close-master (master)
  "Close MASTER, which ends every ssh session that runs through it.
A login that belongs to the user's own ssh setup is left alone."
  (when-let ((proc (and master (angelia-client--master-process master))))
    (when (process-live-p proc) (delete-process proc))
    ;; Killed ssh leaves its socket behind.
    (let ((file-name-handler-alist nil))
      (ignore-errors (delete-file (angelia-client--master-socket master))))))

(defun angelia-client--forget-master (host)
  "Close HOST's shared login, if any."
  (angelia-client--close-master (gethash host angelia-client--masters))
  (remhash host angelia-client--masters))

(defun angelia-client--close-all-masters ()
  "Close every shared login and remove their directory; for `kill-emacs-hook'."
  (maphash (lambda (_ master) (angelia-client--close-master master))
           angelia-client--masters)
  (when angelia-client--master-dir
    (let ((file-name-handler-alist nil))
      (ignore-errors (delete-directory angelia-client--master-dir t)))))

(provide 'angelia-client-ssh)
;;; angelia-client-ssh.el ends here
