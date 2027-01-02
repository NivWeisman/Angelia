;;; -*- lexical-binding: t; -*-
;;; angelia-client-files.el --- file-name-handler-alist entry for /@angelia:

;; Registers a `file-name-handler-alist' entry for the `/@angelia:HOST:/path'
;; URL syntax.  HOST is whatever you'd pass to `ssh' (~/.ssh/config aliases,
;; user@host, custom ports all work because we never parse it).
;;
;; Reading and writing go through a local temporary file and Emacs's own
;; `insert-file-contents' / `write-region', so encodings, line endings and
;; format conversions behave as they do for local files.  File operations not
;; listed in the dispatcher fall through to the default handler chain.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client)
(require 'angelia-client-proc)
(require 'angelia-client-git)
;; `filenotify' gives us `file-notify-callback', the entry point that feeds
;; remote change events back into Emacs's watch machinery (auto-revert, etc.).
(require 'filenotify)
;; `grep' provides `grep-mode' for the `angelia-grep' results buffer.
(require 'grep)

;; ---------------------------------------------------------------------------
;; Path syntax.
;;
;; /@angelia:HOST:/abs/path
;;            ^^^^ ^^^^^^^^^
;; HOST is `.+?' (lazy) so the LAST `:/' anchors the host/path boundary.
;; This handles HOSTs that themselves contain colons in unusual cases.

(defconst angelia-client-files--prefix "/@angelia:"
  "Path prefix that routes file operations through the Angelia handler.")

(defconst angelia-client-files--regexp
  "\\`/@angelia:\\(.+?\\):\\([/~].*\\)\\'"
  "Match `/@angelia:HOST:/path' and capture HOST + remote path.
The remote path may be absolute (`/...') or home-relative (`~...', `~user/...');
the tilde is resolved on the *remote* host, never locally.")

(defun angelia-client-files--parse (path)
  "Return (HOST . REMOTE-PATH) for PATH or nil when it does not match."
  (when (and (stringp path)
             (string-match angelia-client-files--regexp path))
    (cons (match-string 1 path) (match-string 2 path))))

(defun angelia-client-files--make-path (host remote)
  "Compose an Angelia URL from HOST and REMOTE."
  (concat angelia-client-files--prefix host ":" remote))

(defun angelia-client-files--normalize-remote (remote)
  "Normalize a REMOTE path for re-wrapping into an Angelia URL.
Absolute (`/...') paths are cleaned with `expand-file-name' against `/' so
`.'/`..' collapse.  Home-relative (`~...') paths are returned untouched: the
tilde must be expanded by the *remote* host, whose $HOME may differ from ours,
so we never run them through the local `expand-file-name'."
  (if (string-prefix-p "~" remote)
      remote
    (let ((default-directory "/"))
      (expand-file-name remote "/"))))

(defun angelia-client-files--join-remote (name dir-remote)
  "Resolve relative NAME against remote directory DIR-REMOTE, tilde-preserving.
When DIR-REMOTE is home-relative (`~...'), the leading tilde segment is held out
of the local `expand-file-name' join and re-prepended, so the remote host -- not
ours -- resolves it."
  (let ((default-directory "/"))
    (if (string-prefix-p "~" dir-remote)
        (let* ((slash (string-match "/" dir-remote))
               (tilde (if slash (substring dir-remote 0 slash) dir-remote))
               (base  (if slash (substring dir-remote slash) "/")))
          (concat tilde (expand-file-name name base)))
      (expand-file-name name dir-remote))))

;; Emacs and its packages look up their own files through
;; `user-emacs-directory', usually the unexpanded "~/.emacs.d/", whatever
;; buffer is current: tree-sitter grammars, for one.  Those files are here,
;; not on the host the current buffer happens to visit.
(defun angelia-client-files--local-emacs-file (name)
  "Return NAME expanded locally if it is in our own `user-emacs-directory'.
Return nil for any other NAME, and for one that does not start with `~/'."
  (when (and (string-prefix-p "~/" name)
             (stringp user-emacs-directory))
    (let* ((default-directory "/")
           (file (expand-file-name name))
           (dir (file-name-as-directory
                 (expand-file-name user-emacs-directory))))
      (when (string-prefix-p dir (file-name-as-directory file))
        file))))

;; ---------------------------------------------------------------------------
;; Hash-table helpers (params always go up as hash-tables).

(defun angelia-client-files--params (&rest kv)
  "Build a hash-table out of KV (a flat string/value plist of params)."
  (let ((h (make-hash-table :test #'equal)))
    (while kv
      (puthash (pop kv) (pop kv) h))
    h))

;; ---------------------------------------------------------------------------
;; Operation dispatchers.

(defconst angelia-client-files--write-chunk-size 45000
  "Bytes per chunk for chunked writes via `file/write-chunk'.
Base64-encoded, a chunk must fit the 64 KB a pipe holds: Emacs sleeps 20 ms
whenever it finds the pipe to ssh full.")

(defconst angelia-client-files--write-window 8
  "Number of chunks sent ahead before waiting for the server to confirm one.
Without this an upload moves one chunk per network round trip.")

(defconst angelia-client-files--io-timeout 120
  "Seconds before a streamed read/write gives up and signals an error.")

;; ---------------------------------------------------------------------------
;; Honest modtime + file-notify watches.

(defvar angelia-client-files--watch-counter 0
  "Monotonic id source for file-notify descriptors (stable across reconnects).")

(defvar angelia-client-files--watches (make-hash-table :test #'equal)
  "Map a file-notify descriptor (list \\='angelia-fnotify HOST ID) to a plist
(:host :remote :flags :session).  The descriptor uses a stable ID -- NOT the
session -- so it survives a reconnect: only :session is refreshed when the
watch is re-opened.  Backs `file-notify-rm-watch' / `file-notify-valid-p',
whose handler arg is the descriptor, not a path.")

;; Honest modtime.  The trick is `set-visited-file-modtime' with NO argument
;; records 0 (the \"unknown\" sentinel) for a remote path -- it cannot stat the
;; literal /@angelia:... string -- and Emacs then treats the buffer as always
;; up-to-date.  Recording the *real* remote mtime explicitly (via the existing
;; file/attributes RPC) makes the native `verify-visited-file-modtime' compare
;; correctly, so an external edit is caught instead of silently clobbered.

(defun angelia-client-files--set-modtime (mtime)
  "Record MTIME as the visited modtime; nil means the file does not exist."
  (set-visited-file-modtime (or mtime -1)))

(defun angelia-client-files--content-mtime (host remote)
  "Ask for the mtime of REMOTE on HOST, following symlinks; nil if missing."
  (let ((ns (plist-get
             (angelia-client-files--stat
              host remote 'fresh
              ;; A save comes next, and asks about the directory as well.
              (when-let ((dir (car (angelia-client-files--directories-above remote))))
                (angelia-client-files--params "dirs" (vector dir))))
             :content_mtime_ns)))
    (and ns (cons ns 1000000000))))

(defun angelia-client-files--verify-visited-modtime (buffer)
  "Belt-and-suspenders `verify-visited-file-modtime' for Angelia buffers.
The native primitive already works once we record an explicit modtime, but for
any code path that does route this op through the handler, compare the recorded
visited modtime against the file's current remote mtime: t when they match (or
nothing is recorded), nil when the remote file changed, appeared or vanished.
Always asks the server; a cached answer could hide somebody else's edit."
  (with-current-buffer (or (and (bufferp buffer) buffer) (current-buffer))
    (let ((stored (visited-file-modtime))
          (parsed (and (stringp buffer-file-name)
                       (angelia-client-files--parse buffer-file-name))))
      (when (and parsed (gethash parsed angelia-client-files--unsettled))
        (angelia-client-files--settle (car parsed) (cdr parsed))
        (setq stored (visited-file-modtime)))
      (cond
       ((or (null parsed) (eq stored 0)) t)
       ((eq stored -1)                  ; did not exist when visited
        (null (angelia-client-files--content-mtime (car parsed) (cdr parsed))))
       (t (let ((now (angelia-client-files--content-mtime
                      (car parsed) (cdr parsed))))
            ;; A vanished file counts as changed.
            (and now (time-equal-p stored now))))))))

(defun angelia-client-files--watch-flag-strings (flags)
  "Map Emacs file-notify FLAGS to the wire strings `file/watch' expects."
  (delq nil (mapcar (lambda (f)
                      (pcase f
                        ('change "change")
                        ('attribute-change "attribute-change")))
                    (if (listp flags) flags (list flags)))))

(defun angelia-client-files--open-watch-session (desc host remote flags)
  "Open (or re-open) the `file/watch' session for DESC and record its session id.
DESC is stable, so the same closure works across reconnects.  Events feed
`file-notify-callback', which applies the single-file basename filter."
  (let* ((flag-strs (angelia-client-files--watch-flag-strings flags))
         (p (angelia-client-files--params "path" remote)))
    (puthash "flags" (vconcat flag-strs) p)
    (let ((session
           (angelia-client-open-session
            host 'file/watch p
            (lambda (kind params)
              (when (equal kind "fsevent")
                (angelia-client--note-change)
                (file-notify-callback
                 (list desc
                       (intern (or (plist-get params :action) "changed"))
                       (or (plist-get params :file) "")))))
            ;; A terminal `end' means the server dropped the watch for good
            ;; (e.g. the watched dir was deleted); tell filenotify it stopped.
            ;; A mere connection drop sends no `end', so re-registration is not
            ;; pre-empted.
            :on-end
            (lambda (_params)
              (file-notify-callback (list desc 'stopped ""))))))
      (puthash desc (list :host host :remote remote :flags flags :session session)
               angelia-client-files--watches)
      session)))

(defun angelia-client-files--add-watch (host remote flags _callback)
  "Start a remote file-notify watch on directory REMOTE on HOST.
Returns a stable descriptor (list \\='angelia-fnotify HOST ID).  CALLBACK is
filenotify's concern: events are delivered through `file-notify-callback', which
looks the watch up by the descriptor and applies the single-file filter."
  (let ((desc (list 'angelia-fnotify host
                    (cl-incf angelia-client-files--watch-counter))))
    (angelia-client-files--open-watch-session desc host remote flags)
    desc))

(defun angelia-client-files--reregister-watches (host)
  "Re-open every live watch for HOST after a (re)connect, keeping descriptors.
Added to `angelia-client-after-connect-functions'; a no-op on the first connect."
  (maphash
   (lambda (desc info)
     (when (equal (plist-get info :host) host)
       (condition-case err
           (angelia-client-files--open-watch-session
            desc host (plist-get info :remote) (plist-get info :flags))
         (error (angelia-client--log-error
                 (format "reregister watch %S" desc) err)))))
   angelia-client-files--watches))

(defun angelia-client-files--rm-watch (descriptor)
  "Tear down the remote watch identified by DESCRIPTOR (the `file/unwatch' RPC)."
  (when-let ((info (gethash descriptor angelia-client-files--watches)))
    (remhash descriptor angelia-client-files--watches)
    (ignore-errors
      (angelia-client-call
       (plist-get info :host) 'file/unwatch
       (angelia-client-files--params "session" (plist-get info :session)))))
  nil)

(defun angelia-client-files--valid-watch-p (descriptor)
  "Return non-nil when DESCRIPTOR's remote watch session is still live."
  (when-let ((info (gethash descriptor angelia-client-files--watches)))
    (let ((conn (gethash (plist-get info :host) angelia-client--connections)))
      (and conn
           (gethash (plist-get info :session)
                    (angelia-client--conn-sessions conn))
           t))))

;; Re-open live watches whenever a connection (re)appears, so a dropped link
;; restores them transparently once it comes back (Step 3).
(add-hook 'angelia-client-after-connect-functions
          #'angelia-client-files--reregister-watches)

;; ---------------------------------------------------------------------------
;; Remote search (Step 4).  One `file/search' session runs rg/grep on the remote
;; host and streams hits, instead of fanning out a process-file per file (the
;; pattern the TRAMP comparison punished).

(defcustom angelia-client-files-search-max 2000
  "Cap on matches a single `angelia-grep' / `file/search' returns (0 = no cap)."
  :type 'integer
  :group 'angelia)

(defun angelia-client-files--search-params (remote regexp max)
  "Build the `file/search' params hash for REMOTE dir, REGEXP, and MAX cap."
  (let ((p (angelia-client-files--params "path" remote "regexp" regexp)))
    (when (and (integerp max) (> max 0)) (puthash "max" max p))
    p))

(defun angelia-client-files-search (host remote regexp &optional max)
  "Search the REMOTE directory on HOST for REGEXP; block until done.
Returns a list of (FILE LINE COL TEXT), FILE an Angelia URL.  MAX caps the
result count (default `angelia-client-files-search-max')."
  (let ((conn (angelia-client-connection host))
        (matches '())
        (ended nil)
        (cap (or max angelia-client-files-search-max)))
    (angelia-client-open-session
     host 'file/search
     (angelia-client-files--search-params remote regexp cap)
     (lambda (kind params)
       (when (equal kind "match")
         (push (list (angelia-client-files--make-path host (plist-get params :file))
                     (plist-get params :line)
                     (plist-get params :col)
                     (plist-get params :text))
               matches)))
     :on-end (lambda (_p) (setq ended t)))
    (angelia-client--await-session
     conn (lambda () ended) angelia-client-files--io-timeout
     (format "file/search %s" remote))
    (nreverse matches)))

(defun angelia-grep (dir regexp &optional max)
  "Search the Angelia directory DIR for REGEXP, streaming hits to a grep buffer.
RET on a line jumps to the match (through the Angelia file handler).  DIR
defaults to `default-directory' when it is already an Angelia path."
  (interactive
   (let* ((d (if (and (stringp default-directory)
                      (angelia-client-files--parse default-directory))
                 default-directory
               (read-string "Angelia search dir (/@angelia:HOST:/path): ")))
          (r (read-string "Search regexp: ")))
     (list d r angelia-client-files-search-max)))
  (let* ((parsed (or (angelia-client-files--parse dir)
                     (error "angelia-grep: not an Angelia directory: %s" dir)))
         (host (car parsed))
         (remote (cdr parsed))
         (buf (get-buffer-create "*angelia-grep*")))
    (angelia-client-files--ensure-connection host)
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "-*- mode: grep -*-\n\nAngelia search: %s  in  %s\n\n"
                        regexp dir)))
      (grep-mode)
      (setq-local default-directory dir))
    (display-buffer buf)
    (angelia-client-open-session
     host 'file/search
     (angelia-client-files--search-params remote regexp
                                          (or max angelia-client-files-search-max))
     (lambda (kind params)
       (when (and (equal kind "match") (buffer-live-p buf))
         (with-current-buffer buf
           (let ((inhibit-read-only t))
             (save-excursion
               (goto-char (point-max))
               (insert (format "%s:%s:%s:%s\n"
                               (angelia-client-files--make-path
                                host (plist-get params :file))
                               (plist-get params :line)
                               (plist-get params :col)
                               (plist-get params :text))))))))
     :on-end (lambda (_p)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (let ((inhibit-read-only t))
                     (save-excursion (goto-char (point-max))
                                     (insert "\nSearch finished\n")))))))
    buf))

;; ---------------------------------------------------------------------------
;; File-handler completeness + remote edit locking (Step 5).

(defcustom angelia-client-files-enable-locks nil
  "When non-nil, take real remote edit locks on Angelia buffers.
Off by default, because Emacs then asks for a lock on the first edit after
every save, and each one is a blocking round trip.  Enabling it makes editing a
remote buffer create an Emacs-style `.#NAME' lock on the remote host, so a
second client detects the in-progress edit.  While it is nil, `lock-file' and
`unlock-file' do nothing on Angelia files; `file-locked-p' always works."
  :type 'boolean
  :group 'angelia)

(defun angelia-client-files--lock-owner ()
  "Return this Emacs's lock-owner string, Emacs's `user@host.pid' convention."
  (format "%s@%s.%d" (user-login-name) (system-name) (emacs-pid)))

(defvar angelia-client-files--held-locks (make-hash-table :test #'equal)
  "Locks this Emacs holds: (HOST . REMOTE) -> t.")

(defun angelia-client-files--lock (host remote filename)
  "Implement `lock-file' for REMOTE on HOST; FILENAME is the Angelia URL.
Does nothing unless `angelia-client-files-enable-locks' is on.  Asks before
taking over somebody else's lock, like Emacs does for local files."
  (when (and angelia-client-files-enable-locks create-lockfiles
             (not (gethash (cons host remote) angelia-client-files--held-locks)))
    (let ((owner (angelia-client-files--locked-p host remote)))
      (when (or (not (stringp owner))
                (ask-user-about-lock filename owner))
        (angelia-client-call host 'file/lock
                             (angelia-client-files--params
                              "path" remote
                              "owner" (angelia-client-files--lock-owner)))
        (puthash (cons host remote) t angelia-client-files--held-locks))))
  nil)

(defun angelia-client-files--unlock (host remote)
  "Implement `unlock-file' for REMOTE on HOST; only asks about locks we hold."
  (when (and (gethash (cons host remote) angelia-client-files--held-locks)
             (not angelia-client--exiting))
    (angelia-client-call host 'file/unlock
                         (angelia-client-files--params
                          "path" remote
                          "owner" (angelia-client-files--lock-owner)))
    (remhash (cons host remote) angelia-client-files--held-locks))
  nil)

(defun angelia-client-files--release-locks ()
  "Release every lock we hold on a host that is still connected."
  (dolist (key (hash-table-keys angelia-client-files--held-locks))
    (when-let ((conn (angelia-client--existing-live-connection (car key))))
      (ignore-errors
        (angelia-client--request
         conn 'file/unlock
         (angelia-client-files--params
          "path" (cdr key) "owner" (angelia-client-files--lock-owner))
         2))
      (remhash key angelia-client-files--held-locks))))

(add-hook 'angelia-client-before-exit-functions
          #'angelia-client-files--release-locks)

(defun angelia-client-files--file-newer-than (file other)
  "Implement `file-newer-than-file-p' where FILE, OTHER or both are remote."
  (let ((mtime (lambda (name)
                 (nth 5 (let ((parsed (angelia-client-files--parse name)))
                          (if parsed
                              (angelia-client-files--file-attributes
                               (car parsed) (cdr parsed))
                            (file-attributes name)))))))
    (if (and delete-auto-save-files
             (angelia-client-files--auto-save-file-p file))
        ;; Saving deletes the auto-save file, so one that exists holds edits that
        ;; were never saved.  The two clocks may disagree on which is newer.
        (file-exists-p file)
      (let ((a (funcall mtime file))
            (b (funcall mtime other)))
        (and a (or (null b) (time-less-p b a)))))))

(defun angelia-client-files--system-info (host remote)
  "Implement `file-system-info': return (TOTAL FREE AVAIL) bytes or nil."
  (let* ((resp (angelia-client-call host 'file/fs-info
                                    (angelia-client-files--params "path" remote)))
         (total (plist-get resp :total)))
    (when total
      (list total (plist-get resp :free) (plist-get resp :avail)))))

(defun angelia-client-files--locked-p (host remote)
  "Implement `file-locked-p': nil (unlocked), t (locked by us), or owner string."
  (let* ((resp (angelia-client-call host 'file/locked-p
                                    (angelia-client-files--params "path" remote)))
         (owner (plist-get resp :owner)))
    (cond ((or (null owner) (eq owner :null)) nil)
          ((equal owner (angelia-client-files--lock-owner)) t)
          (t owner))))

(defmacro angelia-client-files--with-local-io (&rest body)
  "Run BODY, which reads or writes one of our local temporary files.
No file handler may act on it a second time, and it needs no lock file."
  (declare (indent 0) (debug (body)))
  `(let ((file-name-handler-alist nil)
         (create-lockfiles nil)
         (default-directory temporary-file-directory))
     ,@body))

(defun angelia-client-files--fetch (host remote local &optional limit near)
  "Copy REMOTE on HOST into the local file LOCAL; return REMOTE's attributes.
LIMIT, when non-nil, stops after that many bytes.  NEAR means that a buffer is
going to visit REMOTE, so that Emacs will ask about the files near it."
  (let* ((conn (angelia-client-connection host))
         (params (angelia-client-files--params "path" remote))
         chunks ended failed attrs)
    (when limit (puthash "limit" limit params))
    (when (and near (> angelia-client-files-cache-seconds 0))
      (puthash "near" (angelia-client-files--near-params remote) params))
    (let* ((result (angelia-client-call host 'file/read params))
           (session (plist-get result :session)))
      (angelia-client-files--learn-near host (plist-get result :near))
      (setq attrs (angelia-client-files--attrs-from-wire (plist-get result :attrs))
            ;; The call may have reconnected.
            conn (angelia-client-connection host))
      (angelia-client-register-session
       conn session
       (lambda (kind p)
         (pcase kind
           ("chunk" (push (base64-decode-string (plist-get p :data)) chunks))
           ("error" (setq failed (or (plist-get p :message) "remote read error")))))
       (lambda (_p) (setq ended t)))
      (unwind-protect
          (angelia-client--await-session
           conn (lambda () ended) angelia-client-files--io-timeout
           (format "file/read %s" remote)
           (lambda () (angelia-client-close-session host session)))
        ;; A server that keeps running must not go on with this read later.
        (unless ended (angelia-client-deregister-session conn session))))
    (when failed (error "file/read: %s" failed))
    (angelia-client-files--with-local-io
      (let ((coding-system-for-write 'no-conversion)
            (write-region-annotate-functions nil)
            (write-region-post-annotation-function nil))
        (write-region (apply #'concat (nreverse chunks)) nil local nil 'silent)))
    attrs))

(defun angelia-client-files--coding-alist (filename local)
  "Return `file-coding-system-alist' with LOCAL treated as if named FILENAME."
  (append (cl-loop for (regexp . coding) in file-coding-system-alist
                   when (string-match-p regexp filename)
                   collect (cons (concat "\\`" (regexp-quote local) "\\'") coding))
          file-coding-system-alist))

(defmacro angelia-client-files--with-temp-file (var filename &rest body)
  "Bind VAR to a local temporary file with FILENAME's extension; run BODY.
The extension keeps rules that go by name, such as `auto-coding-alist', working."
  (declare (indent 2) (debug (symbolp form body)))
  `(let ((,var (make-temp-file
                (expand-file-name "angelia-" temporary-file-directory) nil
                (let ((ext (file-name-extension ,filename t)))
                  (and ext (not (string-match-p "/" ext)) ext)))))
     (unwind-protect (progn ,@body)
       (angelia-client-files--with-local-io
         (ignore-errors (delete-file ,var))))))

(defun angelia-client-files--insert-file-contents (host remote args)
  "Implement `insert-file-contents' for REMOTE on HOST.
ARGS is the full argument list.  The bytes are fetched into a local file which
Emacs itself then inserts, so decoding, REPLACE and markers behave as usual."
  (pcase-let ((`(,filename ,visit ,beg ,end ,replace) args))
    (barf-if-buffer-read-only)
    (condition-case err
        (angelia-client-files--with-temp-file local filename
                                              (let* ((attrs (angelia-client-files--fetch host remote local end visit))
                                                     (result
                                                      (let ((file-coding-system-alist
                                                             (angelia-client-files--coding-alist filename local)))
                                                        (angelia-client-files--with-local-io
                                                         (insert-file-contents local visit beg end replace)))))
                                                (when visit (angelia-client-files--mark-visited filename attrs))
                                                (list filename (cadr result))))
      (jsonrpc-error
       ;; Visiting a file that does not exist yet: the buffer visits it all the
       ;; same, and `find-file' turns the error into "(New file)".
       (when (and visit (eq 'file-missing (angelia-client-files--error-kind err)))
         (when (> angelia-client-files-cache-seconds 0)
           (angelia-client-files--stat host remote 'fresh
                                       (angelia-client-files--near-params remote)))
         (angelia-client-files--mark-visited filename nil))
       (signal (car err) (cdr err))))))

(defun angelia-client-files--mark-visited (filename attrs)
  "Make the current buffer visit FILENAME, whose attributes are ATTRS or nil."
  (setq buffer-file-name filename)
  (set-buffer-modified-p nil)
  (angelia-client-files--set-modtime (nth 5 attrs))
  ;; A backup would be a blocking upload.  Auto-saves stay local, see below.
  (setq-local backup-inhibited t)
  (setq-local create-lockfiles angelia-client-files-enable-locks))

;; Auto-save.  Unsaved edits go to a local directory, so that they neither cost
;; a round trip nor depend on the link.

(defcustom angelia-client-files-auto-save-directory
  (locate-user-emacs-file "angelia-auto-save/")
  "Local directory for the auto-save files of remote buffers.
Emacs offers `recover-this-file' when it finds unsaved edits there.  nil leaves
the place to Emacs, which puts them into its temporary directory; many systems
empty that when they restart."
  :type '(choice directory (const :tag "Emacs's default" nil))
  :group 'angelia)

(defun angelia-client-files--auto-save-name ()
  "Implement `make-auto-save-file-name' for the current buffer's remote file."
  (let* ((dir (file-name-as-directory
               (expand-file-name angelia-client-files-auto-save-directory)))
         (escaped (replace-regexp-in-string
                   "/" "!" (replace-regexp-in-string "!" "!!" buffer-file-name t t)
                   t t)))
    (unless (file-directory-p dir)
      (with-file-modes #o700 (make-directory dir t)))
    ;; Most file systems limit a name to 255 bytes.
    (when (> (string-bytes escaped) 200)
      (setq escaped (concat (secure-hash 'sha1 escaped) "!"
                            (file-name-nondirectory buffer-file-name)))
      (when (> (string-bytes escaped) 200)
        (setq escaped (substring escaped 0 40))))
    (expand-file-name (concat "#" escaped "#") dir)))

(defun angelia-client-files--auto-save-file-p (name)
  "Return non-nil when NAME is one of our local auto-save files."
  (and angelia-client-files-auto-save-directory
       (not (angelia-client-files--parse name))
       (string-prefix-p (file-name-as-directory
                         (expand-file-name angelia-client-files-auto-save-directory))
                        (expand-file-name name))))

(defun angelia-client-files--file-local-copy (host remote filename)
  "Implement `file-local-copy' for REMOTE on HOST, visited as FILENAME.
`jka-compr' and `epa-file' read compressed and encrypted files through this."
  (let ((local (make-temp-file
                (expand-file-name "angelia-" temporary-file-directory) nil
                (file-name-extension filename t)))
        ok)
    (unwind-protect
        (progn (angelia-client-files--fetch host remote local)
               (setq ok t)
               local)
      (unless ok (ignore-errors (delete-file local))))))

(defun angelia-client-files--send-chunks (host session bytes)
  "Send BYTES to the open write SESSION on HOST and wait until all arrived.
The server handles requests in the order they were sent, so chunks append in
order even though several are on the way at once."
  (let* ((conn (angelia-client-connection host))
         (proc (angelia-client--conn-process conn))
         (total (length bytes))
         (offset 0) (pending 0) failure)
    (while (and (not failure) (or (< offset total) (> pending 0)))
      (if (and (< offset total) (< pending angelia-client-files--write-window))
          (let ((next (min total (+ offset angelia-client-files--write-chunk-size))))
            (cl-incf pending)
            (angelia-client--send
             conn 'file/write-chunk
             (angelia-client-files--params
              "session" session
              "data" (base64-encode-string (substring bytes offset next) t))
             (lambda (_) (cl-decf pending))
             (lambda (err) (setq failure (plist-get err :message))))
            (setq offset next))
        (let ((before pending))
          (angelia-client--await-session
           conn (lambda () (or failure (< pending before)))
           angelia-client-files--io-timeout "file/write-chunk" nil 'no-follow))))
    (when failure
      (signal (if (process-live-p proc) 'jsonrpc-error 'angelia-client-connection-lost)
              (list (format "file/write-chunk failed: %s" failure))))))

(defun angelia-client-files--upload-small (host params bytes key)
  "Write BYTES to HOST in one request with the key KEY; PARAMS say where."
  (puthash "data" (base64-encode-string bytes t) params)
  (puthash "once" key params)
  (angelia-client-call host 'file/write params angelia-client-files--io-timeout))

(defun angelia-client-files--upload-large (host params bytes key)
  "Write BYTES to HOST in chunks; PARAMS say where.
The file changes only with the last request, which has the key KEY."
  (puthash "size" (length bytes) params)
  (let* ((session (angelia-client-open-session
                   host 'file/write-open params #'ignore
                   :timeout angelia-client-files--io-timeout))
         (conn (gethash host angelia-client--connections))
         done)
    (unwind-protect
        (progn
          (angelia-client-files--send-chunks host session bytes)
          (prog1 (angelia-client-call
                  host 'file/write-finish
                  (angelia-client-files--params "session" session "once" key)
                  angelia-client-files--io-timeout)
            (setq done t)))
      ;; Also on C-g, so the server drops its half-written temp file.
      (cond (done)
            ((angelia-client--existing-live-connection host)
             (angelia-client-close-session host session))
            ;; A server that keeps running ends sessions we do not know.
            (conn (angelia-client-deregister-session conn session))))))

(defvar angelia-client-files--unsettled (make-hash-table :test #'equal)
  "Map (HOST . REMOTE) to (KEY . BUFFER) of a save whose outcome is unknown.
BUFFER is the buffer that was being saved, if any.")

(defun angelia-client-files--settle (host remote)
  "Find out whether the last save of REMOTE on HOST, if cut off, took place.
If so, the file on disk is ours, and the buffer it came from is told, or Emacs
would say that somebody else changed it.  If not, it will not happen any more."
  (when-let* ((entry (gethash (cons host remote) angelia-client-files--unsettled))
              (key (car entry)))
    (let* ((buffer (cdr entry))
           (reply (angelia-client-call host 'server/outcome
                                       (angelia-client-files--params "key" key)))
           (attrs (angelia-client-files--attrs-from-wire
                   (plist-get (plist-get reply :result) :attrs))))
      (remhash (cons host remote) angelia-client-files--unsettled)
      (angelia-client--log "cut-off save of %s on %s: %s" remote host
                           (if attrs "was carried out" "was not carried out"))
      (when (and attrs (buffer-live-p buffer))
        (with-current-buffer buffer
          (when (and buffer-file-name
                     (equal (cons host remote)
                            (angelia-client-files--parse buffer-file-name)))
            (angelia-client-files--set-modtime (nth 5 attrs))))))))

(defun angelia-client-files--upload (host remote bytes append &optional buffer)
  "Write the unibyte string BYTES to REMOTE on HOST; return the new attributes.
APPEND adds them to the end instead.  Small contents take one request, larger
ones the `file/write-open' -> `file/write-chunk' -> `file/write-finish' flow.
Survives a short loss of the connection, and writes once at most.  BUFFER is the
one being saved, if any; see `angelia-client-files--settle'."
  (let ((place (cons host remote))
        (small (<= (length bytes) angelia-client-files--write-chunk-size))
        (tries 0)
        result)
    (while (not result)
      (let ((key (angelia-client--new-key))
            (params (angelia-client-files--params "path" remote)))
        (when append (puthash "append" t params))
        ;; Until we know better, which C-g may prevent.
        (puthash place (cons key buffer) angelia-client-files--unsettled)
        (condition-case err
            (setq result (if small
                             (angelia-client-files--upload-small host params bytes key)
                           (angelia-client-files--upload-large host params bytes key)))
          ((angelia-client-connection-lost angelia-client-unreachable
            angelia-client-timeout jsonrpc-error)
           (let ((no-session (eq (angelia-client-files--error-kind err)
                                 'angelia-server-no-session)))
             (when (eq (car err) 'jsonrpc-error)
               (remhash place angelia-client-files--unsettled))
             (if (and (not small) angelia-client-auto-reconnect
                      (< (cl-incf tries) 3)
                      (or no-session
                          (and (eq (car err) 'angelia-client-connection-lost)
                               (ignore-errors (angelia-client--ready host)))))
                 ;; The chunks went with the link: once more from the start, or
                 ;; not at all if the last request did get through.
                 (when-let* ((reply
                              (angelia-client-call
                               host 'server/outcome
                               (angelia-client-files--params "key" key))))
                   (setq result (plist-get reply :result)))
               (signal (car err) (cdr err))))))))
    (remhash place angelia-client-files--unsettled)
    ;; Emacs asks about the file it has just saved.
    (angelia-client-files--cache-put angelia-client-files--stat-cache
                                     (cons host remote) (plist-get result :stat))
    (angelia-client-files--attrs-from-wire (plist-get result :attrs))))

(defun angelia-client-files--write-region (host remote args)
  "Implement `write-region' for REMOTE on HOST.
ARGS is the full argument list.  Emacs itself writes a local file first, which
applies the buffer's encoding, line endings and format; its bytes are uploaded."
  (pcase-let ((`(,start ,end ,filename ,append ,visit ,_lockname ,mustbenew) args))
    (when (and append (not (eq append t)) (numberp append))
      (error "angelia: write-region at an offset is not implemented"))
    (angelia-client-files--settle host remote)
    ;; Probe-then-write is not atomic, but it honours the contract instead of
    ;; silently clobbering.
    (when (and mustbenew
               (angelia-client-files--stat-p host remote :exists 'fresh)
               (or (eq mustbenew 'excl)
                   (not (y-or-n-p (format "File %s exists; overwrite? " filename)))))
      (signal 'file-already-exists (list "File already exists" filename)))
    (let ((attrs
           (angelia-client-files--with-temp-file local filename
             (let ((file-coding-system-alist
                    (angelia-client-files--coding-alist filename local)))
               (angelia-client-files--with-local-io
                 (write-region start end local nil 'silent)))
             (angelia-client-files--upload
              host remote
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (angelia-client-files--with-local-io
                  (insert-file-contents-literally local))
                (buffer-string))
              append
              (and (eq visit t) (current-buffer))))))
      (when (or (eq visit t) (stringp visit))
        (setq buffer-file-name (if (stringp visit) visit filename))
        (set-buffer-modified-p nil)
        (angelia-client-files--set-modtime (nth 5 attrs))
        ;; Emacs would keep one it did not write itself, such as after a
        ;; recovery, and `angelia-client-files--file-newer-than' trusts them.
        (when (and delete-auto-save-files angelia-client-files-auto-save-directory
                   (angelia-client-files--parse buffer-file-name))
          (let ((auto (angelia-client-files--auto-save-name)))
            (when (file-exists-p auto) (delete-file auto)))))
      (when (and (or (null visit) (eq visit t) (stringp visit))
                 (not noninteractive))
        (message "Wrote %s" (if (stringp visit) visit filename)))
      nil)))

(defun angelia-client-files--error-kind (err)
  "Return the error symbol the server reported in ERR, a caught `jsonrpc-error'."
  (let ((kind (plist-get (alist-get 'jsonrpc-error-data (cdr err)) :kind)))
    (and (stringp kind) (intern kind))))

;; ---------------------------------------------------------------------------
;; File status.  One `file/stat' answers every existence, type and permission
;; question about a path.  Packages ask many of them in a row about the same
;; few paths, so answers are kept for a moment.

(defcustom angelia-client-files-cache-seconds 3
  "Seconds for which an answer about a remote file's status is reused.
Anything this Emacs changes on a remote host, and every change a file watch
reports, discards the answers at once.  Checks that protect your data, such as
whether a file changed on disk before a save, always ask the server.  0 disables."
  :type 'number
  :group 'angelia)

(defvar angelia-client-files--stat-cache (make-hash-table :test #'equal)
  "Map (HOST . REMOTE) to (GENERATION TIME . STAT).")

;; What lies near an opened file.  Opening one makes Emacs look for version control
;; and project files in every directory above it, mostly in vain.  The reply to
;; the read therefore brings the directories' status and the names of the files
;; of that kind in them, from which the client can tell that others are missing.

(defconst angelia-client-files--near-regexp
  (concat "\\`\\(?:\\.\\|s\\.\\|"
          (regexp-opt '("CVS" "RCS" "SCCS" "GNUmakefile" "Makefile" "makefile"
                        "CMakeLists.txt" "compile_commands.json" "Cargo.toml"
                        "package.json" "tsconfig.json" "go.mod" "pyproject.toml"
                        "setup.py" "flake.nix" "build.gradle" "pom.xml"))
          "\\'\\)\\|,v\\'")
  "Names that Emacs looks for near an opened file.
Only files with such names are ever assumed to be missing because a directory
does not list them: some directories, like those of an automounter, list less
than they hold.")

(defconst angelia-client-files--near-names
  [".git" ".hg" ".svn" ".bzr" "CVS" "RCS" "SCCS" ".dir-locals.el"
   ".dir-locals-2.el" ".editorconfig" ".projectile" ".project"]
  "Names near an opened file whose status is fetched along with it.")

(defvar angelia-client-files--near-cache (make-hash-table :test #'equal)
  "Map (HOST . DIRECTORY) to (GENERATION TIME . NAMES).
NAMES has the downcased names in DIRECTORY that match
`angelia-client-files--near-regexp' as keys.")

(defun angelia-client-files--directories-above (remote)
  "Return the directories above the file REMOTE, nearest first."
  (let (dirs parent)
    (while (and (setq parent (file-name-directory
                              (directory-file-name remote)))
                (not (equal parent remote)))
      (setq remote parent)
      (push (directory-file-name remote) dirs))
    (nreverse dirs)))

(defun angelia-client-files--near-params (remote)
  "Return the `near' parameter for opening REMOTE."
  (angelia-client-files--params
   "dirs" (vconcat (angelia-client-files--directories-above remote))
   "regexp" angelia-client-files--near-regexp
   "names" angelia-client-files--near-names))

(defun angelia-client-files--cache-put (table key value)
  "Store VALUE, which was just received, under KEY in TABLE."
  (when (> (hash-table-count table) 5000) (clrhash table))
  (puthash key (cons angelia-client--generation (cons (float-time) value)) table)
  value)

(defun angelia-client-files--cache-get (table key)
  "Return (VALUE) if TABLE has one under KEY that is still good."
  (let ((hit (gethash key table)))
    (and hit
         (eql (car hit) angelia-client--generation)
         (< (- (float-time) (cadr hit)) angelia-client-files-cache-seconds)
         (list (cddr hit)))))

(defun angelia-client-files--learn-near (host near)
  "Remember what NEAR, from a reply of HOST, says about directories."
  (seq-doseq (entry near)
    (let* ((dir (plist-get entry :dir))
           (prefix (file-name-as-directory dir))
           (names (plist-get entry :names)))
      (angelia-client-files--cache-put angelia-client-files--stat-cache
                                       (cons host dir) (plist-get entry :stat))
      (when names
        (let ((set (make-hash-table :test #'equal)))
          ;; Some file systems ignore case.
          (seq-doseq (name names) (puthash (downcase name) t set))
          (angelia-client-files--cache-put angelia-client-files--near-cache
                                           (cons host dir) set))
        (cl-loop for (name stat) on (plist-get entry :stats) by #'cddr
                 do (angelia-client-files--cache-put
                     angelia-client-files--stat-cache
                     (cons host (concat prefix (substring (symbol-name name) 1)))
                     stat))))))

(defun angelia-client-files--known-missing-p (host remote)
  "Return non-nil when REMOTE or a directory above it is known to be missing.
Costs no request."
  (and (not (string-match-p "//\\|/\\.\\.?\\(/\\|\\'\\)" remote))
       (let ((file (directory-file-name remote))
             (case-fold-search nil)
             missing dir)
         (while (and (not missing)
                     (setq dir (file-name-directory file))
                     (not (equal dir file)))
           (let* ((name (file-name-nondirectory file))
                  (known (angelia-client-files--cache-get
                          angelia-client-files--near-cache
                          (cons host (directory-file-name dir)))))
             (setq missing (and known
                                ;; Accents can be spelled in more than one way.
                                (string-match-p "\\`[[:ascii:]]+\\'" name)
                                (string-match-p angelia-client-files--near-regexp
                                                name)
                                (not (gethash (downcase name) (car known))))
                   file (directory-file-name dir))))
         missing)))

(defun angelia-client-files--stat-cached (host remote)
  "Return (STAT) when the status of REMOTE on HOST is known already."
  (or (angelia-client-files--cache-get angelia-client-files--stat-cache
                                       (cons host remote))
      ;; "dir/" is the same as "dir", unless that is a symbolic link.
      (and (string-match-p "[^/]/\\'" remote)
           (let ((hit (angelia-client-files--cache-get
                       angelia-client-files--stat-cache
                       (cons host (directory-file-name remote)))))
             (and (equal "directory"
                         (plist-get (plist-get (car hit) :attrs) :type))
                  hit)))
      (and (angelia-client-files--known-missing-p host remote)
           (list '(:attrs :null :assumed t)))))

(defun angelia-client-files--stat (host remote &optional fresh near)
  "Return the `file/stat' plist for REMOTE on HOST.
FRESH bypasses the cache.  NEAR, when non-nil, is sent along as the parameter of
that name.  Signals when the server cannot be reached: \"no answer\" must never
look like \"no such file\"."
  (let ((hit (and (not fresh) (angelia-client-files--stat-cached host remote))))
    (if hit
        (car hit)
      (let ((params (angelia-client-files--params "path" remote)))
        (when near (puthash "near" near params))
        (let ((stat (angelia-client-call host 'file/stat params)))
          (angelia-client-files--learn-near host (plist-get stat :near))
          (angelia-client-files--cache-put angelia-client-files--stat-cache
                                           (cons host remote) stat))))))

(defun angelia-client-files--stat-p (host remote key &optional fresh)
  "Return t when KEY (e.g. `:exists') is true in the status of REMOTE on HOST."
  (let ((stat (angelia-client-files--stat host remote fresh)))
    ;; Whether a missing file could be created depends on its directory.
    (when (and (eq key :writable) (plist-get stat :assumed))
      (setq stat (angelia-client-files--stat host remote 'fresh)))
    (eq t (plist-get stat key))))

(defun angelia-client-files--attrs-from-wire (a &optional id-format host)
  "Convert the attribute plist A from the server to `file-attributes' form.
ID-FORMAT is as for `file-attributes'.  HOST becomes part of the device, because
`find-file' takes two files of the same inode and device for one."
  (when (and a (not (eq a :null)))
    (let ((mtime (cons (plist-get a :mtime_ns) 1000000000))
          (strings (eq id-format 'string)))
      (list (pcase (plist-get a :type)
              ("directory" t)
              ("symlink" (or (plist-get a :target) "")))
            (or (plist-get a :nlink) 1)
            (or (and (not strings) (plist-get a :uid_number)) (plist-get a :uid) 0)
            (or (and (not strings) (plist-get a :gid_number)) (plist-get a :gid) 0)
            mtime mtime
            (cons (plist-get a :ctime_ns) 1000000000)
            (plist-get a :size) (plist-get a :mode) nil
            (string-to-number (or (plist-get a :inode) "0"))
            (cons host (plist-get a :device))))))

(defun angelia-client-files--file-attributes (host remote &optional fresh id-format)
  "Return REMOTE's attributes on HOST like `file-attributes', or nil if absent.
FRESH bypasses the cache; ID-FORMAT is as for `file-attributes'."
  (angelia-client-files--attrs-from-wire
   (plist-get (angelia-client-files--stat host remote fresh) :attrs)
   id-format host))

;; ---------------------------------------------------------------------------
;; Remote PATH.  `executable-find' tries every PATH directory for every program
;; it looks for, and lsp-mode looks for all the servers it knows.

(defvar angelia-client-files--path-indexes (make-hash-table :test #'equal)
  "Map HOST to (TIME PATH-LIST . DIRS), DIRS mapping directory to a name set.")

(defconst angelia-client-files--path-index-seconds 30
  "Seconds before the index of the remote PATH is fetched again.")

(defun angelia-client-files--path-index (host)
  "Return (PATH-LIST . DIRS) for HOST, fetching it when missing or old."
  (let ((entry (gethash host angelia-client-files--path-indexes)))
    (unless (and entry (< (- (float-time) (car entry))
                          angelia-client-files--path-index-seconds))
      (let* ((resp (angelia-client-call host 'server/path-index))
             (dirs (make-hash-table :test #'equal)))
        (cl-loop for (dir names) on (plist-get resp :dirs) by #'cddr
                 do (let ((set (make-hash-table :test #'equal)))
                      (mapc (lambda (n) (puthash n t set)) names)
                      (puthash (substring (symbol-name dir) 1) set dirs)))
        (setq entry (cons (float-time)
                          (cons (append (plist-get resp :path) nil) dirs)))
        (puthash host entry angelia-client-files--path-indexes)))
    (cdr entry)))

(defun angelia-client-files--executable-p (host remote)
  "Implement `file-executable-p' for REMOTE on HOST.
Files directly in a PATH directory are answered from the index once there is
one; `exec-path', which every search starts with, fetches it."
  (let* ((entry (gethash host angelia-client-files--path-indexes))
         (slash (string-match "/[^/]*\\'" remote))
         (names (and entry slash
                     (< (- (float-time) (car entry))
                        angelia-client-files--path-index-seconds)
                     (gethash (substring remote 0 slash) (cddr entry)))))
    (if (and names (< (1+ slash) (length remote)))
        (gethash (substring remote (1+ slash)) names)
      (angelia-client-files--stat-p host remote :executable))))

(defun angelia-client-files--forget-host (host)
  "Drop what was indexed about HOST; run after every (re)connect."
  (remhash host angelia-client-files--path-indexes))

(add-hook 'angelia-client-after-connect-functions
          #'angelia-client-files--forget-host)

(defun angelia-client-files--make-process (host remote-dir args)
  "Implement `make-process' for REMOTE-DIR on HOST; ARGS is its keyword plist.
Runs the command over an ssh session of its own, so the caller gets a real process whose
status, input and signals work.  This is what lsp-mode's own clients use.  Under a
server that outlives the link, see `angelia-client--make-detached-process'."
  (if-let ((conn (angelia-client--detached-conn host)))
      (angelia-client--make-detached-process
       conn (plist-get args :command) remote-dir args)
    (let* ((quote-arg (lambda (s)
                        (replace-regexp-in-string
                         "\\\\?'" "\"$(printf \"\\\\047\")\""
                         (shell-quote-argument s) t t)))
           (dir (if (string-match "\\`\\(~[^/]*\\)\\(.*\\)" remote-dir)
                    (concat (match-string 1 remote-dir)
                            (funcall quote-arg (match-string 2 remote-dir)))
                  (funcall quote-arg remote-dir)))
           (command (mapconcat quote-arg (plist-get args :command) " "))
           (default-directory temporary-file-directory)
           (args (copy-sequence args)))
      (setq args (plist-put args :command
                            (angelia-client--ssh-argv
                             host (angelia-client--login-wrap-any
                                   host (format "cd %s && exec %s" dir command)))))
      (setq args (plist-put args :connection-type 'pipe))
      (setq args (plist-put args :file-handler nil))
      (apply #'make-process args))))

(defun angelia-client-files--take (list count)
  "Return the first COUNT elements of LIST, or LIST when COUNT is not a count.
Backs the COUNT argument of `directory-files' (and -and-attributes)."
  (if (and (integerp count) (>= count 0) (< count (length list)))
      (cl-subseq list 0 count)
    list))

(defun angelia-client-files--directory-files (host remote args)
  "Implement `directory-files' for REMOTE on HOST.
ARGS is the full argument list (DIRECTORY FULL MATCH NOSORT &optional COUNT)."
  (let* ((directory (nth 0 args))
         (full      (nth 1 args))
         (match     (nth 2 args))
         (nosort    (nth 3 args))
         (count     (nth 4 args))
         (resp (angelia-client-call
                host 'file/list-dir
                (angelia-client-files--params "path" remote)))
         (entries (plist-get resp :entries))
         (names (mapcar (lambda (e) (plist-get e :name))
                        (append entries nil)))
         (filtered (if match
                       (cl-remove-if-not (lambda (n) (string-match-p match n))
                                         names)
                     names))
         (sorted (angelia-client-files--take
                  (if nosort filtered (sort filtered #'string<)) count))
         (dir (if (string-suffix-p "/" directory)
                  directory (concat directory "/"))))
    (if full
        (mapcar (lambda (n) (concat dir n)) sorted)
      sorted)))

(defun angelia-client-files--make-directory (host remote args)
  "Implement `make-directory' for REMOTE on HOST.
ARGS is (DIR &optional PARENTS).  We only set the `parents' RPC param when
the caller asked for it; jsonrpc.el's encoder doesn't recognise `:false',
so an absent key is the cleanest way to mean \"do not pass\"."
  (let ((params (angelia-client-files--params "path" remote)))
    (when (nth 1 args)
      (puthash "parents" t params))
    (angelia-client-call host 'file/mkdir params)
    nil))

(defun angelia-client-files--delete-file (host remote)
  "Implement `delete-file' for REMOTE on HOST."
  (angelia-client-call host 'file/delete
                       (angelia-client-files--params "path" remote))
  nil)

(defun angelia-client-files--delete-directory (host remote recursive)
  "Implement `delete-directory' for REMOTE on HOST."
  (let ((p (angelia-client-files--params "path" remote)))
    (when recursive (puthash "recursive" t p))
    (angelia-client-call host 'file/delete-directory p)
    nil))

(defun angelia-client-files--two-path-op (method src-host src-rem dst args ok-idx)
  "Run METHOD with `from'=SRC-REM and `to'=remote portion of DST on SRC-HOST.
Both paths must live on the same host.  ARGS is the original argument list;
OK-IDX is the index of the OK-IF-EXISTS argument in ARGS (e.g. 2 for
`copy-file', 2 for `rename-file').  Returns nil."
  (let* ((dst-parsed (angelia-client-files--parse dst))
         (dst-host (car dst-parsed))
         (dst-rem  (cdr dst-parsed))
         (ok (nth ok-idx args)))
    (unless dst-parsed
      (error "angelia: cross-realm %s to non-angelia path not supported: %s"
             method dst))
    (unless (equal dst-host src-host)
      (error "angelia: cross-host %s not supported (%s -> %s)"
             method src-host dst-host))
    (let ((p (make-hash-table :test #'equal)))
      (puthash "from" src-rem p)
      (puthash "to"   dst-rem p)
      (when ok (puthash "ok-if-exists" t p))
      (angelia-client-call src-host method p)
      nil)))

(defun angelia-client-files--directory-files-and-attributes (host remote args)
  "Implement `directory-files-and-attributes' for REMOTE on HOST.
ARGS is (DIRECTORY &optional FULL MATCH NOSORT ID-FORMAT COUNT)."
  (let* ((directory (nth 0 args))
         (full      (nth 1 args))
         (match     (nth 2 args))
         (nosort    (nth 3 args))
         (count     (nth 5 args))
         (resp (angelia-client-call
                host 'file/list-dir-attrs
                (angelia-client-files--params "path" remote)))
         (entries (append (plist-get resp :entries) nil))
         (filtered (if match
                       (cl-remove-if-not
                        (lambda (e) (string-match-p match (plist-get e :name)))
                        entries)
                     entries))
         (sorted (angelia-client-files--take
                  (if nosort filtered
                    (sort filtered
                          (lambda (a b)
                            (string< (plist-get a :name)
                                     (plist-get b :name)))))
                  count))
         (dir (if (string-suffix-p "/" directory)
                  directory (concat directory "/"))))
    (mapcar
     (lambda (e)
       (let ((name (plist-get e :name)))
         (cons (if full (concat dir name) name)
               (angelia-client-files--attrs-from-wire e (nth 4 args) host))))
     sorted)))

(defun angelia-client-files--completions (host remote file)
  "Return the list of completion candidates for FILE under REMOTE on HOST."
  (let* ((p (angelia-client-files--params "path" remote "file" (or file ""))))
    (let* ((resp (angelia-client-call host 'file/completions p))
           (names (plist-get resp :names)))
      (append names nil))))

(defun angelia-client-files--mode-string-to-number (modes)
  "Convert an ls-style MODES string (\"drwxr-xr-x\") to an integer, or nil.
`file-modes-symbolic-to-number' canNOT do this -- it parses \"u+x\"-style
specs and signals a parse error on ls output -- so walk the nine
permission characters by hand (setuid/setgid/sticky included)."
  (when (and (stringp modes) (= (length modes) 10))
    (let ((bits 0))
      (cl-loop for i from 1 to 9
               for ch = (aref modes i)
               for bit = (ash 1 (- 9 i))
               do (pcase ch
                    ((or ?r ?w ?x) (setq bits (logior bits bit)))
                    ;; Lower-case s/t carry the execute bit too.
                    ((or ?s ?t) (setq bits (logior bits bit)))))
      (when (memq (aref modes 3) '(?s ?S)) (setq bits (logior bits #o4000)))
      (when (memq (aref modes 6) '(?s ?S)) (setq bits (logior bits #o2000)))
      (when (memq (aref modes 9) '(?t ?T)) (setq bits (logior bits #o1000)))
      bits)))

(defun angelia-client-files--file-modes (host remote)
  "Implement `file-modes' for REMOTE on HOST -- returns an integer or nil."
  (let ((attrs (angelia-client-files--file-attributes host remote)))
    (when attrs
      (angelia-client-files--mode-string-to-number (nth 8 attrs)))))

(defun angelia-client-files--insert-directory (host remote args)
  "Implement `insert-directory' by shelling out to ls on the remote.
ARGS is the original (FILE SWITCHES &optional WILDCARD FULL-DIRECTORY-P)."
  (let* ((_file (nth 0 args))
         (switches (nth 1 args))
         (_wildcard (nth 2 args))
         (sw-list (cond ((listp switches) switches)
                        ((stringp switches)
                         (split-string-and-unquote switches))
                        (t nil)))
         (argv (append (list "ls") sw-list (list remote)))
         (result (angelia-client--exec host argv)))
    (insert (decode-coding-string (plist-get result :stdout) 'utf-8 t))
    (let ((stderr (plist-get result :stderr)))
      (when (and stderr (> (length stderr) 0))
        (angelia-client--log "insert-directory stderr: %s"
                             (angelia-client--truncate stderr 200))))))

(defun angelia-client-files--resolve-bufferspec (buffer)
  "Translate process-file's BUFFER spec into (STDOUT-BUF . STDERR-DEST).
STDERR-DEST is nil (discard / default mixing), the symbol `mix' (mix into
STDOUT-BUF, the meaning of t in a cons spec), a file name string, or a
buffer (used by the `shell-command' handler, whose ERROR-BUFFER arg is a
buffer or buffer name rather than a file)."
  (cond
   ((null buffer)              (cons nil nil))
   ((eq buffer t)              (cons (current-buffer) 'mix))
   ((eq buffer 0)              (cons nil nil))
   ((bufferp buffer)           (cons buffer 'mix))
   ((stringp buffer)           (cons (get-buffer-create buffer) 'mix))
   ((consp buffer)
    (let* ((sb (car buffer))
           (eb (cadr buffer))
           (so (cond ((null sb) nil)
                     ((eq sb t) (current-buffer))
                     ((bufferp sb) sb)
                     ((stringp sb) (get-buffer-create sb))))
           (se (cond ((null eb) nil)
                     ((eq eb t) 'mix)
                     ((bufferp eb) eb)
                     ((stringp eb) eb))))
      (cons so se)))
   (t (cons (current-buffer) 'mix))))

(defun angelia-client-files--process-file (host remote-dir args)
  "Implement `process-file' for an angelia `default-directory'.
ARGS is (PROGRAM &optional INFILE BUFFER DISPLAY &rest CMDARGS)."
  (let* ((program (nth 0 args))
         (infile  (nth 1 args))
         (buffer  (nth 2 args))
         (_display (nth 3 args))
         (cmdargs (nthcdr 4 args))
         (stdin (cond
                 ((null infile) nil)
                 ((stringp infile)
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally infile)
                    (buffer-string)))
                 ((consp infile)
                  ;; (FILE) form means same as FILE; (FILE BEG END) is a buffer
                  ;; range -- skip for now.
                  (let ((f (car infile)))
                    (when (stringp f)
                      (with-temp-buffer
                        (set-buffer-multibyte nil)
                        (insert-file-contents-literally f)
                        (buffer-string)))))
                 (t nil)))
         (dest (angelia-client-files--resolve-bufferspec buffer))
         (out-buf (car dest))
         (err-dest (cdr dest))
         (argv (cons program cmdargs))
         (angelia-client--read-only
          (or (not process-file-side-effects)
              (angelia-client-git--query-p argv)))
         (result (or (and (null stdin) (angelia-client-git--take host remote-dir argv))
                     (progn
                       (angelia-client-git--run-ahead host remote-dir argv)
                       (if angelia-client--read-only
                           (angelia-client--call-again
                            host (lambda ()
                                   (angelia-client--exec host argv :cwd remote-dir
                                                         :stdin stdin)))
                         (angelia-client--exec host argv :cwd remote-dir
                                               :stdin stdin)))))
         (exit (plist-get result :exit))
         (signal (plist-get result :signal))
         (stdout (plist-get result :stdout))
         (stderr (plist-get result :stderr)))
    (when (and out-buf (> (length stdout) 0))
      (with-current-buffer out-buf
        (insert (decode-coding-string stdout 'utf-8 t))))
    (when (> (length stderr) 0)
      (cond
       ((stringp err-dest)
        (let ((coding-system-for-write 'binary))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert stderr)
            (write-region (point-min) (point-max) err-dest nil 'silent))))
       ((bufferp err-dest)
        (with-current-buffer err-dest
          (insert (decode-coding-string stderr 'utf-8 t))))
       ((and (eq err-dest 'mix) out-buf)
        (with-current-buffer out-buf
          (insert (decode-coding-string stderr 'utf-8 t))))))
    (cond ((and signal (not (eq signal :null)))
           (format "signal: %s" signal))
          ((integerp exit) exit)
          (t -1))))

(defun angelia-client-files--start-file-process (host remote-dir args)
  "Implement `start-file-process' for an angelia `default-directory'.
ARGS is (NAME BUFFER PROGRAM &rest CMDARGS).  Returns a process object."
  (let* ((name    (nth 0 args))
         (buffer  (nth 1 args))
         (program (nth 2 args))
         (cmdargs (nthcdr 3 args))
         (buf (cond ((null buffer) nil)
                    ((bufferp buffer) buffer)
                    ((stringp buffer) (get-buffer-create buffer))
                    (t nil))))
    (angelia-client--exec-async host (cons program cmdargs) buf name
                                :cwd remote-dir)))

;; ---------------------------------------------------------------------------
;; Main dispatcher + registration.

(defun angelia-client-files--default (operation args)
  "Run OPERATION/ARGS with the Angelia handler temporarily suppressed."
  (let ((inhibit-file-name-handlers
         (cons 'angelia-client-files--handler
               (and (eq inhibit-file-name-operation operation)
                    inhibit-file-name-handlers)))
        (inhibit-file-name-operation operation))
    (apply operation args)))

(defun angelia-client-files--ensure-connection (host)
  "Connect to HOST when no live connection exists yet.
Auto-connect on first file-handler use is what makes `C-x C-f
/@angelia:HOST:/path' feel transparent: the user doesn't need to do
`M-x angelia-client-connect' separately."
  (unless (angelia-client--existing-live-connection host)
    (angelia-client--log "file-handler auto-connect to %s" host)
    (angelia-client--ready host)))

(defun angelia-client-files--handler (operation &rest args)
  "Dispatch OPERATION on ARGS for Angelia (`/@angelia:HOST:/...') paths.
Errors the server reports about a file become the ordinary Emacs file errors,
which callers such as `find-file' know how to handle."
  (condition-case err
      (apply #'angelia-client-files--dispatch operation args)
    (jsonrpc-error
     (let ((kind (angelia-client-files--error-kind err)))
       (if (memq kind '(file-missing permission-denied file-already-exists
                        file-error))
           (signal kind
                   (list (or (alist-get 'jsonrpc-error-message (cdr err)) "")
                         (or (cl-find-if #'stringp args) "")))
         (signal (car err) (cdr err)))))))

(defun angelia-client-files--dispatch (operation &rest args)
  "Perform OPERATION on ARGS for `angelia-client-files--handler'.
Unrecognized operations fall through to the default handler chain."
  ;; A handful of operations are called by Emacs C code with a buffer (or
  ;; another non-string argument) instead of the file path -- they reach us
  ;; only because the buffer's `buffer-file-name' is an Angelia URL.  Handle
  ;; those first so the path-extraction logic below doesn't misfire.
  (cond
   ((eq operation 'verify-visited-file-modtime)
    ;; Without an interceptor, Emacs would `stat' the literal `/@angelia:...'
    ;; string on the local fs and conclude the buffer is out-of-date.  Compare
    ;; the recorded remote mtime against the file's current remote mtime so an
    ;; external edit is actually detected (not silently clobbered).
    (angelia-client-files--verify-visited-modtime (car args)))
   ;; `file-notify-rm-watch' / `file-notify-valid-p' are dispatched with the
   ;; opaque DESCRIPTOR (not a path), so they must be handled before the
   ;; path-extraction below -- which would otherwise find no angelia string and
   ;; delegate.  `file-notify-add-watch' carries the directory path and is
   ;; handled in the main cond.
   ((eq operation 'file-notify-rm-watch)
    (angelia-client-files--rm-watch (nth 0 args)))
   ((eq operation 'file-notify-valid-p)
    (angelia-client-files--valid-watch-p (nth 0 args)))
   ((and (eq operation 'make-auto-save-file-name)
         angelia-client-files-auto-save-directory
         buffer-file-name)
    (angelia-client-files--auto-save-name))
   (t
  (let* ((first-path (cl-find-if (lambda (a)
                                   (and (stringp a)
                                        (string-prefix-p
                                         angelia-client-files--prefix a)))
                                 args))
         (parsed (and first-path (angelia-client-files--parse first-path)))
         ;; A small set of operations carry no angelia path in `args' --
         ;; they reach us only because `default-directory' is an angelia
         ;; URL.  For those (and ONLY those) we resolve the connection via
         ;; `default-directory'.  Path-arg ops must NOT fall through to
         ;; `dd-parsed', or a probe like `(file-directory-p "/@angelia:H:")'
         ;; (no path component) would send a nil `path' to the server.
         (dd-op (memq operation
                      '(process-file start-file-process shell-command
                        make-process exec-path
                        temporary-file-directory
                        unhandled-file-name-directory
                        make-nearby-temp-file file-remote-p)))
         (dd-parsed (and dd-op (not parsed)
                         (stringp default-directory)
                         (angelia-client-files--parse default-directory)))
         (effective (or parsed dd-parsed))
         (host (car effective))
         (remote (cdr parsed))
         (remote-dir (or remote (cdr dd-parsed))))
    (angelia-client--log
     "file-handler op=%s path=%s host=%s remote=%s dd=%s"
     operation first-path host remote default-directory)
    (cond
     ((not effective)
      ;; No recognizable Angelia path here -- delegate so the URL syntax
      ;; itself is parseable by ordinary code paths.
      (angelia-client-files--default operation args))
     ((and (not (memq operation
                      '(process-file start-file-process shell-command
                        make-process exec-path
                        temporary-file-directory
                        unhandled-file-name-directory
                        make-nearby-temp-file file-remote-p
                        expand-file-name)))
           (null remote))
      ;; The path arg parsed only as far as `/@angelia:HOST:' with no
      ;; remote component -- nothing useful to send.  Treat like
      ;; \"directory above the root\" and delegate.
      (angelia-client-files--default operation args))
     ((progn
        ;; Questions about the name alone must not open a connection: Emacs
        ;; asks them while it starts ssh, and packages ask them all the time.
        (unless (memq operation '(expand-file-name file-remote-p file-truename
                                  file-equal-p unhandled-file-name-directory
                                  temporary-file-directory
                                  ;; Editing must not wait for a connection.
                                  lock-file unlock-file
                                  make-process))
          (angelia-client-files--ensure-connection host))
        nil)
      ;; Unreachable; the form above is only here to gate every branch below
      ;; on the connection being live.
      nil)
     ((eq operation 'insert-file-contents)
      (angelia-client-files--insert-file-contents host remote args))
     ((eq operation 'write-region)
      (angelia-client-files--write-region host remote args))
     ((eq operation 'file-local-copy)
      (angelia-client-files--file-local-copy host remote first-path))
     ((eq operation 'file-exists-p)
      (angelia-client-files--stat-p host remote :exists))
     ((eq operation 'file-directory-p)
      (angelia-client-files--stat-p host remote :directory))
     ((eq operation 'file-accessible-directory-p)
      (angelia-client-files--stat-p host remote :accessible_directory))
     ((eq operation 'file-readable-p)
      (angelia-client-files--stat-p host remote :readable))
     ((eq operation 'file-writable-p)
      (angelia-client-files--stat-p host remote :writable))
     ((eq operation 'file-executable-p)
      (angelia-client-files--executable-p host remote))
     ((eq operation 'file-regular-p)
      (angelia-client-files--stat-p host remote :regular))
     ((eq operation 'file-symlink-p)
      (let ((type (car (angelia-client-files--file-attributes host remote))))
        (and (stringp type) type)))
     ((eq operation 'exec-path)
      (append (car (angelia-client-files--path-index host)) nil))
     ((eq operation 'make-process)
      (angelia-client-files--make-process host remote-dir args))
     ((eq operation 'file-equal-p)
      ;; Two files are equal iff same host + same normalized remote path.  The
      ;; default delegation wrongly returns t for any two angelia paths (it
      ;; stats the literal URLs locally), so we must answer here.
      (let ((other (angelia-client-files--parse (nth 1 args))))
        (and other (equal host (car other))
             (equal (angelia-client-files--normalize-remote remote)
                    (angelia-client-files--normalize-remote (cdr other))))))
     ((eq operation 'file-newer-than-file-p)
      (angelia-client-files--file-newer-than (nth 0 args) (nth 1 args)))
     ((eq operation 'access-file)
      ;; Signal like the local primitive when the file is not accessible.
      (unless (angelia-client-files--stat-p host remote :readable 'fresh)
        (signal 'file-missing (list (or (nth 1 args) "Opening input file")
                                    (nth 0 args))))
      nil)
     ((eq operation 'file-system-info)
      (angelia-client-files--system-info host remote))
     ((eq operation 'lock-file)
      (angelia-client-files--lock host remote (nth 0 args)))
     ((eq operation 'unlock-file)
      (angelia-client-files--unlock host remote))
     ((eq operation 'file-locked-p)
      (angelia-client-files--locked-p host remote))
     ((eq operation 'file-attributes)
      (angelia-client-files--file-attributes host remote nil (nth 1 args)))
     ((eq operation 'file-modes)
      (angelia-client-files--file-modes host remote))
     ((eq operation 'set-file-modes)
      (let ((mode (nth 1 args))
            (p (angelia-client-files--params "path" remote)))
        (when (integerp mode) (puthash "mode" mode p))
        (angelia-client-call host 'file/set-modes p)
        nil))
     ((eq operation 'set-file-times)
      (let* ((time (nth 1 args))
             (epoch (and time (float-time time)))
             (p (angelia-client-files--params "path" remote)))
        (when (numberp epoch) (puthash "time" epoch p))
        (angelia-client-call host 'file/set-times p)
        nil))
     ((eq operation 'directory-files)
      (angelia-client-files--directory-files host remote args))
     ((eq operation 'directory-files-and-attributes)
      (angelia-client-files--directory-files-and-attributes host remote args))
     ((eq operation 'file-name-all-completions)
      (let ((file (nth 0 args)))
        (angelia-client-files--completions host remote file)))
     ((eq operation 'file-name-completion)
      (let* ((file (nth 0 args))
             (pred (nth 2 args))
             (cands (angelia-client-files--completions host remote file)))
        (try-completion file (mapcar #'list cands) pred)))
     ((eq operation 'make-directory)
      (angelia-client-files--make-directory host remote args))
     ((eq operation 'delete-file)
      (angelia-client-files--delete-file host remote))
     ((eq operation 'delete-directory)
      (angelia-client-files--delete-directory host remote (nth 1 args)))
     ((eq operation 'copy-file)
      (angelia-client-files--two-path-op
       'file/copy host remote (nth 1 args) args 2))
     ((eq operation 'rename-file)
      (angelia-client-files--two-path-op
       'file/rename host remote (nth 1 args) args 2))
     ((eq operation 'make-symbolic-link)
      (let* ((target (nth 0 args))
             (link (nth 1 args))
             (ok (nth 2 args))
             (link-parsed (angelia-client-files--parse link))
             (p (make-hash-table :test #'equal)))
        (unless link-parsed
          (error "angelia: link path must be an angelia URL"))
        (puthash "target" target p)
        (puthash "linkpath" (cdr link-parsed) p)
        (when ok (puthash "ok-if-exists" t p))
        (angelia-client-call (car link-parsed) 'file/symlink p)
        nil))
     ((eq operation 'insert-directory)
      (angelia-client-files--insert-directory host remote args))
     ((eq operation 'file-notify-add-watch)
      ;; ARGS is (DIR FLAGS CALLBACK): filenotify already reduced a file watch
      ;; to its parent directory, which is what `remote' is here.
      (angelia-client-files--add-watch host remote (nth 1 args) (nth 2 args)))
     ((eq operation 'process-file)
      (angelia-client-files--process-file host remote-dir args))
     ((eq operation 'start-file-process)
      (angelia-client-files--start-file-process host remote-dir args))
     ((eq operation 'shell-command)
      ;; Route shell-command via process-file using the user's `shell-file-name'
      ;; on the remote.  Magit and many other packages rely on this.
      (let* ((cmd (nth 0 args))
             (out (nth 1 args))
             (err (nth 2 args))
             ;; ERROR-BUFFER is a buffer or buffer name; hand the buffer
             ;; object to the cons spec so `--resolve-bufferspec' routes
             ;; stderr there instead of dropping it.
             (buffer-spec (if err
                              (list (or out t) (get-buffer-create err))
                            (or out t))))
        (angelia-client-files--process-file
         host remote-dir
         (list shell-file-name nil buffer-spec nil
               shell-command-switch cmd))))
     ((eq operation 'file-remote-p)
      ;; (file-remote-p FILE &optional IDENTIFICATION CONNECTED).  Without
      ;; IDENTIFICATION, return the prefix that names the connection: magit
      ;; uses it as a key to decide "is this remote at all and which one".
      (when (or (memq (nth 2 args) '(nil never))
                (angelia-client--existing-live-connection host))
        (pcase (nth 1 args)
          ('method "angelia")
          ('host host)
          ('localname (cdr effective))
          ((or 'user 'hop) nil)
          (_ (concat angelia-client-files--prefix host ":")))))
     ((eq operation 'set-visited-file-modtime)
      ;; Emacs only asks when no time was given: record the current one.
      (angelia-client-files--set-modtime
       (angelia-client-files--content-mtime host remote)))
     ((eq operation 'unhandled-file-name-directory)
      ;; Some local routines need a chdir-able directory (dired does this
      ;; for its buffer's `default-directory').  We don't have a remote
      ;; chdir, but pointing at the local /tmp is what TRAMP does and works
      ;; in practice -- the buffer's logical default-directory remains
      ;; angelia, only the OS-level cwd of the process tree falls back.
      temporary-file-directory)
     ((eq operation 'temporary-file-directory)
      (angelia-client-files--make-path host "/tmp/"))
     ((eq operation 'make-nearby-temp-file)
      ;; (make-nearby-temp-file PREFIX &optional DIR-FLAG SUFFIX) -- create
      ;; a temp file living on the same host as the surrounding code so
      ;; subsequent ops (chmod, rename) don't cross the boundary.
      (let* ((prefix (nth 0 args))
             (dir-flag (nth 1 args))
             (suffix (nth 2 args))
             (argv (append
                    (list "mktemp")
                    (when dir-flag (list "-d"))
                    (list (concat "/tmp/" prefix "XXXXXX"
                                  (or suffix "")))))
             (result (angelia-client--exec host argv))
             (name (string-trim (plist-get result :stdout))))
        (angelia-client-files--make-path host name)))
     ((eq operation 'expand-file-name)
      ;; (expand-file-name NAME &optional DIR).  Shapes we handle:
      ;;   (a) NAME is an angelia URL                -> clean up its remote part
      ;;   (b) NAME is relative, DIR is angelia URL  -> resolve NAME against DIR
      ;;       and re-wrap with the same host
      ;;   (c) NAME is absolute non-angelia          -> delegate; absolute
      ;;       local paths must stay local even when DIR is angelia, otherwise
      ;;       Emacs's loader (autoload of `dired-aux' etc.) tries to read
      ;;       `/@angelia:HOST:/usr/share/emacs/...' and signals file-missing.
      ;;   (d) nothing angelia in either argument     -> delegate
      (let* ((name (nth 0 args))
             (dir  (or (nth 1 args) default-directory))
             (name-parsed (and (stringp name)
                               (angelia-client-files--parse name)))
             (name-absolute-p (and (stringp name)
                                   (> (length name) 0)
                                   (eq (aref name 0) ?/)))
             (dir-parsed  (and (not name-parsed)
                               (not name-absolute-p)
                               (stringp dir)
                               (angelia-client-files--parse dir))))
        (cond
         (name-parsed
          (angelia-client-files--make-path
           (car name-parsed)
           (angelia-client-files--normalize-remote (cdr name-parsed))))
         ;; Emacs's own files are always local (see the function).
         ((and dir-parsed (angelia-client-files--local-emacs-file name)))
         ;; Any other `~...' relative to an angelia DIR is home-relative on the
         ;; REMOTE host: wrap it verbatim (the remote expands the tilde).
         ;; Joining it would run it through the local `expand-file-name',
         ;; which substitutes the LOCAL home directory.
         ((and dir-parsed (string-prefix-p "~" name))
          (angelia-client-files--make-path (car dir-parsed) name))
         (dir-parsed
          (angelia-client-files--make-path
           (car dir-parsed)
           (angelia-client-files--join-remote name (cdr dir-parsed))))
         (t
          (angelia-client-files--default operation args)))))
     ((eq operation 'file-truename)
      ;; Remote symlinks are not followed yet (no RPC for that).  Returning
      ;; the path unchanged is safe; find-file will not second-guess it.
      first-path)
     (t
      (angelia-client--log "file-handler delegating: %s" operation)
      (angelia-client-files--default operation args))))))) ; close outer cond

;;;###autoload
(defun angelia-client-files-install ()
  "Add the Angelia file-name-handler to `file-name-handler-alist'.
Safe to call multiple times."
  (interactive)
  (unless (rassq 'angelia-client-files--handler file-name-handler-alist)
    (add-to-list 'file-name-handler-alist
                 (cons (concat "\\`" (regexp-quote
                                      angelia-client-files--prefix))
                       #'angelia-client-files--handler))))

(angelia-client-files-install)

(provide 'angelia-client-files)
;;; angelia-client-files.el ends here
