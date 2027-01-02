;;; -*- lexical-binding: t; -*-
;;; test-remote.el --- End-to-end behaviour on any host, in one directory

;; These tests touch the target only through Angelia, so they run against a real
;; host as well as against localhost:
;;
;;   make test-remote HOST=myhost            # works in a fresh dir under /tmp
;;   make test-remote HOST=myhost DIR=/scratch/me
;;
;; Everything they create lives in one new directory, which is deleted at the
;; end.  (The tmux / screen tests also start one session each and kill it.)

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'filenotify)
(require 'test-helpers)
(require 'angelia-client)
(require 'angelia-client-files)
(require 'angelia-client-proc)

(defconst angelia-tests--remote-host (or (getenv "ANGELIA_TEST_HOST") "localhost"))
(defconst angelia-tests--remote-parent (or (getenv "ANGELIA_TEST_DIR") "/tmp"))

(defun angelia-tests--url (path)
  (concat "/@angelia:" angelia-tests--remote-host ":" path))

(defun angelia-tests--sh (command)
  "Run COMMAND in a remote shell; return its trimmed stdout as raw bytes."
  (let ((r (angelia-client--exec angelia-tests--remote-host
                                 (list "sh" "-c" command))))
    (should (equal 0 (plist-get r :exit)))
    (string-trim-right (plist-get r :stdout) "\n")))

(defmacro angelia-tests--in-remote-dir (var &rest body)
  "Bind VAR to a new remote directory (no trailing slash) and run BODY."
  (declare (indent 1))
  `(let ((,var nil)
         (inhibit-message t))
     (angelia-tests-ensure-no-connections)
     (with-angelia-connection angelia-tests--remote-host _conn
       (setq ,var (angelia-tests--sh
                   (format "mktemp -d %s/angelia-remote-XXXXXX"
                           angelia-tests--remote-parent)))
       (should (string-match-p "/angelia-remote-[^/]+\\'" ,var))
       (unwind-protect (progn ,@body)
         (delete-directory (angelia-tests--url ,var) t)))))

(defmacro angelia-tests--visiting (url &rest body)
  "Visit URL, run BODY in its buffer, and kill the buffer without asking."
  (declare (indent 1))
  `(let ((buf (find-file-noselect ,url)))
     (unwind-protect (with-current-buffer buf ,@body)
       (when (buffer-live-p buf)
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf)))))

(defmacro angelia-tests--count-requests (&rest body)
  "Run BODY; return the methods of all blocking requests it made, in order."
  `(let* ((methods '())
          (spy (lambda (_conn method &rest _) (push method methods))))
     (advice-add 'angelia-client--request :before spy)
     (unwind-protect (progn ,@body)
       (advice-remove 'angelia-client--request spy))
     (nreverse methods)))

(defmacro angelia-tests--within (seconds &rest body)
  "Run BODY and require that it took less than SECONDS."
  (declare (indent 1))
  `(let ((t0 (float-time)))
     (prog1 (progn ,@body)
       (should (< (- (float-time) t0) ,seconds)))))

;; ---------------------------------------------------------------------------
;; Freezes and hangs.

(ert-deftest test-remote-nested-request-from-callback ()
  "A session callback can make a request of its own."
  (angelia-tests--in-remote-dir dir
    (let ((seen '()) (ended nil) (p (make-hash-table :test #'equal)))
      (puthash "count" 3 p)
      (angelia-tests--within 10
        (angelia-client-open-session
         angelia-tests--remote-host 'session/echo p
         (lambda (_kind params)
           (push (cons (plist-get params :index)
                       (file-exists-p (angelia-tests--url dir)))
                 seen))
         :on-end (lambda (_) (setq ended t)))
        (with-timeout (20) (while (not ended) (accept-process-output nil 0.05))))
      (should (equal '((0 . t) (1 . t) (2 . t)) (nreverse seen))))))

(ert-deftest test-remote-nested-request-while-waiting ()
  "A request made while another waits neither loses nor delays either reply.
The timers fire inside the outer wait, so the outer reply arrives while the
inner request is still waiting for its own."
  (angelia-tests--in-remote-dir dir
    (dotimes (_ 5)
      (let ((inner nil))
        (run-at-time 0 nil
                     (lambda ()
                       (setq inner (angelia-client-call
                                    angelia-tests--remote-host 'server/ping))))
        (angelia-tests--within 5
          (should (file-attributes (angelia-tests--url dir)))
          (angelia-client--note-change)
          (with-timeout (5) (while (not inner) (accept-process-output nil 0.05)))
          (should (plist-get inner :pong)))))))

(ert-deftest test-remote-fast-commands-lose-no-events ()
  "Output and exit that arrive together with the reply are not left unread."
  (angelia-tests--in-remote-dir dir
    (let ((default-directory (angelia-tests--url (concat dir "/"))))
      (angelia-tests--within 20
        (dotimes (i 20)
          (with-temp-buffer
            (should (equal 0 (process-file "echo" nil t nil (number-to-string i))))
            (should (equal (format "%d\n" i) (buffer-string)))))))))

(ert-deftest test-remote-connect-from-remote-directory ()
  "Connecting from a buffer that lives on the unconnected host itself works."
  (angelia-tests-ensure-no-connections)
  (unwind-protect
      (let ((default-directory (angelia-tests--url "/tmp/"))
            (max-lisp-eval-depth 1600))
        (should (angelia-client-connect angelia-tests--remote-host)))
    (angelia-tests-ensure-no-connections)))

(ert-deftest test-remote-exit-with-modified-buffer ()
  "Emacs exits promptly with a modified, locked remote buffer, and unlocks it."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh (format "echo x > %s/f" dir))
    (angelia-tests--within 20
      (should
       (equal 0
              (call-process
               (expand-file-name invocation-name invocation-directory) nil nil nil
               "-Q" "--batch" "-L" angelia-tests--lisp-dir "-l" "angelia-client"
               "--eval"
               (format "%S"
                       `(progn
                          (setq angelia-client-files-enable-locks t)
                          (find-file ,(angelia-tests--url (concat dir "/f")))
                          (insert "changed")
                          (unless (file-locked-p buffer-file-name) (kill-emacs 9))
                          (kill-emacs 0)))))))
    (should (equal "f" (angelia-tests--sh (format "ls -A %s" dir))))))

(ert-deftest test-remote-connect-is-one-ssh-login ()
  "With a current server file on the host, connecting starts ssh once."
  (angelia-tests-ensure-no-connections)
  (unwind-protect
      (let ((angelia-client--remote-shell-family (make-hash-table :test #'equal))
            (extra 0))
        (angelia-client-deploy angelia-tests--remote-host)
        (clrhash angelia-client--remote-shell-family)
        (cl-letf* ((orig (symbol-function 'angelia-client--ssh-run-raw))
                   ((symbol-function 'angelia-client--ssh-run-raw)
                    (lambda (&rest args) (cl-incf extra) (apply orig args))))
          (angelia-client-connect angelia-tests--remote-host))
        (should (= 0 extra))
        ;; The server told us its shell, so nothing has to probe for it later.
        (should (gethash angelia-tests--remote-host
                         angelia-client--remote-shell-family)))
    (angelia-tests-ensure-no-connections)))

(ert-deftest test-remote-unreachable-is-not-missing ()
  "When the link is gone and cannot come back, existence checks signal."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh (format "echo precious > %s/f" dir))
    (let ((url (angelia-tests--url (concat dir "/f"))))
      (angelia-tests--visiting url
        (let ((angelia-client-reconnect-max-attempts 0))
          (delete-process (angelia-client--conn-process
                           (angelia-client-connection angelia-tests--remote-host)))
          (cl-letf (((symbol-function 'angelia-client-connect)
                     (lambda (&rest _) (error "host is down"))))
            (should-error (file-exists-p url))
            (should-error (file-attributes url))
            (should-error (verify-visited-file-modtime buf))
            (should-error (revert-buffer t t))
            (should (equal "precious\n" (buffer-string))))
          ;; Automatic attempts pause for a few seconds; this one does not.
          (angelia-client-connect angelia-tests--remote-host))))))

;; ---------------------------------------------------------------------------
;; Round trips.  Each request costs one on a slow link.

(defun angelia-tests--git-dir (dir)
  "Make DIR on the test host a repository with src/{a,b}.txt committed."
  (angelia-tests--sh
   (format (concat "cd %s && git init -q . && mkdir src && echo 1 > src/a.txt"
                   " && echo 1 > src/b.txt && git add . && git -c user.name=t"
                   " -c user.email=t@example.com commit -qm x && echo 2 > src/b.txt"
                   " && echo new > src/new.txt")
           dir)))

(ert-deftest test-remote-open-and-save-take-few-requests ()
  "Opening and saving a file in a git repository does not ask one by one."
  (angelia-tests--in-remote-dir dir
    (skip-unless (equal "yes" (angelia-tests--sh "command -v git >/dev/null && echo yes || :")))
    (angelia-tests--git-dir dir)
    (let ((url (angelia-tests--url (concat dir "/src/a.txt"))) buf)
      (unwind-protect
          (progn
            (should (<= (length (angelia-tests--count-requests
                                 (setq buf (find-file-noselect url))))
                        4))
            (with-current-buffer buf
              (should (string-prefix-p " Git" vc-mode))
              (insert "x")
              (should (<= (length (angelia-tests--count-requests (save-buffer))) 4))
              (should (eq 'edited (vc-state buffer-file-name)))))
        (when buf (kill-buffer buf))))))

(ert-deftest test-remote-version-control-state ()
  "Results that were sent ahead belong to the right file and are up to date."
  (angelia-tests--in-remote-dir dir
    (skip-unless (equal "yes" (angelia-tests--sh "command -v git >/dev/null && echo yes || :")))
    (angelia-tests--git-dir dir)
    (pcase-dolist (`(,name ,state) '(("a.txt" up-to-date) ("b.txt" edited)
                                     ("new.txt" nil) ("a.txt" up-to-date)))
      (angelia-tests--visiting (angelia-tests--url (concat dir "/src/" name))
        (should (eq state (and (vc-backend buffer-file-name)
                               (vc-state buffer-file-name))))))
    ;; A commit behind our back shows when the file is opened again.
    (angelia-tests--sh (format "cd %s && git checkout -q -b other" dir))
    (angelia-tests--visiting (angelia-tests--url (concat dir "/src/a.txt"))
      (should (string-match-p "other" vc-mode)))))

(ert-deftest test-remote-files-near-an-opened-one ()
  "What the client concludes about files near an opened one is true."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh
     (format (concat "cd %s && mkdir -p p/.git p/sub p/.Odd && ln -s .git p/.editorconfig"
                     " && ln -s nowhere p/.projectile && echo x > p/sub/f")
             dir))
    (let ((url (lambda (name) (angelia-tests--url (concat dir "/p/" name)))))
      (angelia-tests--visiting (funcall url "sub/f")
        (should-not
         (angelia-tests--count-requests
          (should (file-directory-p (funcall url ".git")))
          (should (file-directory-p (funcall url ".git/")))
          (should (file-directory-p (funcall url ".editorconfig")))
          (should (equal ".git" (file-symlink-p (funcall url ".editorconfig"))))
          (should-not (file-exists-p (funcall url "sub/.git")))
          (should-not (file-exists-p (funcall url "sub/CVS/Entries")))
          (should-not (file-attributes (funcall url ".bzr/checkout/format")))
          (should-not (file-readable-p (funcall url ".dir-locals.el")))
          (should-not (file-exists-p (funcall url ".projectile")))))
        ;; These are not for the client to decide.
        (should
         (equal '(file/stat file/stat file/stat)
                (angelia-tests--count-requests
                 (should (file-writable-p (funcall url ".bzr")))
                 (should-not (file-exists-p (funcall url "other")))
                 (should-not (file-exists-p (funcall url ".odd"))))))
        ;; Our own changes count at once.
        (make-directory (funcall url "sub/.git"))
        (should (file-exists-p (funcall url "sub/.git")))
        ;; So do those of a command.
        (let ((default-directory (funcall url "")))
          (process-file "mkdir" nil nil nil ".bzr"))
        (should (file-exists-p (funcall url ".bzr")))))))

(ert-deftest test-remote-similar-files-are-not-the-same ()
  "Two files of equal size and time are visited in two buffers."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh
     (format (concat "cd %s && echo a > a && echo b > b && ln a hard"
                     " && touch -t 202601010101.01 a b")
             dir))
    (angelia-tests--visiting (angelia-tests--url (concat dir "/a"))
      (let ((a buf))
        (angelia-tests--visiting (angelia-tests--url (concat dir "/b"))
          (should-not (eq a buf))
          (should (equal "b\n" (buffer-string))))
        ;; The same file under another name is recognized.
        (angelia-tests--visiting (angelia-tests--url (concat dir "/hard"))
          (should (eq a buf)))))))

;; ---------------------------------------------------------------------------
;; File contents.

(ert-deftest test-remote-create-new-file ()
  "Visiting a missing file gives an empty buffer; saving it creates the file."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--visiting (angelia-tests--url (concat dir "/new.txt"))
      (should (equal "" (buffer-string)))
      (should-not (file-exists-p buffer-file-name))
      (insert "hello\n")
      (save-buffer)
      (should (verify-visited-file-modtime buf)))
    (should (equal "hello" (angelia-tests--sh (format "cat %s/new.txt" dir))))
    ;; Same permissions as any other program would have given it.
    (should (equal (angelia-tests--sh
                    (format "touch %s/ref; ls -l %s/ref | cut -c1-10" dir dir))
                   (angelia-tests--sh (format "ls -l %s/new.txt | cut -c1-10" dir))))))

(ert-deftest test-remote-new-file-that-appears ()
  "A file that somebody else creates meanwhile counts as changed on disk."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--visiting (angelia-tests--url (concat dir "/race.txt"))
      (should (verify-visited-file-modtime buf))
      (angelia-tests--sh (format "echo theirs > %s/race.txt" dir))
      (should-not (verify-visited-file-modtime buf)))))

(ert-deftest test-remote-save-keeps-mode-and-links ()
  "Saving keeps permissions, follows symlinks and does not break hard links."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh
     (format "cd %s && echo old > real && chmod 751 real && ln -s real soft && ln real hard" dir))
    (dolist (case '(("soft" . "via-soft") ("real" . "via-real")))
      (angelia-tests--visiting (angelia-tests--url (concat dir "/" (car case)))
        (erase-buffer) (insert (cdr case) "\n") (save-buffer))
      (should (equal (cdr case) (angelia-tests--sh (format "cat %s/real" dir))))
      (should (equal (cdr case) (angelia-tests--sh (format "cat %s/hard" dir)))))
    (should (equal "real" (angelia-tests--sh (format "readlink %s/soft" dir))))
    (should (equal "-rwxr-x--x" (angelia-tests--sh
                                 (format "ls -l %s/real | cut -c1-10" dir))))
    ;; Without a hard link the file is replaced by rename: same rules.
    (angelia-tests--sh (format "rm %s/hard" dir))
    (angelia-tests--visiting (angelia-tests--url (concat dir "/soft"))
      (erase-buffer) (insert "renamed\n") (save-buffer))
    (should (equal "renamed" (angelia-tests--sh (format "cat %s/real" dir))))
    (should (equal "-rwxr-x--x" (angelia-tests--sh
                                 (format "ls -l %s/real | cut -c1-10" dir))))))

(ert-deftest test-remote-encodings-round-trip ()
  "Encodings and line endings are detected on read and kept on save."
  (angelia-tests--in-remote-dir dir
    (dolist (case '(("latin"  "-*- coding: latin-1 -*-\ncaf\\351\n" "café" iso-latin-1)
                    ("dos"    "one\\r\\ntwo\\r\\n" "one\ntwo" undecided-dos)
                    ("utf8"   "na\\303\\257ve \\346\\227\\245\n" "naïve 日" utf-8)))
      (pcase-let ((`(,name ,bytes ,text ,coding) case))
        (angelia-tests--sh (format "printf -- \"%s\" > %s/%s; cp %s/%s %s/want; printf \"%s\" >> %s/want"
                                   (string-replace "\n" "\\n" bytes)
                                   dir name dir name dir
                                   (if (equal name "dos") "x\\r\\n" "x\\n") dir))
        (angelia-tests--visiting (angelia-tests--url (concat dir "/" name))
          (should (string-search text (buffer-string)))
          (should (eq (coding-system-eol-type buffer-file-coding-system)
                      (if (equal name "dos") 1 0)))
          (unless (equal name "dos")
            (should (eq (coding-system-base buffer-file-coding-system)
                        (coding-system-base coding))))
          (goto-char (point-max))
          (insert "x\n")
          (save-buffer))
        (angelia-tests--sh (format "cmp %s/%s %s/want" dir name dir))))))

(ert-deftest test-remote-compressed-file ()
  "A .gz file is shown uncompressed and saved compressed."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh (format "echo packed | gzip > %s/f.txt.gz" dir))
    (auto-compression-mode 1)
    (angelia-tests--visiting (angelia-tests--url (concat dir "/f.txt.gz"))
      (should (equal "packed\n" (buffer-string)))
      (goto-char (point-max))
      (insert "more\n")
      (save-buffer))
    (should (equal "packed\nmore"
                   (angelia-tests--sh (format "gzip -dc %s/f.txt.gz" dir))))))

(ert-deftest test-remote-revert-and-append ()
  "`revert-buffer' picks up outside changes; `append-to-file' appends."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh (format "echo one > %s/f" dir))
    (angelia-tests--visiting (angelia-tests--url (concat dir "/f"))
      (angelia-tests--sh (format "echo two > %s/f" dir))
      (should-not (verify-visited-file-modtime buf))
      (revert-buffer t t)
      (should (equal "two\n" (buffer-string)))
      (should (verify-visited-file-modtime buf)))
    (write-region "three\n" nil (angelia-tests--url (concat dir "/f")) t 'silent)
    (should (equal "two\nthree" (angelia-tests--sh (format "cat %s/f" dir))))))

(ert-deftest test-remote-non-ascii-names ()
  "Non-ASCII text in a reply leaves the connection intact."
  (angelia-tests--in-remote-dir dir
    (let ((name "naïve-日本.txt"))
      (write-region "x" nil (angelia-tests--url (concat dir "/" name)) nil 'silent)
      (angelia-tests--within 10
        (dotimes (_ 3)
          (should (equal (list name)
                         (directory-files (angelia-tests--url dir) nil "txt")))))
      (should-error (delete-directory
                     (angelia-tests--url (concat dir "/fehlt-ü"))))
      (should (file-directory-p (angelia-tests--url dir))))))

;; ---------------------------------------------------------------------------
;; Watches, processes, terminals.

(ert-deftest test-remote-watch-reports-saves-once ()
  "A watch sees outside changes, and of our own save only the file itself."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh (format "echo x > %s/mine" dir))
    (let* ((events '())
           (names (lambda () (mapcar (lambda (e) (file-name-nondirectory (nth 2 e)))
                                     events)))
           (desc (file-notify-add-watch (angelia-tests--url dir) '(change)
                                        (lambda (e) (push e events)))))
      (unwind-protect
          (progn
            (angelia-tests--visiting (angelia-tests--url (concat dir "/mine"))
              (insert "y") (save-buffer))
            (angelia-tests--sh (format "echo z > %s/theirs" dir))
            (with-timeout (10)
              (while (not (member "theirs" (funcall names)))
                (accept-process-output nil 0.05)))
            (should (equal '("mine" "theirs")
                           (sort (delete-dups (funcall names)) #'string<))))
        (file-notify-rm-watch desc)))))

(ert-deftest test-remote-make-process ()
  "`make-process' with :file-handler runs on the remote host, in its directory."
  (angelia-tests--in-remote-dir dir
    (let ((default-directory (angelia-tests--url (concat dir "/"))))
      (with-temp-buffer
        (let ((proc (make-process :name "t" :buffer (current-buffer) :noquery t
                                  :sentinel #'ignore :file-handler t
                                  :command '("sh" "-c" "pwd; echo \"it's $1\"" "sh" "a b"))))
          (with-timeout (10) (while (process-live-p proc)
                               (accept-process-output proc 0.1)))
          (while (accept-process-output proc 0.05))
          (should (equal 0 (process-exit-status proc)))
          (should (equal (format "%s\nit's a b\n" dir) (buffer-string))))))))

(defun angelia-tests--attach (backend)
  "Start a persisted command under BACKEND, and check attaching and listing."
  (angelia-tests-ensure-no-connections)
  (with-angelia-connection angelia-tests--remote-host _conn
    (unless (equal 0 (plist-get (angelia-client--exec
                                 angelia-tests--remote-host
                                 (list "sh" "-c" (concat "command -v " backend)))
                                :exit))
      (ert-skip (concat "no " backend " on the host")))
    (let* ((name (format "remote-test-%d" (emacs-pid)))
           (out "")
           (handle (angelia-client-proc-start
                    angelia-tests--remote-host '("sh" "-c" "echo READY; sleep 60")
                    :persist name :backend backend :rows 24 :cols 80
                    :on-output (lambda (b) (setq out (concat out b))))))
      (unwind-protect
          (progn
            (with-timeout (10)
              (while (not (string-search "READY" out))
                (accept-process-output nil 0.05)))
            (should (string-search "READY" out))
            (should (angelia-client-proc-live-p handle))
            (should (cl-find name (angelia-client-proc-list-persisted
                                   angelia-tests--remote-host backend)
                             :key (lambda (s) (plist-get s :name)) :test #'equal)))
        (angelia-client-proc-kill-persisted angelia-tests--remote-host name backend)
        (angelia-client-proc-close handle)))))

(ert-deftest test-remote-tmux-attach () (angelia-tests--attach "tmux"))
(ert-deftest test-remote-screen-attach () (angelia-tests--attach "screen"))

;; ---------------------------------------------------------------------------
;; Request counts.

(ert-deftest test-remote-request-counts ()
  "Looking for programs, editing and saving stay cheap."
  (angelia-tests--in-remote-dir dir
    (angelia-tests--sh (format "echo x > %s/f" dir))
    (let ((default-directory (angelia-tests--url (concat dir "/"))))
      ;; What lsp-mode does for every server it knows.  The one status request
      ;; makes sure that the `sh' it found is not a directory.
      (should (equal '(server/path-index file/stat)
                     (angelia-tests--count-requests
                      (should (executable-find "sh" t))
                      (dotimes (i 60)
                        (should-not (executable-find (format "no-such-%d" i) t))))))
      ;; Repeated questions about one file.
      (angelia-client--note-change)
      (should (equal '(file/stat)
                     (angelia-tests--count-requests
                      (dotimes (_ 20)
                        (should (file-exists-p (angelia-tests--url (concat dir "/f"))))
                        (should (file-readable-p (angelia-tests--url (concat dir "/f"))))
                        (should (file-attributes (angelia-tests--url (concat dir "/f"))))))))
      (angelia-tests--visiting (angelia-tests--url (concat dir "/f"))
        ;; Locking is off by default, so a first edit asks nothing.
        (should-not (angelia-tests--count-requests (insert "y")))
        (should (<= (length (angelia-tests--count-requests (save-buffer))) 7))))))

;;; test-remote.el ends here
