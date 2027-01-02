;;; -*- lexical-binding: t; -*-
;;; test-resilience.el --- Lost links, shared logins, auto-save, parallel use

;; Runs against `ssh localhost'.  A lost link is simulated by killing the shared
;; ssh login, and a dead one by suspending it, so nothing needs root.

(require 'ert)
(require 'cl-lib)

(let ((lisp (expand-file-name "lisp" angelia-tests--project-root)))
  (add-to-list 'load-path lisp)
  (require 'angelia-client)
  (require 'angelia-client-proc))

(defconst angelia-tests--res-host "localhost")

(defmacro angelia-tests--res (dir &rest body)
  "Run BODY with DIR bound to a new directory, then disconnect."
  (declare (indent 1))
  `(progn
     (angelia-tests--res-reset)
     (angelia-tests-with-temp-dir ,dir
       (unwind-protect (progn ,@body)
         (angelia-tests--res-reset)))))

(defun angelia-tests--res-reset ()
  "Drop all connections."
  (dolist (host (delete-dups
                 (append (hash-table-keys angelia-client--connections)
                         (hash-table-keys angelia-client--links))))
    (angelia-client-disconnect host)))

(defun angelia-tests--res-url (path &optional host)
  (format "/@angelia:%s:%s" (or host angelia-tests--res-host) path))

(defun angelia-tests--res-master ()
  "Return the process of the shared ssh login."
  (angelia-client--master-process
   (gethash angelia-tests--res-host angelia-client--masters)))

(defun angelia-tests--res-cut ()
  "Cut the link as a network change does."
  (signal-process (angelia-tests--res-master) 'SIGKILL))

(defun angelia-tests--res-wait (pred seconds)
  "Wait until PRED holds, at most SECONDS; fail otherwise."
  (or (angelia-client--wait-until pred seconds nil)
      (ert-fail (format "timed out after %s s" seconds))))

(defun angelia-tests--res-server-pid ()
  (plist-get (angelia-client-call angelia-tests--res-host 'server/version) :pid))

(defun angelia-tests--res-pid-live-p (pid)
  (eq 0 (signal-process pid 0)))

;; ---------------------------------------------------------------------------
;; One login per host.

(ert-deftest test-resilience-one-login-for-everything ()
  "The server, remote processes and the health check share one ssh login."
  (angelia-tests--res dir
    (angelia-client-connect angelia-tests--res-host)
    (let ((master (angelia-tests--res-master))
          (default-directory (angelia-tests--res-url dir))
          (out ""))
      (should (process-live-p master))
      (let ((p (make-process :name "t" :command '("echo" "hi") :noquery t
                             :connection-type 'pipe :file-handler t
                             :filter (lambda (_p s) (setq out (concat out s))))))
        (should (member "ControlMaster=no" (process-command p)))
        (angelia-tests--res-wait (lambda () (string-match-p "hi" out)) 10))
      (should (eq master (angelia-tests--res-master)))
      (angelia-client-disconnect angelia-tests--res-host)
      (should-not (process-live-p master)))))

(ert-deftest test-resilience-sharing-off ()
  "Without a shared login everything still works."
  (angelia-tests--res dir
    (let ((angelia-client-share-ssh nil))
      (should (file-directory-p (angelia-tests--res-url dir)))
      (should-not (gethash angelia-tests--res-host angelia-client--masters))
      (angelia-tests--res-reset))))

;; ---------------------------------------------------------------------------
;; Lost links.

(ert-deftest test-resilience-cut-link-comes-back ()
  "After a cut, the next request waits a moment and then works."
  (angelia-tests--res dir
    (let ((url (angelia-tests--res-url dir)))
      (should (file-directory-p url))
      (angelia-tests--res-cut)
      (sleep-for 0.2)
      (let ((t0 (float-time)))
        (should (file-directory-p url))
        (should (< (- (float-time) t0) 3))))))

(ert-deftest test-resilience-dead-link-fails-fast ()
  "A link that is up but dead does not hold Emacs for long."
  (angelia-tests--res dir
    (let ((angelia-client-silence-limit 2)
          (angelia-client-files-cache-seconds 0) ; every question is a request
          (angelia-client-recovery-wait 1)
          (url (angelia-tests--res-url dir))
          (login (symbol-function 'angelia-client--start-master))
          master)
      (should (file-directory-p url))
      (sleep-for 0.3)
      (setq master (angelia-tests--res-master))
      (signal-process master 'SIGSTOP)
      (unwind-protect
          (let ((t0 (float-time)))
            (cl-letf (((symbol-function 'angelia-client--start-master)
                       (lambda (&rest _) (error "no network"))))
              (should-error (file-exists-p url))
              (should (< (- (float-time) t0) 6))
              (setq t0 (float-time))
              ;; From now on, at once, and never "no such file".
              (dotimes (_ 20) (should-error (file-exists-p url)))
              (should (< (- (float-time) t0) 0.5))
              (should (gethash angelia-tests--res-host angelia-client--links)))
            ;; The network works again: a new login replaces the dead one.
            (should (eq login (symbol-function 'angelia-client--start-master)))
            (angelia-tests--res-wait
             (lambda () (null (gethash angelia-tests--res-host angelia-client--links)))
             15)
            (should (file-directory-p url))
            (should-not (eq master (angelia-tests--res-master))))
        (when (process-live-p master)
          (signal-process master 'SIGCONT))))))

(ert-deftest test-resilience-dead-link-recovers-by-itself ()
  "When a silent link answers again, it is kept."
  (angelia-tests--res dir
    (let ((angelia-client-silence-limit 2)
          (angelia-client-files-cache-seconds 0) ; every question is a request
          (url (angelia-tests--res-url dir))
          (pid nil) master)
      (setq pid (progn (file-directory-p url) (angelia-tests--res-server-pid)))
      (sleep-for 0.3)
      (setq master (angelia-tests--res-master))
      (cl-letf (((symbol-function 'angelia-client--start-master)
                 (lambda (&rest _) (error "no network"))))
        (signal-process master 'SIGSTOP)
        (unwind-protect (should-error (file-exists-p url))
          (signal-process master 'SIGCONT))
        (angelia-tests--res-wait
         (lambda () (null (gethash angelia-tests--res-host angelia-client--links)))
         10)
        (should (file-directory-p url))
        (should (= pid (angelia-tests--res-server-pid)))))))

(ert-deftest test-resilience-long-request-is-not-silence ()
  "A server that is busy with one request does not count as a dead link."
  (angelia-tests--res dir
    (let ((angelia-client-silence-limit 1)
          (angelia-client-simulated-delay-ms 4000))
      (should (file-directory-p (angelia-tests--res-url dir)))
      (should-not (gethash angelia-tests--res-host angelia-client--links)))))

(ert-deftest test-resilience-lost-process-is-reported ()
  "A process whose server is gone reports its end instead of hanging."
  (angelia-tests--res dir
    (let* ((default-directory (angelia-tests--res-url dir))
           (ended nil) (running nil)
           (p (start-file-process "s" nil "sh" "-c" "echo running; sleep 60")))
      (set-process-sentinel p (lambda (_p e) (setq ended e)))
      (set-process-filter p (lambda (_p _s) (setq running t)))
      ;; Cut any earlier, and ssh would log in by itself.
      (angelia-tests--res-wait (lambda () running) 15)
      (angelia-tests--res-cut)
      (angelia-tests--res-wait (lambda () ended) 15)
      (should-not (process-live-p p)))))

;; ---------------------------------------------------------------------------
;; Auto-save.

(ert-deftest test-resilience-auto-save-and-recover ()
  "Unsaved edits are kept locally without the host, and can be recovered."
  (angelia-tests--res dir
    (angelia-tests-with-temp-dir saves
      (angelia-tests-write-file (concat dir "f.txt") "old\n")
      (let* ((angelia-client-files-auto-save-directory (concat saves "auto/"))
             (url (angelia-tests--res-url (concat dir "f.txt")))
             (buf (find-file-noselect url))
             auto)
        (unwind-protect
            (progn
              (with-current-buffer buf
                (auto-save-mode 1)
                (setq auto buffer-auto-save-file-name)
                (should (string-prefix-p (concat saves "auto/") auto))
                (should (= #o700 (file-modes (concat saves "auto/"))))
                (goto-char (point-max))
                (insert "unsaved\n")
                (cl-letf (((symbol-function 'angelia-client-call)
                           (lambda (&rest args) (error "remote call %S" args))))
                  (do-auto-save t t))
                (should (file-exists-p auto))
                (set-buffer-modified-p nil))
              ;; Emacs "crashes".  The host's clock may be ahead of ours.
              (let ((kill-buffer-hook nil))
                (with-current-buffer buf (setq buffer-auto-save-file-name nil))
                (kill-buffer buf))
              (set-file-times (concat dir "f.txt") (time-add nil 3600))
              (should (file-newer-than-file-p auto url))
              (setq buf (find-file-noselect url))
              (with-current-buffer buf
                (should (equal "old\n" (buffer-string)))
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                  (recover-this-file))
                (should (equal "old\nunsaved\n" (buffer-string)))
                (save-buffer)
                (should-not (file-exists-p auto))))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest test-resilience-auto-save-names ()
  "Different files get different auto-save files, whatever their name."
  (angelia-tests-with-temp-dir saves
    (let ((angelia-client-files-auto-save-directory saves)
          (name (lambda (path)
                  (with-temp-buffer
                    (setq buffer-file-name (angelia-tests--res-url path))
                    (prog1 (file-name-nondirectory (make-auto-save-file-name))
                      (setq buffer-file-name nil))))))
      (should-not (equal (funcall name "/a/b") (funcall name "/a!b")))
      (let* ((long (make-string 300 ?x))
             (one (funcall name (concat "/a/" long)))
             (two (funcall name (concat "/b/" long))))
        (should (< (string-bytes one) 255))
        (should-not (equal one two))))))

(ert-deftest test-resilience-newer-than-mixed ()
  "`file-newer-than-file-p' compares local with remote files correctly."
  (angelia-tests--res dir
    (let ((old (concat dir "old")) (new (concat dir "new")))
      (angelia-tests-write-file old "") (angelia-tests-write-file new "")
      (set-file-times old 1000000000)
      (should (file-newer-than-file-p new (angelia-tests--res-url old)))
      (should-not (file-newer-than-file-p old (angelia-tests--res-url new)))
      (should (file-newer-than-file-p (angelia-tests--res-url new) old))
      (should-not (file-newer-than-file-p (concat dir "none") (angelia-tests--res-url old)))
      (should (file-newer-than-file-p old (angelia-tests--res-url (concat dir "none")))))))

;; ---------------------------------------------------------------------------
;; The server that keeps running.

(ert-deftest test-resilience-persistent-continues ()
  "Processes and watches survive a cut link and no output is lost or repeated."
  (angelia-tests--res dir
    (let* ((angelia-client-persistent-server t)
           (default-directory (angelia-tests--res-url dir))
           (out "") (ended nil) (events 0)
           (pid (angelia-tests--res-server-pid))
           (p (start-file-process
               "count" nil "sh" "-c"
               "i=0; while [ $i -lt 60 ]; do echo $i; i=$((i+1)); sleep 0.05; done"))
           watch)
      (set-process-filter p (lambda (_p s) (setq out (concat out s))))
      (set-process-sentinel p (lambda (_p e) (setq ended e)))
      (setq watch (file-notify-add-watch default-directory '(change)
                                         (lambda (_e) (cl-incf events))))
      (dotimes (_ 2)
        (angelia-tests--res-wait (lambda () (> (length out) 8)) 5)
        (angelia-tests--res-cut)
        (sleep-for 0.3)
        (angelia-tests-write-file (concat dir "made-meanwhile") "x")
        (should (= pid (angelia-tests--res-server-pid))))
      (angelia-tests--res-wait (lambda () ended) 15)
      (should (equal ended "finished\n"))
      (should (equal out (mapconcat (lambda (i) (format "%d\n" i))
                                    (number-sequence 0 59) "")))
      (should (> events 0))
      (should (file-notify-valid-p watch))
      (file-notify-rm-watch watch)
      ;; Disconnecting on purpose ends the server.
      (angelia-client-disconnect angelia-tests--res-host)
      (angelia-tests--res-wait
       (lambda () (not (angelia-tests--res-pid-live-p pid))) 5))))

(ert-deftest test-resilience-persistent-terminal ()
  "A terminal goes on in the same shell after a cut."
  (angelia-tests--res dir
    (let* ((angelia-client-persistent-server t)
           (out "")
           (conn (angelia-client-connect angelia-tests--res-host))
           (h (angelia-client-proc-start
               angelia-tests--res-host '("sh") :cwd dir
               :on-output (lambda (s) (setq out (concat out s))))))
      (ignore conn)
      (angelia-client-proc-send h "marker=kept\n")
      (angelia-tests--res-cut)
      (sleep-for 0.2)
      (angelia-client-proc-send h "echo it-is-$marker\n")
      (angelia-tests--res-wait (lambda () (string-match-p "it-is-kept" out)) 10)
      ;; Programs must not inherit how the server treats SIGPIPE.
      (angelia-client-proc-send h "sh -c 'kill -PIPE $$; echo ignored'; echo status=$?\n")
      (angelia-tests--res-wait (lambda () (string-match-p "status=[0-9]" out)) 10)
      (should (string-match-p "status=141" out))
      (angelia-client-proc-close h))))

(ert-deftest test-resilience-persistent-much-output ()
  "Output beyond what the server keeps waits, and arrives complete."
  (angelia-tests--res dir
    (let* ((angelia-client-persistent-server t)
           (default-directory (angelia-tests--res-url dir))
           (chunks nil) (ended nil) p)
      (angelia-client-connect angelia-tests--res-host)
      (setq p (start-file-process
               "seq" nil "sh" "-c" "sleep 0.3; seq 1 3000000; echo err >&2"))
      (set-process-filter p (lambda (_p s) (push s chunks)))
      (set-process-sentinel p (lambda (_p e) (setq ended e)))
      (angelia-client--drain)
      ;; Nobody reads for a while, so the server has to hold it back.
      (let ((angelia-client-auto-reconnect nil))
        (angelia-tests--res-cut)
        (sleep-for 3))
      (should-not ended)
      (angelia-client-connect angelia-tests--res-host)
      (angelia-tests--res-wait (lambda () ended) 40)
      (let ((all (split-string (apply #'concat (nreverse chunks)) "\n" t)))
        (setq all (remove "err" all))
        (should (= 3000000 (length all)))
        (should (equal "3000000" (car (last all))))))))

(ert-deftest test-resilience-persistent-file-transfer ()
  "Large files pass through the relay unchanged."
  (angelia-tests--res dir
    (let ((angelia-client-persistent-server t)
          (bytes (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (dotimes (_ (* 8 1024))
                     (insert (secure-hash 'sha512 (format "%s" (random)) nil nil t)
                             (make-string 960 0)))
                   (buffer-string))))
      (angelia-tests-write-file (concat dir "a") bytes)
      (let ((t0 (float-time)))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally (angelia-tests--res-url (concat dir "a")))
          (let ((coding-system-for-write (quote binary)))
            (write-region nil nil (angelia-tests--res-url (concat dir "c")) nil (quote silent))
            (write-region nil nil (concat dir "b") nil (quote silent))))
        (message "8 MB down and up through the relay: %.1f s" (- (float-time) t0)))
      (dolist (f '("b" "c"))
        (should (equal bytes (with-temp-buffer
                               (set-buffer-multibyte nil)
                               (insert-file-contents-literally (concat dir f))
                               (buffer-string))))))))

(ert-deftest test-resilience-persistent-server-gone ()
  "When the server died as well, a new one takes its place."
  (angelia-tests--res dir
    (let* ((angelia-client-persistent-server t)
           (default-directory (angelia-tests--res-url dir))
           (pid (angelia-tests--res-server-pid))
           (ended nil)
           (p (start-file-process "s" nil "sleep" "60")))
      (set-process-sentinel p (lambda (_p e) (setq ended e)))
      (angelia-client--drain)
      (signal-process pid 'SIGKILL)
      (should (file-directory-p default-directory))
      (should-not (= pid (angelia-tests--res-server-pid)))
      (angelia-tests--res-wait (lambda () ended) 5))))

(ert-deftest test-resilience-persistent-idle-exit ()
  "A server that nobody comes back to ends and leaves nothing behind."
  (angelia-tests--res dir
    (let* ((angelia-client-persistent-server t)
           (angelia-client-persistent-server-idle-minutes (/ 2 60.0))
           (angelia-client-auto-reconnect nil)
           (pid (progn (angelia-client-connect angelia-tests--res-host)
                       (angelia-tests--res-server-pid)))
           (id (angelia-client--conn-server-id
                (gethash angelia-tests--res-host angelia-client--connections)))
           (files (format "/tmp/angelia-%d/%s" (user-uid) id)))
      (should (file-exists-p files))
      (angelia-tests--res-cut)
      (sleep-for 1)
      (should (angelia-tests--res-pid-live-p pid))
      (angelia-tests--res-wait
       (lambda () (not (angelia-tests--res-pid-live-p pid))) 6)
      (should-not (file-exists-p files))
      (should-not (file-exists-p (concat files ".log"))))))

;; ---------------------------------------------------------------------------
;; Parallel use.

(defun angelia-tests--res-parallel (persistent)
  "Let several Emacsen use one host at once, each with several processes.
PERSISTENT is the value of `angelia-client-persistent-server'."
  (angelia-tests--res dir
    ;; This Emacs is connected too, and must not notice the others leaving.
    (let ((angelia-client-persistent-server persistent)
          ;; To Angelia these are two hosts.
          (hosts (list angelia-tests--res-host
                       (concat (user-login-name) "@" angelia-tests--res-host)))
          (procs nil) pid)
      (setq pid (angelia-tests--res-server-pid))
      (dotimes (i 4)
        (push
         (make-process
          :name (format "emacs-%d" i) :noquery t
          :buffer (generate-new-buffer " *angelia-parallel*")
          :command
          (list
           (expand-file-name invocation-name invocation-directory)
           "-Q" "--batch" "-L" angelia-tests--lisp-dir "-l" "angelia-client" "--eval"
           (prin1-to-string
            `(let* ((angelia-client-persistent-server ,persistent)
                    (hosts ',hosts)
                    (left 0) (out (make-hash-table :test 'equal)))
               (dolist (host hosts)
                 (let ((default-directory (format "/@angelia:%s:%s" host ,dir)))
                   (dotimes (n 3)
                     (let* ((key (format "%s-%d" host n))
                            (p (start-file-process
                                key nil "sh" "-c"
                                (format "for i in 1 2 3 4 5; do echo %s-$i; sleep 0.1; done"
                                        key))))
                       (setq left (1+ left))
                       (set-process-filter
                        p (lambda (_p s) (puthash key (concat (gethash key out) s) out)))
                       (set-process-sentinel p (lambda (&rest _) (setq left (1- left))))))
                   (write-region (format "%s-%d" host ,i) nil
                                 (format "%s%s-%d" default-directory host ,i) nil 'silent)))
               (angelia-client--wait-until (lambda () (<= left 0)) 30 nil)
               (maphash (lambda (key s)
                          (unless (equal s (mapconcat (lambda (n) (format "%s-%d\n" key n))
                                                      '(1 2 3 4 5) ""))
                            (error "%s got %S" key s)))
                        out)
               (unless (= 6 (hash-table-count out)) (error "missing output"))))))
         procs))
      (angelia-tests--res-wait
       (lambda () (not (cl-some #'process-live-p procs))) 60)
      (dolist (p procs)
        (ert-info ((with-current-buffer (process-buffer p) (buffer-string)))
          (should (eq 0 (process-exit-status p))))
        (kill-buffer (process-buffer p)))
      (should (equal (directory-files dir nil "-[0-9]\\'")
                     (sort (cl-loop for host in hosts append
                                    (cl-loop for i below 4
                                             collect (format "%s-%d" host i)))
                           #'string<)))
      (should (= pid (angelia-tests--res-server-pid)))
      (should-not (gethash angelia-tests--res-host angelia-client--links)))))

(ert-deftest test-resilience-parallel ()
  "Several Emacsen, hosts and processes at once."
  (angelia-tests--res-parallel nil))

(ert-deftest test-resilience-parallel-persistent ()
  "The same with servers that keep running."
  (angelia-tests--res-parallel t))

;;; test-resilience.el ends here
