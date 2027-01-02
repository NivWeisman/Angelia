;;; -*- lexical-binding: t; -*-
;;; test-tty.el --- Terminals for other packages, and vterm (SSH localhost)

;; Every test runs twice: with the normal server, and with the persistent one.
;; The vterm tests use the real vterm and are skipped unless it, with its
;; compiled module, is on `load-path', e.g.
;;
;;   EMACSLOADPATH=~/.emacs.d/elpa/vterm-...: make test

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'test-helpers)
(require 'angelia-client)

(defconst angelia-tests--have-vterm
  (and (locate-library "vterm-module" nil) (require 'vterm nil t)))

(defvar vterm-shell)
(defvar vterm--process)
(defvar vterm-kill-buffer-on-exit)
(defvar vterm-tramp-shells)
(declare-function vterm-mode "ext:vterm")
(declare-function vterm-copy-mode "ext:vterm")
(declare-function vterm-send-string "ext:vterm")
(declare-function vterm--window-adjust-process-window-size "ext:vterm")

(defmacro angelia-tests--tty-both (dir &rest body)
  "Run BODY in a new remote directory DIR, without and with a persistent server.
`persistent' tells which."
  (declare (indent 1))
  `(dolist (persistent '(nil t))
     (ert-info ((format "persistent server: %s" persistent))
       (angelia-tests-ensure-no-connections)
       (let ((angelia-client-persistent-server persistent))
         (angelia-tests-with-temp-dir ,dir
           (let ((default-directory (concat "/@angelia:localhost:" ,dir)))
             (unwind-protect (progn ,@body)
               (let ((default-directory "/"))
                 (angelia-tests-ensure-no-connections)))))))))

(defun angelia-tests--tty-wait (pred what)
  "Wait for PRED, or fail naming WHAT."
  (with-timeout (10 (ert-fail (format "timed out: %s" (if (functionp what) (funcall what) what))))
    (while (not (funcall pred)) (accept-process-output nil 0.02))))

(defun angelia-tests--tty-start (script &rest args)
  "Run SCRIPT with sh on a remote terminal; return (PROC OUTPUT-FN EVENTS-FN)."
  (let* ((out "") (events nil)
         (proc (apply #'make-process
                      (append args      ; first, because the first one counts
                              (list :name "tty" :command (list "/bin/sh" "-c" script)
                                    :connection-type 'pty :file-handler t :noquery t
                                    :filter (lambda (_p s) (setq out (concat out s)))
                                    :sentinel (lambda (_p e) (push e events)))))))
    (list proc (lambda () out) (lambda () events))))

(defun angelia-tests--tty-expect (tty regexp)
  "Wait until the output of TTY matches REGEXP."
  (angelia-tests--tty-wait
   (lambda () (string-match-p regexp (funcall (nth 1 tty))))
   (lambda () (format "%S in %S" regexp (funcall (nth 1 tty))))))

(ert-deftest test-tty-is-a-terminal ()
  "A process that wants a pty gets one: size, input, environment, exit."
  (angelia-tests--tty-both dir
    (make-directory (concat default-directory "a 'b' $c"))
    (let* ((default-directory (concat default-directory "a 'b' $c/"))
           (process-environment
            (append '("TERM=xterm-256color" "ODD=it's $HOME \"x\"" "HOME=/nowhere")
                    process-environment))
           (tty (angelia-tests--tty-start
                 (concat "test -t 0 && test -t 1 && test -t 2 && echo IS-TTY;"
                         "pwd; echo \"<$TERM> <$ODD> <$HOME>\"; stty size; echo READY;"
                         "trap 'echo SIZE $(stty size)' WINCH;"
                         "while :; do read l && echo \"got $l\";"
                         " case $l in quit) exit 3;; esac; done")))
           (proc (car tty)))
      (should (process-tty-name proc))
      (angelia-tests--tty-expect tty "READY")
      (let ((out (funcall (nth 1 tty))))
        (should (string-match-p "IS-TTY\n" out))
        (should (string-match-p (regexp-quote (concat dir "a 'b' $c\n")) out))
        (should (string-match-p (regexp-quote "<xterm-256color> <it's $HOME \"x\"> </") out))
        (should-not (string-match-p "/nowhere\\|\r" out)))
      (set-process-window-size proc 31 97)
      (process-send-string proc "\n")
      (angelia-tests--tty-expect tty "SIZE 31 97")
      ;; ssh's escape character must reach the program.
      (process-send-string proc "~.\n")
      (angelia-tests--tty-expect tty "got ~\\.")
      (process-send-string proc "quit\n")
      (angelia-tests--tty-wait (lambda () (funcall (nth 2 tty))) "exit")
      (should (equal '("exited abnormally with code 3\n") (funcall (nth 2 tty))))
      (should-not (process-live-p proc)))))

(ert-deftest test-tty-early-size-wins ()
  "A size given while the program starts is not undone by its own stty."
  (angelia-tests--tty-both dir
    (let ((tty (angelia-tests--tty-start
                "stty rows 10 columns 20; echo READY; sleep 1; stty size")))
      (set-process-window-size (car tty) 33 99)
      (angelia-tests--tty-expect tty "33 99"))))

(ert-deftest test-tty-input-before-the-program-runs ()
  "What is sent right away arrives once, and is not echoed locally."
  (angelia-tests--tty-both dir
    (let ((tty (angelia-tests--tty-start "read l; echo \"[$l]\"")))
      (process-send-string (car tty) "early\n")
      (angelia-tests--tty-wait (lambda () (funcall (nth 2 tty))) "exit")
      (should (equal "[early]\n" (funcall (nth 1 tty)))))))

(ert-deftest test-tty-kill-ends-remote-program ()
  "Killing the process, as killing its buffer does, ends the remote program."
  (angelia-tests--tty-both dir
    (let ((tty (angelia-tests--tty-start "echo PID $$.; exec sleep 300")) pid)
      (angelia-tests--tty-expect tty "PID [0-9]+\\.")
      (string-match "PID \\([0-9]+\\)" (funcall (nth 1 tty)))
      (setq pid (string-to-number (match-string 1 (funcall (nth 1 tty)))))
      (should (eq 0 (signal-process pid 0)))
      (delete-process (car tty))
      (angelia-tests--tty-wait (lambda () (not (eq 0 (signal-process pid 0))))
                               "remote program to end"))))

(ert-deftest test-tty-decodes-split-characters ()
  "A UTF-8 character that arrives in two pieces is not garbled."
  (angelia-tests--tty-both dir
    (let ((tty (angelia-tests--tty-start
                "printf '\\342\\202'; sleep 0.3; printf '\\254 \\303\\251.'"
                :coding 'utf-8-unix)))
      (angelia-tests--tty-wait (lambda () (funcall (nth 2 tty))) "exit")
      (should (equal "€ é." (funcall (nth 1 tty)))))))

(ert-deftest test-tty-pipe-when-asked ()
  "No terminal for those who want a pipe or a separate stderr."
  (angelia-tests--tty-both dir
    (dolist (args (list (list :connection-type 'pipe)
                        (list :connection-type 'pty
                              :stderr (generate-new-buffer " tty-err"))))
      (let ((tty (apply #'angelia-tests--tty-start "test -t 1 || echo PIPE" args)))
        (angelia-tests--tty-expect tty "PIPE")))))

(ert-deftest test-tty-survives-cut-with-persistent-server ()
  "With the persistent server a terminal goes on after the link was cut."
  (angelia-tests-ensure-no-connections)
  (let* ((angelia-client-persistent-server t)
         (angelia-client-reconnect-base-delay 0.5)
         (default-directory "/@angelia:localhost:/tmp/")
         (tty (angelia-tests--tty-start
               "echo READY; while read l; do echo \"got $l $(stty size)\"; done"))
         (proc (car tty)))
    (unwind-protect
        (progn
          (angelia-tests--tty-expect tty "READY")
          (signal-process (angelia-client--master-process
                           (gethash "localhost" angelia-client--masters))
                          'SIGKILL)
          (angelia-tests--tty-wait
           (lambda () (not (angelia-client--existing-live-connection "localhost")))
           "cut")
          (process-send-string proc "lost\n") ; dropped, and must not block
          (set-process-window-size proc 44 88)
          (angelia-tests--tty-wait
           (lambda () (angelia-client--existing-live-connection "localhost"))
           "reconnect")
          (should (process-live-p proc))
          (process-send-string proc "back\n")
          (angelia-tests--tty-expect tty "got back 44 88")
          (should-not (string-match-p "lost" (funcall (nth 1 tty))))
          (let ((default-directory "/")) (angelia-client-disconnect "localhost"))
          (angelia-tests--tty-wait (lambda () (not (process-live-p proc)))
                                   "end at disconnect"))
      (let ((default-directory "/")) (angelia-tests-ensure-no-connections)))))

;; ---------------------------------------------------------------------------
;; `start-file-process', and the environment.

(defun angelia-tests--sfp (input script)
  "Run SCRIPT with `start-file-process', send it INPUT; return (OUTPUT PROC EVENT)."
  (with-temp-buffer
    (let* ((event nil) (buf (current-buffer))
           (proc (start-file-process "sfp" buf "sh" "-c" script)))
      (set-process-sentinel proc (lambda (_p e) (setq event e)))
      (when input
        (process-send-string proc input)
        (process-send-eof proc))
      (angelia-tests--tty-wait (lambda () event) script)
      (list (with-current-buffer buf (buffer-string)) proc event))))

(ert-deftest test-start-file-process-is-real ()
  "Status, exit code, input and terminal are those of a local process."
  (angelia-tests--tty-both dir
    (dolist (process-connection-type '(nil t))
      (ert-info ((format "process-connection-type: %s" process-connection-type))
        (pcase-let ((`(,out ,proc ,event)
                     (angelia-tests--sfp nil "test -t 1 && echo TTY; pwd; exit 3")))
          (should (equal out (concat (and process-connection-type "TTY\n")
                                     (directory-file-name dir) "\n")))
          (should (eq 'exit (process-status proc)))
          (should (eq 3 (process-exit-status proc)))
          (should (equal "exited abnormally with code 3\n" event)))
        (should (equal "finished\n" (nth 2 (angelia-tests--sfp nil "true"))))))
    (let ((process-connection-type nil))
      (should (equal "a\nb\n" (car (angelia-tests--sfp "a\nb\n" "cat")))))))

(ert-deftest test-compile-and-shell ()
  "`compile' notices the end and the exit code; a `shell' has a terminal."
  (angelia-tests--tty-both dir
    (let* (result
           (compilation-finish-functions (list (lambda (_b msg) (setq result msg))))
           (buf (save-window-excursion (compile "echo one; exit 2"))))
      (angelia-tests--tty-wait (lambda () result) "compile")
      (should (string-match-p "code 2" result))
      (should (string-match-p "^one$" (with-current-buffer buf (buffer-string))))
      (kill-buffer buf))
    (let* ((kill-buffer-query-functions nil)
           (explicit-shell-file-name "/bin/sh")
           (buf (save-window-excursion (shell (generate-new-buffer-name "*sh*")))))
      (with-current-buffer buf
        (process-send-string (get-buffer-process buf) "test -t 0 && echo T''TY\n")
        (angelia-tests--tty-wait
         (lambda () (string-match-p "TTY" (buffer-string))) "shell"))
      (kill-buffer buf))))

(ert-deftest test-tty-killed-remotely ()
  "A program on the persistent server's terminal that is killed shows as killed."
  (angelia-tests--tty-both dir
    (when persistent
      (let* ((tty (angelia-tests--tty-start "kill -TERM $$")))
        (angelia-tests--tty-wait (lambda () (funcall (nth 2 tty))) "exit")
        (should (eq 'signal (process-status (car tty))))
        (should (eq 15 (process-exit-status (car tty))))))))

(ert-deftest test-caller-environment-is-passed-on ()
  "Variables bound around a call reach the program, whichever way it is started."
  (angelia-tests--tty-both dir
    (let ((process-environment
           (append '("ODD=it's $HOME \"x\"\nline 2" "LANG" "HOME=/nowhere")
                   process-environment))
          (script "echo \"<$ODD> <${LANG-unset}>\"\ntest \"$HOME\" != /nowhere")
          (want "<it's $HOME \"x\"\nline 2> <unset>\n"))
      (with-temp-buffer
        (should (eq 0 (process-file "sh" nil t nil "-c" script)))
        (should (equal want (buffer-string))))
      (dolist (process-connection-type '(nil t))
        (let ((r (angelia-tests--sfp nil script)))
          (should (equal want (car r)))
          (should (equal "finished\n" (nth 2 r))))))))

;; What Magit 3 binds instead of `process-environment' in remote directories.
(defvar magit-tramp-process-environment nil)

(ert-deftest test-caller-environment-of-old-magit ()
  "Magit 3 names a temporary index in a variable of its own."
  (let ((magit-tramp-process-environment '("GIT_INDEX_FILE=/x")))
    (should (equal '(("GIT_INDEX_FILE" . "/x")) (angelia-client--caller-env)))))

(ert-deftest test-write-with-remote-temporary-directory ()
  "`make-nearby-temp-file' works, and so does all else with its binding."
  (angelia-tests--tty-both dir
    (let ((near (make-nearby-temp-file "near")))
      (should (file-remote-p near))
      (should (file-exists-p near))
      (delete-file near))
    (let ((temporary-file-directory (temporary-file-directory)))
      (write-region "x" nil (concat default-directory "f") nil 'silent)
      (should (equal "x" (with-temp-buffer
                           (insert-file-contents (concat default-directory "f"))
                           (buffer-string)))))))

;; ---------------------------------------------------------------------------
;; The real vterm.

(defun angelia-tests--vterm-expect (regexp)
  "Wait until this vterm shows REGEXP."
  (angelia-tests--tty-wait
   (lambda () (string-match-p regexp (buffer-string)))
   (lambda () (format "%S in %S" regexp (buffer-string)))))

(defmacro angelia-tests--in-vterm (dir &rest body)
  "Run BODY in a vterm in the new remote directory DIR, for both servers."
  (declare (indent 1))
  `(progn
     (skip-unless angelia-tests--have-vterm)
     (angelia-tests--tty-both ,dir
       (let* ((vterm-kill-buffer-on-exit nil)
              (vterm-tramp-shells '(("angelia" "/bin/sh")))
              (buf (generate-new-buffer "*angelia-vterm*")))
         (unwind-protect
             (with-current-buffer buf
               (vterm-mode)
               (vterm-send-string "PS1='ok> '\n")
               (angelia-tests--vterm-expect "ok> *$")
               ,@body)
           (let ((kill-buffer-query-functions nil)) (kill-buffer buf)))))))

(ert-deftest test-vterm-full-screen ()
  "A program in a remote vterm can address the whole screen and sees resizes."
  (angelia-tests--in-vterm dir
    (vterm-send-string "pwd; echo \"$TERM $INSIDE_EMACS\"\n")
    (angelia-tests--vterm-expect (regexp-quote (directory-file-name dir)))
    (angelia-tests--vterm-expect "xterm-256color vterm")
    (let ((window-adjust-process-window-size-function (lambda (&rest _) '(90 . 20)))
          (inhibit-read-only t))
      (pcase-let ((`(,w . ,h) (vterm--window-adjust-process-window-size
                               vterm--process nil)))
        (set-process-window-size vterm--process h w)))
    (vterm-send-string "stty size\n")
    (angelia-tests--vterm-expect "^20 90")
    ;; Alternate screen, cursor addressing, and back.
    (vterm-send-string "printf '\\033[?1049h\\033[2J\\033[5;7HXYZ'; read x; printf '\\033[?1049l'\n")
    (angelia-tests--vterm-expect "\\`\n\n\n\n      XYZ")
    (vterm-send-string "\n")
    (angelia-tests--vterm-expect "^20 90")))

(ert-deftest test-vterm-copy-mode-holds-output ()
  "Nothing moves in `vterm-copy-mode'; what was held appears afterwards."
  (angelia-tests--in-vterm dir
    (vterm-send-string "sleep 0.5; echo LA''TE\n")
    (vterm-copy-mode 1)
    (let ((end (+ (float-time) 1.2)))
      (while (< (float-time) end) (accept-process-output nil 0.05)))
    (should-not (string-match-p "LATE" (buffer-string)))
    (vterm-copy-mode -1)
    (angelia-tests--vterm-expect "LATE")))

(ert-deftest test-vterm-directory-tracking ()
  "The directory a remote shell reports becomes a directory on that host."
  (angelia-tests--in-vterm dir
    (vterm-send-string "printf '\\033]51;Ame@%s:/usr/lib\\033\\\\' \"$(hostname)\"\n")
    (angelia-tests--tty-wait
     (lambda () (equal default-directory "/@angelia:localhost:/usr/lib/"))
     (lambda () default-directory))
    ;; Another machine, reached by ssh from this terminal.
    (file-directory-p default-directory) ; connects, so that the name is known
    (vterm-send-string "printf '\\033]51;Ame@elsewhere:/etc\\033\\\\'; echo DO''NE\n")
    (angelia-tests--vterm-expect "DONE")
    (should (equal default-directory "/@angelia:localhost:/usr/lib/"))))

;;; test-tty.el ends here
