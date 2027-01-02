;;; -*- lexical-binding: t; -*-
;;; test-env.el --- Project environments: direnv, mise, asdf

;; Layer 0: the server side and the shell function, with fake tools on PATH.
;; Layer 2: the whole way over SSH localhost, with the real direnv and mise;
;; skipped where they are not installed.

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'test-helpers)
(require 'angelia-client)
(require 'angelia-client-env)
(require 'angelia-client-files)
(require 'angelia-client-lsp)
(load (expand-file-name "angelia-server.el" angelia-tests--lisp-dir) nil t)

(defvar angelia-tests--env-events nil "Session events (SESSION KIND PAYLOAD), last first.")

(defun angelia-tests--script (file &rest lines)
  "Write the shell script FILE with LINES."
  (make-directory (file-name-directory file) t)
  (angelia-tests-write-file file (concat "#!/bin/sh\n" (string-join lines "\n") "\n"))
  (set-file-modes file #o755))

(defmacro angelia-tests--with-fake-tools (root &rest body)
  "Run BODY with fake direnv and mise, which log their runs to ROOT/runs.
direnv evaluates the nearest .envrc above, unless that contains \"blocked\"."
  (declare (indent 1))
  `(angelia-tests-with-temp-dir ,root
     (let* ((angelia-server--envs (make-hash-table :test #'equal))
            (angelia-server--sessions (make-hash-table :test #'equal))
            (angelia-tests--env-events nil)
            (process-environment
             (append (list (format "PATH=%stools:%s" ,root (getenv "PATH"))
                           (format "HOME=%shome" ,root) "MISE_DATA_DIR" "ASDF_DATA_DIR"
                           "ASDF_DIR" "XDG_DATA_HOME" "DIRENV_WATCHES")
                     process-environment)))
       (angelia-tests--script
        (concat ,root "tools/direnv")
        (format "echo direnv >> %sruns" ,root)
        "d=$PWD; while [ ! -e \"$d/.envrc\" ]; do d=${d%/*}; done"
        "grep -q slow \"$d/.envrc\" && sleep 0.5"
        "if grep -q blocked \"$d/.envrc\"; then echo \"direnv: $d/.envrc is blocked\" >&2; exit 1; fi"
        "cat \"$d/.envrc\"")
       (angelia-tests--script
        (concat ,root "tools/mise")
        (format "echo mise >> %sruns" ,root) "echo 'export FROM_MISE=1 BOTH=mise'")
       (cl-letf (((symbol-function 'angelia-server--send-session-event)
                  (lambda (_conn session kind &optional payload)
                    (push (list session kind payload) angelia-tests--env-events)))
                 ((symbol-function 'angelia-server--log) #'ignore))
         ,@body))))

(defun angelia-tests--env-runs (root)
  "Return how often the fake tools have run."
  (if (file-exists-p (concat root "runs"))
      (with-temp-buffer (insert-file-contents (concat root "runs"))
                        (count-lines (point-min) (point-max)))
    0))

(defun angelia-tests--env-exec (dir script &optional mode input)
  "Run the sh SCRIPT with `proc/exec' in DIR, with MODE and INPUT for its stdin.
Return (OUTPUT CODE ENV-STATES STDERR PID)."
  (let* ((params (make-hash-table :test #'equal))
         result session exit)
    (puthash "argv" (vector "sh" "-c" script) params)
    (puthash "cwd" dir params)
    (when mode (puthash "project-env" mode params))
    (setq result (angelia-server--proc-exec nil params)
          session (gethash "session" result))
    (when input
      (let ((p (make-hash-table :test #'equal)))
        (puthash "session" session p)
        (puthash "data" (base64-encode-string input t) p)
        (puthash "eof" t p)
        (angelia-server--proc-exec-stdin nil p)))
    (with-timeout (10 (error "No exit event"))
      (while (not (setq exit (cl-find-if (lambda (e) (and (equal (car e) session)
                                                          (equal (nth 1 e) "exit")))
                                         angelia-tests--env-events)))
        (accept-process-output nil 0.02)))
    (cl-flet ((data (kind key)
                (cl-loop for (s k p) in (reverse angelia-tests--env-events)
                         when (and (equal s session) (equal k kind))
                         collect (gethash key p))))
      (list (mapconcat #'base64-decode-string (data "stdout" "data") "")
            (gethash "code" (nth 2 exit))
            (data "env" "state")
            (mapconcat #'base64-decode-string (data "stderr" "data") "")
            (gethash "pid" result)))))

(ert-deftest test-env-script-copies-are-equal ()
  "Client and server have the same shell function, and csh can quote it."
  (should (equal angelia-server--env-script angelia-client-env--script))
  (should-not (string-match-p "['!\n]" angelia-client-env--script))
  (dolist (marker angelia-server--env-markers)
    (should (string-search marker angelia-client-env--script))))

(ert-deftest test-env-loaded-once-and-shared ()
  "Commands below a project get its environment, which is loaded once."
  (angelia-tests--with-fake-tools root
    (let ((sub (concat root "p/sub/")))
      (make-directory sub t)
      (angelia-tests-write-file (concat root "p/.envrc")
                                "export FOO=$'two\\nlines' PATH=$PWD/bin:$PATH")
      (angelia-tests--script (concat root "p/bin/hello") "echo hello \"$FOO\"")
      (should (equal '("hello two\nlines\n" 0 ("loading") "" :null)
                     (angelia-tests--env-exec sub "hello" "wait")))
      (pcase-let ((`(,out ,_ ,states ,_ ,pid)
                   (angelia-tests--env-exec (concat root "p") "hello; pwd" "wait")))
        (should (equal out (format "hello two\nlines\n%sp\n" root)))
        (should-not states)
        (should (integerp pid)))
      (should (= 1 (angelia-tests--env-runs root)))
      ;; Without the parameter, and outside the project, nothing changes.
      (should (equal "-" (car (angelia-tests--env-exec sub "printf %s ${FOO--}"))))
      (should (equal "-" (car (angelia-tests--env-exec root "printf %s ${FOO--}" "wait"))))
      (should (= 1 (angelia-tests--env-runs root))))))

(ert-deftest test-env-follows-changes ()
  "A changed .envrc is loaded again, and so is one that was added."
  (angelia-tests--with-fake-tools root
    (let ((dir (concat root "p/")))
      (make-directory (concat dir "sub") t)
      (angelia-tests-write-file (concat dir ".envrc") "export FOO=1")
      (should (equal "1" (car (angelia-tests--env-exec dir "printf %s $FOO" "wait"))))
      (angelia-tests-write-file (concat dir ".envrc") "export FOO=second")
      (should (equal "second" (car (angelia-tests--env-exec dir "printf %s $FOO" "wait"))))
      (angelia-tests-write-file (concat dir "sub/.envrc") "export FOO=sub")
      (should (equal "sub" (car (angelia-tests--env-exec (concat dir "sub")
                                                         "printf %s $FOO" "wait"))))
      (angelia-server--env-reload nil nil)
      (let ((runs (angelia-tests--env-runs root)))
        (angelia-tests--env-exec dir "true" "wait")
        (should (= (1+ runs) (angelia-tests--env-runs root)))))))

(ert-deftest test-env-direnv-watches ()
  "The files that direnv watches are found in its DIRENV_WATCHES."
  (skip-unless (and (fboundp 'zlib-available-p) (zlib-available-p)))
  (should (equal '("/x/.envrc" "/x/extra")
                 (angelia-server--env-direnv-watches
                  '("DIRENV_WATCHES=eJyLrlYqSCzJULJS0q_Q10vNKytKVtJRys1PKcnM\
TVWyMtBRSq3ILC4pVrIqKSpNrdVBVp5aUVKUiEN1WmJOcWptLADXdx_A")))))

(ert-deftest test-env-waiting ()
  "Commands started while an environment loads wait, and keep their input."
  (angelia-tests--with-fake-tools root
    (angelia-tests-write-file (concat root ".envrc") "export FOO=slow")
    ;; Read-only commands do not wait, but have the loading started.
    (should (equal "-" (car (angelia-tests--env-exec root "printf %s ${FOO--}" "ready"))))
    (should (equal '("slow input" 0)
                   (cl-subseq (angelia-tests--env-exec
                               root "printf '%s ' $FOO; cat" "wait" "input")
                              0 2)))
    (should (equal "slow" (car (angelia-tests--env-exec root "printf %s $FOO" "ready"))))
    (should (= 1 (angelia-tests--env-runs root)))
    ;; Closed before it started: it never runs.
    (angelia-server--env-reload nil nil)
    (let ((params (make-hash-table :test #'equal)))
      (puthash "argv" (vector "touch" (concat root "ran")) params)
      (puthash "cwd" root params)
      (puthash "project-env" "wait" params)
      (angelia-server--end-session
       nil (gethash "session" (angelia-server--proc-exec nil params)))
      (angelia-tests--env-exec root "true" "wait")
      (should-not (file-exists-p (concat root "ran"))))
    ;; A program that does not exist, when it is too late for an error reply.
    (angelia-server--env-reload nil nil)
    (let ((params (make-hash-table :test #'equal)))
      (puthash "argv" ["no-such-program"] params)
      (puthash "cwd" root params)
      (puthash "project-env" "wait" params)
      (setq angelia-tests--env-events nil)
      (angelia-server--proc-exec nil params)
      (angelia-tests--env-exec root "true" "wait")
      (should (cl-find-if (lambda (e) (and (equal (nth 1 e) "exit")
                                           (eql 127 (gethash "code" (nth 2 e)))))
                          angelia-tests--env-events)))))

(ert-deftest test-env-error-is-reported ()
  "A blocked .envrc is reported, and commands run without it."
  (angelia-tests--with-fake-tools root
    (angelia-tests-write-file (concat root ".envrc") "blocked")
    (let ((result (angelia-tests--env-exec root "echo ran" "wait")))
      (should (equal '("ran\n" 0 ("loading" "error")) (cl-subseq result 0 3))))
    (should (string-search "is blocked"
                           (gethash "text" (nth 2 (cl-find "env" angelia-tests--env-events
                                                           :key #'cadr :test #'equal)))))))

(ert-deftest test-env-mise-and-asdf ()
  "mise comes before direnv, which has the last word; asdf gets its shims on PATH."
  (angelia-tests--with-fake-tools root
    (let ((dir (concat root "p/")))
      (make-directory dir)
      (angelia-tests-write-file (concat dir "mise.toml") "")
      (should (equal "1 mise" (car (angelia-tests--env-exec
                                    dir "printf '%s %s' $FROM_MISE $BOTH" "wait"))))
      (angelia-tests-write-file (concat dir ".envrc") "export BOTH=direnv")
      (should (equal "1 direnv" (car (angelia-tests--env-exec
                                      dir "printf '%s %s' $FROM_MISE $BOTH" "wait")))))
    (let ((dir (concat root "q/")))
      (make-directory dir)
      (angelia-tests--script (concat root "home/.asdf/shims/tool") "echo shim")
      (should (equal 127 (nth 1 (angelia-tests--env-exec dir "tool" "wait"))))
      (angelia-tests-write-file (concat dir ".tool-versions") "tool 1\n")
      (should (equal "shim\n" (car (angelia-tests--env-exec dir "tool" "wait")))))))

(ert-deftest test-env-path-index ()
  "The index of programs has those of the project, and only what is new."
  (angelia-tests--with-fake-tools root
    (angelia-tests-write-file (concat root ".envrc") "export PATH=$PWD/bin:$PATH")
    (angelia-tests--script (concat root "bin/hello"))
    (let ((params (make-hash-table :test #'equal)) result)
      (puthash "cwd" root params)
      (puthash "project-env" "wait" params)
      (puthash "known" t params)
      (should (gethash "session" (angelia-server--builtin-path-index nil params)))
      (with-timeout (10 (error "Not loaded"))
        (while (not (cl-find "end" angelia-tests--env-events :key #'cadr :test #'equal))
          (accept-process-output nil 0.02)))
      (setq result (angelia-server--builtin-path-index nil params))
      (should (equal (concat root "bin") (aref (gethash "path" result) 0)))
      (should (equal (list (concat root "bin")) (hash-table-keys (gethash "dirs" result))))
      (should (equal ["hello"] (gethash (concat root "bin") (gethash "dirs" result)))))))

(ert-deftest test-env-shell-prefix-real-shells ()
  "The shell function works behind the login wrapper of every installed shell."
  (angelia-tests--with-fake-tools root
    (angelia-tests-write-file (concat root ".envrc") "export FOO=$'it\\'s'")
    (make-directory (concat root "home"))
    (dolist (shell (delq nil (mapcar #'executable-find '("bash" "zsh" "tcsh"))))
      (let ((angelia-client--remote-shell-family (make-hash-table :test #'equal))
            (default-directory root)
            (process-environment (cons (concat "SHELL=" shell) process-environment))
            ;; Login files may reset PATH.
            (command (concat (format "PATH=%stools:$PATH; " root)
                             (angelia-client-env--shell-prefix) "echo \"$FOO\"")))
        (dolist (family (list nil (cond ((string-suffix-p "csh" shell) 'csh)
                                        ((string-suffix-p "zsh" shell) 'zsh)
                                        (t 'sh))))
          (when family (puthash "h" family angelia-client--remote-shell-family))
          (with-temp-buffer
            (should (equal 0 (call-process shell nil t nil "-c"
                                           (angelia-client--login-wrap-any "h" command))))
            (should (equal "it's\n" (buffer-string)))))))))

;; ---------------------------------------------------------------------------
;; Layer 2.

(defmacro angelia-tests--in-project (dir &rest body)
  "Run BODY with `default-directory' in DIR, a new project on localhost."
  (declare (indent 1))
  `(progn
     (angelia-tests-ensure-no-connections)
     (clrhash angelia-client-env--reported)
     (angelia-tests-with-temp-dir ,dir
       (with-angelia-connection "localhost" _conn
         (let ((default-directory (concat "/@angelia:localhost:" ,dir))
               (inhibit-message t))
           ,@body)))))

(defun angelia-tests--direnv-project (dir)
  "Make DIR a project with direnv that has the program `hello-env'."
  (angelia-tests--script (concat dir "bin/hello-env") "echo \"hello $FOO\"; [ -z \"$1\" ] || cat")
  (angelia-tests-write-file (concat dir ".envrc") "export FOO=\"a b\"\nPATH_add bin\n")
  (call-process "direnv" nil nil nil "allow" dir))

(defun angelia-tests--run-to-end (proc)
  "Wait for PROC to end and return the contents of its buffer."
  (with-timeout (15 (error "Still running"))
    (while (process-live-p proc) (accept-process-output nil 0.05)))
  (accept-process-output nil 0.1)
  (with-current-buffer (process-buffer proc) (buffer-string)))

(ert-deftest test-env-remote-programs ()
  "Every way to run a program in a direnv project finds the project's own."
  (skip-unless (executable-find "direnv"))
  (angelia-tests--in-project dir
    (angelia-tests--direnv-project dir)
    (should (equal (concat (file-remote-p default-directory) dir "bin/hello-env")
                   (let ((found (executable-find "hello-env" t)))
                     (if (file-remote-p found) found
                       (concat (file-remote-p default-directory) found)))))
    (with-temp-buffer
      (should (equal 0 (process-file "hello-env" nil t)))
      (should (equal "hello a b\n" (buffer-string))))
    (should (equal "hello a b\n" (shell-command-to-string "hello-env")))
    (with-temp-buffer
      (let ((proc (start-file-process "env" (current-buffer) "hello-env")))
        (should (string-search "hello a b\n" (angelia-tests--run-to-end proc)))))
    (with-temp-buffer
      (let ((proc (make-process :name "env" :buffer (current-buffer)
                                :command '("hello-env" "cat") :connection-type 'pipe
                                :noquery t :file-handler t)))
        (process-send-string proc "input\n")
        (process-send-eof proc)
        (should (string-prefix-p "hello a b\ninput\n" (angelia-tests--run-to-end proc)))))
    (with-temp-buffer
      (let ((proc (angelia-client-lsp--make-process
                   "localhost" "hello-env cat; pwd" :buffer (current-buffer))))
        (process-send-eof proc)
        (should (string-prefix-p (format "hello a b\n%s\n" (directory-file-name dir))
                                 (angelia-tests--run-to-end proc)))))
    (let ((angelia-client-project-env nil))
      (should-not (executable-find "hello-env" t))
      (should (equal "-" (shell-command-to-string "printf %s ${FOO--}"))))))

(ert-deftest test-env-remote-blocked-then-allowed ()
  "A blocked .envrc is reported once; `direnv allow' takes effect at once."
  (skip-unless (executable-find "direnv"))
  (angelia-tests--in-project dir
    (let (warnings)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type text &rest _) (push text warnings))))
        (angelia-tests-write-file (concat dir ".envrc") "export FOO=1\n")
        (dotimes (_ 2)
          (should (equal "-" (shell-command-to-string "printf %s ${FOO--}"))))
        (should (= 1 (length warnings)))
        (should (string-search "blocked" (car warnings)))
        (should (equal "" (shell-command-to-string "direnv allow 2>/dev/null")))
        (should (equal "1" (shell-command-to-string "printf %s ${FOO--}")))
        (should (= 1 (length warnings)))))))

(ert-deftest test-env-remote-mise ()
  "Variables and tools from a mise.toml reach programs."
  (skip-unless (executable-find "mise"))
  (angelia-tests--in-project dir
    (angelia-tests-write-file (concat dir "mise.toml")
                              "[env]\nFOO = \"from mise\"\n_.path = [\"./bin\"]\n")
    (angelia-tests--script (concat dir "bin/hello-env") "echo \"hello $FOO\"")
    (let ((default-directory dir))
      (call-process "mise" nil nil nil "trust" "-q"))
    (should (equal "hello from mise\n" (shell-command-to-string "hello-env")))
    (should (executable-find "hello-env" t))))

;;; test-env.el ends here
