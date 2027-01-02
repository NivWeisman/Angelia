;;; -*- lexical-binding: t; -*-
;;; angelia-client-env.el --- Project environments on remote hosts

;; A project can choose its tools and variables with direnv, mise or asdf.  The
;; programs that Angelia runs in such a project get that environment.
;;
;; - Programs that the server runs: it loads the environment once, keeps it while
;;   the project's files stay the same, and lets programs wait for it.  Requests ask
;;   for that with `project-env'.
;; - Programs with an ssh session of their own, such as language servers: a shell
;;   function loads it right before the program starts.
;;
;; Terminals are left alone.  The shells in them have their own hooks, and a login
;; shell would reset PATH but believe that the environment is loaded.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client)

(defcustom angelia-client-project-env t
  "Whether programs on remote hosts get the environment of their project.
This is what direnv (.envrc), mise (mise.toml, .tool-versions) and asdf
\(.tool-versions) set up, if they are installed there.  direnv and mise load only
files that you have allowed with `direnv allow' or `mise trust'."
  :type 'boolean
  :group 'angelia)

(defconst angelia-client-env--script
  "angelia_env() { local d=$PWD a= e= m= r=0 f s; while :; do \
[ -e \"$d/.envrc\" ] && e=1; [ -e \"$d/.tool-versions\" ] && a=1; \
for f in mise.toml .mise.toml mise.local.toml .mise.local.toml mise/config.toml .mise/config.toml .config/mise.toml .config/mise/config.toml; do \
[ -e \"$d/$f\" ] && m=1; done; \
[ -n \"$d\" ] || break; d=${d%/*}; done; \
if [ -n \"$a\" ]; then s=${ASDF_DATA_DIR:-$HOME/.asdf}/shims; f=${ASDF_DIR:-$HOME/.asdf}/bin; \
if [ -d \"$s\" ]; then case \":$PATH:\" in *\":$s:\"*) ;; *) PATH=$s:$PATH;; esac; \
command -v asdf >/dev/null || PATH=$PATH:$f; export PATH; fi; fi; \
if [ -n \"$a$m\" ]; then f=$(command -v mise || command -v \"$HOME/.local/bin/mise\"); \
if [ -n \"$f\" ]; then s=$(\"$f\" env -s bash) || r=1; eval \"$s\"; fi; fi; \
if [ -n \"$e\" ] && command -v direnv >/dev/null; then s=$(direnv export bash) || r=1; eval \"$s\"; fi; \
return $r; }"
  "Shell function that loads the environment of the project around $PWD.
The same text as `angelia-server--env-script'; edit both together.")

(defun angelia-client-env--shell-prefix ()
  "Return shell code that loads the project environment of the current directory.
It says nothing, because its output could end up in that of the program it is for;
`angelia-client-env--check' reports errors."
  (if angelia-client-project-env
      (concat angelia-client-env--script "; angelia_env </dev/null >/dev/null 2>&1; ")
    ""))

(defun angelia-client-env--mode ()
  "Return the `project-env' parameter for a request, or nil.
Commands that only ask, such as those of VC, do not wait for an environment."
  (and angelia-client-project-env
       (if angelia-client--read-only "ready" "wait")))

(defvar angelia-client-env--reported (make-hash-table :test #'equal)
  "Map (HOST . DIR) to the last error shown for the environment there.")

(defun angelia-client-env--event (host params)
  "Tell the user about PARAMS, an `env' event of a session on HOST."
  (let* ((dir (plist-get params :dir))
         (text (plist-get params :text))
         (key (cons host dir)))
    (angelia-client--log "env: host=%s dir=%s state=%s %s"
                         host dir (plist-get params :state) (or text ""))
    (pcase (plist-get params :state)
      ("loading" (message "angelia: loading the environment of %s:%s..." host dir))
      ("error"
       (unless (equal text (gethash key angelia-client-env--reported))
         (puthash key text angelia-client-env--reported)
         (display-warning
          '(angelia project-env)
          (format "Programs in %s:%s run without (all of) the project's environment:\n%s"
                  host dir text)))))))

(defun angelia-client-env--check (host dir)
  "Have errors in the project environment of DIR on HOST reported.
For programs started through ssh, which cannot do so.  Does not wait."
  (when-let ((conn (and angelia-client-project-env
                        (angelia-client--existing-live-connection host))))
    (let ((params (make-hash-table :test #'equal)))
      (puthash "argv" ["true"] params)
      (puthash "cwd" dir params)
      (puthash "project-env" "wait" params)
      (jsonrpc-async-request
       (angelia-client--conn-jsonrpc conn) 'proc/exec params
       :timeout nil
       :success-fn
       (lambda (result)
         (angelia-client-register-session
          conn (plist-get result :session)
          (lambda (kind p) (when (equal kind "env") (angelia-client-env--event host p)))
          #'ignore))
       :error-fn (lambda (err) (angelia-client--log "env: check failed: %S" err))))))

(defun angelia-client-env-reload (host)
  "Load the project environments on HOST again.
Changes to the files that define them are noticed without this.  Programs that are
running, such as language servers, keep what they have until you restart them."
  (interactive
   (list (or (file-remote-p default-directory 'host)
             (angelia-client--read-host "Reload project environments on: "))))
  (maphash (lambda (key _) (when (equal host (car key))
                             (remhash key angelia-client-env--reported)))
           angelia-client-env--reported)
  (angelia-client-call host 'env/reload)
  (run-hook-with-args 'angelia-client-env-reload-functions host))

(defvar angelia-client-env-reload-functions nil
  "Functions called with HOST after its project environments were dropped.")

(provide 'angelia-client-env)
;;; angelia-client-env.el ends here
