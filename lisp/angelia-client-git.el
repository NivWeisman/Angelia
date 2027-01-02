;;; -*- lexical-binding: t; -*-
;;; angelia-client-git.el --- Fewer round trips for the git commands of VC

;; When a file in a git repository is opened, VC runs four git commands one after
;; the other, each waiting for the previous one.  As soon as it starts the first,
;; the others are sent along, and VC finds their results when it asks for them.
;;
;; The commands are exactly those that VC would run (see vc-git.el of Emacs 28 to
;; 30).  If another version runs different ones, the results are not used and VC
;; works as it does without this file.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client-proc)

(defvar vc-git--program-version)
(defvar angelia-client-files-cache-seconds)

(defconst angelia-client-git--queries
  '("ls-files" "ls-tree" "status" "rev-parse" "symbolic-ref" "version")
  "Git commands that change no files, except `symbolic-ref' with two arguments.
\(`git status' may refresh git's own index.)")

(defun angelia-client-git--query-p (argv)
  "Return non-nil when the command line ARGV is a git command that only asks."
  (and (equal (car argv) "git")
       (equal (nth 1 argv) "--no-pager")
       (member (nth 2 argv) angelia-client-git--queries)
       (or (not (equal (nth 2 argv) "symbolic-ref")) (= (length argv) 4))))

(defvar angelia-client-git--ahead (make-hash-table :test #'equal)
  "Map (HOST DIRECTORY ENV ARGV) to a command that was sent ahead of its use.
The value is a plist :conn :generation :time :run, where :run is a cons whose car
becomes the result, in the form `angelia-client--exec' returns, or `failed'.")

(defun angelia-client-git--send (host dir argv env)
  "Start ARGV in DIR on HOST, with the variables ENV, without waiting for it."
  (let* ((conn (angelia-client-connection host))
         (params (make-hash-table :test #'equal))
         (run (list nil))
         stdout stderr)
    (puthash "argv" (vconcat argv) params)
    (puthash "cwd" dir params)
    (when env (puthash "env" (angelia-client--env-table env) params))
    (puthash (list host dir env argv)
             (list :conn conn :generation angelia-client--generation
                   :time (float-time) :run run)
             angelia-client-git--ahead)
    (jsonrpc-async-request
     (angelia-client--conn-jsonrpc conn) 'proc/exec params
     :timeout nil
     :success-fn
     (lambda (result)
       (angelia-client-register-session
        conn (plist-get result :session)
        (lambda (kind p)
          (pcase kind
            ("stdout" (push (base64-decode-string (plist-get p :data)) stdout))
            ("stderr" (push (base64-decode-string (plist-get p :data)) stderr))
            ("exit" (setcar run
                            (if (integerp (plist-get p :code))
                                (list :exit (plist-get p :code)
                                      :stdout (apply #'concat (nreverse stdout))
                                      :stderr (apply #'concat (nreverse stderr)))
                              'failed)))))
        #'ignore))
     :error-fn (lambda (_) (setcar run 'failed)))))

(defun angelia-client-git--run-ahead (host dir argv env)
  "Send what VC runs next on HOST if ARGV, about to run in DIR, is its first step.
VC runs all of them with the same ENV."
  (pcase argv
    (`("git" "--no-pager" "ls-files" "-c" "-z" "--" ,name)
     (clrhash angelia-client-git--ahead)
     (when (and (> angelia-client-files-cache-seconds 0)
                (not (string-prefix-p "../" name)))
       (let ((file-dir (concat (file-name-as-directory dir)
                               (file-name-directory name))))
         (condition-case err
             (pcase-dolist
                 (`(,where . ,args)
                  `(,@(unless (bound-and-true-p vc-git--program-version)
                        `((,file-dir "version")))
                    (,file-dir "status" "--porcelain" "-z" "--untracked-files"
                               "--ignored" "--" ,(file-name-nondirectory name))
                    (,file-dir "rev-parse" "HEAD")
                    (,file-dir "symbolic-ref" "HEAD")))
               (angelia-client-git--send host where
                                         `("git" "--no-pager" ,@args) env))
           (error (angelia-client--log-error "git run-ahead" err))))))))

(defun angelia-client-git--take (host dir argv env)
  "Return the result of ARGV in DIR with ENV on HOST if it was sent ahead, or nil.
Each result is used once, and only while nothing has changed since."
  (let* ((key (list host dir env argv))
         (entry (gethash key angelia-client-git--ahead))
         (conn (plist-get entry :conn))
         (run (plist-get entry :run)))
    (when entry
      (remhash key angelia-client-git--ahead)
      (when (and (eql (plist-get entry :generation) angelia-client--generation)
                 (< (- (float-time) (plist-get entry :time))
                    angelia-client-files-cache-seconds))
        (angelia-client--wait-until
         (lambda () (or (car run) (not (angelia-client--conn-usable-p conn))))
         30 (angelia-client--conn-process conn))
        (and (consp (car run)) (car run))))))

(provide 'angelia-client-git)
;;; angelia-client-git.el ends here
