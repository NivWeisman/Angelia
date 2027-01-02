;;; -*- lexical-binding: t; -*-
;;; angelia-client-magit.el --- Fewer round trips for Magit

;; To show a status buffer Magit asks some 50 questions, one after the other, and
;; on a distant host each waits for a round trip.  Nearly all are the same as the
;; last time.  So while Magit refreshes a buffer (a "burst"):
;;
;; - What it asked the last time is sent at the start, all at once.
;; - A question that is repeated within the burst is answered once.
;;
;; Outside of bursts too, where a repository begins is remembered for a moment:
;; Magit asks for it dozens of times per command.
;;
;; Only git commands that change nothing and questions about files are treated so.
;; Answers are never older than the burst, and are dropped as soon as Angelia
;; changes anything on a host.  A wrong guess costs a little work on the host;
;; Magit never sees its result.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client-git)

(declare-function angelia-client-files--parse "angelia-client-files")
(declare-function angelia-client-files--params "angelia-client-files")
(declare-function magit-process-git-arguments "ext:magit-process")
(defvar magit-git-environment)
(defvar angelia-client-files-cache-seconds)

(defcustom angelia-client-magit-send-ahead t
  "When non-nil, send what Magit asked the last time at the start of a refresh."
  :type 'boolean
  :group 'angelia)

(defconst angelia-client-magit--small 4096
  "Answers up to this many bytes may be asked for on less than certain grounds.")

(cl-defstruct (angelia-client-magit--burst
               (:constructor angelia-client-magit--burst-create))
  "What is known during one refresh.
ANSWERS maps a question to its `run', see `angelia-client-git--start', or for a
file to one whose car is its status.  ASKED are the questions so far, latest
first, each as (QUESTION . BYTES).  GENERATION is that of ANSWERS."
  host answers asked generation)

(defvar angelia-client-magit--roots (make-hash-table :test #'equal)
  "Map (HOST . QUESTION), about where a repository begins, to (TIME . RESULT).")

(defvar angelia-client-magit--burst nil "The current burst, if any.")

(defvar angelia-client-magit--history (make-hash-table :test #'equal)
  "Map (HOST DIRECTORY KIND) to the questions of the last such burst, in order.
\(t KIND) has those of the last one anywhere, as (HOST DIRECTORY . QUESTIONS).
For a commit, KIND is (MODE), and what is asked about it has `rev' in its place.")

;; A question is (exec DIRECTORY ENV ARGV) or (stat PATH).

(defconst angelia-client-magit--first-questions
  '(("version") ("rev-parse" "--show-toplevel") ("rev-parse" "--show-cdup")
    ("rev-parse" "--verify" "HEAD") ("config" "--list" "-z")
    ("log" "--no-walk" "--format=%h %s" "HEAD^{commit}" "--")
    ("symbolic-ref" "--short" "HEAD")
    ("describe" "--long" "--tags") ("describe" "--contains" "HEAD")
    ("rev-parse" "--git-dir")
    ("config" "--local" "-z" "--get-all" "--include" "status.showUntrackedFiles")
    ("status" "-z" "--porcelain" "--untracked-files=normal" "--")
    ("diff" "--ita-visible-in-index" "--no-ext-diff" "--ignore-submodules=none"
     "--no-prefix" "--")
    ("rev-parse" "--is-bare-repository")
    ("diff" "--ita-visible-in-index" "--cached" "--no-ext-diff"
     "--ignore-submodules=none" "--no-prefix" "--")
    ("rev-parse" "--verify" "refs/stash") ("rev-parse" "--verify" "HEAD~10")
    ("log" "--format=%h%x0c%D%x0c%x0c%aN%x0c%at%x0c%x0c%s" "--decorate=full"
     "-n10" "--use-mailmap" "--no-prefix" "--")
    ("rev-parse" "--short" "HEAD") ("rev-parse" "--short" "HEAD~")
    ("symbolic-ref" "refs/remotes/origin/HEAD")
    ("log" "--format=%h%x0c%D%x0c%x0c%aN%x0c%at%x0c%x0c%s" "--decorate=full"
     "-n256" "--use-mailmap" "--no-prefix" "..@{upstream}" "--"))
  "What Magit 4.7 asks for its first status buffer, when nothing is known yet.")

(defconst angelia-client-magit--first-files
  '("" "MERGE_HEAD" "rebase-merge" "rebase-apply/onto" "rebase-apply/applying"
    "CHERRY_PICK_HEAD" "sequencer/todo" "REVERT_HEAD" "BISECT_LOG")
  "Files in .git that Magit asks for, for its first status buffer.")

;; ---------------------------------------------------------------------------
;; Asking.

(defun angelia-client-magit--start (conn question)
  "Send QUESTION over CONN without waiting; return its `run'."
  (pcase question
    (`(exec ,dir ,env ,argv)
     ;; In parallel, none may hold git's lock while another wants it.
     (angelia-client-git--start conn dir argv
                                (cons '("GIT_OPTIONAL_LOCKS" . "0") env)))
    (`(stat ,path)
     (let ((run (list nil)))
       (jsonrpc-async-request
        (angelia-client--conn-jsonrpc conn) 'file/stat
        (angelia-client-files--params "path" path)
        :timeout nil
        :success-fn (lambda (result) (setcar run result))
        :error-fn (lambda (_) (setcar run 'failed)))
       run))))

(defun angelia-client-magit--send (questions)
  "Send those of QUESTIONS that have not been asked in this burst."
  (when-let* ((burst angelia-client-magit--burst)
              ;; Never wait here for a host that is in trouble.
              (conn (angelia-client--existing-live-connection
                     (angelia-client-magit--burst-host burst)))
              (answers (angelia-client-magit--answers burst)))
    (condition-case err
        (dolist (question questions)
          (unless (gethash question answers)
            (puthash question
                     (cons conn (angelia-client-magit--start conn question))
                     answers)))
      (error (angelia-client--log-error "magit send-ahead" err)))))

(defun angelia-client-magit--answers (burst)
  "Return the answers of BURST that still hold."
  (unless (eql angelia-client--generation
               (angelia-client-magit--burst-generation burst))
    (clrhash (angelia-client-magit--burst-answers burst))
    (setf (angelia-client-magit--burst-generation burst) angelia-client--generation))
  (angelia-client-magit--burst-answers burst))

(defun angelia-client-magit--ask (host question fn)
  "Return the answer to QUESTION on HOST, calling FN for it if need be."
  (let ((burst angelia-client-magit--burst))
    (if (not (and burst (equal host (angelia-client-magit--burst-host burst))))
        (funcall fn)
      (let* ((entry (gethash question (angelia-client-magit--answers burst)))
             (conn (car entry))
             (run (cdr entry))
             (generation angelia-client--generation))
        (when conn
          (angelia-client--wait-until
           (lambda () (or (car run) (not (angelia-client--conn-usable-p conn))))
           angelia-client-exec-timeout (angelia-client--conn-process conn)))
        ;; While we waited, something may have changed.
        (unless (and (consp (car run)) (eql generation angelia-client--generation))
          (setq run (list (funcall fn)))
          (puthash question (cons nil run) (angelia-client-magit--answers burst)))
        (push (cons question (length (plist-get (car run) :stdout)))
              (angelia-client-magit--burst-asked burst))
        (car run)))))

(defun angelia-client-magit--exec (host dir argv env fn)
  "Return the result of ARGV in DIR with ENV on HOST; FN runs it."
  (let ((question (list 'exec dir env (mapcar #'substring-no-properties argv))))
    (cond
     ((not angelia-client-magit-send-ahead) (funcall fn))
     ((member (last argv 2) '(("rev-parse" "--show-toplevel")
                              ("rev-parse" "--show-cdup")))
      (let* ((key (cons host question))
             (known (gethash key angelia-client-magit--roots)))
        (if (and known (< 0 (- (float-time) (car known))
                          angelia-client-files-cache-seconds))
            (cdr known)
          (let ((result (angelia-client-magit--ask host question fn)))
            (if (eq 0 (plist-get result :exit))
                (puthash key (cons (float-time) result) angelia-client-magit--roots)
              (remhash key angelia-client-magit--roots))
            result))))
     ((not (angelia-client-git--query-p argv))
      (when (cl-intersection argv '("init" "clone" "worktree" "submodule")
                             :test #'equal)
        (clrhash angelia-client-magit--roots))
      (funcall fn))
     ;; This one takes git's lock, so it is never sent ahead.
     ((member "update-index" argv) (funcall fn))
     (t (angelia-client-magit--ask host question fn)))))

(defun angelia-client-magit--stat (host path fn)
  "Return the status of PATH on HOST; FN asks for it."
  (if angelia-client-magit--burst
      (angelia-client-magit--ask host (list 'stat (substring-no-properties path)) fn)
    (funcall fn)))

;; ---------------------------------------------------------------------------
;; Bursts.

(defun angelia-client-magit--moved (question from to)
  "Return QUESTION, asked about directory FROM, for directory TO."
  (let ((move (lambda (path)
                (if (string-prefix-p from path)
                    (concat to (substring path (length from)))
                  path))))
    (pcase question
      (`(exec ,dir . ,rest) `(exec ,(funcall move dir) . ,rest))
      (`(stat ,path) `(stat ,(funcall move path))))))

(defun angelia-client-magit--commit (rev)
  "Return the other form in which Magit gives REV to git."
  (if (stringp rev) (concat rev "^{commit}") (list rev)))

(defun angelia-client-magit--replace-rev (question from to)
  "Return QUESTION with the revision FROM replaced by TO in git's arguments."
  (pcase question
    (`(exec ,dir ,env ,argv)
     (list 'exec dir env
           (mapcar (lambda (arg)
                     (cond ((equal arg from) to)
                           ((equal arg (angelia-client-magit--commit from))
                            (angelia-client-magit--commit to))
                           (t arg)))
                   argv)))
    (_ question)))

(defun angelia-client-magit--guess (host dir kind same)
  "Return what Magit is likely to ask for KIND in DIR on HOST.
SAME means that it will show the same thing as the last time there."
  (let* ((last (gethash (list host dir kind) angelia-client-magit--history))
         (other (and (not last)
                     (gethash (list t kind) angelia-client-magit--history)))
         (small (lambda (asked) (<= (cdr asked) angelia-client-magit--small))))
    (cond
     (last (mapcar #'car (if same last (cl-remove-if-not small last))))
     (other (mapcar (lambda (asked)
                      (angelia-client-magit--moved (car asked) (cadr other) dir))
                    (cl-remove-if-not small (cddr other))))
     ((eq kind 'magit-status-mode)
      (let ((env (let ((process-environment
                        (append magit-git-environment process-environment)))
                   (angelia-client--caller-env))))
        (append
         (mapcar (lambda (args)
                   (list 'exec dir env
                         (cons "git" (magit-process-git-arguments args))))
                 angelia-client-magit--first-questions)
         (list (list 'stat dir) (list 'stat (directory-file-name dir)))
         (mapcar (lambda (file) (list 'stat (concat dir ".git/" file)))
                 (cdr angelia-client-magit--first-files))))))))

(defun angelia-client-magit--call (kind same fn args &optional rev)
  "Apply FN to ARGS as a burst of KIND; see `angelia-client-magit--guess' for SAME.
REV is the commit that is going to be shown, if it is one."
  (pcase (and angelia-client-magit-send-ahead kind
              (stringp default-directory)
              (angelia-client-files--parse default-directory))
    ((and `(,host . ,dir)
          (guard (or (null angelia-client-magit--burst)
                     (equal host (angelia-client-magit--burst-host
                                  angelia-client-magit--burst)))))
     ;; Git may have run by other means, such as in a process, so that what is
     ;; known about files no longer holds.
     (unless angelia-client-magit--burst (angelia-client--note-change))
     (let* ((angelia-client-magit--burst
             (or angelia-client-magit--burst
                 (angelia-client-magit--burst-create
                  :host host :answers (make-hash-table :test #'equal)
                  :generation angelia-client--generation)))
            (burst angelia-client-magit--burst)
            (before (angelia-client-magit--burst-asked burst))
            (kind (if rev (list kind) kind))
            (guess (angelia-client-magit--guess host dir kind (or same rev))))
       (angelia-client-magit--send
        (if rev
            (mapcar (lambda (question)
                      (angelia-client-magit--replace-rev question 'rev rev))
                    guess)
          guess))
       (prog1 (apply fn args)
         (let ((asked (cl-remove-duplicates
                       (nreverse (cl-ldiff (angelia-client-magit--burst-asked burst)
                                           before))
                       :key #'car :test #'equal :from-end t)))
           (when rev
             (setq asked
                   (mapcar (pcase-lambda (`(,question . ,bytes))
                             (cons (angelia-client-magit--replace-rev
                                    question rev 'rev)
                                   bytes))
                           asked)))
           (puthash (list host dir kind) asked angelia-client-magit--history)
           (puthash (list t kind) (cons host (cons dir asked))
                    angelia-client-magit--history)))))
    (_ (apply fn args))))

(defun angelia-client-magit--refresh (fn &rest args)
  "Around advice for functions that refresh the current Magit buffer."
  (angelia-client-magit--call (and (derived-mode-p 'magit-mode) major-mode)
                              (or (derived-mode-p 'magit-status-mode)
                                  (not angelia-client-magit--burst))
                              fn args))

(defun angelia-client-magit--show-status (fn &optional directory &rest args)
  "Around advice for `magit-status-setup-buffer'."
  (let ((default-directory (or directory default-directory)))
    (angelia-client-magit--call 'magit-status-mode t fn (cons directory args))))

(defun angelia-client-magit--show (fn mode &rest args)
  "Around advice for `magit-setup-buffer-internal', which shows something new."
  (let ((default-directory (or (plist-get (nthcdr 2 args) :directory)
                               default-directory)))
    (angelia-client-magit--call
     mode nil fn (cons mode args)
     (and (eq mode 'magit-revision-mode)
          (when-let ((rev (cadr (assq 'magit-buffer-revision (nth 1 args)))))
            (and (stringp rev) (substring-no-properties rev)))))))

(defvar angelia-client-magit--errors-here nil
  "Non-nil while Magit runs git with a temporary file for the error output.
Angelia writes that file, not the remote git, so a local one will do.")

(defun angelia-client-magit--insert (fn &rest args)
  "Around advice for `magit--git-insert'."
  (let ((angelia-client-magit--errors-here t))
    (apply fn args)))

(with-eval-after-load 'magit
  (pcase-dolist (`(,fn . ,advice)
                 '((magit-refresh . angelia-client-magit--refresh)
                   (magit-refresh-buffer . angelia-client-magit--refresh)
                   (magit-status-setup-buffer . angelia-client-magit--show-status)
                   (magit-setup-buffer-internal . angelia-client-magit--show)
                   (magit--git-insert . angelia-client-magit--insert)))
    ;; Older versions lack some of these.
    (when (fboundp fn) (advice-add fn :around advice))))

(provide 'angelia-client-magit)
;;; angelia-client-magit.el ends here
