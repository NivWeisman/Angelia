;;; -*- lexical-binding: t; -*-
;;; test-magit.el --- Git packages in remote repositories (SSH localhost)

;; The VC tests always run.  Those with the real Magit are skipped unless it and
;; what it depends on are on `load-path', e.g.
;;
;;   EMACSLOADPATH=~/.emacs.d/elpa/magit-...:...: make test-files
;;
;; What happened is checked with a local git, past Angelia and Emacs's buffers.

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'test-helpers)
(require 'angelia-client)
(require 'angelia-client-files)
(require 'vc)

(defconst angelia-tests--have-magit
  (and (locate-library "magit") (require 'magit nil t)))

(defvar magit-process-password-prompt-regexps)
(defvar magit-process-raise-error)
(declare-function magit-status-setup-buffer "ext:magit-status")
(declare-function magit-show-commit "ext:magit-diff")
(declare-function magit-toplevel "ext:magit-git")
(declare-function magit-refresh "ext:magit-mode")
(declare-function magit-get-mode-buffer "ext:magit-mode")
(declare-function magit-get-section "ext:magit-section")
(declare-function magit-section-show "ext:magit-section")
(declare-function magit-stage "ext:magit-apply")
(declare-function magit-commit-create "ext:magit-commit")
(declare-function magit-snapshot-both "ext:magit-stash")
(declare-function magit-run-git-async "ext:magit-process")
(declare-function magit-start-process "ext:magit-process")
(declare-function magit-process-buffer "ext:magit-process")
(declare-function with-editor-finish "ext:with-editor")

(defvar angelia-tests--repo nil "The local name of the test repository.")

(defun angelia-tests--git (&rest args)
  "Run git with ARGS in the test repository, locally; return its output."
  (let ((default-directory angelia-tests--repo))
    (with-temp-buffer
      (unless (eq 0 (apply #'call-process "git" nil t nil "--no-optional-locks" args))
        (error "git %S: %s" args (buffer-string)))
      (string-trim-right (buffer-string)))))

(defun angelia-tests--git-wait (pred what)
  "Wait until PRED returns non-nil, and return that; WHAT names it."
  (let ((end (+ (float-time) 10)) value)
    (while (not (setq value (funcall pred)))
      (when (> (float-time) end) (ert-fail (format "timed out: %s" what)))
      (accept-process-output nil 0.02))
    value))

(defmacro angelia-tests--in-repo (&rest body)
  "Run BODY in a remote repository, without and with a persistent server."
  (declare (indent 0))
  `(dolist (persistent '(nil t))
     (ert-info ((format "persistent server: %s" persistent))
       (angelia-tests-ensure-no-connections)
       (angelia-tests-with-temp-dir dir
         (let* ((angelia-client-persistent-server persistent)
                (angelia-tests--repo dir)
                (kill-buffer-query-functions nil)
                (before (buffer-list)))
           (angelia-tests--git "init" "-q" "-b" "main")
           (angelia-tests--git "config" "user.name" "T")
           (angelia-tests--git "config" "user.email" "t@example.invalid")
           (dolist (name '("a" "b"))
             (with-temp-file (concat dir name)
               (dotimes (i 40) (insert (format "%s %d\n" name i)))))
           (angelia-tests--git "add" ".")
           (angelia-tests--git "commit" "-qm" "first")
           (let ((default-directory (concat "/@angelia:localhost:" dir)))
             (unwind-protect
                 (cl-letf (((symbol-function 'yes-or-no-p) #'always)
                           ((symbol-function 'y-or-n-p) #'always))
                   ,@body)
               (let ((default-directory "/"))
                 (dolist (b (buffer-list))
                   (unless (memq b before)
                     (when (buffer-live-p b)
                       (with-current-buffer b (set-buffer-modified-p nil))
                       (kill-buffer b))))
                 (angelia-tests-ensure-no-connections)))))))))

(ert-deftest test-vc-buffers ()
  "Log, annotate and `vc-dir', which wait for a process to end, work."
  (angelia-tests--in-repo
    (with-current-buffer (find-file-noselect (concat default-directory "a"))
      (vc-print-log)
      (angelia-tests--git-wait
       (lambda () (with-current-buffer "*vc-change-log*"
                    (string-match-p "first" (buffer-string))))
       "log"))
    (with-current-buffer (find-file-noselect (concat default-directory "a"))
      (vc-annotate buffer-file-name "HEAD")
      (angelia-tests--git-wait
       (lambda () (cl-some (lambda (b)
                             (and (string-match-p "Annotate" (buffer-name b))
                                  (with-current-buffer b
                                    (string-match-p "a 39" (buffer-string)))))
                           (buffer-list)))
       "annotate"))
    (with-temp-file (concat dir "b") (insert "changed\n"))
    (vc-dir default-directory 'Git)
    (angelia-tests--git-wait
     (lambda () (string-match-p "edited +\\_<b\\_>" (buffer-string)))
     "vc-dir")))

(defmacro angelia-tests--in-status (&rest body)
  "Run BODY in the Magit status buffer of a repository with changes in a and b.
Two hunks of a are unstaged; the change to b is staged."
  (declare (indent 0))
  `(progn
     (skip-unless angelia-tests--have-magit)
     (angelia-tests--in-repo
       (with-temp-file (concat dir "a")
         (insert-file-contents (concat dir "a"))
         (insert "TOP\n")
         (goto-char (point-max))
         (insert "LOW\n"))
       (with-temp-file (concat dir "b") (insert "changed\n"))
       (angelia-tests--git "add" "b")
       (magit-status-setup-buffer default-directory)
       (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
         ,@body))))

(ert-deftest test-magit-status-and-hunk ()
  "The status shows the changes, and one hunk can be staged on its own."
  (angelia-tests--in-status
    (should (string-match-p "Unstaged changes (1)" (buffer-string)))
    (should (string-match-p "Staged changes (1)" (buffer-string)))
    (let ((file (magit-get-section '((file . "a") (unstaged) (status)))))
      (magit-section-show file)
      (goto-char (slot-value (car (slot-value file 'children)) 'start))
      (magit-stage))
    (let ((staged (angelia-tests--git "diff" "--cached")))
      (should (string-match-p "^\\+TOP" staged))
      (should-not (string-match-p "^\\+LOW" staged)))))

(ert-deftest test-magit-commit-with-editor ()
  "The message is edited here; the status is refreshed when git is done."
  (angelia-tests--in-status
    (magit-commit-create nil)
    (with-current-buffer
        (angelia-tests--git-wait
         (lambda () (cl-find "COMMIT_EDITMSG" (buffer-list)
                             :key #'buffer-name :test #'string-match-p))
         "editor")
      (goto-char (point-min))
      (insert "second")
      (with-editor-finish nil))
    (angelia-tests--git-wait
     (lambda () (string-match-p "main second" (buffer-string))) "refresh")
    (should (equal "second" (angelia-tests--git "log" "-1" "--format=%s")))))

(ert-deftest test-magit-snapshot-leaves-index-alone ()
  "A snapshot is made in an index of its own, named by GIT_INDEX_FILE."
  (angelia-tests--in-status
    (let ((before (angelia-tests--git "status" "--porcelain")))
      (magit-snapshot-both)
      (should (equal before (angelia-tests--git "status" "--porcelain")))
      (should (string-match-p "LOW" (angelia-tests--git "stash" "show" "-p"))))))

(ert-deftest test-magit-failure-is-reported ()
  "Magit learns that a command in the background failed."
  (angelia-tests--in-status
    (let ((proc (magit-run-git-async "push" "nowhere" "main")))
      (angelia-tests--git-wait (lambda () (not (process-live-p proc))) "exit")
      (should (eq 128 (process-exit-status proc)))
      (angelia-tests--git-wait
       (lambda () (with-current-buffer (magit-process-buffer t)
                    (string-match-p "^128 git" (buffer-string))))
       "exit code in the process buffer"))))

(ert-deftest test-magit-password-prompt ()
  "A password that a program asks its terminal for is asked for here."
  (angelia-tests--in-status
    (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "sesame")))
      (magit-start-process
       "sh" nil "-c" (concat "printf 'Password for x: ' >/dev/tty;"
                             "read p </dev/tty; echo \"<$p>\""))
      (angelia-tests--git-wait
       (lambda () (with-current-buffer (magit-process-buffer t)
                    (string-match-p "<sesame>" (buffer-string))))
       "answer"))))

;; ---------------------------------------------------------------------------
;; Fewer round trips (angelia-client-magit.el).

(ert-deftest test-git-query-p ()
  "Only commands that change nothing count as questions."
  (dolist (args '(("--no-pager" "status") ("-c" "a=b" "--no-pager" "log" "-n1")
                  ("symbolic-ref" "--short" "HEAD") ("config" "--get-all" "x")
                  ("branch" "--contains" "HEAD") ("remote" "get-url" "origin")
                  ("stash" "list") ("update-index" "--refresh")))
    (should (angelia-client-git--query-p (cons "git" args))))
  (dolist (args '(("commit") ("-c" "status" "add" "x") ("symbolic-ref" "HEAD" "x")
                  ("symbolic-ref" "-d" "HEAD") ("config" "x" "y") ("branch" "x")
                  ("remote" "add" "x" "y") ("stash" "drop") ("stash")
                  ("update-index" "--add" "x") ("diff-files") ("diff" "--output=x") ()))
    (should-not (angelia-client-git--query-p (cons "git" args))))
  (should-not (angelia-client-git--query-p '("rm" "status"))))

(defmacro angelia-tests--count-waits (&rest body)
  "Run BODY and return how often it waited for an answer that it had to ask for."
  (declare (indent 0))
  `(let* ((waits 0)
          (count (lambda (&rest _) (cl-incf waits))))
     (advice-add 'angelia-client--request :before count)
     (unwind-protect (progn ,@body waits)
       (advice-remove 'angelia-client--request count))))

(ert-deftest test-magit-refresh-round-trips ()
  "A refresh asks nearly everything at once, and still shows what is new."
  (angelia-tests--in-status
    (magit-refresh)
    (should (<= (angelia-tests--count-waits (magit-refresh)) 4))
    ;; What others do in the repository is seen at once, by every refresh.
    (angelia-tests--git "commit" "-qm" "from outside")
    (magit-refresh)
    (should (string-match-p "main from outside" (buffer-string)))
    (should-not (string-match-p "^Staged changes" (buffer-string)))
    (angelia-tests--git "checkout" "-q" "-b" "other")
    (magit-refresh)
    (should (string-match-p "other from outside" (buffer-string)))
    (with-temp-file (concat dir "untracked-file"))
    (magit-refresh)
    (should (string-match-p "Untracked files (1)" (buffer-string)))))

(ert-deftest test-magit-show-other-commit ()
  "The answers used for a commit are about that commit."
  (angelia-tests--in-status
    (angelia-tests--git "commit" "-qm" "second")
    (dolist (rev '("HEAD" "HEAD~1" "HEAD"))
      (magit-show-commit rev)
      (with-current-buffer (magit-get-mode-buffer 'magit-revision-mode)
        (should (string-match-p (if (equal rev "HEAD") "second" "first")
                                (buffer-string)))
        (should (string-match-p
                 (angelia-tests--git "rev-parse" (concat rev "^{commit}"))
                 (buffer-string)))))))

(ert-deftest test-magit-answers-are-dropped-after-a-change ()
  "Within a burst a question is asked once, until something changes."
  (let* ((angelia-client-magit--burst
          (angelia-client-magit--burst-create
           :host "h" :answers (make-hash-table :test #'equal)
           :generation angelia-client--generation))
         (n 0)
         (ask (lambda (&optional host)
                (plist-get (angelia-client-magit--ask
                            (or host "h") '(exec "/" nil ("git" "status"))
                            (lambda () (list :exit 0 :stdout "" :n (cl-incf n))))
                           :n))))
    (should (equal '(1 1) (list (funcall ask) (funcall ask))))
    (should (equal 2 (funcall ask "other host")))
    (should (equal 1 (funcall ask)))
    (angelia-client--note-change)
    (should (equal 3 (funcall ask)))))

(ert-deftest test-magit-new-repository-is-found ()
  "A repository that is created inside another one is noticed right away."
  (angelia-tests--in-status
    (make-directory (concat dir "sub"))
    (let ((default-directory (concat default-directory "sub/")))
      (should (equal (magit-toplevel) (file-name-parent-directory default-directory)))
      (process-file "git" nil nil nil "init" "-q")
      (should (equal (magit-toplevel) default-directory)))))

;;; test-magit.el ends here
