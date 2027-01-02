;;; -*- lexical-binding: t; -*-
;;; run-all.el --- ERT entry points for Angelia tests

;; This file ONLY defines helpers; running tests is the caller's job, via
;; `--eval' on the emacs command line.  Loading this file does not, by itself,
;; run any tests.  That separation lets the Makefile's per-layer targets work
;; without a wider default also firing.
;;
;;   make test            -> emacs ... -l run-all.el --eval '(angelia-tests-run-all)'
;;   make test-unit       -> emacs ... -l run-all.el --eval '(angelia-tests-run-layer 0)'
;;   make test-transport  -> emacs ... -l run-all.el --eval '(angelia-tests-run-layer 1)'
;;   make test-files      -> emacs ... -l run-all.el --eval '(angelia-tests-run-layer 2)'
;;   make test-remote     -> emacs ... -l run-all.el --eval '(angelia-tests-run-remote)'

(require 'ert)

(defvar angelia-tests--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the test files.")

(defun angelia-tests--load-file (name)
  "Load NAME from `angelia-tests--dir' if it exists."
  (let ((path (expand-file-name name angelia-tests--dir)))
    (when (file-exists-p path)
      (load path nil t))))

(defun angelia-tests-load-all ()
  "Load every test-*.el file under tests/, plus test-helpers.el first."
  (angelia-tests--load-file "test-helpers.el")
  (dolist (file (directory-files angelia-tests--dir t "\\`test-.*\\.el\\'"))
    (unless (string-suffix-p "test-helpers.el" file)
      (load file nil t))))

(defun angelia-tests-run-all ()
  "Load and run every test file; exit when done."
  (angelia-tests-load-all)
  (ert-run-tests-batch-and-exit))

(defun angelia-tests-run-layer (layer)
  "Run only the tests for LAYER (0 to 3) and exit.
Layer 2 covers all SSH-localhost integration tests: file ops + PTY procs
+ persistence.  Layer 3 covers lost links, shared logins and parallel use."
  (angelia-tests--load-file "test-helpers.el")
  (pcase layer
    (0 (angelia-tests--load-file "test-tempus.el")
       (angelia-tests--load-file "test-server-unit.el")
       (angelia-tests--load-file "test-client-deploy.el")
       (angelia-tests--load-file "test-client-files-unit.el")
       (angelia-tests--load-file "test-client-session.el")
       (angelia-tests--load-file "test-env.el")
       (angelia-tests--load-file "test-lsp.el"))
    (1 (angelia-tests--load-file "test-transport.el"))
    (2 (angelia-tests--load-file "test-file-ops.el")
       (angelia-tests--load-file "test-proc.el")
       (angelia-tests--load-file "test-process-file.el")
       (angelia-tests--load-file "test-dired.el")
       (angelia-tests--load-file "test-notify.el")
       (angelia-tests--load-file "test-search.el")
       (angelia-tests--load-file "test-env.el")
       (angelia-tests--load-file "test-config.el")
       (angelia-tests--load-file "test-persistence.el")
       (angelia-tests--load-file "test-term.el")
       (angelia-tests--load-file "test-tty.el")
       (angelia-tests--load-file "test-lsp.el")
       (angelia-tests--load-file "test-lsp-mode.el")
       (angelia-tests--load-file "test-remote.el"))
    (3 (angelia-tests--load-file "test-resilience.el"))
    (_ (error "Unknown test layer: %S" layer)))
  (ert-run-tests-batch-and-exit))

(defun angelia-tests-run-remote ()
  "Run test-remote.el against $ANGELIA_TEST_HOST, inside $ANGELIA_TEST_DIR."
  (unless (getenv "ANGELIA_TEST_HOST")
    (message "usage: make test-remote HOST=myhost [DIR=/dir/on/myhost]")
    (kill-emacs 2))
  (angelia-tests--load-file "test-helpers.el")
  (angelia-tests--load-file "test-remote.el")
  (ert-run-tests-batch-and-exit))

;;; run-all.el ends here
