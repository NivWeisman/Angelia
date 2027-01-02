;;; -*- lexical-binding: t; -*-
;;; test-lsp-mode.el --- Angelia with the real lsp-mode (SSH localhost)

;; Skipped unless lsp-mode and its dependencies are on `load-path', e.g.
;;
;;   EMACSLOADPATH=~/.emacs.d/elpa/lsp-mode-...:~/.emacs.d/elpa/dash-...: make test
;;
;; Uses `fake-lsp-server.el' as the language server.

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'test-helpers)
(require 'angelia-client)
(require 'angelia-client-lsp)

(require 'lsp-mode-autoloads nil t)
(defconst angelia-tests--have-lsp-mode (require 'lsp-mode nil t))

(declare-function lsp "ext:lsp-mode")
(declare-function lsp-request "ext:lsp-mode")
(declare-function lsp--files-same-host "ext:lsp-mode")

(defvar angelia-tests--lsp-requests 0)

(ert-deftest test-lsp-mode-end-to-end ()
  "lsp-mode starts a server for two remote files, with few blocking requests."
  (skip-unless angelia-tests--have-lsp-mode)
  (angelia-tests-ensure-no-connections)
  (let* ((dir (make-temp-file "angelia-lsp-" t))
         (url (concat "/@angelia:localhost:" dir))
         (lsp-auto-guess-root t)
         (lsp-session-file (expand-file-name "session" dir))
         (lsp-enable-file-watchers nil)
         (lsp-keep-workspace-alive nil)
         (inhibit-message t)
         (bufs '()))
    (angelia-tests-write-file (expand-file-name "a.txt" dir) "alpha\n")
    (angelia-tests-write-file (expand-file-name "b c.txt" dir) "beta\n")
    (make-directory (expand-file-name ".git" dir))
    (setq lsp-language-id-configuration
          (cons '(text-mode . "plaintext") lsp-language-id-configuration))
    (angelia-client-lsp-lsp-mode-setup
     "localhost" 'text-mode
     (format "f=$(mktemp -u); mkfifo $f; exec 3<&0; cat <&3 >$f & ANGELIA_STDIN_FIFO=$f emacs -Q --batch -l %s -l %s -f angelia-server-main"
             angelia-tests--server-source
             (expand-file-name "tests/fake-lsp-server.el" angelia-tests--project-root)))
    (setq angelia-tests--lsp-requests 0)
    (let ((spy (lambda (&rest _) (cl-incf angelia-tests--lsp-requests))))
      (unwind-protect
          (progn
            (advice-add 'angelia-client--request :before spy)
            (dolist (name '("a.txt" "b c.txt"))
              (let ((buf (find-file-noselect (concat url "/" name))))
                (push buf bufs)
                (with-current-buffer buf
                  (text-mode)
                  (lsp)
                  (with-timeout (15)
                    (while (not (cl-some (lambda (w)
                                           (eq 'initialized (lsp--workspace-status w)))
                                         (lsp-workspaces)))
                      (accept-process-output nil 0.05)))
                  (should (lsp-workspaces)))))
            (princ (format "lsp-mode: %d blocking requests for two files\n"
                           angelia-tests--lsp-requests))
            (should (< angelia-tests--lsp-requests 60))
            ;; Both files share one server, and locations come back as URLs.
            (with-current-buffer (car bufs)
              (should (= 1 (length (delete-dups
                                    (cl-mapcan (lambda (b)
                                                 (with-current-buffer b
                                                   (copy-sequence (lsp-workspaces))))
                                               bufs)))))
              (let ((loc (lsp-request "textDocument/definition"
                                      (lsp--text-document-position-params))))
                (should (equal (concat url "/b c.txt")
                               (lsp--uri-to-path (lsp-get loc :uri))))))
            (should (lsp--files-same-host (concat url "/a.txt") (concat url "/x")))
            (should-not (lsp--files-same-host (concat url "/a.txt") "/etc/passwd")))
        (advice-remove 'angelia-client--request spy)
        (dolist (b bufs) (with-current-buffer b (set-buffer-modified-p nil))
                (kill-buffer b))
        (angelia-tests-ensure-no-connections)
        (delete-directory dir t)))))

(ert-deftest test-lsp-mode-survives-a-cut ()
  "With a server that keeps running, lsp-mode does not notice a lost link."
  (skip-unless angelia-tests--have-lsp-mode)
  (angelia-tests-ensure-no-connections)
  (let* ((angelia-client-persistent-server t)
         (dir (make-temp-file "angelia-lsp-" t))
         (lsp-auto-guess-root t)
         (lsp-session-file (expand-file-name "session" dir))
         (lsp-enable-file-watchers nil)
         (lsp-keep-workspace-alive nil)
         (lsp-debounce-full-sync-notifications nil)
         (inhibit-message t)
         (state (lambda () (lsp-request "fake/state" nil)))
         buf)
    (angelia-tests-write-file (expand-file-name "a.txt" dir) "alpha\n")
    (make-directory (expand-file-name ".git" dir))
    (setq lsp-language-id-configuration
          (cons '(text-mode . "plaintext") lsp-language-id-configuration))
    (angelia-client-lsp-lsp-mode-setup
     "localhost" 'text-mode
     (format "f=$(mktemp -u); mkfifo $f; exec 3<&0; cat <&3 >$f & ANGELIA_STDIN_FIFO=$f emacs -Q --batch -l %s -l %s -f angelia-server-main"
             angelia-tests--server-source
             (expand-file-name "tests/fake-lsp-server.el" angelia-tests--project-root)))
    (setq buf (find-file-noselect (concat "/@angelia:localhost:" dir "/a.txt")))
    (unwind-protect
        (with-current-buffer buf
          (text-mode)
          (lsp)
          (with-timeout (15 (ert-fail "no language server"))
            (while (not (cl-some (lambda (w) (eq 'initialized (lsp--workspace-status w)))
                                 (lsp-workspaces)))
              (accept-process-output nil 0.05)))
          (let ((pid (lsp-get (funcall state) :pid))
                (workspaces (lsp-workspaces))
                (angelia-client-auto-reconnect nil))
            (signal-process (angelia-client--master-process
                             (gethash "localhost" angelia-client--masters))
                            'SIGKILL)
            (sleep-for 0.5)
            (goto-char (point-min))
            (insert "\u20ac")
            (let ((t0 (float-time)))
              (should-error (funcall state))
              (should (< (- (float-time) t0) 1)))
            (angelia-client-connect "localhost")
            (should (equal workspaces (lsp-workspaces)))
            (let ((now (funcall state)))
              (should (= pid (lsp-get now :pid)))
              (should (equal "\u20acalpha\n" (lsp-get now :text))))))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf)
      (angelia-tests-ensure-no-connections)
      (delete-directory dir t))))

;;; test-lsp-mode.el ends here
