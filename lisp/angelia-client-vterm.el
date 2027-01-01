;;; -*- lexical-binding: t; -*-
;;; angelia-client-vterm.el --- M-x vterm in remote directories

;; vterm gets its terminal from `make-process', which Angelia provides; see
;; "Terminals for other packages" in `angelia-client-proc.el'.  What is left are
;; the places where vterm takes every remote directory for a TRAMP one.

(require 'cl-lib)
(require 'subr-x)
(require 'angelia-client)
(require 'angelia-client-proc)
(require 'angelia-client-files)

(defvar vterm--process)
(defvar vterm-tramp-shells)

(defun angelia-client-vterm--get-shell (orig)
  "Return the shell for a vterm in an Angelia directory; else call ORIG.
That is the user's login shell there, unless `vterm-tramp-shells' has an entry
for the method \"angelia\"."
  (if (angelia-client-files--parse default-directory)
      (let ((shell (cadr (assoc "angelia" vterm-tramp-shells))))
        (if (stringp shell) shell "${SHELL:-/bin/sh}"))
    (funcall orig)))

(defun angelia-client-vterm--get-directory (orig path)
  "Return the directory for PATH, which the shell in a vterm reported.
In Angelia terminals, PATH is on that host; else call ORIG.  Runs while output is
processed, so it must not ask the host anything."
  (let ((host (car (angelia-client-files--parse default-directory))))
    (cond
     ((not (and host path)) (funcall orig path))
     ((string-match "\\`\\(?:[^@/]*@\\([^:/]*\\):\\)?\\([/~]\\(?:.\\|\n\\)*\\)\\'" path)
      (let ((there (match-string 1 path))
            (dir (match-string 2 path))
            (known (plist-get (gethash host angelia-client--host-info) :hostname)))
        ;; After `ssh elsewhere' in the terminal, paths are not on this host.
        (when (or (null there) (null known)
                  (equal (downcase (car (split-string there "\\.")))
                         (downcase (car (split-string known "\\.")))))
          (concat angelia-client-files--prefix host ":"
                  (file-name-as-directory dir))))))))

(defun angelia-client-vterm--hold (hold)
  "Hold the output of this vterm, or go on, when the local pty cannot do it."
  (when (and (processp vterm--process)
             (process-get vterm--process 'angelia-session))
    (angelia-client--tty-hold vterm--process hold)))

(defun angelia-client-vterm--stop (&rest _)
  "Hold output, as `vterm-copy-mode' needs."
  (angelia-client-vterm--hold t))

(defun angelia-client-vterm--start (&rest _)
  "Let output go on after `angelia-client-vterm--stop'."
  (angelia-client-vterm--hold nil))

(with-eval-after-load 'vterm
  (advice-add 'vterm--get-shell :around #'angelia-client-vterm--get-shell)
  (advice-add 'vterm--get-directory :around #'angelia-client-vterm--get-directory)
  (advice-add 'vterm-send-stop :after #'angelia-client-vterm--stop)
  (advice-add 'vterm-send-start :after #'angelia-client-vterm--start))

(provide 'angelia-client-vterm)
;;; angelia-client-vterm.el ends here
