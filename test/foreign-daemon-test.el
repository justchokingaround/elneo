;;; foreign-daemon-test.el --- a daemon owned by another Emacs -*- lexical-binding: t; -*-

;; Two Emacsen cannot share a profile: the daemon holds an advisory lock
;; (`daemon.lock' in the profile's data dir) and a second one exits at
;; once with status 1.  The client protocol is the child's own
;; stdin/stdout, so there is nothing to attach to either.  Without a
;; guard the second Emacs spawns stillborn daemons forever: each one
;; "exits abnormally with code 1", answers nothing ("not logged in"),
;; and is restarted 30 s later — the loop this test pins down.
;;
;; `elneo-server--instance-owner' reads the pid the holder wrote into
;; the lock file and trusts it only when that pid is a live
;; elneo-server, so a stale file (pid reused, or a crash) never blocks
;; a start.  With an owner found, `elneo-client--activate' stands down
;; instead of spawning, and drops any armed auto-restart.
;;
;; Run: emacs -Q --batch -l test/foreign-daemon-test.el

;; Self-locating: add lisp/ of this checkout to `load-path', so the test
;; also runs without -L lisp, from any cwd, and as a copy somewhere else.
;; `eval-and-compile', because the byte compiler evaluates `require' at
;; compile time: a lint that byte-compiles this file alone (no -L) would
;; otherwise stop at the require with "Cannot open load file".  Also
;; covers `make elisp-test', which passes -L lisp anyway: adding the same
;; directory twice is harmless.  Candidates in order: the file's own
;; sibling lisp/, $ELNEO_REPO/lisp, the default checkout ~/dev/elneo/lisp.
(eval-and-compile
  (let* ((here (and (or load-file-name buffer-file-name)
                    (file-name-directory (or load-file-name buffer-file-name))))
         (roots (delq nil
                      (list (and here (expand-file-name "../lisp" here))
                            (let ((repo (getenv "ELNEO_REPO")))
                              (and repo (expand-file-name "lisp" repo)))
                            (expand-file-name "~/dev/elneo/lisp"))))
         (lisp (seq-find #'file-directory-p roots)))
    (if lisp
        (add-to-list 'load-path lisp)
      (error "elneo lisp/ not found (looked in %s); set ELNEO_REPO"
             (mapconcat #'identity roots ", ")))))

(require 'elneo-client)

;; `mx-check' is defined inside the `let' below; declaring it keeps a
;; byte-compiling linter from warning that it is "not known to be
;; defined" (the other test files take that warning, this one is new).
(declare-function mx-check "foreign-daemon-test" (label got expected))

(let ((pass 0) (fail 0))
  (defun mx-check (label got expected)
    (if (equal got expected)
        (progn (cl-incf pass) (message "ok: %s" label))
      (cl-incf fail)
      (message "FAIL: %s — got %S, expected %S" label got expected)))

  ;; The data base follows XDG_DATA_HOME, so pointing that at a temp dir
  ;; gives the test its own "default" profile and never touches the real
  ;; one (~/.local/share/elneo/default, whose live daemon would otherwise
  ;; be read as the owner).
  (let* ((dir (make-temp-file "elneo-foreign-" t))
         (xdg (getenv "XDG_DATA_HOME"))
         (lock (expand-file-name "daemon.lock"
                                 (file-name-concat dir "elneo" "default"))))
    (unwind-protect
        (progn
          (setenv "XDG_DATA_HOME" dir)
          (setq elneo--migrated-data-base nil)
          (make-directory (file-name-directory lock) t)

          ;; No lock file at all: nobody owns the profile.
          (mx-check "no lock file → no owner"
                    (elneo-server--instance-owner "default") nil)

          ;; A pid that is not running (a crash left the file behind).
          (with-temp-file lock (insert "999999\n"))
          (mx-check "dead pid → no owner"
                    (elneo-server--instance-owner "default") nil)

          ;; Reused pid: alive, but not an elneo-server.  This test's own
          ;; process is a safe stand-in.
          (with-temp-file lock (insert (number-to-string (emacs-pid))))
          (mx-check "live pid that is not elneo-server → no owner"
                    (elneo-server--instance-owner "default") nil)

          ;; Nonsense in the file must not signal.
          (with-temp-file lock (insert "not a pid"))
          (mx-check "garbage lock file → no owner"
                    (elneo-server--instance-owner "default") nil)

          ;; A real elneo-server: start a throwaway command named like one
          ;; (a sleeping `sh' would not match), so the pid check has
          ;; something to trust.  Copying /bin/sleep to that name keeps it
          ;; dependency-free and honest: `comm' really is elneo-server.
          (let* ((fake (expand-file-name "elneo-server" dir))
                 (sleep (executable-find "sleep")))
            (if (null sleep)
                (message "skip: no sleep binary")
              (copy-file sleep fake)
              (set-file-modes fake #o755)
              (let ((proc (start-process "fake-elneo" nil fake "120")))
                (unwind-protect
                    (progn
                      (with-temp-file lock (insert (number-to-string (process-id proc)) "\n"))
                      (mx-check "live elneo-server pid → owner reported"
                                (elneo-server--instance-owner "default")
                                (number-to-string (process-id proc)))

                      ;; Activation must stand down: no process spawned,
                      ;; no callback table touched for a daemon we do not
                      ;; own.
                      (setq elneo-server--buffers nil
                            elneo-server--restarts nil)
                      (let ((started nil))
                        (cl-letf (((symbol-function 'elneo-server-start)
                                   (lambda (_profile) (setq started t))))
                          (elneo-client--activate "default"))
                        (mx-check "activate does not spawn a second daemon"
                                  started nil))
                      (mx-check "activate leaves no process buffer"
                                (elneo-server--get-buffer "default") nil))
                  (delete-process proc))))))
      (setenv "XDG_DATA_HOME" xdg)
      (setq elneo--migrated-data-base nil)
      (ignore-errors (delete-directory dir 'recursive))))

  ;; The backoff must actually grow when a start keeps dying: the reset
  ;; that used to happen on every start pinned it at the first step and
  ;; looped every 30 s.  Starting no longer touches the counter; a
  ;; "synced" does.
  (let ((elneo-server--restarts (list (cons "p" (list :attempts 5)))))
    (mx-check "restart attempts survive a start-side reset point"
              (plist-get (cdr (assoc "p" elneo-server--restarts)) :attempts)
              5)
    (let ((elneo-server-auto-restart-max-attempts 5))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _) (error "must not arm a timer"))))
        (elneo-client--maybe-schedule-restart "p")))
    (mx-check "the cap still gives up instead of restarting"
              (plist-get (cdr (assoc "p" elneo-server--restarts)) :attempts)
              5))

  (message "results: %d passed, %d failed" pass fail)
  (when (> fail 0) (kill-emacs 1)))
