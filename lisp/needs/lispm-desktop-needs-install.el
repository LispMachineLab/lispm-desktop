;;; lispm-desktop-needs-install.el --- Install for Needs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-needs.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'lispm-desktop-core)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-i18n)

(defvar lispm-desktop-needs-homebrew-installer)
(defvar lispm-desktop-needs-lock-regexp)
(defvar lispm-desktop-needs-lock-tries)
(defvar lispm-desktop-needs-lock-wait)
(declare-function lispm-desktop-needs-cargo "lispm-desktop-needs" ())
(defvar lispm-desktop-needs-poll)
(defvar lispm-desktop-needs-poll-limit)
(defvar lispm-desktop-needs-log-buffer-name)
(declare-function lispm-desktop-needs-name "lispm-desktop-needs" (need))
(declare-function lispm-desktop-needs-get "lispm-desktop-needs" (need property))
(declare-function lispm-desktop-needs-key "lispm-desktop-needs" (need))
(declare-function lispm-desktop-needs-brew "lispm-desktop-needs" ())
(declare-function lispm-desktop-needs--in-cargo-directory "lispm-desktop-needs" (name))
(defvar lispm-desktop-needs--command-line-tools)
(declare-function lispm-desktop-needs-command-line-tools-p "lispm-desktop-needs" ())
(defvar lispm-desktop-needs--applications)
(declare-function lispm-desktop-needs-present-p "lispm-desktop-needs" (need))
(declare-function lispm-desktop-needs-refresh "lispm-desktop-needs" (needs))
(declare-function lispm-desktop-needs-provider "lispm-desktop-needs" (need))
(declare-function lispm-desktop-needs-installable-p "lispm-desktop-needs" (need))
(declare-function lispm-desktop-needs-brewed-p "lispm-desktop-needs" (need))
(declare-function lispm-desktop-needs--status "lispm-desktop-needs" ())
(declare-function lispm-desktop-needs--render "lispm-desktop-needs" ())
(declare-function lispm-desktop-needs-show "lispm-desktop-needs" ())
(declare-function lispm-ui-alert "lispm-ui-ask" (icon message buttons &optional detail))
(declare-function lispm-desktop-terminal-make "lispm-desktop-term" (name program &rest args))
(declare-function lispm-desktop-terminal-live-p "lispm-desktop-term" (buffer))
(declare-function lispm-desktop-sidebar-show-in-main "lispm-desktop-sidebar" (buffer))
(declare-function lispm-desktop-console-report "lispm-desktop-console"
                  (severity source message &optional details))

;;;; Installing

(cl-defstruct (lispm-desktop-needs--job (:constructor lispm-desktop-needs--make-job)
                                         (:copier nil))
  "An install or uninstall the Installer runs or has run: ACTION is
`install' or `uninstall'.  STATE is `waiting', `installing' while either
runs, then `installed' or `removed', `failed' or `cancelled'."
  need who (action 'install) (state 'waiting) note error (tries 0) since
  ;; How much of an install of LispM's own is done, from 0 to 1, when it
  ;; says, and what stops it.
  fraction stop)

(defvar lispm-desktop-needs--jobs nil
  "The installs of the Installer's run, in order.")

(defvar lispm-desktop-needs--requests nil
  "What waits for installs to end: (KEYS . CALLBACK).")

(defvar lispm-desktop-needs--process nil
  "The install running, a process, or nil.")

(defvar lispm-desktop-needs--timer nil
  "The Installer's timer: its next look, try, or frame of its bar.")

(defvar lispm-desktop-needs--homebrew nil
  "Where installing Homebrew stands: nil, or (TERMINAL . SINCE) while its
installer runs, or `declined' when the user said not to install it.")

(defvar lispm-desktop-needs--frame 0
  "The frame of the progress bar's stripes, as they move.")

(defun lispm-desktop-needs--active-p (job)
  "Return non-nil while JOB waits or runs."
  (memq (lispm-desktop-needs--job-state job) '(waiting installing)))

(defun lispm-desktop-needs--done-p (job)
  "Return non-nil when JOB did what it was for: installed, or uninstalled."
  (memq (lispm-desktop-needs--job-state job) '(installed removed)))

(defun lispm-desktop-needs--uninstall-p (job)
  "Return non-nil when JOB uninstalls rather than installs."
  (eq (lispm-desktop-needs--job-action job) 'uninstall))

(defun lispm-desktop-needs-job-state (need)
  "Return where the Installer is with NEED, the same kind and name: nil
when its run has nothing to do with it, else (STATE FRACTION ERROR),
STATE `waiting', `installing', `installed', `removed', `failed' or
`cancelled', FRACTION how much is done when known, ERROR why it failed."
  (when-let* ((job (seq-find (lambda (job) (equal (lispm-desktop-needs-key (lispm-desktop-needs--job-need job))
                                                  (lispm-desktop-needs-key need)))
                             lispm-desktop-needs--jobs)))
    (list (lispm-desktop-needs--job-state job) (lispm-desktop-needs--job-fraction job)
          (lispm-desktop-needs--job-error job))))

(defun lispm-desktop-needs-running-p ()
  "Return non-nil while the Installer has installs or uninstalls to do."
  (seq-some #'lispm-desktop-needs--active-p lispm-desktop-needs--jobs))

(defun lispm-desktop-needs--queue (needs who action then)
  "Queue ACTION, `install' or `uninstall', of each of NEEDS, of WHO, a
name, in the Installer, and start; THEN is called as
`lispm-desktop-needs-install' says.  A need that cannot be done fails at
once; one already waiting or running the same way is left as it is."
  (let ((keys (mapcar #'lispm-desktop-needs-key needs)))
    (unless (lispm-desktop-needs-running-p)
      ;; A new run: what the last one did is put away.
      (setq lispm-desktop-needs--jobs nil
            lispm-desktop-needs--homebrew (and (consp lispm-desktop-needs--homebrew)
                                               lispm-desktop-needs--homebrew)))
    (dolist (need needs)
      (unless (seq-find (lambda (job) (and (lispm-desktop-needs--active-p job)
                                           (eq (lispm-desktop-needs--job-action job) action)
                                           (equal (lispm-desktop-needs-key (lispm-desktop-needs--job-need job))
                                                  (lispm-desktop-needs-key need))))
                        lispm-desktop-needs--jobs)
        (let ((possible (or (eq action 'uninstall) (lispm-desktop-needs-installable-p need))))
          (setq lispm-desktop-needs--jobs
                (append (seq-remove (lambda (job) (and (not (lispm-desktop-needs--active-p job))
                                                       (equal (lispm-desktop-needs-key (lispm-desktop-needs--job-need job))
                                                              (lispm-desktop-needs-key need))))
                                    lispm-desktop-needs--jobs)
                        (list (lispm-desktop-needs--make-job
                               :need need :who who :action action
                               :state (if possible 'waiting 'failed)
                               :error (unless possible (lispm-desktop-tr "Nothing here installs it.")))))))))
    (if (null needs)
        (when then (funcall then t))
      (when then (push (cons keys then) lispm-desktop-needs--requests))
      ;; What nothing installs has failed already.
      (lispm-desktop-needs--answer)
      (lispm-desktop-needs-show)
      (lispm-desktop-needs--next))))

(defun lispm-desktop-needs-install (needs who &optional then)
  "Install NEEDS, which WHO, a name, uses, unasked: the caller asked.
Those present or installing already are left; the others wait their turn
in the Installer.  THEN, if given, is called with non-nil once all of
NEEDS are present, or with nil once one could not be installed."
  (lispm-desktop-needs--queue (lispm-desktop-needs--with-cargo (seq-remove #'lispm-desktop-needs-present-p needs))
                              who 'install then))

(defun lispm-desktop-needs--with-cargo (needs)
  "Return NEEDS, Cargo before the first that Cargo builds, while it is
missing."
  (let ((cargo (and (seq-find (lambda (need) (eq (car (lispm-desktop-needs-provider need)) 'cargo)) needs)
                    (not (lispm-desktop-needs-present-p (lispm-desktop-needs-cargo)))
                    (not (seq-find (lambda (need) (equal (lispm-desktop-needs-key need) '(program . "cargo")))
                                   needs))
                    (list (lispm-desktop-needs-cargo)))))
    (mapcan (lambda (need)
              (if (and cargo (eq (car (lispm-desktop-needs-provider need)) 'cargo))
                  (prog1 (append cargo (list need)) (setq cargo nil))
                (list need)))
            needs)))

(defun lispm-desktop-needs-uninstall (needs who &optional then)
  "Uninstall NEEDS, which WHO, a name, used, with Homebrew, unasked: the
caller asked, and made sure nothing else needs them.  Only those Homebrew
installed are, see `lispm-desktop-needs-brewed-p'; they wait their turn
in the Installer, as installs do.  THEN, if given, is called with non-nil
once all of them are gone, or with nil once one could not be."
  (lispm-desktop-needs--queue (seq-filter #'lispm-desktop-needs-brewed-p needs) who 'uninstall then))

(defun lispm-desktop-needs--next ()
  "Start the next install or uninstall waiting, unless one runs; else end
the run."
  (unless (or (process-live-p lispm-desktop-needs--process)
              (seq-find (lambda (job) (eq (lispm-desktop-needs--job-state job) 'installing))
                        lispm-desktop-needs--jobs))
    (if-let* ((job (seq-find (lambda (job) (eq (lispm-desktop-needs--job-state job) 'waiting))
                             lispm-desktop-needs--jobs)))
        (cond ((lispm-desktop-needs--uninstall-p job)
               (if (lispm-desktop-needs-brewed-p (lispm-desktop-needs--job-need job))
                   (lispm-desktop-needs--brew-run job)
                 (lispm-desktop-needs--end job 'removed)))
              ((lispm-desktop-needs-present-p (lispm-desktop-needs--job-need job))
               (lispm-desktop-needs--end job 'installed))
              (t (pcase (lispm-desktop-needs-provider (lispm-desktop-needs--job-need job))
                   (`(lisp ,function) (lispm-desktop-needs--lisp-run job function))
                   (`(,(or 'brew 'cask) . ,_) (lispm-desktop-needs--brew-run job))
                   (`(cargo ,crate) (lispm-desktop-needs--cargo-run job crate))
                   ('(xcode) (lispm-desktop-needs--xcode-install job)))))
      (lispm-desktop-needs--finish)))
  (lispm-desktop-needs--render))

(defun lispm-desktop-needs--end (job state &optional error)
  "End JOB in STATE, `installed', `removed', `failed' or `cancelled', with
ERROR."
  (setf (lispm-desktop-needs--job-state job) state
        (lispm-desktop-needs--job-error job) error
        (lispm-desktop-needs--job-note job) nil
        (lispm-desktop-needs--job-fraction job) nil
        (lispm-desktop-needs--job-stop job) nil)
  (clrhash lispm-desktop-needs--applications)
  (pcase state
    ('failed
     (lispm-desktop-console-report
      'error "Installer"
      (if (lispm-desktop-needs--uninstall-p job)
          (lispm-desktop-tr "%s could not be uninstalled."
                            (lispm-desktop-needs-name (lispm-desktop-needs--job-need job)))
        (lispm-desktop-tr "%s could not be installed."
                          (lispm-desktop-needs-name (lispm-desktop-needs--job-need job))))
      error))
    ('cancelled
     (lispm-desktop-console-report 'note "Installer" (lispm-desktop-tr "Stopped."))))
  (when (eq state 'installed)
    (lispm-desktop-needs-refresh (list (lispm-desktop-needs--job-need job))))
  (lispm-desktop-needs--answer)
  (run-at-time 0 nil #'lispm-desktop-needs--next))

(defun lispm-desktop-needs--answer ()
  "Call back what waited for installs that have all ended."
  (let ((ended (lambda (key)
                 (not (seq-find (lambda (job)
                                  (and (lispm-desktop-needs--active-p job)
                                       (equal (lispm-desktop-needs-key (lispm-desktop-needs--job-need job)) key)))
                                lispm-desktop-needs--jobs))))
        (done (lambda (key)
                (seq-find (lambda (job)
                            (and (lispm-desktop-needs--done-p job)
                                 (equal (lispm-desktop-needs-key (lispm-desktop-needs--job-need job)) key)))
                          lispm-desktop-needs--jobs))))
    (dolist (request lispm-desktop-needs--requests)
      (when (seq-every-p ended (car request))
        (setq lispm-desktop-needs--requests (delq request lispm-desktop-needs--requests))
        (funcall (cdr request) (seq-every-p done (car request)))))))

(defun lispm-desktop-needs--finish ()
  "End the run: say so, and close the Installer after a while when all
went well, as nothing is left to read."
  (when (timerp lispm-desktop-needs--timer)
    (cancel-timer lispm-desktop-needs--timer))
  (setq lispm-desktop-needs--timer nil)
  (when (and lispm-desktop-needs--jobs
             (seq-every-p #'lispm-desktop-needs--done-p lispm-desktop-needs--jobs))
    (message "%s" (lispm-desktop-needs--status))
    (run-at-time 4 nil (lambda ()
                         (unless (or (lispm-desktop-needs-running-p)
                                     (seq-remove #'lispm-desktop-needs--done-p lispm-desktop-needs--jobs))
                           (lispm-desktop-app-window-close 'installer))))))

;;;;; Homebrew

(defun lispm-desktop-needs--log (text)
  "Add TEXT to the Installer's log."
  (with-current-buffer (get-buffer-create lispm-desktop-needs-log-buffer-name)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert text))))

(defun lispm-desktop-needs--brew-run (job)
  "Install or uninstall JOB's need with Homebrew; to install, Homebrew
first if need be."
  (let ((brew (lispm-desktop-needs-brew)))
    (cond
     (brew
      (pcase-let* ((need (lispm-desktop-needs--job-need job))
                   (`(,provider ,name) (lispm-desktop-needs-provider need))
                   (uninstall (lispm-desktop-needs--uninstall-p job))
                   (head (and (not uninstall) (eq provider 'brew) (lispm-desktop-needs-get need :head)))
                   (arguments `(,(if uninstall "uninstall" "install") ,(if (eq provider 'cask) "--cask" "--formula")
                                ,@(and head '("--HEAD")) ,name))
                   (process-environment (append '("HOMEBREW_NO_AUTO_UPDATE=1" "HOMEBREW_NO_ENV_HINTS=1"
                                                  "NONINTERACTIVE=1")
                                                process-environment))
                   (start (with-current-buffer (get-buffer-create lispm-desktop-needs-log-buffer-name)
                            (point-max))))
        (setf (lispm-desktop-needs--job-state job) 'installing
              (lispm-desktop-needs--job-since job) (float-time)
              (lispm-desktop-needs--job-note job) (if uninstall
                                                      (lispm-desktop-tr "Uninstalling with Homebrew…")
                                                    (lispm-desktop-tr "Installing with Homebrew…")))
        (lispm-desktop-needs--log (format "\n$ brew %s\n" (string-join arguments " ")))
        (setq lispm-desktop-needs--process
              (make-process
               :name "lispm-desktop-needs" :noquery t :connection-type 'pipe
               :command (cons brew arguments)
               :filter (lambda (_process output)
                         (save-match-data
                           (lispm-desktop-needs--log output)
                           (when-let* ((line (car (last (split-string output "\n" t "[ \t\r]+")))))
                             (setf (lispm-desktop-needs--job-note job) line))
                           (lispm-desktop-needs--render)))
               :sentinel (lambda (process _event)
                           (unless (process-live-p process)
                             (lispm-desktop-needs--brew-ended job process start)))))
        (lispm-desktop-needs--tick)))
     ;; Without Homebrew, nothing it installed is left to uninstall.
     ((lispm-desktop-needs--uninstall-p job)
      (lispm-desktop-needs--end job 'removed))
     ((eq lispm-desktop-needs--homebrew 'declined)
      (lispm-desktop-needs--end job 'failed (lispm-desktop-tr "Homebrew is not installed.")))
     ((consp lispm-desktop-needs--homebrew)
      (setf (lispm-desktop-needs--job-note job)
            (lispm-desktop-tr "Waiting for Homebrew's installer in the terminal…")))
     (t (lispm-desktop-needs--offer-homebrew job)))))

(defun lispm-desktop-needs--brew-ended (job process start)
  "End JOB, whose PROCESS installed or uninstalled it, its log since START."
  (setq lispm-desktop-needs--process nil)
  (let* ((log (with-current-buffer (get-buffer-create lispm-desktop-needs-log-buffer-name)
                (buffer-substring-no-properties (min start (point-max)) (point-max))))
         (need (lispm-desktop-needs--job-need job)))
    (cond
     ((eq (lispm-desktop-needs--job-state job) 'cancelled))
     ((and (eq (process-exit-status process) 0) (lispm-desktop-needs--uninstall-p job))
      (lispm-desktop-needs--end job 'removed))
     ((and (eq (process-exit-status process) 0) (lispm-desktop-needs-present-p need))
      (lispm-desktop-needs--end job 'installed))
     ((eq (process-exit-status process) 0)
      (lispm-desktop-needs--end job 'failed (lispm-desktop-tr "Homebrew installed it, but %s is not to be found."
                                                              (lispm-desktop-needs-name need))))
     ((and (string-match-p lispm-desktop-needs-lock-regexp log)
           (< (lispm-desktop-needs--job-tries job) lispm-desktop-needs-lock-tries))
      (cl-incf (lispm-desktop-needs--job-tries job))
      (setf (lispm-desktop-needs--job-state job) 'installing
            (lispm-desktop-needs--job-note job) (lispm-desktop-tr "Waiting for another Homebrew to finish…"))
      (run-at-time lispm-desktop-needs-lock-wait nil
                   (lambda ()
                     (when (eq (lispm-desktop-needs--job-state job) 'installing)
                       (setf (lispm-desktop-needs--job-state job) 'waiting)
                       (lispm-desktop-needs--next)))))
     (t (lispm-desktop-needs--end job 'failed (lispm-desktop-needs--error log))))))

(defun lispm-desktop-needs--error (log &optional failed)
  "Return what went wrong, as LOG, an install's or uninstall's output,
says it; FAILED, by default that Homebrew failed, when it says nothing."
  (let ((lines (split-string log "\n" t "[ \t\r]+")))
    (or (car (last (seq-filter (lambda (line)
                                 (let ((case-fold-search nil))
                                   (string-match-p "\\`\\(?:Error:\\|error\\(?::\\|\\[\\)\\)" line)))
                               lines)))
        (car (last lines))
        failed
        (lispm-desktop-tr "Homebrew failed."))))

(defun lispm-desktop-needs--offer-homebrew (job)
  "Ask whether to install Homebrew for JOB; install it in a terminal if so."
  (if (eq 'install
          (lispm-ui-alert
           'caution (lispm-desktop-tr "Install Homebrew first?")
           `((,(lispm-desktop-tr "Cancel") cancel cancel)
             (,(lispm-desktop-tr "Install Homebrew") install default))
           (let ((name (lispm-desktop-needs-name (lispm-desktop-needs--job-need job))))
             (if (eq system-type 'darwin)
                 (lispm-desktop-tr "%s comes from Homebrew, the package manager most Mac programs come from.  Its installer runs in a terminal, where it asks for your password." name)
               (lispm-desktop-tr "%s comes from Homebrew, a package manager for macOS and GNU/Linux.  Its installer runs in a terminal, where it asks for your password." name)))))
      (let ((terminal (lispm-desktop-terminal-make "Homebrew Installer" "/bin/bash" "-c"
                                                   lispm-desktop-needs-homebrew-installer)))
        (lispm-desktop-sidebar-show-in-main terminal)
        (setq lispm-desktop-needs--homebrew (cons terminal (float-time)))
        (setf (lispm-desktop-needs--job-note job)
              (lispm-desktop-tr "Waiting for Homebrew's installer in the terminal…"))
        (lispm-desktop-needs--tick))
    (setq lispm-desktop-needs--homebrew 'declined)
    (dolist (other lispm-desktop-needs--jobs)
      (when (and (eq (lispm-desktop-needs--job-state other) 'waiting)
                 (memq (car (lispm-desktop-needs-provider (lispm-desktop-needs--job-need other))) '(brew cask)))
        (setf (lispm-desktop-needs--job-state other) 'failed
              (lispm-desktop-needs--job-error other) (lispm-desktop-tr "Homebrew is not installed."))))
    (lispm-desktop-needs--answer)
    (run-at-time 0 nil #'lispm-desktop-needs--next)))

(defun lispm-desktop-needs--look-for-homebrew ()
  "Go on once Homebrew's installer has installed it; fail what needs it
once the installer ended without, or after too long."
  (pcase-let ((`(,terminal . ,since) lispm-desktop-needs--homebrew))
    (cond ((lispm-desktop-needs-brew)
           (setq lispm-desktop-needs--homebrew nil)
           (lispm-desktop-needs--next))
          ((or (not (lispm-desktop-terminal-live-p terminal))
               (> (- (float-time) since) lispm-desktop-needs-poll-limit))
           (setq lispm-desktop-needs--homebrew nil)
           (dolist (job lispm-desktop-needs--jobs)
             (when (and (eq (lispm-desktop-needs--job-state job) 'waiting)
                        (memq (car (lispm-desktop-needs-provider (lispm-desktop-needs--job-need job))) '(brew cask)))
               (setf (lispm-desktop-needs--job-state job) 'failed
                     (lispm-desktop-needs--job-error job)
                     (lispm-desktop-tr "Homebrew's installer ended without installing it."))))
           (lispm-desktop-needs--answer)
           (lispm-desktop-needs--next)))))

;;;;; Cargo

(defun lispm-desktop-needs--cargo-run (job crate)
  "Build JOB's need with Cargo, from CRATE."
  (let ((cargo (or (executable-find "cargo") (lispm-desktop-needs--in-cargo-directory "cargo")))
        (start (with-current-buffer (get-buffer-create lispm-desktop-needs-log-buffer-name)
                 (point-max)))
        (arguments (list "install" "--locked" crate)))
    (if (not cargo)
        (lispm-desktop-needs--end job 'failed (lispm-desktop-tr "Cargo, which builds it, is not installed."))
      (setf (lispm-desktop-needs--job-state job) 'installing
            (lispm-desktop-needs--job-since job) (float-time)
            (lispm-desktop-needs--job-note job) (lispm-desktop-tr "Building with Cargo…"))
      (lispm-desktop-needs--log (format "\n$ cargo %s\n" (string-join arguments " ")))
      (setq lispm-desktop-needs--process
            (make-process
             :name "lispm-desktop-needs" :noquery t :connection-type 'pipe
             :command (cons cargo arguments)
             :filter (lambda (_process output)
                       (save-match-data
                         (lispm-desktop-needs--log output)
                         (when-let* ((line (car (last (split-string output "\n" t "[ \t\r]+")))))
                           (setf (lispm-desktop-needs--job-note job) line))
                         (lispm-desktop-needs--render)))
             :sentinel (lambda (process _event)
                         (unless (process-live-p process)
                           (lispm-desktop-needs--cargo-ended job process start)))))
      (lispm-desktop-needs--tick))))

(defun lispm-desktop-needs--cargo-ended (job process start)
  "End JOB, whose PROCESS built it with Cargo, its log since START."
  (setq lispm-desktop-needs--process nil)
  (let ((log (with-current-buffer (get-buffer-create lispm-desktop-needs-log-buffer-name)
               (buffer-substring-no-properties (min start (point-max)) (point-max))))
        (need (lispm-desktop-needs--job-need job)))
    (cond
     ((eq (lispm-desktop-needs--job-state job) 'cancelled))
     ((and (eq (process-exit-status process) 0) (lispm-desktop-needs-present-p need))
      (lispm-desktop-needs--end job 'installed))
     ((eq (process-exit-status process) 0)
      (lispm-desktop-needs--end job 'failed (lispm-desktop-tr "Cargo built it, but %s is not to be found."
                                                              (lispm-desktop-needs-name need))))
     (t (lispm-desktop-needs--end job 'failed (lispm-desktop-needs--error log (lispm-desktop-tr "Cargo failed.")))))))

;;;;; LispM's own

(defun lispm-desktop-needs--lisp-run (job function)
  "Install JOB's need with FUNCTION, its :install: see the Commentary."
  (let* ((need (lispm-desktop-needs--job-need job))
         (running (lambda () (eq (lispm-desktop-needs--job-state job) 'installing)))
         (report (lambda (note &optional fraction)
                   (when (funcall running)
                     (unless (equal note (lispm-desktop-needs--job-note job))
                       (lispm-desktop-needs--log (concat note "\n")))
                     (setf (lispm-desktop-needs--job-note job) note
                           (lispm-desktop-needs--job-fraction job) fraction)
                     (lispm-desktop-needs--render))))
         (done (lambda (&optional error)
                 (when (funcall running)
                   (cond (error
                          (lispm-desktop-needs--log (concat error "\n"))
                          (lispm-desktop-needs--end job 'failed error))
                         ((lispm-desktop-needs-present-p need) (lispm-desktop-needs--end job 'installed))
                         (t (lispm-desktop-needs--end
                             job 'failed (lispm-desktop-tr "It was installed, but %s is not to be found."
                                                           (lispm-desktop-needs-name need)))))))))
    (setf (lispm-desktop-needs--job-state job) 'installing
          (lispm-desktop-needs--job-since job) (float-time)
          (lispm-desktop-needs--job-note job) (lispm-desktop-tr "Installing…")
          (lispm-desktop-needs--job-fraction job) nil)
    (lispm-desktop-needs--log (format "\n%s\n" (lispm-desktop-needs-name need)))
    (lispm-desktop-needs--tick)
    (condition-case err
        (let ((stop (funcall function report done)))
          ;; It may have ended already.
          (when (and (functionp stop) (funcall running))
            (setf (lispm-desktop-needs--job-stop job) stop)))
      (error (funcall done (error-message-string err))))))

;;;;; Apple's command line tools

(defun lispm-desktop-needs--xcode-install (job)
  "Have Apple's window install its command line tools for JOB, and wait."
  (setf (lispm-desktop-needs--job-state job) 'installing
        (lispm-desktop-needs--job-since job) (float-time)
        (lispm-desktop-needs--job-note job) (lispm-desktop-tr "Finish installing in Apple's window…"))
  (lispm-desktop-needs--log "\n$ xcode-select --install\n")
  (ignore-errors (call-process "xcode-select" nil (get-buffer-create lispm-desktop-needs-log-buffer-name) nil
                               "--install"))
  (lispm-desktop-needs--tick))

(defun lispm-desktop-needs--look-for-xcode (job)
  "End JOB once Apple's command line tools are installed, or after too long."
  (setq lispm-desktop-needs--command-line-tools nil)
  (cond ((lispm-desktop-needs-command-line-tools-p) (lispm-desktop-needs--end job 'installed))
        ((> (- (float-time) (lispm-desktop-needs--job-since job)) lispm-desktop-needs-poll-limit)
         (lispm-desktop-needs--end job 'failed (lispm-desktop-tr "Apple's installer did not finish.")))))

;;;;; The Installer's clock

(defun lispm-desktop-needs--tick ()
  "Move the progress bar, and look for what another program installs."
  (when (timerp lispm-desktop-needs--timer)
    (cancel-timer lispm-desktop-needs--timer))
  (setq lispm-desktop-needs--timer
        (run-at-time 0.25 nil
                     (lambda ()
                       (setq lispm-desktop-needs--timer nil)
                       (when (lispm-desktop-needs-running-p)
                         (cl-incf lispm-desktop-needs--frame)
                         (when (zerop (mod lispm-desktop-needs--frame (* 4 lispm-desktop-needs-poll)))
                           (if (consp lispm-desktop-needs--homebrew)
                               (lispm-desktop-needs--look-for-homebrew)
                             (when-let* ((job (seq-find (lambda (job)
                                                          (and (eq (lispm-desktop-needs--job-state job) 'installing)
                                                               (equal (lispm-desktop-needs-provider
                                                                       (lispm-desktop-needs--job-need job))
                                                                      '(xcode))))
                                                        lispm-desktop-needs--jobs)))
                               (lispm-desktop-needs--look-for-xcode job))))
                         (lispm-desktop-needs--render)
                         (lispm-desktop-needs--tick))))))

;;;; Stopping and trying again

(defun lispm-desktop-needs-stop ()
  "Stop the installs: the one running, and those waiting."
  (interactive)
  (when (process-live-p lispm-desktop-needs--process)
    (delete-process lispm-desktop-needs--process))
  (setq lispm-desktop-needs--process nil
        lispm-desktop-needs--homebrew nil)
  (let ((stops nil))
    (dolist (job lispm-desktop-needs--jobs)
      (when (lispm-desktop-needs--active-p job)
        (when (lispm-desktop-needs--job-stop job)
          (push (lispm-desktop-needs--job-stop job) stops))
        (setf (lispm-desktop-needs--job-state job) 'cancelled
              (lispm-desktop-needs--job-note job) nil
              (lispm-desktop-needs--job-fraction job) nil
              (lispm-desktop-needs--job-stop job) nil
              (lispm-desktop-needs--job-error job) (lispm-desktop-tr "Stopped."))))
    ;; Stopped once they are, what they then say is not heard.
    (mapc (lambda (stop) (ignore-errors (funcall stop))) stops))
  (lispm-desktop-needs--answer)
  (lispm-desktop-needs--next))

(defun lispm-desktop-needs-failed-p ()
  "Return non-nil when an install of the Installer's run failed or stopped."
  (seq-find (lambda (job) (memq (lispm-desktop-needs--job-state job) '(failed cancelled)))
            lispm-desktop-needs--jobs))

(defun lispm-desktop-needs-retry ()
  "Try again what failed or was stopped."
  (interactive)
  (let ((jobs (seq-filter (lambda (job) (and (memq (lispm-desktop-needs--job-state job) '(failed cancelled))
                                             (or (lispm-desktop-needs--uninstall-p job)
                                                 (lispm-desktop-needs-installable-p (lispm-desktop-needs--job-need job)))))
                          lispm-desktop-needs--jobs)))
    (unless jobs
      (user-error (lispm-desktop-tr "Nothing to try again")))
    (when (eq lispm-desktop-needs--homebrew 'declined)
      (setq lispm-desktop-needs--homebrew nil))
    (dolist (job jobs)
      (setf (lispm-desktop-needs--job-state job) 'waiting
            (lispm-desktop-needs--job-error job) nil
            (lispm-desktop-needs--job-tries job) 0))
    (lispm-desktop-needs--next)))

(defun lispm-desktop-needs-show-log ()
  "Show what the installs wrote."
  (interactive)
  (let ((buffer (get-buffer-create lispm-desktop-needs-log-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'special-mode) (special-mode))
      (goto-char (point-max)))
    (pop-to-buffer buffer)))

(provide 'lispm-desktop-needs-install)
;;; lispm-desktop-needs-install.el ends here
