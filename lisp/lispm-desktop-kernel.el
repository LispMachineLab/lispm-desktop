;;; lispm-desktop-kernel.el --- Background work in lispm-kernel, once asked for  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; lispm-kernel is LispM's runtime for work Emacs should not wait on: a
;; Common Lisp program, SBCL's runtime and the kernel's core in one
;; executable, that Emacs runs as a process.  The two talk in
;; S-expressions; it does the work on threads of its own and Emacs takes
;; the results in a little at a time, on the desktop's frame clock
;; (lispm-desktop-frame.el), which this file sets as the kernel's
;; `lispm-kernel-scheduler': elsewhere timers take them in.  It reads the
;; agents' sessions for the sidebar, through lispm-agent's session
;; readers, makes the downloads package.el makes in the background, as
;; the App Store's refresh of the package archives, which url.el would
;; make on Emacs's thread, and runs the programs LispM runs without
;; waiting for them, through `lispm-exec', as ps for the Buffer Manager
;; and git for Software Update, which Emacs would fork itself to run; see
;; lispm-kernel-desktop.el, lispm-kernel-package.el and
;; lispm-kernel-exec.el in its repository.
;;
;; It is on unless `lispm-desktop-kernel' is nil: Use LispM Kernel in
;; Control Panels' Kernel panel, `setopt', or Custom, where toggling it
;; applies it.  Either takes effect at once, and nothing needs
;; restarting: turned on, the kernel starts; turned off, it stops; one
;; that exits is started again by itself.  Its Lisp is found or installed
;; as the other LispM projects are, see lispm-desktop-deps.el, and its
;; program is downloaded as built for this computer, and kept only when
;; its SHA-256 is the one pinned in the kernel's own repository
;; (lisp/lispm-kernel-program-sums.eld); nobody is made to build it,
;; though `lispm-kernel-program-source' can ask SBCL to build it.  Turned
;; on by the user, what it lacks is got in the Installer, which shows how
;; far it is (lispm-desktop-needs.el); on by default, it is got quietly.
;; Until the program is there, and wherever it cannot be, the sidebar
;; reads sessions as it does without the kernel, url.el downloads for
;; package.el, Emacs runs the programs, and the kernel says why: in
;; *Messages* alone, unless it was asked for, and in the Kernel panel.

;;; Code:

(require 'cl-lib)
(require 'lispm-desktop-core)
(require 'lispm-desktop-deps)
(require 'lispm-desktop-frame)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-loading)
(require 'lispm-desktop-needs)
(require 'lispm-ui-frp)
(require 'lispm-exec)

(defvar lispm-kernel-sessions-mode)
(defvar lispm-kernel-desktop-mode)
(defvar lispm-kernel-package-mode)
(defvar lispm-kernel-exec-mode)
(defvar lispm-kernel-scheduler)
(defvar lispm-kernel-slice-seconds)
(defvar lispm-kernel-desktop-program)
(defvar lispm-kernel-desktop-last-error)
(defvar lispm-kernel-program-problem)
(defvar lispm-kernel-program-progress)
(defvar lispm-kernel-program-source)
(defvar lispm-kernel-program-obtained-functions)
(defvar lispm-kernel-program-progress-functions)
(defvar lispm-kernel-exec-timeout)
(defvar lispm-kernel-experimental-plan)
(defvar lispm-kernel-desktop-start-hook)
(defvar lispm-kernel-desktop-local-restarted-hook)
(defvar lispm-control-plane--sessions)
(defvar lispm-control-plane--list-waiters)
(declare-function lispm-control-session-runtime "ext:lispm-control-plane" (session))
(declare-function lispm-control-session-state "ext:lispm-control-plane" (session))
(declare-function lispm-control-session-turn-id "ext:lispm-control-plane" (session))
(declare-function lispm-control-session-turns-owned "ext:lispm-control-plane" (session))
(declare-function lispm-control-session-active-effects "ext:lispm-control-plane" (session))
(declare-function lispm-control-session-pending-approvals "ext:lispm-control-plane" (session))
(declare-function lispm-control-session-resync-waiters "ext:lispm-control-plane" (session))
(declare-function widget-value "wid-edit" (widget))
(declare-function widget-value-set "wid-edit" (widget value))
(declare-function lispm-desktop-settings--shown-p "lispm-desktop-settings" (panel))
(declare-function lispm-desktop-settings--render "lispm-desktop-settings" ())
(declare-function lispm-kernel-dispatch "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-live-p "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-hello "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-requests "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-waiters "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-desktop-peek-runtime "ext:lispm-kernel-desktop" (&optional root))
(declare-function lispm-kernel-same-host-p "ext:lispm-kernel" (runtime path))
(declare-function lispm-kernel-local-path "ext:lispm-kernel" (path))
(declare-function lispm-kernel-submit "ext:lispm-kernel" (runtime job input &rest keys))
(declare-function lispm-kernel-cancel "ext:lispm-kernel" (runtime id))
(declare-function lispm-kernel-supersede "ext:lispm-kernel" (runtime owner generation))
(declare-function lispm-kernel-package-mode "ext:lispm-kernel-package" (&optional arg))
(declare-function lispm-kernel-exec-mode "ext:lispm-kernel-exec" (&optional arg))
(declare-function lispm-kernel-exec-locally "ext:lispm-kernel-exec" (program args callback &rest keys))
(declare-function lispm-kernel-exec--runtime "ext:lispm-kernel-exec" (&optional job directory))
(declare-function lispm-kernel-exec--environment "ext:lispm-kernel-exec" (directory))
(declare-function lispm-kernel-exec--remote-environment "ext:lispm-kernel-exec" (local-directory))
(declare-function lispm-kernel-exec--finish "ext:lispm-kernel-exec" (program callback status value output))
(declare-function lispm-kernel-exec--call "ext:lispm-kernel-exec" (callback &rest arguments))
(declare-function lispm-kernel-desktop-status "ext:lispm-kernel-desktop" ())
(declare-function lispm-kernel-desktop-restart "ext:lispm-kernel-desktop" ())
(declare-function lispm-kernel-program-file "ext:lispm-kernel-program" ())
(declare-function lispm-kernel-program-obtain "ext:lispm-kernel-program" ())
(declare-function lispm-kernel-program-stop "ext:lispm-kernel-program" ())
(declare-function lispm-desktop-console-error "lispm-desktop-console"
                  (source message &optional details))
(declare-function lispm-kernel-program-busy-p "ext:lispm-kernel-program" ())
(declare-function custom-variable-save "cus-edit" (widget))
(declare-function lm-version "lisp-mnt" (&optional file))
(declare-function widget-default-notify "wid-edit" (widget child &optional event))

(defcustom lispm-desktop-kernel t
  "Non-nil reads the agents' sessions in the background with lispm-kernel,
and has it make package.el's downloads and run LispM's programs in the
background.
It takes effect at once, set from Control Panels' Kernel panel, with
`setopt', or in Custom, where toggling it applies and saves it.  What the
kernel lacks, its Lisp and its program, is got: in the Installer, which
shows how far it is, once it was asked for; quietly while it is on by
default.  Until then, and where it cannot be, the sidebar reads the
sessions, url.el downloads and Emacs runs the programs, as with nil."
  :type '(boolean :notify lispm-desktop-kernel--toggled)
  :group 'lispm-desktop)

(defcustom lispm-desktop-kernel-experimental-plan nil
  "Non-nil starts lispm-kernel with `--experimental-plan'.
This opts into experimental algebraic Plan IR jobs, stamp-cached file
reads, and opt-in agent wave scheduling.  Toggling it from Control
Panels' Kernel panel, `setopt', or Custom applies immediately and
restarts the kernel when running."
  :type '(boolean :notify lispm-desktop-kernel--plan-toggled)
  :group 'lispm-desktop)

(defun lispm-desktop-kernel--asked-p ()
  "Return non-nil when `lispm-desktop-kernel' was set with Custom or
`setopt', rather than left as it is by default."
  (or (get 'lispm-desktop-kernel 'saved-value)
      (get 'lispm-desktop-kernel 'customized-value)))

(defun lispm-desktop-kernel--toggled (widget child &optional event)
  "Apply and save `lispm-desktop-kernel' once Custom's toggle changed it,
as a check box does, rather than when Apply is pressed.
This is the :notify of the option's value WIDGET; CHILD and EVENT are
passed on to Custom."
  (widget-default-notify widget child event)
  (let ((variable (widget-get widget :parent)))
    ;; A widget is a list, its type first.
    (when (and variable (eq (car variable) 'custom-variable))
      ;; Once the toggle is done with: saving draws the option anew.
      (run-at-time 0 nil (lambda ()
                           (when (and (widget-get variable :custom-state)
                                      (not (eq (widget-get variable :custom-state) 'saved)))
                             (custom-variable-save variable)))))))

(defvar lispm-desktop-kernel--plan-verify-timer nil
  "Timer verifying that a restarted kernel advertises `:experimental-plan'.")

(defvar lispm-desktop-kernel--plan-reconcile-timer nil
  "Timer reconciling an already-running kernel once hello arrives and it is idle.")

(defvar lispm-desktop-kernel--plan-reverting nil
  "Non-nil while rolling back `lispm-desktop-kernel-experimental-plan'.")

(defvar lispm-desktop-kernel--plan-saved-client nil
  "Cons `(t . VALUE)' holding the kernel client's prior Plan IR flag.")

(defun lispm-desktop-kernel--plan-toggled (widget child &optional event)
  "Apply and validate experimental Plan IR before Custom saves it.
WIDGET, CHILD, and EVENT are passed on to `widget-default-notify'."
  (widget-default-notify widget child event)
  (let ((variable (widget-get widget :parent))
        (buf (current-buffer)))
    (when (and variable (eq (car variable) 'custom-variable))
      (run-at-time
       0 nil
       (lambda ()
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (when (and (widget-get variable :custom-state)
                        (not (eq (widget-get variable :custom-state) 'saved)))
               (let ((val (widget-value widget)))
                 (condition-case err
                     (progn
                       ;; Apply fallible change before Custom marks saved-value.
                       (lispm-desktop-kernel-apply-experimental-plan val t)
                       (let ((lispm-desktop-kernel--plan-reverting t))
                         (custom-variable-save variable)))
                   (error
                    (widget-value-set widget lispm-desktop-kernel-experimental-plan)
                    (signal (car err) (cdr err)))))))))))))

;;;; What it needs

(defun lispm-desktop-kernel--program-p ()
  "Return non-nil when lispm-kernel's program is there, or one is named."
  (or (bound-and-true-p lispm-kernel-desktop-program)
      (and (fboundp 'lispm-kernel-program-file) (lispm-kernel-program-file))))

(defun lispm-desktop-kernel--load ()
  "Load the kernel's Lisp, found where it is, see
`lispm-desktop-deps-ensure', installed when it is not."
  (lispm-desktop-deps-ensure 'lispm-kernel)
  (require 'lispm-kernel-desktop)
  (when (and (boundp 'lispm-kernel-desktop-start-hook)
             (featurep 'lispm-agents)
             (not (require 'lispm-agents-kernel-sessions nil t)))
    (user-error "This lispm-agent lacks `lispm-agents-kernel-sessions'; update it")))

(defun lispm-desktop-kernel-installed-p ()
  "Return non-nil when lispm-kernel can run here as it is: its Lisp is
found, nothing installed for it, and its program is there."
  (and (lispm-desktop-deps-present-p 'lispm-kernel)
       (progn (lispm-desktop-kernel--load)
              (lispm-desktop-kernel--program-p))))

(defun lispm-desktop-kernel--getting-p ()
  "Return non-nil while lispm-kernel's program is downloaded or built."
  (cond ((fboundp 'lispm-kernel-program-busy-p) (lispm-kernel-program-busy-p))
        ;; lispm-kernel before 0.4.0 has it under a private name.
        ((fboundp 'lispm-kernel-program--busy-p) (funcall 'lispm-kernel-program--busy-p))))

(defun lispm-desktop-kernel--problem ()
  "Return why lispm-kernel's program could not be had, a sentence."
  (or (bound-and-true-p lispm-kernel-program-problem)
      (lispm-desktop-tr "Its program could not be had.")))

(defun lispm-desktop-kernel-need ()
  "Return lispm-kernel as the Installer gets it, a need of
lispm-desktop-needs.el: its Lisp, then its program."
  (list 'program "lispm-kernel"
        :for (lispm-desktop-tr "background work, as reading the agents' sessions")
        :present #'lispm-desktop-kernel-installed-p
        :install #'lispm-desktop-kernel--install))

(defun lispm-desktop-kernel--follow (report done)
  "Call REPORT as lispm-kernel's program is downloaded or built, and DONE
once it is there, or not; return what stops it.  REPORT and DONE are as
a need's :install takes them."
  (let* ((note (if (eq (bound-and-true-p lispm-kernel-program-source) 'build)
                   (lispm-desktop-tr "Building its program with SBCL…")
                 (lispm-desktop-tr "Downloading its program…")))
         (progress nil)
         (obtained nil)
         (forget (lambda ()
                   (remove-hook 'lispm-kernel-program-progress-functions progress)
                   (remove-hook 'lispm-kernel-program-obtained-functions obtained))))
    (setq progress (lambda (fraction) (funcall report note fraction))
          obtained (lambda (there)
                     (funcall forget)
                     (funcall done (unless there (lispm-desktop-kernel--problem)))))
    (add-hook 'lispm-kernel-program-progress-functions progress)
    (add-hook 'lispm-kernel-program-obtained-functions obtained)
    (funcall report note (bound-and-true-p lispm-kernel-program-progress))
    (lambda ()
      (funcall forget)
      (when (fboundp 'lispm-kernel-program-stop)
        (lispm-kernel-program-stop)))))

(defun lispm-desktop-kernel--install (report done)
  "Get what lispm-kernel lacks, for the Installer: its Lisp, then its
program, downloaded, or built when `lispm-kernel-program-source' says so.
REPORT and DONE are as a need's :install takes them, see
lispm-desktop-needs.el; return what stops the program's download, or nil
once it is done."
  (unless (lispm-desktop-deps-present-p 'lispm-kernel)
    (funcall report (lispm-desktop-tr "Getting its Lisp…"))
    ;; package-vc installs it here, Emacs waiting: shown first.
    (redisplay t))
  (lispm-desktop-with-loading lispm-desktop-needs-buffer-name
    (lispm-desktop-kernel--load))
  (if (lispm-desktop-kernel--program-p)
      (ignore (funcall done nil))
    (pcase (lispm-kernel-program-obtain)
      ('ready (ignore (funcall done nil)))
      ('pending (lispm-desktop-kernel--follow report done))
      (_ (ignore (funcall done (lispm-desktop-kernel--problem)))))))

(defun lispm-desktop-kernel--when-started (function)
  "Call FUNCTION now, or once Emacs has started, while it starts: the
Installer's window opens over the desktop."
  (if after-init-time
      (funcall function)
    (letrec ((once (lambda ()
                     (remove-hook 'window-setup-hook once)
                     (funcall function))))
      (add-hook 'window-setup-hook once))))

(defun lispm-desktop-kernel--get ()
  "Have the Installer get what lispm-kernel lacks, then turn it on, unless
`lispm-desktop-kernel' was set to nil meanwhile."
  (lispm-desktop-kernel--when-started
   (lambda ()
     (lispm-desktop-needs-install
      (list (lispm-desktop-kernel-need)) "LispM"
      (lambda (present)
        (when (and present lispm-desktop-kernel)
          (lispm-desktop-kernel-apply t t)))))))

;;;; On the frame clock
;;
;; The kernel's messages are taken in on the desktop's frame clock rather
;; than by timers, after the terminals: `lispm-kernel-scheduler' asks the
;; clock for a frame, and the clock's client `lispm-kernel' takes them in
;; within what is left of it.  A kernel's Lisp of before 0.4.0 does so
;; itself (lispm-kernel-broker.el), and is left to.

(defconst lispm-desktop-kernel-clock-depth 10
  "The kernel's depth on the frame clock: after the terminals, at 0.")

(defvar lispm-desktop-kernel--waiting nil
  "The kernels whose messages the frame clock takes in next, in the order
they asked.")

(defun lispm-desktop-kernel--schedule (runtime)
  "Have the frame clock take in RUNTIME's messages; return non-nil, as it
takes them.  This is `lispm-kernel-scheduler' while the kernel is on."
  (unless (memq runtime lispm-desktop-kernel--waiting)
    (setq lispm-desktop-kernel--waiting (append lispm-desktop-kernel--waiting (list runtime))))
  (lispm-desktop-frame-request 'lispm-kernel)
  t)

(defun lispm-desktop-kernel--frame (deadline)
  "Take in the waiting kernels' messages until DEADLINE, a `float-time', at
least one each; return non-nil while some wait still, for the clock to
come back.  This is the frame clock's client `lispm-kernel'."
  (let ((runtimes lispm-desktop-kernel--waiting))
    (setq lispm-desktop-kernel--waiting nil)
    (dolist (runtime runtimes)
      ;; What is left over asks again, see `lispm-desktop-kernel--schedule'.
      (let ((lispm-kernel-slice-seconds (max 0 (- deadline (float-time)))))
        (lispm-kernel-dispatch runtime)))
    (and lispm-desktop-kernel--waiting t)))

(defun lispm-desktop-kernel--clock-on ()
  "Take the kernel's messages in on the frame clock, unless its Lisp does
so itself."
  (unless (featurep 'lispm-kernel-broker)
    (lispm-desktop-frame-add-client 'lispm-kernel #'lispm-desktop-kernel--frame
                                    lispm-desktop-kernel-clock-depth)
    (setq lispm-kernel-scheduler #'lispm-desktop-kernel--schedule)))

(defun lispm-desktop-kernel--clock-off ()
  "Leave the kernel's messages to timers again, those waiting taken in now."
  (when (eq (bound-and-true-p lispm-kernel-scheduler) #'lispm-desktop-kernel--schedule)
    (setq lispm-kernel-scheduler nil)
    (lispm-desktop-frame-remove-client 'lispm-kernel)
    (let ((runtimes lispm-desktop-kernel--waiting))
      (setq lispm-desktop-kernel--waiting nil)
      (mapc #'lispm-kernel-dispatch runtimes))))

;;;; On and off

(defun lispm-desktop-kernel--mode ()
  "Return the kernel's mode reading the agents' sessions:
`lispm-kernel-sessions-mode', or its name before lispm-kernel 0.4.0."
  (if (fboundp 'lispm-kernel-sessions-mode) 'lispm-kernel-sessions-mode 'lispm-kernel-desktop-mode))

(defun lispm-desktop-kernel--on-p ()
  "Return non-nil while the kernel's mode reading the agents' sessions is on."
  (or (bound-and-true-p lispm-kernel-sessions-mode)
      (bound-and-true-p lispm-kernel-desktop-mode)))

(defun lispm-desktop-kernel--plan-configured-p ()
  "Return non-nil when `lispm-desktop-kernel-experimental-plan' was explicitly set."
  (or lispm-desktop-kernel-experimental-plan
      (get 'lispm-desktop-kernel-experimental-plan 'saved-value)
      (get 'lispm-desktop-kernel-experimental-plan 'customized-value)))

(defun lispm-desktop-kernel--turn-on ()
  "Turn on the kernel's mode reading the agents' sessions, which gets the
kernel's program in the background, its messages on the frame clock,
then `lispm-kernel-package-mode' and `lispm-kernel-exec-mode', where the
kernel's Lisp has them."
  (lispm-desktop-kernel--load)
  (add-hook 'lispm-kernel-desktop-start-hook #'lispm-desktop-kernel--on-runtime-start)
  (add-hook 'lispm-kernel-desktop-local-restarted-hook
            #'lispm-desktop-kernel--on-runtime-restarted)
  (let* ((was-on (lispm-desktop-kernel--on-p))
         (configured (lispm-desktop-kernel--plan-configured-p))
         (target (and lispm-desktop-kernel-experimental-plan t))
         (supported (lispm-desktop-kernel-experimental-plan-supported-p))
         (effective (and target supported)))
    (when (and target (not supported))
      (lispm-desktop-console-error
       "lispm-kernel"
       (lispm-desktop-tr "Experimental Plan IR requires a newer lispm-kernel client")))
    ;; Preserve independent kernel Plan preferences when Desktop's option was never configured.
    (when configured
      (unless lispm-desktop-kernel--plan-saved-client
        (setq lispm-desktop-kernel--plan-saved-client
              (cons t (and (bound-and-true-p lispm-kernel-experimental-plan) t))))
      (setq lispm-kernel-experimental-plan effective))
    (lispm-desktop-kernel--clock-on)
    (if (not was-on)
        (progn
          (funcall (lispm-desktop-kernel--mode) 1)
          (when (and configured effective (not noninteractive)
                     (fboundp 'lispm-kernel-desktop-peek-runtime))
            (when-let* ((rt (lispm-kernel-desktop-peek-runtime)))
              (lispm-desktop-kernel--watch-experimental-plan rt nil 30 nil))))
      ;; Defer reconciliation until any variable watcher commits `lispm-desktop-kernel'.
      (when configured
        (run-at-time 0 nil #'lispm-desktop-kernel--reconcile-runtime effective))))
  (when (and (require 'lispm-kernel-package nil t) (not lispm-kernel-package-mode))
    (lispm-kernel-package-mode 1))
  (when (and (require 'lispm-kernel-exec nil t) (not lispm-kernel-exec-mode))
    (lispm-kernel-exec-mode 1)))

(defun lispm-desktop-kernel-apply (on &optional asked)
  "Turn lispm-kernel on when ON is non-nil, else off, at once.
On, it starts as soon as it has what it needs.  When it was ASKED for,
by default when `lispm-desktop-kernel' was set rather than left on by
default, the Installer gets what it lacks, showing how far it is, see
`lispm-desktop-kernel-need'; else that is got quietly.  Until then the
sidebar reads the sessions itself.  What goes wrong is said, in
*Messages* alone unless it was asked for, and leaves the desktop as it
was.  A batch Emacs, as an installer's, gets the Lisp and leaves the
modes off."
  (if on
      (let ((asked (or asked (lispm-desktop-kernel--asked-p))))
        (condition-case err
            (cond
             (noninteractive (lispm-desktop-deps-ensure 'lispm-kernel))
             ((or (not asked) (lispm-desktop-deps-present-p 'lispm-kernel))
              (lispm-desktop-kernel--turn-on)
              ;; Its program comes in the background: the Installer shows
              ;; how far.
              (when (and asked (lispm-desktop-kernel--getting-p))
                (lispm-desktop-kernel--get)))
             (t (lispm-desktop-kernel--get)))
          ;; On by default, it says so in *Messages* alone, as where no
          ;; program is published for the computer it would at every start.
          (error (let ((inhibit-message (or inhibit-message (not asked))))
                   (lispm-desktop-console-error
                    "lispm-kernel"
                    (lispm-desktop-tr "lispm-kernel could not be turned on: %s"
                                      (error-message-string err)))))))
    (when (bound-and-true-p lispm-kernel-exec-mode)
      (lispm-kernel-exec-mode -1))
    (when (bound-and-true-p lispm-kernel-package-mode)
      (lispm-kernel-package-mode -1))
    (when (lispm-desktop-kernel--on-p)
      (funcall (lispm-desktop-kernel--mode) -1))
    (lispm-desktop-kernel--cancel-plan-verify)
    (lispm-desktop-kernel--cancel-plan-reconcile)
    (remove-hook 'lispm-kernel-desktop-start-hook #'lispm-desktop-kernel--on-runtime-start)
    (remove-hook 'lispm-kernel-desktop-local-restarted-hook
                 #'lispm-desktop-kernel--on-runtime-restarted)
    (when lispm-desktop-kernel--plan-saved-client
      (setq lispm-kernel-experimental-plan (cdr lispm-desktop-kernel--plan-saved-client)
            lispm-desktop-kernel--plan-saved-client nil))
    (lispm-desktop-kernel--clock-off)))

(defun lispm-desktop-kernel-restart ()
  "Start lispm-kernel again at once, or try again to turn it on."
  (interactive)
  (cond ((not lispm-desktop-kernel)
         (user-error (lispm-desktop-tr "lispm-kernel is off")))
        ((not (lispm-desktop-kernel--on-p))
         (lispm-desktop-kernel-apply t t))
        ((fboundp 'lispm-kernel-desktop-restart)
         (lispm-kernel-desktop-restart))
        (t (funcall (lispm-desktop-kernel--mode) -1)
           (funcall (lispm-desktop-kernel--mode) 1))))

(defun lispm-desktop-kernel--why (error)
  "Return ERROR, a sentence, an error or a summary, as a sentence."
  (cond ((stringp error) error)
        ((and (consp error) (symbolp (car error)) (get (car error) 'error-conditions))
         (error-message-string error))
        (error (format "%s" error))))

(defun lispm-desktop-kernel-status ()
  "Return how lispm-kernel stands, for Control Panels to say:
  (off)                   `lispm-desktop-kernel' is nil
  (installing FRACTION)   what it lacks is got, FRACTION of it, or nil
                          while that is not known
  (running PID SINCE)     it runs as the process PID since SINCE, a
                          `float-time'; both nil when not known
  (exited WHY AT)         it exited, WHY says why, and starts again by
                          itself at AT, a `float-time'
  (stopped WHY)           it is on, but does not run, WHY says why"
  (let ((job (lispm-desktop-needs-job-state (lispm-desktop-kernel-need))))
    (cond ((not lispm-desktop-kernel) '(off))
          ((memq (car job) '(waiting installing)) (list 'installing (nth 1 job)))
          ((not (lispm-desktop-kernel--on-p))
           (list 'stopped (or (nth 2 job)
                              (bound-and-true-p lispm-kernel-program-problem)
                              (lispm-desktop-kernel--why (bound-and-true-p lispm-kernel-desktop-last-error)))))
          ((fboundp 'lispm-kernel-desktop-status)
           (pcase (lispm-kernel-desktop-status)
             (`(running ,process ,since) (list 'running (process-id process) since))
             (`(exited ,why ,at) (list 'exited why at))
             (`(getting ,fraction) (list 'installing fraction))
             (_ (list 'stopped nil))))
          ((lispm-desktop-kernel--getting-p) (list 'installing nil))
          (t (list 'running nil nil)))))

(defun lispm-desktop-kernel-experimental-plan-supported-p ()
  "Return non-nil when the installed `lispm-kernel' client supports Plan IR."
  (and (or (featurep 'lispm-kernel-plan)
           (locate-library "lispm-kernel-plan"))
       (or (not (featurep 'lispm-kernel))
           (custom-variable-p 'lispm-kernel-experimental-plan))
       t))

(defun lispm-desktop-kernel--control-plane-busy-p (runtime)
  "Return non-nil when RUNTIME has active kernel-managed agent turns or waiters."
  (or (and (boundp 'lispm-control-plane--list-waiters)
           (consp lispm-control-plane--list-waiters))
      (and (boundp 'lispm-control-plane--sessions)
           (hash-table-p lispm-control-plane--sessions)
           (let ((busy nil))
             (maphash
              (lambda (_id sess)
                (when (and (not busy)
                           (or (not (fboundp 'lispm-control-session-runtime))
                               (null (lispm-control-session-runtime sess))
                               (eq (lispm-control-session-runtime sess) runtime))
                           (or (and (fboundp 'lispm-control-session-state)
                                    (not (eq (lispm-control-session-state sess) :idle)))
                               (and (fboundp 'lispm-control-session-turns-owned)
                                    (lispm-control-session-turns-owned sess))
                               (and (fboundp 'lispm-control-session-turn-id)
                                    (lispm-control-session-turn-id sess))
                               (and (fboundp 'lispm-control-session-active-effects)
                                    (let ((ht (lispm-control-session-active-effects sess)))
                                      (and (hash-table-p ht) (> (hash-table-count ht) 0))))
                               (and (fboundp 'lispm-control-session-pending-approvals)
                                    (let ((ht (lispm-control-session-pending-approvals sess)))
                                      (and (hash-table-p ht) (> (hash-table-count ht) 0))))
                               (and (fboundp 'lispm-control-session-resync-waiters)
                                    (consp (lispm-control-session-resync-waiters sess)))))
                  (setq busy t)))
              lispm-control-plane--sessions)
             busy))))

(defun lispm-desktop-kernel--env-experimental-plan-p ()
  "Return non-nil when `LISPM_KERNEL_EXPERIMENTAL_PLAN' enables Plan IR via env."
  (let ((raw (getenv "LISPM_KERNEL_EXPERIMENTAL_PLAN")))
    (and (stringp raw)
         (> (length raw) 0)
         (not (member (downcase raw) '("0" "false" "no" "off")))
         t)))

(defun lispm-desktop-kernel--runtime-busy-p (runtime)
  "Return non-nil when RUNTIME has in-flight or undrained requests or agent turns.
Checks pending tables regardless of process liveness so an exited runtime's
`lost' callbacks finish dispatching before replacement."
  (and runtime
       (or (and (fboundp 'lispm-kernel-runtime-requests)
                (let ((reqs (lispm-kernel-runtime-requests runtime)))
                  (and (hash-table-p reqs) (> (hash-table-count reqs) 0))))
           (and (fboundp 'lispm-kernel-runtime-waiters)
                (consp (lispm-kernel-runtime-waiters runtime)))
           (lispm-desktop-kernel--control-plane-busy-p runtime))))

(defun lispm-desktop-kernel--runtime-plan-enabled-p (runtime)
  "Return `:yes', `:no', or nil when RUNTIME's hello feature state is unknown."
  (when (and runtime (fboundp 'lispm-kernel-runtime-hello))
    (when-let* ((hello (lispm-kernel-runtime-hello runtime)))
      (if (memq :experimental-plan (plist-get hello :features)) :yes :no))))

(defun lispm-desktop-kernel--cancel-plan-verify ()
  "Cancel any pending experimental Plan IR startup verification timer."
  (when (timerp lispm-desktop-kernel--plan-verify-timer)
    (cancel-timer lispm-desktop-kernel--plan-verify-timer))
  (setq lispm-desktop-kernel--plan-verify-timer nil))

(defun lispm-desktop-kernel--cancel-plan-reconcile ()
  "Cancel any pending experimental Plan IR startup reconciliation timer."
  (when (timerp lispm-desktop-kernel--plan-reconcile-timer)
    (cancel-timer lispm-desktop-kernel--plan-reconcile-timer))
  (setq lispm-desktop-kernel--plan-reconcile-timer nil))

(defun lispm-desktop-kernel--refresh-panel ()
  "Redraw the Kernel Control Panel if it is currently visible."
  (when (and (fboundp 'lispm-desktop-settings--shown-p)
             (fboundp 'lispm-desktop-settings--render)
             (lispm-desktop-settings--shown-p 'kernel))
    (lispm-desktop-settings--render)))

(defun lispm-desktop-kernel--on-runtime-start ()
  "Attach Plan IR verification whenever a local kernel runtime starts."
  (when (and (not noninteractive)
             (lispm-desktop-kernel--on-p)
             lispm-desktop-kernel-experimental-plan
             (bound-and-true-p lispm-kernel-experimental-plan)
             (fboundp 'lispm-kernel-desktop-peek-runtime))
    (when-let* ((rt (lispm-kernel-desktop-peek-runtime)))
      (lispm-desktop-kernel--watch-experimental-plan rt nil 30 nil))))

(defun lispm-desktop-kernel--on-runtime-restarted ()
  "Schedule verification on the replacement runtime after a local restart."
  (when (and (not noninteractive)
             lispm-desktop-kernel-experimental-plan
             (bound-and-true-p lispm-kernel-experimental-plan))
    (run-at-time 0 nil #'lispm-desktop-kernel--on-runtime-start)))

(defun lispm-desktop-kernel--reconcile-runtime (effective)
  "Keep reconciling an already-running kernel with EFFECTIVE until idle."
  (lispm-desktop-kernel--cancel-plan-reconcile)
  (when (and (not noninteractive)
             lispm-desktop-kernel
             (lispm-desktop-kernel--on-p)
             (eq effective (and lispm-desktop-kernel-experimental-plan
                                (lispm-desktop-kernel-experimental-plan-supported-p)
                                t))
             (fboundp 'lispm-kernel-desktop-peek-runtime))
    (let* ((rt (lispm-kernel-desktop-peek-runtime))
           (env-forced (lispm-desktop-kernel--env-experimental-plan-p))
           (want (or effective env-forced))
           (rt-state (lispm-desktop-kernel--runtime-plan-enabled-p rt)))
      (cond
       ((null rt) nil)
       ((or (null rt-state) (lispm-desktop-kernel--runtime-busy-p rt))
        (setq lispm-desktop-kernel--plan-reconcile-timer
              (run-at-time 0.5 nil
                           (lambda ()
                             (setq lispm-desktop-kernel--plan-reconcile-timer nil)
                             (lispm-desktop-kernel--reconcile-runtime effective)))))
       ((or (and want (eq rt-state :no))
            (and (not want) (eq rt-state :yes)))
        (lispm-desktop-kernel-restart)
        (when effective
          (when-let* ((new-rt (lispm-kernel-desktop-peek-runtime)))
            (lispm-desktop-kernel--watch-experimental-plan new-rt nil 30 nil))))))))

(defun lispm-desktop-kernel--rollback-experimental-plan (prev &optional persist)
  "Revert experimental Plan IR setting to PREV and restart if needed and idle.
When PERSIST is non-nil and the option is saved, update Custom's saved value."
  (lispm-desktop-kernel--cancel-plan-verify)
  (lispm-desktop-kernel--cancel-plan-reconcile)
  (let ((lispm-desktop-kernel--plan-reverting t)
        (was-saved (get 'lispm-desktop-kernel-experimental-plan 'saved-value)))
    (setq lispm-kernel-experimental-plan prev)
    (if (and persist was-saved)
        (customize-save-variable 'lispm-desktop-kernel-experimental-plan prev)
      (setq lispm-desktop-kernel-experimental-plan prev))
    (when (and lispm-desktop-kernel (lispm-desktop-kernel--on-p))
      (let* ((rt (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                      (lispm-kernel-desktop-peek-runtime)))
             (already-non-plan
              (and (not prev) rt
                   (fboundp 'lispm-kernel-live-p)
                   (lispm-kernel-live-p rt)
                   (eq (lispm-desktop-kernel--runtime-plan-enabled-p rt) :no))))
        (when (and (not already-non-plan)
                   (not (lispm-desktop-kernel--runtime-busy-p rt)))
          (ignore-errors (lispm-desktop-kernel-restart))))))
  (lispm-desktop-kernel--refresh-panel)
  (lispm-desktop-console-error
   "lispm-kernel"
   (lispm-desktop-tr
    "Experimental Plan IR could not be enabled; kernel executable did not advertise :experimental-plan")))

(defun lispm-desktop-kernel--watch-experimental-plan (runtime prev attempts &optional from-toggle)
  "Verify asynchronously that RUNTIME is live and advertises `:experimental-plan'.
When FROM-TOGGLE is non-nil, roll back and persist PREV on failure; for an
established preference, only roll back in-memory on explicit `:no' handshake."
  (lispm-desktop-kernel--cancel-plan-verify)
  (setq lispm-desktop-kernel--plan-verify-timer
        (run-at-time
         0.15 nil
         (lambda ()
           (setq lispm-desktop-kernel--plan-verify-timer nil)
           (when (and (lispm-desktop-kernel--on-p)
                      lispm-desktop-kernel-experimental-plan
                      (fboundp 'lispm-kernel-desktop-peek-runtime)
                      (eq runtime (lispm-kernel-desktop-peek-runtime)))
             (let ((live (or (not (fboundp 'lispm-kernel-live-p))
                             (lispm-kernel-live-p runtime)))
                   (state (lispm-desktop-kernel--runtime-plan-enabled-p runtime)))
               (cond
                ((not live)
                 (if from-toggle
                     (lispm-desktop-kernel--rollback-experimental-plan prev t)
                   (lispm-desktop-console-error
                    "lispm-kernel"
                    (lispm-desktop-tr
                     "Experimental Plan IR could not be enabled; kernel executable did not advertise :experimental-plan"))))
                ((eq state :yes) nil)
                ((eq state :no)
                 (lispm-desktop-kernel--rollback-experimental-plan prev from-toggle))
                ((<= attempts 1)
                 (if from-toggle
                     (lispm-desktop-kernel--rollback-experimental-plan prev t)
                   (lispm-desktop-console-error
                    "lispm-kernel"
                    (lispm-desktop-tr
                     "Experimental Plan IR could not be enabled; kernel executable did not advertise :experimental-plan"))))
                (t
                 (lispm-desktop-kernel--watch-experimental-plan
                  runtime prev (1- attempts) from-toggle)))))))))

(defun lispm-desktop-kernel--validate-experimental-plan-change (on)
  "Validate whether switching experimental Plan IR to ON is currently allowed.
Signals `user-error' if the client lacks support or the runtime is busy."
  (let ((target (and on t)))
    (when (and target (not (lispm-desktop-kernel-experimental-plan-supported-p)))
      (user-error (lispm-desktop-tr "Experimental Plan IR requires a newer lispm-kernel client")))
    (when (and lispm-desktop-kernel (not noninteractive) (lispm-desktop-kernel--on-p))
      (let* ((rt (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                      (lispm-kernel-desktop-peek-runtime)))
             (prev (and (bound-and-true-p lispm-kernel-experimental-plan) t))
             (env-forced (lispm-desktop-kernel--env-experimental-plan-p))
             (effective (or target env-forced))
             (rt-state (lispm-desktop-kernel--runtime-plan-enabled-p rt))
             (needs-restart (or (not (eq target prev))
                                (and effective (eq rt-state :no))
                                (and (not effective) (eq rt-state :yes)))))
        (when (and needs-restart (lispm-desktop-kernel--runtime-busy-p rt))
          (user-error (lispm-desktop-tr
                       "Cannot restart lispm-kernel while requests are in flight")))))))

(defun lispm-desktop-kernel-apply-experimental-plan (on &optional from-toggle)
  "Apply experimental plan flag ON to `lispm-kernel' and restart if running.
FROM-TOGGLE is non-nil when triggered directly by a user toggle."
  (unless lispm-desktop-kernel--plan-reverting
    (let ((target (and on t))
          (env-forced (lispm-desktop-kernel--env-experimental-plan-p)))
      (lispm-desktop-kernel--validate-experimental-plan-change target)
      (when (and (not target) env-forced)
        (lispm-desktop-console-error
         "lispm-kernel"
         (lispm-desktop-tr
          "LISPM_KERNEL_EXPERIMENTAL_PLAN is set in the environment and keeps Plan IR enabled")))
      (when lispm-desktop-kernel
        (let* ((rt (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                        (lispm-kernel-desktop-peek-runtime)))
               (prev (and (bound-and-true-p lispm-kernel-experimental-plan) t))
               (effective (or target env-forced))
               (rt-state (lispm-desktop-kernel--runtime-plan-enabled-p rt))
               (needs-restart (and (not noninteractive)
                                   (lispm-desktop-kernel--on-p)
                                   (or (not (eq target prev))
                                       (and effective (eq rt-state :no))
                                       (and (not effective) (eq rt-state :yes))))))
          (when (or (not (eq target prev)) needs-restart)
            (lispm-desktop-kernel--cancel-plan-verify)
            (lispm-desktop-kernel--cancel-plan-reconcile)
            (unless lispm-desktop-kernel--plan-saved-client
              (setq lispm-desktop-kernel--plan-saved-client (cons t prev)))
            (setq lispm-kernel-experimental-plan target)
            (when needs-restart
              (condition-case err
                  (progn
                    (lispm-desktop-kernel-restart)
                    (when (and target (fboundp 'lispm-kernel-desktop-peek-runtime))
                      (when-let* ((new-rt (lispm-kernel-desktop-peek-runtime)))
                        (lispm-desktop-kernel--watch-experimental-plan
                         new-rt prev 30 (or from-toggle t)))))
                (error
                 (setq lispm-kernel-experimental-plan prev)
                 (signal (car err) (cdr err)))))))))))

(defun lispm-desktop-kernel--changed (_symbol value operation _where)
  "Apply VALUE, set to `lispm-desktop-kernel' by OPERATION.
This watches the variable once LispM is set up; binding it does nothing."
  (when (eq operation 'set)
    (lispm-desktop-kernel-apply value)))

(defun lispm-desktop-kernel--experimental-plan-changed (_symbol value operation _where)
  "Apply VALUE, set to `lispm-desktop-kernel-experimental-plan' by OPERATION."
  (when (eq operation 'set)
    (lispm-desktop-kernel-apply-experimental-plan value)))

(defun lispm-desktop-kernel-version ()
  "Return the version of lispm-kernel's Lisp, as its header says, or nil
when it is not there."
  (when-let* ((file (locate-library "lispm-kernel.el" t)))
    (require 'lisp-mnt)
    (with-temp-buffer
      (insert-file-contents file nil 0 2048)
      (lm-version))))

(defun lispm-desktop-setup-kernel ()
  "Turn lispm-kernel on when `lispm-desktop-kernel' says so, and follow it.
While it is nil nothing is loaded, nor turned off."
  (when lispm-desktop-kernel
    (lispm-desktop-kernel-apply t))
  (add-variable-watcher 'lispm-desktop-kernel #'lispm-desktop-kernel--changed)
  (add-variable-watcher 'lispm-desktop-kernel-experimental-plan
                        #'lispm-desktop-kernel--experimental-plan-changed))

;;;; CSP-to-FRP Kernel Bridge (Owner, Generation Supersede & Priority)

(defconst lispm-desktop-kernel-owners
  '((buffer-manager . 10)
    (status-pmset   . 11)
    (update         . 12)
    (store          . 13)
    (surface        . 14)
    (standalone     . 15)
    (emms           . 16)
    (display        . 17))
  "Canonical CSP owner IDs for desktop subsystems submitting to `lispm-kernel'.
Owners 1..4 are reserved by `lispm-kernel-desktop', `lispm-kernel-package',
and `lispm-kernel-exec'.")

(defvar lispm-desktop-kernel--owner-generations (make-hash-table :test #'eql)
  "Monotonically increasing CSP generation counter per integer owner ID.")

(defun lispm-desktop-kernel-owner-id (owner)
  "Resolve symbolic or integer OWNER to an integer CSP owner ID in [0, 255]."
  (cond ((integerp owner) owner)
        ((and (symbolp owner) (alist-get owner lispm-desktop-kernel-owners)))
        (t 4)))

(defun lispm-desktop-kernel-generation (owner)
  "Return the current generation of OWNER without advancing it."
  (gethash (lispm-desktop-kernel-owner-id owner)
           lispm-desktop-kernel--owner-generations 0))

(defun lispm-desktop-kernel-next-generation (owner)
  "Advance and return the next generation for OWNER."
  (let* ((id (lispm-desktop-kernel-owner-id owner))
         (next (1+ (gethash id lispm-desktop-kernel--owner-generations 0))))
    (puthash id next lispm-desktop-kernel--owner-generations)
    next))

(defun lispm-desktop-kernel-supersede (owner &optional directory)
  "Advance OWNER's generation and supersede any in-flight kernel requests.
DIRECTORY defaults to `default-directory' for resolving the target runtime."
  (let* ((id (lispm-desktop-kernel-owner-id owner))
         (gen (lispm-desktop-kernel-next-generation id))
         (runtime (and (fboundp 'lispm-kernel-exec--runtime)
                       (lispm-kernel-exec--runtime :exec (or directory default-directory)))))
    (when (and runtime (fboundp 'lispm-kernel-supersede))
      (ignore-errors (lispm-kernel-supersede runtime id gen)))
    gen))

(defun lispm-desktop-kernel--resolve-exec-file (runtime program directory)
  "Resolve executable file for PROGRAM in DIRECTORY on RUNTIME, or nil."
  (let* ((remote (file-remote-p directory))
         (local-cwd (and runtime (directory-file-name (lispm-kernel-local-path directory))))
         (local-program (and runtime (stringp program)
                             (or (not (file-remote-p program))
                                 (equal (file-remote-p program) remote))
                             (lispm-kernel-local-path program)))
         (search (and remote local-program (not (string-search "/" local-program)) t))
         (file (and runtime
                    (if remote
                        (and (stringp local-program)
                             (not (string-empty-p local-program))
                             (if search
                                 local-program
                               (expand-file-name local-program local-cwd)))
                      (and (file-directory-p directory)
                           (when-let* ((found (executable-find program)))
                             (and (file-name-absolute-p found)
                                  (expand-file-name found))))))))
    (and file (list :file file :cwd local-cwd :remote remote :search search))))

(defun lispm-desktop-kernel--fallback-exec (program args callback
                                            &optional input timeout on-output combine-error)
  "Run PROGRAM with ARGS via fallback executor, preserving streaming options."
  (let ((custom-exec (and (boundp 'lispm-exec-function)
                          (functionp lispm-exec-function)
                          (not (eq lispm-exec-function #'lispm-exec-locally))
                          (not (advice-function-member-p 'lispm-kernel-exec--around
                                                         lispm-exec-function)))))
    (if (and (not custom-exec)
             (or on-output combine-error)
             (fboundp 'lispm-kernel-exec-locally))
        (lispm-kernel-exec-locally
         program args callback
         :input input :timeout timeout
         :on-output on-output :combine-error combine-error)
      (let ((keys nil))
        (when combine-error (setq keys (plist-put keys :combine-error combine-error)))
        (when on-output (setq keys (plist-put keys :on-output on-output)))
        (when timeout (setq keys (plist-put keys :timeout timeout)))
        (when input (setq keys (plist-put keys :input input)))
        (if (or on-output combine-error)
            (condition-case nil
                (apply lispm-exec-function program args callback keys)
              (wrong-number-of-arguments
               (if timeout
                   (lispm-exec program args callback :input input :timeout timeout)
                 (lispm-exec program args callback :input input))))
          (if timeout
              (lispm-exec program args callback :input input :timeout timeout)
            (lispm-exec program args callback :input input)))))))

(cl-defun lispm-desktop-kernel--submit-exec (program args callback
                                             &key owner generation (priority 0)
                                             input timeout on-output combine-error)
  "Submit PROGRAM with ARGS to `lispm-kernel' with OWNER, GENERATION, and PRIORITY.
CALLBACK, INPUT, TIMEOUT, ON-OUTPUT, and COMBINE-ERROR follow `lispm-exec'.
Return a zero-argument cancellation function when accepted by the kernel,
or nil when no eligible kernel runtime is active."
  (when (and (bound-and-true-p lispm-kernel-exec-mode)
             (fboundp 'lispm-kernel-exec--runtime)
             (fboundp 'lispm-kernel-submit)
             (or (not (boundp 'lispm-exec-function))
                 (not (functionp lispm-exec-function))
                 (advice-function-member-p 'lispm-kernel-exec--around lispm-exec-function)))
    (let* ((directory (expand-file-name default-directory))
           (runtime (lispm-kernel-exec--runtime :exec directory))
           (resolved (and runtime (lispm-desktop-kernel--resolve-exec-file runtime program directory))))
      (when resolved
        (let* ((file (plist-get resolved :file))
               (local-cwd (plist-get resolved :cwd))
               (remote (plist-get resolved :remote))
               (search (plist-get resolved :search))
               (owner-id (lispm-desktop-kernel-owner-id owner))
               (gen (or generation (lispm-desktop-kernel-generation owner-id)))
               (prio (max -100 (min 100 (or priority 0))))
               (environment process-environment)
               (effective-timeout (or timeout (bound-and-true-p lispm-kernel-exec-timeout) 300))
               (chunks nil)
               (aborted nil)
               (fallback-handle nil)
               id)
          (condition-case nil
              (progn
                (setq id
                      (lispm-kernel-submit
                       runtime 'exec
                       (list :program file :args args :cwd local-cwd
                             :env (if remote
                                      (lispm-kernel-exec--remote-environment local-cwd)
                                    (lispm-kernel-exec--environment directory))
                             :env-inherit (and remote t)
                             :search search
                             :stdin input
                             :timeout effective-timeout
                             :combine-error (and combine-error t))
                       :owner owner-id
                       :generation gen
                       :priority prio
                       :timeout (and effective-timeout (+ effective-timeout 10))
                       :on-result
                       (lambda (kind value)
                         (when (and (not aborted)
                                    (= gen (lispm-desktop-kernel-generation owner-id)))
                           (pcase kind
                             ('chunk
                              (push value chunks)
                              (when on-output
                                (lispm-kernel-exec--call on-output value)))
                             ('rejected
                              (let ((default-directory directory)
                                    (process-environment environment))
                                (setq fallback-handle
                                      (lispm-desktop-kernel--fallback-exec
                                       program args
                                       (lambda (exit out err)
                                         (unless aborted
                                           (funcall callback exit out err)))
                                       input timeout
                                       (and on-output
                                            (lambda (chunk)
                                              (unless aborted
                                                (funcall on-output chunk))))
                                       combine-error))))
                             (_
                              (lispm-ui-frp-batch
                                (lispm-kernel-exec--finish
                                 program callback kind value
                                 (apply #'concat (nreverse chunks))))))))))
                (lambda ()
                  (setq aborted t)
                  (if fallback-handle
                      (lispm-exec-kill fallback-handle)
                    (lispm-kernel-cancel runtime id))))
            (error nil)))))))

(cl-defun lispm-desktop-kernel-exec (program args callback
                                     &key (owner 4) supersede (priority 0)
                                     input timeout on-output combine-error)
  "Run PROGRAM with ARGS in `lispm-kernel' using OWNER, SUPERSEDE and PRIORITY.
CALLBACK, INPUT, TIMEOUT, ON-OUTPUT, and COMBINE-ERROR follow `lispm-exec'.
When SUPERSEDE is non-nil, advances OWNER's generation so older in-flight
requests of OWNER are cancelled in the kernel and on the Emacs side.
Falls back transparently to `lispm-exec' when the kernel is off or stubbed."
  (let* ((owner-id (lispm-desktop-kernel-owner-id owner))
         (gen (if supersede
                  (lispm-desktop-kernel-supersede owner-id)
                (lispm-desktop-kernel-generation owner-id)))
         (wrapped-output
          (and on-output
               (lambda (chunk)
                 (when (= gen (lispm-desktop-kernel-generation owner-id))
                   (lispm-ui-frp-batch
                     (funcall on-output chunk))))))
         (wrapped-callback
          (lambda (exit output errors)
            (when (= gen (lispm-desktop-kernel-generation owner-id))
              (lispm-ui-frp-batch
                (funcall callback exit output errors))))))
    (or (lispm-desktop-kernel--submit-exec
         program args wrapped-callback
         :owner owner-id :generation gen :priority priority
         :input input :timeout timeout
         :on-output wrapped-output :combine-error combine-error)
        (lispm-desktop-kernel--fallback-exec
         program args wrapped-callback
         input timeout wrapped-output combine-error))))

(cl-defun lispm-desktop-kernel-effect-signal (request-signal
                                              &key (owner 4) (priority 0)
                                              transform initial (test #'equal))
  "Create a reactive state signal driven by REQUEST-SIGNAL in `lispm-kernel'.
When REQUEST-SIGNAL emits a non-nil plist `(:program PROG :args ARGS)',
a generational request is submitted for OWNER at PRIORITY.  INITIAL sets
the initial value, TRANSFORM maps successful stdout, and TEST compares
states.  Return `(CONS STATE-SIGNAL EFFECT)' where STATE-SIGNAL holds
`(:status pending|ready|error :value VAL :generation GEN)'."
  (let* ((owner-id (lispm-desktop-kernel-owner-id owner))
         (state-sig (lispm-ui-signal (list :status 'idle :value initial :generation 0) test))
         (eff (lispm-ui-effect
               request-signal
               (lambda (req)
                 (when (and (consp req) (stringp (plist-get req :program)))
                   (let* ((prog (plist-get req :program))
                          (args (plist-get req :args))
                          (dir (or (plist-get req :directory) default-directory))
                          (prev (lispm-ui-signal-peek state-sig))
                          (settled nil)
                          (default-directory dir))
                     (lispm-desktop-kernel-exec
                      prog args
                      (lambda (exit output errors)
                        (setq settled t)
                        (let ((gen (lispm-desktop-kernel-generation owner-id)))
                          (if (eql exit 0)
                              (condition-case err
                                  (let ((val (if transform
                                                 (funcall transform output)
                                               output)))
                                    (lispm-ui-signal-set
                                     state-sig
                                     (list :status 'ready :value val :generation gen)))
                                (error
                                 (lispm-ui-signal-set
                                  state-sig
                                  (list :status 'error
                                        :value (plist-get prev :value)
                                        :error (error-message-string err)
                                        :generation gen))))
                            (lispm-ui-signal-set
                             state-sig
                             (list :status 'error
                                   :value (plist-get prev :value)
                                   :error (or errors exit)
                                   :generation gen)))))
                      :owner owner-id :supersede t :priority priority)
                     (unless settled
                       (lispm-ui-signal-set
                        state-sig
                        (list :status 'pending
                              :value (plist-get prev :value)
                              :generation (lispm-desktop-kernel-generation owner-id)))))))
               t)))
    (cons state-sig eff)))

(provide 'lispm-desktop-kernel)
;;; lispm-desktop-kernel.el ends here
