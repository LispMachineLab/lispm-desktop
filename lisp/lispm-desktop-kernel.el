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
(defvar lispm-kernel-experimental-plan-wrapper-safe)
(defvar lispm-kernel-desktop-start-function)
(declare-function lispm-kernel-dispatch "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-p "ext:lispm-kernel" (object))
(declare-function lispm-kernel-live-p "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-pending-p "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-hello "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-exited "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-process "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-program "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-stderr "ext:lispm-kernel" (runtime))
(declare-function lispm-desktop-settings-refresh-kernel "lispm-desktop-settings" ())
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

(defcustom lispm-desktop-kernel-experimental-plan 'inherit
  "Whether Desktop starts lispm-kernel with `--experimental-plan'.
When `inherit' (the default), follows `lispm-kernel-experimental-plan'
(which defaults to nil).  Set to t to opt into experimental algebraic
Plan IR jobs, stamp-cached file reads, and opt-in agent wave scheduling,
or nil to explicitly disable it.  Takes effect when lispm-kernel starts
or restarts."
  :type '(choice (const :tag "Follow lispm-kernel" inherit)
                 (const :tag "Off" nil)
                 (const :tag "On" t))
  :group 'lispm-desktop)

(defvar lispm-desktop-kernel--plan-rejected-program nil
  "Identity `(TRUENAME MTIME SIZE)' of a kernel binary that rejected Plan IR.")

(defvar lispm-desktop-kernel--plan-rejected-at nil
  "Timestamp (`float-time') when `--plan-rejected-program' was recorded.")

(defvar lispm-desktop-kernel--plan-rejected-retried nil
  "Non-nil once an unflagged fallback launch ran for `--plan-rejected-program'.")

(defvar lispm-desktop-kernel--plan-rejected-launcher-p nil
  "Non-nil when `--plan-rejected-program' failed due to launcher env injection.")

(defvar lispm-desktop-kernel--plan-launched-rt nil
  "Managed kernel runtime created by the latest local launch.")

(defvar lispm-desktop-kernel--plan-launched-id nil
  "Identity `(TRUENAME MTIME SIZE)' of the local kernel binary last launched.")

(defvar lispm-desktop-kernel--plan-launched-flag nil
  "Non-nil when Desktop passed `--experimental-plan' to the last local launch.")

(defvar lispm-desktop-kernel--plan-launched-cmd-flag nil
  "Non-nil when the last local launch passed `--experimental-plan'.")

(defvar lispm-desktop-kernel--plan-launched-inline nil
  "Non-nil when the last local launch used env-only inline launcher delivery.")

(defvar lispm-desktop-kernel--plan-launched-env nil
  "Non-nil when `LISPM_KERNEL_EXPERIMENTAL_PLAN' was active at the last launch.")

(defvar lispm-desktop-kernel--plan-launched-at nil
  "Float timestamp of the latest managed local kernel launch.")

(defvar lispm-desktop-kernel--plan-launched-stderr ""
  "Rolling stderr tail from the latest managed local kernel launch.")

(defvar lispm-desktop-kernel--plan-launched-rejected nil
  "Non-nil when the latest managed local launch rejected `--experimental-plan'.")

(defvar lispm-desktop-kernel--plan-launched-rejected-at nil
  "Timestamp (`float-time') when `--plan-launched-rejected' was detected.")

(defvar lispm-desktop-kernel--plan-observed-rt nil
  "Local kernel runtime whose handshake/exit transitions are being observed.")

(defvar lispm-desktop-kernel--plan-observed-state nil
  "Last observed handshake/exit state (`pending', `hello', or `exited').")

(defvar lispm-desktop-kernel--plan-unmanaged-rt nil
  "Runtime last observed when the client lacks Desktop's start hook.")

(defvar lispm-desktop-kernel--plan-unmanaged-prev-rt nil
  "Previous runtime present when an unmanaged restart hook fired.")

(defvar lispm-desktop-kernel--plan-unmanaged-pending nil
  "Non-nil while waiting to bind the replacement unmanaged runtime.")

(defvar lispm-desktop-kernel--plan-unmanaged-want nil
  "Effective Plan IR preference when `--plan-unmanaged-rt' was launched.")

(defvar lispm-desktop-kernel--plan-unmanaged-env nil
  "Non-nil when Plan IR env was active when `--plan-unmanaged-rt' launched.")

(defvar lispm-desktop-kernel--plan-unmanaged-cmd-flag nil
  "Non-nil when `--experimental-plan' was in the command for `--plan-unmanaged-rt'.")

(defvar lispm-desktop-kernel--plan-unmanaged-id nil
  "Program identity when `--plan-unmanaged-rt' was launched.")

(defvar lispm-desktop-kernel--plan-unmanaged-stderr-mark nil
  "Buffer position in ` *lispm-kernel*' before the current unmanaged launch.")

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

(defun lispm-desktop-kernel--runtime-draining-p (rt)
  "Return non-nil while exited RT still has pending RPCs or stderr to drain."
  (and rt
       (or (and (fboundp 'lispm-kernel-runtime-exited)
                (lispm-kernel-runtime-exited rt))
           (and (fboundp 'lispm-kernel-live-p)
                (not (lispm-kernel-live-p rt))))
       (or (and (fboundp 'lispm-kernel-pending-p)
                (lispm-kernel-pending-p rt))
           (and (eq rt lispm-desktop-kernel--plan-launched-rt)
                (not (lispm-desktop-kernel--stderr-eof-p rt))))
       t))

(defun lispm-desktop-kernel-draining-p ()
  "Return non-nil while an exited local kernel still has pending work to drain."
  (when-let* ((rt (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                       (lispm-kernel-desktop-peek-runtime))))
    (lispm-desktop-kernel--runtime-draining-p rt)))

(defun lispm-desktop-kernel--schedule-settings-refresh ()
  "Schedule an isolated Kernel panel refresh outside kernel dispatch."
  (run-at-time 0 nil
               (lambda ()
                 (ignore-errors
                   (when (fboundp 'lispm-desktop-settings-refresh-kernel)
                     (lispm-desktop-settings-refresh-kernel))))))

(defun lispm-desktop-kernel--hello-has-feature-p (hello feature)
  "Return non-nil when handshake plist HELLO advertises FEATURE."
  (and (listp hello)
       (let ((features (ignore-errors (plist-get hello :features))))
         (and (listp features)
              (ignore-errors (and (memq feature features) t))))))

(defun lispm-desktop-kernel--note-runtime-transition (runtime)
  "Refresh the Kernel panel when local RUNTIME finishes hello or drains exit."
  (ignore-errors
    (when (and runtime
               (fboundp 'lispm-kernel-desktop-peek-runtime)
               (eq runtime (lispm-kernel-desktop-peek-runtime)))
      (lispm-desktop-kernel--capture-unmanaged-runtime runtime)
      (let* ((exited (or (and (fboundp 'lispm-kernel-runtime-exited)
                              (lispm-kernel-runtime-exited runtime))
                         (and (fboundp 'lispm-kernel-live-p)
                              (not (lispm-kernel-live-p runtime)))))
             (draining (lispm-desktop-kernel--runtime-draining-p runtime))
             (state (cond
                     ((and exited (not draining)) 'exited)
                     (exited 'draining)
                     ((and (fboundp 'lispm-kernel-runtime-hello)
                           (lispm-kernel-runtime-hello runtime))
                      'hello)
                     (t 'pending))))
        (unless (and (eq runtime lispm-desktop-kernel--plan-observed-rt)
                     (eq state lispm-desktop-kernel--plan-observed-state))
          (let ((prev-rt lispm-desktop-kernel--plan-observed-rt)
                (prev-state lispm-desktop-kernel--plan-observed-state))
            (setq lispm-desktop-kernel--plan-observed-rt runtime
                  lispm-desktop-kernel--plan-observed-state state)
            (when (and (eq state 'hello)
                       (eq runtime lispm-desktop-kernel--plan-launched-rt))
              (setq lispm-desktop-kernel--plan-launched-rejected nil
                    lispm-desktop-kernel--plan-launched-stderr "")
              (when (and lispm-desktop-kernel--plan-launched-cmd-flag
                         (fboundp 'lispm-kernel-runtime-hello)
                         (lispm-desktop-kernel--hello-has-feature-p
                          (lispm-kernel-runtime-hello runtime)
                          :experimental-plan))
                (setq lispm-desktop-kernel--plan-rejected-program nil)))
            (when (and (memq state '(draining exited))
                       (eq runtime lispm-desktop-kernel--plan-launched-rt)
                       (not lispm-desktop-kernel--plan-launched-rejected)
                       (lispm-desktop-kernel--stderr-rejects-plan-p
                        lispm-desktop-kernel--plan-launched-stderr
                        (lispm-desktop-kernel--stderr-eof-p runtime)))
              (setq lispm-desktop-kernel--plan-launched-rejected t
                    lispm-desktop-kernel--plan-launched-rejected-at (float-time)
                    lispm-desktop-kernel--plan-launched-stderr ""))
            (when (and (memq state '(hello draining exited))
                       (or (not (eq runtime prev-rt))
                           (not (eq state prev-state))))
              (lispm-desktop-kernel--schedule-settings-refresh))))))))

(defun lispm-desktop-kernel--frame (deadline)
  "Take in the waiting kernels' messages until DEADLINE, a `float-time', at
least one each; return non-nil while some wait still, for the clock to
come back.  This is the frame clock's client `lispm-kernel'."
  (let ((runtimes lispm-desktop-kernel--waiting))
    (setq lispm-desktop-kernel--waiting nil)
    (dolist (runtime runtimes)
      ;; What is left over asks again, see `lispm-desktop-kernel--schedule'.
      (let ((lispm-kernel-slice-seconds (max 0 (- deadline (float-time)))))
        (lispm-kernel-dispatch runtime))
      (lispm-desktop-kernel--note-runtime-transition runtime))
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

(defun lispm-desktop-kernel--client-plan-value ()
  "Return the kernel client's global Plan IR boolean, even before it loads."
  (cond
   ((boundp 'lispm-kernel-experimental-plan)
    (and (default-value 'lispm-kernel-experimental-plan) t))
   (t
    (let ((sv (get 'lispm-kernel-experimental-plan 'saved-value)))
      (and (consp sv) (eq (car sv) t))))))

(defun lispm-desktop-kernel--tokenize-env-s-spans (spec &optional lookup-fn)
  "Tokenize `env -S' SPEC into `((START END . EXPANDED-TOKEN) ...)'.
LOOKUP-FN resolves `${VAR}' names, defaulting to `getenv'."
  (save-match-data
    (let ((i 0)
          (len (length spec))
          (stop nil)
          (tokens '())
          (lookup (or lookup-fn #'getenv)))
    (while (and (< i len) (not stop))
      (while (and (< i len) (memq (aref spec i) '(?\s ?\t ?\n ?\r ?\v ?\f)))
        (setq i (1+ i)))
      (cond
       ((>= i len) nil)
       ((eq (aref spec i) ?#)
        (setq stop t))
       (t
        (let ((start i)
              (end i)
              (buf '())
              (quote-ch nil)
              (quoted-seen nil)
              (tok-done nil))
          (while (and (< i len) (not stop) (not tok-done)
                      (or quote-ch (not (memq (aref spec i) '(?\s ?\t ?\n ?\r ?\v ?\f)))))
            (let ((ch (aref spec i)))
              (cond
               ((and (eq quote-ch ?') (eq ch ?\\) (< (1+ i) len)
                     (memq (aref spec (1+ i)) '(?' ?\\)))
                (push (aref spec (1+ i)) buf) (setq i (+ i 2) end i))
               ((and (eq quote-ch ?') (eq ch ?'))
                (setq quote-ch nil i (1+ i) end i))
               ((eq quote-ch ?')
                (push ch buf) (setq i (1+ i) end i))
               ((and (not (eq quote-ch ?'))
                     (eq ch ?$)
                     (< (1+ i) len)
                     (eq (aref spec (1+ i)) ?{)
                     (let ((sub (substring spec (1+ i))))
                       (string-match "\\`{\\([A-Za-z_][A-Za-z0-9_]*\\)}" sub)))
                (let* ((sub (substring spec (1+ i)))
                       (var (and (string-match "\\`{\\([A-Za-z_][A-Za-z0-9_]*\\)}" sub)
                                 (match-string 1 sub)))
                       (adv (match-end 0))
                       (val (or (and var (funcall lookup var)) "")))
                  (dotimes (j (length val))
                    (push (aref val j) buf))
                  (setq i (+ i 1 adv) end i)))
               ((and (eq ch ?\\) (< (1+ i) len))
                (let ((next (aref spec (1+ i))))
                  (setq i (+ i 2))
                  (cond
                   ((eq next ?c) (setq stop t))
                   ((and (eq next ?_) (null quote-ch)) (setq tok-done t))
                   ((eq next ?_) (push ?\s buf) (setq end i))
                   ((eq next ?t) (push ?\t buf) (setq end i))
                   ((eq next ?n) (push ?\n buf) (setq end i))
                   ((eq next ?r) (push ?\r buf) (setq end i))
                   (t (push next buf) (setq end i)))))
               ((and (eq quote-ch ?\") (eq ch ?\"))
                (setq quote-ch nil i (1+ i) end i))
               ((and (null quote-ch) (memq ch '(?' ?\")))
                (setq quote-ch ch quoted-seen t i (1+ i) end i))
               (t
                (push ch buf) (setq i (1+ i) end i)))))
          (when (or buf quoted-seen)
            (push (cons start (cons end (apply #'string (nreverse buf)))) tokens))))))
      (nreverse tokens))))

(defun lispm-desktop-kernel--tokenize-env-s (spec &optional lookup-fn)
  "Split `env -S' SPEC honoring quotes, comments, and `env -S' escapes."
  (mapcar #'cddr (lispm-desktop-kernel--tokenize-env-s-spans spec lookup-fn)))

(defconst lispm-desktop-kernel--env0-tracked-keys
  '("LISPM_KERNEL_EXPERIMENTAL_PLAN" "PATH" "EMACSLOADPATH"
    "NODE_OPTIONS" "NODE_PATH" "PYTHONPATH" "PYTHONSAFEPATH" "HOME")
  "Environment variable keys retained by the persistent `--env0-from' cache.")

(defvar lispm-desktop-kernel--env0-cache (make-hash-table :test #'equal)
  "Metadata-validated cache mapping `--env0-from' paths to `(STAMP . ENTRIES)'.")

(defun lispm-desktop-kernel--env0-file-entries (file cwd &optional all-vars)
  "Return `(KEY . VALUE)' entries from NUL-delimited FILE under CWD.
When ALL-VARS is nil, cache only `lispm-desktop-kernel--env0-tracked-keys'."
  (ignore-errors
    (when (and (stringp file) (> (length file) 0) (not (file-remote-p file)))
      (let* ((path (lispm-desktop-kernel--resolve-local-path file cwd))
             (attrs (and path (file-regular-p path) (file-readable-p path)
                         (file-attributes path)))
             (stamp (and attrs
                         (list (file-attribute-modification-time attrs)
                               (file-attribute-status-change-time attrs)
                               (file-attribute-size attrs)
                               (file-attribute-file-identifier attrs))))
             (cached (and (not all-vars) stamp lispm-desktop-kernel--env0-cache
                          (gethash path lispm-desktop-kernel--env0-cache))))
        (if (and cached (equal (car cached) stamp))
            (cdr cached)
          (let* ((size (and attrs (file-attribute-size attrs)))
                 (res (when (and (integerp size) (<= size (* 1024 1024)))
                        (let ((out '()))
                          (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (insert-file-contents-literally path)
                            (dolist (entry (split-string (buffer-string) "\0" t))
                              (when-let* ((eq-pos (string-search "=" entry)))
                                (let ((k (substring entry 0 eq-pos)))
                                  (when (or all-vars
                                            (member k lispm-desktop-kernel--env0-tracked-keys))
                                    (push (cons k (substring entry (1+ eq-pos)))
                                          out))))))
                          (nreverse out)))))
            (when (and (not all-vars) stamp lispm-desktop-kernel--env0-cache)
              (when (>= (hash-table-count lispm-desktop-kernel--env0-cache) 16)
                (clrhash lispm-desktop-kernel--env0-cache))
              (puthash path (cons stamp res) lispm-desktop-kernel--env0-cache))
            res))))))

(defun lispm-desktop-kernel--env0-entries-lookup (entries var &optional first-wins)
  "Return `(t . VALUE)' when ENTRIES alist sets VAR, else nil.
When FIRST-WINS is non-nil (as under `env -i'), return the first match."
  (let ((found nil))
    (dolist (pair entries)
      (when (equal (car pair) var)
        (if first-wins
            (unless found (setq found (cons t (cdr pair))))
          (setq found (cons t (cdr pair))))))
    found))

(defun lispm-desktop-kernel--env0-file-lookup (file cwd var &optional first-wins)
  "Return `(t . VALUE)' when NUL-delimited FILE under CWD sets VAR, else nil.
When FIRST-WINS is non-nil (as under `env -i'), return the first match."
  (lispm-desktop-kernel--env0-entries-lookup
   (lispm-desktop-kernel--env0-file-entries file cwd) var first-wins))

(defun lispm-desktop-kernel--env-program-p (arg)
  "Return non-nil when ARG invokes `env' or GNU `genv'."
  (and (stringp arg)
       (member (file-name-nondirectory arg) '("env" "genv"))))

(defvar lispm-desktop-kernel--expand-env-cache nil
  "Optional operation-scoped hash table caching expanded `env' argument lists.")

(defun lispm-desktop-kernel--expand-env-args (prog args)
  "Expand `env -S' / `--split-string' operands in ARGS when PROG is `env'/`genv'."
  (if (not (lispm-desktop-kernel--env-program-p prog))
      (copy-sequence args)
    (let* ((ck (and (hash-table-p lispm-desktop-kernel--expand-env-cache)
                    (cons prog args)))
           (cached (and ck (gethash ck lispm-desktop-kernel--expand-env-cache 'miss))))
      (if (and ck (not (eq cached 'miss)))
          (copy-sequence cached)
        (let ((result
               (save-match-data
      (let* ((rest (copy-sequence args))
             (opts-done nil)
             (cmd-seen nil)
             (expansions 0)
             (inherited-cleared nil)
             (inherited-overrides nil)
             (stage-cwd (expand-file-name "~/"))
             (stage-next-cwd nil)
             (stage-clear nil)
             (stage-env0-files '())
             (stage-unsets '())
             (stage-assigns '())
             (expansion-env0-cache (make-hash-table :test #'equal))
             (lookup
              (lambda (var)
                (let ((found nil)
                      (val nil)
                      (tail inherited-overrides))
                  (while (and tail (not found))
                    (let ((entry (car tail)))
                      (if (eq (car entry) 'env0-file)
                          (let* ((f (nth 1 entry))
                                 (c (nth 2 entry))
                                 (need-all (not (member var lispm-desktop-kernel--env0-tracked-keys)))
                                 (entries
                                  (if need-all
                                      (let* ((ck (cons f c))
                                             (cached (gethash ck expansion-env0-cache 'miss)))
                                        (if (not (eq cached 'miss))
                                            cached
                                          (puthash ck (lispm-desktop-kernel--env0-file-entries f c t)
                                                   expansion-env0-cache)))
                                    (lispm-desktop-kernel--env0-file-entries f c nil)))
                                 (hit (lispm-desktop-kernel--env0-entries-lookup
                                       entries var (nth 3 entry))))
                            (when hit
                              (setq found t val (cdr hit))))
                        (when (equal (car entry) var)
                          (setq found t val (cdr entry)))))
                    (setq tail (cdr tail)))
                  (cond
                   (found val)
                   (inherited-cleared nil)
                   (t (getenv var))))))
             (flush-stage
              (lambda ()
                (when stage-clear
                  (setq inherited-cleared t
                        inherited-overrides nil))
                (dolist (file (nreverse stage-env0-files))
                  (push (list 'env0-file file stage-cwd stage-clear)
                        inherited-overrides))
                (dolist (var (nreverse stage-unsets))
                  (push (cons var nil) inherited-overrides))
                (dolist (pair (nreverse stage-assigns))
                  (push pair inherited-overrides))
                (when stage-next-cwd
                  (setq stage-cwd stage-next-cwd))
                (setq stage-clear nil
                      stage-env0-files nil
                      stage-unsets nil
                      stage-assigns nil
                      stage-next-cwd nil)))
             (out '()))
        (while rest
          (let ((arg (pop rest)))
            (cond
             ((not (stringp arg))
              (push arg out))
             ((and (not opts-done) (equal arg "--"))
              (setq opts-done t)
              (push arg out))
             ((and (not opts-done) (< expansions 16) (member arg '("-S" "--split-string")))
              (let ((spec (pop rest)))
                (when (stringp spec)
                  (setq expansions (1+ expansions)
                        rest (append (lispm-desktop-kernel--tokenize-env-s spec lookup) rest)))))
             ((and (not opts-done) (< expansions 16) (string-prefix-p "-S" arg) (> (length arg) 2))
              (let ((spec (substring arg 2)))
                (setq expansions (1+ expansions)
                      rest (append (lispm-desktop-kernel--tokenize-env-s spec lookup) rest))))
             ((and (not opts-done) (< expansions 16) (string-prefix-p "--split-string=" arg))
              (let ((spec (substring arg (length "--split-string="))))
                (setq expansions (1+ expansions)
                      rest (append (lispm-desktop-kernel--tokenize-env-s spec lookup) rest))))
             ((and (not opts-done)
                   (string-prefix-p "-" arg)
                   (not (string-prefix-p "--" arg))
                   (> (length arg) 2)
                   (memq (aref arg 1) '(?i ?v ?0)))
              (when (eq (aref arg 1) ?i)
                (setq stage-clear t))
              (push (substring arg 0 2) out)
              (push (concat "-" (substring arg 2)) rest))
             ((and (not cmd-seen)
                   (or (equal arg "-")
                       (and (not opts-done) (member arg '("-i" "--ignore-environment")))))
              (setq stage-clear t)
              (push arg out))
             ((and (not opts-done) (member arg '("-u" "--unset")))
              (push arg out)
              (when rest
                (let ((var (pop rest)))
                  (when (stringp var) (push var stage-unsets))
                  (push var out))))
             ((and (not opts-done) (string-prefix-p "-u" arg) (> (length arg) 2))
              (push (substring arg 2) stage-unsets)
              (push arg out))
             ((and (not opts-done) (string-prefix-p "--unset=" arg))
              (push (substring arg (length "--unset=")) stage-unsets)
              (push arg out))
             ((and (not opts-done) (equal arg "--env0-from"))
              (push arg out)
              (when rest
                (let ((file (pop rest)))
                  (when (stringp file) (push file stage-env0-files))
                  (push file out))))
             ((and (not opts-done) (string-prefix-p "--env0-from=" arg))
              (push (substring arg (length "--env0-from=")) stage-env0-files)
              (push arg out))
             ((and (not opts-done) (member arg '("-C" "--chdir")))
              (push arg out)
              (when rest
                (let ((dir (pop rest)))
                  (when (and (stringp dir) (> (length dir) 0) (not (file-remote-p dir)))
                    (setq stage-next-cwd
                          (lispm-desktop-kernel--resolve-local-path
                           dir (or stage-next-cwd stage-cwd))))
                  (push dir out))))
             ((and (not opts-done) (string-prefix-p "--chdir=" arg))
              (let ((dir (substring arg (length "--chdir="))))
                (when (and (> (length dir) 0) (not (file-remote-p dir)))
                  (setq stage-next-cwd
                        (lispm-desktop-kernel--resolve-local-path
                         dir (or stage-next-cwd stage-cwd)))))
              (push arg out))
             ((and (not opts-done) (string-prefix-p "-C" arg) (> (length arg) 2))
              (let ((dir (substring arg 2)))
                (when (not (file-remote-p dir))
                  (setq stage-next-cwd
                        (lispm-desktop-kernel--resolve-local-path
                         dir (or stage-next-cwd stage-cwd)))))
              (push arg out))
             ((and (not opts-done)
                   (member arg '("-P" "-a" "--argv0" "-L" "-U")))
              (push arg out)
              (when rest (push (pop rest) out)))
             ((and (not opts-done) (string-prefix-p "-" arg))
              (push arg out))
             ((and (not cmd-seen) (string-search "=" arg))
              (let ((eq-pos (string-search "=" arg)))
                (push (cons (substring arg 0 eq-pos) (substring arg (1+ eq-pos)))
                      stage-assigns))
              (push arg out))
             ((and (not cmd-seen) (lispm-desktop-kernel--env-program-p arg))
              (funcall flush-stage)
              (setq opts-done nil)
              (push arg out))
             (t
              (setq opts-done t
                    cmd-seen t)
              (push arg out)))))
        (nreverse out)))))
          (when ck
            (puthash ck result lispm-desktop-kernel--expand-env-cache))
          (copy-sequence result))))))

(defun lispm-desktop-kernel--direct-kernel-basename-p (base)
  "Return non-nil when executable basename BASE is a direct `lispm-kernel' binary."
  (and (stringp base)
       (let ((case-fold-search nil))
         (string-match-p
          (concat "\\`lispm-kernel"
                  "\\(?:-\\(?:"
                  "\\(?:arm64\\|aarch64\\|x86_64\\|amd64\\)-\\(?:apple-\\)?darwin"
                  "\\|\\(?:arm64\\|aarch64\\|x86_64\\|amd64\\)-\\(?:unknown-\\)?linux\\(?:-\\(?:gnu\\|musl\\)\\)?"
                  "\\|\\(?:arm64\\|aarch64\\|x86_64\\|amd64\\)-\\(?:unknown-\\)?freebsd"
                  "\\|\\(?:arm64\\|aarch64\\|x86_64\\|amd64\\)-\\(?:pc-\\)?windows\\(?:-\\(?:msvc\\|gnu\\)\\)?"
                  "\\)\\)?"
                  "\\(?:\\.exe\\)?\\'")
          base))
       t))

(defun lispm-desktop-kernel--command-forces-plan-p (&optional program)
  "Return non-nil when direct kernel command PROGRAM passes `--experimental-plan'."
  (let ((raw (or program (bound-and-true-p lispm-kernel-desktop-program))))
    (when (consp raw)
      (let* ((prog (car raw))
             (args (cdr raw))
             (base (and (stringp prog) (file-name-nondirectory prog)))
             (child-cmd
              (if (lispm-desktop-kernel--env-program-p base)
                  (let ((rest (lispm-desktop-kernel--expand-env-args prog args))
                        (opts-done nil)
                        (found nil))
                    (while (and rest (not found))
                      (let ((a (car rest)))
                        (cond
                         ((not (stringp a)) (setq found t))
                         ((and (not opts-done) (equal a "--"))
                          (setq opts-done t rest (cdr rest)))
                         ((and (not opts-done)
                               (member a '("-u" "--unset" "-C" "--chdir" "-P" "-a" "--argv0" "--env0-from" "-L" "-U")))
                          (setq rest (cddr rest)))
                         ((and (not opts-done) (string-prefix-p "-" a))
                          (setq rest (cdr rest)))
                         ((equal a "-")
                          (setq rest (cdr rest)))
                         ((string-match-p "=" a)
                          (setq rest (cdr rest)))
                         ((lispm-desktop-kernel--env-program-p a)
                          (setq opts-done nil rest (cdr rest)))
                         (t (setq found t)))))
                    (and found rest))
                raw))
             (cbase (and (consp child-cmd) (stringp (car child-cmd))
                         (file-name-nondirectory (car child-cmd))))
             (cargs (and (consp child-cmd) (cdr child-cmd))))
        ;; Only direct `lispm-kernel' invocations (optionally under `env') confirm flag forwarding.
        (and (lispm-desktop-kernel--direct-kernel-basename-p cbase)
             (member "--experimental-plan" cargs)
             t)))))

(defconst lispm-desktop-kernel--interpreters
  '("sh" "bash" "zsh" "dash" "ash" "ksh" "fish" "python" "python3" "sbcl" "emacs" "perl" "ruby" "node")
  "Interpreter basenames whose single script operand is fingerprinted.")

(defun lispm-desktop-kernel--canonical-interpreter (name)
  "Normalize interpreter basename NAME (including versioned names), or return nil."
  (when (stringp name)
    (let ((case-fold-search nil))
      (cond
       ((member name lispm-desktop-kernel--interpreters) name)
       ((string-match-p "\\`python[0-9]+\\(?:\\.[0-9]+\\)*\\'" name) "python3")
       ((string-match-p "\\`ruby[0-9]+\\(?:\\.[0-9]+\\)*\\'" name) "ruby")
       ((string-match-p "\\`perl[0-9]+\\(?:\\.[0-9]+\\)*\\'" name) "perl")
       ((string-match-p "\\`node[0-9]+\\(?:\\.[0-9]+\\)*\\'" name) "node")
       ((string-match-p "\\`emacs-[0-9]+\\(?:\\.[0-9]+\\)*\\'" name) "emacs")))))

(defun lispm-desktop-kernel--interp-option-kind (interp arg)
  "Classify option ARG for INTERP as `script', `load', `value', `inline', or nil."
  (cond
   ((member interp '("sh" "bash" "zsh" "dash" "ash" "ksh" "fish"))
    (cond ((or (equal arg "-c")
               (and (string-prefix-p "-" arg)
                    (not (string-prefix-p "--" arg))
                    (> (length arg) 1)
                    (let ((case-fold-search nil))
                      (string-match-p "\\`-[^oO]*c" arg))))
           'inline)
          ((or (member arg '("-o" "+o" "-O" "+O" "--rcfile" "--init-file"))
               (and (or (string-prefix-p "-" arg) (string-prefix-p "+" arg))
                    (not (string-prefix-p "--" arg))
                    (> (length arg) 1)
                    (memq (aref arg (1- (length arg))) '(?o ?O))))
           'value)))
   ((member interp '("python" "python3"))
    (cond ((equal arg "--check-hash-based-pycs") 'value)
          ((and (string-prefix-p "-" arg) (not (string-prefix-p "--" arg))
                (> (length arg) 1))
           (let ((i 1)
                 (len (length arg))
                 (kind nil))
             (while (and (< i len) (not kind))
               (let ((ch (aref arg i)))
                 (cond
                  ((eq ch ?c)
                   (setq kind (if (= i (1- len)) 'inline 'inline-attached)))
                  ((eq ch ?m)
                   (setq kind (if (= i (1- len)) 'py-module 'py-module-attached)))
                  ((memq ch '(?W ?X))
                   (setq kind (if (= i (1- len)) 'value 'attached))
                   (setq i len))))
               (setq i (1+ i)))
             (unless (eq kind 'attached) kind)))))
   ((equal interp "sbcl")
    (cond ((equal arg "--script") 'script)
          ((member arg '("--load" "--core" "--sysinit" "--userinit")) 'load)
          ((member arg '("--eval" "--dynamic-space-size"
                         "--control-stack-size"))
           'value)))
   ((equal interp "emacs")
    (cond ((equal arg "-x") 'script)
          ((member arg '("--script" "-script")) 'script-continue)
          ((member arg '("-l" "--load" "-load")) 'load)
          ((member arg '("--chdir" "-chdir")) 'chdir)
          ((member arg '("-L" "--directory" "-directory")) 'load-dir)
          ((member arg '("--file" "-file" "--find-file" "--visit")) 'visit)
          ((or (string-prefix-p "--file=" arg)
               (string-prefix-p "-file=" arg)
               (string-prefix-p "--find-file=" arg)
               (string-prefix-p "--visit=" arg))
           'visit-attached)
          ((member arg '("--eval" "-eval" "--execute" "-execute"
                         "-f" "--funcall" "-funcall" "--init-directory"
                         "--insert" "-insert"))
           'value)))
   ((equal interp "node")
    (cond ((member arg '("-e" "--eval" "-p" "--print")) 'inline)
          ((or (string-prefix-p "--eval=" arg)
               (string-prefix-p "--print=" arg)
               (and (string-prefix-p "-" arg) (not (string-prefix-p "--" arg))
                    (> (length arg) 2) (memq (aref arg 1) '(?e ?p))))
           'inline-attached)
          ((member arg '("-r" "--require" "--import" "--loader" "--experimental-loader")) 'load)
          ((or (string-prefix-p "--require=" arg)
               (string-prefix-p "--import=" arg)
               (string-prefix-p "--loader=" arg)
               (string-prefix-p "--experimental-loader=" arg))
           'load-attached)
          ((member arg '("--env-file" "--env-file-if-exists")) 'env-file)
          ((or (string-prefix-p "--env-file=" arg)
               (string-prefix-p "--env-file-if-exists=" arg))
           'env-file-attached)
          ((member arg '("-C" "--conditions")) 'node-cond)
          ((string-prefix-p "--conditions=" arg) 'node-cond-attached)
          ((member arg '("--input-type"
                         "--title"
                         "--redirect-warnings" "--icu-data-dir" "--openssl-config"
                         "--max-http-header-size" "--diagnostic-dir"
                         "--report-dir" "--report-directory" "--report-filename"
                         "--heapsnapshot-signal" "--dns-result-order"
                         "--use-largepages" "--v8-pool-size"
                         "--cpu-prof-dir" "--cpu-prof-interval" "--cpu-prof-name"
                         "--heap-prof-dir" "--heap-prof-interval" "--heap-prof-name"
                         "--trace-event-categories" "--trace-event-file-pattern"))
           'value)))
   ((equal interp "perl")
    (cond ((member arg '("-e" "-E")) 'inline)
          ((and (string-prefix-p "-" arg) (not (string-prefix-p "--" arg))
                (> (length arg) 2) (memq (aref arg 1) '(?e ?E)))
           'inline-attached)
          ((member arg '("-I" "-r")) 'value)))
   ((equal interp "ruby")
    (cond ((equal arg "-e") 'inline)
          ((and (string-prefix-p "-e" arg) (> (length arg) 2)) 'inline-attached)
          ((member arg '("-I" "-r" "-E" "--encoding")) 'value)))))

(defun lispm-desktop-kernel--fingerprint-file (arg resolved)
  "Return fingerprinted identity tuple for ARG at RESOLVED path, or ARG."
  (if (and (stringp resolved)
           (not (file-remote-p resolved))
           (file-regular-p resolved))
      (if-let* ((real (ignore-errors (file-truename resolved)))
                (attrs (file-attributes real)))
          (list arg
                real
                (file-attribute-modification-time attrs)
                (file-attribute-status-change-time attrs)
                (file-attribute-size attrs)
                (file-attribute-file-identifier attrs))
        arg)
    arg))

(defun lispm-desktop-kernel--resolve-local-path (path &optional base-dir)
  "Resolve PATH against BASE-DIR following symlinks before collapsing `..'."
  (let ((default-directory (file-name-as-directory (or base-dir default-directory))))
    (or (ignore-errors (file-truename path))
        (expand-file-name path default-directory))))

(defun lispm-desktop-kernel--add-emacs-load-dir (operand load-path-pair)
  "Record Emacs `-L'/`--directory' OPERAND in LOAD-PATH-PAIR `(PREPEND . APPEND)'."
  (when (and (stringp operand) (> (length operand) 0))
    (let* ((append-p (string-prefix-p path-separator operand))
           (raw-dir (if append-p (substring operand (length path-separator)) operand)))
      (when (and (> (length raw-dir) 0) (not (file-remote-p raw-dir)))
        (let ((expanded (expand-file-name raw-dir default-directory)))
          (if append-p
              (push expanded (cdr load-path-pair))
            (push expanded (car load-path-pair))))))))

(defun lispm-desktop-kernel--resolve-emacs-load (operand load-path-pair &optional env-load-path)
  "Resolve Emacs `-l'/`--load' OPERAND via `default-directory' and load paths."
  (when (and (stringp operand) (> (length operand) 0) (not (file-remote-p operand)))
    (let* ((direct (expand-file-name operand))
           (env-dirs (when (and (stringp env-load-path) (> (length env-load-path) 0))
                       (delq nil
                             (mapcar (lambda (d)
                                       (and (> (length d) 0)
                                            (not (file-remote-p d))
                                            (expand-file-name d default-directory)))
                                     (split-string env-load-path path-separator)))))
           (dirs (append (reverse (car load-path-pair))
                         env-dirs
                         (reverse (cdr load-path-pair)))))
      (if (or (file-name-absolute-p operand)
              (and (file-regular-p direct) (file-readable-p direct)))
          (cl-some (lambda (suffix)
                     (let ((cand (concat direct suffix)))
                       (and (file-regular-p cand) (file-readable-p cand) cand)))
                   '(".elc" ".el" ""))
        (cl-loop for dir in dirs
                 for hit = (cl-some
                            (lambda (suffix)
                              (let ((cand (expand-file-name (concat operand suffix) dir)))
                                (and (file-regular-p cand) (file-readable-p cand) cand)))
                            '(".elc" ".el" ""))
                 when hit return hit)))))

(defun lispm-desktop-kernel--prescan-emacs-chdir (args base-dir)
  "Apply Emacs initial `--chdir'/`-chdir' options in ARGS to BASE-DIR."
  (let ((dir base-dir)
        (tail args))
    (while tail
      (let ((a (pop tail)))
        (cond
         ((not (stringp a)) (setq tail nil))
         ((equal a "--") (setq tail nil))
         ((member a '("--chdir" "-chdir"))
          (let ((op (pop tail)))
            (when (and (stringp op) (> (length op) 0) (not (file-remote-p op)))
              (setq dir (lispm-desktop-kernel--resolve-local-path op dir)))))
         ((or (string-prefix-p "--chdir=" a) (string-prefix-p "-chdir=" a))
          (let ((op (substring a (1+ (string-search "=" a)))))
            (when (and (> (length op) 0) (not (file-remote-p op)))
              (setq dir (lispm-desktop-kernel--resolve-local-path op dir))))))))
    dir))

(defun lispm-desktop-kernel--split-literal-path (path-str)
  "Split PATH-STR on `path-separator' literally, preserving empty entries."
  (split-string path-str path-separator nil))

(defun lispm-desktop-kernel--resolve-exec-path (entries cwd)
  "Resolve empty PATH ENTRIES against final child working directory CWD."
  (mapcar (lambda (entry) (if (equal entry "") cwd entry)) entries))

(defun lispm-desktop-kernel--node-pkg-export-target (val esm-p &optional depth subpath conditions)
  "Extract string entry target from parsed package.json exports VAL.
Preserves JSON key declaration order, array fallbacks, and `*` specificity."
  (let ((d (or depth 0))
        (sub (or subpath ".")))
    (cond
     ((> d 6) nil)
     ((stringp val)
      (and (equal sub ".")
           (string-prefix-p "./" val)
           (not (string-match-p "/\\.\\.\\(?:/\\|\\'\\)" val))
           val))
     ((vectorp val)
      (let ((i 0) (n (length val)) (hit nil))
        (while (and (< i n) (null hit))
          (setq hit (lispm-desktop-kernel--node-pkg-export-target
                     (aref val i) esm-p (1+ d) sub conditions)
                i (1+ i)))
        hit))
     ((consp val)
      (let* ((sub-sym (intern sub))
             (sub-entry (and (zerop d) (assq sub-sym val))))
        (cond
         (sub-entry
          (lispm-desktop-kernel--node-pkg-export-target
           (cdr sub-entry) esm-p (1+ d) "." conditions))
         ((and (zerop d) (not (equal sub ".")))
          ;; Rank matching `*` subpath patterns by Node specificity:
          ;; longest prefix before `*`, then longest suffix after `*`.
          (let ((matches nil)
                (hit nil))
            (dolist (pair val)
              (when (and (consp pair) (symbolp (car pair)))
                (let* ((k (symbol-name (car pair)))
                       (star (string-search "*" k)))
                  (when star
                    (let ((pre (substring k 0 star))
                          (post (substring k (1+ star))))
                      (when (and (not (string-search "*" post))
                                 (>= (length sub) (+ (length pre) (length post)))
                                 (string-prefix-p pre sub)
                                 (string-suffix-p post sub))
                        (let ((mid (substring sub (length pre)
                                              (- (length sub) (length post)))))
                          (push (list (length pre) (length post) mid (cdr pair))
                                matches))))))))
            (setq matches
                  (sort (nreverse matches)
                        (lambda (a b)
                          (or (> (car a) (car b))
                              (and (= (car a) (car b))
                                   (> (cadr a) (cadr b)))))))
            (dolist (m matches)
              (when (null hit)
                (let ((raw-target (lispm-desktop-kernel--node-pkg-export-target
                                   (nth 3 m) esm-p (1+ d) "." conditions)))
                  (when (stringp raw-target)
                    (setq hit (string-replace "*" (nth 2 m) raw-target))))))
            hit))
         (t
          (let ((allowed (append (mapcar #'intern conditions)
                                 (if esm-p '(node import default) '(node require default))))
                (hit nil))
            (dolist (pair val)
              (when (and (null hit) (consp pair) (memq (car pair) allowed))
                (setq hit (lispm-desktop-kernel--node-pkg-export-target
                           (cdr pair) esm-p (1+ d) "." conditions))))
            hit))))))))

(defun lispm-desktop-kernel--node-pkg-entry (pkg-dir esm-p &optional use-exports subpath conditions exports-only)
  "Resolve entry point declared by `package.json' in PKG-DIR, or nil.
Only consults `exports' when USE-EXPORTS is non-nil (bare package lookups)."
  (ignore-errors
    (let* ((pkg-json (expand-file-name "package.json" pkg-dir))
           (attrs (and (file-regular-p pkg-json) (file-readable-p pkg-json)
                       (file-attributes pkg-json)))
           (size (and attrs (file-attribute-size attrs)))
           (sub (or subpath ".")))
      (when (and (integerp size) (<= size (* 256 1024))
                 (fboundp 'json-parse-string))
        (let* ((data (with-temp-buffer
                       (insert-file-contents pkg-json)
                       (json-parse-string (buffer-string) :object-type 'alist)))
               (exports (and use-exports (listp data) (cdr (assq 'exports data))))
               (export-target (and use-exports
                                   (lispm-desktop-kernel--node-pkg-export-target
                                    exports esm-p 0 sub conditions)))
               (target (or export-target
                           (and (not exports-only)
                                (equal sub ".")
                                (listp data)
                                (let ((m (cdr (assq 'main data))))
                                  (and (stringp m) m))))))
          (when (and (stringp target) (> (length target) 0)
                     (not (file-remote-p target)))
            (let ((cand (lispm-desktop-kernel--resolve-local-path target pkg-dir)))
              (cl-find-if
               (lambda (f) (and f (file-regular-p f) (file-readable-p f)))
               (if (and esm-p export-target)
                   (list cand)
                 (list cand
                       (concat cand ".js")
                       (concat cand ".json")
                       (concat cand ".node")
                       (expand-file-name "index.js" cand)
                       (expand-file-name "index.json" cand)
                       (expand-file-name "index.node" cand)))))))))))

(defun lispm-desktop-kernel--decode-esm-url-path (path-part)
  "Strip `?query' / `#fragment' and percent-decode an ESM URL PATH-PART."
  (let* ((q (string-search "?" path-part))
         (h (string-search "#" path-part))
         (cut (cond ((and q h) (min q h)) (q q) (h h) (t nil)))
         (trimmed (if cut (substring path-part 0 cut) path-part)))
    (require 'url-util nil t)
    (if (fboundp 'url-unhex-string)
        (decode-coding-string (url-unhex-string trimmed) 'utf-8)
      trimmed)))

(defun lispm-desktop-kernel--decode-file-url (url)
  "Decode a local `file://' URL to an unescaped filesystem path, or nil."
  (when (and (stringp url) (string-prefix-p "file://" url))
    (let* ((rest (substring url (length "file://")))
           (path-part (cond
                       ((string-prefix-p "/" rest) rest)
                       ((string-prefix-p "localhost/" rest)
                        (substring rest (length "localhost")))
                       (t nil))))
      (when path-part
        (lispm-desktop-kernel--decode-esm-url-path path-part)))))

(defun lispm-desktop-kernel--resolve-search-dirs (path-str dir)
  "Split PATH-STR and resolve empty or relative entries against DIR."
  (when (and (stringp path-str) (> (length path-str) 0))
    (mapcar (lambda (entry)
              (cond
               ((equal entry "") dir)
               ((file-name-absolute-p entry) entry)
               (t (lispm-desktop-kernel--resolve-local-path entry dir))))
            (lispm-desktop-kernel--split-literal-path path-str))))

(defun lispm-desktop-kernel--resolve-python-module (mod dir &optional pythonpath safe-path ignore-env)
  "Resolve Python `-m' MOD under DIR and PYTHONPATH to executed source files.
Honors `-P'/`-E'/`-I' flags, package-before-module order, and `__init__.py'."
  (when (and (stringp mod) (> (length mod) 0) (not (file-remote-p mod)))
    (let ((parts (split-string mod "\\." nil)))
      (when (cl-every (lambda (p) (and (> (length p) 0)
                                       (not (equal p "."))
                                       (not (equal p ".."))
                                       (not (string-search "/" p))))
                      parts)
        (let* ((search-dirs
                (cl-remove-if-not
                 (lambda (d) (and (stringp d) (> (length d) 0) (not (file-remote-p d))))
                 (append (and (not safe-path) (stringp dir) (list dir))
                         (and (not ignore-env)
                              (lispm-desktop-kernel--resolve-search-dirs pythonpath dir)))))
               (inits '())
               (parent-parts (butlast parts))
               (leaf (car (last parts)))
               (found nil))
          ;; Resolve each parent package component in Python import order:
          ;; regular package (`__init__.py') across search-dirs before namespace dirs.
          (dolist (seg parent-parts)
            (when search-dirs
              (let ((reg-dir nil)
                    (reg-init nil))
                (dolist (d search-dirs)
                  (when (null reg-dir)
                    (let* ((pbase (lispm-desktop-kernel--resolve-local-path seg d))
                           (pinit (expand-file-name "__init__.py" pbase)))
                      (when (and (file-regular-p pinit) (file-readable-p pinit))
                        (setq reg-dir pbase reg-init pinit)))))
                (if reg-dir
                    (progn
                      (push reg-init inits)
                      (setq search-dirs (list reg-dir)))
                  (let ((ns-dirs '()))
                    (dolist (d search-dirs)
                      (let ((pbase (lispm-desktop-kernel--resolve-local-path seg d)))
                        (when (file-directory-p pbase)
                          (push pbase ns-dirs))))
                    (setq search-dirs (nreverse ns-dirs)))))))
          ;; Resolve leaf component across final search-dirs (regular pkg / .py before namespace).
          (dolist (d search-dirs)
            (when (null found)
              (let* ((base (lispm-desktop-kernel--resolve-local-path leaf d))
                     (pkg-init (expand-file-name "__init__.py" base))
                     (pkg-main (expand-file-name "__main__.py" base))
                     (mod-py (concat base ".py"))
                     (pkg-init-ok (and (file-regular-p pkg-init) (file-readable-p pkg-init)))
                     (pkg-main-ok (and (file-regular-p pkg-main) (file-readable-p pkg-main)))
                     (mod-py-ok (and (file-regular-p mod-py) (file-readable-p mod-py))))
                (cond
                 (pkg-init-ok
                  (setq found (nreverse (append (and pkg-main-ok (list pkg-main))
                                                (list pkg-init)
                                                inits))))
                 (mod-py-ok
                  (setq found (nreverse (cons mod-py inits))))))))
          ;; Namespace leaf fallback after checking all search-dirs for regular packages/modules.
          (unless found
            (dolist (d search-dirs)
              (when (null found)
                (let* ((base (lispm-desktop-kernel--resolve-local-path leaf d))
                       (pkg-main (expand-file-name "__main__.py" base)))
                  (when (and (file-regular-p pkg-main) (file-readable-p pkg-main))
                    (setq found (nreverse (cons pkg-main inits))))))))
          found)))))

(defun lispm-desktop-kernel--resolve-node-preload (operand dir &optional esm-p conditions node-path)
  "Resolve Node preload OPERAND under DIR using CJS or ESM (when ESM-P) rules."
  (when (and (stringp operand) (> (length operand) 0) (not (file-remote-p operand)))
    (let* ((raw (cond
                 ((and esm-p (string-prefix-p "file://" operand))
                  (lispm-desktop-kernel--decode-file-url operand))
                 ((and esm-p (or (string-prefix-p "/" operand)
                                 (string-prefix-p "./" operand)
                                 (string-prefix-p "../" operand)))
                  (lispm-desktop-kernel--decode-esm-url-path operand))
                 (t operand)))
           (path-spec-p (and (stringp raw)
                             (or (string-prefix-p "/" raw)
                                 (string-prefix-p "./" raw)
                                 (string-prefix-p "../" raw)
                                 (equal raw ".")
                                 (equal raw ".."))))
           (pick-file
            (lambda (base allow-ext use-exports)
              (if allow-ext
                  ;; CommonJS resolves files before directories, using .js/.json/.node order.
                  (or (cl-find-if
                       (lambda (cand) (and cand (file-regular-p cand) (file-readable-p cand)))
                       (list base
                             (concat base ".js")
                             (concat base ".json")
                             (concat base ".node")))
                      (and (file-directory-p base)
                           (lispm-desktop-kernel--node-pkg-entry
                            base esm-p use-exports "." conditions))
                      (cl-find-if
                       (lambda (cand) (and cand (file-regular-p cand) (file-readable-p cand)))
                       (list (expand-file-name "index.js" base)
                             (expand-file-name "index.json" base)
                             (expand-file-name "index.node" base)
                             (expand-file-name "package.json" base))))
                (or (and (file-directory-p base)
                         (lispm-desktop-kernel--node-pkg-entry
                          base esm-p use-exports "." conditions))
                    (cl-find-if
                     (lambda (cand) (and cand (file-regular-p cand) (file-readable-p cand)))
                     (list base
                           (expand-file-name "index.js" base)
                           (expand-file-name "index.mjs" base)
                           (expand-file-name "package.json" base))))))))
      (when (and (stringp raw) (> (length raw) 0) (not (file-remote-p raw)))
        (if path-spec-p
            (funcall pick-file
                     (lispm-desktop-kernel--resolve-local-path raw dir)
                     (not esm-p) nil)
          ;; Bare module specifier: check `exports' first, then CJS files before `main'.
          (let* ((parts (split-string raw "/" t))
                 (pkg-name (if (and (string-prefix-p "@" raw) (>= (length parts) 2))
                               (concat (nth 0 parts) "/" (nth 1 parts))
                             (car parts)))
                 (sub-parts (if (and (string-prefix-p "@" raw) (>= (length parts) 2))
                                (nthcdr 2 parts)
                              (cdr parts)))
                 (subpath (if sub-parts
                              (concat "./" (mapconcat #'identity sub-parts "/"))
                            "."))
                 (cur (and (stringp dir) (directory-file-name (expand-file-name dir))))
                 (found nil)
                 (depth 0))
            (while (and cur (not found) (< depth 32))
              (let* ((nm (expand-file-name "node_modules" cur))
                     (pkg-dir (and pkg-name (expand-file-name pkg-name nm)))
                     (exp-hit (and pkg-dir (file-directory-p pkg-dir)
                                   (lispm-desktop-kernel--node-pkg-entry
                                    pkg-dir esm-p t subpath conditions t)))
                     (cand-base (expand-file-name raw nm))
                     (hit (or exp-hit (funcall pick-file cand-base (not esm-p) t))))
                (if hit
                    (setq found hit)
                  (let ((parent (directory-file-name (file-name-directory cur))))
                    (setq cur (unless (equal parent cur) parent)
                          depth (1+ depth))))))
            (when (and (null found) (not esm-p) (stringp node-path) (> (length node-path) 0))
              (dolist (np (lispm-desktop-kernel--resolve-search-dirs node-path dir))
                (when (and (null found) (stringp np) (> (length np) 0) (not (file-remote-p np)))
                  (let* ((pkg-dir (and pkg-name (expand-file-name pkg-name np)))
                         (exp-hit (and pkg-dir (file-directory-p pkg-dir)
                                       (lispm-desktop-kernel--node-pkg-entry
                                        pkg-dir esm-p t subpath conditions t)))
                         (cand-base (expand-file-name raw np))
                         (hit (or exp-hit (funcall pick-file cand-base t t))))
                    (when hit (setq found hit))))))
            found))))))

(defun lispm-desktop-kernel--fingerprint-node-preload (label operand dir &optional esm-p conditions node-path)
  "Fingerprint Node preload OPERAND (labeled LABEL) under DIR.
Conservatively fingerprints both with and without `module-sync' when eligible."
  (let* ((has-no-ms (member "!module-sync" conditions))
         (base-conds (if has-no-ms
                         (remove "!module-sync" conditions)
                       conditions))
         (r1 (lispm-desktop-kernel--resolve-node-preload
              operand dir esm-p base-conds node-path))
         (r2 (when (and (not has-no-ms) (not (member "module-sync" base-conds)))
               (lispm-desktop-kernel--resolve-node-preload
                operand dir esm-p (cons "module-sync" base-conds) node-path))))
    (cond
     ((and r1 r2 (not (equal r1 r2)))
      (list label
            (lispm-desktop-kernel--fingerprint-file label r1)
            (lispm-desktop-kernel--fingerprint-file label r2)))
     ((or r1 r2)
      (lispm-desktop-kernel--fingerprint-file label (or r1 r2)))
     (t label))))

(defun lispm-desktop-kernel--split-node-options (str)
  "Tokenize a `NODE_OPTIONS' string STR into option tokens."
  (when (and (stringp str) (> (length str) 0))
    (let ((i 0)
          (len (length str))
          (tokens '()))
      (while (< i len)
        (while (and (< i len) (memq (aref str i) '(?\s ?\t ?\n ?\r)))
          (setq i (1+ i)))
        (when (< i len)
          (let ((buf '())
                (quote-ch nil))
            (while (and (< i len)
                        (or quote-ch (not (memq (aref str i) '(?\s ?\t ?\n ?\r)))))
              (let ((ch (aref str i)))
                (cond
                 ((and (eq ch ?\\) (< (1+ i) len) (not (eq quote-ch ?')))
                  (push (aref str (1+ i)) buf)
                  (setq i (+ i 2)))
                 ((and quote-ch (eq ch quote-ch))
                  (setq quote-ch nil i (1+ i)))
                 ((and (null quote-ch) (memq ch '(?' ?\")))
                  (setq quote-ch ch i (1+ i)))
                 (t
                  (push ch buf)
                  (setq i (1+ i))))))
            (push (apply #'string (nreverse buf)) tokens))))
      (nreverse tokens))))

(defun lispm-desktop-kernel--fingerprint-node-options (node-options dir conditions &optional node-path)
  "Return hashed NODE-OPTIONS digest plus fingerprinted preload/env-file deps."
  (when (and (stringp node-options) (> (length node-options) 0))
    (let ((rest (lispm-desktop-kernel--split-node-options node-options))
          (deps '()))
      (while rest
        (let* ((a (pop rest))
               (k (and (stringp a) (lispm-desktop-kernel--interp-option-kind "node" a))))
          (cond
           ((eq k 'load)
            (when-let* ((operand (pop rest)))
              (push (list a (lispm-desktop-kernel--fingerprint-node-preload
                             operand operand dir
                             (member a '("--import" "--loader" "--experimental-loader"))
                             conditions node-path))
                    deps)))
           ((eq k 'load-attached)
            (let* ((eq-pos (string-search "=" a))
                   (operand (and eq-pos (substring a (1+ eq-pos)))))
              (push (lispm-desktop-kernel--fingerprint-node-preload
                     a operand dir
                     (or (string-prefix-p "--import=" a)
                         (string-prefix-p "--loader=" a)
                         (string-prefix-p "--experimental-loader=" a))
                     conditions node-path)
                    deps)))
           ((eq k 'env-file)
            (when-let* ((operand (pop rest)))
              (let ((direct (and (stringp operand) (> (length operand) 0)
                                 (not (file-remote-p operand))
                                 (lispm-desktop-kernel--resolve-local-path operand dir))))
                (push (list a (if (and direct (file-regular-p direct) (file-readable-p direct))
                                  (lispm-desktop-kernel--fingerprint-file operand direct)
                                (list 'missing-file operand direct)))
                      deps))))
           ((eq k 'env-file-attached)
            (let* ((eq-pos (string-search "=" a))
                   (operand (and eq-pos (substring a (1+ eq-pos))))
                   (direct (and (stringp operand) (> (length operand) 0)
                                (not (file-remote-p operand))
                                (lispm-desktop-kernel--resolve-local-path operand dir))))
              (push (if (and direct (file-regular-p direct) (file-readable-p direct))
                        (lispm-desktop-kernel--fingerprint-file a direct)
                      (list 'missing-file a direct))
                    deps)))
           ((memq k '(inline node-cond value))
            (pop rest)))))
      (cons (secure-hash 'sha256 node-options) (nreverse deps)))))

(defun lispm-desktop-kernel--parse-dotenv-vars (file)
  "Extract `NODE_OPTIONS' and `NODE_PATH' from a Node `--env-file' FILE."
  (ignore-errors
    (let* ((attrs (and (stringp file) (not (file-remote-p file))
                       (file-regular-p file) (file-readable-p file)
                       (file-attributes file)))
           (size (and attrs (file-attribute-size attrs))))
      (when (and (integerp size) (<= size (* 256 1024)))
        (let ((vars '()))
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (not (eobp))
              (let ((line (string-trim (buffer-substring-no-properties
                                        (line-beginning-position) (line-end-position)))))
                (when (string-prefix-p "export " line)
                  (setq line (string-trim-left (substring line 7))))
                (when (and (> (length line) 0)
                           (not (string-prefix-p "#" line))
                           (string-match "\\`\\(NODE_OPTIONS\\|NODE_PATH\\)[ \t]*=[ \t]*\\(.*\\)\\'" line))
                  (let ((k (match-string 1 line))
                        (v (match-string 2 line)))
                    (cond
                     ((and (>= (length v) 2)
                           (or (and (string-prefix-p "\"" v) (string-suffix-p "\"" v))
                               (and (string-prefix-p "'" v) (string-suffix-p "'" v))))
                      (setq v (substring v 1 -1)))
                     (t
                      (when-let* ((h (string-search " #" v)))
                        (setq v (string-trim-right (substring v 0 h))))))
                    (setq vars (cons (cons k v) vars)))))
              (forward-line 1)))
          (nreverse vars))))))

(defun lispm-desktop-kernel--prescan-node-env-files (args dir child-node-options child-node-path)
  "Return `(EFF-NODE-OPTIONS . EFF-NODE-PATH)' honoring Node `--env-file*'."
  (let ((rest args)
        (inline-seen nil)
        (file-opts nil)
        (file-path nil))
    (while rest
      (let ((a (pop rest)))
        (cond
         ((not (stringp a)) (setq rest nil))
         ((equal a "--") (setq rest nil))
         ((member a '("--env-file" "--env-file-if-exists"))
          (when-let* ((operand (pop rest)))
            (when (and (stringp operand) (> (length operand) 0) (not (file-remote-p operand)))
              (let ((resolved (lispm-desktop-kernel--resolve-local-path operand dir)))
                (dolist (pair (lispm-desktop-kernel--parse-dotenv-vars resolved))
                  (cond ((equal (car pair) "NODE_OPTIONS") (setq file-opts (cdr pair)))
                        ((equal (car pair) "NODE_PATH") (setq file-path (cdr pair)))))))))
         ((or (string-prefix-p "--env-file=" a)
              (string-prefix-p "--env-file-if-exists=" a))
          (let* ((eq-pos (string-search "=" a))
                 (operand (and eq-pos (substring a (1+ eq-pos)))))
            (when (and (stringp operand) (> (length operand) 0) (not (file-remote-p operand)))
              (let ((resolved (lispm-desktop-kernel--resolve-local-path operand dir)))
                (dolist (pair (lispm-desktop-kernel--parse-dotenv-vars resolved))
                  (cond ((equal (car pair) "NODE_OPTIONS") (setq file-opts (cdr pair)))
                        ((equal (car pair) "NODE_PATH") (setq file-path (cdr pair)))))))))
         ((string-prefix-p "-" a)
          (let ((k (lispm-desktop-kernel--interp-option-kind "node" a)))
            (cond
             ((eq k 'inline) (setq inline-seen t) (pop rest))
             ((eq k 'inline-attached) (setq inline-seen t))
             ((memq k '(load node-cond value)) (pop rest)))))
         (inline-seen nil)
         (t (setq rest nil)))))
    (cons (or child-node-options file-opts)
          (or child-node-path file-path))))

(defun lispm-desktop-kernel--prescan-node-conditions (args &optional node-options)
  "Return Node export conditions from NODE-OPTIONS and ARGS."
  (let ((no-addons nil)
        (no-module-sync nil)
        (conds '()))
    (let ((scan
           (lambda (tokens stop-on-positional)
             (let ((rest tokens)
                   (inline-seen nil))
               (while rest
                 (let ((a (pop rest)))
                   (cond
                    ((not (stringp a)) (setq rest nil))
                    ((equal a "--") (setq rest nil))
                    ((equal a "--no-addons") (setq no-addons t))
                    ((equal a "--no-experimental-require-module")
                     (setq no-module-sync t))
                    ((member a '("-C" "--conditions"))
                     (when-let* ((v (pop rest)))
                       (when (and (stringp v) (> (length v) 0)) (push v conds))))
                    ((string-prefix-p "--conditions=" a)
                     (let ((v (substring a (length "--conditions="))))
                       (when (> (length v) 0) (push v conds))))
                    ((string-prefix-p "-" a)
                     (let ((k (lispm-desktop-kernel--interp-option-kind "node" a)))
                       (cond
                        ((eq k 'inline) (setq inline-seen t) (pop rest))
                        ((eq k 'inline-attached) (setq inline-seen t))
                        ((memq k '(load env-file value)) (pop rest)))))
                    (inline-seen nil)
                    (stop-on-positional (setq rest nil)))))))))
      (funcall scan (lispm-desktop-kernel--split-node-options node-options) nil)
      (funcall scan args t))
    (append (nreverse conds)
            (unless no-addons (list "node-addons"))
            (when no-module-sync (list "!module-sync")))))

(defun lispm-desktop-kernel--fingerprint-args (prog args)
  "Return fingerprinted copies of command ARGS for PROG, honoring wrapper PATH/cwd."
  (let* ((default-directory (expand-file-name "~/"))
         (process-environment (copy-sequence process-environment))
         (prog-base (and (stringp prog) (file-name-nondirectory prog)))
         (interp-name (lispm-desktop-kernel--canonical-interpreter prog-base))
         (interp-script-seen nil)
         (node-inline-seen nil)
         (node-conditions '())
         (child-node-options (getenv "NODE_OPTIONS"))
         (child-node-path (getenv "NODE_PATH"))
         (child-pythonpath (getenv "PYTHONPATH"))
         (child-py-safe-path (getenv "PYTHONSAFEPATH"))
         (py-safe-path nil)
         (py-ignore-env nil)
         (interp-opts-done nil)
         (emacs-load-path (cons '() '()))
         (child-emacs-load-path (getenv "EMACSLOADPATH"))
         (env-wrapper-p (lispm-desktop-kernel--env-program-p prog-base))
         (env-opts-done nil)
         (env-cmd-seen nil)
         (env-alt-path nil)
         (env-stage-clear nil)
         (env-stage-env0-files '())
         (env-stage-unsets '())
         (env-stage-assigns '())
         (env-stage-next-cwd nil)
         (child-exec-path (if-let* ((env-path (getenv "PATH")))
                              (lispm-desktop-kernel--split-literal-path env-path)
                            exec-path))
         (flush-env-stage
          (lambda ()
            ;; GNU `env' order: -i, --env0-from, -u, NAME=VAL, then -C chdir.
            (when env-stage-clear
              (setq child-exec-path '("/usr/bin" "/bin")
                    child-emacs-load-path nil
                    child-node-options nil
                    child-node-path nil
                    child-pythonpath nil
                    child-py-safe-path nil
                    process-environment
                    (cl-remove-if (lambda (e) (string-prefix-p "HOME=" e))
                                  process-environment)))
            (dolist (resolved (nreverse env-stage-env0-files))
              (let ((entries (lispm-desktop-kernel--env0-file-entries resolved default-directory)))
                (when-let* ((hit (lispm-desktop-kernel--env0-entries-lookup
                                  entries "PATH" env-stage-clear)))
                  (setq child-exec-path
                        (lispm-desktop-kernel--split-literal-path (cdr hit))))
                (when-let* ((hit (lispm-desktop-kernel--env0-entries-lookup
                                  entries "EMACSLOADPATH" env-stage-clear)))
                  (setq child-emacs-load-path (cdr hit)))
                (when-let* ((hit (lispm-desktop-kernel--env0-entries-lookup
                                  entries "NODE_OPTIONS" env-stage-clear)))
                  (setq child-node-options (cdr hit)))
                (when-let* ((hit (lispm-desktop-kernel--env0-entries-lookup
                                  entries "NODE_PATH" env-stage-clear)))
                  (setq child-node-path (cdr hit)))
                (when-let* ((hit (lispm-desktop-kernel--env0-entries-lookup
                                  entries "PYTHONPATH" env-stage-clear)))
                  (setq child-pythonpath (cdr hit)))
                (when-let* ((hit (lispm-desktop-kernel--env0-entries-lookup
                                  entries "PYTHONSAFEPATH" env-stage-clear)))
                  (setq child-py-safe-path (cdr hit)))
                (when-let* ((hit (lispm-desktop-kernel--env0-entries-lookup
                                  entries "HOME" env-stage-clear)))
                  (setq process-environment
                        (cons (concat "HOME=" (cdr hit)) process-environment)))))
            (dolist (var (nreverse env-stage-unsets))
              (cond
               ((equal var "PATH")
                (setq child-exec-path '("/usr/bin" "/bin")))
               ((equal var "EMACSLOADPATH")
                (setq child-emacs-load-path nil))
               ((equal var "NODE_OPTIONS")
                (setq child-node-options nil))
               ((equal var "NODE_PATH")
                (setq child-node-path nil))
               ((equal var "PYTHONPATH")
                (setq child-pythonpath nil))
               ((equal var "PYTHONSAFEPATH")
                (setq child-py-safe-path nil))
               ((equal var "HOME")
                (setq process-environment
                      (cl-remove-if (lambda (e) (string-prefix-p "HOME=" e))
                                    process-environment)))))
            (dolist (pair (nreverse env-stage-assigns))
              (cond
               ((equal (car pair) "PATH")
                (setq child-exec-path
                      (lispm-desktop-kernel--split-literal-path (cdr pair))))
               ((equal (car pair) "EMACSLOADPATH")
                (setq child-emacs-load-path (cdr pair)))
               ((equal (car pair) "NODE_OPTIONS")
                (setq child-node-options (cdr pair)))
               ((equal (car pair) "NODE_PATH")
                (setq child-node-path (cdr pair)))
               ((equal (car pair) "PYTHONPATH")
                (setq child-pythonpath (cdr pair)))
               ((equal (car pair) "PYTHONSAFEPATH")
                (setq child-py-safe-path (cdr pair)))
               ((equal (car pair) "HOME")
                (setq process-environment
                      (cons (concat "HOME=" (cdr pair)) process-environment)))))
            (when env-stage-next-cwd
              (setq default-directory env-stage-next-cwd))
            (setq env-stage-clear nil
                  env-stage-env0-files nil
                  env-stage-unsets nil
                  env-stage-assigns nil
                  env-stage-next-cwd nil)))
         (rest (lispm-desktop-kernel--expand-env-args prog args))
         (emacs-cmd-dir default-directory)
         (out '()))
    (when (equal interp-name "emacs")
      (setq default-directory
            (lispm-desktop-kernel--prescan-emacs-chdir rest default-directory)
            emacs-cmd-dir default-directory))
    (when (equal interp-name "node")
      (let ((eff (lispm-desktop-kernel--prescan-node-env-files
                  rest default-directory child-node-options child-node-path)))
        (setq child-node-options (car eff)
              child-node-path (cdr eff)))
      (setq node-conditions
            (lispm-desktop-kernel--prescan-node-conditions rest child-node-options))
      (when-let* ((nopts (lispm-desktop-kernel--fingerprint-node-options
                          child-node-options default-directory node-conditions child-node-path)))
        (push (cons 'node-options nopts) out)))
    (while rest
      (let ((arg (pop rest)))
        (cond
         ((and env-wrapper-p (not env-opts-done) (equal arg "--"))
          (setq env-opts-done t)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done) (member arg '("-C" "--chdir")))
          (push arg out)
          (when rest
            (let ((dir (pop rest)))
              (push dir out)
              (when (and (stringp dir) (> (length dir) 0) (not (file-remote-p dir)))
                (setq env-stage-next-cwd
                      (lispm-desktop-kernel--resolve-local-path
                       dir (or env-stage-next-cwd default-directory)))))))
         ((and env-wrapper-p (not env-opts-done) (stringp arg)
               (string-prefix-p "-C" arg) (> (length arg) 2))
          (push arg out)
          (let ((dir (substring arg 2)))
            (when (not (file-remote-p dir))
              (setq env-stage-next-cwd
                    (lispm-desktop-kernel--resolve-local-path
                     dir (or env-stage-next-cwd default-directory))))))
         ((and env-wrapper-p (not env-opts-done) (stringp arg) (string-prefix-p "--chdir=" arg))
          (push arg out)
          (let ((dir (substring arg (length "--chdir="))))
            (when (and (> (length dir) 0) (not (file-remote-p dir)))
              (setq env-stage-next-cwd
                    (lispm-desktop-kernel--resolve-local-path
                     dir (or env-stage-next-cwd default-directory))))))
         ((and env-wrapper-p (not env-opts-done) (equal arg "-P"))
          (push arg out)
          (when rest
            (let ((altpath (pop rest)))
              (push altpath out)
              (when (stringp altpath)
                (setq env-alt-path
                      (lispm-desktop-kernel--split-literal-path altpath))))))
         ((and env-wrapper-p (not env-opts-done) (stringp arg)
               (string-prefix-p "-P" arg) (> (length arg) 2))
          (push arg out)
          (setq env-alt-path
                (lispm-desktop-kernel--split-literal-path (substring arg 2))))
         ((and env-wrapper-p (not env-cmd-seen)
               (or (equal arg "-")
                   (and (not env-opts-done) (member arg '("-i" "--ignore-environment")))))
          (setq env-stage-clear t)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done) (member arg '("-u" "--unset")))
          (push arg out)
          (when rest
            (let ((var (pop rest)))
              (when (stringp var) (push var env-stage-unsets))
              (push var out))))
         ((and env-wrapper-p (not env-opts-done)
               (member arg '("-uPATH" "--unset=PATH")))
          (push "PATH" env-stage-unsets)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done)
               (member arg '("-uEMACSLOADPATH" "--unset=EMACSLOADPATH")))
          (push "EMACSLOADPATH" env-stage-unsets)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done)
               (member arg '("-uHOME" "--unset=HOME")))
          (push "HOME" env-stage-unsets)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done)
               (member arg '("-uNODE_OPTIONS" "--unset=NODE_OPTIONS")))
          (push "NODE_OPTIONS" env-stage-unsets)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done)
               (member arg '("-uNODE_PATH" "--unset=NODE_PATH")))
          (push "NODE_PATH" env-stage-unsets)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done)
               (member arg '("-uPYTHONPATH" "--unset=PYTHONPATH")))
          (push "PYTHONPATH" env-stage-unsets)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done)
               (member arg '("-uPYTHONSAFEPATH" "--unset=PYTHONSAFEPATH")))
          (push "PYTHONSAFEPATH" env-stage-unsets)
          (push arg out))
         ((and env-wrapper-p (not env-opts-done) (equal arg "--env0-from"))
          (push arg out)
          (when rest
            (let* ((file (pop rest))
                   (resolved (and (stringp file) (> (length file) 0)
                                  (not (equal file "-"))
                                  (not (file-remote-p file))
                                  (lispm-desktop-kernel--resolve-local-path file default-directory))))
              (when (and resolved (file-regular-p resolved))
                (push resolved env-stage-env0-files))
              (push (if (and resolved (file-regular-p resolved))
                        (lispm-desktop-kernel--fingerprint-file file resolved)
                      file)
                    out))))
         ((and env-wrapper-p (not env-opts-done) (stringp arg)
               (string-prefix-p "--env0-from=" arg))
          (let* ((file (substring arg (length "--env0-from=")))
                 (resolved (and (> (length file) 0)
                                (not (equal file "-"))
                                (not (file-remote-p file))
                                (lispm-desktop-kernel--resolve-local-path file default-directory))))
            (when (and resolved (file-regular-p resolved))
              (push resolved env-stage-env0-files))
            (push (if (and resolved (file-regular-p resolved))
                      (lispm-desktop-kernel--fingerprint-file arg resolved)
                    arg)
                  out)))
         ((and env-wrapper-p (not env-opts-done) (member arg '("-a" "--argv0" "-L" "-U")))
          (push arg out)
          (when rest (push (pop rest) out)))
         ((and env-wrapper-p (not env-opts-done) (stringp arg)
               (string-prefix-p "-a" arg) (> (length arg) 2))
          (push arg out))
         ;; Assignments stay valid after `--' until the first non-assignment command.
         ;; Hash expanded assignments so env secrets are never retained in launch identities.
         ((and env-wrapper-p (not env-cmd-seen) (stringp arg) (string-search "=" arg))
          (let* ((eq-pos (string-search "=" arg))
                 (k (substring arg 0 eq-pos))
                 (v (substring arg (1+ eq-pos))))
            (when (member k '("PATH" "EMACSLOADPATH" "NODE_OPTIONS" "NODE_PATH"
                              "PYTHONPATH" "PYTHONSAFEPATH" "HOME"))
              (push (cons k v) env-stage-assigns)))
          (push (cons 'env-assign (secure-hash 'sha256 arg)) out))
         ;; Child command after `env' options/assignments (including after `--').
         ((and env-wrapper-p (not env-cmd-seen) (stringp arg) (> (length arg) 0)
               (not (string-search "=" arg))
               (or env-opts-done (not (string-prefix-p "-" arg))))
          (funcall flush-env-stage)
          (let* ((base (file-name-nondirectory arg))
                 (nested-env (lispm-desktop-kernel--env-program-p base))
                 (exec-path (lispm-desktop-kernel--resolve-exec-path
                             (or env-alt-path child-exec-path) default-directory))
                 (resolved (and (not (file-remote-p arg))
                                (cond
                                 ((file-name-absolute-p arg)
                                  (lispm-desktop-kernel--resolve-local-path arg default-directory))
                                 ((string-match-p "/" arg)
                                  (lispm-desktop-kernel--resolve-local-path arg default-directory))
                                 (t (executable-find arg))))))
            (if nested-env
                (setq env-opts-done nil
                      env-cmd-seen nil
                      env-alt-path nil)
              (setq env-opts-done t
                    env-cmd-seen t)
              (when-let* ((canon (lispm-desktop-kernel--canonical-interpreter base)))
                (setq interp-name canon)
                (when (equal canon "emacs")
                  (setq default-directory
                        (lispm-desktop-kernel--prescan-emacs-chdir rest default-directory)
                        emacs-cmd-dir default-directory))
                (when (equal canon "node")
                  (let ((eff (lispm-desktop-kernel--prescan-node-env-files
                              rest default-directory child-node-options child-node-path)))
                    (setq child-node-options (car eff)
                          child-node-path (cdr eff)))
                  (setq node-conditions
                        (lispm-desktop-kernel--prescan-node-conditions
                         rest child-node-options))
                  (when-let* ((nopts (lispm-desktop-kernel--fingerprint-node-options
                                      child-node-options default-directory node-conditions child-node-path)))
                    (push (cons 'node-options nopts) out)))))
            (push (if (and (stringp resolved)
                           (not (file-remote-p resolved))
                           (file-regular-p resolved)
                           (file-executable-p resolved))
                      (lispm-desktop-kernel--fingerprint-file arg resolved)
                    arg)
                  out)))
         ;; Interpreter option terminator `--'.
         ((and interp-name (not interp-script-seen) (not interp-opts-done) (equal arg "--"))
          (setq interp-opts-done t)
          (push arg out))
         ;; Emacs `--chdir=DIR' / `-chdir=DIR' already pre-scanned before load options.
         ((and (equal interp-name "emacs") (not interp-script-seen) (not interp-opts-done)
               (stringp arg) (or (string-prefix-p "--chdir=" arg) (string-prefix-p "-chdir=" arg)))
          (push arg out))
         ;; Emacs `--directory=DIR' records a load-path directory for `-l'/`--load'.
         ((and (equal interp-name "emacs") (not interp-script-seen) (not interp-opts-done)
               (stringp arg) (string-prefix-p "--directory=" arg))
          (push arg out)
          (lispm-desktop-kernel--add-emacs-load-dir
           (substring arg (length "--directory=")) emacs-load-path))
         ;; Emacs `--load=FILE' fingerprints the loaded Lisp file.
         ((and (equal interp-name "emacs") (not interp-script-seen) (not interp-opts-done)
               (stringp arg) (string-prefix-p "--load=" arg))
          (let* ((operand (substring arg (length "--load=")))
                 (resolved (lispm-desktop-kernel--resolve-emacs-load
                            operand emacs-load-path child-emacs-load-path)))
            (push (if resolved
                      (lispm-desktop-kernel--fingerprint-file arg resolved)
                    arg)
                  out)))
         ;; Per-interpreter options before the script operand.
         ((and interp-name (not interp-script-seen) (not interp-opts-done)
               (stringp arg)
               (progn
                 (when (and (member interp-name '("python" "python3"))
                            (string-prefix-p "-" arg)
                            (not (string-prefix-p "--" arg)))
                   (let ((pi 1) (plen (length arg)) (pstop nil))
                     (while (and (< pi plen) (not pstop))
                       (let ((pch (aref arg pi)))
                         (cond
                          ((eq pch ?P) (setq py-safe-path t))
                          ((eq pch ?E) (setq py-ignore-env t))
                          ((eq pch ?I) (setq py-safe-path t py-ignore-env t))
                          ((memq pch '(?c ?m ?W ?X)) (setq pstop t))))
                       (setq pi (1+ pi)))))
                 (lispm-desktop-kernel--interp-option-kind interp-name arg)))
          (let ((kind (lispm-desktop-kernel--interp-option-kind interp-name arg)))
            (cond
             ((eq kind 'load-attached)
              (let* ((eq-pos (string-search "=" arg))
                     (operand (and eq-pos (substring arg (1+ eq-pos)))))
                (push (if (equal interp-name "node")
                          (lispm-desktop-kernel--fingerprint-node-preload
                           arg operand default-directory
                           (or (string-prefix-p "--import=" arg)
                               (string-prefix-p "--loader=" arg)
                               (string-prefix-p "--experimental-loader=" arg))
                           node-conditions child-node-path)
                        (let ((direct (and (stringp operand)
                                           (> (length operand) 0)
                                           (not (file-remote-p operand))
                                           (lispm-desktop-kernel--resolve-local-path
                                            operand default-directory))))
                          (if (and direct (file-regular-p direct) (file-readable-p direct))
                              (lispm-desktop-kernel--fingerprint-file arg direct)
                            arg)))
                      out)))
             ((eq kind 'node-cond-attached)
              (let* ((eq-pos (string-search "=" arg))
                     (cond-name (and eq-pos (substring arg (1+ eq-pos)))))
                (when (and (stringp cond-name) (> (length cond-name) 0))
                  (push cond-name node-conditions)))
              (push arg out))
             ((eq kind 'env-file-attached)
              (let* ((eq-pos (string-search "=" arg))
                     (operand (and eq-pos (substring arg (1+ eq-pos))))
                     (direct (and (stringp operand) (> (length operand) 0)
                                  (not (file-remote-p operand))
                                  (lispm-desktop-kernel--resolve-local-path
                                   operand default-directory))))
                (push (if (and direct (file-regular-p direct) (file-readable-p direct))
                          (lispm-desktop-kernel--fingerprint-file arg direct)
                        (list 'missing-file arg direct))
                      out)))
             ((eq kind 'visit-attached)
              (push arg out)
              (let* ((eq-pos (string-search "=" arg))
                     (operand (and eq-pos (substring arg (1+ eq-pos)))))
                (when (and (stringp operand) (> (length operand) 0)
                           (not (file-remote-p operand)))
                  (let ((path (lispm-desktop-kernel--resolve-local-path
                               operand emacs-cmd-dir)))
                    (setq default-directory
                          (if (file-directory-p path)
                              (file-name-as-directory path)
                            (file-name-directory path)))))))
             ((eq kind 'py-module-attached)
              (let* ((mpos (string-search "m" arg 1))
                     (mod (and mpos (substring arg (1+ mpos))))
                     (files (lispm-desktop-kernel--resolve-python-module
                             mod default-directory child-pythonpath
                             (or py-safe-path
                                 (and (not py-ignore-env)
                                      (stringp child-py-safe-path)
                                      (> (length child-py-safe-path) 0)))
                             py-ignore-env)))
                (setq interp-script-seen t)
                (push (if files
                          (cons arg (mapcar (lambda (f)
                                              (lispm-desktop-kernel--fingerprint-file f f))
                                            files))
                        arg)
                      out)))
             ((eq kind 'inline-attached)
              (push arg out)
              (if (equal interp-name "node")
                  (setq node-inline-seen t)
                (setq interp-script-seen t)))
             (t
              (push arg out)
              (when rest
                (let ((operand (pop rest)))
                  (cond
                   ((eq kind 'chdir)
                    (push operand out))
                   ((eq kind 'node-cond)
                    (when (and (stringp operand) (> (length operand) 0))
                      (push operand node-conditions))
                    (push operand out))
                   ((eq kind 'env-file)
                    (let ((direct (and (stringp operand) (> (length operand) 0)
                                       (not (file-remote-p operand))
                                       (lispm-desktop-kernel--resolve-local-path
                                        operand default-directory))))
                      (push (if (and direct (file-regular-p direct) (file-readable-p direct))
                                (lispm-desktop-kernel--fingerprint-file operand direct)
                              (list 'missing-file operand direct))
                            out)))
                   ((eq kind 'visit)
                    (push operand out)
                    (when (and (stringp operand) (> (length operand) 0)
                               (not (file-remote-p operand)))
                      (let ((path (lispm-desktop-kernel--resolve-local-path
                                   operand emacs-cmd-dir)))
                        (setq default-directory
                              (if (file-directory-p path)
                                  (file-name-as-directory path)
                                (file-name-directory path))))))
                   ((eq kind 'load-dir)
                    (push operand out)
                    (lispm-desktop-kernel--add-emacs-load-dir operand emacs-load-path))
                   ((and (eq kind 'load) (equal interp-name "node"))
                    (push (lispm-desktop-kernel--fingerprint-node-preload
                           operand operand default-directory
                           (member arg '("--import" "--loader" "--experimental-loader"))
                           node-conditions child-node-path)
                          out))
                   ((memq kind '(script script-continue load))
                    (let ((resolved
                           (cond
                            ((and (eq kind 'load) (equal interp-name "emacs"))
                             (lispm-desktop-kernel--resolve-emacs-load
                              operand emacs-load-path child-emacs-load-path))
                            (t
                             (let ((direct (and (stringp operand)
                                                (> (length operand) 0)
                                                (not (file-remote-p operand))
                                                (lispm-desktop-kernel--resolve-local-path
                                                 operand default-directory))))
                               (and direct (file-regular-p direct) (file-readable-p direct) direct))))))
                      (when (eq kind 'script)
                        (setq interp-script-seen t))
                      (push (if resolved
                                (lispm-desktop-kernel--fingerprint-file operand resolved)
                              operand)
                            out)))
                   ((eq kind 'py-module)
                    (let ((files (lispm-desktop-kernel--resolve-python-module
                                  operand default-directory child-pythonpath
                                  (or py-safe-path
                                      (and (not py-ignore-env)
                                           (stringp child-py-safe-path)
                                           (> (length child-py-safe-path) 0)))
                                  py-ignore-env)))
                      (setq interp-script-seen t)
                      (push (if files
                                (cons operand (mapcar (lambda (f)
                                                        (lispm-desktop-kernel--fingerprint-file f f))
                                                      files))
                              operand)
                            out)))
                   ((eq kind 'inline)
                    (if (equal interp-name "node")
                        (setq node-inline-seen t)
                      (setq interp-script-seen t))
                    (push operand out))
                   (t
                    (push operand out)))))))))
         ;; Emacs positional file visits resolve against `emacs-cmd-dir' and set `default-directory' for later `-l'.
         ((and (equal interp-name "emacs")
               (stringp arg) (> (length arg) 0)
               (or interp-opts-done
                   (and (not (string-prefix-p "-" arg))
                        (not (string-prefix-p "+" arg)))))
          (push arg out)
          (unless (file-remote-p arg)
            (let ((path (lispm-desktop-kernel--resolve-local-path arg emacs-cmd-dir)))
              (setq default-directory
                    (if (file-directory-p path)
                        (file-name-as-directory path)
                      (file-name-directory path))))))
         ;; Interpreter's first positional script operand (Emacs keeps scanning `-l' after positional files).
         ((and interp-name (not (equal interp-name "emacs"))
               (not interp-script-seen) (not node-inline-seen) (stringp arg) (> (length arg) 0)
               (or interp-opts-done
                   (and (not (string-prefix-p "-" arg))
                        (not (and (member interp-name '("sh" "bash" "zsh" "dash" "ash" "ksh"))
                                  (string-prefix-p "+" arg))))))
          (setq interp-script-seen t)
          (let* ((exec-path (lispm-desktop-kernel--resolve-exec-path
                             child-exec-path default-directory))
                 (resolved (and (not (file-remote-p arg))
                                (cond
                                 ((equal interp-name "node")
                                  (lispm-desktop-kernel--resolve-node-preload
                                   (if (or (file-name-absolute-p arg)
                                           (string-prefix-p "./" arg)
                                           (string-prefix-p "../" arg)
                                           (equal arg ".")
                                           (equal arg ".."))
                                       arg
                                     (concat "./" arg))
                                   default-directory nil node-conditions))
                                 ((file-name-absolute-p arg)
                                  (lispm-desktop-kernel--resolve-local-path arg default-directory))
                                 ((string-match-p "/" arg)
                                  (lispm-desktop-kernel--resolve-local-path arg default-directory))
                                 ((or (file-regular-p arg)
                                      (and (member interp-name '("python" "python3"))
                                           (file-directory-p arg)))
                                  (lispm-desktop-kernel--resolve-local-path arg default-directory))
                                 (t (executable-find arg)))))
                 (resolved (if (and (member interp-name '("python" "python3"))
                                    (stringp resolved)
                                    (not (file-remote-p resolved))
                                    (file-directory-p resolved))
                               (expand-file-name "__main__.py" resolved)
                             resolved)))
            (push (if (and (stringp resolved)
                           (not (file-remote-p resolved))
                           (file-regular-p resolved)
                           (file-readable-p resolved))
                      (lispm-desktop-kernel--fingerprint-file arg resolved)
                    arg)
                  out)))
         (t (push arg out)))))
    (let ((print-length nil)
          (print-level nil))
      (secure-hash 'sha256
                   (prin1-to-string
                    (cons (secure-hash 'sha256 (prin1-to-string args))
                          (nreverse out)))))))

(defun lispm-desktop-kernel--program-source-key ()
  "Return the active program selection key without hashing kernel sources."
  (if (bound-and-true-p lispm-kernel-desktop-program)
      'custom
    (let* ((src (or (bound-and-true-p lispm-kernel-program-source) 'download))
           (src-dir (bound-and-true-p lispm-kernel-program-source-directory))
           (sums-file (and (eq src 'download)
                           (bound-and-true-p lispm-kernel-program-lisp-directory)
                           (expand-file-name "lispm-kernel-program-sums.eld"
                                             lispm-kernel-program-lisp-directory)))
           (sums-attrs (and sums-file (file-attributes sums-file))))
      (list 'default src src-dir
            (and sums-attrs (file-attribute-modification-time sums-attrs))
            (and sums-attrs (file-attribute-size sums-attrs))))))

(defun lispm-desktop-kernel--program-identity (&optional program)
  "Return `(SOURCE RAW TRUENAME MTIME SIZE ARGS)' for PROGRAM or next binary."
  (let* ((default-directory (expand-file-name "~/"))
         (source (lispm-desktop-kernel--program-source-key))
         (raw (or program
                  (bound-and-true-p lispm-kernel-desktop-program)
                  (and (fboundp 'lispm-kernel-program-file)
                       (lispm-kernel-program-file))))
         (prog (if (consp raw) (car raw) raw))
         (args (and (consp raw)
                    (lispm-desktop-kernel--fingerprint-args prog (cdr raw))))
         (resolved (cond
                    ((not (stringp prog)) nil)
                    ((file-remote-p prog) 'remote)
                    ((file-name-absolute-p prog) prog)
                    (t (or (executable-find prog)
                           (and (string-match-p "/" prog) (expand-file-name prog)))))))
    (cond
     ((or (eq resolved 'remote) (and (stringp resolved) (file-remote-p resolved)))
      nil)
     ((stringp resolved)
      (when-let* ((real (ignore-errors (file-truename resolved))))
        (let ((attrs (file-attributes real)))
          (list source
                resolved
                real
                (and attrs (file-attribute-modification-time attrs))
                (and attrs (file-attribute-status-change-time attrs))
                (and attrs (file-attribute-size attrs))
                (and attrs (file-attribute-file-identifier attrs))
                args))))
     ((stringp prog)
      (list source prog prog nil nil nil nil args)))))

(defun lispm-desktop-kernel--identity-still-matches-p (saved-id &optional program)
  "Return non-nil when SAVED-ID still matches PROGRAM without hashing sources."
  (when saved-id
    (if program
        (equal (ignore-errors (lispm-desktop-kernel--program-identity program)) saved-id)
      (let ((cur-source (lispm-desktop-kernel--program-source-key)))
        (cond
         ((not (equal cur-source (car saved-id))) nil)
         ((eq cur-source 'custom)
          (equal (ignore-errors (lispm-desktop-kernel--program-identity)) saved-id))
         (t
          (let* ((default-directory (expand-file-name "~/"))
                 (raw-path (nth 1 saved-id))
                 (real (and (stringp raw-path)
                            (not (file-remote-p raw-path))
                            (file-exists-p raw-path)
                            (ignore-errors (file-truename raw-path))))
                 (attrs (and real (file-attributes real))))
            (and attrs
                 (equal (list cur-source
                              raw-path
                              real
                              (file-attribute-modification-time attrs)
                              (file-attribute-status-change-time attrs)
                              (file-attribute-size attrs)
                              (file-attribute-file-identifier attrs)
                              nil)
                        saved-id)))))))))

(defun lispm-desktop-kernel--mark-launch (program flag cmd-flag &optional inline env-forced)
  "Record launched PROGRAM identity, FLAG, CMD-FLAG, INLINE, and ENV-FORCED."
  (setq lispm-desktop-kernel--plan-launched-rt nil
        lispm-desktop-kernel--plan-launched-id
        (ignore-errors (lispm-desktop-kernel--program-identity program))
        lispm-desktop-kernel--plan-launched-flag (and flag t)
        lispm-desktop-kernel--plan-launched-cmd-flag (and (or flag cmd-flag) t)
        lispm-desktop-kernel--plan-launched-inline (and inline t)
        lispm-desktop-kernel--plan-launched-env
        (if (eq env-forced 'unset)
            (lispm-desktop-kernel--env-experimental-plan-p program)
          (and env-forced t))
        lispm-desktop-kernel--plan-launched-at (float-time)
        lispm-desktop-kernel--plan-launched-stderr ""
        lispm-desktop-kernel--plan-launched-rejected nil
        lispm-desktop-kernel--plan-launched-rejected-at nil))

(defun lispm-desktop-kernel--stderr-rejects-plan-p (text &optional eof-p)
  "Return non-nil when stderr TEXT rejects `--experimental-plan'."
  (when (stringp text)
    (let ((case-fold-search t))
      (string-match-p
       (if eof-p
           "\\(?:\\(?:unknown\\|unrecognized\\|invalid\\|illegal\\|unexpected\\|bad\\)[ \t]+\\(?:options?\\|arguments?\\|flags?\\)\\|no such option\\)[ \t:]+[\"'`]?--experimental-plan\\(?:[\"'` \t\r\n]\\|\\'\\)"
         "\\(?:\\(?:unknown\\|unrecognized\\|invalid\\|illegal\\|unexpected\\|bad\\)[ \t]+\\(?:options?\\|arguments?\\|flags?\\)\\|no such option\\)[ \t:]+[\"'`]?--experimental-plan[\"'` \t\r\n]")
       text))))

(defun lispm-desktop-kernel--stderr-eof-p (rt)
  "Return non-nil when RT's stderr pipe has reached EOF or is closed."
  (let ((stderr (and rt (fboundp 'lispm-kernel-runtime-stderr)
                     (lispm-kernel-runtime-stderr rt))))
    (or (not (processp stderr))
        (not (process-live-p stderr)))))

(defun lispm-desktop-kernel--runtime-stderr-rejects-plan-p (rt)
  "Return non-nil when exited RT's current-launch stderr rejects Plan IR."
  (ignore-errors
    (when (and rt
               (not (and (fboundp 'lispm-kernel-runtime-hello)
                         (lispm-kernel-runtime-hello rt))))
      (let* ((stderr (and (fboundp 'lispm-kernel-runtime-stderr)
                          (lispm-kernel-runtime-stderr rt)))
             (buf (and (processp stderr) (process-buffer stderr))))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (let* ((m lispm-desktop-kernel--plan-unmanaged-stderr-mark)
                   (mark-pos (and (markerp m) (eq (marker-buffer m) buf)
                                  (marker-position m)))
                   (start (max (or mark-pos (point-min))
                               (max (point-min) (- (point-max) 8192))))
                   (tail (buffer-substring-no-properties start (point-max))))
              (lispm-desktop-kernel--stderr-rejects-plan-p
               tail (lispm-desktop-kernel--stderr-eof-p rt)))))))))

(defun lispm-desktop-kernel--attach-launched-runtime (capture-stderr &optional rt)
  "Attach managed runtime tracking, exit refresh, and optional stderr capture."
  (when-let* ((rt (or rt
                      (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                           (lispm-kernel-desktop-peek-runtime)))))
    (setq lispm-desktop-kernel--plan-launched-rt rt
          lispm-desktop-kernel--plan-observed-rt rt
          lispm-desktop-kernel--plan-observed-state 'pending)
    (lispm-desktop-kernel--schedule-settings-refresh)
    (when (fboundp 'lispm-kernel-runtime-process)
      (when-let* ((proc (lispm-kernel-runtime-process rt)))
        (when (processp proc)
          (add-function
           :after (process-sentinel proc)
           (lambda (_proc _event)
             (lispm-desktop-kernel--note-runtime-transition rt))))))
    (when (and capture-stderr (fboundp 'lispm-kernel-runtime-stderr))
      (when-let* ((stderr (lispm-kernel-runtime-stderr rt)))
        (when (processp stderr)
          (add-function
           :after (process-sentinel stderr)
           (lambda (_proc _event)
             (lispm-desktop-kernel--note-runtime-transition rt)))
          (add-function
           :before (process-filter stderr)
           (lambda (_proc chunk)
             (when (and (eq rt lispm-desktop-kernel--plan-launched-rt)
                        (not lispm-desktop-kernel--plan-launched-rejected)
                        (not (and (fboundp 'lispm-kernel-runtime-hello)
                                  (lispm-kernel-runtime-hello rt)))
                        (stringp chunk))
               (let ((window (concat lispm-desktop-kernel--plan-launched-stderr chunk)))
                 (if (lispm-desktop-kernel--stderr-rejects-plan-p window)
                     (setq lispm-desktop-kernel--plan-launched-rejected t
                           lispm-desktop-kernel--plan-launched-rejected-at (float-time)
                           lispm-desktop-kernel--plan-launched-stderr "")
                   (setq lispm-desktop-kernel--plan-launched-stderr
                         (if (> (length window) 512)
                             (substring window (- (length window) 512))
                           window))))))))))))

(defun lispm-desktop-kernel--opaque-inline-launcher-p (program)
  "Return non-nil when PROGRAM is a wrapper rather than a `lispm-kernel' binary."
  (let ((exe (cond
              ((and (consp program) (stringp (car program))) (car program))
              ((stringp program) program))))
    (and (stringp exe)
         (not (lispm-desktop-kernel--direct-kernel-basename-p
               (file-name-nondirectory exe))))))

(defun lispm-desktop-kernel--cached-rejection-still-matches-p (program)
  "Return non-nil when cached rejected binary matches PROGRAM (non-destructive)."
  (let ((rej lispm-desktop-kernel--plan-rejected-program))
    (and rej
         ;; Guarantee at least one unflagged fallback retry before 60s expiry for custom launchers.
         (or (not (eq (car-safe rej) 'custom))
             (not lispm-desktop-kernel--plan-rejected-retried)
             (and (numberp lispm-desktop-kernel--plan-rejected-at)
                  (< (- (float-time) lispm-desktop-kernel--plan-rejected-at) 60.0)))
         (lispm-desktop-kernel--identity-still-matches-p rej program))))

(defun lispm-desktop-kernel--plan-rejected-p (&optional program)
  "Return non-nil when local kernel binary PROGRAM rejected `--experimental-plan'."
  (let* ((rt (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                  (lispm-kernel-desktop-peek-runtime)))
         (live (and rt (fboundp 'lispm-kernel-live-p) (lispm-kernel-live-p rt)))
         (rt-hello (or (and rt (fboundp 'lispm-kernel-runtime-hello)
                            (lispm-kernel-runtime-hello rt))
                       (and (null rt)
                            lispm-desktop-kernel--plan-launched-rt
                            (fboundp 'lispm-kernel-runtime-hello)
                            (lispm-kernel-runtime-hello lispm-desktop-kernel--plan-launched-rt))))
         (exited (and rt (fboundp 'lispm-kernel-runtime-exited)
                      (lispm-kernel-runtime-exited rt)))
         (same-rt (or (null rt) (eq rt lispm-desktop-kernel--plan-launched-rt)))
         (stderr-rejected
          (and (or lispm-desktop-kernel--plan-launched-cmd-flag
                   lispm-desktop-kernel--plan-launched-inline
                   lispm-desktop-kernel--plan-launched-env)
               same-rt
               (not live)
               (not (lispm-desktop-kernel--runtime-draining-p rt))
               (or exited (null rt) (lispm-desktop-kernel--stderr-eof-p rt))
               (null rt-hello)
               (or lispm-desktop-kernel--plan-launched-rejected
                   (lispm-desktop-kernel--stderr-rejects-plan-p
                    lispm-desktop-kernel--plan-launched-stderr
                    (lispm-desktop-kernel--stderr-eof-p
                     (or rt lispm-desktop-kernel--plan-launched-rt)))))))
    (cond
     ;; A live managed runtime that received CLI/wrapper Plan activation and advertised :experimental-plan proves support.
     ((and live
           (eq rt lispm-desktop-kernel--plan-launched-rt)
           (or lispm-desktop-kernel--plan-launched-cmd-flag
               lispm-desktop-kernel--plan-launched-inline)
           (lispm-desktop-kernel--hello-has-feature-p rt-hello :experimental-plan))
      (setq lispm-desktop-kernel--plan-rejected-program nil
            lispm-desktop-kernel--plan-rejected-launcher-p nil
            lispm-desktop-kernel--plan-launched-rejected nil
            lispm-desktop-kernel--plan-launched-stderr "")
      nil)
     (stderr-rejected
      (when lispm-desktop-kernel--plan-launched-id
        (setq lispm-desktop-kernel--plan-rejected-program
              lispm-desktop-kernel--plan-launched-id
              lispm-desktop-kernel--plan-rejected-at
              (or lispm-desktop-kernel--plan-launched-rejected-at
                  lispm-desktop-kernel--plan-launched-at
                  (float-time))
              lispm-desktop-kernel--plan-rejected-retried nil
              lispm-desktop-kernel--plan-rejected-launcher-p nil
              lispm-desktop-kernel--plan-launched-rejected nil
              lispm-desktop-kernel--plan-launched-rejected-at nil
              lispm-desktop-kernel--plan-launched-stderr ""))
      (lispm-desktop-kernel--cached-rejection-still-matches-p program))
     (lispm-desktop-kernel--plan-rejected-program
      (lispm-desktop-kernel--cached-rejection-still-matches-p program)))))

(defun lispm-desktop-kernel-experimental-plan-effective-p ()
  "Return the effective global experimental Plan IR boolean preference."
  (let ((val (default-value 'lispm-desktop-kernel-experimental-plan)))
    (if (eq val 'inherit)
        (lispm-desktop-kernel--client-plan-value)
      (and val t))))

(defun lispm-desktop-kernel--plan-injection-error-p (err)
  "Return non-nil when ERR is a Plan IR env-injection failure from the client."
  (and (consp err)
       (eq (car err) 'lispm-kernel-state-error)
       (let ((msg (cadr err)))
         (and (stringp msg)
              (string-prefix-p "Cannot inject LISPM_KERNEL_EXPERIMENTAL_PLAN " msg)))))

(defun lispm-desktop-kernel--around-start-runtime (orig program)
  "Bind `lispm-kernel-experimental-plan' dynamically for managed kernel launches."
  (let* ((lispm-desktop-kernel--expand-env-cache (make-hash-table :test #'equal))
         (raw-pref (default-value 'lispm-desktop-kernel-experimental-plan))
         (inherit-p (eq raw-pref 'inherit))
         (want (lispm-desktop-kernel-experimental-plan-effective-p))
         (cmd-forced (lispm-desktop-kernel--command-forces-plan-p program))
         (env-forced (lispm-desktop-kernel--env-experimental-plan-p program))
         (rejected (lispm-desktop-kernel--plan-rejected-p program))
         (supported (and (if inherit-p
                             (lispm-desktop-kernel--client-plan-api-p)
                           (lispm-desktop-kernel-experimental-plan-supported-p program))
                         (not rejected)))
         (effective (and want supported t))
         (env-delivery (and effective
                            (or (bound-and-true-p lispm-kernel-experimental-plan-wrapper-safe)
                                (lispm-desktop-kernel--opaque-inline-launcher-p program))
                            t))
         (sync-rejected nil))
    (lispm-desktop-kernel--mark-launch
     program (and effective (not env-delivery) t) cmd-forced env-delivery env-forced)
    (let ((rt
           (condition-case err
               (let ((lispm-kernel-experimental-plan (and effective t)))
                 (funcall orig program))
             (error
              (if (and effective (lispm-desktop-kernel--plan-injection-error-p err))
                  (progn
                    (setq sync-rejected t
                          lispm-desktop-kernel--plan-rejected-program
                          (or lispm-desktop-kernel--plan-launched-id
                              (ignore-errors (lispm-desktop-kernel--program-identity program)))
                          lispm-desktop-kernel--plan-rejected-at (float-time)
                          lispm-desktop-kernel--plan-rejected-retried nil
                          lispm-desktop-kernel--plan-rejected-launcher-p t
                          lispm-desktop-kernel--plan-launched-rejected nil
                          lispm-desktop-kernel--plan-launched-rejected-at nil
                          lispm-desktop-kernel--plan-launched-stderr "")
                    (lispm-desktop-kernel--mark-launch program nil cmd-forced nil env-forced)
                    (let ((lispm-kernel-experimental-plan nil))
                      (funcall orig program)))
                (signal (car err) (cdr err)))))))
      (when (and (or sync-rejected (and rejected (not effective)))
                 (not cmd-forced)
                 (not env-forced)
                 (fboundp 'lispm-kernel-runtime-p) (lispm-kernel-runtime-p rt))
        (setq lispm-desktop-kernel--plan-rejected-retried t))
      (lispm-desktop-kernel--attach-launched-runtime
       (or (and effective (not sync-rejected)) cmd-forced env-forced)
       (and (fboundp 'lispm-kernel-runtime-p) (lispm-kernel-runtime-p rt) rt))
      rt)))

(defun lispm-desktop-kernel--on-program-obtained (ok)
  "Invalidate cached Plan IR rejection for the acquired default kernel binary."
  (when ok
    (unless (eq (car-safe lispm-desktop-kernel--plan-rejected-program) 'custom)
      (setq lispm-desktop-kernel--plan-rejected-program nil
            lispm-desktop-kernel--plan-rejected-launcher-p nil))
    (unless (eq (car-safe lispm-desktop-kernel--plan-launched-id) 'custom)
      (setq lispm-desktop-kernel--plan-launched-rejected nil
            lispm-desktop-kernel--plan-launched-stderr ""))))

(defun lispm-desktop-kernel--runtime-program-identity (rt)
  "Return program identity for RT from its recorded program."
  (when-let* ((prog (and rt (fboundp 'lispm-kernel-runtime-program)
                         (lispm-kernel-runtime-program rt))))
    (ignore-errors (lispm-desktop-kernel--program-identity prog))))

(defun lispm-desktop-kernel--capture-unmanaged-runtime (rt)
  "Bind pending unmanaged replacement RT and capture its launcher identity."
  (when (and lispm-desktop-kernel--plan-unmanaged-pending
             rt
             (not (eq rt lispm-desktop-kernel--plan-unmanaged-prev-rt))
             (not (lispm-desktop-kernel--client-plan-api-p)))
    (setq lispm-desktop-kernel--plan-unmanaged-rt rt
          lispm-desktop-kernel--plan-unmanaged-prev-rt nil
          lispm-desktop-kernel--plan-unmanaged-pending nil
          lispm-desktop-kernel--plan-unmanaged-id
          (lispm-desktop-kernel--runtime-program-identity rt))))

(defun lispm-desktop-kernel--schedule-unmanaged-sync ()
  "Capture a newly started unmanaged runtime and refresh the Kernel panel."
  (run-at-time 0 nil
               (lambda ()
                 (ignore-errors
                   (let ((rt (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                                  (lispm-kernel-desktop-peek-runtime))))
                     (lispm-desktop-kernel--capture-unmanaged-runtime rt))
                   (when (fboundp 'lispm-desktop-settings-refresh-kernel)
                     (lispm-desktop-settings-refresh-kernel))))))

(defun lispm-desktop-kernel--set-unmanaged-stderr-mark ()
  "Record a non-advancing marker at `point-max' of ` *lispm-kernel*'."
  (when (markerp lispm-desktop-kernel--plan-unmanaged-stderr-mark)
    (set-marker lispm-desktop-kernel--plan-unmanaged-stderr-mark nil))
  (setq lispm-desktop-kernel--plan-unmanaged-stderr-mark
        (when-let* ((buf (get-buffer " *lispm-kernel*")))
          (with-current-buffer buf
            (copy-marker (point-max) nil)))))

(defun lispm-desktop-kernel--note-unmanaged-start ()
  "Record initial runtime and inherited Plan IR state on unmanaged start."
  (unless (lispm-desktop-kernel--client-plan-api-p)
    (let ((cur (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                    (lispm-kernel-desktop-peek-runtime))))
      (unless (and (markerp lispm-desktop-kernel--plan-unmanaged-stderr-mark)
                   (marker-buffer lispm-desktop-kernel--plan-unmanaged-stderr-mark))
        (lispm-desktop-kernel--set-unmanaged-stderr-mark))
      (setq lispm-desktop-kernel--plan-unmanaged-prev-rt nil
            lispm-desktop-kernel--plan-unmanaged-rt cur
            lispm-desktop-kernel--plan-unmanaged-pending (null cur)
            lispm-desktop-kernel--plan-unmanaged-want
            (and (lispm-desktop-kernel--client-native-plan-p)
                 (lispm-desktop-kernel--client-plan-value))
            lispm-desktop-kernel--plan-unmanaged-env
            (lispm-desktop-kernel--env-experimental-plan-p)
            lispm-desktop-kernel--plan-unmanaged-cmd-flag
            (lispm-desktop-kernel--command-forces-plan-p)
            lispm-desktop-kernel--plan-unmanaged-id
            (lispm-desktop-kernel--runtime-program-identity cur))
      (lispm-desktop-kernel--schedule-unmanaged-sync))))

(defun lispm-desktop-kernel--note-unmanaged-restart ()
  "Record inherited Plan IR state before an unmanaged replacement runtime starts."
  (unless (lispm-desktop-kernel--client-plan-api-p)
    (let ((cur (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                    (lispm-kernel-desktop-peek-runtime))))
      (lispm-desktop-kernel--set-unmanaged-stderr-mark)
      (setq lispm-desktop-kernel--plan-unmanaged-prev-rt cur
            lispm-desktop-kernel--plan-unmanaged-rt nil
            lispm-desktop-kernel--plan-unmanaged-pending t
            lispm-desktop-kernel--plan-unmanaged-want
            (and (lispm-desktop-kernel--client-native-plan-p)
                 (lispm-desktop-kernel--client-plan-value))
            lispm-desktop-kernel--plan-unmanaged-env
            (lispm-desktop-kernel--env-experimental-plan-p)
            lispm-desktop-kernel--plan-unmanaged-cmd-flag
            (lispm-desktop-kernel--command-forces-plan-p)
            lispm-desktop-kernel--plan-unmanaged-id nil)
      (lispm-desktop-kernel--schedule-unmanaged-sync))))

(defun lispm-desktop-kernel--note-unmanaged-stop ()
  "Reset legacy unmanaged stderr boundary when the kernel stops."
  (unless (lispm-desktop-kernel--client-plan-api-p)
    (lispm-desktop-kernel--set-unmanaged-stderr-mark)
    (when (hash-table-p lispm-desktop-kernel--env0-cache)
    (clrhash lispm-desktop-kernel--env0-cache))
  (setq lispm-desktop-kernel--plan-unmanaged-rt nil
          lispm-desktop-kernel--plan-unmanaged-prev-rt nil
          lispm-desktop-kernel--plan-unmanaged-pending nil
          lispm-desktop-kernel--plan-unmanaged-id nil)))

(defun lispm-desktop-kernel--install-start-hook ()
  "Install Desktop's managed launch wrapper via public hook on capable clients."
  (when (boundp 'lispm-kernel-desktop-start-hook)
    (add-hook 'lispm-kernel-desktop-start-hook
              #'lispm-desktop-kernel--note-unmanaged-start))
  (when (boundp 'lispm-kernel-desktop-stop-hook)
    (add-hook 'lispm-kernel-desktop-stop-hook
              #'lispm-desktop-kernel--note-unmanaged-stop))
  (when (boundp 'lispm-kernel-desktop-local-restarted-hook)
    (add-hook 'lispm-kernel-desktop-local-restarted-hook
              #'lispm-desktop-kernel--note-unmanaged-restart))
  (when (and (lispm-desktop-kernel--client-plan-api-p)
             (boundp 'lispm-kernel-desktop-start-function))
    (when (boundp 'lispm-kernel-program-obtained-functions)
      (add-hook 'lispm-kernel-program-obtained-functions
                #'lispm-desktop-kernel--on-program-obtained))
    (add-function :around lispm-kernel-desktop-start-function
                  #'lispm-desktop-kernel--around-start-runtime)))

(defun lispm-desktop-kernel--remove-start-hook ()
  "Remove Desktop's managed launch wrapper."
  (when (boundp 'lispm-kernel-desktop-start-hook)
    (remove-hook 'lispm-kernel-desktop-start-hook
                 #'lispm-desktop-kernel--note-unmanaged-start))
  (when (boundp 'lispm-kernel-desktop-stop-hook)
    (remove-hook 'lispm-kernel-desktop-stop-hook
                 #'lispm-desktop-kernel--note-unmanaged-stop))
  (when (boundp 'lispm-kernel-desktop-local-restarted-hook)
    (remove-hook 'lispm-kernel-desktop-local-restarted-hook
                 #'lispm-desktop-kernel--note-unmanaged-restart))
  (when (hash-table-p lispm-desktop-kernel--env0-cache)
    (clrhash lispm-desktop-kernel--env0-cache))
  (setq lispm-desktop-kernel--plan-unmanaged-rt nil
        lispm-desktop-kernel--plan-unmanaged-prev-rt nil
        lispm-desktop-kernel--plan-unmanaged-pending nil
        lispm-desktop-kernel--plan-unmanaged-want nil
        lispm-desktop-kernel--plan-unmanaged-env nil
        lispm-desktop-kernel--plan-unmanaged-cmd-flag nil
        lispm-desktop-kernel--plan-unmanaged-id nil)
  (when (boundp 'lispm-kernel-program-obtained-functions)
    (remove-hook 'lispm-kernel-program-obtained-functions
                 #'lispm-desktop-kernel--on-program-obtained))
  (when (boundp 'lispm-kernel-desktop-start-function)
    (remove-function lispm-kernel-desktop-start-function
                     #'lispm-desktop-kernel--around-start-runtime)))

(defun lispm-desktop-kernel--turn-on ()
  "Turn on the kernel's mode reading the agents' sessions, which gets the
kernel's program in the background, its messages on the frame clock,
then `lispm-kernel-package-mode' and `lispm-kernel-exec-mode', where the
kernel's Lisp has them."
  (lispm-desktop-kernel--load)
  (lispm-desktop-kernel--install-start-hook)
  (lispm-desktop-kernel--clock-on)
  (unless (lispm-desktop-kernel--on-p)
    (lispm-desktop-kernel--set-unmanaged-stderr-mark)
    (condition-case err
        (funcall (lispm-desktop-kernel--mode) 1)
      (error
       (lispm-desktop-kernel--remove-start-hook)
       (signal (car err) (cdr err)))))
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
    (lispm-desktop-kernel--remove-start-hook)
    (lispm-desktop-kernel--clock-off)
    ;; Release stopped runtime references while preserving any cached rejection identity.
    (setq lispm-desktop-kernel--plan-launched-rt nil
          lispm-desktop-kernel--plan-observed-rt nil
          lispm-desktop-kernel--plan-observed-state nil
          lispm-desktop-kernel--plan-launched-stderr "")))

(defun lispm-desktop-kernel-restart ()
  "Start lispm-kernel again at once, or try again to turn it on."
  (interactive)
  (when (lispm-desktop-kernel-draining-p)
    (user-error (lispm-desktop-tr "Finishing pending work…")))
  ;; Preserve unretried flag rejections so Restart Now performs an unflagged fallback first.
  (unless (and (lispm-desktop-kernel--plan-rejected-p)
               (not lispm-desktop-kernel--plan-rejected-retried))
    (setq lispm-desktop-kernel--plan-rejected-program nil
          lispm-desktop-kernel--plan-rejected-at nil
          lispm-desktop-kernel--plan-rejected-retried nil
          lispm-desktop-kernel--plan-launched-rejected nil
          lispm-desktop-kernel--plan-launched-rejected-at nil
          lispm-desktop-kernel--plan-launched-stderr ""))
  (cond ((not lispm-desktop-kernel)
         (user-error (lispm-desktop-tr "lispm-kernel is off")))
        ((not (lispm-desktop-kernel--on-p))
         (lispm-desktop-kernel-apply t t))
        ((fboundp 'lispm-kernel-desktop-restart)
         (lispm-kernel-desktop-restart))
        (t
         (funcall (lispm-desktop-kernel--mode) -1)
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
          ((lispm-desktop-kernel-draining-p) '(draining))
          ((fboundp 'lispm-kernel-desktop-status)
           (pcase (lispm-kernel-desktop-status)
             (`(running ,process ,since) (list 'running (process-id process) since))
             (`(exited ,why ,at) (list 'exited why at))
             (`(getting ,fraction) (list 'installing fraction))
             (_ (list 'stopped nil))))
          ((lispm-desktop-kernel--getting-p) (list 'installing nil))
          (t (list 'running nil nil)))))

(defun lispm-desktop-kernel--client-native-plan-p ()
  "Return non-nil when the installed `lispm-kernel' natively supports Plan IR."
  (and (or (featurep 'lispm-kernel-plan)
           (locate-library "lispm-kernel-plan"))
       (or (not (featurep 'lispm-kernel))
           (custom-variable-p 'lispm-kernel-experimental-plan))
       t))

(defun lispm-desktop-kernel--client-plan-api-p ()
  "Return non-nil when `lispm-kernel' exposes Plan IR and Desktop start hook."
  (and (lispm-desktop-kernel--client-native-plan-p)
       (or (not (featurep 'lispm-kernel-desktop))
           (boundp 'lispm-kernel-desktop-start-function))
       t))

(defun lispm-desktop-kernel-experimental-plan-supported-p (&optional program)
  "Return non-nil when the installed `lispm-kernel' client supports Plan IR.
When PROGRAM (or `lispm-kernel-desktop-program') is a non-direct wrapper,
also require `lispm-kernel-experimental-plan-wrapper-safe'."
  (let ((target (or program (bound-and-true-p lispm-kernel-desktop-program))))
    (and (lispm-desktop-kernel--client-plan-api-p)
         (or (not (lispm-desktop-kernel--opaque-inline-launcher-p target))
             (not (featurep 'lispm-kernel))
             (bound-and-true-p lispm-kernel-experimental-plan-wrapper-safe))
         t)))

(defun lispm-desktop-kernel--env-experimental-plan-p (&optional program)
  "Return non-nil when `LISPM_KERNEL_EXPERIMENTAL_PLAN' enables Plan IR."
  (let ((cmd (or program (bound-and-true-p lispm-kernel-desktop-program)))
        (override-seen nil)
        (override-val nil)
        (stage-cwd (expand-file-name "~/")))
    (when (and (consp cmd) (lispm-desktop-kernel--env-program-p (car cmd)))
      (let* ((rest (lispm-desktop-kernel--expand-env-args (car cmd) (cdr cmd)))
             (opts-done nil)
             (done nil)
             (stage-clear nil)
             (stage-env0-files '())
             (stage-unset-plan nil)
             (stage-assign-seen nil)
             (stage-assign-val nil)
             (stage-next-cwd nil)
             (flush-stage
              (lambda ()
                ;; GNU `env' order: -i, --env0-from, -u, NAME=VAL, then -C chdir.
                (when stage-clear
                  (setq override-seen t override-val nil))
                (dolist (file (nreverse stage-env0-files))
                  (when-let* ((hit (lispm-desktop-kernel--env0-file-lookup
                                    file stage-cwd "LISPM_KERNEL_EXPERIMENTAL_PLAN"
                                    stage-clear)))
                    (setq override-seen t override-val (cdr hit))))
                (when stage-unset-plan
                  (setq override-seen t override-val nil))
                (when stage-assign-seen
                  (setq override-seen t override-val stage-assign-val))
                (when stage-next-cwd
                  (setq stage-cwd stage-next-cwd))
                (setq stage-clear nil
                      stage-env0-files nil
                      stage-unset-plan nil
                      stage-assign-seen nil
                      stage-assign-val nil
                      stage-next-cwd nil))))
        (while (and rest (not done))
          (let ((arg (pop rest)))
            (cond
             ((not (stringp arg)) (setq done t))
             ((and (not opts-done) (equal arg "--"))
              (setq opts-done t))
             ((or (equal arg "-")
                  (and (not opts-done) (member arg '("-i" "--ignore-environment"))))
              (setq stage-clear t))
             ((and (not opts-done) (member arg '("-u" "--unset")))
              (when (equal (pop rest) "LISPM_KERNEL_EXPERIMENTAL_PLAN")
                (setq stage-unset-plan t)))
             ((and (not opts-done) (equal arg "--env0-from"))
              (let ((file (pop rest)))
                (when (stringp file) (push file stage-env0-files))))
             ((and (not opts-done) (string-prefix-p "--env0-from=" arg))
              (push (substring arg (length "--env0-from=")) stage-env0-files))
             ((and (not opts-done) (member arg '("-C" "--chdir")))
              (let ((dir (pop rest)))
                (when (and (stringp dir) (> (length dir) 0) (not (file-remote-p dir)))
                  (setq stage-next-cwd
                        (lispm-desktop-kernel--resolve-local-path
                         dir (or stage-next-cwd stage-cwd))))))
             ((and (not opts-done) (string-prefix-p "--chdir=" arg))
              (let ((dir (substring arg (length "--chdir="))))
                (when (and (> (length dir) 0) (not (file-remote-p dir)))
                  (setq stage-next-cwd
                        (lispm-desktop-kernel--resolve-local-path
                         dir (or stage-next-cwd stage-cwd))))))
             ((and (not opts-done) (string-prefix-p "-C" arg) (> (length arg) 2))
              (let ((dir (substring arg 2)))
                (when (not (file-remote-p dir))
                  (setq stage-next-cwd
                        (lispm-desktop-kernel--resolve-local-path
                         dir (or stage-next-cwd stage-cwd))))))
             ((and (not opts-done)
                   (member arg '("-P" "-a" "--argv0" "-L" "-U")))
              (pop rest))
             ((and (not opts-done)
                   (member arg '("-uLISPM_KERNEL_EXPERIMENTAL_PLAN"
                                 "--unset=LISPM_KERNEL_EXPERIMENTAL_PLAN")))
              (setq stage-unset-plan t))
             ((string-prefix-p "LISPM_KERNEL_EXPERIMENTAL_PLAN=" arg)
              (setq stage-assign-seen t
                    stage-assign-val (substring arg (length "LISPM_KERNEL_EXPERIMENTAL_PLAN="))))
             ((string-match-p "=" arg) nil)
             ((and (not opts-done) (string-prefix-p "-" arg)) nil)
             ((lispm-desktop-kernel--env-program-p arg)
              (funcall flush-stage)
              (setq opts-done nil))
             (t (setq done t)))))
        (funcall flush-stage)))
    (let ((raw (if override-seen
                   override-val
                 (getenv "LISPM_KERNEL_EXPERIMENTAL_PLAN"))))
      (and (stringp raw)
           (> (length raw) 0)
           (not (member (downcase raw) '("0" "false" "no" "off")))
           t))))

(defun lispm-desktop-kernel-plan-rejection-expiry-seconds ()
  "Return seconds until a retried custom-launcher rejection expires, or nil."
  (when (and (eq (car-safe lispm-desktop-kernel--plan-rejected-program) 'custom)
             lispm-desktop-kernel--plan-rejected-retried
             (numberp lispm-desktop-kernel--plan-rejected-at))
    (let ((left (- 60.0 (- (float-time) lispm-desktop-kernel--plan-rejected-at))))
      (and (> left 0.0) left))))

(defun lispm-desktop-kernel-experimental-plan-state ()
  "Return current status of experimental Plan IR for Control Panels.
Returns `env-forced', `command-forced', `unsupported', `unsupported-program',
`pending', `unconfirmed', `restart-needed', `active', or `off'."
  (let* ((lispm-desktop-kernel--expand-env-cache (make-hash-table :test #'equal))
         (raw-pref (default-value 'lispm-desktop-kernel-experimental-plan))
         (inherit-p (eq raw-pref 'inherit))
         (env-forced (lispm-desktop-kernel--env-experimental-plan-p))
         (want (lispm-desktop-kernel-experimental-plan-effective-p))
         (native-ok (lispm-desktop-kernel--client-native-plan-p))
         (api-ok (lispm-desktop-kernel--client-plan-api-p))
         (client-ok (lispm-desktop-kernel-experimental-plan-supported-p))
         (control-ok (if inherit-p native-ok api-ok))
         (launch-ok (if inherit-p api-ok client-ok))
         (cmd-forced (lispm-desktop-kernel--command-forces-plan-p))
         (rejected (and (or want env-forced cmd-forced)
                        (or launch-ok cmd-forced env-forced)
                        (lispm-desktop-kernel--plan-rejected-p)))
         (rt (and lispm-desktop-kernel
                  (lispm-desktop-kernel--on-p)
                  (fboundp 'lispm-kernel-desktop-peek-runtime)
                  (lispm-kernel-desktop-peek-runtime)))
         (live (and rt (fboundp 'lispm-kernel-live-p) (lispm-kernel-live-p rt)))
         (hello (and live (fboundp 'lispm-kernel-runtime-hello)
                     (lispm-kernel-runtime-hello rt)))
         (rt-has-plan (lispm-desktop-kernel--hello-has-feature-p hello :experimental-plan))
         (started-at (when (and live (null hello))
                       (or (and (eq rt lispm-desktop-kernel--plan-launched-rt)
                                lispm-desktop-kernel--plan-launched-at)
                           (and (fboundp 'lispm-kernel-desktop-status)
                                (pcase (lispm-kernel-desktop-status)
                                  (`(running ,_ ,since) since)
                                  (_ nil)))))))
    (lispm-desktop-kernel--capture-unmanaged-runtime rt)
    (let ((unmanaged-override-added
           (and (not api-ok) hello (not rt-has-plan)
                (or (and env-forced
                         (not (and (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                                   lispm-desktop-kernel--plan-unmanaged-env)))
                    (and cmd-forced
                         (not (and (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                                   lispm-desktop-kernel--plan-unmanaged-cmd-flag)))
                    (and want native-ok (lispm-desktop-kernel--client-plan-value)
                         (not (and (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                                   lispm-desktop-kernel--plan-unmanaged-want)))))))
      (cond
       ((and env-forced rt-has-plan) 'env-forced)
       ((and (not want) cmd-forced rt-has-plan) 'command-forced)
       ((and live (null hello)
             (numberp started-at)
             (< (- (float-time) started-at) 10.0))
        'pending)
       ((and live (null hello)) 'unconfirmed)
       (unmanaged-override-added 'restart-needed)
       ((and (not api-ok) rt (not live) (null hello)
             (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
             (or (and cmd-forced lispm-desktop-kernel--plan-unmanaged-cmd-flag)
                 (and env-forced lispm-desktop-kernel--plan-unmanaged-env)
                 (and want lispm-desktop-kernel--plan-unmanaged-want))
             (lispm-desktop-kernel--runtime-stderr-rejects-plan-p rt))
        (if (lispm-desktop-kernel--identity-still-matches-p
             lispm-desktop-kernel--plan-unmanaged-id)
            'unsupported-program
          'restart-needed))
       ((and (not api-ok) hello (not rt-has-plan)
             (or cmd-forced env-forced)
             (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
             (or (and cmd-forced lispm-desktop-kernel--plan-unmanaged-cmd-flag)
                 (and env-forced lispm-desktop-kernel--plan-unmanaged-env)))
        (if (lispm-desktop-kernel--identity-still-matches-p
             lispm-desktop-kernel--plan-unmanaged-id)
            (if (and (not cmd-forced)
                     (lispm-desktop-kernel--opaque-inline-launcher-p
                      (bound-and-true-p lispm-kernel-desktop-program)))
                'launcher-blocked
              'unsupported-program)
          'restart-needed))
       ((and (not control-ok)
             (not (and cmd-forced rt-has-plan))
             (not (and inherit-p rt-has-plan))
             (not (and want rt-has-plan))
             (not (and (not want) rt-has-plan (not env-forced) (not cmd-forced)
                       (not (and native-ok (lispm-desktop-kernel--client-plan-value)))
                       (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                       (or lispm-desktop-kernel--plan-unmanaged-env
                           lispm-desktop-kernel--plan-unmanaged-cmd-flag)))
             (not (and (not want) hello rt-has-plan (not env-forced) (not cmd-forced)
                       (not api-ok)
                       (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                       (eq want lispm-desktop-kernel--plan-unmanaged-want)
                       (not lispm-desktop-kernel--plan-unmanaged-env)
                       (not lispm-desktop-kernel--plan-unmanaged-cmd-flag)
                       (lispm-desktop-kernel--identity-still-matches-p
                        lispm-desktop-kernel--plan-unmanaged-id)))
             (not (and native-ok rt-has-plan
                       (eq (and want t)
                           (and (lispm-desktop-kernel--client-plan-value) t))))
             (or want (and (not inherit-p) env-forced) rt-has-plan (lispm-desktop-kernel--client-plan-value)))
        'unsupported)
       ((and want (not inherit-p) (not client-ok)
             (not rejected)
             (not (and want rt-has-plan)))
        'unsupported)
     ((and want hello (not rt-has-plan) (not api-ok)
           (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
           (eq want lispm-desktop-kernel--plan-unmanaged-want)
           (eq env-forced lispm-desktop-kernel--plan-unmanaged-env)
           (eq cmd-forced lispm-desktop-kernel--plan-unmanaged-cmd-flag)
           (lispm-desktop-kernel--identity-still-matches-p
            lispm-desktop-kernel--plan-unmanaged-id))
      (if native-ok
          (if (and (not cmd-forced)
                   (lispm-desktop-kernel--opaque-inline-launcher-p
                    (bound-and-true-p lispm-kernel-desktop-program)))
              'launcher-blocked
            'unsupported-program)
        'unsupported))
     ((and (or want env-forced cmd-forced) rejected (not rt-has-plan))
      (if lispm-desktop-kernel--plan-rejected-launcher-p
          'launcher-blocked
        'unsupported-program))
     ((and env-forced hello (not rt-has-plan))
      (if (or (and (eq rt lispm-desktop-kernel--plan-launched-rt)
                   lispm-desktop-kernel--plan-launched-env
                   (lispm-desktop-kernel--identity-still-matches-p
                    lispm-desktop-kernel--plan-launched-id))
              (and (not api-ok)
                   (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                   lispm-desktop-kernel--plan-unmanaged-env
                   (lispm-desktop-kernel--identity-still-matches-p
                    lispm-desktop-kernel--plan-unmanaged-id)))
          (if (and (not cmd-forced)
                   (lispm-desktop-kernel--opaque-inline-launcher-p
                    (bound-and-true-p lispm-kernel-desktop-program)))
              'launcher-blocked
            'unsupported-program)
        'restart-needed))
     (env-forced 'env-forced)
     ((and (or want cmd-forced) hello (not rt-has-plan)
           (or (and (eq rt lispm-desktop-kernel--plan-launched-rt)
                    lispm-desktop-kernel--plan-launched-cmd-flag
                    (lispm-desktop-kernel--identity-still-matches-p
                     lispm-desktop-kernel--plan-launched-id))
               (and (not api-ok)
                    (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                    lispm-desktop-kernel--plan-unmanaged-cmd-flag
                    (lispm-desktop-kernel--identity-still-matches-p
                     lispm-desktop-kernel--plan-unmanaged-id))))
      'unsupported-program)
     ((and want hello (not rt-has-plan)
           (eq rt lispm-desktop-kernel--plan-launched-rt)
           lispm-desktop-kernel--plan-launched-inline
           (lispm-desktop-kernel--identity-still-matches-p
            lispm-desktop-kernel--plan-launched-id))
      (if (lispm-desktop-kernel--opaque-inline-launcher-p
           (bound-and-true-p lispm-kernel-desktop-program))
          'launcher-blocked
        'unsupported-program))
     ((and (not want) cmd-forced (or (and (null rt) (null hello)) rt-has-plan)) 'command-forced)
     ((and (not want) hello rt-has-plan
           (or (and (not api-ok)
                    (eq rt lispm-desktop-kernel--plan-unmanaged-rt)
                    (eq want lispm-desktop-kernel--plan-unmanaged-want)
                    (not lispm-desktop-kernel--plan-unmanaged-env)
                    (not lispm-desktop-kernel--plan-unmanaged-cmd-flag)
                    (lispm-desktop-kernel--identity-still-matches-p
                     lispm-desktop-kernel--plan-unmanaged-id))
               (and (eq rt lispm-desktop-kernel--plan-launched-rt)
                    (not lispm-desktop-kernel--plan-launched-flag)
                    (not lispm-desktop-kernel--plan-launched-env)
                    (not lispm-desktop-kernel--plan-launched-inline)
                    (lispm-desktop-kernel--identity-still-matches-p
                     lispm-desktop-kernel--plan-launched-id))))
      'launcher-forced)
     ((and hello (not (eq (and (or want cmd-forced) t) rt-has-plan))) 'restart-needed)
     (rt-has-plan 'active)
     (t 'off)))))

(defun lispm-desktop-kernel--plan-pref-changed (symbol _value operation _where)
  "Refresh the Kernel control panel when Plan IR preferences change globally."
  (when (eq operation 'set)
    (when (and (eq symbol 'lispm-kernel-desktop-program)
               (hash-table-p lispm-desktop-kernel--env0-cache))
      (clrhash lispm-desktop-kernel--env0-cache))
    (lispm-desktop-kernel--schedule-settings-refresh)))

(add-variable-watcher 'lispm-desktop-kernel-experimental-plan
                      #'lispm-desktop-kernel--plan-pref-changed)
(add-variable-watcher 'lispm-kernel-experimental-plan
                      #'lispm-desktop-kernel--plan-pref-changed)
(add-variable-watcher 'lispm-kernel-desktop-program
                      #'lispm-desktop-kernel--plan-pref-changed)

(defun lispm-desktop-kernel--changed (_symbol value operation _where)
  "Apply VALUE, set to `lispm-desktop-kernel' by OPERATION.
This watches the variable once LispM is set up; binding it does nothing."
  (when (eq operation 'set)
    (lispm-desktop-kernel-apply value)))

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
  (add-variable-watcher 'lispm-desktop-kernel #'lispm-desktop-kernel--changed))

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
