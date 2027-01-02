;;; lispm-desktop-test-kernel.el --- Kernel tests  -*- lexical-binding: t; -*-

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

;; Loaded by lispm-desktop-test.el after the shared fixtures.

;;; Code:

(defvar lispm-kernel-sessions-mode)
(defvar lispm-kernel-package-mode)
(defvar lispm-kernel-exec-mode)
(defvar lispm-kernel-scheduler)
(defvar lispm-kernel-slice-seconds)

(ert-deftest lispm-desktop-test-kernel ()
  "lispm-kernel is on by default, and not even loaded while
`lispm-desktop-kernel' is nil; set, its Lisp is got and its modes turned
on, the sessions' and package.el's downloads', the latter where the
kernel's Lisp has it, at setup or as soon as the option is set, and off
again when it is set to nil.  Asked for, what it lacks, its Lisp or its
program, the Installer gets, and it is turned on once that is done,
unless it was turned off meanwhile; on by default, that is got quietly.
A batch Emacs gets the Lisp only, and what goes wrong is said, in the
echo area only when the kernel was asked for, and leaves the desktop as
it was."
  (should (eq (eval (car (get 'lispm-desktop-kernel 'standard-value)) t) t))
  (let ((lispm-desktop-kernel nil)
        (lispm-kernel-sessions-mode nil)
        (lispm-kernel-package-mode nil)
        (lispm-kernel-exec-mode nil)
        (provided (featurep 'lispm-kernel-desktop))
        (provided-package (featurep 'lispm-kernel-package))
        (provided-exec (featurep 'lispm-kernel-exec))
        (saved (get 'lispm-desktop-kernel 'saved-value))
        (customized (get 'lispm-desktop-kernel 'customized-value))
        (noninteractive nil)
        (inhibit-message nil)
        (present t)
        (getting nil)
        (installs nil)
        (ensured 0)
        (failure nil)
        (messages nil))
    ;; The kernel's Lisp, as `require' finds it once it is got.
    (provide 'lispm-kernel-desktop)
    (provide 'lispm-kernel-package)
    (provide 'lispm-kernel-exec)
    (put 'lispm-desktop-kernel 'saved-value nil)
    (put 'lispm-desktop-kernel 'customized-value nil)
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-deps-present-p)
                   (lambda (feature) (should (eq feature 'lispm-kernel)) present))
                  ((symbol-function 'lispm-desktop-deps-ensure)
                   (lambda (feature)
                     (should (eq feature 'lispm-kernel))
                     (when failure (error "%s" failure))
                     (setq ensured (1+ ensured))))
                  ((symbol-function 'lispm-desktop-kernel--getting-p) (lambda () getting))
                  ((symbol-function 'lispm-desktop-needs-install)
                   (lambda (needs who then) (push (list needs who then) installs)))
                  ((symbol-function 'lispm-kernel-sessions-mode)
                   (lambda (&optional arg)
                     (setq lispm-kernel-sessions-mode (> (prefix-numeric-value arg) 0))))
                  ((symbol-function 'lispm-kernel-package-mode)
                   (lambda (&optional arg)
                     (setq lispm-kernel-package-mode (> (prefix-numeric-value arg) 0))))
                  ((symbol-function 'lispm-kernel-exec-mode)
                   (lambda (&optional arg)
                     (setq lispm-kernel-exec-mode (> (prefix-numeric-value arg) 0))))
                  ;; Each message, and whether it stays out of the echo area.
                  ((symbol-function 'message)
                   (lambda (format &rest args)
                     (push (cons (apply #'format format args) inhibit-message) messages))))
          (lispm-desktop-setup-kernel)
          (should (= ensured 0))
          (should-not lispm-kernel-sessions-mode)
          (setq lispm-desktop-kernel t)
          (should (= ensured 1))
          (should lispm-kernel-sessions-mode)
          (should lispm-kernel-package-mode)
          (should lispm-kernel-exec-mode)
          (setq lispm-desktop-kernel nil)
          (should-not lispm-kernel-sessions-mode)
          (should-not lispm-kernel-package-mode)
          (should-not lispm-kernel-exec-mode)
          (let ((noninteractive t))
            (lispm-desktop-kernel-apply t))
          (should (= ensured 2))
          (should-not lispm-kernel-sessions-mode)
          (should-not lispm-kernel-package-mode)
          ;; Offline, at the start that would install it: on by default,
          ;; it says so in *Messages* alone; asked for, in the echo area too.
          (setq failure "offline")
          (lispm-desktop-kernel-apply t)
          (should (string-match-p "offline" (caar messages)))
          (should (cdar messages))
          (should-not lispm-kernel-sessions-mode)
          (put 'lispm-desktop-kernel 'customized-value '(t))
          (lispm-desktop-kernel-apply t)
          (should (string-match-p "offline" (caar messages)))
          (should-not (cdar messages))
          (put 'lispm-desktop-kernel 'customized-value nil)
          (should-not lispm-kernel-package-mode)
          (setq failure nil)
          (let ((lispm-desktop-kernel t))
            (lispm-desktop-setup-kernel)
            (should (= ensured 3))
            (should lispm-kernel-sessions-mode)
            (should lispm-kernel-package-mode))
          ;; A kernel's Lisp from before package.el's downloads.
          (lispm-desktop-kernel-apply nil)
          (setq features (delq 'lispm-kernel-package features))
          (let ((load-path nil))
            (lispm-desktop-kernel-apply t))
          (should lispm-kernel-sessions-mode)
          (should-not lispm-kernel-package-mode)
          (provide 'lispm-kernel-package)
          (lispm-desktop-kernel-apply nil)
          (should-not installs)
          ;; Asked for, its Lisp missing: the Installer gets it, then it is on.
          (put 'lispm-desktop-kernel 'customized-value '(t))
          (setq lispm-desktop-kernel nil present nil)
          (setq lispm-desktop-kernel t)
          (should-not lispm-kernel-sessions-mode)
          (pcase-let ((`((,need) ,who ,then) (car installs)))
            (should (equal (lispm-desktop-needs-name need) "lispm-kernel"))
            (should (eq (lispm-desktop-needs-get need :install) #'lispm-desktop-kernel--install))
            (should (eq (lispm-desktop-needs-get need :present) #'lispm-desktop-kernel-installed-p))
            (should (equal who "LispM"))
            (setq present t)
            (funcall then t)
            (should lispm-kernel-sessions-mode)
            (should lispm-kernel-package-mode))
          ;; Turned off while the Installer got it, it stays off.
          (setq lispm-desktop-kernel nil present nil)
          (setq lispm-desktop-kernel t)
          (setq lispm-desktop-kernel nil)
          (setq present t)
          (funcall (nth 2 (car installs)) t)
          (should-not lispm-kernel-sessions-mode)
          (should (= (length installs) 2))
          ;; Its program downloading, it is on, and the Installer shows how
          ;; far the download is.
          (setq getting t)
          (setq lispm-desktop-kernel t)
          (should lispm-kernel-sessions-mode)
          (should (= (length installs) 3))
          ;; On by default, all that is got quietly.
          (put 'lispm-desktop-kernel 'customized-value nil)
          (setq lispm-desktop-kernel nil)
          (setq lispm-desktop-kernel t)
          (should lispm-kernel-sessions-mode)
          (setq getting nil present nil lispm-desktop-kernel nil)
          (setq lispm-desktop-kernel t)
          (should lispm-kernel-sessions-mode)
          (should (= (length installs) 3))
          (setq lispm-desktop-kernel nil))
      (remove-variable-watcher 'lispm-desktop-kernel #'lispm-desktop-kernel--changed)
      (put 'lispm-desktop-kernel 'saved-value saved)
      (put 'lispm-desktop-kernel 'customized-value customized)
      (unless provided
        (setq features (delq 'lispm-kernel-desktop features)))
      (if provided-package
          (provide 'lispm-kernel-package)
        (setq features (delq 'lispm-kernel-package features)))
      (unless provided-exec
        (setq features (delq 'lispm-kernel-exec features))))))

(defvar lispm-kernel-program-progress-functions)
(defvar lispm-kernel-program-obtained-functions)
(defvar lispm-kernel-program-problem)
(defvar lispm-kernel-program-progress)

(ert-deftest lispm-desktop-test-kernel-install ()
  "The Installer gets lispm-kernel's Lisp, then its program: it says how far
the download is, ends once the program is there, or why it is not, and
stops the download when stopped."
  (let ((provided (featurep 'lispm-kernel-desktop))
        (lispm-kernel-program-progress-functions nil)
        (lispm-kernel-program-obtained-functions nil)
        (lispm-kernel-program-problem nil)
        (lispm-kernel-program-progress nil)
        (lispm-kernel-program-source 'download)
        (present nil)
        (program nil)
        (obtain 'pending)
        (reports nil)
        (ended nil)
        (stopped 0))
    (provide 'lispm-kernel-desktop)
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-deps-present-p) (lambda (_) present))
                  ((symbol-function 'lispm-desktop-deps-ensure) (lambda (_) (setq present t)))
                  ((symbol-function 'redisplay) #'ignore)
                  ((symbol-function 'lispm-kernel-program-file) (lambda () program))
                  ((symbol-function 'lispm-kernel-program-obtain) (lambda () obtain))
                  ((symbol-function 'lispm-kernel-program-stop) (lambda () (cl-incf stopped))))
          (let* ((report (lambda (note &optional fraction) (push (list note fraction) reports)))
                 (done (lambda (&optional error) (push (list error) ended)))
                 (stop (lispm-desktop-kernel--install report done)))
            (should (equal (nreverse reports) '(("Getting its Lisp…" nil) ("Downloading its program…" nil))))
            (should present)
            (setq reports nil)
            (run-hook-with-args 'lispm-kernel-program-progress-functions 0.25)
            (should (equal reports '(("Downloading its program…" 0.25))))
            (should-not ended)
            (setq program "/kernel")
            (run-hook-with-args 'lispm-kernel-program-obtained-functions t)
            (should (equal ended '((nil))))
            (should-not lispm-kernel-program-progress-functions)
            (should-not lispm-kernel-program-obtained-functions)
            (should (functionp stop))
            ;; There: nothing to get.
            (setq ended nil)
            (should-not (lispm-desktop-kernel--install report done))
            (should (equal ended '((nil))))
            (should (lispm-desktop-kernel-installed-p))
            ;; Not to be had, it says why.
            (setq program nil ended nil lispm-kernel-program-problem "none is published for this computer")
            (setq stop (lispm-desktop-kernel--install report done))
            (run-hook-with-args 'lispm-kernel-program-obtained-functions nil)
            (should (equal ended '(("none is published for this computer"))))
            (setq obtain nil ended nil)
            (lispm-desktop-kernel--install report done)
            (should (equal ended '(("none is published for this computer"))))
            ;; Stopped, the download is.
            (setq obtain 'pending ended nil)
            (funcall (lispm-desktop-kernel--install report done))
            (should (= stopped 1))
            (should-not lispm-kernel-program-obtained-functions)
            (should-not ended)))
      (unless provided
        (setq features (delq 'lispm-kernel-desktop features))))))

(ert-deftest lispm-desktop-test-kernel-status ()
  "How lispm-kernel stands: off, being got, running, exited or stopped."
  (let ((lispm-desktop-kernel nil)
        (lispm-kernel-sessions-mode nil)
        (lispm-kernel-program-problem nil)
        (lispm-desktop-needs--jobs nil)
        (status nil))
    (cl-letf (((symbol-function 'lispm-kernel-desktop-status) (lambda () status))
              ((symbol-function 'lispm-desktop-kernel--getting-p) #'ignore))
      (should (equal (lispm-desktop-kernel-status) '(off)))
      (setq lispm-desktop-kernel t)
      (setq lispm-kernel-program-problem "none is published for this computer")
      (should (equal (lispm-desktop-kernel-status) '(stopped "none is published for this computer")))
      (setq lispm-desktop-needs--jobs
            (list (lispm-desktop-needs--make-job :need (lispm-desktop-kernel-need) :who "LispM"
                                                 :state 'installing :fraction 0.5)))
      (should (equal (lispm-desktop-kernel-status) '(installing 0.5)))
      (setq lispm-desktop-needs--jobs nil
            lispm-kernel-sessions-mode t)
      (let ((process (make-process :name "lispm-test-kernel" :command '("sleep" "5") :noquery t)))
        (unwind-protect
            (progn
              (setq status (list 'running process 100.0))
              (should (equal (lispm-desktop-kernel-status) (list 'running (process-id process) 100.0))))
          (delete-process process)))
      (setq status '(exited "the kernel exited" 200.0))
      (should (equal (lispm-desktop-kernel-status) '(exited "the kernel exited" 200.0)))
      (setq status '(getting nil))
      (should (equal (lispm-desktop-kernel-status) '(installing nil))))))

(ert-deftest lispm-desktop-test-kernel-mode-of-older-kernels ()
  "The kernel's mode reading the agents' sessions is the one its Lisp has:
`lispm-kernel-sessions-mode', or before lispm-kernel 0.4.0
`lispm-kernel-desktop-mode'."
  (cl-letf (((symbol-function 'lispm-kernel-sessions-mode) #'ignore))
    (should (eq (lispm-desktop-kernel--mode) 'lispm-kernel-sessions-mode)))
  (cl-letf (((symbol-function 'lispm-kernel-sessions-mode) nil))
    (should (eq (lispm-desktop-kernel--mode) 'lispm-kernel-desktop-mode))))

(ert-deftest lispm-desktop-test-kernel-frame-clock ()
  "On, the kernel's messages are taken in on the frame clock, after the
terminals: a kernel asks the clock for a frame, and is given what is left
of it, again while messages are left; off, they go to timers again.  A
kernel's Lisp that does so itself is left to."
  (let ((lispm-kernel-scheduler nil)
        (lispm-kernel-slice-seconds 0.003)
        (lispm-desktop-kernel--waiting nil)
        (lispm-desktop-frame--clients nil)
        (lispm-desktop-frame--due nil)
        (lispm-desktop-frame--timer nil)
        (dispatched nil)
        (left 1))
    (cl-letf (((symbol-function 'lispm-kernel-dispatch)
               (lambda (runtime)
                 (push (cons runtime lispm-kernel-slice-seconds) dispatched)
                 (when (> left 0)
                   (setq left (1- left))
                   (funcall lispm-kernel-scheduler runtime)))))
      (unwind-protect
          (progn
            (lispm-desktop-kernel--clock-on)
            (should (eq lispm-kernel-scheduler #'lispm-desktop-kernel--schedule))
            (should (equal (assq 'lispm-kernel lispm-desktop-frame--clients)
                           (list 'lispm-kernel #'lispm-desktop-kernel--frame
                                 lispm-desktop-kernel-clock-depth)))
            ;; A kernel with messages asks for a frame; no timer of its own.
            (should (funcall lispm-kernel-scheduler 'kernel))
            (should (memq 'lispm-kernel lispm-desktop-frame--due))
            ;; Given what is left of a frame; messages left ask again.
            (should (lispm-desktop-kernel--frame (+ (float-time) 0.005)))
            (should (< 0.004 (cdar dispatched) 0.0051))
            (should-not (lispm-desktop-kernel--frame (+ (float-time) 0.005)))
            (should (equal (mapcar #'car dispatched) '(kernel kernel)))
            ;; Off: those waiting are taken in, and timers take the rest.
            (funcall lispm-kernel-scheduler 'kernel)
            (lispm-desktop-kernel--clock-off)
            (should-not lispm-kernel-scheduler)
            (should-not (assq 'lispm-kernel lispm-desktop-frame--clients))
            (should (= (length dispatched) 3))
            (should-not lispm-desktop-kernel--waiting)
            ;; A kernel's Lisp of before 0.4.0 takes them in itself.
            (provide 'lispm-kernel-broker)
            (lispm-desktop-kernel--clock-on)
            (should-not lispm-kernel-scheduler)
            (should-not (assq 'lispm-kernel lispm-desktop-frame--clients)))
        (setq features (delq 'lispm-kernel-broker features))
        (when lispm-desktop-frame--timer
          (cancel-timer lispm-desktop-frame--timer))))))

(declare-function custom-variable-save "cus-edit" (widget))

(ert-deftest lispm-desktop-test-kernel-custom-toggle ()
  "In Custom, toggling `lispm-desktop-kernel' applies and saves it at once,
as a check box does, without waiting for Apply."
  (let ((lispm-desktop-kernel nil)
        (saved nil))
    (save-window-excursion
      (customize-variable 'lispm-desktop-kernel)
      (unwind-protect
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_time _repeat function &rest arguments) (apply function arguments)))
                    ((symbol-function 'custom-variable-save)
                     (lambda (widget) (push (widget-get widget :value) saved))))
            (goto-char (point-min))
            (search-forward "[Toggle]")
            (widget-apply-action (widget-at (- (point) 2)))
            (should (equal saved '(lispm-desktop-kernel))))
        (kill-buffer)))))

(ert-deftest lispm-desktop-test-kernel-read-size ()
  "Cap the managed pipe at 64 KiB while respecting a smaller read size."
  (let ((lispm-desktop-kernel--plan-launched-rt nil)
        (lispm-desktop-kernel--plan-launched-want nil)
        (lispm-desktop-kernel--plan-launched-env nil)
        (lispm-desktop-kernel--plan-launched-fallback nil)
        (lispm-desktop-kernel--plan-launched-at nil))
    (dolist (size '(4096 65536 1048576))
      (let ((read-process-output-max size) observed)
        (lispm-desktop-kernel--around-start-runtime
         (lambda (_) (setq observed read-process-output-max) nil) "kernel")
        (should (= observed (min size 65536)))
        (should (= read-process-output-max size))))))

(ert-deftest lispm-desktop-test-kernel-experimental-plan-launch-and-recovery ()
  "Experimental Plan IR respects inherit/nil/t, binds launch preference,
reconciles state from handshake, falls back on env-injection errors,
drains pending responses before exit refresh, and clears state on stop."
  (let* ((lispm-desktop-kernel t)
         (orig-featurep (symbol-function 'featurep))
         (lispm-desktop-kernel--plan-launched-rt nil)
         (lispm-desktop-kernel--plan-launched-want nil)
         (lispm-desktop-kernel--plan-launched-env nil)
         (lispm-desktop-kernel--plan-launched-fallback nil)
         (lispm-desktop-kernel--plan-launched-at nil)
         (lispm-desktop-kernel--plan-observed-rt nil)
         (lispm-desktop-kernel--plan-observed-state nil)
         (lispm-desktop-kernel--plan-observed-want nil)
         (lispm-desktop-kernel--plan-observed-env nil)
         (cur-rt nil)
         (rt-live nil)
         (rt-exited nil)
         (rt-pending nil)
         (rt-hello nil)
         (hook-ok t)
         (api-ok t)
         (refreshes 0)
         (seen-flags '()))
    (unless (get 'lispm-kernel-state-error 'error-conditions)
      (define-error 'lispm-kernel-state-error "Kernel state error"))
    (dlet ((lispm-desktop-kernel-experimental-plan 'inherit)
           (lispm-kernel-experimental-plan t))
      (let ((process-environment
             (cl-remove-if (lambda (e) (string-prefix-p "LISPM_KERNEL_EXPERIMENTAL_PLAN=" e))
                           (copy-sequence process-environment))))
        (cl-letf (((symbol-function 'lispm-desktop-kernel--on-p) (lambda () t))
                  ((symbol-function 'lispm-desktop-kernel--schedule-settings-refresh)
                   (lambda () (setq refreshes (1+ refreshes))))
                  ((symbol-function 'lispm-desktop-kernel--client-start-hook-p) (lambda () hook-ok))
                  ((symbol-function 'lispm-desktop-kernel--client-plan-api-p) (lambda () api-ok))
                  ((symbol-function 'lispm-desktop-kernel--client-native-plan-p) (lambda () t))
                  ((symbol-function 'featurep)
                   (lambda (feature &optional subfeature)
                     (or (eq feature 'lispm-kernel)
                         (funcall orig-featurep feature subfeature))))
                  ((symbol-function 'lispm-kernel-desktop-peek-runtime) (lambda () cur-rt))
                  ((symbol-function 'lispm-kernel-runtime-p) (lambda (x) (eq x cur-rt)))
                  ((symbol-function 'lispm-kernel-live-p) (lambda (_rt) rt-live))
                  ((symbol-function 'lispm-kernel-pending-p) (lambda (_rt) rt-pending))
                  ((symbol-function 'lispm-kernel-runtime-exited) (lambda (_rt) rt-exited))
                  ((symbol-function 'lispm-kernel-runtime-hello) (lambda (_rt) rt-hello)))
          ;; 1. inherit follows client value; explicit nil/t override it.
          (should (eq (lispm-desktop-kernel-experimental-plan-effective-p) t))
          (setq lispm-desktop-kernel-experimental-plan nil)
          (should-not (lispm-desktop-kernel-experimental-plan-effective-p))
          (setq lispm-desktop-kernel-experimental-plan t)
          (should (eq (lispm-desktop-kernel-experimental-plan-effective-p) t))
          ;; 2. Pending before handshake, active once hello advertises :experimental-plan.
          (setq cur-rt (list 'rt-1) rt-live t rt-exited nil rt-pending nil rt-hello nil refreshes 0)
          (lispm-desktop-kernel--around-start-runtime
           (lambda (_p) (push lispm-kernel-experimental-plan seen-flags) cur-rt)
           "lispm-kernel")
          (should (equal (car seen-flags) t))
          (should (= refreshes 1))
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'pending))
          (setq rt-hello '(:features (:experimental-plan)))
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'active))
          ;; Toggling preference off while running reports restart-needed.
          (setq lispm-desktop-kernel-experimental-plan nil)
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'restart-needed))
          ;; Older client without launch hook sees launcher-forced for explicit override,
          ;; but restart-needed when inheriting a native client default.
          (setq hook-ok nil api-ok nil)
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'launcher-forced))
          (let ((lispm-kernel-experimental-plan nil))
            (setq lispm-desktop-kernel-experimental-plan 'inherit)
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'restart-needed)))
          (setq hook-ok t api-ok t lispm-desktop-kernel-experimental-plan t)
          ;; 3. Handshake without :experimental-plan after requesting it -> not-activated.
          (setq cur-rt (list 'rt-2) rt-live t rt-exited nil rt-hello '(:features ()))
          (lispm-desktop-kernel--around-start-runtime
           (lambda (_p) (push lispm-kernel-experimental-plan seen-flags) cur-rt)
           "lispm-kernel")
          (should (equal (car seen-flags) t))
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'not-activated))
          ;; 4. Env-forced at launch -> env var removed while running -> restart-needed;
          ;; failed ambient opt-in + new Desktop opt-in -> restart-needed;
          ;; and env var added after unflagged launch -> restart-needed.
          (setq lispm-desktop-kernel-experimental-plan nil
                cur-rt (list 'rt-env) rt-live t rt-exited nil
                rt-hello '(:features (:experimental-plan)))
          (let ((process-environment (cons "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" process-environment)))
            (lispm-desktop-kernel--around-start-runtime (lambda (_p) cur-rt) "lispm-kernel")
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'env-forced)))
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'restart-needed))
          (setq cur-rt (list 'rt-env-fail) rt-hello '(:features ()))
          (let ((process-environment (cons "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" process-environment)))
            (lispm-desktop-kernel--around-start-runtime (lambda (_p) cur-rt) "lispm-kernel")
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'not-activated))
            (setq lispm-desktop-kernel-experimental-plan t)
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'restart-needed)))
          (setq lispm-desktop-kernel-experimental-plan nil
                cur-rt (list 'rt-env-add) rt-hello '(:features ()))
          (lispm-desktop-kernel--around-start-runtime (lambda (_p) cur-rt) "lispm-kernel")
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'off))
          (let ((process-environment (cons "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" process-environment)))
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'restart-needed)))
          ;; Turning off a managed opt-in while env is also set prompts restart first.
          (setq lispm-desktop-kernel-experimental-plan t
                cur-rt (list 'rt-env-managed) rt-hello '(:features (:experimental-plan)))
          (let ((process-environment (cons "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" process-environment)))
            (lispm-desktop-kernel--around-start-runtime (lambda (_p) cur-rt) "lispm-kernel")
            (setq lispm-desktop-kernel-experimental-plan nil)
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'restart-needed)))
          ;; Unmanaged client without start hook distinguishes post-launch env opt-in
          ;; (restart-needed) from an already-present failed ambient opt-in (not-activated).
          (setq lispm-desktop-kernel-experimental-plan nil
                hook-ok nil api-ok nil
                cur-rt (list 'rt-unmanaged-post) rt-hello '(:features ()))
          (should (eq (lispm-desktop-kernel-experimental-plan-state) 'off))
          (let ((process-environment (cons "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" process-environment)))
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'restart-needed)))
          (setq cur-rt (list 'rt-unmanaged) rt-hello '(:features ()))
          (let ((process-environment (cons "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" process-environment)))
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'not-activated)))
          (setq hook-ok t api-ok t lispm-desktop-kernel-experimental-plan t)
          ;; 5. Sync env-injection error falls back and reports launcher-blocked;
          ;; unrelated state errors still propagate.
          (let ((attempts 0))
            (setq cur-rt (list 'rt-3) rt-live t rt-exited nil rt-hello '(:features ()))
            (lispm-desktop-kernel--around-start-runtime
             (lambda (_p)
               (setq attempts (1+ attempts))
               (if lispm-kernel-experimental-plan
                   (signal 'lispm-kernel-state-error
                           (list "Cannot inject LISPM_KERNEL_EXPERIMENTAL_PLAN into env -i command: x"))
                 cur-rt))
             (list "env" "-i" "lispm-kernel"))
            (should (= attempts 2))
            (should (eq lispm-desktop-kernel--plan-launched-fallback 'launcher-blocked))
            (should (eq (lispm-desktop-kernel-experimental-plan-state) 'launcher-blocked))
            (should-error
             (lispm-desktop-kernel--around-start-runtime
              (lambda (_p)
                (signal 'lispm-kernel-state-error
                        (list "No kernel program to run: (env LISPM_KERNEL_EXPERIMENTAL_PLAN=1)")))
              (list "env" "FOO=1" "lispm-kernel"))
             :type 'lispm-kernel-state-error))
          ;; 6. Exit transition waits until pending responses drain before refreshing.
          (setq refreshes 0 rt-live nil rt-exited t rt-pending t)
          (should (lispm-desktop-kernel--draining-p cur-rt))
          (lispm-desktop-kernel--note-runtime-transition cur-rt)
          (should (= refreshes 0))
          (setq rt-pending nil)
          (lispm-desktop-kernel--note-runtime-transition cur-rt)
          (should (= refreshes 1))
          ;; 7. Stop hook clears transient launch state.
          (lispm-desktop-kernel--on-stop)
          (should-not lispm-desktop-kernel--plan-launched-rt)
          (should-not lispm-desktop-kernel--plan-launched-env)
          (should-not lispm-desktop-kernel--plan-launched-fallback))))))

(ert-deftest lispm-desktop-test-directory ()
  "`lispm-desktop-directory' is the checkout, holding the agents' icons."
  (should (file-exists-p (expand-file-name "lisp/lispm-desktop.el" lispm-desktop-directory)))
  (should (file-directory-p lispm-desktop-agent-icon-directory)))


(provide 'lispm-desktop-test-kernel)
;;; lispm-desktop-test-kernel.el ends here
