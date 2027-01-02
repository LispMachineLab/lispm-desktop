;;; lispm-desktop-kernel-plan.el --- Plan for Kernel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-kernel.el.

;;; Code:

(require 'cl-lib)
(require 'lispm-desktop-core)

(defvar lispm-kernel-desktop-start-function)
(defvar lispm-kernel-desktop-start-hook)
(defvar lispm-kernel-desktop-stop-hook)
(defvar lispm-kernel-experimental-plan)
(defvar lispm-kernel-experimental-plan-wrapper-safe)
(defvar lispm-desktop-kernel)
(defvar lispm-desktop-kernel-experimental-plan)
(defvar lispm-desktop-kernel--plan-launched-rt)
(defvar lispm-desktop-kernel--plan-launched-want)
(defvar lispm-desktop-kernel--plan-launched-env)
(defvar lispm-desktop-kernel--plan-launched-fallback)
(defvar lispm-desktop-kernel--plan-launched-at)
(defvar lispm-desktop-kernel--plan-observed-rt)
(defvar lispm-desktop-kernel--plan-observed-state)
(defvar lispm-desktop-kernel--plan-observed-want)
(defvar lispm-desktop-kernel--plan-observed-env)
(defvar lispm-desktop-kernel--plan-last-env)
(defvar lispm-desktop-kernel--plan-env-timer)
(declare-function lispm-desktop-kernel--schedule-settings-refresh "lispm-desktop-kernel" ())
(declare-function lispm-desktop-kernel--hello-has-feature-p "lispm-desktop-kernel" (hello feature))
(declare-function lispm-desktop-kernel--record-observed-rt "lispm-desktop-kernel" (runtime))
(declare-function lispm-desktop-kernel--on-p "lispm-desktop-kernel" ())
(declare-function lispm-kernel-live-p "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-hello "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-p "ext:lispm-kernel" (object))
(declare-function lispm-kernel-desktop-status "ext:lispm-kernel-desktop" ())
(declare-function lispm-kernel-desktop-peek-runtime "ext:lispm-kernel-desktop" ())

;;;; Experimental Plan IR control

(defun lispm-desktop-kernel--client-plan-value ()
  "Return the effective boolean default of `lispm-kernel-experimental-plan'."
  (cond
   ((boundp 'lispm-kernel-experimental-plan)
    (and (default-value 'lispm-kernel-experimental-plan) t))
   (t
    (let ((sv (get 'lispm-kernel-experimental-plan 'saved-value)))
      (and (consp sv) (eq (car sv) t))))))

(defun lispm-desktop-kernel-experimental-plan-effective-p ()
  "Return the effective global experimental Plan IR boolean preference."
  (let ((val (default-value 'lispm-desktop-kernel-experimental-plan)))
    (if (eq val 'inherit)
        (lispm-desktop-kernel--client-plan-value)
      (and val t))))

(defun lispm-desktop-kernel--client-native-plan-p ()
  "Return non-nil when the installed `lispm-kernel' natively supports Plan IR."
  (if (featurep 'lispm-kernel)
      (and (custom-variable-p 'lispm-kernel-experimental-plan) t)
    (and (or (featurep 'lispm-kernel-plan)
             (let ((local-lp (cl-remove-if-not
                              (lambda (d) (and (stringp d) (not (file-remote-p d))))
                              load-path)))
               (and local-lp
                    (locate-library "lispm-kernel-plan" nil local-lp))))
         t)))

(defun lispm-desktop-kernel--client-start-hook-p ()
  "Return non-nil when `lispm-kernel' exposes Plan IR and Desktop start hook."
  (and (lispm-desktop-kernel--client-native-plan-p)
       (or (not (featurep 'lispm-kernel-desktop))
           (boundp 'lispm-kernel-desktop-start-function))
       t))

(defun lispm-desktop-kernel--client-plan-api-p ()
  "Return non-nil when `lispm-kernel' exposes safe Plan IR opt-in via start hook."
  (and (lispm-desktop-kernel--client-start-hook-p)
       (or (not (featurep 'lispm-kernel))
           (bound-and-true-p lispm-kernel-experimental-plan-wrapper-safe))
       t))

(defun lispm-desktop-kernel--env-plan-p (&optional env)
  "Return non-nil when `LISPM_KERNEL_EXPERIMENTAL_PLAN' in ENV enables Plan IR.
ENV defaults to `process-environment'."
  (let ((raw (getenv-internal "LISPM_KERNEL_EXPERIMENTAL_PLAN"
                              (or env process-environment))))
    (and (stringp raw)
         (> (length raw) 0)
         (not (member (downcase raw) '("0" "false" "no" "off")))
         t)))

(defun lispm-desktop-kernel--plan-injection-error-p (err)
  "Return non-nil when ERR is a Plan IR env-injection failure from the client."
  (and (consp err)
       (eq (car err) 'lispm-kernel-state-error)
       (let ((msg (cadr err)))
         (and (stringp msg)
              (string-prefix-p "Cannot inject LISPM_KERNEL_EXPERIMENTAL_PLAN " msg)))))

(defun lispm-desktop-kernel--around-start-runtime (orig program)
  "Call ORIG on PROGRAM with the managed kernel's read size and Plan IR flag."
  ;; Emacs saves this limit when creating the pipe and allocates that
  ;; much scratch space per read, even for a few short kernel messages.
  ;; The filter already joins partial lines.  Leave bulk readers such
  ;; as language servers at their own limit.
  (let* ((read-process-output-max (min read-process-output-max (* 64 1024)))
         (inherit-p (eq (default-value 'lispm-desktop-kernel-experimental-plan) 'inherit))
         (want (lispm-desktop-kernel-experimental-plan-effective-p))
         (env-on (lispm-desktop-kernel--env-plan-p))
         (effective (and want
                         (if (or inherit-p (lispm-desktop-kernel--client-plan-value))
                             (lispm-desktop-kernel--client-native-plan-p)
                           (lispm-desktop-kernel--client-plan-api-p))
                         t))
         (fallback nil)
         (rt (condition-case err
                 (let ((lispm-kernel-experimental-plan effective))
                   (funcall orig program))
               (error
                (if (and effective (lispm-desktop-kernel--plan-injection-error-p err))
                    (progn
                      (setq fallback 'launcher-blocked)
                      (let ((lispm-kernel-experimental-plan nil))
                        (funcall orig program)))
                  (signal (car err) (cdr err)))))))
    (setq lispm-desktop-kernel--plan-launched-rt (and (fboundp 'lispm-kernel-runtime-p)
                                                      (lispm-kernel-runtime-p rt)
                                                      rt)
          lispm-desktop-kernel--plan-launched-want effective
          lispm-desktop-kernel--plan-launched-env env-on
          lispm-desktop-kernel--plan-launched-fallback fallback
          lispm-desktop-kernel--plan-launched-at (float-time))
    (when lispm-desktop-kernel--plan-launched-rt
      (lispm-desktop-kernel--schedule-settings-refresh))
    rt))

(defun lispm-desktop-kernel--on-stop ()
  "Clear transient runtime state and refresh the Kernel panel on stop."
  (setq lispm-desktop-kernel--plan-launched-rt nil
        lispm-desktop-kernel--plan-launched-want nil
        lispm-desktop-kernel--plan-launched-env nil
        lispm-desktop-kernel--plan-launched-fallback nil
        lispm-desktop-kernel--plan-observed-rt nil
        lispm-desktop-kernel--plan-observed-state nil
        lispm-desktop-kernel--plan-observed-want nil
        lispm-desktop-kernel--plan-observed-env nil)
  (lispm-desktop-kernel--schedule-settings-refresh))

(defun lispm-desktop-kernel--on-start ()
  "Record initial preference and env snapshot when a local runtime starts."
  (when (fboundp 'lispm-kernel-desktop-peek-runtime)
    (lispm-desktop-kernel--record-observed-rt (lispm-kernel-desktop-peek-runtime))))

(defun lispm-desktop-kernel--install-start-hook ()
  "Install Desktop's managed launch wrapper via public hook on capable clients."
  (when (boundp 'lispm-kernel-desktop-start-hook)
    (add-hook 'lispm-kernel-desktop-start-hook #'lispm-desktop-kernel--on-start))
  (when (boundp 'lispm-kernel-desktop-stop-hook)
    (add-hook 'lispm-kernel-desktop-stop-hook #'lispm-desktop-kernel--on-stop))
  (when (and (lispm-desktop-kernel--client-start-hook-p)
             (boundp 'lispm-kernel-desktop-start-function))
    (add-function :around lispm-kernel-desktop-start-function
                  #'lispm-desktop-kernel--around-start-runtime)))

(defun lispm-desktop-kernel--remove-start-hook ()
  "Remove Desktop's managed launch wrapper and stop hook."
  (when (boundp 'lispm-kernel-desktop-start-hook)
    (remove-hook 'lispm-kernel-desktop-start-hook #'lispm-desktop-kernel--on-start))
  (when (boundp 'lispm-kernel-desktop-stop-hook)
    (remove-hook 'lispm-kernel-desktop-stop-hook #'lispm-desktop-kernel--on-stop))
  (when (boundp 'lispm-kernel-desktop-start-function)
    (remove-function lispm-kernel-desktop-start-function
                     #'lispm-desktop-kernel--around-start-runtime)))

(defun lispm-desktop-kernel-experimental-plan-state ()
  "Return current status of experimental Plan IR for Control Panels.
Returns one of `env-forced', `unsupported', `not-activated',
`launcher-blocked', `launcher-forced', `pending', `unconfirmed',
`restart-needed', `active', or `off'."
  (let* ((raw-pref (default-value 'lispm-desktop-kernel-experimental-plan))
         (inherit-p (eq raw-pref 'inherit))
         (env-forced (lispm-desktop-kernel--env-plan-p))
         (want (lispm-desktop-kernel-experimental-plan-effective-p))
         (native-ok (lispm-desktop-kernel--client-native-plan-p))
         (hook-ok (lispm-desktop-kernel--client-start-hook-p))
         (api-ok (lispm-desktop-kernel--client-plan-api-p))
         (opt-in-ok (if (or inherit-p (lispm-desktop-kernel--client-plan-value))
                        native-ok
                      api-ok))
         (opt-out-ok (if inherit-p native-ok hook-ok))
         (rt (and lispm-desktop-kernel
                  (lispm-desktop-kernel--on-p)
                  (fboundp 'lispm-kernel-desktop-peek-runtime)
                  (lispm-kernel-desktop-peek-runtime)))
         (_ (lispm-desktop-kernel--record-observed-rt rt))
         (live (and rt (fboundp 'lispm-kernel-live-p) (lispm-kernel-live-p rt)))
         (hello (and live (fboundp 'lispm-kernel-runtime-hello)
                     (lispm-kernel-runtime-hello rt)))
         (rt-has-plan (lispm-desktop-kernel--hello-has-feature-p hello :experimental-plan))
         (managed-rt-p (and rt (eq rt lispm-desktop-kernel--plan-launched-rt)))
         (started-at (when (and live (null hello))
                       (or (and managed-rt-p
                                lispm-desktop-kernel--plan-launched-at)
                           (and (fboundp 'lispm-kernel-desktop-status)
                                (pcase (lispm-kernel-desktop-status)
                                  (`(running ,_ ,since) since)
                                  (_ nil)))))))
    (cond
     ((and env-forced rt-has-plan
           (not (and (not want) managed-rt-p lispm-desktop-kernel--plan-launched-want)))
      'env-forced)
     ((and live (null hello)
           (numberp started-at)
           (< (- (float-time) started-at) 10.0))
      'pending)
     ((and live (null hello)) 'unconfirmed)
     ((and (not opt-in-ok) (not rt-has-plan) want)
      'unsupported)
     ((and want hello (not rt-has-plan)
           managed-rt-p
           (eq lispm-desktop-kernel--plan-launched-fallback 'launcher-blocked))
      'launcher-blocked)
     ((and (or want env-forced) hello (not rt-has-plan)
           (if managed-rt-p
               (if want
                   lispm-desktop-kernel--plan-launched-want
                 lispm-desktop-kernel--plan-launched-env)
             (and (not hook-ok)
                  (if want
                      lispm-desktop-kernel--plan-observed-want
                    lispm-desktop-kernel--plan-observed-env))))
      'not-activated)
     ((and env-forced (null rt)) 'env-forced)
     ((and (not want) hello rt-has-plan (not env-forced)
           (not (if managed-rt-p
                    lispm-desktop-kernel--plan-launched-env
                  lispm-desktop-kernel--plan-observed-env))
           (or (not opt-out-ok)
               (and managed-rt-p (not lispm-desktop-kernel--plan-launched-want))
               (and (not managed-rt-p) (not lispm-desktop-kernel--plan-observed-want))))
      'launcher-forced)
     ((and hello
           (or (not (eq (and (or want env-forced) t) rt-has-plan))
               (and (not want) rt-has-plan managed-rt-p
                    lispm-desktop-kernel--plan-launched-want)))
      'restart-needed)
     (rt-has-plan 'active)
     (t 'off))))

(defun lispm-desktop-kernel--plan-pref-changed (_symbol _value operation _where)
  "Refresh the Kernel control panel when Plan IR preferences change globally."
  (when (eq operation 'set)
    (lispm-desktop-kernel--schedule-settings-refresh)))

(defun lispm-desktop-kernel--plan-env-changed (_symbol _newval operation where)
  "Refresh the Kernel panel if global `LISPM_KERNEL_EXPERIMENTAL_PLAN' flips."
  (when (and (null where)
             (memq operation '(set unlet))
             (not (timerp lispm-desktop-kernel--plan-env-timer))
             (not (eq (lispm-desktop-kernel--env-plan-p
                       (default-value 'process-environment))
                      lispm-desktop-kernel--plan-last-env)))
    (setq lispm-desktop-kernel--plan-env-timer
          (run-at-time 0 nil
                       (lambda ()
                         (setq lispm-desktop-kernel--plan-env-timer nil)
                         (let ((now (lispm-desktop-kernel--env-plan-p
                                     (default-value 'process-environment))))
                           (unless (eq now lispm-desktop-kernel--plan-last-env)
                             (setq lispm-desktop-kernel--plan-last-env now)
                             (lispm-desktop-kernel--schedule-settings-refresh))))))))

(provide 'lispm-desktop-kernel-plan)
;;; lispm-desktop-kernel-plan.el ends here
