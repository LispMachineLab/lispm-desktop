;;; lispm-desktop-interaction-profile.el --- Full Desktop test profile  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; The launcher copies this to a private profile as early-init.el.

;;; Code:

(declare-function lispm-desktop-interaction-main "lispm-desktop-interaction-scenarios" ())

(unless (and (getenv "LISPM_CHECK_RUN")
             (file-equal-p user-emacs-directory (getenv "LISPM_STATE_DIR")))
  (error "Use make test-interaction to start a disposable desktop"))

(write-region (number-to-string (emacs-pid)) nil
              (expand-file-name "check.pid" user-emacs-directory) nil 'silent)
(setq default-directory (expand-file-name "~/"))
(setq-default default-directory (expand-file-name "~/"))
(load (expand-file-name "early-init.el" (getenv "LISPM_CHECK_DESKTOP")) nil t)
(setq load-path (append (parse-colon-path (getenv "LISPM_CHECK_PATH")) load-path))

;; The disposable profile always starts with an empty native cache.  Use
;; installed bytecode without rebuilding third-party packages on each run.
(unless (equal (getenv "LISPM_CHECK_JIT") "1")
  (setq native-comp-jit-compilation nil))

;; A returning user with no private data or startup prompts.
(dolist (option '((lispm-desktop-language . en-US)
                  (lispm-desktop-editing-style . emacs)
                  (lispm-desktop-theme . platinum)
                  (lispm-desktop-guide-shown . t)
                  (lispm-desktop-auth-apps . nil)
                  (lispm-desktop-window-manager . nil)
                  (lispm-desktop-update-check-automatically . nil)
                  (lispm-desktop-standalone-launchers . nil)
                  (lispm-desktop-term-enabled . nil)
                  (lispm-mcp-server-autostart . nil)
                  (exec-path-from-shell-arguments . nil)))
  (set-default (car option) (cdr option)))
(set-default 'lispm-desktop-strip-shown (equal (getenv "LISPM_CHECK_CONTROL_STRIP") "1"))
(set-default 'lispm-kernel-desktop-program (getenv "LISPM_KERNEL_PROGRAM"))
(set-default 'server-name (format "lispm-interaction-%s" (emacs-pid)))
(set-default 'server-socket-dir (expand-file-name "server" user-emacs-directory))

;; NS explicitly activates the application on a focus request, even if
;; opened with -g. Keep selection inside this instance.
(when (eq initial-window-system 'ns)
  (advice-add 'select-frame-set-input-focus :override #'select-frame)
  (add-to-list 'initial-frame-alist '(z-group . below))
  (dolist (param '((no-accept-focus . t) (no-focus-on-map . t)))
    (add-to-list 'initial-frame-alist param)
    (add-to-list 'default-frame-alist param)))

(defun lispm-desktop-interaction-profile--run ()
  "Enter the suite after the installed window setup hooks have returned."
  (interactive)
  (princ (format "LispM.app %s, JIT=%s, Control Strip=%s\n"
                 emacs-version (bound-and-true-p native-comp-jit-compilation)
                 (bound-and-true-p lispm-desktop-strip-shown))
         #'external-debugging-output)
  (condition-case err
      (progn
        (require 'lispm-desktop-interaction-scenarios)
        (kill-emacs (if (lispm-desktop-interaction-main) 0 1)))
    (error
     (princ (format "Desktop check failed: %S\n" err) #'external-debugging-output)
     (kill-emacs 2))))

;; Start from the top-level command loop.  A timer can interrupt AppKit
;; partway through a display transaction and reenter it on the next input.
(keymap-global-set "<lispm-interaction-start>" #'lispm-desktop-interaction-profile--run)
(add-hook 'window-setup-hook
          (lambda () (push 'lispm-interaction-start unread-command-events)) 100)
(run-at-time 450 nil #'kill-emacs 2)

(provide 'lispm-desktop-interaction-profile)
;;; lispm-desktop-interaction-profile.el ends here
