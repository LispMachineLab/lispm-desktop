;;; lispm-desktop-agent-optional-test.el --- Tests for optional native agent in Desktop -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Verifies that `lispm-desktop' treats the built-in `lispm-agent' layer
;; as an optional, toggleable harness across setup, Genera listener,
;; welcome actions, Focus Mode, characters, Software Update cleanup, and
;; dependency discovery.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-deps)
(cl-letf (((symbol-function 'lispm-desktop-deps--requirements) #'ignore))
  (require 'lispm-desktop))

(ert-deftest lispm-desktop-agent-optional-default-enabled ()
  "Built-in `lispm-agent' defaults to enabled without rebinding."
  (should (eq (default-value 'lispm-desktop-enable-agent) t))
  (should (lispm-desktop-agent-enabled-p)))

(ert-deftest lispm-desktop-agent-optional-disabled-skips-setup ()
  "Disabling `lispm-desktop-enable-agent' skips native agent and characters setup."
  (let ((lispm-desktop-enable-agent nil)
        (agent-called nil)
        (chars-called nil)
        (console-errors nil))
    (cl-letf (((symbol-function 'lispm-desktop-setup-lispm)
               (lambda () (setq agent-called t)))
              ((symbol-function 'lispm-desktop-setup-characters)
               (lambda () (setq chars-called t)))
              ((symbol-function 'lispm-desktop-console-error)
               (lambda (&rest args) (push args console-errors))))
      (should-not (lispm-desktop-agent-enabled-p))
      (lispm-desktop--setup-native-agent)
      (should-not agent-called)
      (should-not chars-called)
      (should (null console-errors)))))

(ert-deftest lispm-desktop-agent-optional-enabled-runs-setup ()
  "Enabling `lispm-desktop-enable-agent' runs both agent and characters setup."
  (let ((lispm-desktop-enable-agent t)
        (order nil))
    (cl-letf (((symbol-function 'lispm-desktop-setup-lispm)
               (lambda () (push 'agent order)))
              ((symbol-function 'lispm-desktop-setup-characters)
               (lambda () (push 'characters order))))
      (lispm-desktop--setup-native-agent)
      (should (equal (nreverse order) '(agent characters))))))

(ert-deftest lispm-desktop-agent-optional-gates-genera-focus-characters-and-clean ()
  "Disabling `lispm-desktop-enable-agent' gates Genera, Focus Mode, characters, and cleanup."
  (let ((lispm-desktop-enable-agent nil)
        (bar-called nil)
        (char-sync-called nil)
        (native-clean-called nil))
    (cl-letf (((symbol-function 'lispm-bar-ready-p)
               (lambda () (setq bar-called t) t))
              ((symbol-function 'lispm-define-app-character)
               (lambda (&rest _) (setq char-sync-called t)))
              ((symbol-function 'lispm-agents-available)
               (lambda () '((codex :command lispm-agents-codex-new))))
              ((symbol-function 'lispm-desktop-lispm-new)
               (lambda (&rest _) (setq native-clean-called t))))
      (should-not (lispm-desktop-genera-agent-ready-p))
      (should-not bar-called)
      (should-not (lispm-desktop-lispm-terminal-available-p))
      (should-not (lispm-desktop-characters-available-p))
      (lispm-desktop-characters--sync-apps)
      (should-not char-sync-called)
      (let ((agent-action (assq 'agent (lispm-desktop-genera-welcome-actions))))
        (should (eq (nth 2 agent-action) 'lispm-agents-codex-new))))
    (cl-letf (((symbol-function 'lispm-agents-available) (lambda () nil))
              ((symbol-function 'lispm-desktop-lispm-new)
               (lambda (&rest _) (setq native-clean-called t))))
      (should-not (assq 'agent (lispm-desktop-genera-welcome-actions)))
      (should-error (lispm-desktop-update--open-clean-agent default-directory)
                    :type 'user-error)
      (should-not native-clean-called))))

(ert-deftest lispm-desktop-agent-optional-deps-discovers-lispm-agent-entrypoint ()
  "Dependency discovery recognizes `lispm-agent.el' when `lispm.el' is absent."
  (let* ((dir (make-temp-file "lispm-agent-only-" t))
         (agent-file (expand-file-name "lispm-agent.el" dir))
         (spec (alist-get 'lispm lispm-desktop-deps)))
    (unwind-protect
        (progn
          (with-temp-file agent-file
            (insert ";;; lispm-agent.el --- test -*- lexical-binding: t; -*-\n"
                    ";; Version: 0.31.0\n"
                    "(provide 'lispm-agent)\n"))
          (let ((load-path (list dir)))
            (should (equal (lispm-desktop-deps--locate-main 'lispm spec)
                           agent-file))))
      (delete-directory dir t))))

(provide 'lispm-desktop-agent-optional-test)
;;; lispm-desktop-agent-optional-test.el ends here
