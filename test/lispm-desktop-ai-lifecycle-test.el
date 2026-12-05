;;; lispm-desktop-ai-lifecycle-test.el --- Agent attachment tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Each case loads real libraries in a fresh Emacs.  Unloading the adapter
;; must not disturb the other Desktop tests sharing the parent process.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defun lispm-desktop-ai-lifecycle-test--fresh (form)
  "Evaluate FORM with real dependencies in an isolated batch Emacs."
  (let ((directory (make-temp-file "lispm-ai-lifecycle-" t)))
    (unwind-protect
        (with-temp-buffer
          (let* ((program (expand-file-name invocation-name invocation-directory))
                 (expression
                  `(progn
                     (setq load-path ',load-path
                           load-prefer-newer t
                           user-emacs-directory ,(file-name-as-directory directory)
                           package-user-dir ,(expand-file-name "elpa" directory)
                           native-comp-enable-subr-trampolines nil)
                     (require 'ert)
                     (require 'cl-lib)
                     (eval ',form t)))
                 (status (call-process program nil (current-buffer) nil
                                       "-Q" "--batch" "--eval"
                                       (prin1-to-string expression))))
            (ert-info ((buffer-string))
              (should (eql status 0)))))
      (delete-directory directory t))))

(ert-deftest lispm-desktop-ai-lifecycle-load-keeps-agent-host ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-agents)
      (let ((show lispm-agents-show-function)
            (terminal lispm-agents-terminal-make-function)
            (modes (copy-sequence lispm-agents-terminal-modes))
            (next (keymap-lookup lispm-agents-map "n"))
            (global (keymap-lookup (current-global-map) "C-c a")))
        (require 'lispm-desktop-ai)
        (should (eq show lispm-agents-show-function))
        (should (eq terminal lispm-agents-terminal-make-function))
        (should (equal modes lispm-agents-terminal-modes))
        (should (eq next (keymap-lookup lispm-agents-map "n")))
        (should (eq global (keymap-lookup (current-global-map) "C-c a")))
        (should-not lispm-desktop-ai--attached)
        (should-not (memq #'lispm-agents-context-terminal-exited
                          (bound-and-true-p lispm-desktop-term-exit-functions)))))))

(ert-deftest lispm-desktop-ai-lifecycle-attachment-is-reversible ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (setq lispm-agents-show-function #'ignore
            lispm-desktop-term-exit-functions '(lispm-agents-context-terminal-exited)
            lispm-desktop-conversation-modes '(lispm-office-mode))
      (keymap-set lispm-agents-map "n" #'ignore)
      (keymap-global-set "C-c a" #'ignore)
      (let ((terminal lispm-agents-terminal-make-function)
            (modes (copy-sequence lispm-agents-terminal-modes))
            (actions (bound-and-true-p lispm-agents-actions-mode)))
        (lispm-desktop-setup-ai)
        (lispm-desktop-setup-ai)
        (should (eq lispm-agents-show-function #'lispm-desktop-agent--show))
        (should (eq lispm-agents-terminal-make-function #'lispm-desktop-terminal-make))
        (dolist (binding lispm-desktop-ai--callbacks)
          (let ((value (cdr binding)))
            (should (fboundp (if (consp value) (car value) value)))))
        (should (memq 'lispm-agents-work-mode lispm-desktop-conversation-modes))
        (should (eq (keymap-lookup lispm-agents-map "n") #'lispm-desktop-agent-next-waiting))
        (should (eq (keymap-lookup (current-global-map) "C-c a") lispm-agents-map))
        (lispm-desktop-ai-uninstall)
        (lispm-desktop-ai-uninstall)
        (should (eq lispm-agents-show-function #'ignore))
        (should (eq lispm-agents-terminal-make-function terminal))
        (should (equal lispm-agents-terminal-modes modes))
        (should (equal lispm-desktop-conversation-modes '(lispm-office-mode)))
        (should (equal lispm-desktop-term-exit-functions '(lispm-agents-context-terminal-exited)))
        (should (eq (keymap-lookup lispm-agents-map "n") #'ignore))
        (should (eq (keymap-lookup (current-global-map) "C-c a") #'ignore))
        (should (eq (bound-and-true-p lispm-agents-actions-mode) actions))
        (lispm-desktop-setup-ai)
        (should (eq lispm-agents-show-function #'lispm-desktop-agent--show))
        (lispm-desktop-ai-uninstall)
        (should (eq lispm-agents-show-function #'ignore))))))

(ert-deftest lispm-desktop-ai-lifecycle-preserves-later-host-changes ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (setq lispm-desktop-term-exit-functions nil)
      (let ((terminal lispm-agents-terminal-make-function))
        (lispm-desktop-setup-ai)
        (setq lispm-agents-show-function #'ignore)
        (add-to-list 'lispm-agents-terminal-modes 'other-terminal-mode)
        (add-hook 'lispm-desktop-term-exit-functions #'ignore)
        (keymap-set lispm-agents-map "n" #'ignore)
        (keymap-global-set "C-c a" #'ignore)
        (lispm-desktop-ai-install)
        (lispm-desktop-ai-uninstall)
        (should (eq lispm-agents-show-function #'ignore))
        (should (eq lispm-agents-terminal-make-function terminal))
        (should (memq 'other-terminal-mode lispm-agents-terminal-modes))
        (should (equal lispm-desktop-term-exit-functions '(ignore)))
        (should (eq (keymap-lookup lispm-agents-map "n") #'ignore))
        (should (eq (keymap-lookup (current-global-map) "C-c a") #'ignore))))))

(ert-deftest lispm-desktop-ai-lifecycle-keeps-buffer-local-host-overrides ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (require 'lispm-desktop-term)
      (require 'lispm-desktop-interface)
      (setq lispm-agents-show-function #'ignore
            lispm-desktop-term-exit-functions '(lispm-agents-context-terminal-exited))
      (let ((owner (generate-new-buffer " *local host*"))
            (other (generate-new-buffer " *detaching host*"))
            (modes (copy-sequence lispm-agents-terminal-modes))
            (global-map (default-value 'lispm-agents-map)))
        (unwind-protect
            (progn
              (with-current-buffer owner
                (setq-local lispm-agents-show-function #'forward-char)
                (setq-local lispm-agents-terminal-modes '(local-terminal-mode))
                (setq-local lispm-desktop-conversation-modes '(local-conversation-mode))
                (setq-local lispm-desktop-term-exit-functions '(ignore t))
                (setq-local lispm-desktop-platinum-buffer-icon-functions
                            '(lispm-desktop-agent--buffer-icon t))
                (setq-local lispm-agents-map (make-sparse-keymap))
                (keymap-set lispm-agents-map "n" #'forward-char)
                (lispm-desktop-setup-ai)
                (should (eq lispm-agents-show-function #'forward-char))
                (should (equal lispm-agents-terminal-modes '(local-terminal-mode)))
                (should (equal lispm-desktop-conversation-modes '(local-conversation-mode)))
                (should (equal lispm-desktop-term-exit-functions '(ignore t)))
                (should (eq (keymap-lookup lispm-agents-map "n") #'forward-char)))
              (should (eq (default-value 'lispm-agents-show-function)
                          #'lispm-desktop-agent--show))
              (should (eq (keymap-lookup (current-global-map) "C-c a") global-map))
              (should (memq #'lispm-desktop-agent--buffer-icon
                            (default-value 'lispm-desktop-platinum-buffer-icon-functions)))
              (with-current-buffer other
                (setq-local lispm-agents-show-function #'backward-char)
                (setq-local lispm-desktop-term-exit-functions '(local-handler t))
                (lispm-desktop-ai-uninstall)
                (should (eq lispm-agents-show-function #'backward-char))
                (should (equal lispm-desktop-term-exit-functions '(local-handler t))))
              (should (eq (default-value 'lispm-agents-show-function) #'ignore))
              (should (equal (default-value 'lispm-agents-terminal-modes) modes))
              (should (equal (default-value 'lispm-desktop-term-exit-functions)
                             '(lispm-agents-context-terminal-exited)))
              (should-not (memq #'lispm-desktop-agent--buffer-icon
                               (default-value 'lispm-desktop-platinum-buffer-icon-functions)))
              (with-current-buffer owner (lispm-desktop-ai-install))
              (with-current-buffer other (unload-feature 'lispm-desktop-ai t))
              (should (eq (default-value 'lispm-agents-show-function) #'ignore))
              (with-current-buffer owner
                (should (eq lispm-agents-show-function #'forward-char))
                (should (equal lispm-agents-terminal-modes '(local-terminal-mode)))
                (should (local-variable-p 'lispm-agents-map))
                (should (eq (keymap-lookup lispm-agents-map "n") #'forward-char))))
          (kill-buffer owner)
          (kill-buffer other))))))

(ert-deftest lispm-desktop-ai-lifecycle-unload-restores-working-callbacks ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (let ((show lispm-agents-show-function)
            (terminal lispm-agents-terminal-make-function))
        (lispm-desktop-ai-install)
        (unload-feature 'lispm-desktop-ai t)
        (should-not (featurep 'lispm-desktop-ai))
        (should (eq show lispm-agents-show-function))
        (should (eq terminal lispm-agents-terminal-make-function))
        (should (fboundp lispm-agents-show-function))
        (should (fboundp lispm-agents-terminal-make-function))
        (should-not (eq (keymap-lookup lispm-agents-map "n")
                        'lispm-desktop-agent-next-waiting))))))

(ert-deftest lispm-desktop-ai-lifecycle-emacs30-alias-unload-preserves-agent ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (require 'loadhist)
      (let ((map lispm-agents-map)
            (original-makunbound (symbol-function 'makunbound)))
        (with-temp-buffer
          (setq-local lispm-agents-buffer-session-id "local-session")
          (lispm-desktop-ai-install)
          ;; Emacs 30 lacks the unlink primitive, and makunbound follows an
          ;; alias to its target.  Emulate both facts on newer test runtimes.
          (cl-letf (((symbol-function 'internal-delete-indirect-variable) nil)
                    ((symbol-function 'makunbound)
                     (lambda (variable)
                       (funcall original-makunbound (indirect-variable variable)))))
            (unload-feature 'lispm-desktop-ai t))
          (should (eq map lispm-agents-map))
          (should (equal lispm-agents-buffer-session-id "local-session"))
          (should (local-variable-p 'lispm-agents-buffer-session-id))
          (should (eq (indirect-variable 'lispm-desktop-agent-map) 'lispm-agents-map))
          (should-not (featurep 'lispm-desktop-ai)))))))

(ert-deftest lispm-desktop-ai-lifecycle-void-defaults-keep-local-overrides ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (let ((variable (make-symbol "unbound-callback"))
            (modes (make-symbol "unbound-modes"))
            (hook (make-symbol "unbound-hook")))
        (with-temp-buffer
          (let ((owner (current-buffer)))
            (set (make-local-variable variable) 'local-owner)
            (set (make-local-variable modes) '(owner-mode))
            (set (make-local-variable hook) '(owner-handler))
            (lispm-desktop-ai--bind variable #'ignore)
            (lispm-desktop-ai--include modes 'desktop-mode)
            (lispm-desktop-ai--add-hook hook #'ignore)
            (with-temp-buffer
              (set (make-local-variable variable) 'local-other)
              (set (make-local-variable modes) '(other-mode))
              (set (make-local-variable hook) '(other-handler))
              (lispm-desktop-ai-uninstall)
              (should (eq (symbol-value variable) 'local-other))
              (should (equal (symbol-value modes) '(other-mode)))
              (should (equal (symbol-value hook) '(other-handler))))
            (should (eq (buffer-local-value variable owner) 'local-owner))
            (should (equal (buffer-local-value modes owner) '(owner-mode)))
            (should (equal (buffer-local-value hook owner) '(owner-handler)))
            (should-not (default-boundp variable))
            (should-not (default-boundp modes))
            (should-not (default-boundp hook))))))))

(ert-deftest lispm-desktop-ai-lifecycle-failed-install-rolls-back ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (let ((show lispm-agents-show-function)
            (terminal lispm-agents-terminal-make-function)
            (next (keymap-lookup lispm-agents-map "n"))
            (global (keymap-lookup (current-global-map) "C-c a"))
            (lispm-agents-actions-mode nil))
        (cl-letf (((symbol-function 'lispm-agents-actions-mode)
                   (lambda (arg) (when (> arg 0) (error "Mode installation failed")))))
          (should-error (lispm-desktop-setup-ai)))
        (should-not lispm-desktop-ai--attached)
        (should (eq show lispm-agents-show-function))
        (should (eq terminal lispm-agents-terminal-make-function))
        (should (eq next (keymap-lookup lispm-agents-map "n")))
        (should (eq global (keymap-lookup (current-global-map) "C-c a")))))))

(ert-deftest lispm-desktop-ai-lifecycle-focus-keeps-desktop-presentation-off ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (let ((global (keymap-lookup (current-global-map) "C-c a"))
            (actions (bound-and-true-p lispm-agents-actions-mode)))
        (lispm-desktop-ai-install)
        (should-not lispm-desktop-ai--presented)
        (should (eq global (keymap-lookup (current-global-map) "C-c a")))
        (should (eq actions (bound-and-true-p lispm-agents-actions-mode)))
        (should-not (memq #'lispm-desktop-agent--buffer-icon
                          lispm-desktop-platinum-buffer-icon-functions))
        (lispm-desktop-ai-uninstall)))))

(ert-deftest lispm-desktop-ai-lifecycle-preserves-hook-depths ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (add-hook 'lispm-desktop-term-exit-functions #'ignore -50)
      (lispm-desktop-ai-install)
      (should (equal lispm-desktop-term-exit-functions
                     '(ignore lispm-agents-context-terminal-exited)))
      (lispm-desktop-ai-uninstall)
      (should (equal lispm-desktop-term-exit-functions '(ignore)))
      (add-hook 'lispm-desktop-term-exit-functions #'lispm-agents-context-terminal-exited 50)
      (let ((depths (copy-tree (get 'lispm-desktop-term-exit-functions 'hook--depth-alist))))
        (lispm-desktop-ai-install)
        (lispm-desktop-ai-uninstall)
        (should (equal lispm-desktop-term-exit-functions
                       '(ignore lispm-agents-context-terminal-exited)))
        (should (equal depths (get 'lispm-desktop-term-exit-functions 'hook--depth-alist)))))))

(ert-deftest lispm-desktop-ai-lifecycle-nonprefix-key-rolls-back ()
  (lispm-desktop-ai-lifecycle-test--fresh
   '(progn
      (require 'lispm-desktop-ai)
      (keymap-global-set "C-c" #'ignore)
      (let ((show lispm-agents-show-function))
        (should-error (lispm-desktop-setup-ai))
        (should-not lispm-desktop-ai--attached)
        (should (eq show lispm-agents-show-function))
        (should (eq (keymap-lookup (current-global-map) "C-c") #'ignore))))))

(provide 'lispm-desktop-ai-lifecycle-test)
;;; lispm-desktop-ai-lifecycle-test.el ends here
