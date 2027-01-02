;;; lispm-desktop-early-test.el --- Tests for early-init state isolation -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; ERT tests verifying that `lispm-desktop-early' isolates runtime state
;; away from a clean git checkout while preserving explicit user profiles,
;; legacy in-place checkouts, and `LISPM_STATE_DIR' / `LISPM_INPLACE_STATE'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-early)

(ert-deftest lispm-desktop-early-gc-keeps-the-idle-allocation-floor ()
  "Give NS more room during input and collect earlier during idle time."
  (let ((gc-cons-threshold gc-cons-threshold))
    (cl-letf (((symbol-function 'run-with-idle-timer) #'list))
      (dolist (display '(nil x w32 ns))
        (pcase-let ((`(,delay ,repeat ,callback ,factor)
                     (lispm-desktop-early--configure-gc display)))
          (should (= gc-cons-threshold (* (if (eq display 'ns) 128 64) 1024 1024)))
          (should (= delay (if (eq display 'ns) 2 5)))
          (should repeat)
          (should (eq callback #'garbage-collect-maybe))
          (should (= (/ gc-cons-threshold factor) (* 16 1024 1024))))))))

(ert-deftest lispm-desktop-early-isolates-clean-git-checkout ()
  "A clean git checkout redirects `user-emacs-directory' to a dev profile."
  (let* ((root (make-temp-file "lispm-early-test-" t))
         (checkout (file-name-as-directory (expand-file-name "repo" root)))
         (default-state (file-name-as-directory (expand-file-name "dev-profile" root)))
         (process-environment (cl-remove-if
                               (lambda (entry)
                                 (or (string-prefix-p "LISPM_STATE_DIR=" entry)
                                     (string-prefix-p "LISPM_INPLACE_STATE=" entry)))
                               process-environment)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" checkout) t)
          (let ((user-emacs-directory checkout)
                (package-user-dir (expand-file-name "elpa" checkout))
                (lispm-desktop-early--init-directory nil)
                (redirected-eln nil))
            (cl-letf (((symbol-function 'lispm-desktop-early--default-state-directory)
                       (lambda () default-state))
                      ((symbol-function 'startup-redirect-eln-cache)
                       (lambda (dir) (setq redirected-eln dir))))
              (should (equal (lispm-desktop-early-isolate-state-directory checkout)
                             default-state))
              (should (equal user-emacs-directory default-state))
              (should (equal (lispm-desktop-early-init-directory) checkout))
              (should (equal package-user-dir (expand-file-name "elpa" default-state)))
              (when (and (featurep 'native-compile) (boundp 'native-comp-eln-load-path))
                (should (equal redirected-eln (expand-file-name "eln-cache" default-state))))
              (should (file-directory-p default-state)))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-early-isolates-git-worktree-file ()
  "A git worktree where `.git' is a regular file is isolated and preserves init dir."
  (let* ((root (make-temp-file "lispm-early-worktree-" t))
         (checkout (file-name-as-directory (expand-file-name "wt" root)))
         (default-state (file-name-as-directory (expand-file-name "dev-profile" root)))
         (process-environment (cl-remove-if
                               (lambda (entry)
                                 (or (string-prefix-p "LISPM_STATE_DIR=" entry)
                                     (string-prefix-p "LISPM_INPLACE_STATE=" entry)))
                               process-environment)))
    (unwind-protect
        (progn
          (make-directory checkout t)
          (with-temp-file (expand-file-name ".git" checkout)
            (insert "gitdir: /tmp/fake/.git/worktrees/wt\n"))
          (let ((user-emacs-directory checkout)
                (package-user-dir (expand-file-name "elpa" checkout))
                (lispm-desktop-early--init-directory nil))
            (cl-letf (((symbol-function 'lispm-desktop-early--default-state-directory)
                       (lambda () default-state))
                      ((symbol-function 'startup-redirect-eln-cache) #'ignore))
              (should (equal (lispm-desktop-early-isolate-state-directory checkout)
                             default-state))
              (should (equal user-emacs-directory default-state))
              (should (equal (lispm-desktop-early-init-directory) checkout)))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-early-skips-eln-redirect-without-native-compile ()
  "State isolation does not call `startup-redirect-eln-cache' without `native-compile'."
  (let* ((root (make-temp-file "lispm-early-nonative-" t))
         (checkout (file-name-as-directory (expand-file-name "repo" root)))
         (default-state (file-name-as-directory (expand-file-name "dev-profile" root)))
         (process-environment (cl-remove-if
                               (lambda (entry)
                                 (or (string-prefix-p "LISPM_STATE_DIR=" entry)
                                     (string-prefix-p "LISPM_INPLACE_STATE=" entry)))
                               process-environment)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" checkout) t)
          (let ((user-emacs-directory checkout)
                (package-user-dir (expand-file-name "elpa" checkout))
                (lispm-desktop-early--init-directory nil)
                (called nil))
            (cl-letf (((symbol-function 'lispm-desktop-early--default-state-directory)
                       (lambda () default-state))
                      ((symbol-function 'featurep)
                       (lambda (feat &optional _sub) (not (eq feat 'native-compile))))
                      ((symbol-function 'startup-redirect-eln-cache)
                       (lambda (_dir) (setq called t))))
              (should (equal (lispm-desktop-early-isolate-state-directory checkout)
                             default-state))
              (should-not called))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-early-preserves-legacy-inplace-checkout ()
  "A git checkout with existing `elpa/' stays in place unless `LISPM_STATE_DIR' is set."
  (let* ((root (make-temp-file "lispm-early-legacy-" t))
         (checkout (file-name-as-directory (expand-file-name "repo" root)))
         (process-environment (cl-remove-if
                               (lambda (entry)
                                 (or (string-prefix-p "LISPM_STATE_DIR=" entry)
                                     (string-prefix-p "LISPM_INPLACE_STATE=" entry)))
                               process-environment)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" checkout) t)
          (make-directory (expand-file-name "elpa" checkout) t)
          (let ((user-emacs-directory checkout))
            (should-not (lispm-desktop-early-resolve-state-directory checkout))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-early-honors-env-overrides ()
  "`LISPM_STATE_DIR' forces redirection; `LISPM_INPLACE_STATE=1' disables it."
  (let* ((root (make-temp-file "lispm-early-env-" t))
         (checkout (file-name-as-directory (expand-file-name "repo" root)))
         (explicit (file-name-as-directory (expand-file-name "custom-state" root))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" checkout) t)
          (let ((user-emacs-directory checkout)
                (process-environment
                 (cons (concat "LISPM_STATE_DIR=" explicit)
                       (cl-remove-if
                        (lambda (entry) (string-prefix-p "LISPM_STATE_DIR=" entry))
                        process-environment))))
            (should (equal (lispm-desktop-early-resolve-state-directory checkout)
                           explicit)))
          (let ((user-emacs-directory checkout)
                (process-environment
                 (cons "LISPM_INPLACE_STATE=1"
                       (cl-remove-if
                        (lambda (entry)
                          (or (string-prefix-p "LISPM_STATE_DIR=" entry)
                              (string-prefix-p "LISPM_INPLACE_STATE=" entry)))
                        process-environment))))
            (should-not (lispm-desktop-early-resolve-state-directory checkout))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-early-leaves-non-checkout-profile-alone ()
  "An isolated user profile (like `~/.lispm/user/') is never redirected."
  (let* ((root (make-temp-file "lispm-early-profile-" t))
         (checkout (file-name-as-directory (expand-file-name "repo" root)))
         (profile (file-name-as-directory (expand-file-name "user" root)))
         (process-environment (cl-remove-if
                               (lambda (entry) (string-prefix-p "LISPM_STATE_DIR=" entry))
                               process-environment)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" checkout) t)
          (make-directory profile t)
          (let ((user-emacs-directory profile))
            (should-not (lispm-desktop-early-resolve-state-directory checkout))))
      (delete-directory root t))))

(provide 'lispm-desktop-early-test)
;;; lispm-desktop-early-test.el ends here
