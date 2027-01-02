;;; lispm-desktop-jit-test.el --- File visits during compilation  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Check the compiler setup and repository discovery independently of
;; machine speed.  The graphical interaction suite measures both paths.

;;; Code:

(require 'ert-x)
(require 'lispm-desktop-native-comp)
(require 'lispm-desktop-packages)

(defvar native-comp-async-env-modifier-form)
(defvar native-comp-eln-load-path)
(defvar native-comp-enable-subr-trampolines)
(defvar native-comp-jit-compilation)
(defvar comp-no-spawn)
(defvar comp-async-compilation)
(defvar comp-post-pass-hooks)
(declare-function comp-trampoline-filename "comp-common" (subr-name))
(declare-function comp-eln-load-path-eff "comp-common" ())

(ert-deftest lispm-desktop-jit-worker-setup ()
  "Keep prior compiler setup and install one extra hook only in workers."
  (skip-unless (and (featurep 'native-compile) (require 'comp nil t)))
  (let ((native-comp-async-env-modifier-form
         '(push #'ignore (alist-get 'comp--final comp-post-pass-hooks))))
    (lispm-desktop-native-comp--prepare-workers)
    (lispm-desktop-native-comp--prepare-workers)
    (dolist (worker '(nil t))
      (let ((comp-async-compilation worker) (comp-post-pass-hooks nil)
            (noninteractive t) (system-type 'darwin) calls)
        ;; Like comp-run, send the form through its printed representation.
        (let* ((form (read (prin1-to-string native-comp-async-env-modifier-form)))
               ;; Leave the test process and the native compiler untouched.
               (probe (cl-subst 'always 'file-executable-p form))
               (run (cl-subst 'lispm-desktop-test--renice 'call-process probe)))
          (cl-letf (((symbol-function 'lispm-desktop-test--renice)
                     (lambda (&rest args) (push args calls) 1)))
            (eval run t)))
        (should (equal calls (and worker
                                  `(("/usr/bin/renice" nil nil nil "-n" "10" "-p"
                                     ,(number-to-string (emacs-pid)))))))
        (let ((hooks (alist-get 'comp--final comp-post-pass-hooks)))
          (should (= (if worker 2 1) (length hooks)))
          (should (eq #'ignore (car (last hooks)))))))))

(ert-deftest lispm-desktop-file-completion-users-live-for-one-prompt ()
  "Only a file prompt shares a lookup and each caller owns its strings."
  (with-temp-buffer
    (setq-local minibuffer-exit-hook nil)
    (let ((minibuffer-completing-file-name t) (count 0))
      (cl-flet ((users ()
                  (lispm-desktop-packages--users-for-completion
                   (lambda () (list (format "user%d" (cl-incf count)))))))
        (should (equal (users) '("user1")))
        (cl-letf (((symbol-function 'minibufferp) (lambda (&optional _buffer) t)))
          (let ((minibuffer-completing-file-name nil))
            (should (equal (users) '("user2"))))
          (aset (car (users)) 0 ?X)
          (should (equal (users) '("user3")))
          (run-hooks 'minibuffer-exit-hook)
          (should (equal (users) '("user4"))))))))

(ert-deftest lispm-desktop-jit-missing-trampolines ()
  "Respect custom caches and only ask a compiler for missing files."
  (skip-unless (and (featurep 'native-compile) (require 'comp-common nil t)))
  (ert-with-temp-directory cache
    (let* ((native-comp-eln-load-path (list cache))
           (native-comp-enable-subr-trampolines t)
           (native-comp-jit-compilation t) (comp-no-spawn nil)
           (dir (car (comp-eln-load-path-eff)))
           (calls nil))
      (make-directory dir t)
      (cl-letf (((symbol-function 'lispm-desktop-native-comp--build-trampolines)
                 (lambda (names) (push names calls))))
        (let ((native-comp-enable-subr-trampolines cache))
          (lispm-desktop-native-comp--prepare-file-advice))
        (should-not calls)
        (with-temp-file (expand-file-name (comp-trampoline-filename 'make-process) dir))
        (lispm-desktop-native-comp--prepare-file-advice)
        (should (equal calls '((all-completions))))
        (with-temp-file (expand-file-name (comp-trampoline-filename 'all-completions) dir))
        (lispm-desktop-native-comp--prepare-file-advice)
        (should (equal calls '((all-completions))))))))

(ert-deftest lispm-desktop-jit-repository-discovery ()
  "Check each directory afresh and leave special cases to Magit."
  (ert-with-temp-directory root
    (let* ((process-environment (copy-sequence process-environment))
           (default-directory (expand-file-name "src/" root))
           (buffer-file-name (expand-file-name "example.el" default-directory)))
      (make-directory default-directory)
      (setenv "GIT_DIR" nil)
      (setenv "GIT_WORK_TREE" nil)
      (should-not (lispm-desktop-packages--possible-worktree-p))
      (should (lispm-desktop-packages--possible-worktree-p buffer-file-name))
      (let ((default-directory "/ssh:host:/repo/"))
        (should (lispm-desktop-packages--possible-worktree-p)))
      (setenv "GIT_DIR" "/elsewhere")
      (should (lispm-desktop-packages--possible-worktree-p))
      (setenv "GIT_DIR" nil)
      (dolist (marker '(".git" "HEAD"))
        (let ((file (expand-file-name marker root)))
          (with-temp-file file)
          (should (lispm-desktop-packages--possible-worktree-p))
          (delete-file file)))
      (make-directory (expand-file-name ".git" root))
      (should (lispm-desktop-packages--possible-worktree-p)))))

(provide 'lispm-desktop-jit-test)
;;; lispm-desktop-jit-test.el ends here
