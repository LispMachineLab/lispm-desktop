;;; lispm-desktop-beta-channel-test.el --- Tests for Beta release channel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-store-installer)
(require 'lispm-desktop-update)
(require 'lispm-desktop-deps)

(defun lispm-desktop-beta-test--git (dir &rest args)
  "Run git ARGS in DIR and assert exit status 0."
  (let ((default-directory (file-name-as-directory dir))
        (process-environment (lispm-desktop-update--environment)))
    (with-temp-buffer
      (let ((status (apply #'call-process "git" nil t nil args)))
        (unless (eql status 0)
          (error "git %S failed (%s): %s" args status (buffer-string)))
        (string-trim (buffer-string))))))

(defun lispm-desktop-beta-test--commit (dir file content msg &optional tag)
  "Write FILE with CONTENT in DIR, commit with MSG, and optionally tag TAG."
  (with-temp-file (expand-file-name file dir)
    (insert content))
  (lispm-desktop-beta-test--git dir "add" file)
  (lispm-desktop-beta-test--git dir "commit" "-q" "-m" msg)
  (when tag
    (lispm-desktop-beta-test--git dir "tag" tag)))

(ert-deftest lispm-desktop-test-beta-channel-semver-ordering ()
  "SemVer ordering puts betas before the matching stable release."
  (should (lispm-desktop-store--version-less-p "v0.9.0" "v0.10.0-beta.1"))
  (should (lispm-desktop-store--version-less-p "v0.10.0-beta.1" "v0.10.0-beta.2"))
  (should (lispm-desktop-store--version-less-p "v0.10.0-beta.2" "v0.10.0-beta.10"))
  (should (lispm-desktop-store--version-less-p "v0.10.0-beta.10" "v0.10.0"))
  (should (lispm-desktop-store--version-less-p "v0.10.0" "v0.10.1-beta.1"))
  (should-not (lispm-desktop-store--version-less-p "v0.10.0" "v0.10.0-beta.1"))
  ;; Canonical `-beta.N' grammar rejects missing dot, leading zeros, and rc/alpha tags.
  (should-not (lispm-desktop-store--parse-version "v0.10.0-beta2" 'beta))
  (should-not (lispm-desktop-store--parse-version "v0.10.0-beta.01" 'beta))
  (should-not (lispm-desktop-store--parse-version "v0.10.0-rc1" 'beta))
  (should-not (lispm-desktop-update--described "v1.2.0-rc1-1-gabcdef0"))
  (let ((listed (string-join
                 '("aaa\trefs/tags/v0.9.0"
                   "bbb\trefs/tags/v0.10.0-beta.1"
                   "ccc\trefs/tags/v0.10.0-beta.10"
                   "ddd\trefs/tags/v0.10.0-beta.2"
                   "eee\trefs/tags/v0.10.0-rc1")
                 "\n")))
    (should (equal (lispm-desktop-store--releases listed 'stable) '("v0.9.0")))
    (should (equal (lispm-desktop-store--releases listed 'beta)
                   '("v0.10.0-beta.10" "v0.10.0-beta.2" "v0.10.0-beta.1" "v0.9.0")))
    (should (equal (lispm-desktop-deps--parse-latest-release-tag listed 'stable) "v0.9.0"))
    (should (equal (lispm-desktop-deps--parse-latest-release-tag listed 'beta) "v0.10.0-beta.10"))
    ;; Same-commit alias (beta promoted to stable on same commit) is skipped by shallow-exclude.
    (let ((same-commit (string-join
                        '("111\trefs/tags/v0.9.0"
                          "222\trefs/tags/v0.10.0-beta.2"
                          "222\trefs/tags/v0.10.0")
                        "\n")))
      (should (equal (lispm-desktop-store--shallow-exclude "v0.10.0" same-commit 'beta)
                     '("--shallow-exclude=v0.9.0"))))
    ;; Once v0.10.0 stable is published, both channels select v0.10.0.
    (let ((promoted (concat listed "\nfff\trefs/tags/v0.10.0")))
      (should (equal (lispm-desktop-store--releases promoted 'stable) '("v0.10.0" "v0.9.0")))
      (should (equal (car (lispm-desktop-store--releases promoted 'beta)) "v0.10.0")))))

(ert-deftest lispm-desktop-test-beta-channel-check-checkout-lifecycle ()
  "Beta channel updates v0.1.0 -> v0.2.0-beta.1 -> v0.2.0-beta.2 -> v0.2.0 without downgrade."
  (let* ((tmp (make-temp-file "lispm-beta-test-" t))
         (origin (expand-file-name "origin.git" tmp))
         (work (expand-file-name "work" tmp))
         (client (expand-file-name "client" tmp)))
    (unwind-protect
        (progn
          (lispm-desktop-beta-test--git tmp "init" "--bare" "-b" "main" origin)
          (lispm-desktop-beta-test--git tmp "clone" "-q" origin work)
          (lispm-desktop-beta-test--git work "config" "user.email" "test@lispm.ai")
          (lispm-desktop-beta-test--git work "config" "user.name" "Test")
          (lispm-desktop-beta-test--commit work "a.txt" "v1\n" "Initial" "v0.1.0")
          (lispm-desktop-beta-test--git work "push" "-q" "origin" "main" "--tags")
          (lispm-desktop-beta-test--git tmp "clone" "-q" origin client)
          ;; Publish v0.2.0-beta.1 on origin.
          (lispm-desktop-beta-test--commit work "a.txt" "b1\n" "Beta 1" "v0.2.0-beta.1")
          (lispm-desktop-beta-test--git work "push" "-q" "origin" "main" "--tags")
          (cl-flet ((check (channel)
                      (let ((lispm-desktop-update-channel channel)
                            (res nil)
                            (deadline (+ (float-time) 10)))
                        (lispm-desktop-update--check-checkout
                         "Test" client (lambda (r) (setq res r)))
                        (while (and (null res) (< (float-time) deadline))
                          (accept-process-output nil 0.05))
                        res)))
            ;; 1. Stable at v0.1.0 ignores v0.2.0-beta.1.
            (let ((r (check 'stable)))
              (should (eq (plist-get r :state) 'current))
              (should (equal (plist-get r :release) "v0.1.0")))
            ;; 2. Beta at v0.1.0 upgrades to v0.2.0-beta.1.
            (let ((r (check 'beta)))
              (should (eq (plist-get r :state) 'update))
              (should (equal (plist-get r :release) "v0.2.0-beta.1")))
            ;; Fast-forward client to v0.2.0-beta.1, then publish v0.2.0-beta.2.
            (lispm-desktop-beta-test--git client "merge" "-q" "--ff-only" "v0.2.0-beta.1")
            (let ((lispm-desktop-update-channel 'beta))
              (should (equal (lispm-desktop-update-version client) "0.2.0-beta.1")))
            ;; Switching back to stable while on v0.2.0-beta.1 does NOT downgrade.
            (let ((r (check 'stable)))
              (should (eq (plist-get r :state) 'current)))
            ;; Publish v0.2.0-beta.2 -> beta upgrades to v0.2.0-beta.2.
            (lispm-desktop-beta-test--commit work "a.txt" "b2\n" "Beta 2" "v0.2.0-beta.2")
            (lispm-desktop-beta-test--git work "push" "-q" "origin" "main" "--tags")
            (let ((r (check 'beta)))
              (should (eq (plist-get r :state) 'update))
              (should (equal (plist-get r :release) "v0.2.0-beta.2")))
            (lispm-desktop-beta-test--git client "merge" "-q" "--ff-only" "v0.2.0-beta.2")
            ;; Promote to v0.2.0 stable -> both beta and stable upgrade to v0.2.0.
            (lispm-desktop-beta-test--commit work "a.txt" "rel\n" "Release 0.2.0" "v0.2.0")
            (lispm-desktop-beta-test--git work "push" "-q" "origin" "main" "--tags")
            (let ((r (check 'beta)))
              (should (eq (plist-get r :state) 'update))
              (should (equal (plist-get r :release) "v0.2.0")))
            (let ((r (check 'stable)))
              (should (eq (plist-get r :state) 'update))
              (should (equal (plist-get r :release) "v0.2.0")))))
      (delete-directory tmp t))))

(ert-deftest lispm-desktop-test-beta-channel-installer-command ()
  "Installer handoff propagates LISPM_CHANNEL on POSIX, macOS app, and Windows."
  (let ((system-type 'darwin)
        (lispm-desktop-update-channel 'beta))
    (should (string-search "LISPM_CHANNEL=beta"
                           (lispm-desktop-update--installer-command nil nil)))
    (should (string-search "LISPM_CHANNEL=beta"
                           (lispm-desktop-update--installer-command "/Applications/LispM.app" t))))
  (let ((system-type 'gnu/linux)
        (lispm-desktop-update-channel 'stable))
    (should (string-search "LISPM_CHANNEL=stable"
                           (lispm-desktop-update--installer-command nil nil))))
  (let ((system-type 'windows-nt)
        (lispm-desktop-update-channel 'beta))
    (should (string-search "$env:LISPM_CHANNEL = 'beta'"
                           (lispm-desktop-update--installer-command nil t))))
  ;; Switching channels clears pending updates so opting out of Beta never installs a stale beta.
  (let ((lispm-desktop-update-channel 'beta)
        (lispm-desktop-update--results '((:name "Test" :state update :release "v0.2.0-beta.1")))
        (lispm-desktop-update--checked (current-time))
        (lispm-desktop-update--requested t)
        (lispm-desktop-update-changed-hook nil))
    (lispm-desktop-update-set-channel 'stable)
    (should (eq lispm-desktop-update-channel 'stable))
    (should-not lispm-desktop-update--results)
    (should-not lispm-desktop-update--checked)
    (should-not lispm-desktop-update--requested))
  ;; Store background worker inherits `lispm-desktop-update-channel'.
  (should (memq 'lispm-desktop-update-channel lispm-desktop-store-installer-handed-variables)))

(provide 'lispm-desktop-beta-channel-test)
;;; lispm-desktop-beta-channel-test.el ends here
