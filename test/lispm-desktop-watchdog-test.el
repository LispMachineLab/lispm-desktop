;;; lispm-desktop-watchdog-test.el --- Tests for update transaction watchdog -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Unit and integration tests for `lispm-desktop-watchdog' and transactional
;; rollback in `lispm-desktop-update'.  All repositories and state files live
;; inside temporary directories.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-watchdog)
(require 'lispm-desktop-update)

(defun lispm-desktop-watchdog-test--git (dir &rest args)
  "Run git with ARGS in DIR, signaling on failure."
  (apply #'lispm-watchdog--git dir args))

(defun lispm-desktop-watchdog-test--init-repo (dir filename content-v1 content-v2)
  "Create a branch `main' repo in DIR with two commits; return `(V1 . V2)'."
  (make-directory dir t)
  (lispm-desktop-watchdog-test--git dir "init" "--quiet" "-b" "main")
  (lispm-desktop-watchdog-test--git dir "config" "user.name" "Test")
  (lispm-desktop-watchdog-test--git dir "config" "user.email" "test@example.com")
  (with-temp-file (expand-file-name filename dir)
    (insert content-v1))
  (lispm-desktop-watchdog-test--git dir "add" filename)
  (lispm-desktop-watchdog-test--git dir "commit" "--quiet" "-m" "v1")
  (let ((v1 (lispm-desktop-watchdog-test--git dir "rev-parse" "HEAD")))
    (with-temp-file (expand-file-name filename dir)
      (insert content-v2))
    (lispm-desktop-watchdog-test--git dir "add" filename)
    (lispm-desktop-watchdog-test--git dir "commit" "--quiet" "-m" "v2")
    (let ((v2 (lispm-desktop-watchdog-test--git dir "rev-parse" "HEAD")))
      (lispm-desktop-watchdog-test--git dir "reset" "--hard" "--quiet" v1)
      (cons v1 v2))))

(defmacro lispm-desktop-watchdog-test--with-env (&rest body)
  "Run BODY with an isolated profile directory and two branch `main' repos.
Binds ROOT, PROFILE, UI-DIR, DESKTOP-DIR, UI-V1, UI-V2, DT-V1, DT-V2, COMPS."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "lispm-wd-test-" t)))
          (profile (file-name-as-directory (expand-file-name "user" root)))
          (ui-dir (file-name-as-directory (expand-file-name "sys/lispm-ui" root)))
          (desktop-dir (file-name-as-directory (expand-file-name "sys/lispm-desktop" root)))
          (ui-revs (lispm-desktop-watchdog-test--init-repo
                    ui-dir "lispm-ui.el"
                    ";;; lispm-ui.el --- UI -*- lexical-binding: t; -*-\n;; Version: 0.17.0\n(provide 'lispm-ui)\n"
                    ";;; lispm-ui.el --- UI -*- lexical-binding: t; -*-\n;; Version: 0.18.0\n(provide 'lispm-ui)\n"))
          (dt-revs (lispm-desktop-watchdog-test--init-repo
                    desktop-dir "lispm-desktop.el"
                    ";;; lispm-desktop.el --- DT -*- lexical-binding: t; -*-\n;; Version: 0.33.0\n(provide 'lispm-desktop)\n"
                    ";;; lispm-desktop.el --- DT -*- lexical-binding: t; -*-\n;; Version: 0.34.0\n(provide 'lispm-desktop)\n"))
          (ui-v1 (car ui-revs))
          (ui-v2 (cdr ui-revs))
          (dt-v1 (car dt-revs))
          (dt-v2 (cdr dt-revs))
          (comps (list (list :name "lispm-ui"
                             :directory (file-name-as-directory (file-truename ui-dir))
                             :branch "refs/heads/main"
                             :from ui-v1
                             :to ui-v2)
                       (list :name "lispm-desktop"
                             :directory (file-name-as-directory (file-truename desktop-dir))
                             :branch "refs/heads/main"
                             :from dt-v1
                             :to dt-v2)))
          (lispm-watchdog-profile-directory profile)
          (lispm-watchdog-bootstrap-installed t)
          (lispm-watchdog-bootstrap-installed-version lispm-watchdog-bootstrap-version)
          (lispm-watchdog-managed-roots nil)
          (lispm-watchdog-recovery-active nil)
          (lispm-watchdog--active-token nil)
          (lispm-watchdog--boot-confirmed nil)
          (lispm-watchdog--recovery-reason nil)
          (kill-emacs-hook nil))
     (make-directory profile t)
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(ert-deftest lispm-desktop-watchdog-test-schema-and-state-machine ()
  "Pure state transitions enforce schema, eligibility, concurrency, and threshold."
  (let* ((sha1 (make-string 40 ?a))
         (sha2 (make-string 40 ?b))
         (comps (list (list :name "ui" :directory "/tmp/ui/" :branch "refs/heads/main"
                            :from sha1 :to sha2)))
         (tx (lispm-watchdog-make-transaction 1 comps 2)))
    (should (lispm-watchdog-valid-transaction-p tx))
    (should-not (lispm-watchdog-valid-transaction-p '(:schema 99 :id 1 :state pending)))
    ;; Eligible boot check excludes batch, daemon, tty, --lispm-hidden, --lispm-recovery.
    (should (lispm-watchdog-eligible-boot-p :args '("emacs") :noninteractive-p nil :daemon-p nil :window-sys 'ns))
    (should-not (lispm-watchdog-eligible-boot-p :args '("emacs" "--lispm-hidden") :noninteractive-p nil :daemon-p nil :window-sys 'ns))
    (should-not (lispm-watchdog-eligible-boot-p :args '("emacs") :noninteractive-p nil :daemon-p nil :window-sys nil))
    (should-not (lispm-watchdog-eligible-boot-p :args '("emacs") :noninteractive-p nil :daemon-p t :window-sys 'ns))
    ;; applying -> recover
    (should (eq (car (lispm-watchdog-next-boot-action tx t 100 "tok1")) 'recover))
    ;; pending -> boot (attempt 1)
    (let* ((pending (plist-put (copy-sequence tx) :state 'pending))
           (d1 (lispm-watchdog-next-boot-action pending t 100 "tok1"))
           (boot1 (cdr d1)))
      (should (eq (car d1) 'boot))
      (should (eq (plist-get boot1 :state) 'booting))
      (should (eql (plist-get boot1 :attempts) 1))
      ;; Ineligible launch does not count against attempts.
      (should (eq (car (lispm-watchdog-next-boot-action boot1 nil 101 "tok2")) 'noop))
      ;; Concurrent live owner defers without consuming attempt.
      (should (eq (car (lispm-watchdog-next-boot-action boot1 t 101 "tok2" (lambda (_) t))) 'defer))
      ;; Dead owner allows attempt 2.
      (let* ((d2 (lispm-watchdog-next-boot-action boot1 t 101 "tok2" (lambda (_) nil)))
             (boot2 (cdr d2)))
        (should (eq (car d2) 'boot))
        (should (eql (plist-get boot2 :attempts) 2))
        ;; After 2 abandoned attempts, 3rd boot triggers recover.
        (let ((d3 (lispm-watchdog-next-boot-action boot2 t 102 "tok3" (lambda (_) nil))))
          (should (eq (car d3) 'recover))
          (should (eq (plist-get (cdr d3) :state) 'restoring)))))))

(ert-deftest lispm-desktop-watchdog-test-mid-update-crash-recovery ()
  "An interrupted `applying' transaction is restored cleanly on next boot."
  (lispm-desktop-watchdog-test--with-env
    ;; Persist applying, advance only UI, simulate process kill before Desktop moves.
    (lispm-watchdog-write-transaction (lispm-watchdog-make-transaction 1 comps) profile)
    (lispm-desktop-watchdog-test--git ui-dir "merge" "--ff-only" "--quiet" ui-v2)
    (should (equal (lispm-desktop-watchdog-test--git ui-dir "rev-parse" "HEAD") ui-v2))
    (should (equal (lispm-desktop-watchdog-test--git desktop-dir "rev-parse" "HEAD") dt-v1))
    ;; Next boot recovers automatically.
    (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
      (should (lispm-watchdog-early-init profile)))
    (should (equal (lispm-desktop-watchdog-test--git ui-dir "rev-parse" "HEAD") ui-v1))
    (should (equal (lispm-desktop-watchdog-test--git ui-dir "symbolic-ref" "HEAD") "refs/heads/main"))
    (should (equal (lispm-desktop-watchdog-test--git desktop-dir "rev-parse" "HEAD") dt-v1))
    (let ((final (lispm-watchdog-read-transaction profile)))
      (should (eq (plist-get final :state) 'rolled-back)))
    (should (lispm-watchdog-consume-rollback-notice profile))
    (should-not (lispm-watchdog-consume-rollback-notice profile))))

(ert-deftest lispm-desktop-watchdog-test-boot-threshold-auto-rollback ()
  "Two abandoned candidate boots trigger rollback and suppress failed commits."
  (lispm-desktop-watchdog-test--with-env
    (lispm-desktop-watchdog-test--git ui-dir "merge" "--ff-only" "--quiet" ui-v2)
    (lispm-desktop-watchdog-test--git desktop-dir "merge" "--ff-only" "--quiet" dt-v2)
    (let ((tx (plist-put (lispm-watchdog-make-transaction 2 comps 2) :state 'pending)))
      (lispm-watchdog-write-transaction tx profile))
    (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t))
              ((symbol-function 'lispm-watchdog--pid-live-p) (lambda (_) nil)))
      ;; Attempt 1 crashes before confirmation.
      (should (lispm-watchdog-early-init profile))
      (should (eql (plist-get (lispm-watchdog-read-transaction profile) :attempts) 1))
      ;; Attempt 2 crashes before confirmation.
      (should (lispm-watchdog-early-init profile))
      (should (eql (plist-get (lispm-watchdog-read-transaction profile) :attempts) 2))
      ;; Attempt 3 triggers automatic rollback.
      (should (lispm-watchdog-early-init profile)))
    (should (equal (lispm-desktop-watchdog-test--git ui-dir "rev-parse" "HEAD") ui-v1))
    (should (equal (lispm-desktop-watchdog-test--git desktop-dir "rev-parse" "HEAD") dt-v1))
    (should (equal (lispm-desktop-watchdog-test--git desktop-dir "symbolic-ref" "HEAD") "refs/heads/main"))
    (should (eq (plist-get (lispm-watchdog-read-transaction profile) :state) 'rolled-back))
    (should (lispm-watchdog-target-suppressed-p ui-dir ui-v2 profile))
    (should (lispm-watchdog-target-suppressed-p desktop-dir dt-v2 profile))))

(ert-deftest lispm-desktop-watchdog-test-explicit-failure-and-confirmation ()
  "Explicit failure arms rollback; confirmation is explicit and idempotent."
  (lispm-desktop-watchdog-test--with-env
    (lispm-desktop-watchdog-test--git ui-dir "merge" "--ff-only" "--quiet" ui-v2)
    (lispm-desktop-watchdog-test--git desktop-dir "merge" "--ff-only" "--quiet" dt-v2)
    (lispm-watchdog-write-transaction
     (plist-put (lispm-watchdog-make-transaction 3 comps 2) :state 'pending) profile)
    (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
      (should (lispm-watchdog-early-init profile))
      ;; Explicit core startup failure marks restoring immediately.
      (lispm-watchdog-report-startup-failure "Desktop setup failed" profile)
      (should (eq (plist-get (lispm-watchdog-read-transaction profile) :state) 'restoring))
      ;; Next boot rolls back right away.
      (should (lispm-watchdog-early-init profile)))
    (should (equal (lispm-desktop-watchdog-test--git desktop-dir "rev-parse" "HEAD") dt-v1))
    ;; Now test explicit confirmation path.
    (lispm-desktop-watchdog-test--git ui-dir "merge" "--ff-only" "--quiet" ui-v2)
    (lispm-desktop-watchdog-test--git desktop-dir "merge" "--ff-only" "--quiet" dt-v2)
    (lispm-watchdog-write-transaction
     (plist-put (lispm-watchdog-make-transaction 4 comps 2) :state 'pending) profile)
    (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
      (should (lispm-watchdog-early-init profile))
      (should (lispm-watchdog-confirm-boot profile))
      ;; Idempotent second call succeeds without error.
      (should (lispm-watchdog-confirm-boot profile)))
    (should (eq (plist-get (lispm-watchdog-read-transaction profile) :state) 'confirmed))))

(ert-deftest lispm-desktop-watchdog-test-neutral-exit-does-not-rollback ()
  "Auth cancellation or deliberate quit releases boot claim without counting."
  (lispm-desktop-watchdog-test--with-env
    (lispm-watchdog-write-transaction
     (plist-put (lispm-watchdog-make-transaction 5 comps 1) :state 'pending) profile)
    (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
      (should (lispm-watchdog-early-init profile))
      (should (eql (plist-get (lispm-watchdog-read-transaction profile) :attempts) 1))
      (lispm-watchdog-report-neutral-exit profile))
    (let ((tx (lispm-watchdog-read-transaction profile)))
      (should (eq (plist-get tx :state) 'pending))
      (should (eql (plist-get tx :attempts) 0)))))

(ert-deftest lispm-desktop-watchdog-test-dirty-checkout-enters-recovery-required ()
  "A dirty checkout during rollback blocks partial restore and enters recovery."
  (lispm-desktop-watchdog-test--with-env
    (lispm-desktop-watchdog-test--git ui-dir "merge" "--ff-only" "--quiet" ui-v2)
    (lispm-desktop-watchdog-test--git desktop-dir "merge" "--ff-only" "--quiet" dt-v2)
    ;; Dirty desktop after update.
    (with-temp-file (expand-file-name "lispm-desktop.el" desktop-dir)
      (insert ";; uncommitted local edit\n"))
    (lispm-watchdog-write-transaction
     (plist-put (lispm-watchdog-make-transaction 6 comps) :state 'restoring) profile)
    (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
      (should-not (lispm-watchdog-early-init profile)))
    (should lispm-watchdog-recovery-active)
    ;; UI must NOT have been partially rolled back!
    (should (equal (lispm-desktop-watchdog-test--git ui-dir "rev-parse" "HEAD") ui-v2))
    (should (equal (lispm-desktop-watchdog-test--git desktop-dir "rev-parse" "HEAD") dt-v2))
    (should (eq (plist-get (lispm-watchdog-read-transaction profile) :state) 'recovery-required))))

(ert-deftest lispm-desktop-watchdog-test-elc-invalidation-preserves-tracked ()
  "Owned untracked `.elc' files from Git trees are removed; user files remain."
  (lispm-desktop-watchdog-test--with-env
    (let ((tracked-elc (expand-file-name "tracked.elc" ui-dir))
          (owned-elc (expand-file-name "lispm-ui.elc" ui-dir))
          (user-el (expand-file-name "user-local.el" ui-dir))
          (user-elc (expand-file-name "user-local.elc" ui-dir))
          (orphan-elc (expand-file-name "orphan.elc" ui-dir))
          (other-file (expand-file-name "notes.txt" ui-dir)))
      (with-temp-file tracked-elc (insert "tracked"))
      (lispm-desktop-watchdog-test--git ui-dir "add" "tracked.elc")
      (lispm-desktop-watchdog-test--git ui-dir "commit" "--quiet" "-m" "tracked elc")
      (with-temp-file owned-elc (insert "generated"))
      ;; User-owned untracked .el/.elc pair must NOT be deleted.
      (with-temp-file user-el (insert "(provide 'user-local)\n"))
      (with-temp-file user-elc (insert "user compiled"))
      (with-temp-file orphan-elc (insert "orphan"))
      (with-temp-file other-file (insert "notes"))
      (should (equal (lispm-watchdog-invalidate-owned-elc ui-dir (list ui-v1 ui-v2))
                     '("lispm-ui.elc")))
      (should-not (file-exists-p owned-elc))
      (should (file-exists-p tracked-elc))
      (should (file-exists-p user-el))
      (should (file-exists-p user-elc))
      (should (file-exists-p orphan-elc))
      (should (file-exists-p other-file)))))

(ert-deftest lispm-desktop-watchdog-test-lock-ownership-and-unresolved-tx ()
  "Live lock is not evicted by age; release checks token; unresolved tx blocks update."
  (lispm-desktop-watchdog-test--with-env
    (let ((h1 (lispm-watchdog--acquire-lock profile)))
      ;; Second acquisition fails while PID is live.
      (should-error (lispm-watchdog--acquire-lock profile) :type 'lispm-watchdog-lock-error)
      ;; Releasing with a wrong token does not delete the active lock.
      (lispm-watchdog--release-lock (cons (car h1) "wrong-token"))
      (should (file-directory-p (car h1)))
      ;; Releasing with the real token removes the lock.
      (lispm-watchdog--release-lock h1)
      (should-not (file-directory-p (car h1))))
    ;; Unresolved `applying' transaction blocks a new install.
    (lispm-watchdog-write-transaction (lispm-watchdog-make-transaction 10 comps) profile)
    (let ((lispm-desktop-directory desktop-dir)
          (updates (list (list :name "UI" :directory ui-dir :from ui-v1 :to ui-v2 :state 'update))))
      (cl-letf (((symbol-function 'lispm-desktop-update-check-dependencies) (lambda (&rest _) t)))
        (should-not (lispm-desktop-update-install updates)))
      (should (equal (lispm-desktop-watchdog-test--git ui-dir "rev-parse" "HEAD") ui-v1)))))

(ert-deftest lispm-desktop-watchdog-test-path-validation-and-per-component-unsuppress ()
  "Preflight rejects unmanaged/subdir paths; unsuppression is per-component."
  (lispm-desktop-watchdog-test--with-env
    ;; Outside managed root is rejected.
    (let* ((outside (file-name-as-directory (expand-file-name "other/repo" root)))
           (revs (lispm-desktop-watchdog-test--init-repo outside "x.el" "a\n" "b\n"))
           (bad-comp (list :name "other"
                           :directory (file-name-as-directory (file-truename outside))
                           :branch "refs/heads/main"
                           :from (car revs)
                           :to (cdr revs))))
      (should-error (lispm-watchdog--preflight-component bad-comp profile)
                    :type 'lispm-watchdog-preflight-error))
    ;; Subdirectory inside a repo is rejected (must equal repo root).
    (let* ((sub (file-name-as-directory (expand-file-name "sub" ui-dir)))
           (sub-comp (list :name "ui-sub" :directory sub :branch "refs/heads/main"
                           :from ui-v1 :to ui-v2)))
      (make-directory sub t)
      (should-error (lispm-watchdog--preflight-component sub-comp profile)
                    :type 'lispm-watchdog-preflight-error))
    ;; Per-component unsuppression keeps unrelated component suppressed.
    (lispm-watchdog-suppress-components comps profile)
    (should (lispm-watchdog-target-suppressed-p ui-dir ui-v2 profile))
    (should (lispm-watchdog-target-suppressed-p desktop-dir dt-v2 profile))
    (lispm-watchdog-unsuppress-components (list (car comps)) profile)
    (should-not (lispm-watchdog-target-suppressed-p ui-dir ui-v2 profile))
    (should (lispm-watchdog-target-suppressed-p desktop-dir dt-v2 profile))
    ;; Empty suppression fast path works even when system-type is simulated windows-nt.
    (lispm-watchdog-clear-suppressed profile)
    (let ((system-type 'windows-nt))
      (should-not (lispm-watchdog-target-suppressed-p ui-dir ui-v2 profile)))))

(ert-deftest lispm-desktop-watchdog-test-linux-app-update-remains-transactional ()
  "Updates carrying :app remain transactional when installer handoff is not needed."
  (lispm-desktop-watchdog-test--with-env
    (let ((updates (list (list :name "Desktop" :directory desktop-dir
                               :from dt-v1 :to dt-v2 :app t))))
      (cl-letf (((symbol-function 'lispm-desktop-update-needs-installer-p) (lambda (&rest _) nil)))
        (should (lispm-desktop-update--tx-eligible-p updates)))
      (cl-letf (((symbol-function 'lispm-desktop-update-needs-installer-p) (lambda (&rest _) t)))
        (should-not (lispm-desktop-update--tx-eligible-p updates))))))

(ert-deftest lispm-desktop-watchdog-test-pluggable-custom-backend ()
  "A custom registered backend runs full rollback and cleanup without Git."
  (lispm-desktop-watchdog-test--with-env
    (let* ((staged (file-name-as-directory (expand-file-name "sys/staged-app" root)))
           (current-gen "gen-2")
           (cleaned nil)
           (lispm-watchdog-backends (copy-sequence lispm-watchdog-backends)))
      (make-directory staged t)
      (lispm-watchdog-register-backend
       (lispm-watchdog-backend-create
        :name 'staged-dir
        :validate (lambda (comp)
                    (and (stringp (plist-get comp :from))
                         (stringp (plist-get comp :to))))
        :preflight (lambda (comp prof)
                     (unless (lispm-watchdog-under-managed-root-p
                              (plist-get comp :directory) prof)
                       (signal 'lispm-watchdog-preflight-error '("Outside root")))
                     (list :restore-to (plist-get comp :from)))
        :rollback (lambda (_comp plan)
                    (setq current-gen (plist-get plan :restore-to))
                    t)
        :cleanup (lambda (comp)
                   (setq cleaned (plist-get comp :name)))
        :at-origin-p (lambda (comp)
                       (equal current-gen (plist-get comp :from)))))
      ;; Unknown backend is rejected when constructing a new transaction...
      (should-error
       (lispm-watchdog-make-transaction
        20 (list (list :backend 'unknown-backend :directory staged :from "a" :to "b")))
       :type 'lispm-watchdog-error)
      ;; ...but an already-persisted journal with an unknown backend enters recovery-required.
      (lispm-watchdog--write-eld
       (lispm-watchdog-transaction-file profile)
       (list :schema 1 :id 19 :state 'applying :attempts 0
             :components (list (list :name "ext" :backend 'unknown-backend
                                     :directory staged :from "a" :to "b"))))
      (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
        (should-not (lispm-watchdog-early-init profile)))
      (should lispm-watchdog-recovery-active)
      (should (eq (plist-get (lispm-watchdog-read-transaction profile) :state) 'recovery-required))
      (setq lispm-watchdog-recovery-active nil)
      (let ((custom-comps (list (list :name "staged-app"
                                      :backend 'staged-dir
                                      :directory staged
                                      :from "gen-1"
                                      :to "gen-2"))))
        (lispm-watchdog-write-transaction
         (lispm-watchdog-make-transaction 20 custom-comps) profile)
        (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
          (should (lispm-watchdog-early-init profile)))
        (should (equal current-gen "gen-1"))
        (should (equal cleaned "staged-app"))
        (should (eq (plist-get (lispm-watchdog-read-transaction profile) :state) 'rolled-back))
        (should (lispm-watchdog-target-suppressed-p staged "gen-2" profile))))))

(ert-deftest lispm-desktop-watchdog-test-interrupted-rollback-cleans-stale-elc ()
  "Resuming `restoring' when HEAD is already at `:from' still cleans stale `.elc'."
  (lispm-desktop-watchdog-test--with-env
    (let ((stale-elc (expand-file-name "lispm-ui.elc" ui-dir)))
      (with-temp-file stale-elc (insert "stale bytecode"))
      (lispm-watchdog-write-transaction
       (plist-put (lispm-watchdog-make-transaction 21 comps) :state 'restoring) profile)
      (cl-letf (((symbol-function 'lispm-watchdog-eligible-boot-p) (lambda (&rest _) t)))
        (should (lispm-watchdog-early-init profile)))
      (should-not (file-exists-p stale-elc))
      (should (eq (plist-get (lispm-watchdog-read-transaction profile) :state) 'rolled-back)))))

(ert-deftest lispm-desktop-watchdog-test-fail-closed-roots-and-version-mismatch ()
  "Managed installs fail closed without roots and reject mismatched bootstrap versions."
  (let* ((isolated (file-name-as-directory (make-temp-file "lispm-no-sys-" t)))
         (lispm-watchdog-profile-directory isolated)
         (lispm-watchdog-bootstrap-installed t)
         (lispm-watchdog-bootstrap-installed-version 1)
         (lispm-watchdog-managed-roots nil))
    (unwind-protect
        (progn
          (should-not (lispm-watchdog-under-managed-root-p isolated isolated))
          (should (lispm-watchdog-bootstrap-ready-p 1))
          (should-not (lispm-watchdog-bootstrap-ready-p 2))
          ;; Pending state is treated as unresolved so a second update cannot overwrite it.
          (should (lispm-watchdog-unresolved-state-p 'pending)))
      (delete-directory isolated t))))

(ert-deftest lispm-desktop-watchdog-test-legacy-shim-no-durable-journal ()
  "Without a compatible bootstrap, mid-update failure rolls back without leaving a journal."
  (lispm-desktop-watchdog-test--with-env
    (let* ((lispm-watchdog-bootstrap-installed nil)
           (lispm-watchdog-bootstrap-installed-version nil)
           (lispm-desktop-directory desktop-dir)
           (lispm-desktop-update-file (expand-file-name "lispm-update.eld" profile))
           (lispm-desktop-update--log nil)
           (updates (list (list :name "UI" :directory ui-dir :from ui-v1 :to ui-v2 :state 'update)
                          (list :name "Desktop" :directory desktop-dir :from dt-v1 :to dt-v2 :state 'update)))
           (orig-install (symbol-function 'lispm-desktop-update--install-checkout)))
      (cl-letf (((symbol-function 'lispm-desktop-update-check-dependencies) (lambda (&rest _) t))
                ((symbol-function 'lispm-desktop-update--install-checkout)
                 (lambda (u)
                   (if (equal (plist-get u :directory) desktop-dir)
                       nil
                     (funcall orig-install u)))))
        (should-not (lispm-desktop-update-install updates)))
      ;; UI was rolled back in-process, and no durable journal was left on disk.
      (should (equal (lispm-desktop-watchdog-test--git ui-dir "rev-parse" "HEAD") ui-v1))
      (should-not (file-exists-p (lispm-watchdog-transaction-file profile))))))

(ert-deftest lispm-desktop-watchdog-test-bootstrap-copy-does-not-shadow-feature ()
  "Loading `$USER_DIR/lispm-watchdog.el' provides `lispm-watchdog-bootstrap' only."
  (let* ((tmp (file-name-as-directory (make-temp-file "lispm-wd-copy-" t)))
         (copy (expand-file-name "lispm-watchdog.el" tmp))
         (src (locate-library "lispm-desktop-watchdog.el")))
    (should src)
    (unwind-protect
        (progn
          (copy-file src copy t)
          (dlet ((features (remq 'lispm-desktop-watchdog
                                 (remq 'lispm-watchdog-bootstrap (copy-sequence features)))))
            (should-not (featurep 'lispm-desktop-watchdog))
            (load copy nil 'nomessage)
            (should (featurep 'lispm-watchdog-bootstrap))
            (should-not (featurep 'lispm-desktop-watchdog))))
      (delete-directory tmp t))))

(ert-deftest lispm-desktop-watchdog-test-recovery-ui-buttons-and-panel-state ()
  "Recovery mode renders clickable buttons and update panel reflects rollback state."
  (lispm-desktop-watchdog-test--with-env
    (lispm-watchdog-write-transaction
     (plist-put (lispm-watchdog-make-transaction 30 comps) :state 'confirmed) profile)
    (should (lispm-desktop-update-rollback-available-p))
    (lispm-watchdog-suppress-components comps profile)
    (should (= (length (lispm-desktop-update-suppressed-releases)) 2))
    (save-window-excursion
      (lispm-watchdog-enter-recovery-mode)
      (with-current-buffer "*LispM Recovery*"
        (let ((text (buffer-string)))
          (should (string-match-p "\\[Retry Rollback\\]" text))
          (should (string-match-p "\\[Dismiss & Restart\\]" text))
          (should (string-match-p "\\[Quit Emacs\\]" text))))
      (kill-buffer "*LispM Recovery*"))))

(ert-deftest lispm-desktop-watchdog-test-update-install-rollback-and-suppression ()
  "Mid-install failure rolls back earlier components and suppresses auto-reinstall."
  (lispm-desktop-watchdog-test--with-env
    (let* ((lispm-desktop-directory desktop-dir)
           (lispm-desktop-update-file (expand-file-name "lispm-update.eld" profile))
           (lispm-desktop-update--log nil)
           (lispm-desktop-update--requested nil)
           (updates (list (list :name "UI" :directory ui-dir :from ui-v1 :to ui-v2 :state 'update)
                          (list :name "Desktop" :directory desktop-dir :from dt-v1 :to dt-v2 :state 'update)))
           (lispm-desktop-update--results updates)
           (orig-install (symbol-function 'lispm-desktop-update--install-checkout)))
      (cl-letf (((symbol-function 'lispm-desktop-update-check-dependencies) (lambda (&rest _) t))
                ((symbol-function 'lispm-desktop-update--install-checkout)
                 (lambda (u)
                   (if (equal (plist-get u :directory) desktop-dir)
                       nil
                     (funcall orig-install u)))))
        ;; UI advances, Desktop fails -> UI must be rolled back to ui-v1.
        (should-not (lispm-desktop-update-install updates)))
      (should (equal (lispm-desktop-watchdog-test--git ui-dir "rev-parse" "HEAD") ui-v1))
      (should (equal (lispm-desktop-watchdog-test--git desktop-dir "rev-parse" "HEAD") dt-v1))
      (should (null lispm-desktop-update--log))
      ;; Rolled-back commits are suppressed from automatic updates...
      (should (null (lispm-desktop-update-updates)))
      ;; ...but explicit user request still sees them.
      (let ((lispm-desktop-update--requested t))
        (should (= (length (lispm-desktop-update-updates)) 2))))))

(provide 'lispm-desktop-watchdog-test)
;;; lispm-desktop-watchdog-test.el ends here
