;;; lispm-desktop-watchdog.el --- Pluggable update transaction engine and boot watchdog -*- lexical-binding: t; -*-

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

;; Independent, built-in-only transaction journal, pluggable rollback backend
;; protocol, and boot watchdog for LispM Software Update.
;;
;; Architecture:
;;   1. Backend-agnostic transaction kernel & boot watchdog:
;;      - Durable journal at `$USER_DIR/lispm-transaction.eld'
;;      - Atomic lock directory with token-verified ownership and atomic
;;        stale-lock reclamation
;;      - State machine:
;;          applying -> pending -> booting -> confirmed
;;          applying | booting | restoring -> restoring
;;            -> rolled-back | recovery-required
;;      - Suppressed failed targets (anti-loop) and standalone recovery UI
;;   2. Pluggable backend protocol (`lispm-watchdog-backend'):
;;      - Backends register under a symbol (e.g. `git-branch', `package-vc',
;;        `staged-dir') via `lispm-watchdog-register-backend'.
;;      - Built-in `git-branch' backend is registered by default so early boot
;;        works with zero external dependencies beyond built-in Emacs and Git.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst lispm-watchdog-bootstrap-version 1
  "Version of the independent boot watchdog protocol.")

(defconst lispm-watchdog-schema-version 1
  "Schema version accepted for `lispm-transaction.eld'.")

(defconst lispm-watchdog-default-max-attempts 2
  "Default number of abandoned eligible boot attempts before rollback.")

(defconst lispm-watchdog-valid-states
  '(applying pending booting confirmed restoring rolled-back recovery-required)
  "Valid transaction states in `lispm-transaction.eld'.")

(defvar lispm-watchdog-profile-directory nil
  "Original managed profile directory captured before state redirection.")

(defvar lispm-watchdog-bootstrap-installed nil
  "Non-nil when `lispm-watchdog-early-init' ran from the profile bootstrap.")

(defvar lispm-watchdog-bootstrap-installed-version nil
  "Protocol version reported by the installed profile bootstrap.")

(defvar lispm-watchdog-managed-roots nil
  "Optional list of canonical root directories permitted for rollback.
When nil, a sibling `sys/' directory next to a `user/' profile is used.")

(defvar lispm-watchdog-recovery-active nil
  "Non-nil when this boot entered recovery mode and must skip Desktop.")

(defvar lispm-watchdog--active-token nil
  "Per-attempt token owned by this Emacs process when booting a candidate.")

(defvar lispm-watchdog--boot-confirmed nil
  "Non-nil once this process has confirmed the active candidate boot.")

(defvar lispm-watchdog--recovery-reason nil
  "Human-readable reason displayed when `lispm-watchdog-recovery-active' is set.")

(defvar lispm-watchdog-git-program "git"
  "Git executable used by the built-in `git-branch' backend.")

(defvar lispm-watchdog-backends nil
  "Alist mapping backend name symbols to `lispm-watchdog-backend' structs.")

(define-error 'lispm-watchdog-error "LispM update watchdog error")
(define-error 'lispm-watchdog-preflight-error
              "LispM rollback preflight error"
              'lispm-watchdog-error)
(define-error 'lispm-watchdog-lock-error
              "LispM transaction lock busy"
              'lispm-watchdog-error)

;;;; Pluggable backend protocol

(cl-defstruct (lispm-watchdog-backend (:constructor lispm-watchdog-backend-create))
  "Pluggable transaction backend for validating and rolling back components.
NAME is a symbol identifying the backend (e.g. `git-branch', `staged-dir').
VALIDATE is `(fn COMPONENT)' returning non-nil when COMPONENT is well-formed.
PREFLIGHT is `(fn COMPONENT PROFILE-DIR)' returning a rollback plan or
signaling `lispm-watchdog-preflight-error'.
ROLLBACK is `(fn COMPONENT PLAN)' restoring COMPONENT to `:from'.
CLEANUP is `(fn COMPONENT)' performing idempotent artifact invalidation.
AT-ORIGIN-P is `(fn COMPONENT)' returning non-nil if already at `:from'."
  (name nil :type symbol)
  (validate nil)
  (preflight nil)
  (rollback nil)
  (cleanup nil)
  (at-origin-p nil))

(defun lispm-watchdog-register-backend (backend)
  "Register BACKEND (`lispm-watchdog-backend') in `lispm-watchdog-backends'."
  (cl-check-type backend lispm-watchdog-backend)
  (let ((name (lispm-watchdog-backend-name backend)))
    (unless (symbolp name)
      (signal 'lispm-watchdog-error (list "Backend name must be a symbol" name)))
    (setq lispm-watchdog-backends
          (cons (cons name backend)
                (cl-remove name lispm-watchdog-backends :key #'car :test #'eq)))
    backend))

(defun lispm-watchdog-unregister-backend (name)
  "Remove backend NAME from `lispm-watchdog-backends'."
  (setq lispm-watchdog-backends
        (cl-remove name lispm-watchdog-backends :key #'car :test #'eq)))

(defun lispm-watchdog-find-backend (name)
  "Return the registered `lispm-watchdog-backend' for NAME, or nil."
  (cdr (assq (or name 'git-branch) lispm-watchdog-backends)))

(defun lispm-watchdog-component-backend (component)
  "Return the `lispm-watchdog-backend' for COMPONENT, or signal an error."
  (let* ((name (or (plist-get component :backend) 'git-branch))
         (backend (lispm-watchdog-find-backend name)))
    (unless backend
      (signal 'lispm-watchdog-preflight-error
              (list (format "No registered watchdog backend for `%s'" name))))
    backend))

;;;; Paths and atomic file I/O

(defun lispm-watchdog-profile-directory ()
  "Return the anchored profile directory for watchdog state files."
  (file-name-as-directory
   (expand-file-name (or lispm-watchdog-profile-directory user-emacs-directory))))

(defun lispm-watchdog-transaction-file (&optional profile-dir)
  "Return the path to `lispm-transaction.eld' under PROFILE-DIR."
  (expand-file-name "lispm-transaction.eld"
                    (or profile-dir (lispm-watchdog-profile-directory))))

(defun lispm-watchdog-suppressed-file (&optional profile-dir)
  "Return the path to `lispm-rollback-suppressed.eld' under PROFILE-DIR."
  (expand-file-name "lispm-rollback-suppressed.eld"
                    (or profile-dir (lispm-watchdog-profile-directory))))

(defun lispm-watchdog-notice-file (&optional profile-dir)
  "Return the path to `lispm-rollback-notice.eld' under PROFILE-DIR."
  (expand-file-name "lispm-rollback-notice.eld"
                    (or profile-dir (lispm-watchdog-profile-directory))))

(defun lispm-watchdog-lock-directory (&optional profile-dir)
  "Return the lock directory path under PROFILE-DIR."
  (expand-file-name "lispm-transaction.lock"
                    (or profile-dir (lispm-watchdog-profile-directory))))

(defun lispm-watchdog--canonical-dir (directory)
  "Return canonical directory path for DIRECTORY without trailing slash.
Falls back to `expand-file-name' when `file-truename' is unavailable in a
simulated `windows-nt' environment on POSIX."
  (directory-file-name
   (condition-case nil
       (file-truename directory)
     (void-function (expand-file-name directory)))))

(defun lispm-watchdog--write-eld (file data &optional header)
  "Atomically write Lisp DATA to FILE with optional comment HEADER."
  (let* ((dir (file-name-directory file))
         (tmp (make-temp-file (expand-file-name ".lispm-tx-" dir))))
    (make-directory dir t)
    (unwind-protect
        (progn
          (with-temp-file tmp
            (let ((print-length nil)
                  (print-level nil))
              (when header
                (insert header "\n"))
              (prin1 data (current-buffer))
              (insert "\n")))
          (rename-file tmp file t))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(defun lispm-watchdog--read-eld (file)
  "Read Lisp data from FILE without evaluating it, or return nil."
  (when (file-readable-p file)
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (read (current-buffer)))
      (error nil))))

;;;; Cross-platform lock directory with atomic stale reclamation

(defun lispm-watchdog--pid-live-p (pid)
  "Return non-nil when numeric PID refers to a live local process."
  (and (integerp pid)
       (> pid 0)
       (if (fboundp 'process-attributes)
           (not (null (process-attributes pid)))
         t)))

(defun lispm-watchdog--lock-stale-p (lock-dir)
  "Return non-nil when LOCK-DIR belongs to a dead process or has no owner.
A lock held by a live PID is never evicted based on age alone."
  (let* ((meta (lispm-watchdog--read-eld (expand-file-name "owner.eld" lock-dir)))
         (pid (and (plistp meta) (plist-get meta :pid)))
         (attrs (file-attributes lock-dir))
         (mtime (and attrs (file-attribute-modification-time attrs))))
    (cond
     ((integerp pid) (not (lispm-watchdog--pid-live-p pid)))
     ((and mtime (> (float-time (time-subtract (current-time) mtime)) 300.0)) t)
     (t nil))))

(defun lispm-watchdog--reclaim-stale-lock (lock-dir profile-dir)
  "Atomically reclaim stale LOCK-DIR under a dedicated reclaimer mutex.
Re-checks staleness after acquiring the reclaimer mutex so a delayed
contender can never evict a fresh live lock.  Signals
`lispm-watchdog-lock-error' on contention."
  (let ((reclaim-dir (expand-file-name "lispm-transaction.reclaim.lock" profile-dir))
        (graveyard (expand-file-name
                    (format ".lispm-stale-lock-%d-%d" (emacs-pid) (random 1000000))
                    profile-dir)))
    (condition-case nil
        (make-directory reclaim-dir)
      (file-already-exists
       (signal 'lispm-watchdog-lock-error (list lock-dir))))
    (unwind-protect
        (progn
          (unless (and (file-directory-p lock-dir)
                       (lispm-watchdog--lock-stale-p lock-dir))
            (signal 'lispm-watchdog-lock-error (list lock-dir)))
          (condition-case nil
              (progn
                (rename-file lock-dir graveyard)
                (delete-directory graveyard t))
            (file-error
             (signal 'lispm-watchdog-lock-error (list lock-dir)))))
      (when (file-directory-p reclaim-dir)
        (delete-directory reclaim-dir t)))))

(defun lispm-watchdog--acquire-lock (profile-dir)
  "Acquire the installation lock in PROFILE-DIR and return `(LOCK-DIR . TOKEN)'."
  (let ((lock-dir (lispm-watchdog-lock-directory profile-dir))
        (token (format "%d-%d-%d" (emacs-pid) (floor (float-time)) (random 1000000))))
    (make-directory profile-dir t)
    (condition-case nil
        (make-directory lock-dir)
      (file-already-exists
       (unless (lispm-watchdog--lock-stale-p lock-dir)
         (signal 'lispm-watchdog-lock-error (list lock-dir)))
       (lispm-watchdog--reclaim-stale-lock lock-dir profile-dir)
       (condition-case nil
           (make-directory lock-dir)
         (file-already-exists
          (signal 'lispm-watchdog-lock-error (list lock-dir))))))
    (lispm-watchdog--write-eld
     (expand-file-name "owner.eld" lock-dir)
     (list :pid (emacs-pid) :token token :time (float-time)))
    (cons lock-dir token)))

(defun lispm-watchdog--release-lock (lock-handle)
  "Release LOCK-HANDLE only when `owner.eld' still matches its token."
  (let ((lock-dir (car-safe lock-handle))
        (token (cdr-safe lock-handle)))
    (when (and lock-dir (file-directory-p lock-dir))
      (let ((meta (lispm-watchdog--read-eld (expand-file-name "owner.eld" lock-dir))))
        (when (and (plistp meta) (equal (plist-get meta :token) token))
          (delete-directory lock-dir t))))))

(defmacro lispm-watchdog-with-lock (profile-dir &rest body)
  "Run BODY while holding the installation lock in PROFILE-DIR."
  (declare (indent 1) (debug t))
  (let ((lock (make-symbol "lock")))
    `(let ((,lock (lispm-watchdog--acquire-lock ,profile-dir)))
       (unwind-protect
           (progn ,@body)
         (lispm-watchdog--release-lock ,lock)))))

(defun lispm-watchdog-bootstrap-ready-p (&optional required-version)
  "Return non-nil when the installed bootstrap matches REQUIRED-VERSION.
REQUIRED-VERSION defaults to `lispm-watchdog-bootstrap-version'."
  (let ((expected (or required-version lispm-watchdog-bootstrap-version)))
    (and lispm-watchdog-bootstrap-installed
         (integerp lispm-watchdog-bootstrap-installed-version)
         (eql lispm-watchdog-bootstrap-installed-version expected))))

(defun lispm-watchdog-unresolved-state-p (state)
  "Return non-nil when transaction STATE represents an unresolved operation."
  (memq state '(applying pending booting restoring recovery-required)))

;;;; Pure schema validation and state transitions

(defun lispm-watchdog-full-sha-p (value)
  "Return non-nil when VALUE is a 40-character hexadecimal Git commit SHA."
  (and (stringp value)
       (= (length value) 40)
       (string-match-p "\\`[0-9a-fA-F]\\{40\\}\\'" value)))

(defun lispm-watchdog-valid-component-p (component)
  "Return non-nil when COMPONENT plist satisfies generic schema invariants.
When COMPONENT's backend is registered, its validator is also checked.
Unregistered backends remain readable so recovery can enter
`recovery-required' instead of silently ignoring an interrupted journal."
  (and (plistp component)
       (stringp (plist-get component :directory))
       (file-name-absolute-p (plist-get component :directory))
       (stringp (plist-get component :from))
       (stringp (plist-get component :to))
       (let* ((name (or (plist-get component :backend) 'git-branch))
              (backend (and (symbolp name) (lispm-watchdog-find-backend name)))
              (validator (and backend (lispm-watchdog-backend-validate backend))))
         (and (symbolp name)
              (or (null backend)
                  (null validator)
                  (funcall validator component))))))

(defun lispm-watchdog-valid-transaction-p (tx)
  "Return non-nil when TX is a well-formed transaction plist."
  (and (plistp tx)
       (eql (plist-get tx :schema) lispm-watchdog-schema-version)
       (integerp (plist-get tx :id))
       (memq (plist-get tx :state) lispm-watchdog-valid-states)
       (integerp (plist-get tx :attempts))
       (>= (plist-get tx :attempts) 0)
       (let ((components (plist-get tx :components)))
         (and (consp components)
              (seq-every-p #'lispm-watchdog-valid-component-p components)))))

(defun lispm-watchdog--plist-put-copy (plist key value)
  "Return a fresh copy of PLIST with KEY set to VALUE."
  (let ((copy (copy-sequence plist)))
    (plist-put copy key value)))

(defun lispm-watchdog-make-transaction (id components &optional max-attempts)
  "Construct a validated `applying' transaction with ID and COMPONENTS.
Optional MAX-ATTEMPTS overrides `lispm-watchdog-default-max-attempts'."
  (let ((tx (list :schema lispm-watchdog-schema-version
                  :id id
                  :state 'applying
                  :attempts 0
                  :max-attempts (or max-attempts lispm-watchdog-default-max-attempts)
                  :timestamp (format-time-string "%Y-%m-%dT%H:%M:%S%z")
                  :components (mapcar #'copy-sequence components))))
    (unless (and (lispm-watchdog-valid-transaction-p tx)
                 (seq-every-p (lambda (c)
                                (lispm-watchdog-find-backend (plist-get c :backend)))
                              components))
      (signal 'lispm-watchdog-error (list "Invalid transaction payload" tx)))
    tx))

(cl-defun lispm-watchdog-eligible-boot-p (&key (args command-line-args)
                                               (noninteractive-p noninteractive)
                                               (daemon-p (daemonp))
                                               (window-sys initial-window-system))
  "Return non-nil when this launch is an eligible main Desktop boot.
Keyword arguments ARGS, NONINTERACTIVE-P, DAEMON-P, and WINDOW-SYS default
to the current Emacs runtime state."
  (and (not noninteractive-p)
       (not daemon-p)
       (not (null window-sys))
       (not (member "--lispm-hidden" args))
       (not (member "--lispm-recovery" args))))

(defun lispm-watchdog-next-boot-action (tx eligible-p pid token &optional owner-live-fn)
  "Compute `(ACTION . UPDATED-TX)' for TX at early boot.
ELIGIBLE-P indicates whether this launch counts as a main Desktop boot.
PID and TOKEN identify this process.  OWNER-LIVE-FN checks whether a
previous booting PID is still alive (default `lispm-watchdog--pid-live-p')."
  (let* ((state (plist-get tx :state))
         (attempts (or (plist-get tx :attempts) 0))
         (max-attempts (or (plist-get tx :max-attempts)
                           lispm-watchdog-default-max-attempts))
         (owner-pid (plist-get tx :owner-pid))
         (live-p (or owner-live-fn #'lispm-watchdog--pid-live-p)))
    (pcase state
      ((or 'applying 'restoring)
       (cons 'recover (lispm-watchdog--plist-put-copy tx :state 'restoring)))
      ('recovery-required
       (cons 'recovery-screen tx))
      ((or 'confirmed 'rolled-back)
       (cons 'noop tx))
      ('pending
       (if (not eligible-p)
           (cons 'noop tx)
         (let ((next (copy-sequence tx)))
           (setq next (plist-put next :state 'booting))
           (setq next (plist-put next :attempts (1+ attempts)))
           (setq next (plist-put next :owner-pid pid))
           (setq next (plist-put next :token token))
           (cons 'boot next))))
      ('booting
       (cond
        ((not eligible-p)
         (cons 'noop tx))
        ((and (integerp owner-pid)
              (not (eql owner-pid pid))
              (funcall live-p owner-pid))
         (cons 'defer tx))
        ((< attempts max-attempts)
         (let ((next (copy-sequence tx)))
           (setq next (plist-put next :attempts (1+ attempts)))
           (setq next (plist-put next :owner-pid pid))
           (setq next (plist-put next :token token))
           (cons 'boot next)))
        (t
         (let ((next (copy-sequence tx)))
           (setq next (plist-put next :state 'restoring))
           (setq next (plist-put next :reason
                                 (format "Startup did not complete after %d attempts"
                                         attempts)))
           (cons 'recover next)))))
      (_ (cons 'noop tx)))))

;;;; Managed root validation (shared by backends)

(defun lispm-watchdog--effective-managed-roots (&optional profile-dir)
  "Return canonical managed root directories for PROFILE-DIR, or nil."
  (cond
   (lispm-watchdog-managed-roots
    (mapcar (lambda (root)
              (file-name-as-directory (lispm-watchdog--canonical-dir root)))
            lispm-watchdog-managed-roots))
   (t
    (let* ((prof (directory-file-name (or profile-dir (lispm-watchdog-profile-directory))))
           (base (file-name-nondirectory prof))
           (sys (expand-file-name "../sys" prof)))
      (when (and (equal base "user") (file-directory-p sys))
        (list (file-name-as-directory (lispm-watchdog--canonical-dir sys))))))))

(defun lispm-watchdog-under-managed-root-p (directory &optional profile-dir)
  "Return non-nil when DIRECTORY is inside an allowed managed root.
Fails closed when `lispm-watchdog-bootstrap-installed' is non-nil and no
managed root can be resolved."
  (let ((roots (lispm-watchdog--effective-managed-roots profile-dir)))
    (cond
     (roots
      (let ((canon (file-name-as-directory (lispm-watchdog--canonical-dir directory))))
        (seq-some (lambda (root) (string-prefix-p root canon)) roots)))
     (lispm-watchdog-bootstrap-installed nil)
     (t t))))

;;;; Built-in `git-branch' backend (built-in Emacs + local Git only)

(defun lispm-watchdog--git-raw (directory &rest args)
  "Run Git with ARGS in DIRECTORY and return `(EXIT-CODE . STDOUT)'."
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory (expand-file-name directory)))
          (process-environment
           (append '("GIT_TERMINAL_PROMPT=0" "LC_ALL=C") process-environment)))
      (let ((status (apply #'call-process lispm-watchdog-git-program nil t nil args)))
        (cons status (buffer-string))))))

(defun lispm-watchdog--git (directory &rest args)
  "Run Git with ARGS in DIRECTORY and return trimmed stdout, or signal."
  (pcase-let ((`(,status . ,out) (apply #'lispm-watchdog--git-raw directory args)))
    (if (eql status 0)
        (string-trim out)
      (signal 'lispm-watchdog-preflight-error
              (list (format "git %s failed in %s: %s"
                            (mapconcat #'identity args " ")
                            directory
                            (string-trim out)))))))

(defun lispm-watchdog--path-collision-p (paths local ignore-case)
  "Return non-nil if LOCAL collides with any path in PATHS.
When IGNORE-CASE is non-nil, compare paths case-insensitively."
  (let ((case-fold-search ignore-case)
        (prefix (concat local "/")))
    (seq-some
     (lambda (path)
       (or (if ignore-case
               (eq t (compare-strings path nil nil local nil nil t))
             (string= path local))
           (string-prefix-p prefix path ignore-case)
           (string-prefix-p (concat path "/") local ignore-case)))
     paths)))

(defun lispm-watchdog--tree-el-sources (directory revs)
  "Return a hash table of `.el' paths tracked in REVS of DIRECTORY."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (rev (delete-dups (delq nil revs)))
      (let ((res (lispm-watchdog--git-raw
                  directory "ls-tree" "-rz" "--name-only" "--full-tree" rev)))
        (when (eql (car res) 0)
          (dolist (path (split-string (cdr res) "\0" t))
            (when (string-suffix-p ".el" path)
              (puthash path t table))))))
    table))

(defun lispm-watchdog-invalidate-owned-elc (directory &optional revs)
  "Remove untracked `.elc' files in DIRECTORY owned by Git trees REVS.
REVS defaults to `(list \"HEAD\")'.  Only untracked `.elc' files whose
corresponding `.el' path appears in REVS are removed; tracked `.elc'
files and user-owned untracked `.el'/`.elc' pairs are preserved."
  (let* ((owned (lispm-watchdog--tree-el-sources directory (or revs '("HEAD"))))
         (res (lispm-watchdog--git-raw directory "ls-files" "--others" "-z"))
         (untracked (when (eql (car res) 0)
                      (split-string (cdr res) "\0" t)))
         (removed nil))
    (dolist (rel untracked)
      (when (string-suffix-p ".elc" rel)
        (let ((el-rel (substring rel 0 -1))
              (elc (expand-file-name rel directory)))
          (when (and (gethash el-rel owned) (file-exists-p elc))
            (delete-file elc)
            (push rel removed)))))
    (nreverse removed)))

(defun lispm-watchdog--git-validate (component)
  "Validate `git-branch' COMPONENT fields."
  (and (lispm-watchdog-full-sha-p (plist-get component :from))
       (lispm-watchdog-full-sha-p (plist-get component :to))
       (let ((branch (plist-get component :branch)))
         (or (null branch)
             (and (stringp branch)
                  (string-prefix-p "refs/heads/" branch))))))

(defun lispm-watchdog--git-preflight (component &optional profile-dir)
  "Preflight `git-branch' COMPONENT for guarded rollback."
  (let* ((dir (plist-get component :directory))
         (from (plist-get component :from))
         (to (plist-get component :to))
         (expected-branch (plist-get component :branch)))
    (unless (and (stringp dir) (file-directory-p dir))
      (signal 'lispm-watchdog-preflight-error
              (list (format "Directory missing: %s" dir))))
    (unless (lispm-watchdog-under-managed-root-p dir profile-dir)
      (signal 'lispm-watchdog-preflight-error
              (list (format "Directory %s is outside managed roots" dir))))
    (when (and lispm-watchdog-bootstrap-installed (null expected-branch))
      (signal 'lispm-watchdog-preflight-error
              (list (format "%s lacks required branch identity" dir))))
    (let* ((root (lispm-watchdog--git dir "rev-parse" "--show-toplevel"))
           (head (lispm-watchdog--git root "rev-parse" "HEAD"))
           (branch-res (lispm-watchdog--git-raw root "symbolic-ref" "-q" "HEAD"))
           (current-branch (when (eql (car branch-res) 0)
                             (string-trim (cdr branch-res)))))
      (unless (file-equal-p root dir)
        (signal 'lispm-watchdog-preflight-error
                (list (format "%s is not the Git repository root (%s)" dir root))))
      (unless (member head (list from to))
        (signal 'lispm-watchdog-preflight-error
                (list (format "%s moved outside transaction (HEAD=%s)" root head))))
      (when (and expected-branch (not (equal current-branch expected-branch)))
        (signal 'lispm-watchdog-preflight-error
                (list (format "%s branch changed (expected %s, found %s)"
                              root expected-branch (or current-branch "detached")))))
      (unless (string-empty-p
               (lispm-watchdog--git root "status" "--porcelain"
                                    "--untracked-files=no" "--ignore-submodules=none"))
        (signal 'lispm-watchdog-preflight-error
                (list (format "%s has tracked local changes" root))))
      (let* ((target (lispm-watchdog--git root "rev-parse" "--verify" "--end-of-options"
                                          (concat from "^{commit}")))
             (icase (equal (cdr (lispm-watchdog--git-raw root "config" "--bool" "core.ignorecase"))
                           "true\n"))
             (paths (split-string
                     (cdr (lispm-watchdog--git-raw root "ls-tree" "-rz" "--name-only"
                                                   "--full-tree" target))
                     "\0" t))
             (untracked (split-string
                         (cdr (lispm-watchdog--git-raw root "ls-files" "--others" "-z"))
                         "\0" t)))
        (dolist (local untracked)
          (when (lispm-watchdog--path-collision-p paths local icase)
            (signal 'lispm-watchdog-preflight-error
                    (list (format "Local file %s in %s collides with %s"
                                  local root target)))))
        (list :root root :head head :from target :to to)))))

(defun lispm-watchdog--git-rollback (_component plan)
  "Roll back a `git-branch' repository according to PLAN."
  (let ((root (plist-get plan :root))
        (head (plist-get plan :head))
        (from (plist-get plan :from)))
    (unless (equal head from)
      (lispm-watchdog--git root "reset" "--keep" "--quiet" from)
      (let ((after (lispm-watchdog--git root "rev-parse" "HEAD")))
        (unless (equal after from)
          (signal 'lispm-watchdog-preflight-error
                  (list (format "%s failed to reach %s (at %s)"
                                root from after))))))
    t))

(defun lispm-watchdog--git-cleanup (component)
  "Invalidate owned untracked `.elc' files for `git-branch' COMPONENT."
  (let ((dir (plist-get component :directory))
        (from (plist-get component :from))
        (to (plist-get component :to)))
    (when (and (stringp dir) (file-directory-p dir))
      (let ((root (lispm-watchdog--git dir "rev-parse" "--show-toplevel")))
        (unless (file-equal-p root dir)
          (signal 'lispm-watchdog-preflight-error
                  (list (format "%s is not the Git repository root (%s)" dir root))))
        (lispm-watchdog-invalidate-owned-elc root (list from to))))))

(defun lispm-watchdog--git-at-origin-p (component)
  "Return non-nil when `git-branch' COMPONENT is already at `:from'."
  (let* ((dir (plist-get component :directory))
         (res (and (stringp dir) (file-directory-p dir)
                   (lispm-watchdog--git-raw dir "rev-parse" "HEAD"))))
    (and (eql (car-safe res) 0)
         (equal (string-trim (cdr res)) (plist-get component :from)))))

(lispm-watchdog-register-backend
 (lispm-watchdog-backend-create
  :name 'git-branch
  :validate #'lispm-watchdog--git-validate
  :preflight #'lispm-watchdog--git-preflight
  :rollback #'lispm-watchdog--git-rollback
  :cleanup #'lispm-watchdog--git-cleanup
  :at-origin-p #'lispm-watchdog--git-at-origin-p))

;;;; Backend-dispatched rollback orchestration

(defun lispm-watchdog--preflight-component (component &optional profile-dir)
  "Preflight COMPONENT through its registered backend under PROFILE-DIR."
  (let ((backend (lispm-watchdog-component-backend component)))
    (funcall (lispm-watchdog-backend-preflight backend) component profile-dir)))

(defun lispm-watchdog--all-at-origin-p (components &optional profile-dir)
  "Return non-nil when every component is under managed roots and at `:from'."
  (seq-every-p
   (lambda (comp)
     (and (lispm-watchdog-under-managed-root-p (plist-get comp :directory) profile-dir)
          (let* ((backend (lispm-watchdog-component-backend comp))
                 (fn (lispm-watchdog-backend-at-origin-p backend)))
            (and fn (funcall fn comp)))))
   components))

(defun lispm-watchdog--cleanup-components (components &optional profile-dir)
  "Run idempotent artifact cleanup on all COMPONENTS under managed roots."
  (dolist (comp components)
    (let ((dir (plist-get comp :directory)))
      (unless (lispm-watchdog-under-managed-root-p dir profile-dir)
        (signal 'lispm-watchdog-preflight-error
                (list (format "Directory %s is outside managed roots" dir))))
      (when-let* ((backend (lispm-watchdog-component-backend comp))
                  (cleanup (lispm-watchdog-backend-cleanup backend)))
        (funcall cleanup comp)))))

(defun lispm-watchdog-rollback-components (components &optional profile-dir)
  "Preflight and roll back all COMPONENTS in reverse order via their backends.
PROFILE-DIR anchors managed-root validation.  Returns t when every
component is restored and cleaned up, or signals
`lispm-watchdog-preflight-error' before mutating any component."
  (let ((steps (mapcar (lambda (comp)
                         (let ((backend (lispm-watchdog-component-backend comp)))
                           (list backend
                                 comp
                                 (funcall (lispm-watchdog-backend-preflight backend)
                                          comp profile-dir))))
                       components)))
    (dolist (step (nreverse steps))
      (pcase-let ((`(,backend ,comp ,plan) step))
        (funcall (lispm-watchdog-backend-rollback backend) comp plan)
        (when-let* ((cleanup (lispm-watchdog-backend-cleanup backend)))
          (funcall cleanup comp))))
    t))

;;;; Suppressed failed targets (anti-loop)

(defun lispm-watchdog-suppressed-targets (&optional profile-dir)
  "Return the alist of suppressed `(DIRECTORY . TARGET-ID)' entries."
  (let ((data (lispm-watchdog--read-eld (lispm-watchdog-suppressed-file profile-dir))))
    (if (listp data) data nil)))

(defun lispm-watchdog-suppress-components (components &optional profile-dir)
  "Record COMPONENTS' `:to' revisions so auto-update will not reinstall them."
  (let ((existing (lispm-watchdog-suppressed-targets profile-dir)))
    (dolist (comp components)
      (let* ((dir (lispm-watchdog--canonical-dir (plist-get comp :directory)))
             (to (plist-get comp :to)))
        (setq existing (cons (cons dir to)
                             (cl-remove dir existing :key #'car :test #'equal)))))
    (lispm-watchdog--write-eld
     (lispm-watchdog-suppressed-file profile-dir)
     existing
     ";; Revisions suppressed after automatic update rollback.")
    existing))

(defun lispm-watchdog-unsuppress-components (components &optional profile-dir)
  "Clear suppression entries only for directories present in COMPONENTS."
  (let ((existing (lispm-watchdog-suppressed-targets profile-dir)))
    (when existing
      (let* ((dirs (mapcar (lambda (comp)
                             (lispm-watchdog--canonical-dir (plist-get comp :directory)))
                           components))
             (remaining (seq-remove (lambda (entry) (member (car entry) dirs)) existing)))
        (if remaining
            (lispm-watchdog--write-eld
             (lispm-watchdog-suppressed-file profile-dir)
             remaining
             ";; Revisions suppressed after automatic update rollback.")
          (lispm-watchdog-clear-suppressed profile-dir))
        remaining))))

(defun lispm-watchdog-target-suppressed-p (directory target &optional profile-dir)
  "Return non-nil when TARGET revision for DIRECTORY is suppressed."
  (when-let* ((targets (lispm-watchdog-suppressed-targets profile-dir))
              ((and (stringp directory) (stringp target) (file-exists-p directory))))
    (let* ((key (lispm-watchdog--canonical-dir directory))
           (entry (assoc key targets)))
      (and entry (equal (cdr entry) target)))))

(defun lispm-watchdog-clear-suppressed (&optional profile-dir)
  "Clear suppressed rollback targets under PROFILE-DIR."
  (let ((file (lispm-watchdog-suppressed-file profile-dir)))
    (when (file-exists-p file)
      (delete-file file))))

;;;; Transaction persistence & recovery execution

(defun lispm-watchdog-read-transaction (&optional profile-dir)
  "Read and validate `lispm-transaction.eld' under PROFILE-DIR, or nil."
  (let ((tx (lispm-watchdog--read-eld (lispm-watchdog-transaction-file profile-dir))))
    (when (lispm-watchdog-valid-transaction-p tx)
      tx)))

(defun lispm-watchdog-write-transaction (tx &optional profile-dir)
  "Validate and atomically write TX to `lispm-transaction.eld'."
  (unless (lispm-watchdog-valid-transaction-p tx)
    (signal 'lispm-watchdog-error (list "Refusing to write invalid transaction" tx)))
  (lispm-watchdog--write-eld
   (lispm-watchdog-transaction-file profile-dir)
   tx
   ";; LispM Software Update transaction journal (read as data only).")
  tx)

(defun lispm-watchdog--execute-recovery (tx profile-dir)
  "Attempt full guarded rollback for TX under PROFILE-DIR.
Always runs backend artifact cleanup even when all components are already
at `:from' so an interrupted rollback cannot leave stale artifacts behind."
  (let ((restoring (lispm-watchdog--plist-put-copy tx :state 'restoring))
        (components (plist-get tx :components)))
    (lispm-watchdog-write-transaction restoring profile-dir)
    (condition-case err
        (progn
          (if (lispm-watchdog--all-at-origin-p components profile-dir)
              (lispm-watchdog--cleanup-components components profile-dir)
            (lispm-watchdog-rollback-components components profile-dir))
          (lispm-watchdog-suppress-components components profile-dir)
          (let ((done (copy-sequence restoring)))
            (setq done (plist-put done :state 'rolled-back))
            (setq done (plist-put done :recovered-at
                                  (format-time-string "%Y-%m-%dT%H:%M:%S%z")))
            (lispm-watchdog-write-transaction done profile-dir)
            (lispm-watchdog--write-eld
             (lispm-watchdog-notice-file profile-dir)
             (list :id (plist-get done :id)
                   :reason (or (plist-get done :reason) "Update rollback completed")
                   :timestamp (plist-get done :recovered-at))
             ";; Notice of automatic Software Update rollback.")
            done))
      (lispm-watchdog-error
       (let ((failed (copy-sequence restoring)))
         (setq failed (plist-put failed :state 'recovery-required))
         (setq failed (plist-put failed :recovery-error (error-message-string err)))
         (lispm-watchdog-write-transaction failed profile-dir)
         failed)))))

;;;; Boot lifecycle API (called from $USER_DIR/early-init.el and Desktop)

(defun lispm-watchdog-early-init (&optional profile-dir)
  "Run the independent boot watchdog before Desktop early-init loads.
Anchors PROFILE-DIR, processes pending or interrupted transactions, and
sets `lispm-watchdog-recovery-active' when Desktop must not load."
  (setq lispm-watchdog-profile-directory
        (file-name-as-directory
         (expand-file-name
          (or profile-dir
              (and load-file-name (file-name-directory load-file-name))
              user-emacs-directory)))
        lispm-watchdog-bootstrap-installed t
        lispm-watchdog-bootstrap-installed-version lispm-watchdog-bootstrap-version
        lispm-watchdog-recovery-active nil
        lispm-watchdog--active-token nil
        lispm-watchdog--boot-confirmed nil
        lispm-watchdog--recovery-reason nil)
  (let ((dir (lispm-watchdog-profile-directory)))
    (when (member "--lispm-recovery" command-line-args)
      (setq lispm-watchdog-recovery-active t
            lispm-watchdog--recovery-reason "Started with --lispm-recovery"))
    (unless lispm-watchdog-recovery-active
      (condition-case nil
          (lispm-watchdog-with-lock dir
            (when-let* ((tx (lispm-watchdog-read-transaction dir)))
              (let* ((eligible (lispm-watchdog-eligible-boot-p))
                     (token (format "%d-%d" (emacs-pid) (floor (float-time))))
                     (decision (lispm-watchdog-next-boot-action
                                tx eligible (emacs-pid) token))
                     (action (car decision))
                     (next-tx (cdr decision)))
                (pcase action
                  ('boot
                   (if (seq-every-p (lambda (c)
                                      (lispm-watchdog-find-backend (plist-get c :backend)))
                                    (plist-get next-tx :components))
                       (progn
                         (lispm-watchdog-write-transaction next-tx dir)
                         (setq lispm-watchdog--active-token token)
                         (add-hook 'kill-emacs-hook #'lispm-watchdog-report-neutral-exit 10))
                     (let ((failed (copy-sequence next-tx)))
                       (setq failed (plist-put failed :state 'recovery-required))
                       (setq failed (plist-put failed :recovery-error
                                               "Transaction references an unregistered backend"))
                       (lispm-watchdog-write-transaction failed dir)
                       (setq lispm-watchdog-recovery-active t
                             lispm-watchdog--recovery-reason
                             (plist-get failed :recovery-error)))))
                  ('recover
                   (let ((final (lispm-watchdog--execute-recovery next-tx dir)))
                     (when (eq (plist-get final :state) 'recovery-required)
                       (setq lispm-watchdog-recovery-active t
                             lispm-watchdog--recovery-reason
                             (plist-get final :recovery-error)))))
                  ('recovery-screen
                   (setq lispm-watchdog-recovery-active t
                         lispm-watchdog--recovery-reason
                         (or (plist-get next-tx :recovery-error)
                             (plist-get next-tx :reason)
                             "Manual recovery required")))))))
        (lispm-watchdog-lock-error
         (when-let* ((tx (lispm-watchdog-read-transaction dir)))
           (when (memq (plist-get tx :state) '(applying restoring recovery-required))
             (setq lispm-watchdog-recovery-active t
                   lispm-watchdog--recovery-reason
                   "Another LispM update or recovery is currently in progress")))))))
  (not lispm-watchdog-recovery-active))

(defun lispm-watchdog-confirm-boot (&optional profile-dir)
  "Confirm the active candidate boot owned by this Emacs process.
Idempotent: safe to call more than once (e.g. across setup retries)."
  (when (and lispm-watchdog--active-token (not lispm-watchdog--boot-confirmed))
    (let ((dir (or profile-dir (lispm-watchdog-profile-directory))))
      (condition-case nil
          (lispm-watchdog-with-lock dir
            (when-let* ((tx (lispm-watchdog-read-transaction dir)))
              (when (and (eq (plist-get tx :state) 'booting)
                         (equal (plist-get tx :token) lispm-watchdog--active-token))
                (let ((done (copy-sequence tx)))
                  (setq done (plist-put done :state 'confirmed))
                  (setq done (plist-put done :confirmed-at
                                        (format-time-string "%Y-%m-%dT%H:%M:%S%z")))
                  (lispm-watchdog-write-transaction done dir)
                  (setq lispm-watchdog--boot-confirmed t)))))
        (lispm-watchdog-lock-error nil))))
  lispm-watchdog--boot-confirmed)

(defun lispm-watchdog-report-neutral-exit (&optional profile-dir)
  "Release this process's boot claim without counting it as a failure.
Used when authentication is cancelled or the user quits intentionally."
  (when (and lispm-watchdog--active-token (not lispm-watchdog--boot-confirmed))
    (let ((dir (or profile-dir (lispm-watchdog-profile-directory))))
      (condition-case nil
          (lispm-watchdog-with-lock dir
            (when-let* ((tx (lispm-watchdog-read-transaction dir)))
              (when (and (eq (plist-get tx :state) 'booting)
                         (equal (plist-get tx :token) lispm-watchdog--active-token))
                (let ((reset (copy-sequence tx))
                      (attempts (max 0 (1- (or (plist-get tx :attempts) 1)))))
                  (setq reset (plist-put reset :state 'pending))
                  (setq reset (plist-put reset :attempts attempts))
                  (setq reset (plist-put reset :owner-pid nil))
                  (setq reset (plist-put reset :token nil))
                  (lispm-watchdog-write-transaction reset dir)
                  (setq lispm-watchdog--active-token nil)))))
        (lispm-watchdog-lock-error nil)))))

(defun lispm-watchdog-report-startup-failure (reason &optional profile-dir)
  "Mark the active candidate boot for rollback after explicit failure REASON."
  (when (and lispm-watchdog--active-token (not lispm-watchdog--boot-confirmed))
    (let ((dir (or profile-dir (lispm-watchdog-profile-directory))))
      (condition-case nil
          (lispm-watchdog-with-lock dir
            (when-let* ((tx (lispm-watchdog-read-transaction dir)))
              (when (and (eq (plist-get tx :state) 'booting)
                         (equal (plist-get tx :token) lispm-watchdog--active-token))
                (let ((failing (copy-sequence tx)))
                  (setq failing (plist-put failing :state 'restoring))
                  (setq failing (plist-put failing :reason
                                           (format "Core startup failed: %s" reason)))
                  (lispm-watchdog-write-transaction failing dir)
                  (setq lispm-watchdog--active-token nil)))))
        (lispm-watchdog-lock-error nil)))))

(defun lispm-watchdog-consume-rollback-notice (&optional profile-dir)
  "Read and remove `lispm-rollback-notice.eld' under PROFILE-DIR, or nil."
  (let* ((file (lispm-watchdog-notice-file profile-dir))
         (notice (lispm-watchdog--read-eld file)))
    (when (file-exists-p file)
      (delete-file file))
    notice))

;;;; Standalone recovery UI (works without loading Desktop)

(defun lispm-watchdog-recovery-retry ()
  "Retry guarded rollback for the current transaction and restart Emacs."
  (interactive)
  (let* ((dir (lispm-watchdog-profile-directory))
         (tx (lispm-watchdog-read-transaction dir)))
    (unless tx
      (user-error "No active LispM update transaction found in %s" dir))
    (let ((final (lispm-watchdog-with-lock dir
                   (lispm-watchdog--execute-recovery tx dir))))
      (if (eq (plist-get final :state) 'rolled-back)
          (progn
            (message "LispM rollback succeeded; restarting...")
            (restart-emacs))
        (setq lispm-watchdog--recovery-reason (plist-get final :recovery-error))
        (lispm-watchdog-enter-recovery-mode)
        (message "Rollback still blocked: %s" lispm-watchdog--recovery-reason)))))

(defun lispm-watchdog-recovery-dismiss ()
  "Clear `recovery-required' state and restart Emacs."
  (interactive)
  (let ((dir (lispm-watchdog-profile-directory)))
    (lispm-watchdog-with-lock dir
      (when-let* ((tx (lispm-watchdog-read-transaction dir)))
        (lispm-watchdog-write-transaction
         (lispm-watchdog--plist-put-copy tx :state 'confirmed) dir))))
  (restart-emacs))

(defun lispm-watchdog-enter-recovery-mode ()
  "Display the independent `*LispM Recovery*' buffer without loading Desktop."
  (interactive)
  (let* ((dir (lispm-watchdog-profile-directory))
         (tx (lispm-watchdog-read-transaction dir))
         (buf (get-buffer-create "*LispM Recovery*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "LispM Update Recovery\n")
        (insert "=====================\n\n")
        (insert (format "Profile directory: %s\n" dir))
        (insert (format "Transaction state: %s\n" (or (plist-get tx :state) 'none)))
        (when lispm-watchdog--recovery-reason
          (insert (format "Reason: %s\n" lispm-watchdog--recovery-reason)))
        (insert "\n")
        (when-let* ((comps (plist-get tx :components)))
          (insert "Components in transaction:\n")
          (dolist (c comps)
            (let ((from (plist-get c :from))
                  (to (plist-get c :to)))
              (insert (format "  - %s [%s] (%s): %s -> %s\n"
                              (or (plist-get c :name) "component")
                              (or (plist-get c :backend) 'git-branch)
                              (plist-get c :directory)
                              (substring from 0 (min 7 (length from)))
                              (substring to 0 (min 7 (length to)))))))
          (insert "\n"))
        (insert "Actions:\n  ")
        (insert-text-button
         "[Retry Rollback]"
         'action (lambda (_btn) (lispm-watchdog-recovery-retry))
         'follow-link t
         'help-echo "Retry guarded rollback after fixing dirty files")
        (insert "  ")
        (insert-text-button
         "[Dismiss & Restart]"
         'action (lambda (_btn) (lispm-watchdog-recovery-dismiss))
         'follow-link t
         'help-echo "Dismiss recovery state and restart Emacs")
        (insert "  ")
        (insert-text-button
         "[Quit Emacs]"
         'action (lambda (_btn) (save-buffers-kill-emacs))
         'follow-link t
         'help-echo "Quit Emacs")
        (insert "\n\nCommands:\n")
        (insert "  M-x lispm-watchdog-recovery-retry   - Retry rollback after fixing dirty files\n")
        (insert "  M-x lispm-watchdog-recovery-dismiss - Dismiss recovery state and restart\n")
        (insert "  C-x C-c                             - Quit Emacs\n")
        (goto-char (point-min)))
      (special-mode))
    (switch-to-buffer buf)))

(if (and load-file-name
         (equal (file-name-nondirectory load-file-name) "lispm-watchdog.el"))
    (provide 'lispm-watchdog-bootstrap)
  (provide 'lispm-desktop-watchdog))
;;; lispm-desktop-watchdog.el ends here
