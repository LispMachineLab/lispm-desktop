;;; lispm-desktop-update.el --- Software Update: keeping LispM up to date  -*- lexical-binding: t; -*-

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

;; LispM runs from git checkouts: lispm-desktop, lispm-agent,
;; lispm-browser and lispm-kit, and lispm-kernel once asked for, side by
;; side in ~/.lispm as install.sh made them, or wherever a developer keeps
;; them; or from packages package-vc installed from git, as the desktop
;; installs a project it finds no checkout of (lispm-desktop-deps.el).  Each
;; project releases its versions as tags of its main branch, v0.2.0 and
;; on, and Software Update keeps each at the latest release, as running
;; install.sh again does:
;;
;;   checking    fetches each checkout's branch, with the tags of its
;;               commits, in the background and lists what the latest
;;               release brings; nothing changes yet.  A checkout cloned
;;               shallow stays so: only the commits since the release
;;               before its own are fetched
;;   installing  moves each checkout on to its latest release, as LispM
;;               quits, so that the code running never mixes old files
;;               and new; restarting LispM installs at once.  A package
;;               is checked out at its release and built again in an
;;               Emacs of its own, as the App Store updates its own;
;;               packages go first, and while one of them fails the
;;               checkouts wait, for a release of one project may need
;;               another's, as the desktop's 0.9.0 needs the agent's 0.4.0
;;
;; A checkout holding its latest release, or newer commits, as a
;; developer's on the tip of main, is up to date.  One with changes or
;; commits of its own, or on no branch, is left as it is, as install.sh
;; leaves it; a package on no branch follows its origin's main.  A
;; package from the package archives is the package manager's to update.
;; An update to LispM.app
;; itself (install.sh, or macos/ of lispm-desktop) is installed by
;; install.sh, run once LispM has quit; it opens LispM again when done.
;;
;; git runs in the background, in lispm-kernel when it runs (`lispm-exec'),
;; but for installing, which LispM waits for as it quits.
;;
;; Software Update checks by itself every day or every week
;; (`lispm-desktop-update-check-automatically',
;; `lispm-desktop-update-schedule').  What it
;; finds is installed the next time LispM quits
;; (`lispm-desktop-update-install-automatically'); when that is off, or
;; when the update needs install.sh, it asks first.  Its control panel is
;; Software Update, in Control Panels; `lispm-desktop-update-now' checks
;; at once and offers to restart into what it finds.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-store-installer)
(require 'lispm-desktop-update-safety)
(require 'lispm-desktop-update-clean)
(require 'lispm-desktop-watchdog)
(require 'lispm-ui-frp)
(require 'lispm-exec)

(declare-function lispm-desktop-kernel-exec "lispm-desktop-kernel" (program args callback &rest keys))

(declare-function lispm-ui-alert "lispm-ui-ask" (icon message buttons &optional detail))
(declare-function lispm-ui-popup-available-p "lispm-ui-popup" ())
(declare-function lispm-desktop-assistant-ensure-progress "lispm-desktop-assistant" (&optional status))
(declare-function lispm-desktop-assistant-confirm-update "lispm-desktop-assistant" (template &rest args))
(declare-function lispm-desktop-assistant--focus-mode-p "lispm-desktop-assistant" ())
(declare-function lispm-desktop-assistant--tty-alert "lispm-desktop-assistant" (icon message buttons &optional detail))
(declare-function lispm-desktop-auth-prompt-active-p "lispm-desktop-auth" ())
(defvar lispm-desktop-setup--in-progress)
(declare-function lispm-desktop-assistant-progress "lispm-desktop-assistant" (done total stage))
(declare-function lispm-desktop-assistant--visible-p "lispm-desktop-assistant" ())
(declare-function lispm-desktop-assistant--tr-status "lispm-desktop-assistant" (status &rest args))

(defgroup lispm-desktop-update nil
  "Software Update: keeping LispM up to date."
  :group 'lispm-desktop
  :prefix "lispm-desktop-update-")

(defcustom lispm-desktop-update-check-automatically t
  "Non-nil means Software Update checks for updates by itself, as often as
`lispm-desktop-update-schedule' says."
  :type 'boolean
  :group 'lispm-desktop-update)

(defcustom lispm-desktop-update-schedule 'daily
  "How often Software Update checks by itself: `daily' or `weekly'."
  :type '(choice (const :tag "Every day" daily)
                 (const :tag "Every week" weekly))
  :group 'lispm-desktop-update)

(defcustom lispm-desktop-update-install-automatically nil
  "Non-nil means updates found are installed when LispM quits, without
asking, and run from its next start.  nil means Software Update asks
first, and installs when told to."
  :type 'boolean
  :group 'lispm-desktop-update)

(defcustom lispm-desktop-update-channel
  (if (equal (getenv "LISPM_CHANNEL") "beta") 'beta 'stable)
  "Release channel Software Update follows: `stable' or `beta'.
On `stable', only tags of the form `vX.Y.Z' are installed.
On `beta', pre-release tags `vX.Y.Z-beta.N' are installed ahead of the
matching `vX.Y.Z' stable release."
  :type '(choice (const :tag "Stable" stable)
                 (const :tag "Beta" beta))
  :group 'lispm-desktop-update)

(defcustom lispm-desktop-update-file (locate-user-emacs-file "lispm-update.eld")
  "File Software Update keeps when it last checked and its log in."
  :type 'file
  :group 'lispm-desktop-update)

(defconst lispm-desktop-update-projects
  '(("LispM Desktop" . "lispm-desktop-core.el")
    ("LispM Agent" . "lispm.el")
    ("LispM Browser" . "lispm-browser.el")
    ("LispM UI" . "lispm-ui.el")
    ("LispM Kernel" . "lispm-kernel.el"))
  "The LispM projects Software Update keeps up to date: (NAME . FILE), FILE
a file of the project's sources, in its lisp/ directory or at its top,
as `locate-library' finds it.")

(defconst lispm-desktop-update-release-regexp
  "\\`v\\([0-9]+\\.[0-9]+\\.[0-9]+\\)\\'"
  "What the tag of a stable release is: v and its version, as v0.2.0.
A tag with more, as v0.3.0-rc1, is no stable release.")

(defconst lispm-desktop-update-beta-regexp
  "\\`v\\([0-9]+\\.[0-9]+\\.[0-9]+\\(?:-beta\\.\\(?:0\\|[1-9][0-9]*\\)\\)?\\)\\'"
  "What the tag of a release on the `beta' channel is: vX.Y.Z or vX.Y.Z-beta.N.")

(defconst lispm-desktop-update-log-size 100
  "How many installs the log keeps.")

(defvar lispm-desktop-update--checking nil
  "Non-nil while Software Update checks.")

(defvar lispm-desktop-update--waiting nil
  "Functions to call with the updates found once the check running ends.")

(defvar lispm-desktop-update--checked nil
  "When Software Update last checked, or nil.")

(defvar lispm-desktop-update--results nil
  "What the last check found, a plist a checkout, see
`lispm-desktop-update--check-checkout'.")

(defvar lispm-desktop-update--log nil
  "The installs, the latest first: (TIME NAME FROM TO CHANGES).")

(defvar lispm-desktop-update--announced nil
  "The commits the last announcement told of, so that it is made once.")

(defvar lispm-desktop-update--announced-kept nil
  "Release commits already mentioned once for checkouts kept at their commit.")

(defvar lispm-desktop-update--requested nil
  "Non-nil once installing as LispM quits was asked for, even with
`lispm-desktop-update-install-automatically' off.")

(defvar lispm-desktop-update--reopen nil
  "Non-nil when install.sh, run as LispM quits, opens LispM after.")

(defvar lispm-desktop-update--installed nil
  "The checkouts and what each holds, once worked out, see
`lispm-desktop-update-installed'.")

(defvar lispm-desktop-update--installed-generation 0
  "Counts the times `lispm-desktop-update--installed' was forgotten, so
that what was worked out before is not kept after.")

(defvar lispm-desktop-update--working-out nil
  "Non-nil while what the checkouts hold is worked out in the background.")

(defvar lispm-desktop-update--boot-commits nil
  "Commit each checkout held when LispM started: ((DIRECTORY . COMMIT) ...).")

(defvar lispm-desktop-update--timer nil
  "The timer of the checks Software Update makes by itself.")

(defvar lispm-desktop-update-changed-hook '(lispm-desktop-update--sync-state-signal)
  "Hook run once what Software Update knows changed: a check started or
ended, updates installed.  Its control panel draws itself again.")

(defvar lispm-desktop-update-state-signal (lispm-ui-signal nil #'equal)
  "Reactive FRP signal tracking Software Update state.")

(defun lispm-desktop-update--sync-state-signal ()
  "Sync `lispm-desktop-update-state-signal' with current Software Update state."
  (lispm-ui-signal-set
   lispm-desktop-update-state-signal
   (list :checking (and (bound-and-true-p lispm-desktop-update--checking) t)
         :results (and (boundp 'lispm-desktop-update--results)
                       lispm-desktop-update--results)
         :installed (and (boundp 'lispm-desktop-update--installed)
                         lispm-desktop-update--installed))))

(defvar lispm-desktop-update-check-hook nil
  "Hook run as Software Update begins a check, by itself or asked: what
else is kept up to date checks along, as the App Store's applications.")

(require 'lispm-desktop-update-checkouts "update/lispm-desktop-update-checkouts")

;;;; Installing

(defun lispm-desktop-update-needs-installer-p (&optional updates)
  "Return non-nil when UPDATES, by default those found, need the installer:
either a monorepo-to-split layout migration, a change to LispM.app while
this Emacs runs in it on macOS, or an installer change on Windows."
  (let ((list (or updates (lispm-desktop-update-updates))))
    (or (seq-find (lambda (update) (plist-get update :split-migration)) list)
        (and (or (eq system-type 'windows-nt)
                 (lispm-desktop-update--app))
             (seq-find (lambda (update) (plist-get update :app)) list)))))

(defun lispm-desktop-update-installs-on-quit-p ()
  "Return non-nil when the updates found are installed as LispM quits,
asked or not: only those install.sh need not install."
  (and (lispm-desktop-update-updates)
       (or lispm-desktop-update-install-automatically lispm-desktop-update--requested)
       (or lispm-desktop-update--requested (not (lispm-desktop-update-needs-installer-p)))))

(defun lispm-desktop-update--install-checkout (update)
  "Move the checkout of UPDATE on to the commit fetched for it; return
non-nil once it was, nil when it no longer could, as with changes of its
own made since.  A package is checked out at the commit and built again,
in an Emacs of its own, as the App Store updates one; when that fails,
it is left as it was, and saying so."
  (let ((directory (plist-get update :directory))
        (package (plist-get update :package)))
    (condition-case err
        (progn
          ;; Check again immediately before mutation: another process may
          ;; have edited a checkout since the group was checked.
          (lispm-desktop-store-checkout-preflight
           directory (plist-get update :to) (plist-get update :from))
          (if package
              (progn (lispm-desktop-store-installer-call
                      `(update ,package ,(plist-get update :to) ,(plist-get update :from)))
                     t)
            (lispm-desktop-store--git directory "merge" "--ff-only" "--quiet" "--no-autostash"
                                      "--no-overwrite-ignore" (plist-get update :to))
            (let ((head (lispm-desktop-store--git directory "rev-parse" "HEAD"))
                  (target (lispm-desktop-store--git
                           directory "rev-parse" "--verify" "--end-of-options"
                           (concat (plist-get update :to) "^{commit}"))))
              (unless (equal head target)
                (error "Checkout %s ended at %s instead of %s" directory head target))
              (lispm-watchdog-invalidate-owned-elc
               directory (list (plist-get update :from) head)))
            t))
      (error (message (lispm-desktop-tr "Software Update: %s could not be installed: %s")
                      (lispm-desktop-update-title update) (error-message-string err))
             nil))))

(defun lispm-desktop-update--tx-eligible-p (updates)
  "Return non-nil when UPDATES is a pure managed Git-checkout transaction.
Mixed package-vc/Store updates, split migrations, and active installer
handoffs are excluded from Phase 1 Git transactions."
  (and (consp updates)
       (not (lispm-desktop-update-needs-installer-p updates))
       (seq-every-p
        (lambda (update)
          (and (not (plist-get update :package))
               (not (plist-get update :split-migration))
               (stringp (plist-get update :directory))
               (file-directory-p (plist-get update :directory))))
        updates)))

(defconst lispm-desktop-update-required-watchdog-version 1
  "Watchdog bootstrap protocol version required by Software Update.")

(defun lispm-desktop-update--tx-component (update)
  "Build a validated `git-branch' watchdog component spec plist from UPDATE."
  (let* ((dir (plist-get update :directory))
         (root (lispm-desktop-store--git dir "rev-parse" "--show-toplevel"))
         (from (lispm-desktop-store--git
                root "rev-parse" "--verify" "--end-of-options"
                (concat (plist-get update :from) "^{commit}")))
         (to (lispm-desktop-store--git
              root "rev-parse" "--verify" "--end-of-options"
              (concat (plist-get update :to) "^{commit}")))
         (branch-res (lispm-watchdog--git-raw root "symbolic-ref" "-q" "HEAD"))
         (branch (when (eql (car branch-res) 0)
                   (string-trim (cdr branch-res)))))
    (list :name (or (plist-get update :name) (file-name-nondirectory root))
          :backend 'git-branch
          :directory (file-name-as-directory (file-truename root))
          :branch branch
          :from from
          :to to)))

(defun lispm-desktop-update--next-tx-id ()
  "Return the next monotonically increasing transaction ID."
  (let ((prev (lispm-watchdog-read-transaction)))
    (if (and prev (integerp (plist-get prev :id)))
        (1+ (plist-get prev :id))
      1)))

(defun lispm-desktop-update--install-ordered (ordered desktops on-installed)
  "Install ORDERED updates sequentially, calling ON-INSTALLED after each.
Returns non-nil when every update in ORDERED succeeded."
  (let ((total (max 1 (length ordered)))
        (done 0)
        (ok t))
    (catch 'stopped
      (dolist (update ordered)
        (when (and (not noninteractive)
                   (fboundp 'lispm-desktop-assistant--visible-p)
                   (lispm-desktop-assistant--visible-p)
                   (fboundp 'lispm-desktop-assistant-progress))
          (with-demoted-errors "Software Update progress UI: %S"
            (lispm-desktop-assistant-progress
             done total
             (format "Updating component: %s…" (lispm-desktop-update-title update)))))
        (when (memq update desktops)
          ;; Re-read disk, not the plan, after the dependencies have
          ;; actually installed.  A skipped dependency cannot pass.
          (lispm-desktop-update-check-dependencies
           (plist-get update :directory) (plist-get update :to)))
        (unless (lispm-desktop-update--install-checkout update)
          (setq ok nil)
          (throw 'stopped nil))
        (setq done (1+ done))
        (funcall on-installed update)))
    ok))

(defun lispm-desktop-update--install-transactional (ordered desktops updates)
  "Install ORDERED Git checkouts under the installation transaction lock.
When a compatible independent boot watchdog is installed, persist the
durable `applying'/`pending' journal to disk.  Otherwise, perform
in-process `unwind-protect' rollback without writing an unrecoverable
journal file for legacy or custom shims."
  (let* ((profile (lispm-watchdog-profile-directory))
         (durable (lispm-watchdog-bootstrap-ready-p
                   lispm-desktop-update-required-watchdog-version))
         (tx nil)
         (tx-armed nil)
         (completed nil)
         (installed nil))
    (lispm-watchdog-with-lock profile
      (when durable
        (when-let* ((prev (lispm-watchdog-read-transaction profile)))
          (when (lispm-watchdog-unresolved-state-p (plist-get prev :state))
            (error "Unresolved update transaction #%s (%s); resolve it before updating"
                   (plist-get prev :id) (plist-get prev :state)))))
      (dolist (update updates)
        (lispm-desktop-store-checkout-preflight
         (plist-get update :directory) (plist-get update :to) (plist-get update :from)))
      (dolist (desktop desktops)
        (lispm-desktop-update-check-dependencies
         (plist-get desktop :directory) (plist-get desktop :to) updates))
      (let ((components (mapcar #'lispm-desktop-update--tx-component ordered)))
        (when (and durable
                   (seq-some (lambda (comp) (null (plist-get comp :branch))) components))
          (error "Managed rollback requires all checkouts to be on a named branch"))
        (setq tx (lispm-watchdog-make-transaction
                  (lispm-desktop-update--next-tx-id) components))
        (when durable
          (lispm-watchdog-write-transaction tx profile))
        (setq tx-armed t))
      (unwind-protect
          (setq completed
                (lispm-desktop-update--install-ordered
                 ordered desktops (lambda (update) (push update installed))))
        (when (and tx-armed (not completed))
          (if durable
              (lispm-watchdog--execute-recovery
               (lispm-watchdog--plist-put-copy tx :reason "Software Update failed mid-transaction")
               profile)
            (let ((comps (plist-get tx :components)))
              (unless (lispm-watchdog--all-at-origin-p comps profile)
                (ignore-errors (lispm-watchdog-rollback-components comps profile)))))
          (setq installed nil)))
      (when (and tx-armed completed)
        (when durable
          (lispm-watchdog-write-transaction
           (lispm-watchdog--plist-put-copy tx :state 'pending)
           profile))
        (lispm-watchdog-unsuppress-components (plist-get tx :components) profile)))
    (nreverse installed)))

(defun lispm-desktop-update-install (&optional updates)
  "Install UPDATES, by default those found, at once; return those installed.
Check all proposed checkouts and the incoming Desktop's dependencies
before changing files.  Packages go first, other dependencies next, and
Desktop last; any failure stops the remaining updates.  For pure Git
checkout batches, persist an `applying' transaction under the
installation lock before the first mutation, roll back all components on
failure, and arm `pending' when a compatible bootstrap watchdog is
installed."
  (let* ((updates (or updates (lispm-desktop-update-updates)))
         (desktops (seq-filter (lambda (update)
                                 (lispm-desktop-update--desktop-p (plist-get update :directory)))
                               updates))
         (dependencies (seq-difference updates desktops))
         (packages (seq-filter (lambda (update) (plist-get update :package)) dependencies))
         (ordered (append packages (seq-difference dependencies packages) desktops))
         (installed nil))
    (condition-case err
        (if (lispm-desktop-update--tx-eligible-p ordered)
            (setq installed
                  (lispm-desktop-update--install-transactional ordered desktops updates))
          (dolist (update updates)
            (lispm-desktop-store-checkout-preflight
             (plist-get update :directory) (plist-get update :to) (plist-get update :from)))
          (dolist (desktop desktops)
            (lispm-desktop-update-check-dependencies
             (plist-get desktop :directory) (plist-get desktop :to) updates))
          (lispm-desktop-update--install-ordered
           ordered desktops (lambda (update) (push update installed)))
          (setq installed (nreverse installed)))
      (error (message "Software Update: %s" (error-message-string err))
             (unless (lispm-desktop-update--tx-eligible-p ordered)
               (setq installed (nreverse installed)))))
    (dolist (update installed)
      (push (list (current-time) (lispm-desktop-update-title update) (plist-get update :from)
                  (plist-get update :to) (plist-get update :changes))
            lispm-desktop-update--log))
    (when installed
      (lispm-desktop-update--forget-installed)
      (setq lispm-desktop-update--log (seq-take lispm-desktop-update--log lispm-desktop-update-log-size)
            lispm-desktop-update--results
            (seq-remove (lambda (result) (memq result installed)) lispm-desktop-update--results))
      (lispm-desktop-update--save)
      (run-hooks 'lispm-desktop-update-changed-hook))
    installed))

(defun lispm-desktop-update-rollback-available-p ()
  "Return non-nil when a rollbackable Software Update transaction exists."
  (and (lispm-watchdog-bootstrap-ready-p
        lispm-desktop-update-required-watchdog-version)
       (when-let* ((tx (lispm-watchdog-read-transaction)))
         (memq (plist-get tx :state) '(confirmed pending)))))

(defun lispm-desktop-update-suppressed-releases ()
  "Return suppressed `(DIRECTORY . TARGET)' entries from previous rollbacks."
  (lispm-watchdog-suppressed-targets))

(defun lispm-desktop-update-retry-suppressed ()
  "Clear skipped rolled-back targets and check for updates again."
  (interactive)
  (lispm-watchdog-clear-suppressed)
  (run-hooks 'lispm-desktop-update-changed-hook)
  (lispm-desktop-update-now))

(defun lispm-desktop-update-rollback ()
  "Schedule a guarded rollback of the last Software Update transaction.
Preflights all components under the installation lock before writing
`restoring' and restarting Emacs so the independent watchdog performs
the rollback before Desktop code is loaded."
  (interactive)
  (let ((profile (lispm-watchdog-profile-directory)))
    (unless (lispm-watchdog-bootstrap-ready-p
             lispm-desktop-update-required-watchdog-version)
      (user-error "Compatible boot watchdog is not installed in %s" profile))
    (lispm-watchdog-with-lock profile
      (let ((tx (lispm-watchdog-read-transaction profile)))
        (unless (and tx (memq (plist-get tx :state) '(confirmed pending)))
          (user-error "No rollbackable Software Update transaction is available"))
        (dolist (comp (plist-get tx :components))
          (lispm-watchdog--preflight-component comp profile))
        (let ((scheduled (copy-sequence tx)))
          (setq scheduled (plist-put scheduled :state 'restoring))
          (setq scheduled (plist-put scheduled :reason "Manual rollback requested"))
          (lispm-watchdog-write-transaction scheduled profile))))
    (restart-emacs)))

(defun lispm-desktop-update--app ()
  "Return LispM.app, when this Emacs runs in it, else nil.
Only an application install.sh made carries LispMEmacsBuild."
  (when (and (eq system-type 'darwin) invocation-directory)
    (let* ((contents (file-name-directory (directory-file-name invocation-directory)))
           (plist (expand-file-name "Info.plist" contents))
           (app (directory-file-name (file-name-directory (directory-file-name contents)))))
      (and (string-suffix-p ".app" app)
           (file-readable-p plist)
           (with-temp-buffer
             (insert-file-contents plist)
             (search-forward "<key>LispMEmacsBuild</key>" nil t))
           app))))

(defun lispm-desktop-update--ps-quote (value)
  "Return VALUE quoted as a PowerShell single-quoted string literal."
  (concat "'" (string-replace "'" "''" value) "'"))

(defun lispm-desktop-update--installer-command (app reopen)
  "Return the shell command running the installer once this Emacs has quit,
to make APP again (or migrate checkouts when APP is nil), opening APP
after when REOPEN."
  (let ((home (lispm-desktop-home-directory))
        (channel (if (eq lispm-desktop-update-channel 'beta) "beta" "stable"))
        (log (expand-file-name "update.log" (lispm-desktop-home-directory))))
    (if (eq system-type 'windows-nt)
        (let ((script (expand-file-name "install.ps1" lispm-desktop-directory)))
          (format (concat "while (Get-Process -Id %d -ErrorAction SilentlyContinue) "
                          "{ Start-Sleep -Milliseconds 500 }; "
                          "$env:LISPM_HOME = %s; $env:LISPM_CHANNEL = '%s'; $env:LISPM_OPEN = '%d'; "
                          "& %s *> %s")
                  (emacs-pid)
                  (lispm-desktop-update--ps-quote home)
                  channel
                  (if reopen 1 0)
                  (lispm-desktop-update--ps-quote script)
                  (lispm-desktop-update--ps-quote log)))
      (let ((script (expand-file-name "install.sh" lispm-desktop-directory)))
        (if app
            (format (concat "while kill -0 %d 2>/dev/null; do sleep 0.5; done; "
                            "LISPM_HOME=%s LISPM_CHANNEL=%s LISPM_APP_DIR=%s LISPM_OPEN=%d /bin/sh %s >%s 2>&1")
                    (emacs-pid)
                    (shell-quote-argument home)
                    channel
                    (shell-quote-argument (directory-file-name (file-name-directory app)))
                    (if reopen 1 0)
                    (shell-quote-argument script)
                    (shell-quote-argument log))
          (format (concat "while kill -0 %d 2>/dev/null; do sleep 0.5; done; "
                          "LISPM_HOME=%s LISPM_CHANNEL=%s LISPM_OPEN=0 /bin/sh %s >%s 2>&1")
                  (emacs-pid)
                  (shell-quote-argument home)
                  channel
                  (shell-quote-argument script)
                  (shell-quote-argument log)))))))

(defun lispm-desktop-update--run-installer (app reopen)
  "Run the installer once this Emacs has quit, apart from it, to make APP
again; it opens APP after when REOPEN."
  (let ((process-environment (lispm-desktop-update--environment))
        (command (lispm-desktop-update--installer-command app reopen)))
    (if (eq system-type 'windows-nt)
        (let ((ps (or (executable-find "pwsh")
                      (executable-find "powershell")
                      "powershell.exe")))
          (call-process ps nil 0 nil
                        "-NoProfile" "-ExecutionPolicy" "Bypass"
                        "-WindowStyle" "Hidden" "-Command" command))
      (call-process "/bin/sh" nil 0 nil "-c"
                    (format "(%s) </dev/null >/dev/null 2>&1 &" command)))))

(defun lispm-desktop-update--install-on-quit ()
  "Install the updates found, as Emacs quits, when they are to be.
An update to LispM.app is installed by install.sh, once Emacs is gone."
  (when (and (lispm-desktop-update-installs-on-quit-p)
             (or noninteractive
                 lispm-desktop-update--requested
                 (let ((summary (lispm-desktop-update--summary
                                 (lispm-desktop-update-updates))))
                   (if (fboundp 'lispm-desktop-assistant-confirm-update)
                       (lispm-desktop-assistant-confirm-update
                        "Install LispM updates (%s) now? " summary)
                     (y-or-n-p
                      (format "Install LispM updates (%s) now? " summary))))))
    (when (and (not noninteractive)
               (fboundp 'lispm-desktop-assistant-ensure-progress))
      (with-demoted-errors "Software Update progress UI: %S"
        (lispm-desktop-assistant-ensure-progress "Installing updates…")))
    (let* ((updates (lispm-desktop-update-updates))
           (split-migration (seq-some (lambda (update) (plist-get update :split-migration)) updates))
           (app (lispm-desktop-update-needs-installer-p updates)))
      (if split-migration
          ;; Hand off directly to install.sh so migrate_to_split_layout
          ;; clones the 4 split repos without fast-forwarding away desktop/.
          (lispm-desktop-update--run-installer (lispm-desktop-update--app) lispm-desktop-update--reopen)
        (let ((installed (lispm-desktop-update-install)))
          (when (and app (seq-some (lambda (update) (plist-get update :app)) installed))
            (lispm-desktop-update--run-installer (lispm-desktop-update--app) lispm-desktop-update--reopen)))))))

(defun lispm-desktop-update--quit ()
  "Install the updates found as Emacs quits, when they are to be; a batch
Emacs never does.  This runs from `kill-emacs-hook'."
  (unless noninteractive
    (lispm-desktop-update--install-on-quit)))

(defun lispm-desktop-update-restart ()
  "Restart LispM into the updates found, installing them as it quits.
An update to LispM.app quits LispM; install.sh opens it again when done."
  (interactive)
  (let ((updates (lispm-desktop-update-updates)))
    (unless (or updates (lispm-desktop-update-restarts))
      (user-error (lispm-desktop-tr "No update is ready; check first")))
    (when updates
      (setq lispm-desktop-update--requested t))
    (if (and updates (lispm-desktop-update-needs-installer-p updates))
        (progn (setq lispm-desktop-update--reopen t)
               (save-buffers-kill-emacs))
      (restart-emacs))
    ;; Still here: quitting was called off; the updates wait for the next.
    (setq lispm-desktop-update--reopen nil)))

(defun lispm-desktop-update--offer (asked)
  "Ask whether to restart into the updates found, ASKED for or not.
Restarting is the default only when asked for: a check of Software
Update's own may come up while you type.  When ASKED and local changes
block every update, warn and offer Clean instead."
  (if (and (not asked) (lispm-desktop-update--blocked-p))
      (run-with-idle-timer 5 nil #'lispm-desktop-update--offer nil)
    (let ((updates (append (lispm-desktop-update-updates)
                           (and asked (lispm-desktop-update-restarts))))
          (kept (lispm-desktop-update-kept-releases)))
      (cond
       ((null updates)
        (when (and asked kept)
          (lispm-desktop-update--offer-kept kept)))
       (t
        (with-local-quit
          (cond
           ((and (fboundp 'lispm-desktop-assistant--focus-mode-p)
                 (lispm-desktop-assistant--focus-mode-p))
            (if (or (active-minibuffer-window) (not asked))
                (message (lispm-desktop-tr "Software Update: %s; restart LispM to install it (M-x lispm-desktop-update-restart).")
                         (lispm-desktop-update--summary updates))
              (when (let ((use-dialog-box nil))
                      (y-or-n-p
                       (if (fboundp 'lispm-desktop-assistant--tr-status)
                           (lispm-desktop-assistant--tr-status
                            "Install LispM updates (%s) now? "
                            (lispm-desktop-update--summary updates))
                         (format "Install LispM updates (%s) now? "
                                 (lispm-desktop-update--summary updates)))))
                (lispm-desktop-update-restart))))
           ((or (active-minibuffer-window) (not (fboundp 'lispm-ui-popup-available-p))
                ;; Without its window, the alert asks in the minibuffer, where
                ;; a key typed meanwhile would answer.
                (and (not asked) (not (lispm-ui-popup-available-p))))
            (message (lispm-desktop-tr "Software Update: %s; restart LispM to install it (M-x lispm-desktop-update-restart).")
                     (lispm-desktop-update--summary updates)))
           (t
            (let* ((title (lispm-desktop-tr-n "An update to LispM is ready." "Updates to LispM are ready."
                                              (length updates)))
                   (buttons `((,(lispm-desktop-tr "Later") later cancel)
                              ,@(when kept
                                  `((,(lispm-desktop-tr "Clean…") clean)))
                              (,(lispm-desktop-tr "Restart") restart ,(and asked 'default))))
                   (base (if (lispm-desktop-update-needs-installer-p)
                             (lispm-desktop-tr "%s.  LispM quits for install.sh to make LispM.app again, and opens when it is done."
                                               (lispm-desktop-update--summary updates))
                           (lispm-desktop-tr-n
                            "%s.  Restarting installs it; terminals and agents stop, and their sessions can be resumed."
                            "%s.  Restarting installs them; terminals and agents stop, and their sessions can be resumed."
                            (length updates) (lispm-desktop-update--summary updates))))
                   (detail (if kept
                               (concat base "\n\n"
                                       (lispm-desktop-tr
                                        "Skipped because of local changes: %s.  Clean them before updating all parts."
                                        (lispm-desktop-update--kept-summary kept)))
                             base)))
              (pcase (lispm-desktop-update--alert 'note title buttons detail)
                ('restart (lispm-desktop-update-restart))
                ('clean (lispm-desktop-update-clean-with-agent kept))))))))))))

(defun lispm-desktop-update-now ()
  "Check for updates at once, then offer to restart or clean dirty checkouts."
  (interactive)
  (lispm-desktop-update-check
   (lambda (updates)
     (if (or updates
             (lispm-desktop-update-restarts)
             (lispm-desktop-update-kept-releases))
         ;; Out of the process sentinel calling this, which reads no input.
         (run-at-time 0 nil #'lispm-desktop-update--offer t)
       (message (if (seq-find (lambda (result) (eq (plist-get result :state) 'failed))
                              lispm-desktop-update--results)
                    (lispm-desktop-tr "Software Update could not check every part of LispM")
                  (lispm-desktop-tr "LispM is up to date")))))))

;;;; The log

(defun lispm-desktop-update--save ()
  "Write when Software Update last checked, and its log, to
`lispm-desktop-update-file'."
  (condition-case err
      (with-temp-file lispm-desktop-update-file
        (let ((print-length nil) (print-level nil))
          (insert ";; Software Update: when it checked last, and what it installed.\n")
          (prin1 (list :checked lispm-desktop-update--checked :log lispm-desktop-update--log)
                 (current-buffer))
          (insert "\n")))
    (error (message (lispm-desktop-tr "Software Update could not write %s: %s")
                    lispm-desktop-update-file (error-message-string err)))))

(defun lispm-desktop-update--load ()
  "Read when Software Update last checked, and its log."
  (when (file-readable-p lispm-desktop-update-file)
    (condition-case nil
        (let ((data (with-temp-buffer
                      (insert-file-contents lispm-desktop-update-file)
                      (read (current-buffer)))))
          (when (plistp data)
            (setq lispm-desktop-update--checked (plist-get data :checked)
                  lispm-desktop-update--log (seq-filter #'consp (plist-get data :log)))))
      (error nil))))

(defconst lispm-desktop-update-log-buffer-name "*Software Update Log*"
  "Name of the buffer showing what Software Update installed.")

(defun lispm-desktop-update-show-log ()
  "Show the updates ready, every change each brings, then what Software
Update installed, the latest first."
  (interactive)
  (with-current-buffer (get-buffer-create lispm-desktop-update-log-buffer-name)
    (let ((inhibit-read-only t)
          (updates (lispm-desktop-update-updates))
          (kept (lispm-desktop-update-kept-releases)))
      (erase-buffer)
      (when updates
        (insert (propertize (concat (lispm-desktop-tr "Ready to install") "\n\n") 'face 'bold))
        (dolist (update updates)
          (insert (propertize (format "%s  %s..%s\n" (lispm-desktop-update-title update)
                                      (lispm-desktop-update--short-rev (plist-get update :from))
                                      (lispm-desktop-update--short-rev (plist-get update :to)))
                              'face 'bold))
          (dolist (change (plist-get update :changes))
            (insert "  " change "\n"))
          (insert "\n")))
      (when kept
        (insert (propertize (concat (lispm-desktop-tr "Blocked by local changes") "\n\n") 'face 'bold))
        (dolist (result kept)
          (insert (propertize (format "%s  %s..%s"
                                      (lispm-desktop-update-title result)
                                      (lispm-desktop-update--short-rev (plist-get result :from))
                                      (lispm-desktop-update--short-rev (plist-get result :to)))
                              'face 'bold))
          (when-let* ((reason (plist-get result :reason)))
            (insert "  (" (lispm-desktop-tr reason) ")"))
          (insert "\n"))
        (insert "\n"))
      (when (or updates kept)
        (insert (propertize (concat (lispm-desktop-tr "Installed") "\n\n") 'face 'bold)))
      (if (null lispm-desktop-update--log)
          (insert (lispm-desktop-tr "Software Update has installed nothing yet.") "\n")
        (pcase-dolist (`(,time ,name ,from ,to ,changes) lispm-desktop-update--log)
          (insert (propertize (format "%s  %s  %s..%s\n" (format-time-string "%Y-%m-%d %H:%M" time)
                                      name (substring from 0 (min 7 (length from)))
                                      (substring to 0 (min 7 (length to))))
                              'face 'bold))
          (dolist (change changes)
            (insert "  " change "\n"))
          (insert "\n")))
      (goto-char (point-min)))
    (special-mode)
    (pop-to-buffer (current-buffer))))

;;;; Setting up

(defun lispm-desktop-setup-update ()
  "Make Software Update check by itself, and install as Emacs quits.
A batch Emacs, as install.sh runs, does neither."
  (unless noninteractive
    (lispm-desktop-update--load)
    (lispm-desktop-update--record-boot-commits)
    ;; Late, so that what runs after loads none of the files changed.
    (add-hook 'kill-emacs-hook #'lispm-desktop-update--quit 90)
    (when (timerp lispm-desktop-update--timer)
      (cancel-timer lispm-desktop-update--timer))
    ;; A while after the start, so as not to slow it; then every hour,
    ;; checking only once a check is due, so that a Mac waking from sleep
    ;; catches up.
    (setq lispm-desktop-update--timer (run-at-time 120 3600 #'lispm-desktop-update--tick))))

(provide 'lispm-desktop-update)
;;; lispm-desktop-update.el ends here
