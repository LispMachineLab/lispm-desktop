;;; lispm-desktop-store-jobs.el --- Jobs for Store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-store.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'package)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-store-installer)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-update)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")
(require 'lispm-desktop-store-packages "store/lispm-desktop-store-packages")

(declare-function lispm-desktop-store--update-here "store/lispm-desktop-store-maintenance" (job))
(declare-function lispm-desktop-store--updated-as "store/lispm-desktop-store-maintenance" (job now))
(declare-function lispm-desktop-store--needs "store/lispm-desktop-store-maintenance" (id))
(declare-function lispm-desktop-store-open-p "store/lispm-desktop-store-grid" ())
(declare-function lispm-desktop-store--read-item "store/lispm-desktop-store-grid" (prompt &optional predicate))
(declare-function lispm-desktop-store--render "store/lispm-desktop-store-search" ())
(defvar package-vc-selected-packages)
(defvar find-library-source-path)
(defvar lispm-desktop-store-buffer-name)
(declare-function lispm-desktop-remove-alias "lispm-desktop-surface" (app))
(declare-function project-remember-projects-under "project" (dir &optional recursive))
(declare-function lispm-desktop-console-error "lispm-desktop-console"
                  (source message &optional details))
(defvar lispm-desktop-store--jobs)

;;;; Installing in the background

(defcustom lispm-desktop-store-install-in-background t
  "Non-nil to install and update packages in an Emacs of their own.
The desktop goes on meanwhile, and the App Store's window shows how far
each is, as Mac OS 9 showed it, in a progress bar; one can be stopped.
Nil installs them in this Emacs, which waits until each is done."
  :type 'boolean
  :group 'lispm-desktop-store)

(defvar lispm-desktop-store--jobs nil
  "The installs and updates asked for, in order, as `lispm-desktop-store-job's.
Each waits, runs, one at a time, or failed; those done are gone.  A job
is installing or updating ITEM, (ID . PROPERTIES), as ACTION says; those
asked for together share a GROUP.")

(defconst lispm-desktop-store-stages
  `((waiting ,(lispm-desktop-tr-noop "Waiting") ,(lispm-desktop-tr-noop "waiting") 0.0 0.0)
    (preparing ,(lispm-desktop-tr-noop "Preparing") ,(lispm-desktop-tr-noop "preparing") 0.0 0.05)
    (archives ,(lispm-desktop-tr-noop "Reading the archives") ,(lispm-desktop-tr-noop "reading the archives")
              0.05 0.1)
    (download ,(lispm-desktop-tr-noop "Downloading") ,(lispm-desktop-tr-noop "downloading") 0.1 0.6)
    (dependencies ,(lispm-desktop-tr-noop "Getting what it needs") ,(lispm-desktop-tr-noop "getting what it needs")
                  0.6 0.7)
    (build ,(lispm-desktop-tr-noop "Building") ,(lispm-desktop-tr-noop "building") 0.7 0.95)
    (finishing ,(lispm-desktop-tr-noop "Finishing") ,(lispm-desktop-tr-noop "finishing") 0.95 1.0))
  "The stages of an install or an update, in order: (STAGE NAME PHRASE FROM
TO).  NAME stands alone, as an item's subtitle, PHRASE in a sentence, as
its status; both are in English, translated where shown.  FROM and TO are
the part of its progress bar each fills.")

(defvar lispm-desktop-store--redraw-timer nil
  "Timer drawing the App Store's window again with the jobs' progress.")

(defun lispm-desktop-store--job (id)
  "Return the job of the item ID, or nil."
  (seq-find (lambda (job) (eq (lispm-desktop-store-job-id job) id)) lispm-desktop-store--jobs))

(defun lispm-desktop-store--busy-p (id)
  "Return non-nil while the item ID waits to be installed or updated, or is."
  (when-let* ((job (lispm-desktop-store--job id)))
    (memq (lispm-desktop-store-job-state job) '(waiting running))))

(defun lispm-desktop-store--background-p ()
  "Return non-nil when packages are installed in an Emacs of their own."
  (and lispm-desktop-store-install-in-background t))

(defun lispm-desktop-store--stoppable-p (job)
  "Return non-nil when JOB can be stopped: while it waits, an install
while it runs in the background, an update until it builds, as Mac OS
9's Installer no longer stopped once it changed what it had installed."
  (pcase (lispm-desktop-store-job-state job)
    ('waiting t)
    ('running (and (lispm-desktop-store-job-process job)
                   (or (and (eq (lispm-desktop-store-job-action job) 'install)
                            (not (lispm-desktop-store-job-repair job)))
                       (memq (lispm-desktop-store-job-stage job) '(preparing archives download)))))))

(defun lispm-desktop-store--missing-entry-p (props)
  "Return non-nil when installed PROPS lacks its catalog entry library.
An older package can predate the extension feature named by the catalog.
Only packaged VC installs can be brought to the catalog pin automatically;
source checkouts remain outside the Store's ownership."
  (when-let* ((feature (plist-get props :feature))
              (package (plist-get props :package))
              ((consp package))
              (desc (cadr (assq (car package) package-alist)))
              ((package-vc-p desc)))
    (not (locate-library (symbol-name feature)))))

(defun lispm-desktop-store--repair-entry (job)
  "Bring JOB's pre-existing VC package to its catalog pin before adoption.
Remember its original commit for rollback and retain external ownership,
so uninstalling the Store item later leaves this package installed.
Tracked local modifications prevent automatic repair."
  (pcase-let* ((`(,_ . ,props) (lispm-desktop-store-job-item job))
               (package (plist-get props :package))
               (name (car package))
               (desc (cadr (assq name package-alist)))
               (directory (package-desc-dir desc))
               (former (lispm-desktop-store--git directory "rev-parse" "HEAD"))
               (task `(update ,name ,(plist-get (cdr package) :rev) ,former
                              ,(plist-get (cdr package) :assets))))
    (unless (string-empty-p (lispm-desktop-store--git
                            directory "status" "--porcelain" "--untracked-files=no"))
      (error "The installed package %s has local changes; update it first" name))
    (setf (lispm-desktop-store-job-repair job) former
          (lispm-desktop-store-job-repair-bytecode job)
          (directory-files-recursively directory "\\.elc\\'")
          (lispm-desktop-store-job-orphan-bytecode job)
          (lispm-desktop-store--orphan-bytecode-snapshot directory)
          (lispm-desktop-store-job-before job) (lispm-desktop-store--package-directories))
    (if (lispm-desktop-store--background-p)
        (lispm-desktop-store--spawn job task)
      (condition-case err
          (let* ((lispm-desktop-store-installer--update-observer
                  (lambda (name from to) (lispm-desktop-store--record-update job name from to)))
                 (installed (lispm-desktop-store--quietly
                              (lispm-desktop-store-installer-call task))))
            (lispm-desktop-store--adopt job)
            (lispm-desktop-store--installed-as job installed nil))
        (lispm-desktop-store-preflight-error
         (setf (lispm-desktop-store-job-rejected job) t)
         (lispm-desktop-store--fail job (error-message-string err)))
        (error
         (lispm-desktop-store--rollback-and-fail job (error-message-string err)))))))

(defun lispm-desktop-store--queue (items action &optional then before)
  "Install or update, as ACTION says, ITEMS, (ID . PROPERTIES), one after
another, the items BEFORE installed first; an earlier attempt that failed
is forgotten.  THEN, when given, is called once the last is done, unless
one fails."
  (let ((group (list action)))
    (pcase-dolist (`(,item . ,doing) (append (mapcar (lambda (item) (cons item 'install)) before)
                                             (mapcar (lambda (item) (cons item action)) items)))
      (when-let* ((old (lispm-desktop-store--job (car item))))
        (lispm-desktop-store--forget-job old))
      (setq lispm-desktop-store--jobs
            (append lispm-desktop-store--jobs
                    (list (lispm-desktop-store--make-job :id (car item) :item item
                                                         :action doing :group group
                                                         :then (and (eq item (car (last items))) then)))))))
  (lispm-desktop-store--render)
  (lispm-desktop-store--next))

(defun lispm-desktop-store--forget-job (job)
  "Forget JOB, and its log."
  (setq lispm-desktop-store--jobs (delq job lispm-desktop-store--jobs))
  (when-let* ((log (lispm-desktop-store-job-log job))
              ((buffer-live-p log)))
    (when-let* ((pipe (get-buffer-process log)))
      (delete-process pipe))
    (kill-buffer log)))

(defun lispm-desktop-store--next ()
  "Start the first job waiting, unless one runs."
  (unless (seq-find (lambda (job) (eq (lispm-desktop-store-job-state job) 'running))
                    lispm-desktop-store--jobs)
    (when-let* ((job (seq-find (lambda (job) (eq (lispm-desktop-store-job-state job) 'waiting))
                               lispm-desktop-store--jobs)))
      (lispm-desktop-store--start job))))

(defun lispm-desktop-store--start (job)
  "Start JOB: in an Emacs of its own, or here, as
`lispm-desktop-store-install-in-background' says.  An item whose package
is there already, or that has none, is installed at once."
  (setf (lispm-desktop-store-job-state job) 'running
        (lispm-desktop-store-job-stage job) 'preparing)
  (pcase-let ((`(,_id . ,props) (lispm-desktop-store-job-item job)))
    (condition-case err
        (progn
          ;; What it requires must be there by now: it failed, else.
          (when-let* ((missing (seq-find (lambda (required) (not (lispm-desktop-store-installed-p required)))
                                         (plist-get props :requires))))
            (error (lispm-desktop-tr "It needs “%s”, which is not installed")
                   (or (plist-get (cdr (assq missing (lispm-desktop-store-items))) :name) missing)))
          (pcase (lispm-desktop-store-job-action job)
            ('install
             (let ((present (lispm-desktop-store--package-present props)))
               (cond ((and (eq present 'installed)
                           (lispm-desktop-store--missing-entry-p props))
                      (lispm-desktop-store--repair-entry job))
                     ((or present (not (lispm-desktop-store--background-p)))
                      (lispm-desktop-store--install-here job present))
                     (t (lispm-desktop-store--spawn job `(install ,(plist-get props :package)))))))
            ('update
             (let* ((package (plist-get props :package))
                    (desc (and (consp package) (cadr (assq (car package) package-alist))))
                    (former (and desc (lispm-desktop-store--git
                                       (package-desc-dir desc) "rev-parse" "HEAD"))))
               (setf (lispm-desktop-store-job-former job) former)
               (when (and desc (file-directory-p (package-desc-dir desc)))
                 (setf (lispm-desktop-store-job-bytecode job)
                       (directory-files-recursively (package-desc-dir desc) "\\.elc\\'")
                       (lispm-desktop-store-job-orphan-bytecode job)
                       (lispm-desktop-store--orphan-bytecode-snapshot (package-desc-dir desc))))
               (cond ((not (lispm-desktop-store--background-p))
                      (lispm-desktop-store--update-here job))
                     ((consp package)
                      (lispm-desktop-store--spawn
                       job `(update ,(car package) ,(plist-get (cdr package) :rev) ,former
                                    ,@(when-let* ((assets (plist-get (cdr package) :assets)))
                                        (list assets)))))
                     (t (lispm-desktop-store--spawn job `(upgrade ,package))))))))
      (error (lispm-desktop-store--fail job (error-message-string err))))))

(defun lispm-desktop-store--done (job)
  "End JOB, which went well, then do what was to follow it."
  (lispm-desktop-store--forget-job job)
  (unless (lispm-desktop-store-open-p)
    (message (if (eq (lispm-desktop-store-job-action job) 'install)
                 (lispm-desktop-tr "App Store: installed %s")
               (lispm-desktop-tr "App Store: updated %s"))
             (plist-get (cdr (lispm-desktop-store-job-item job)) :name)))
  (lispm-desktop-store--ended-job job)
  (when-let* ((then (lispm-desktop-store-job-then job)))
    (funcall then)))

(defun lispm-desktop-store--ended-job (job)
  "Draw the App Store again once JOB ended, tell Software Update when it
was an update, and start the next."
  (lispm-desktop-store--render)
  (when (eq (lispm-desktop-store-job-action job) 'update)
    (run-hooks 'lispm-desktop-update-changed-hook))
  (lispm-desktop-store--next))

(defun lispm-desktop-store--fail (job reason)
  "End JOB, which failed for REASON, a sentence: it stays, saying so, with
its log, until it is tried again.  The jobs asked for with it, waiting,
are not started."
  (let ((name (plist-get (cdr (lispm-desktop-store-job-item job)) :name)))
    (setf (lispm-desktop-store-job-state job) 'failed
          (lispm-desktop-store-job-process job) nil
          (lispm-desktop-store-job-error job) reason)
    (dolist (other lispm-desktop-store--jobs)
      (when (and (eq (lispm-desktop-store-job-group other) (lispm-desktop-store-job-group job))
                 (eq (lispm-desktop-store-job-state other) 'waiting))
        (lispm-desktop-store--forget-job other)))
    (lispm-desktop-console-error
     "App Store"
     (if (eq (lispm-desktop-store-job-action job) 'install)
         (lispm-desktop-tr "App Store: %s could not be installed: %s" name reason)
       (lispm-desktop-tr "App Store: %s could not be updated: %s" name reason))
     (lispm-desktop-store--last-said job))
    (unless (or (lispm-desktop-store-open-p)
                (and (get-buffer lispm-desktop-store-buffer-name)
                     (get-buffer-window lispm-desktop-store-buffer-name 'visible)))
      (message "%s"
               (if (eq (lispm-desktop-store-job-action job) 'install)
                   (lispm-desktop-tr "App Store: could not install %s — %s" name reason)
                 (lispm-desktop-tr "App Store: could not update %s — %s" name reason))))
    (lispm-desktop-store--ended-job job)))

(defun lispm-desktop-store--rollback-and-fail (job reason)
  "Roll JOB back, mark it failed for REASON, and continue the queue.
If rollback itself fails, retain both errors in the failed job instead
of allowing an asynchronous callback to leave it marked as running."
  (let ((rollback (lispm-desktop-store--failure-of
                   (lambda () (lispm-desktop-store--undo job)))))
    (lispm-desktop-store--fail
     job (if rollback (concat reason "; rollback failed: " rollback) reason))))

(defun lispm-desktop-store--package-directories ()
  "Return the packages' directories in `package-user-dir', the archives'
and the keys' left out."
  (when (file-directory-p package-user-dir)
    (seq-filter (lambda (directory)
                  (and (file-directory-p directory)
                       (not (member (file-name-nondirectory directory) '("archives" "gnupg")))))
                (directory-files package-user-dir t "\\`[^.]"))))

(defun lispm-desktop-store--spawn (job task)
  "Run JOB in an Emacs of its own, in batch, doing TASK; see
`lispm-desktop-store-installer-run'."
  (pcase-let* ((`(,_ . ,props) (lispm-desktop-store-job-item job))
               (file (make-temp-file "lispm-desktop-store-job" nil ".el"))
               (log (generate-new-buffer (format " *App Store: %s*" (plist-get props :name))))
               (process-environment (lispm-desktop-store--git-environment))
               (started nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t -*-\n")
            (let ((print-length nil) (print-level nil) (print-escape-newlines t))
              (prin1 (lispm-desktop-store-installer-program task) (current-buffer))))
          (setf (lispm-desktop-store-job-file job) file
                (lispm-desktop-store-job-log job) log
                (lispm-desktop-store-job-before job) (lispm-desktop-store--package-directories))
          (add-hook 'kill-emacs-hook #'lispm-desktop-store--abandon)
          (let ((process (make-process
                          :name "lispm-desktop-store-install"
                          :command (list (expand-file-name invocation-name invocation-directory)
                                         "-Q" "--batch" "-l" file)
                          :connection-type 'pipe
                          ;; Its log goes when the job does, unasked.
                          :stderr (make-pipe-process :name "lispm-desktop-store-install log"
                                                     :buffer log :noquery t)
                          :filter (lambda (_process text) (lispm-desktop-store--heard job text))
                          :sentinel (lambda (process _event)
                                      (unless (process-live-p process)
                                        ;; Alerts and loading are no sentinel's work.
                                        (run-at-time 0 nil #'lispm-desktop-store--ended job))))))
            (setf (lispm-desktop-store-job-process job) process
                  started t)
            ;; Nothing it asks is answered: it fails instead of waiting.
            (process-send-eof process)))
      (unless started
        (ignore-errors (delete-file file))
        (when (buffer-live-p log)
          (kill-buffer log))))))

(defun lispm-desktop-store--stage-bounds (stage)
  "Return the part of the progress bar STAGE fills, as (FROM TO)."
  (or (nthcdr 3 (assq stage lispm-desktop-store-stages)) '(0.0 0.0)))

(defun lispm-desktop-store--record-update (job name former target)
  "Record JOB's resolved TARGET reported before updating NAME from FORMER.
Ignore dependency transactions: only the job's own package supplies its
rollback target.  Its starting commit must match the parent's snapshot."
  (when (eq name (lispm-desktop-store--package-name
                  (plist-get (cdr (lispm-desktop-store-job-item job)) :package)))
    (unless (equal former (or (lispm-desktop-store-job-repair job)
                             (lispm-desktop-store-job-former job)))
      (error "The installer reported an unexpected starting commit for %s" name))
    (setf (lispm-desktop-store-job-target job) target)))

(defun lispm-desktop-store--heard (job text)
  "Take what JOB's Emacs said, TEXT: how far it is, see
lispm-desktop-store-installer.el, else what goes in its log."
  (save-match-data
    (let* ((lines (split-string (concat (lispm-desktop-store-job-pending job) text) "\n"))
           (tag lispm-desktop-store-installer-tag))
      (setf (lispm-desktop-store-job-pending job) (car (last lines)))
      (dolist (line (butlast lines))
        (if (string-prefix-p tag line)
            (pcase (ignore-errors (car (read-from-string line (length tag))))
              (`(updating ,name ,former ,target)
               (lispm-desktop-store--record-update job name former target))
              (`(stage ,(and stage (guard (assq stage lispm-desktop-store-stages))))
               (setf (lispm-desktop-store-job-stage job) stage
                     (lispm-desktop-store-job-fraction job)
                     (max (lispm-desktop-store-job-fraction job) (car (lispm-desktop-store--stage-bounds stage)))))
              (`(progress ,(and fraction (pred numberp)))
               (pcase-let ((`(,from ,to) (lispm-desktop-store--stage-bounds (lispm-desktop-store-job-stage job))))
                 (setf (lispm-desktop-store-job-fraction job)
                       (max (lispm-desktop-store-job-fraction job) (+ from (* (- to from) (min 1 fraction)))))))
              (`(done ,installed) (setf (lispm-desktop-store-job-installed job) (list installed)))
              (`(rejected ,message)
               (setf (lispm-desktop-store-job-rejected job) t
                     (lispm-desktop-store-job-error job) message))
              (`(failed ,message) (setf (lispm-desktop-store-job-error job) message)))
          (when (and (not (string-blank-p line)) (buffer-live-p (lispm-desktop-store-job-log job)))
            (with-current-buffer (lispm-desktop-store-job-log job)
              (goto-char (point-max))
              (insert line "\n")))))
      (lispm-desktop-store--redraw-soon))))

(defun lispm-desktop-store--last-said (job)
  "Return the last line JOB's Emacs said in its log, or nil."
  (when (buffer-live-p (lispm-desktop-store-job-log job))
    (car (last (split-string (with-current-buffer (lispm-desktop-store-job-log job) (buffer-string))
                             "[\r\n]+" t "[ \t]+")))))

(defun lispm-desktop-store--ended (job)
  "Take that JOB's Emacs ended: the job is done, failed or was stopped."
  (let ((process (lispm-desktop-store-job-process job)))
    (when (lispm-desktop-store-job-file job)
      (ignore-errors (delete-file (lispm-desktop-store-job-file job)))
      (setf (lispm-desktop-store-job-file job) nil))
    (cond
     ((lispm-desktop-store-job-stopped job)
      (if-let* ((rollback (lispm-desktop-store--failure-of
                          (lambda () (lispm-desktop-store--undo job)))))
          (lispm-desktop-store--fail job (concat "Rollback failed after stopping: " rollback))
        (dolist (other lispm-desktop-store--jobs)
          (when (and (eq (lispm-desktop-store-job-group other) (lispm-desktop-store-job-group job))
                     (memq (lispm-desktop-store-job-state other) '(waiting running)))
            (lispm-desktop-store--forget-job other)))
        (lispm-desktop-store--render)
        (lispm-desktop-store--next)))
     ((and (eql (process-exit-status process) 0) (lispm-desktop-store-job-installed job))
      (setf (lispm-desktop-store-job-stage job) 'finishing
            (lispm-desktop-store-job-fraction job) 0.95)
      (let ((installed (car (lispm-desktop-store-job-installed job))))
        (if-let* ((failure (lispm-desktop-store--failure-of (lambda () (lispm-desktop-store--adopt job)))))
            (lispm-desktop-store--rollback-and-fail job failure)
          (pcase (lispm-desktop-store-job-action job)
            ('install (lispm-desktop-store--installed-as
                       job installed (not (lispm-desktop-store-job-repair job))))
            ('update (lispm-desktop-store--updated-as job installed))))))
     (t
      (lispm-desktop-store--rollback-and-fail
       job (or (lispm-desktop-store-job-error job)
               (lispm-desktop-store--last-said job)
               (lispm-desktop-tr "Its Emacs stopped before it was done")))))))

(defun lispm-desktop-store--undo (job)
  "Undo what JOB, failed or stopped in the background, left: the packages
it put in `package-user-dir', and an update's checkout, back at the
commit it was at.  An update from the package archives deletes the
version it replaces only once the new one is installed.  A job rejected
by preflight changed nothing and must not check out or rebuild anything."
  (unless (lispm-desktop-store-job-rejected job)
    (pcase-let* ((`(,_ . ,props) (lispm-desktop-store-job-item job))
                 (package (plist-get props :package))
                 (name (lispm-desktop-store--package-name package))
                 (desc (cadr (assq name package-alist)))
                 (repair (lispm-desktop-store-job-repair job))
                 (former (or repair (lispm-desktop-store-job-former job)))
                 (directory (and desc (consp package) former (package-desc-dir desc)))
                 ;; Check the transaction boundary before deleting anything or
                 ;; unloading code.  A clean third commit belongs to its author.
                 (head (and directory
                            (lispm-desktop-store--rollback-preflight
                             directory former (lispm-desktop-store-job-target job)))))
      (dolist (added (lispm-desktop-store--package-directories))
        (unless (member added (lispm-desktop-store-job-before job))
          (delete-directory added t)))
      (when directory
        (when repair (lispm-desktop-store--unload (plist-get props :feature)))
        (unwind-protect
            (lispm-desktop-store--quietly
              (lispm-desktop-store-installer-call `(restore ,name ,former ,head)))
          (when (lispm-desktop-store--transaction-head-p
                 directory former (lispm-desktop-store-job-target job))
            (lispm-desktop-store--restore-orphan-bytecode
             (lispm-desktop-store-job-orphan-bytecode job))))
        (unless (equal former (lispm-desktop-store--git directory "rev-parse" "HEAD"))
          (error "The checkout changed outside this update while restoring %s" name))
        (lispm-desktop-store--remove-orphan-bytecode
         directory (if repair (lispm-desktop-store-job-repair-bytecode job)
                     (lispm-desktop-store-job-bytecode job)))
        (lispm-desktop-store--adopt job)))))

(defun lispm-desktop-store--activate-and-reload (desc name package source-path)
  "Activate package DESC and reload its previously loaded files from SOURCE-PATH."
  (unless (or (package-activate-1 desc nil 'deps)
              (package-activate-1 desc))
    (error (lispm-desktop-tr "Its package %s cannot be activated") (package-desc-name desc)))
  (let* ((library (package-desc-name desc))
         (selected (alist-get library (bound-and-true-p package-vc-selected-packages) nil nil #'string=))
         (spec (cond ((and (eq library name) (consp package)) (cdr package))
                     ((and (consp selected) (keywordp (car selected))) selected)
                     (t (alist-get library lispm-desktop-store-installer-libraries))))
         (code (copy-package-desc desc))
         (find-library-source-path source-path))
    ;; Autoloads establish the new load path before requires run.  The
    ;; saved source path identifies files loaded from an older checkout.
    (when (package-vc-p desc)
      (setf (package-desc-dir code)
            (expand-file-name (or (plist-get spec :lisp-dir) ".")
                              (or (alist-get :vc-dir (package-desc-extras desc)) (package-desc-dir desc)))))
    (package--reload-previously-loaded code)))

(defun lispm-desktop-store--adopt (job)
  "Make what JOB's Emacs installed known to this one and take part, as
installing it here would have: its package and those it brought, active,
and its package one of those chosen, as package.el keeps them.  An
update's package is described anew, and what of it was loaded is loaded
again."
  (pcase-let* ((`(,_ . ,props) (lispm-desktop-store-job-item job))
               (package (plist-get props :package))
               (name (lispm-desktop-store--package-name package))
               (before (lispm-desktop-store-job-before job))
               (former (assq name package-alist))
               (again (and former (or (eq (lispm-desktop-store-job-action job) 'update)
                                     (lispm-desktop-store-job-repair job))
                           (package-desc-dir (cadr former))))
               (added nil)
               (changed nil)
               (source-path (copy-sequence (or (bound-and-true-p find-library-source-path) load-path)))
               ;; What Customize saves and project.el finds is not said
               ;; in the echo area: the window shows what happens.
               (inhibit-message t))
    (when again
      (setq package-alist (delq former package-alist)))
    (dolist (directory (lispm-desktop-store--package-directories))
      (if (or (not (member directory before))
              (and again (file-equal-p directory again)))
          (when-let* ((desc (package-load-descriptor directory)))
            (push desc added))
        ;; A dependency can have been rebuilt in its existing VC checkout.
        ;; Read its descriptor without duplicating the old entry, then
        ;; replace and reload it only when its version changed.
        (when-let* ((fresh (let ((package-alist nil)) (package-load-descriptor directory)))
                    (entry (assq (package-desc-name fresh) package-alist))
                    (old (seq-find (lambda (desc) (file-equal-p (package-desc-dir desc) directory)) (cdr entry)))
                    ((package-vc-p old))
                    ((not (equal (package-desc-version old) (package-desc-version fresh)))))
          (setcdr entry (delq old (cdr entry)))
          (push (package-load-descriptor directory) changed))))
    (let ((root (or (cadr (assq name package-alist)) (error (lispm-desktop-tr "%s is gone") name)))
          (reachable nil))
      (cl-labels ((visit (desc)
                    (when (and desc (not (memq desc reachable)))
                      (push desc reachable)
                      (dolist (required (package-desc-reqs desc))
                        (visit (cadr (assq (car required) package-alist)))))))
        (visit root))
      ;; A new package may replace a feature loaded from a source checkout,
      ;; without a former package descriptor.  Only this item's dependency
      ;; graph takes part; other Emacses may share its package directory.
      ;; Sort the whole graph: unchanged intermediate dependencies still
      ;; determine the order of the packages being reloaded.
      (setq changed (seq-filter (lambda (desc) (or (eq desc root) (memq desc changed) (memq desc added)))
                                (reverse (package--sort-by-dependence reachable)))))
    (dolist (desc changed)
      (dolist (required (package-desc-reqs desc))
        (unless (or (package-installed-p (car required) (cadr required))
                    (locate-library (concat (symbol-name (car required)) ".el") t))
          (error "%s needs %s %s" (package-desc-name desc) (car required)
                 (package-version-join (cadr required))))))
    ;; Use package.el's normal update reload, not forced feature unloading:
    ;; Desktop may already use these libraries.  Dependencies reload first.
    (dolist (desc changed)
      (lispm-desktop-store--activate-and-reload desc name package source-path))
    (unless again
      (unless (memq name package-selected-packages)
        (customize-save-variable 'package-selected-packages (cons name package-selected-packages)))
      (when (consp package)
        (require 'package-vc)
        (unless (assq name package-vc-selected-packages)
          (customize-save-variable
           'package-vc-selected-packages
           (cons (cons name (lispm-desktop-store--plist-without (cdr package) :rev :assets))
                 package-vc-selected-packages)))
        (when (bound-and-true-p package-vc-register-as-project)
          (require 'project)
          (project-remember-projects-under (package-desc-dir (cadr (assq name package-alist)))))))))

(defun lispm-desktop-store--abandon ()
  "Stop the jobs running, as Emacs exits, and undo what they did."
  (dolist (job lispm-desktop-store--jobs)
    (when-let* ((process (lispm-desktop-store-job-process job))
                ((process-live-p process)))
      (setf (lispm-desktop-store-job-stopped job) t)
      (delete-process process)
      (ignore-errors (lispm-desktop-store--undo job))
      (when (lispm-desktop-store-job-file job)
        (ignore-errors (delete-file (lispm-desktop-store-job-file job)))))))

(defun lispm-desktop-store-stop (id)
  "Stop installing or updating the item ID, and those asked for with it.
What it installed so far is undone."
  (interactive (list (lispm-desktop-store--read-item (lispm-desktop-tr "Stop: ") #'lispm-desktop-store--busy-p)))
  (let ((job (lispm-desktop-store--job id)))
    (unless (lispm-desktop-store--busy-p id)
      (user-error (lispm-desktop-tr "Nothing is being installed for that")))
    (unless (lispm-desktop-store--stoppable-p job)
      (user-error (lispm-desktop-tr "%s can no longer be stopped")
                  (plist-get (cdr (lispm-desktop-store-job-item job)) :name)))
    (if (eq (lispm-desktop-store-job-state job) 'running)
        (progn (setf (lispm-desktop-store-job-stopped job) t)
               (delete-process (lispm-desktop-store-job-process job)))
      (let ((group (lispm-desktop-store-job-group job)))
        (dolist (other (memq job lispm-desktop-store--jobs))
          (when (and (eq (lispm-desktop-store-job-group other) group)
                     (eq (lispm-desktop-store-job-state other) 'waiting))
            (lispm-desktop-store--forget-job other))))
      (lispm-desktop-store--render))))

(defun lispm-desktop-store-show-log (id)
  "Show what the Emacs that failed to install or update the item ID said."
  (interactive (list (lispm-desktop-store--read-item
                      (lispm-desktop-tr "Log of: ")
                      (lambda (id) (when-let* ((job (lispm-desktop-store--job id)))
                                     (buffer-live-p (lispm-desktop-store-job-log job)))))))
  (let ((log (and (lispm-desktop-store--job id) (lispm-desktop-store-job-log (lispm-desktop-store--job id)))))
    (unless (buffer-live-p log)
      (user-error (lispm-desktop-tr "There is no log of that")))
    (with-current-buffer log
      (special-mode)
      (goto-char (point-max)))
    (pop-to-buffer log)))

(defun lispm-desktop-store--progress (job)
  "Return how far JOB is, in words of the language LispM speaks, as
\"Installing: downloading, 45%\"."
  (let ((install (eq (lispm-desktop-store-job-action job) 'install)))
    (pcase (lispm-desktop-store-job-state job)
      ('waiting (if install (lispm-desktop-tr "Waiting to install") (lispm-desktop-tr "Waiting to update")))
      ('failed (if install (lispm-desktop-tr "Could not be installed") (lispm-desktop-tr "Could not be updated")))
      (_ (let ((stage (lispm-desktop-tr (nth 2 (assq (lispm-desktop-store-job-stage job) lispm-desktop-store-stages))))
               (percent (round (* 100 (lispm-desktop-store-job-fraction job)))))
           (if install
               (lispm-desktop-tr "Installing: %s, %d%%" stage percent)
             (lispm-desktop-tr "Updating: %s, %d%%" stage percent)))))))

(defun lispm-desktop-store--redraw-soon ()
  "Draw the App Store's window again shortly, its jobs' progress shown."
  (unless (timerp lispm-desktop-store--redraw-timer)
    (setq lispm-desktop-store--redraw-timer
          (run-at-time 0.1 nil (lambda ()
                                 (setq lispm-desktop-store--redraw-timer nil)
                                 (lispm-desktop-store--render))))))

(defun lispm-desktop-store--delete-package (package)
  "Delete PACKAGE, an item's :package, as package.el deletes one.
One that other packages need stays, as said in the echo area."
  (let ((name (lispm-desktop-store--package-name package)))
    (when-let* ((desc (cadr (assq name package-alist))))
      (condition-case err
          (progn
            (package-delete desc)
            ;; Activated from package.el's start, before it read the
            ;; archives, `package-installed-p' asks this list; the
            ;; package would be there still, and not installed again.
            (unless (assq name package-alist)
              (setq package-activated-list (delq name package-activated-list))))
        (error (message (lispm-desktop-tr "App Store: %s stays: %s") name (error-message-string err)))))
    (when (and (consp package) (boundp 'package-vc-selected-packages)
               (assq name package-vc-selected-packages))
      (customize-save-variable 'package-vc-selected-packages
                               (assq-delete-all name (copy-alist package-vc-selected-packages))))))

(defun lispm-desktop-store--remove-detail (id props)
  "Return what uninstalling the item ID, of PROPS, does, in words of the
language LispM speaks."
  (let ((requirers (lispm-desktop-store--requirers id))
        (package (lispm-desktop-store--package-name (plist-get props :package))))
    (concat
     (pcase (plist-get props :kind)
       ('extension (concat (lispm-desktop-tr "It leaves the editor at once.") "  "))
       (_ (if package
              ""
            (lispm-desktop-tr "It stays in Emacs; only its window and its place among the applications go."))))
     (cond ((null package) "")
           ((plist-get props :owned) (lispm-desktop-tr "Its package %s is deleted." package))
           (t (lispm-desktop-tr "Its package %s stays, as it was there before." package)))
     (when requirers
       (concat "  " (lispm-desktop-tr-n "%s needs it." "%s need it." (length requirers)
                                        (lispm-desktop-platinum-quoted-names requirers))))
     (when-let* ((skills (lispm-desktop-store--installed-skills id)))
       (concat "  " (lispm-desktop-tr-n "Agents no longer find its skill %s." "Agents no longer find its skills %s."
                                        (length skills) (lispm-desktop-store--names skills)))))))

(defun lispm-desktop-store--unload (feature)
  "Unload FEATURE when it is loaded, as `unload-feature' does by force;
what cannot be unloaded is said, and stays until Emacs restarts."
  (when (featurep feature)
    (condition-case err
        (unload-feature feature t)
      (error (message (lispm-desktop-tr "App Store: %s stays loaded until Emacs restarts: %s")
                      feature (error-message-string err))))))

(defun lispm-desktop-store--remove-1 (id props)
  "Uninstall the item ID, of PROPS, unasked, and forget it; the skills that
came with it go too."
  (pcase (plist-get props :kind)
    ('app (lispm-desktop-needs-unguard-all (lispm-desktop-store--needs id))
          (lispm-desktop-store--unload (plist-get props :feature))
          (lispm-desktop-app-window-close id)
          (lispm-desktop-remove-app id)
          (when (fboundp 'lispm-desktop-remove-alias)
            (lispm-desktop-remove-alias id)))
    ('extension (lispm-desktop-needs-unguard-all (lispm-desktop-store--needs id))
                (lispm-desktop-store--unload (plist-get props :feature))))
  (when (plist-get props :owned)
    (lispm-desktop-store--quietly
      (lispm-desktop-store--delete-package (plist-get props :package))))
  (lispm-desktop-store--forget id)
  (lispm-desktop-store--sync-skills))

(provide 'lispm-desktop-store-jobs)
;;; lispm-desktop-store-jobs.el ends here
