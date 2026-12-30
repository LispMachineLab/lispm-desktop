;;; lispm-desktop-update-checkouts.el --- Checkouts for Update  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-update.el.

;;; Code:

(require 'lispm-desktop-store-installer)
(require 'lispm-desktop-update-clean)
(require 'lispm-desktop-watchdog)
(require 'lispm-exec)
(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)

(defvar lispm-desktop-setup--in-progress)
(defvar lispm-desktop-update-check-automatically)
(defvar lispm-desktop-update-schedule)
(defvar lispm-desktop-update-channel)
(defvar lispm-desktop-update-projects)
(defvar lispm-desktop-update-release-regexp)
(defvar lispm-desktop-update-beta-regexp)
(defvar lispm-desktop-update--checking)
(defvar lispm-desktop-update--waiting)
(defvar lispm-desktop-update--checked)
(defvar lispm-desktop-update--results)
(defvar lispm-desktop-update--announced)
(defvar lispm-desktop-update--announced-kept)
(defvar lispm-desktop-update--requested)
(defvar lispm-desktop-update--installed)
(defvar lispm-desktop-update--installed-generation)
(defvar lispm-desktop-update--working-out)
(defvar lispm-desktop-update--boot-commits)
(defvar lispm-desktop-update--timer)
(defvar lispm-desktop-update-changed-hook)
(defvar lispm-desktop-update-check-hook)
(declare-function lispm-desktop-update-installs-on-quit-p "lispm-desktop-update" ())
(declare-function lispm-desktop-update--offer "lispm-desktop-update" (asked))
(declare-function lispm-desktop-update--save "lispm-desktop-update" ())
(declare-function lispm-desktop-kernel-exec "lispm-desktop-kernel" (program args callback &rest keys))
(declare-function lispm-desktop-auth-prompt-active-p "lispm-desktop-auth" ())

;;;; Git

(defun lispm-desktop-update--environment ()
  "Return the environment git runs in: no repository of Emacs's own, as an
inherited GIT_DIR would name, and no prompt for a password."
  (append '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE" "GIT_TERMINAL_PROMPT=0")
          process-environment))

(defun lispm-desktop-update--git (directory &rest args)
  "Run git with ARGS in DIRECTORY and wait; return what it printed, trimmed,
or nil when it failed."
  (let ((default-directory (file-name-as-directory directory))
        (process-environment (lispm-desktop-update--environment)))
    (with-temp-buffer
      (when (eql 0 (apply #'call-process "git" nil '(t nil) nil args))
        (string-trim (buffer-string))))))

(defun lispm-desktop-update--git-async (directory args callback)
  "Run git with ARGS in DIRECTORY in the background, then call CALLBACK with
what it printed, trimmed, or nil when it failed, and what it said then.
lispm-kernel runs it when it runs, see `lispm-exec'."
  (let ((default-directory (file-name-as-directory directory))
        (process-environment (lispm-desktop-update--environment))
        (runner (if (fboundp 'lispm-desktop-kernel-exec)
                    (lambda (prog a cb)
                      (lispm-desktop-kernel-exec
                       prog a cb :owner 'update :priority -20))
                  #'lispm-exec)))
    (funcall runner "git" args
             (lambda (exit output errors)
               (if (eql exit 0)
                   (funcall callback (string-trim output) nil)
                 (let ((said (string-trim (concat errors (if (string-empty-p errors) output "")))))
                   (funcall callback nil (cond ((stringp exit) exit)
                                               ((string-empty-p said) (lispm-desktop-tr-noop "git failed"))
                                               (t said)))))))))

(defun lispm-desktop-update--git-steps (directory steps callback)
  "Run STEPS of git in DIRECTORY in the background, one after another.
Each step is (ARGS . NEXT): ARGS, or a function returning them once the
steps before have run, or nil when the step is not needed then; NEXT is
called with what git printed, or nil when it failed, and what it said
then, and returns t to go on with the steps, or a result to stop with.
CALLBACK is called with the result, or nil when every step went on."
  (if (null steps)
      (funcall callback nil)
    (pcase-let* ((`(,args . ,next) (car steps))
                 (args (if (functionp args) (funcall args) args)))
      (if (null args)
          (lispm-desktop-update--git-steps directory (cdr steps) callback)
        (lispm-desktop-update--git-async
         directory args
         (lambda (output errors)
           (let ((result (funcall next output errors)))
             (if (eq result t)
                 (lispm-desktop-update--git-steps directory (cdr steps) callback)
               (funcall callback result)))))))))

;;;; Checkouts

(defun lispm-desktop-update--top-of (top)
  "Return TOP, what git said the top of a checkout is, as a directory, or nil."
  (and top (not (string-empty-p top))
       (file-name-as-directory (file-truename top))))

(defun lispm-desktop-update--top (directory &optional callback)
  "Return the top of the git checkout holding DIRECTORY, or nil.
With CALLBACK, call it with that instead, git running in the background."
  (cond ((not (file-directory-p directory))
         (if callback (funcall callback nil) nil))
        (callback
         (lispm-desktop-update--git-async directory '("rev-parse" "--show-toplevel")
                                          (lambda (top _errors)
                                            (funcall callback (lispm-desktop-update--top-of top)))))
        (t (lispm-desktop-update--top-of
            (lispm-desktop-update--git directory "rev-parse" "--show-toplevel")))))

(defun lispm-desktop-update--package (directory)
  "Return the name of the package whose directory DIRECTORY is, the top of
a checkout package-vc made in `package-user-dir', or nil when it is none."
  (let ((directory (directory-file-name (file-truename directory))))
    (and (boundp 'package-user-dir)
         (equal (file-name-directory directory)
                (file-name-as-directory (file-truename package-user-dir)))
         (intern (file-name-nondirectory directory)))))

(defun lispm-desktop-update--checkouts-of (projects tops)
  "Return the checkouts of PROJECTS, (NAME . DIRECTORY) each, whose tops
of their checkouts TOPS are, each or nil, a checkout once."
  (let ((seen nil) (checkouts nil))
    (cl-mapc (lambda (project top)
               (when (and top (not (member top seen)))
                 (push top seen)
                 (push (cons (car project) top) checkouts)))
             projects tops)
    (nreverse checkouts)))

(defun lispm-desktop-update-checkouts (&optional callback)
  "Return the checkouts of the LispM projects this Emacs runs, (NAME .
DIRECTORY) each, DIRECTORY the top of the checkout: a project's own, or
the package package-vc installed it as, see
`lispm-desktop-update--package'.  A project not in a git checkout, as a
package from the archives, is left out; so is a project in the checkout
of one before it, as when the projects were one.  With CALLBACK, call it
with them instead, git running in the background, and return nil."
  (let* ((projects (seq-keep (pcase-lambda (`(,name . ,file))
                               (when-let* ((library (locate-library file t)))
                                 (cons name (file-truename (file-name-directory library)))))
                             lispm-desktop-update-projects))
         (left (length projects))
         (tops (make-vector left nil)))
    (cond ((not callback)
           (lispm-desktop-update--checkouts-of
            projects (mapcar (lambda (project) (lispm-desktop-update--top (cdr project))) projects)))
          ((zerop left) (funcall callback nil))
          (t (seq-do-indexed
              (lambda (project index)
                (lispm-desktop-update--top
                 (cdr project)
                 (lambda (top)
                   (aset tops index top)
                   (when (zerop (setq left (1- left)))
                     (funcall callback (lispm-desktop-update--checkouts-of projects (append tops nil)))))))
              projects)
             nil))))

(defun lispm-desktop-update--release-version (tag &optional channel)
  "Return the version TAG releases for CHANNEL, as \"0.2.0\" (or
\"0.2.0-beta.1\" on `beta'), or nil when TAG is no release."
  (let* ((ch (or channel
                 (and (boundp 'lispm-desktop-update-channel)
                      lispm-desktop-update-channel)
                 'stable))
         (re (if (eq ch 'beta)
                 lispm-desktop-update-beta-regexp
               lispm-desktop-update-release-regexp)))
    (and tag (string-match re tag) (match-string 1 tag))))

(defconst lispm-desktop-update--describe
  '("describe" "--tags" "--long" "--match" "v[0-9]*.[0-9]*.[0-9]*")
  "How git describes a checkout's commit by its latest release.")

(defun lispm-desktop-update--describe-args (&optional _channel)
  "Return git describe arguments recognizing installed stable and beta tags."
  lispm-desktop-update--describe)

(defconst lispm-desktop-update--last-commit '("log" "-1" "--format=%h, %cs")
  "How git tells a checkout's commit and its date.")

(defun lispm-desktop-update--described (described)
  "Return what a checkout holds, as `lispm-desktop-update-version' tells
it, from DESCRIBED, what git describe said of it; nil when it said
nothing of a supported release."
  (when (and described
             (string-match "\\`\\(v.+\\)-\\([0-9]+\\)-g\\([0-9a-f]+\\)\\'" described))
    (let* ((tag (match-string 1 described))
           (since (string-to-number (match-string 2 described)))
           (commit (match-string 3 described))
           (ver (lispm-desktop-update--release-version tag 'beta)))
      (when ver
        (if (zerop since)
            ver
          (format "%s+%d, %s" ver since commit))))))

(defun lispm-desktop-update-version (directory &optional callback)
  "Return what the checkout DIRECTORY holds, or nil: its release, as
\"0.2.0\"; past it, the release, how many commits since and the commit,
as \"0.2.0+3, 626d068\"; before the first release, the commit and its
date, as \"626d068, 2026-10-20\".  With CALLBACK, call it with that
instead, git running in the background."
  (let ((describe (lispm-desktop-update--describe-args)))
    (if (not callback)
        (or (lispm-desktop-update--described
             (apply #'lispm-desktop-update--git directory describe))
            (apply #'lispm-desktop-update--git directory lispm-desktop-update--last-commit))
      (lispm-desktop-update--git-async
       directory describe
       (lambda (described _errors)
         (if-let* ((version (lispm-desktop-update--described described)))
             (funcall callback version)
           (lispm-desktop-update--git-async directory lispm-desktop-update--last-commit
                                            (lambda (commit _errors) (funcall callback commit)))))))))

(defun lispm-desktop-update--changes (log)
  "Return the changes LOG tells of, the newest first; LOG is what
`git log --first-parent --format=%s%x1f%b%x1e' printed of them.
The changes are read along the branch's own line, a merged pull request
being one: its title and number, as \"Mend the close box (#26)\", from a
GitHub merge commit's body and subject; any other commit is its subject.
The commits a pull request brought are not listed: in a checkout cloned
shallow, as install.sh clones them, those of a branch older than the
checkout's commit would list most of the history again."
  (delq nil
        (mapcar (lambda (entry)
                  (pcase-let* ((`(,subject ,body) (split-string entry "\x1f"))
                               (subject (string-trim subject))
                               (number (and (string-match "\\`Merge pull request #\\([0-9]+\\) from "
                                                          subject)
                                            (match-string 1 subject)))
                               (title (car (split-string (or body "") "\n" t "[ \t]+"))))
                    (cond ((string-empty-p subject) nil)
                          ((and number title) (format "%s (#%s)" title number))
                          (t subject))))
                (split-string (or log "") "\x1e" t "[ \t\n]+"))))

(defun lispm-desktop-update-title (update)
  "Return what UPDATE is called: its project, and the version it brings,
as \"LispM Desktop 0.3.0\"."
  (string-join (delq nil (list (plist-get update :name)
                               (lispm-desktop-update--release-version (plist-get update :release))))
               " "))

(defvar lispm-desktop-update--check-generation 0
  "Monotonic generation counter invalidating superseded in-flight checks.")

(defun lispm-desktop-update-set-channel (channel)
  "Switch `lispm-desktop-update-channel' to CHANNEL (`stable' or `beta').
Invalidates any pending updates and in-flight checks from the old channel."
  (setq lispm-desktop-update-channel (if (eq channel 'beta) 'beta 'stable)
        lispm-desktop-update--check-generation (1+ lispm-desktop-update--check-generation)
        lispm-desktop-update--checking nil
        lispm-desktop-update--waiting nil
        lispm-desktop-update--results nil
        lispm-desktop-update--checked nil
        lispm-desktop-update--requested nil
        lispm-desktop-update--announced nil
        lispm-desktop-update--announced-kept nil)
  (lispm-desktop-update--forget-installed)
  (run-hooks 'lispm-desktop-update-changed-hook))

(defun lispm-desktop-update--forget-installed ()
  "Forget what the checkouts hold, to be worked out anew."
  (setq lispm-desktop-update--installed nil
        lispm-desktop-update--installed-generation (1+ lispm-desktop-update--installed-generation)))

(defun lispm-desktop-update--work-out-installed ()
  "Work out what the checkouts hold in the background, git running for
each at once; then keep it and run `lispm-desktop-update-changed-hook'."
  (unless lispm-desktop-update--working-out
    (setq lispm-desktop-update--working-out t)
    (let ((generation lispm-desktop-update--installed-generation))
      (cl-flet ((done (installed)
                  (setq lispm-desktop-update--working-out nil)
                  (when (= generation lispm-desktop-update--installed-generation)
                    (setq lispm-desktop-update--installed installed))
                  (run-hooks 'lispm-desktop-update-changed-hook)))
        (lispm-desktop-update-checkouts
         (lambda (checkouts)
           (let* ((left (length checkouts))
                  (installed (mapcar (pcase-lambda (`(,name . ,directory)) (list name directory nil))
                                     checkouts)))
             (if (zerop left)
                 (done nil)
               (dolist (entry installed)
                 (lispm-desktop-update-version
                  (nth 1 entry)
                  (lambda (version)
                    (setf (nth 2 entry) version)
                    (when (zerop (setq left (1- left)))
                      (done installed)))))))))))))

(defun lispm-desktop-update-installed ()
  "Return the checkouts of LispM and what each holds, (NAME DIRECTORY
VERSION) each, VERSION as `lispm-desktop-update-version' tells it.  It is
worked out once, and again after a check or an install, in the
background: until it is, this returns nil, and once it is,
`lispm-desktop-update-changed-hook' runs."
  (or lispm-desktop-update--installed
      (progn (lispm-desktop-update--work-out-installed)
             nil)))

(defun lispm-desktop-update--desktop-p (directory)
  "Return non-nil when DIRECTORY is the top of the desktop's own checkout.
Matches both standalone `lispm-desktop' and the monorepo containing `desktop/'."
  (let ((dir (file-name-as-directory (file-truename directory)))
        (desktop (file-name-as-directory (file-truename lispm-desktop-directory))))
    (or (equal dir desktop)
        (equal (expand-file-name "desktop/" dir) desktop))))

(defconst lispm-desktop-update-app-files
  '("install.sh" "install.ps1" "macos" "desktop/install.sh" "desktop/install.ps1" "desktop/macos")
  "The files of lispm-desktop the platform installer manages: install.sh,
install.ps1, and macos/ (at the root or under desktop/ in a monorepo).")

(defun lispm-desktop-update--check-checkout (name directory callback &optional channel)
  "Fetch the branch the checkout DIRECTORY of the project NAME follows, and
the tags of its commits, in the background, then call CALLBACK with what
was found, a plist:

  :name       NAME
  :directory  DIRECTORY
  :state      `current', up to date; `update', a release is ready;
              `kept', left as it is; `failed', the check failed
  :reason     why it was kept, or what failed: in English, translated
              where shown, or as git said it
  :release    the tag of the branch's latest release
  :from, :to  the commit the checkout holds, and the release's
  :changes    the subjects of the commits the update brings
  :app        non-nil when the update changes LispM.app
  :package    the name of the package DIRECTORY is, see
              `lispm-desktop-update--package'

The latest release is the tag of the highest version on the branch for
CHANNEL (default `lispm-desktop-update-channel')."
  (let* ((ch (lispm-desktop-store--release-channel channel))
         (package (lispm-desktop-update--package directory))
         (result (list :name name :directory directory :state 'current :package package))
         (branch "@{upstream}")
         (shallow nil)
         (own nil)
         (installed-tag nil)
         (exclude nil)
         (release nil)
         (untracked nil)
         (ignore-case nil))
    (cl-flet ((stop (state reason)
                (plist-put (plist-put result :state state) :reason reason)))
      (lispm-desktop-update--git-steps
       directory
       `((("rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{upstream}")
          . ,(lambda (output _errors)
               (cond (output t)
                     (package (setq branch "origin/HEAD") t)
                     (t (stop 'kept (lispm-desktop-tr-noop "follows no branch"))))))
         (("rev-parse" "--is-shallow-repository")
          . ,(lambda (output _errors) (setq shallow (equal output "true")) t))
         (("tag" "--points-at" "HEAD" "--list" "v*")
          . ,(lambda (output _errors)
               (let ((tags (seq-filter (lambda (tag) (lispm-desktop-store--parse-version tag 'beta))
                                       (and output (split-string output "\n" t)))))
                 (setq installed-tag
                       (car (sort tags (lambda (a b) (lispm-desktop-store--version-less-p b a))))))
               t))
         (,(lambda () (and shallow (lispm-desktop-store--own-release-args ch)))
          . ,(lambda (output _errors)
               (when (and output (lispm-desktop-store--parse-version output ch))
                 (setq own output))
               t))
         (,(lambda () (and own `("ls-remote" "--tags" ,@(and package '("origin")))))
          . ,(lambda (output _errors)
               (setq exclude (and output (lispm-desktop-store--shallow-exclude own output ch)))
               t))
         ;; Tags come along with the commits they name.
         (,(lambda () `("fetch" "--quiet" ,@exclude ,@(and package '("origin"))))
          . ,(lambda (output errors)
               (or (and output t)
                   (stop 'failed (string-remove-prefix "fatal: " (car (split-string errors "\n")))))))
         (,(lambda () (list "tag" "--list" "v*" "--merged" branch))
          . ,(lambda (output _errors)
               (let* ((tags (seq-filter
                             (lambda (tag) (lispm-desktop-update--release-version tag ch))
                             (and output (split-string output "\n" t))))
                      (sorted (sort tags (lambda (a b)
                                           (lispm-desktop-store--version-less-p b a)))))
                 (setq release (car sorted)))
               (when release
                 (setq result (plist-put result :release release)))
               (cond
                ((null release) result)
                ;; Never downgrade an installed SemVer (including beta) to a lower tag.
                ((and installed-tag
                      (lispm-desktop-store--version-less-p release installed-tag))
                 result)
                (t t))))
         (,(lambda () (list "rev-parse" "HEAD" (concat release "^{commit}")))
          . ,(lambda (output _errors)
               (pcase (and output (split-string output "\n"))
                 (`(,from ,to)
                  (setq result (plist-put (plist-put result :from from) :to to))
                  (or (not (equal from to)) result))
                 (_ (stop 'failed (lispm-desktop-tr-noop "its commits do not read"))))))
         ;; Newer than the release, as a developer's checkout is.
         (,(lambda () (list "merge-base" "--is-ancestor" release "HEAD"))
          . ,(lambda (output _errors) (or (not output) result)))
         (,(lambda () (list "merge-base" "--is-ancestor" "HEAD" release))
          . ,(lambda (output _errors)
               (or (and output t) (stop 'kept (lispm-desktop-tr-noop "has commits of its own")))))
         (("status" "--porcelain" "--untracked-files=no" "--ignore-submodules=none")
          . ,(lambda (output _errors)
               (or (equal output "") (stop 'kept (lispm-desktop-tr-noop "has changes of its own")))))
         (("-c" "core.quotePath=false" "ls-files" "--others")
          . ,(lambda (output _errors)
               (setq untracked (and output (not (equal output ""))
                                    (split-string output "\n" t)))
               t))
         (,(lambda () (and untracked '("config" "--bool" "core.ignorecase")))
          . ,(lambda (output _errors)
               (setq ignore-case (equal output "true"))
               t))
         (,(lambda () (and untracked
                           (list "-c" "core.quotePath=false"
                                 "ls-tree" "-r" "--name-only" "--full-tree" release)))
          . ,(lambda (output _errors)
               (if (lispm-desktop-update--tree-collision-p output untracked ignore-case)
                   (stop 'kept (lispm-desktop-tr-noop "has changes of its own"))
                 t)))
         (,(lambda () (list "log" "--first-parent" "--format=%s%x1f%b%x1e" (concat "HEAD.." release)))
          . ,(lambda (output _errors)
               (setq result (plist-put result :changes (lispm-desktop-update--changes output)))
               t))
         (,(lambda () `("diff" "--name-only" "HEAD" ,release "--" ,@lispm-desktop-update-app-files))
          . ,(lambda (output _errors)
               (setq result
                     (plist-put (plist-put result :state 'update)
                                :app (and (lispm-desktop-update--desktop-p directory)
                                          (not (member output '(nil ""))))))
               t))
         (,(lambda ()
             (and (lispm-desktop-update--desktop-p directory)
                  (file-readable-p (expand-file-name "desktop/lisp/lispm-desktop-deps.el" directory))
                  (list "ls-tree" "--name-only" release "--"
                        "lisp/lispm-desktop-deps.el" "desktop/lisp/lispm-desktop-deps.el")))
          . ,(lambda (output _errors)
               (when (member output '(nil ""))
                 (setq result (plist-put (plist-put result :split-migration t) :app t)))
               result)))
       (lambda (stopped) (funcall callback (or stopped result)))))))

;;;; Checking

(defun lispm-desktop-update-updates ()
  "Return the updates the last check found, one plist a checkout.
Targets suppressed by a previous automatic rollback are excluded unless
an update was explicitly requested by the user."
  (seq-filter
   (lambda (result)
     (and (eq (plist-get result :state) 'update)
          (or lispm-desktop-update--requested
              (not (lispm-watchdog-target-suppressed-p
                    (plist-get result :directory)
                    (plist-get result :to))))))
   lispm-desktop-update--results))

(defun lispm-desktop-update--record-boot-commits ()
  "Record in the background the commit each checkout held at startup."
  (unless lispm-desktop-update--boot-commits
    (lispm-desktop-update-checkouts
     (lambda (checkouts)
       (let ((left (length checkouts))
             (commits nil))
         (dolist (checkout checkouts)
           (let ((directory (cdr checkout)))
             (lispm-desktop-update--git-async
              directory '("rev-parse" "HEAD")
              (lambda (commit _errors)
                (when (and commit (not (string-empty-p commit)))
                  (push (cons directory commit) commits))
                (when (and (zerop (setq left (1- left)))
                           (null lispm-desktop-update--boot-commits))
                  (setq lispm-desktop-update--boot-commits
                        (nreverse commits))))))))))))

(defun lispm-desktop-update-restarts ()
  "Return checkouts whose commit on disk moved since LispM started."
  (seq-filter
   (lambda (result)
     (and (not (memq (plist-get result :state) '(update failed)))
          (when-let* ((from (plist-get result :from))
                      (boot (alist-get (plist-get result :directory)
                                       lispm-desktop-update--boot-commits
                                       nil nil #'equal)))
            (not (equal from boot)))))
   lispm-desktop-update--results))

(defun lispm-desktop-update-checking-p ()
  "Return non-nil while Software Update checks."
  lispm-desktop-update--checking)

(defun lispm-desktop-update-last-check ()
  "Return when Software Update last checked, or nil."
  lispm-desktop-update--checked)

(defun lispm-desktop-update-results ()
  "Return what the last check found, a plist a checkout."
  lispm-desktop-update--results)

(defun lispm-desktop-update-check (&optional callback)
  "Check for updates of LispM in the background.
CALLBACK, when given, is called with the updates found once done; while
a check runs already, once it ends."
  (interactive)
  (when callback
    (setq lispm-desktop-update--waiting (append lispm-desktop-update--waiting (list callback))))
  (if lispm-desktop-update--checking
      (when (called-interactively-p 'any)
        (message (lispm-desktop-tr "Software Update is checking already")))
    (let ((gen lispm-desktop-update--check-generation)
          (ch (lispm-desktop-store--release-channel)))
      (setq lispm-desktop-update--checking t)
      (run-hooks 'lispm-desktop-update-check-hook)
      (run-hooks 'lispm-desktop-update-changed-hook)
      (lispm-desktop-update-checkouts
       (lambda (checkouts)
         (when (= gen lispm-desktop-update--check-generation)
           (lispm-desktop-update--check-checkouts checkouts gen ch)))))))

(defun lispm-desktop-update--check-checkouts (checkouts &optional gen channel)
  "Check CHECKOUTS for updates in the background for GEN and CHANNEL."
  (let* ((gen (or gen lispm-desktop-update--check-generation))
         (ch (lispm-desktop-store--release-channel channel))
         (left (length checkouts))
         (results (make-vector left nil)))
    (cl-flet ((finish ()
                (when (= gen lispm-desktop-update--check-generation)
                  (lispm-desktop-update--forget-installed)
                  (setq lispm-desktop-update--checking nil
                        lispm-desktop-update--results (append results nil))
                  (unless (seq-find (lambda (result) (eq (plist-get result :state) 'failed))
                                    lispm-desktop-update--results)
                    (setq lispm-desktop-update--checked (current-time))
                    (lispm-desktop-update--save))
                  (run-hooks 'lispm-desktop-update-changed-hook)
                  (let ((waiting lispm-desktop-update--waiting))
                    (setq lispm-desktop-update--waiting nil)
                    (dolist (function waiting)
                      (funcall function (lispm-desktop-update-updates)))))))
      (if (null checkouts)
          (finish)
        (seq-do-indexed
         (pcase-lambda (`(,name . ,directory) index)
           (lispm-desktop-update--check-checkout
            name directory
            (lambda (result)
              (when (= gen lispm-desktop-update--check-generation)
                (aset results index result)
                (when (zerop (setq left (1- left)))
                  (finish))))
            ch))
         checkouts)))))

(defun lispm-desktop-update--interval ()
  "Return the seconds between the checks Software Update makes by itself."
  (pcase lispm-desktop-update-schedule
    ('weekly (* 7 24 60 60))
    (_ (* 24 60 60))))

(defun lispm-desktop-update--due-p ()
  "Return non-nil when a check by itself is due."
  (or (null lispm-desktop-update--checked)
      (>= (float-time (time-since lispm-desktop-update--checked))
          (lispm-desktop-update--interval))))

(defun lispm-desktop-update--blocked-p ()
  "Return non-nil while setup or an Auth lock screen blocks background checks."
  (or (bound-and-true-p lispm-desktop-setup--in-progress)
      (and (fboundp 'lispm-desktop-auth-prompt-active-p)
           (lispm-desktop-auth-prompt-active-p))))

(defun lispm-desktop-update--tick ()
  "Check, when checking by itself is on and a check is due; then tell of
what was found.  This runs from `lispm-desktop-update--timer'."
  (when (and lispm-desktop-update-check-automatically
             (not lispm-desktop-update--checking)
             (lispm-desktop-update--due-p))
    (if (lispm-desktop-update--blocked-p)
        (run-at-time 60 nil #'lispm-desktop-update--tick)
      (lispm-desktop-update-check #'lispm-desktop-update--announce))))

(defun lispm-desktop-update--summary (updates)
  "Return a line telling what UPDATES bring, by project, in the language
LispM speaks."
  (mapconcat (lambda (update)
               (let ((count (length (plist-get update :changes))))
                 (if (zerop count)
                     (lispm-desktop-update-title update)
                   (lispm-desktop-tr-n "%s, %d change" "%s, %d changes" count
                                       (lispm-desktop-update-title update) count))))
             updates "; "))

(defun lispm-desktop-update-kept-releases ()
  "Return kept checkouts from the last check that have a newer release."
  (seq-filter
   (lambda (result)
     (let ((from (plist-get result :from))
           (to (plist-get result :to)))
       (and (eq (plist-get result :state) 'kept)
            (plist-get result :release)
            from to
            (not (equal from to)))))
   lispm-desktop-update--results))

(defalias 'lispm-desktop-update--kept-releases #'lispm-desktop-update-kept-releases)

(defun lispm-desktop-update--announce (updates)
  "Tell of UPDATES, found by a check of Software Update's own, once.
When they install by themselves, as LispM quits, a line says so;
otherwise an alert asks, once Emacs is idle.  When no automatic update
can apply because checkouts are kept locally, mention their newer
releases once."
  (if updates
      (let ((commits (mapcar (lambda (update) (plist-get update :to)) updates)))
        (unless (equal commits lispm-desktop-update--announced)
          (setq lispm-desktop-update--announced commits)
          (if (lispm-desktop-update-installs-on-quit-p)
              (message (lispm-desktop-tr "Software Update: %s; installed when LispM quits.")
                       (lispm-desktop-update--summary updates))
            (run-with-idle-timer 2 nil #'lispm-desktop-update--offer nil))))
    (when-let* ((kept (lispm-desktop-update-kept-releases))
                (commits (mapcar (lambda (result) (plist-get result :to)) kept)))
      (unless (equal commits lispm-desktop-update--announced-kept)
        (setq lispm-desktop-update--announced-kept commits)
        (message "%s: %s"
                 (lispm-desktop-tr "Software Update")
                 (lispm-desktop-update--kept-summary kept))))))

(provide 'lispm-desktop-update-checkouts)
;;; lispm-desktop-update-checkouts.el ends here
