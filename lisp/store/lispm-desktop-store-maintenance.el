;;; lispm-desktop-store-maintenance.el --- Maintenance for Store  -*- lexical-binding: t; -*-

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
(require 'lispm-desktop-app-ui)
(require 'lispm-desktop-store-installer)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-update)
(require 'lispm-desktop-loading)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")
(require 'lispm-desktop-store-jobs "store/lispm-desktop-store-jobs")
(require 'lispm-desktop-store-packages "store/lispm-desktop-store-packages")

(declare-function lispm-desktop-store--read-item "store/lispm-desktop-store-grid" (prompt &optional predicate))
(declare-function lispm-desktop-store--render "store/lispm-desktop-store-search" ())
(declare-function lispm-desktop-store-show "store/lispm-desktop-store-commands" ())
(defvar lispm-desktop-setup--in-progress)
(defvar package-vc-selected-packages)
(defvar lispm-desktop-finder-folders)
(defvar lispm-desktop-store-catalogs)
(defvar lispm-desktop-store-update-automatically)
(defvar lispm-desktop-store-installed)
(defvar lispm-desktop-store-buffer-name)
(declare-function lispm-desktop-store--install-defaults "lispm-desktop-store" ())
(declare-function lispm-desktop-auth-prompt-active-p "lispm-desktop-auth" ())
(declare-function lispm-desktop-finder-open-directory "lispm-desktop-finder" (directory))
(declare-function lispm-desktop-bundles-folder-items "lispm-desktop-bundles" ())
(declare-function lispm-desktop-bundles-menu-items "lispm-desktop-bundles" ())

;;;;; What an item leaves

(defun lispm-desktop-store--same-need-p (need other)
  "Return non-nil when NEED and OTHER are the same need."
  (equal (lispm-desktop-needs-key need) (lispm-desktop-needs-key other)))

(defun lispm-desktop-store--needs-leftovers (id)
  "Return what the item ID needs that Homebrew installed and nothing else
uses once it is uninstalled: no other item, installed or an application
built in, and no command but the item's own, see
`lispm-desktop-needs-guarded-p'."
  (let* ((needs (lispm-desktop-store--needs id))
         (own (mapcan (lambda (need) (copy-sequence (lispm-desktop-needs-get need :commands))) needs))
         (others (append (mapcan (pcase-lambda (`(,app . ,_))
                                   (unless (eq app id)
                                     (copy-sequence (ignore-errors (lispm-desktop-app-ui-needs app)))))
                                 lispm-desktop-apps)
                         (mapcan (pcase-lambda (`(,other . ,_))
                                   (unless (eq other id)
                                     (copy-sequence (lispm-desktop-store--needs other))))
                                 lispm-desktop-store-installed))))
    (seq-uniq (seq-filter (lambda (need)
                            (and (lispm-desktop-needs-brewed-p need)
                                 (not (seq-find (lambda (other) (lispm-desktop-store--same-need-p need other))
                                                others))
                                 (not (lispm-desktop-needs-guarded-p need own))))
                          needs)
              #'lispm-desktop-store--same-need-p)))

(defun lispm-desktop-store--package-leftovers (id props)
  "Return the names of the packages the package of the item ID, of PROPS,
brought along that nothing else needs once it is deleted, those needing
another first: none chosen, as package.el keeps the packages installed
by hand, none another item's, none outside `package-user-dir', and none
that a package staying requires.  Only for a package the App Store
installed, which it deletes."
  (when-let* (((plist-get props :owned))
              (name (lispm-desktop-store--package-name (plist-get props :package)))
              ((assq name package-alist)))
    (let ((wanted (append package-selected-packages
                          (mapcar #'car (bound-and-true-p package-vc-selected-packages))
                          (mapcan (pcase-lambda (`(,other . ,other-props))
                                    (when-let* (((not (eq other id)))
                                                (package (plist-get other-props :package)))
                                      (list (lispm-desktop-store--package-name package))))
                                  lispm-desktop-store-installed)))
          (gone (list name))
          (more t))
      ;; A package goes once every package requiring it goes: the
      ;; packages requiring it come before it in GONE, reversed.
      (while more
        (setq more nil)
        (dolist (candidate (mapcan (lambda (package)
                                     (when-let* ((desc (cadr (assq package package-alist))))
                                       (mapcar #'car (package-desc-reqs desc))))
                                   gone))
          (when-let* (((not (memq candidate gone)))
                      ((not (memq candidate wanted)))
                      (desc (cadr (assq candidate package-alist)))
                      ((file-in-directory-p (package-desc-dir desc) package-user-dir))
                      ((seq-every-p (pcase-lambda (`(,other ,other-desc . ,_))
                                      (or (memq other gone)
                                          (not (assq candidate (package-desc-reqs other-desc)))))
                                    package-alist)))
            (push candidate gone)
            (setq more t))))
      (cdr (reverse gone)))))

(defun lispm-desktop-store--and (words)
  "Return WORDS, strings, as a sentence lists them, in the language LispM
speaks."
  (if (cdr words)
      (lispm-desktop-tr "%s and %s" (string-join (butlast words) (lispm-desktop-tr-in "list" ", "))
                        (car (last words)))
    (car words)))

(defun lispm-desktop-store--leftovers-text (needs packages)
  "Return what the alert says of NEEDS and PACKAGES, which uninstalling an
item leaves and nothing else uses, in the language LispM speaks: a
sentence of its own for programs, packages, or both, each whole."
  (let ((programs (and needs (lispm-desktop-store--and (mapcar #'lispm-desktop-needs-name needs))))
        (names (and packages (lispm-desktop-store--and (mapcar #'symbol-name packages)))))
    (cond ((null packages)
           (lispm-desktop-tr-n
            "It brought %s from Homebrew, which nothing else uses: Uninstall leaves it, Uninstall All uninstalls it too."
            "It brought %s from Homebrew, which nothing else uses: Uninstall leaves them, Uninstall All uninstalls them too."
            (length needs) programs))
          ((null needs)
           (lispm-desktop-tr-n
            "It brought the package %s, which nothing else uses: Uninstall leaves it, Uninstall All deletes it too."
            "It brought the packages %s, which nothing else uses: Uninstall leaves them, Uninstall All deletes them too."
            (length packages) names))
          (t (lispm-desktop-tr-n
              "It brought %s from Homebrew and the package %s, which nothing else uses: Uninstall leaves them, Uninstall All removes them too."
              "It brought %s from Homebrew and the packages %s, which nothing else uses: Uninstall leaves them, Uninstall All removes them too."
              (length packages) programs names)))))

(defun lispm-desktop-store--confirm-uninstall (id props needs packages)
  "Ask whether to uninstall the item ID, of PROPS, which leaves NEEDS and
PACKAGES that nothing else uses.  Return nil to keep it, `item' to
uninstall it alone, Uninstall, the default, or `all' for them too,
Uninstall All: an alert with three buttons asks, as Mac OS 9's asked
whether to save, Uninstall All standing apart at the left.  The alert
is as wide as Mac OS 9's, so the buttons do not name what is left; its
words do."
  (let ((question (lispm-desktop-tr "Uninstall “%s”?" (plist-get props :name)))
        (detail (lispm-desktop-store--remove-detail id props)))
    (if (not (or needs packages))
        (and (lispm-desktop-store--confirm question detail nil (lispm-desktop-tr "Uninstall")) 'item)
      (pcase (lispm-ui-alert
              'caution question
              `((,(lispm-desktop-tr "Uninstall All") all nil ?\M-a) (,(lispm-desktop-tr "Cancel") cancel cancel)
                (,(lispm-desktop-tr "Uninstall") item default))
              (string-trim (concat detail "  " (lispm-desktop-store--leftovers-text needs packages))))
        ((and choice (or 'item 'all)) choice)))))

(defun lispm-desktop-store-uninstall (id &optional noconfirm)
  "Uninstall the item ID the App Store installed, once confirmed.
What it alone brought, programs Homebrew installed for it and packages
its package brought along, are named in the alert: Uninstall, the
default, leaves them; Uninstall All removes them too, the programs in
the Installer.  NOCONFIRM, as when an agent uninstalls it once the user
approved, asks nothing, and leaves them.
Return non-nil when it was uninstalled."
  (interactive (list (lispm-desktop-store--read-item (lispm-desktop-tr "Uninstall: ")
                                                     #'lispm-desktop-store-installed-p)))
  (let ((props (or (lispm-desktop-store--installed id)
                   (user-error (lispm-desktop-tr "The App Store did not install %s") id))))
    (when (lispm-desktop-store--busy-p id)
      (user-error (lispm-desktop-tr "%s is being updated; stop that first") (plist-get props :name)))
    (let* ((needs (lispm-desktop-store--needs-leftovers id))
           (packages (lispm-desktop-store--package-leftovers id props))
           (choice (if noconfirm 'item (lispm-desktop-store--confirm-uninstall id props needs packages))))
      (when choice
        (lispm-desktop-store--remove-1 id props)
        (when (eq choice 'all)
          (lispm-desktop-store--quietly
            (mapc #'lispm-desktop-store--delete-package packages))
          (when needs
            (lispm-desktop-needs-uninstall needs (plist-get props :name))))
        (lispm-desktop-store--render)
        t))))

(define-obsolete-function-alias 'lispm-desktop-store-remove #'lispm-desktop-store-uninstall "0.9.0")

(defun lispm-desktop-store--changes (installed props &optional id)
  "Return what updating the item installed as INSTALLED to PROPS changes,
in the language LispM speaks.  ID being the item's, its package is said
only when it changes, and so are the skills that came with it changed in
their catalog, with their differences."
  (concat
   "* " (plist-get props :name) "\n\n"
   (when (or (null id) (lispm-desktop-store--package-update-p id))
     (concat
      (pcase (plist-get props :package)
        (`(,name . ,spec)
         (lispm-desktop-tr "The package %s goes from commit %s to commit %s, of %s."
                           name (plist-get installed :installed) (plist-get spec :rev) (plist-get spec :url)))
        (name
         (lispm-desktop-tr "The package %s goes from version %s to the package archives' newest, %s."
                           name (plist-get installed :installed)
                           (if-let* ((available (cadr (assq name package-archive-contents))))
                               (package-version-join (package-desc-version available))
                             "?"))))
      "\n"))
   (when id
     (mapconcat (pcase-lambda (`(,skill . ,skill-props))
                  (concat "\n" (lispm-desktop-store--skill-changes skill skill-props)))
                (lispm-desktop-store--changed-skills id) ""))))

(defun lispm-desktop-store-update (id &optional quietly)
  "Bring the item ID to what its catalog lists now, once confirmed: its
package to the commit the catalog pins, or to the package archives'
newest.  It is updated in the background, as it is installed, see
`lispm-desktop-store-install'; an extension is loaded again, so the new
code takes part at once.  The skills that came with it are copied anew
from its catalog; when only they changed, nothing else is done.  The
items its catalog says it requires now, and are not installed, are
installed first.  QUIETLY, as when updates install by themselves, asks
nothing."
  (interactive (list (lispm-desktop-store--read-item (lispm-desktop-tr "Update: ")
                                                     #'lispm-desktop-store-update-available-p)))
  (let* ((installed (or (lispm-desktop-store--installed id)
                        (user-error (lispm-desktop-tr "The App Store did not install %s") id)))
         (props (cdr (assq id (lispm-desktop-store-items)))))
    (unless (lispm-desktop-store-update-available-p id)
      (user-error (lispm-desktop-tr "%s is up to date") (plist-get installed :name)))
    (when (lispm-desktop-store--busy-p id)
      (user-error (lispm-desktop-tr "%s is being updated already") (plist-get installed :name)))
    (let ((requires (lispm-desktop-store--update-requires id props)))
      ;; Nothing is asked about what could not run here.
      (dolist (item requires)
        (lispm-desktop-store--check-program (cdr item)))
      (when (or quietly
                (lispm-desktop-store--confirm
                 (lispm-desktop-tr "Update “%s”?" (plist-get props :name))
                 (concat (lispm-desktop-tr "What changes is shown under the window.")
                         (when requires
                           (concat "  " (lispm-desktop-tr-n "It needs %s now, which is installed first."
                                                            "It needs %s now, which are installed first."
                                                            (length requires)
                                                            (lispm-desktop-store--names requires)))))
                 (concat (lispm-desktop-store--changes installed props id)
                         (mapconcat (lambda (item) (concat "\n" (lispm-desktop-store--preview item)))
                                    requires ""))
                 (lispm-desktop-tr "Update")))
        (if (lispm-desktop-store--package-update-p id)
            (lispm-desktop-store--queue (list (cons id props)) 'update nil requires)
          ;; Only skills that came with it changed: copied anew, nothing to
          ;; build or load.
          (lispm-desktop-store--sync-skills (list id))
          (when requires
            (lispm-desktop-store--queue requires 'install))
          (lispm-desktop-store--render)
          (run-hooks 'lispm-desktop-update-changed-hook))))))

(defun lispm-desktop-store--update-here (job)
  "Do JOB, an update, in this Emacs, which waits meanwhile, the pointer a
watch over the App Store: its package checked out at the commit its
catalog pins, or the package archives' newest installed."
  (pcase-let* ((`(,_ . ,props) (lispm-desktop-store-job-item job))
               (package (plist-get props :package)))
    (lispm-desktop-store--status (lispm-desktop-tr "Updating %s…" (plist-get props :name)))
    (let* ((lispm-desktop-store-installer--update-observer
            (lambda (name from to) (lispm-desktop-store--record-update job name from to)))
           (now (unwind-protect
                   (lispm-desktop-with-loading lispm-desktop-store-buffer-name
                     (if (consp package)
                         (let* ((rev (plist-get (cdr package) :rev))
                                (desc (cadr (assq (car package) package-alist)))
                                (former (or (lispm-desktop-store-job-former job)
                                            (and desc (lispm-desktop-store--git
                                                       (package-desc-dir desc) "rev-parse" "HEAD")))))
                           (lispm-desktop-store--quietly
                             (lispm-desktop-store-installer--update
                              (car package) rev former (plist-get (cdr package) :assets))))
                       (lispm-desktop-store--quietly
                         (package-upgrade package))
                       (or (lispm-desktop-store--package-version package) "installed")))
                 (lispm-desktop-store--status nil))))
      (lispm-desktop-store--updated-as job now))))

(defun lispm-desktop-store--updated-as (job now)
  "End JOB, an update, its package now as NOW says, a commit or a version:
keep it, copy the skills that came with it anew, and load an extension
again."
  (pcase-let ((`(,id . ,props) (lispm-desktop-store-job-item job)))
    (lispm-desktop-store--keep id props :installed now
                               :owned (plist-get (lispm-desktop-store--installed id) :owned))
    (lispm-desktop-store--sync-skills (list id))
    (when (eq (plist-get props :kind) 'extension)
      (lispm-desktop-store--unload (plist-get props :feature)))
    (if-let* ((failure (lispm-desktop-store--failure-of
                        (lambda () (lispm-desktop-store--register id (lispm-desktop-store--installed id))))))
        (lispm-desktop-store--fail job (lispm-desktop-tr "It cannot be loaded: %s" failure))
      (lispm-desktop-store--done job))))

;;;; Updates by themselves
;;
;; The App Store looks for updates whenever Software Update checks for
;; LispM's own, by itself or asked, and as its window opens: its
;; catalogs fetched, and the package archives the items installed come
;; from read anew.  With `lispm-desktop-store-update-automatically'
;; the updates found install once LispM has been idle a minute, without
;; asking, an application only while its window is closed; without it,
;; they wait in the App Store's Updates, and Software Update's control
;; panel says so.

(defvar lispm-desktop-store--update-timer nil
  "Idle timer installing the updates found, while they wait to.")

(defun lispm-desktop-store--update-names (ids)
  "Return the names of the items installed IDS, as a phrase in the
language LispM speaks, see `lispm-desktop-platinum-quoted-names'."
  (lispm-desktop-store--names
   (mapcar (lambda (id)
             (list id :name (or (plist-get (lispm-desktop-store--installed id) :name) (symbol-name id))))
           ids)))

(defun lispm-desktop-store--startup-blocked-p ()
  "Return non-nil while setup or an Auth lock screen blocks startup tasks."
  (or (bound-and-true-p lispm-desktop-setup--in-progress)
      (and (fboundp 'lispm-desktop-auth-prompt-active-p)
           (lispm-desktop-auth-prompt-active-p))))

(defun lispm-desktop-store--install-updates ()
  "Install the updates found, quietly, in the background as installs go;
an application open waits for its window to close, and an update
failing is said and left for later."
  (setq lispm-desktop-store--update-timer nil)
  (when lispm-desktop-store-update-automatically
    (if (lispm-desktop-store--startup-blocked-p)
        (lispm-desktop-store--install-updates-later)
      (let ((waiting nil))
        (dolist (id (lispm-desktop-store-updates))
          (cond ((lispm-desktop-app-window-open-p id) (push id waiting))
                ;; Being updated already, or waiting to be.
                ((lispm-desktop-store--busy-p id))
                ;; Each says when it is done, or why it failed.
                (t (condition-case err
                       (lispm-desktop-store-update id t)
                     (error (message (lispm-desktop-tr "App Store: %s could not be updated: %s")
                                     id (error-message-string err)))))))
        (run-hooks 'lispm-desktop-update-changed-hook)
        (when waiting
          (lispm-desktop-store--install-updates-later))))))

(defun lispm-desktop-store--install-updates-later ()
  "Install the updates found once LispM has been idle a minute, when they
install by themselves."
  (when (and lispm-desktop-store-update-automatically
             (not lispm-desktop-store--update-timer)
             (lispm-desktop-store-updates))
    (setq lispm-desktop-store--update-timer
          ;; Made while LispM has been idle longer, a timer of 60 idle
          ;; seconds would run at once, find the application still open
          ;; and make itself again, round and round: it waits a minute more.
          (run-with-idle-timer (+ 60 (if-let* ((idle (current-idle-time))) (float-time idle) 0))
                               nil #'lispm-desktop-store--install-updates))))

(defun lispm-desktop-store--checked-updates ()
  "Once the catalogs were checked: install the updates found later, by
themselves, or say they are there."
  (if lispm-desktop-store-update-automatically
      (lispm-desktop-store--install-updates-later)
    (when-let* ((ids (lispm-desktop-store-updates)))
      (message "%s" (lispm-desktop-tr-n "App Store: %s can be updated, in its Updates"
                                        "App Store: %s can be updated, in its Updates"
                                        (length ids) (lispm-desktop-store--update-names ids)))))
  (run-hooks 'lispm-desktop-update-changed-hook)
  (lispm-desktop-store--install-defaults))

(defun lispm-desktop-store--archive-packages ()
  "Return the packages from the package archives of the items installed."
  (delq nil (mapcar (pcase-lambda (`(,_ . ,props))
                      (let ((package (plist-get props :package)))
                        (and package (symbolp package) package)))
                    lispm-desktop-store-installed)))

(defun lispm-desktop-store--archives-to-refresh ()
  "Return the entries of `package-archives' that hold, as they were read
last, the packages of the items installed from the archives; all of them
when one such package is in none."
  (unless package-archive-contents
    (package-read-all-archive-contents))
  (let ((names nil))
    (catch 'all
      (dolist (package (lispm-desktop-store--archive-packages))
        (let ((descs (cdr (assq package package-archive-contents))))
          (unless descs
            (throw 'all package-archives))
          (dolist (desc descs)
            (cl-pushnew (package-desc-archive desc) names :test #'equal))))
      (seq-filter (lambda (archive) (member (car archive) names)) package-archives))))

(defun lispm-desktop-store--refresh-archives (then)
  "Read the package archives the items installed come from anew, in the
background, then call THEN; at most two minutes go by.  Those archives
are downloaded, see `lispm-desktop-store--archives-to-refresh', the
others read again as they were."
  (if (null (lispm-desktop-store--archive-packages))
      (funcall then)
    (condition-case nil
        (let ((started (current-time))
              (timer nil))
          (let ((package-archives (lispm-desktop-store--archives-to-refresh)))
            (package-refresh-contents t))
          (setq timer (run-at-time 1 1 (lambda ()
                                         (when (or (not (bound-and-true-p package--downloads-in-progress))
                                                   (> (float-time (time-since started)) 120))
                                           (cancel-timer timer)
                                           (funcall then))))))
      (error (funcall then)))))

(defun lispm-desktop-store--check-along ()
  "Check for updates as Software Update checks for LispM's own.
This is one of `lispm-desktop-update-check-hook'."
  (unless lispm-desktop-store--checking
    (lispm-desktop-store-check-for-updates)))

(defun lispm-desktop-store--main-file (repository name)
  "Return the main Lisp file of the package REPOSITORY holds, named after
NAME, its repository's name: NAME.el or the file NAME names without an
Emacs prefix or suffix, at the top or in lisp/, else the one file there
with a Version header.  Return nil when there is none."
  (let* ((stem (replace-regexp-in-string "\\`emacs-\\|\\(?:[.-]el\\|-mode\\)\\'" "" name))
         (files (append (directory-files repository t "\\.el\\'")
                        (let ((lisp (expand-file-name "lisp" repository)))
                          (and (file-directory-p lisp) (directory-files lisp t "\\.el\\'"))))))
    (or (seq-find (lambda (file) (member (file-name-base file) (list name stem))) files)
        (let ((headed (seq-filter (lambda (file)
                                    (with-temp-buffer
                                      (insert-file-contents file nil 0 4096)
                                      (re-search-forward "^;+ *\\(?:Package-\\)?Version:" nil t)))
                                  files)))
          (and (not (cdr headed)) (car headed))))))

(defun lispm-desktop-store--autoloaded-commands (file)
  "Return the names of the functions FILE autoloads, as strings."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((names nil))
      (while (re-search-forward "^;;;###autoload\n(\\(?:cl-\\)?defun\\*? +\\([^ \t\n()]+\\)" nil t)
        (push (match-string 1) names))
      (nreverse names))))

(defun lispm-desktop-store--add-catalog (url)
  "Add the catalog at URL to the App Store's, once confirmed."
  (when (member url lispm-desktop-store-catalogs)
    (user-error (lispm-desktop-tr "The App Store lists %s already") url))
  (when (lispm-desktop-store--confirm (lispm-desktop-tr "Add the catalog at %s?" url)
                                      (lispm-desktop-tr "Its items show in the App Store; nothing is installed unasked.")
                                      nil (lispm-desktop-tr "Add"))
    (customize-save-variable 'lispm-desktop-store-catalogs (append lispm-desktop-store-catalogs (list url)))
    (lispm-desktop-store-check-for-updates)))

(defun lispm-desktop-store--install-repository (url repository)
  "Install the Emacs package REPOSITORY, a clone of URL, as an application.
Its command opening it is read; it is pinned to the clone's commit."
  (let* ((repo-name (file-name-base (string-remove-suffix ".git" (directory-file-name url))))
         (main (or (lispm-desktop-store--main-file repository repo-name)
                   (user-error (lispm-desktop-tr "%s holds no Emacs package or catalog") url)))
         (name (intern (file-name-base main)))
         (lisp-dir (let ((directory (file-relative-name (file-name-directory main) repository)))
                     (unless (equal directory "./") (directory-file-name directory))))
         (rev (lispm-desktop-store--git repository "rev-parse" "HEAD"))
         (command (lispm-ui-read-string
                   (lispm-desktop-tr "Command opening %s: " name)
                   :choices (lispm-desktop-store--autoloaded-commands main)))
         (props `(:kind app :name ,(capitalize (symbol-name name))
                  :description ,(lispm-desktop-tr "Installed from %s." url)
                  :command ,(intern command)
                  :package (,name :url ,url :rev ,rev ,@(and lisp-dir (list :lisp-dir lisp-dir))))))
    (when (string-blank-p command)
      (user-error (lispm-desktop-tr "No command opens %s") name))
    (when (or (lispm-desktop-store-installed-p name) (lispm-desktop-store--busy-p name))
      (user-error (lispm-desktop-tr "%s is installed already") name))
    (when (lispm-desktop-store--confirm-install (list (cons name props)))
      (lispm-desktop-store--queue (list (cons name props)) 'install))))

(defun lispm-desktop-store-install-from-url (url)
  "Install from the git repository at URL, once confirmed.
A repository holding a catalog.eld is a catalog, which joins the App
Store's; any other is an Emacs package, installed as an application
pinned to its newest commit.  The repository is looked at in the
background; what goes wrong is said in an alert."
  (interactive (list (lispm-ui-read-string (lispm-desktop-tr "Install from git URL: "))))
  (when (string-blank-p url)
    (user-error (lispm-desktop-tr "No URL")))
  (let ((directory (make-temp-file "lispm-desktop-store-" t))
        (loading (lispm-desktop-loading-start lispm-desktop-store-buffer-name)))
    (lispm-desktop-store--status (lispm-desktop-tr "Looking at %s…" url))
    (condition-case err
        (lispm-desktop-store--git-steps
         `((,directory "clone" "--quiet" "--depth" "1" ,url "repository"))
         (lambda (failure)
           (lispm-desktop-loading-stop loading)
           (lispm-desktop-store--status nil)
           (run-at-time
            0 nil
            (lambda ()
              (unwind-protect
                  (with-local-quit
                    (condition-case err
                        (let ((repository (expand-file-name "repository" directory)))
                          (cond (failure (user-error "%s" failure))
                                ((file-exists-p (expand-file-name "catalog.eld" repository))
                                 (lispm-desktop-store--add-catalog url))
                                (t (lispm-desktop-store--install-repository url repository))))
                      (user-error
                       (lispm-ui-alert 'stop (lispm-desktop-tr "Nothing could be installed from %s." url)
                                       `((,(lispm-desktop-tr "OK") ok default))
                                       (error-message-string err)))))
                (delete-directory directory t))))))
      (error (lispm-desktop-loading-stop loading)
             (lispm-desktop-store--status nil)
             (signal (car err) (cdr err))))))

;;;; Applications and extensions taking part

(defun lispm-desktop-store-open (id)
  "Open the installed application ID, in its window."
  (interactive (list (lispm-desktop-store--read-item
                      (lispm-desktop-tr "Open: ")
                      (lambda (id) (eq (plist-get (lispm-desktop-store--installed id) :kind) 'app)))))
  (let ((props (lispm-desktop-store--installed id)))
    (unless (eq (plist-get props :kind) 'app)
      (user-error (lispm-desktop-tr "%s is no application installed") id))
    (if (plist-get props :feature)
        (lispm-desktop-apps-activate id)
      (lispm-desktop-app-window-show
       id :name (plist-get props :name)
       :size (lispm-desktop-app-ui-window-size id)
       :setup (lambda () (lispm-desktop-app-ui-run id (plist-get props :command)))))))

(defun lispm-desktop-store-mail-application ()
  "Return the installed application reading mail, Emacs's
`read-mail-command', or nil."
  (car (seq-find (lambda (item)
                   (and (eq (plist-get (cdr item) :kind) 'app)
                        (eq (plist-get (cdr item) :command) read-mail-command)))
                 lispm-desktop-store-installed)))

(defun lispm-desktop-store--open-mail ()
  "Open the installed application reading mail in its window; return
non-nil if there is one.  This is one of
`lispm-desktop-platinum-open-mail-functions'."
  (when-let* ((app (lispm-desktop-store-mail-application)))
    (lispm-desktop-store-open app)
    t))

(add-hook 'lispm-desktop-platinum-open-mail-functions #'lispm-desktop-store--open-mail)

(defun lispm-desktop-store--needs (id)
  "Return what the item ID needs beyond Emacs, as its catalog declares it
now, else as it was installed with: a catalog may come to declare it
after the item was installed.  The catalogs are read from their clones,
if they were not yet."
  (unless lispm-desktop-store--catalogs
    (ignore-errors (lispm-desktop-store-read-catalogs)))
  (plist-get (or (cdr (assq id (lispm-desktop-store-items)))
                 (lispm-desktop-store--installed id))
             :needs))

(defconst lispm-desktop-store-app-metadata '(:name :icon :category :description :needs :store)
  "The properties of an installed application, see `lispm-desktop-apps',
that its catalog gives, and nothing else: what it is called, how it
looks, where the App Store files it, what it says of itself and needs.")

(defun lispm-desktop-store--app-behaviour (id props)
  "Return what the installed application ID, of PROPS, does, as properties
of `lispm-desktop-apps' other than `lispm-desktop-store-app-metadata'.
One opened by its :command opens in its window, from the App Store,
with the menus its window works out; one of a :feature, running windows
of its own, does what `lispm-desktop-define-app' says under ID once the
library is loaded, as the desktop's file for it says, see
lispm-desktop-app-stickies.el, the window's menus where it names none.
A library that is made no application ID, or none that activates, is an
error."
  (if-let* ((feature (plist-get props :feature)))
      (progn
        (require feature)
        (let ((own (cdr (assq id lispm-desktop-apps))))
          (unless (plist-get own :activate)
            (error (lispm-desktop-tr "Its library %s defines no application %s") feature id))
          `(,@(apply #'lispm-desktop-store--plist-without own lispm-desktop-store-app-metadata)
            ,@(unless (plist-member own :menus)
                (list :menus (lambda () (lispm-desktop-app-ui-menus id)))))))
    (list :menus (lambda () (lispm-desktop-app-ui-menus id))
          :activate (lambda () (lispm-desktop-store-open id))
          :visible (lambda () (lispm-desktop-app-window-open-p id))
          :listed-while-open t)))

(defun lispm-desktop-store--register-app (id props)
  "Make the installed application ID, of PROPS, one of the desktop's: what
it does, see `lispm-desktop-store--app-behaviour', with what its catalog
says of it, `lispm-desktop-store-app-metadata', the icon its library drew
standing in where its catalog's clone holds none.  Its window gets the
desktop's interface, see lispm-desktop-app-ui.el, and what it needs is
offered where it is missing.  This is the one way an application of the
App Store becomes the desktop's, at its install and at every start."
  (let* ((behaviour (lispm-desktop-store--app-behaviour id props))
         (icon (or (lispm-desktop-store--catalog-icon props)
                   (and (plist-get props :feature) (plist-get (cdr (assq id lispm-desktop-apps)) :icon))
                   (lispm-desktop-store--icon props))))
    (apply #'lispm-desktop-define-app
           id :name (plist-get props :name) :icon icon :large-icon (lispm-desktop-store--icon props t)
           :category (lispm-desktop-store--category-of props) :description (plist-get props :description)
           :needs (lambda () (lispm-desktop-store--needs id)) :store t
           behaviour))
  (lispm-desktop-needs-guard-all (plist-get props :needs) (plist-get props :name)))

(defun lispm-desktop-store--activate-package (package)
  "Ensure PACKAGE and its installed dependencies in `package-alist' are active.
`package-initialize' leaves a package inactive when a requirement in its
`Package-Requires' (such as `lispm-ui', `lispm-kit', or `lispm') is satisfied
by a checkout on `load-path' rather than an ELPA package in `package-alist'."
  (when-let* ((name (lispm-desktop-store--package-name package))
              (root (cadr (assq name package-alist)))
              ((not (memq name package-activated-list))))
    (let ((visited nil))
      (cl-labels ((activate (desc)
                    (let ((pkg (package-desc-name desc)))
                      (unless (or (memq pkg package-activated-list)
                                  (memq pkg visited))
                        (push pkg visited)
                        (dolist (req (package-desc-reqs desc))
                          (when-let* ((req-desc (cadr (assq (car req) package-alist))))
                            (activate req-desc)))
                        (package-activate-1 desc)))))
        (activate root)))))

(defun lispm-desktop-store--register (id props)
  "Make the installed item ID, of PROPS, take part: an application one of
the desktop's, an extension loaded, the commands its needs name offering
them where they are missing."
  (when-let* ((program (plist-get props :program)))
    (lispm-desktop-store--find-program program))
  (lispm-desktop-store--activate-package (plist-get props :package))
  (pcase (plist-get props :kind)
    ('app (lispm-desktop-store--register-app id props))
    ('extension (require (plist-get props :feature))
                (lispm-desktop-needs-guard-all (plist-get props :needs) (plist-get props :name)))))

(defun lispm-desktop-store--register-installed (&optional extensions-only)
  "Make installed items take part, as at every start.
With EXTENSIONS-ONLY, do not register applications or their windows."
  (pcase-dolist (`(,id . ,props) lispm-desktop-store-installed)
    (when (and (lispm-desktop-store--kind-p (cons id props))
               (or (not extensions-only) (eq (plist-get props :kind) 'extension)))
      (condition-case err
          (lispm-desktop-store--register id props)
        (error (message (lispm-desktop-tr "App Store: %s: %s") id (error-message-string err)))))))

(defun lispm-desktop-store-application-items ()
  "Return a menu item opening each application built in, see
`lispm-desktop-apps-built-in', named in the language LispM speaks, then
each installed, as its catalog names it, for the λ menu."
  (append
   (mapcar (pcase-lambda (`(,id . ,props))
             (list :label (lispm-desktop-tr (plist-get props :name))
                   :action (lambda () (lispm-desktop-apps-activate id))))
           (lispm-desktop-apps-built-in))
   (mapcan (pcase-lambda (`(,id . ,props))
             (when (eq (plist-get props :kind) 'app)
               (list (list :label (plist-get props :name)
                           :action (lambda () (lispm-desktop-apps-activate id))))))
           lispm-desktop-store-installed)
   (when (fboundp 'lispm-desktop-bundles-menu-items)
     (lispm-desktop-bundles-menu-items))))

(defun lispm-desktop-store--folder-items ()
  "Return the Applications folder's items: the App Store, the applications
built in, see `lispm-desktop-apps-built-in', named in the language LispM
speaks, then those installed, as their catalogs name them, see
`lispm-desktop-finder-folders'.  Those installed are uninstalled when
thrown away, from the folder's menu or onto the Trash."
  `(("App Store" "app-store-32" lispm-desktop-store-show nil store)
    ,@(mapcar (pcase-lambda (`(,id . ,props))
                (list (lispm-desktop-tr (plist-get props :name)) (plist-get props :folder)
                      (lambda () (lispm-desktop-apps-activate id))
                      nil id))
              (lispm-desktop-apps-built-in))
    ,@(mapcan (pcase-lambda (`(,id . ,props))
                (when (eq (plist-get props :kind) 'app)
                  (list (list (plist-get props :name) (lispm-desktop-store--icon props t)
                              (lambda () (lispm-desktop-apps-activate id))
                              (lambda () (lispm-desktop-store-uninstall id))
                              id))))
              lispm-desktop-store-installed)
    ,@(when (fboundp 'lispm-desktop-bundles-folder-items)
        (lispm-desktop-bundles-folder-items))))

(defun lispm-desktop-store-open-applications ()
  "Open the Applications folder in the Finder window."
  (interactive)
  (lispm-desktop-finder-open-directory 'applications))

(provide 'lispm-desktop-store-maintenance)
;;; lispm-desktop-store-maintenance.el ends here
