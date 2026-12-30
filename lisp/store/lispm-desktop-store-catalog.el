;;; lispm-desktop-store-catalog.el --- Catalog for Store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-store.el.

;;; Code:

(require 'lispm-desktop-store-installer)
(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'package)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-catalog)
(require 'lispm-ui-frp)
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")

(declare-function lispm-desktop-store--status "store/lispm-desktop-store-packages" (text))
(declare-function lispm-desktop-store--keep "store/lispm-desktop-store-packages" (id props &rest installed))
(declare-function lispm-desktop-store--forget "store/lispm-desktop-store-packages" (id))
(defvar lispm-desktop-store--jobs)
(declare-function lispm-desktop-store--job "store/lispm-desktop-store-jobs" (id))
(declare-function lispm-desktop-store--busy-p "store/lispm-desktop-store-jobs" (id))
(declare-function lispm-desktop-store--stoppable-p "store/lispm-desktop-store-jobs" (job))
(declare-function lispm-desktop-store--startup-blocked-p "store/lispm-desktop-store-maintenance" ())
(declare-function lispm-desktop-store--checked-updates "store/lispm-desktop-store-maintenance" ())
(declare-function lispm-desktop-store--refresh-archives "store/lispm-desktop-store-maintenance" (then))
(declare-function lispm-desktop-store--render "store/lispm-desktop-store-search" ())
(defvar lispm-desktop-store-catalogs)
(defvar lispm-desktop-store-update-automatically)
(defvar lispm-desktop-store-directory)
(defvar lispm-desktop-store-installed)
(defvar lispm-desktop-store-kinds)
(declare-function lispm-desktop-kernel-exec "lispm-desktop-kernel" (program args callback &rest keys))
(declare-function lispm-desktop-characters--sync-apps "lispm-desktop-characters" ())

;;;; Catalogs

(defvar lispm-desktop-store--catalogs nil
  "The catalogs as read, in `lispm-desktop-store-catalogs' order: plists of
:url, :directory, :name, :commit and :items.")

(defvar lispm-desktop-store-catalogs-signal (lispm-ui-signal nil #'equal)
  "Reactive FRP signal holding `lispm-desktop-store--catalogs'.")

(defvar lispm-desktop-store-view-signal (lispm-ui-signal nil #'equal)
  "Reactive FRP signal holding the App Store's current view state.")

(defvar lispm-desktop-store--checking nil
  "Non-nil while the catalogs are fetched.")

(defvar lispm-desktop-store--checked nil
  "Non-nil once the catalogs were fetched since Emacs started.")

(defun lispm-desktop-store--catalog-directory (url)
  "Return the directory the catalog at URL is cloned in, named after it."
  (let ((name (replace-regexp-in-string
               "[^A-Za-z0-9._-]+" "-"
               (replace-regexp-in-string "\\`[a-z+]+://[^/]*/" ""
                                         (string-remove-suffix ".git" (directory-file-name url))))))
    (file-name-as-directory (expand-file-name (string-trim name "-+" "-+") lispm-desktop-store-directory))))

(defun lispm-desktop-store--git-steps (steps callback)
  "Run STEPS in the background one after another, each (DIRECTORY . ARGS) of
git; then call CALLBACK with nil, or with what the step that failed said."
  (if (null steps)
      (funcall callback nil)
    (pcase-let* ((`(,directory . ,args) (car steps))
                 (default-directory (file-name-as-directory directory))
                 (process-environment (lispm-desktop-store--git-environment))
                 (runner (if (fboundp 'lispm-desktop-kernel-exec)
                             (lambda (prog a cb)
                               (lispm-desktop-kernel-exec
                                prog a cb :owner 'store :priority -10))
                           #'lispm-exec)))
      (funcall
       runner "git" args
       (lambda (exit output errors)
         (if (eql exit 0)
             (lispm-desktop-store--git-steps (cdr steps) callback)
           (let ((said (string-trim (concat errors (if (string-empty-p errors) output "")))))
             (funcall callback (cond ((stringp exit) exit)
                                     ((string-empty-p said) (lispm-desktop-tr "git failed"))
                                     (t said))))))))))

(defun lispm-desktop-store--fetch-steps (url)
  "Return the git steps bringing the clone of the catalog at URL up to date:
cloned the first time, the newest commit of its default branch after."
  (let ((directory (lispm-desktop-store--catalog-directory url)))
    (if (file-directory-p (expand-file-name ".git" directory))
        `((,directory "fetch" "--quiet" "--depth" "1" "origin" "HEAD")
          (,directory "checkout" "--quiet" "--detach" "FETCH_HEAD"))
      (make-directory lispm-desktop-store-directory t)
      `((,lispm-desktop-store-directory "clone" "--quiet" "--depth" "1" ,url
                                        ,(directory-file-name directory))))))

(defun lispm-desktop-store-check-for-updates (&optional callback)
  "Fetch the catalogs in the background, and read the package archives
anew when an item installed comes from them; then list what they hold
now, and install the updates found or say they are there, see
`lispm-desktop-store-update-automatically'.  CALLBACK, when given, is
called after.  Emacs waits on none of it, so the pointer keeps its
arrow; the App Store's status line says it checks."
  (interactive)
  (if lispm-desktop-store--checking
      (message (lispm-desktop-tr "The App Store is checking its catalogs already"))
    (setq lispm-desktop-store--checking t)
    (lispm-desktop-store--status (lispm-desktop-tr "Checking the catalogs…"))
    (let ((urls lispm-desktop-store-catalogs)
          (failed nil))
      (cl-labels ((next ()
                    (if-let* ((url (pop urls)))
                        (lispm-desktop-store--git-steps
                         (lispm-desktop-store--fetch-steps url)
                         (lambda (error)
                           (when error
                             (push url failed)
                             (message (lispm-desktop-tr "App Store: %s: %s") url error))
                           (next)))
                      (lispm-desktop-store-read-catalogs)
                      (lispm-desktop-store--sync-skills)
                      (lispm-desktop-store--refresh-archives
                       (lambda ()
                         (setq lispm-desktop-store--checking nil
                               lispm-desktop-store--checked t)
                         (lispm-desktop-store--status
                          (and failed (lispm-desktop-tr "Could not reach %s" (string-join (nreverse failed) ", "))))
                         (lispm-desktop-store--render)
                         (lispm-desktop-store--checked-updates)
                         (when callback
                           (funcall callback)))))))
        (condition-case err
            (next)
          (error (setq lispm-desktop-store--checking nil)
                 (signal (car err) (cdr err))))))))

(defun lispm-desktop-store--item-valid-p (item)
  "Return non-nil when ITEM, (ID . PROPERTIES) of a catalog, is an item the
App Store lists: of a kind it installs, and well formed as
lispm-desktop-catalog.el says."
  (lispm-desktop-catalog-item-valid-p item))

(defun lispm-desktop-store--kind-p (item)
  "Return non-nil when ITEM, (ID . PROPERTIES), is of a kind the App Store
installs, see `lispm-desktop-store-kinds'."
  (and (consp item) (plistp (cdr item))
       (assq (plist-get (cdr item) :kind) lispm-desktop-store-kinds)
       t))

(defun lispm-desktop-store--read-catalog (url)
  "Return the catalog at URL as its clone holds it, or nil without a clone.
A catalog that cannot be read is said so and left out, and so is an item
of it lispm-desktop-catalog.el finds an error in, saying which: one short
of its listing, as its banner or its introduction, is.  What it only
warns of, as a subtitle too long, is the catalog's to mend, and does not
keep an item out.  Its skills are kept apart, under :skills, each with
:hash, that of its file in the clone, see `lispm-desktop-store--skills'.
Items of kinds the App Store does not install are passed over without a
word."
  (let* ((directory (lispm-desktop-store--catalog-directory url))
         (file (expand-file-name "catalog.eld" directory)))
    (when (file-readable-p file)
      (condition-case err
          (let* ((data (lispm-desktop-catalog-read directory))
                 (listed (lambda (item)
                           (if-let* ((errors (lispm-desktop-catalog-errors
                                              (lispm-desktop-catalog-item-problems item directory))))
                               (progn (message (lispm-desktop-tr "App Store: %s lists %S wrongly, left out: %s")
                                               url (car-safe item) (string-join errors "; "))
                                      nil)
                             t))))
            (list :url url :directory directory
                  :name (let ((name (plist-get data :name))) (if (stringp name) name url))
                  :commit (ignore-errors (lispm-desktop-store--git directory "rev-parse" "HEAD"))
                  :items (seq-filter (lambda (item) (and (lispm-desktop-store--kind-p item) (funcall listed item)))
                                     (plist-get data :items))
                  :skills (mapcan (lambda (item)
                                    (when (and (lispm-desktop-catalog-skill-p item) (funcall listed item))
                                      (condition-case err
                                          (list (append item (list :hash (lispm-desktop-store--hash
                                                                          (expand-file-name (plist-get (cdr item) :file)
                                                                                            directory)))))
                                        (error (message (lispm-desktop-tr "App Store: the skill %s: %s")
                                                        (car item) (error-message-string err))
                                               nil))))
                                  (plist-get data :items))))
        (error (message (lispm-desktop-tr "App Store: cannot read the catalog of %s: %s")
                        url (error-message-string err))
               nil)))))

(defun lispm-desktop-store-read-catalogs ()
  "Read the catalogs as their clones hold them; return them."
  (setq lispm-desktop-store--catalogs
        (delq nil (mapcar #'lispm-desktop-store--read-catalog lispm-desktop-store-catalogs))))

(defconst lispm-desktop-store-check-buffer-name "*Catalog Check*"
  "Name of the buffer `lispm-desktop-store-check-catalog' lists problems in.")

(defun lispm-desktop-store-check-catalog (directory)
  "List what is wrong with the catalog DIRECTORY holds, its catalog.eld and
the icons it names, as the App Store reads it and as LispMachineLab's
lispm-store checks its own, see lispm-desktop-catalog.el; return the
problems, (SEVERITY . TEXT)s.  An error keeps an item out of the App
Store; a warning says what the catalog should say besides."
  (interactive
   (list (or (lispm-ui-choose-directory
              :title (string-trim-right (lispm-desktop-tr "Check the catalog in: ") "[ \t]*:?[ \t]*"))
             (signal 'quit nil))))
  (let ((problems (condition-case err
                      (lispm-desktop-catalog-problems (lispm-desktop-catalog-read directory) directory)
                    (error (list (cons 'error (error-message-string err)))))))
    (when (called-interactively-p 'any)
      (with-current-buffer (get-buffer-create lispm-desktop-store-check-buffer-name)
        (special-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (abbreviate-file-name (expand-file-name "catalog.eld" directory)) "\n\n")
          (pcase-dolist (`(,severity . ,text) problems)
            (insert (if (eq severity 'error) (lispm-desktop-tr "Error: %s" text) (lispm-desktop-tr "Warning: %s" text))
                    "\n"))
          (insert (if problems
                      (concat "\n" (lispm-desktop-tr-n "%d problem." "%d problems." (length problems)) "  "
                              (lispm-desktop-tr "An error keeps an item out of the App Store; a warning says what the catalog should say besides."))
                    (lispm-desktop-tr "Nothing is wrong with it."))
                  "\n")
          (goto-char (point-min)))
        (pop-to-buffer (current-buffer))))
    problems))

(defun lispm-desktop-store--catalog (url)
  "Return the catalog read from URL, or nil."
  (seq-find (lambda (catalog) (equal (plist-get catalog :url) url)) lispm-desktop-store--catalogs))

(defun lispm-desktop-store--catalog-name (url)
  "Return the name of the catalog at URL, or of the repository there."
  (cond ((null url) "")
        ((lispm-desktop-store--catalog url) (plist-get (lispm-desktop-store--catalog url) :name))
        (t (file-name-nondirectory (string-remove-suffix ".git" (directory-file-name url))))))
;;;; Items

(defun lispm-desktop-store-items ()
  "Return the items the App Store lists: (ID . PROPERTIES), :catalog the
repository of the catalog listing each.  Installed items no catalog
lists any more come too, as they were installed, and those being
installed from elsewhere, as from a git URL."
  (let ((items nil))
    (dolist (catalog lispm-desktop-store--catalogs)
      (pcase-dolist (`(,id . ,props) (plist-get catalog :items))
        (unless (assq id items)
          (push `(,id :catalog ,(plist-get catalog :url) ,@props) items))))
    (pcase-dolist (`(,id . ,props) lispm-desktop-store-installed)
      (unless (or (assq id items) (not (lispm-desktop-store--kind-p (cons id props))))
        (push (cons id props) items)))
    (dolist (job lispm-desktop-store--jobs)
      (unless (assq (lispm-desktop-store-job-id job) items)
        (push (lispm-desktop-store-job-item job) items)))
    (nreverse items)))

(defvar lispm-desktop-store-changed-hook nil
  "Hook run when installed items or their installation/update status change.
Observers should refresh existing views only, without opening windows.")

(defun lispm-desktop-store-installed-items ()
  "Return installed applications and extensions as (ID . PROPERTIES).
Include items absent from current catalogs or unable to load.  Companion
skills are not independent items.  Treat the returned records as read-only."
  (seq-filter #'lispm-desktop-store--kind-p lispm-desktop-store-installed))

(defun lispm-desktop-store-installed-info (id)
  "Return installed item ID's metadata and management status, or nil.
The fresh plist includes :version and :origin for display, :busy while an
install/update is queued or running, and :update-available when an update
is known.  Querying does not fetch catalogs or change installation state."
  (when-let* ((props (lispm-desktop-store--installed id)))
    (append (list :version (or (plist-get props :installed)
                              (lispm-desktop-store--version id props))
                  :origin (lispm-desktop-store--origin props)
                  :busy (and (lispm-desktop-store--busy-p id) t)
                  :update-available (and (lispm-desktop-store-update-available-p id) t))
            props)))

(defun lispm-desktop-store-installed-p (id)
  "Return non-nil when the App Store installed the item ID."
  (and (assq id lispm-desktop-store-installed) t))

(defun lispm-desktop-store--installed (id)
  "Return the properties the item ID was installed with, or nil."
  (cdr (assq id lispm-desktop-store-installed)))

(defun lispm-desktop-store--file (props file)
  "Return FILE of the catalog of the item of PROPS, in its clone."
  (expand-file-name file (lispm-desktop-store--catalog-directory (plist-get props :catalog))))

(defun lispm-desktop-store--catalog-icon (props &optional large)
  "Return the file of the icon the catalog of the item of PROPS draws it
with, its 32-pixel one when LARGE, or nil when its clone holds none."
  (when-let* ((name (plist-get props :icon))
              ((plist-get props :catalog))
              (file (lispm-desktop-store--file props (format "icons/%s%s.svg" name (if large "-32" ""))))
              ((file-readable-p file)))
    file))

(defun lispm-desktop-store--icon (props &optional large)
  "Return the icon of the item of PROPS, its 32-pixel one when LARGE, as
`lispm-ui-icon-file' takes it: its catalog's drawing, or
one standing for its kind."
  (or (lispm-desktop-store--catalog-icon props large)
      (pcase (plist-get props :kind)
        ('extension "robot")
        (_ (if large "applications-32" "lispm")))))

(defun lispm-desktop-store--short (commit)
  "Return COMMIT shortened, as git shows commits, or nil."
  (and (stringp commit) (substring commit 0 (min 7 (length commit)))))

(defun lispm-desktop-store--version (id props)
  "Return the version of the item ID, of PROPS, for its information."
  (let ((package (plist-get props :package)))
    (or (cond ((null package) (format "%d.%d" emacs-major-version emacs-minor-version))
              ((equal (plist-get (lispm-desktop-store--installed id) :installed) "load-path")
               (lispm-desktop-tr "load path"))
              ((and (lispm-desktop-store-installed-p id)
                    (lispm-desktop-store--package-version (lispm-desktop-store--package-name package))))
              ((consp package) (lispm-desktop-store--short (plist-get (cdr package) :rev))))
        "–")))

(defun lispm-desktop-store--origin (props)
  "Return where the item of PROPS comes from, in words of the language
LispM speaks."
  (pcase (plist-get props :package)
    ('nil "Emacs")
    ((pred symbolp) (lispm-desktop-tr "the package archives"))
    (`(,_ . ,spec) (plist-get spec :url))))

(defun lispm-desktop-store--archive-newer-p (name)
  "Return non-nil when the package archives, as last read, hold a newer
package NAME than the one installed."
  (when-let* ((installed (cadr (assq name package-alist))))
    (seq-some (lambda (available)
                (version-list-< (package-desc-version installed) (package-desc-version available)))
              (cdr (assq name package-archive-contents)))))

(defun lispm-desktop-store--package-update-p (id)
  "Return non-nil when the package of the item ID installed can be updated:
pinned by its catalog to another commit than installed, or, from the
package archives, newer there.  One loaded from the load path, as a
checkout's, is updated there, not by the App Store."
  (when-let* ((installed (lispm-desktop-store--installed id))
              ((not (equal (plist-get installed :installed) "load-path")))
              (props (cdr (assq id (lispm-desktop-store-items)))))
    (pcase (plist-get props :package)
      ('nil nil)
      ((and package (pred consp))
       (not (equal (plist-get (cdr package) :rev) (plist-get installed :installed))))
      (package (lispm-desktop-store--archive-newer-p package)))))

(defun lispm-desktop-store-update-available-p (id)
  "Return non-nil when the item ID installed can be updated: its package,
see `lispm-desktop-store--package-update-p', or a skill that came with
it, changed in its catalog since, see `lispm-desktop-store--changed-skills'.
A skill is no item to update on its own."
  (and (lispm-desktop-store-installed-p id)
       (not (eq (plist-get (lispm-desktop-store--installed id) :kind) 'skill))
       (or (lispm-desktop-store--package-update-p id)
           (and (lispm-desktop-store--changed-skills id) t))))

(defun lispm-desktop-store-updates ()
  "Return the IDs of the items installed that can be updated."
  (seq-filter #'lispm-desktop-store-update-available-p (mapcar #'car lispm-desktop-store-installed)))

(defun lispm-desktop-store--requirers (id)
  "Return the names of the installed items requiring the item ID; the
skills that come with it go with it, and are not among them."
  (mapcan (pcase-lambda (`(,_ . ,props))
            (when (and (memq id (plist-get props :requires)) (not (eq (plist-get props :kind) 'skill)))
              (list (plist-get props :name))))
          lispm-desktop-store-installed))

(defconst lispm-desktop-store-program-directories
  '("~/.local/bin"
    "~/.antigravity/bin"
    "/Applications/Gemini.app/Contents/Helpers"
    "/Applications/Antigravity.app/Contents/Helpers"
    "/Applications/Antigravity.app/Contents/Resources/app/bin"
    "~/Applications/Gemini.app/Contents/Helpers"
    "~/Applications/Antigravity.app/Contents/Helpers"
    "~/Applications/Antigravity.app/Contents/Resources/app/bin")
  "Directories looked in for an item's `:program' when `exec-path' lacks it:
Emacs started from the Dock may not have `~/.local/bin' or a macOS app
bundle's `Contents/Helpers' on `PATH'.")

(defun lispm-desktop-store--program-directories ()
  "Return extra directories searched for an item's `:program'."
  (append
   (mapcar #'expand-file-name lispm-desktop-store-program-directories)
   (when (eq system-type 'windows-nt)
     (let ((local-app-data (getenv "LOCALAPPDATA"))
           (app-data (getenv "APPDATA")))
       (delq nil
             (list (and local-app-data (expand-file-name "Programs" local-app-data))
                   (and local-app-data (expand-file-name "Microsoft/WinGet/Links" local-app-data))
                   (and app-data (expand-file-name "npm" app-data))
                   (expand-file-name "~/scoop/shims")))))))

(defun lispm-desktop-store--find-program (program)
  "Return the path to PROGRAM on `exec-path' or in
`lispm-desktop-store-program-directories', or nil.  Found outside
`exec-path', its directory is added to `exec-path' and `PATH'."
  (or (executable-find program)
      (when-let* ((found (let ((exec-path (lispm-desktop-store--program-directories)))
                           (executable-find program)))
                  (directory (file-name-directory found)))
        (unless (member (directory-file-name directory)
                        (mapcar #'directory-file-name (seq-filter #'stringp exec-path)))
          (setq exec-path (append exec-path (list directory)))
          (setenv "PATH" (concat (or (getenv "PATH") "") path-separator
                                 (directory-file-name directory))))
        found)))

(defun lispm-desktop-store--missing-program (props)
  "Return the program the item of PROPS needs and PATH lacks, or nil."
  (let ((program (plist-get props :program)))
    (and (stringp program) (not (lispm-desktop-store--find-program program)) program)))

(defun lispm-desktop-store--newer-emacs (props)
  "Return the major version of Emacs the item of PROPS needs when this
Emacs is older, or nil."
  (let ((emacs (plist-get props :emacs)))
    (and (natnump emacs) (< emacs-major-version emacs) emacs)))

(defun lispm-desktop-store--category-of (props)
  "Return the category of the item of PROPS: its :category; for an
extension, the one it names of `lispm-desktop-catalog-extension-categories',
else Extensions."
  (let ((category (plist-get props :category)))
    (if (eq (plist-get props :kind) 'extension)
        (if (memq category lispm-desktop-catalog-extension-categories) category 'extensions)
      category)))

(defun lispm-desktop-store--action (id props)
  "Return what the button of the item ID, of PROPS, does, as (LABEL .
ACTION): LABEL is in the language LispM speaks; ACTION is `install',
`open', `update' or `stop', or nil for a button that does nothing: an
extension installed, one whose program is not on PATH, or an update past
stopping.  An item whose install or update failed is tried again."
  (cond ((lispm-desktop-store--busy-p id)
         (if (lispm-desktop-store--stoppable-p (lispm-desktop-store--job id))
             (cons (lispm-desktop-tr "Stop") 'stop)
           (list (lispm-desktop-tr "Stop"))))
        ((when-let* ((job (lispm-desktop-store--job id)))
           (cons (lispm-desktop-tr "Try Again") (lispm-desktop-store-job-action job))))
        ((lispm-desktop-store-update-available-p id) (cons (lispm-desktop-tr "Update") 'update))
        ((lispm-desktop-store-installed-p id)
         (if (eq (plist-get props :kind) 'app)
             (cons (lispm-desktop-tr "Open") 'open)
           (list (lispm-desktop-tr "Installed"))))
        ((lispm-desktop-store--newer-emacs props)
         (list (lispm-desktop-tr "Needs Emacs %d" (lispm-desktop-store--newer-emacs props))))
        ((lispm-desktop-store--missing-program props) (list (lispm-desktop-tr "Get")))
        (t (cons (lispm-desktop-tr "Get") 'install))))

;;;; Skills
;;
;; A skill comes with the applications and extensions it :requires: once
;; each is installed, its file, or its directory, is copied from its
;; catalog's clone to `lispm-desktop-store-skill-directory', where LispM's
;; agents find it (`lispm-desktop-store-skill-sources'), and kept in
;; `lispm-desktop-store-installed' with the SHA-256 of the copy; once one
;; of them is no longer installed, the copy goes.  The clone is checked
;; out anew at every check of the catalogs, the copy only as an update:
;; a skill's code never changes unseen.  A skill its catalog changed
;; makes what it requires updatable, and updating that copies the skill
;; anew, see `lispm-desktop-store-update-available-p'.

(defun lispm-desktop-store-skill-directory ()
  "Return the directory the skills the App Store installed are copied to."
  (file-name-as-directory (expand-file-name "skills" lispm-desktop-store-directory)))

(defun lispm-desktop-store-skill-sources ()
  "Return where the skills the App Store installed are, as LispM Agent's
`lispm-skill-sources' are told."
  (list (list :directory (lispm-desktop-store-skill-directory) :origin "App Store")))

(defun lispm-desktop-store--hash (path)
  "Return the SHA-256 of PATH: of a file, or of the names and contents of
the files in a directory."
  (if (file-directory-p path)
      (secure-hash 'sha256
                   (mapconcat (lambda (file)
                                (concat (file-relative-name file path) "\0"
                                        (with-temp-buffer
                                          (insert-file-contents-literally file)
                                          (buffer-string))
                                        "\0"))
                              (sort (directory-files-recursively path "") #'string<)
                              ""))
    (with-temp-buffer
      (insert-file-contents-literally path)
      (secure-hash 'sha256 (current-buffer)))))

(defun lispm-desktop-store--skills ()
  "Return the skills the catalogs list: (ID . PROPERTIES), :catalog the
repository of the catalog listing each, :hash that of its file in the
clone as read.  An earlier catalog's skill hides a later one's of the
same name; an application or extension, a skill of its name."
  (let ((items (lispm-desktop-store-items))
        (skills nil))
    (dolist (catalog lispm-desktop-store--catalogs)
      (pcase-dolist (`(,id . ,props) (plist-get catalog :skills))
        (unless (or (assq id skills) (assq id items))
          (push `(,id :catalog ,(plist-get catalog :url) ,@props) skills))))
    (nreverse skills)))

(defun lispm-desktop-store--skills-for (id)
  "Return the skills the catalogs list that come with the item ID."
  (seq-filter (lambda (skill) (memq id (plist-get (cdr skill) :requires)))
              (lispm-desktop-store--skills)))

(defun lispm-desktop-store--installed-skills (id)
  "Return the skills installed that came with the item ID, as kept."
  (seq-filter (pcase-lambda (`(,_ . ,props))
                (and (eq (plist-get props :kind) 'skill) (memq id (plist-get props :requires))))
              lispm-desktop-store-installed))

(defun lispm-desktop-store--skill-ready-p (props)
  "Return non-nil when each item the skill of PROPS requires is installed."
  (let ((requires (plist-get props :requires)))
    (and requires (seq-every-p #'lispm-desktop-store-installed-p requires))))

(defun lispm-desktop-store--skills-coming (items)
  "Return the skills installing ITEMS, (ID . PROPERTIES), brings: those not
installed that come with one of them, everything else they require
installed already."
  (let ((ids (mapcar #'car items)))
    (seq-filter (pcase-lambda (`(,skill . ,props))
                  (let ((requires (plist-get props :requires)))
                    (and (not (lispm-desktop-store-installed-p skill))
                         (seq-intersection requires ids)
                         (seq-every-p (lambda (other)
                                        (or (memq other ids) (lispm-desktop-store-installed-p other)))
                                      requires))))
                (lispm-desktop-store--skills))))

(defun lispm-desktop-store--skill-copy (id props)
  "Return where the skill ID, of PROPS, is copied to: ID.org, or ID/ for a
skill that is a directory."
  (expand-file-name (format (if (string-suffix-p "/" (plist-get props :file)) "%s/" "%s.org") id)
                    (lispm-desktop-store-skill-directory)))

(defun lispm-desktop-store--delete-skill-copy (id props)
  "Delete the copy of the skill ID, of PROPS, if there is one."
  (let ((copy (lispm-desktop-store--skill-copy id props)))
    (cond ((file-directory-p copy) (delete-directory copy t))
          ((file-exists-p copy) (delete-file copy)))))

(defun lispm-desktop-store--copy-skill (id props)
  "Copy the skill ID, of PROPS, from its catalog's clone, replacing the
copy there was; return the SHA-256 of the copy."
  (let ((source (lispm-desktop-store--file props (plist-get props :file)))
        (copy (lispm-desktop-store--skill-copy id props)))
    (make-directory (lispm-desktop-store-skill-directory) t)
    (lispm-desktop-store--delete-skill-copy id props)
    (if (file-directory-p source)
        (copy-directory source copy nil t t)
      (copy-file source copy t))
    (lispm-desktop-store--hash copy)))

(defun lispm-desktop-store--skill-try (id function)
  "Call FUNCTION, doing something with the skill ID; say what fails."
  (condition-case err
      (funcall function)
    (error (message (lispm-desktop-tr "App Store: the skill %s: %s") id (error-message-string err)))))

(defun lispm-desktop-store--sync-skills (&optional updated)
  "Install the skills whose requirements are all installed, and uninstall
those one of whose is no longer: copy each from its catalog's clone, or
delete its copy, and keep it, or forget it.  A skill installed stays as
it was copied, unless what it requires is among UPDATED, the IDs of
items just updated, or its copy is gone while its catalog still has it
as copied: then it is copied anew.  What fails is said, and the rest
goes on.  This runs at every start, once the catalogs are read, after
each check of them, and after each install, uninstall and update."
  (pcase-dolist (`(,id . ,props) lispm-desktop-store-installed)
    (when (and (eq (plist-get props :kind) 'skill) (not (lispm-desktop-store--skill-ready-p props)))
      (lispm-desktop-store--skill-try id (lambda ()
                                           (lispm-desktop-store--delete-skill-copy id props)
                                           (lispm-desktop-store--forget id)))))
  (pcase-dolist (`(,id . ,props) (lispm-desktop-store--skills))
    (let ((installed (lispm-desktop-store--installed id)))
      (when (and (lispm-desktop-store--skill-ready-p props)
                 (or (null installed)
                     (seq-intersection updated (plist-get props :requires))
                     (and (equal (plist-get props :hash) (plist-get installed :installed))
                          (not (file-exists-p (lispm-desktop-store--skill-copy id installed))))))
        (lispm-desktop-store--skill-try
         id (lambda ()
              (when installed
                (lispm-desktop-store--delete-skill-copy id installed))
              (lispm-desktop-store--keep id (lispm-desktop-store--plist-without props :hash)
                                         :installed (lispm-desktop-store--copy-skill id props)))))))
  (when (fboundp 'lispm-desktop-characters--sync-apps)
    (lispm-desktop-characters--sync-apps)))

(defun lispm-desktop-store--sync-skills-at-start ()
  "Install and uninstall the skills as what they require is installed, as
at every start: the catalogs are read from their clones first, when they
were not yet.  A skill new in a catalog comes so to what was installed
before."
  (if (and (not noninteractive) (lispm-desktop-store--startup-blocked-p))
      (run-with-idle-timer 2 nil #'lispm-desktop-store--sync-skills-at-start)
    (unless lispm-desktop-store--catalogs
      (lispm-desktop-store-read-catalogs))
    (lispm-desktop-store--sync-skills)))

(defun lispm-desktop-store--changed-skills (id)
  "Return the skills installed with the item ID whose file its catalog
changed since they were copied, as the catalogs list them now."
  (seq-filter (pcase-lambda (`(,skill . ,props))
                (when-let* ((installed (lispm-desktop-store--installed skill)))
                  (and (memq id (plist-get props :requires))
                       (not (equal (plist-get props :hash) (plist-get installed :installed))))))
              (lispm-desktop-store--skills)))

(defun lispm-desktop-store--diff (old new)
  "Return the differences from OLD to NEW, files or directories, unified,
two files named as installed and as the catalog has it; falls back to
`git diff --no-index' when `diff' is absent, or NEW's text, a file's,
where neither can be run."
  (let ((old-path (expand-file-name old))
        (new-path (expand-file-name new)))
    (cond
     ((executable-find "diff")
      (with-temp-buffer
        (apply #'call-process "diff" nil t nil "-ru"
               `(,@(unless (or (file-directory-p old) (file-directory-p new))
                     '("--label" "installed" "--label" "catalog"))
                 ,old-path ,new-path))
        (buffer-string)))
     ((executable-find "git")
      (with-temp-buffer
        (call-process "git" nil t nil "diff" "--no-index" "--" old-path new-path)
        (buffer-string)))
     ((file-regular-p new)
      (with-temp-buffer (insert-file-contents new) (buffer-string)))
     (t ""))))

(defun lispm-desktop-store--skill-changes (id props)
  "Return what updating the skill ID to PROPS, as its catalog has it now,
changes, in the language LispM speaks: the differences of its copy and
its file in the clone, as a block of org."
  (concat (lispm-desktop-tr "The skill %s, for agents, changes:"
                            (lispm-desktop-platinum-quoted-names (list (plist-get props :name))))
          "\n\n#+begin_src diff\n"
          ;; Escaped as org escapes code: no line ends the block early.
          (replace-regexp-in-string
           "^[ \t]*\\(?:,*[*]\\|,*#\\+\\)" ",\\&"
           (lispm-desktop-store--diff (lispm-desktop-store--skill-copy id (lispm-desktop-store--installed id))
                                      (lispm-desktop-store--file props (plist-get props :file))))
          "#+end_src\n"))

(defun lispm-desktop-store--skill-lines (id)
  "Return what the page of the item ID says of the skills it gives agents,
a line each, in the language LispM speaks."
  (mapcar (pcase-lambda (`(,_ . ,props))
            (lispm-desktop-tr "For agents: %s — %s" (plist-get props :name) (plist-get props :description)))
          (lispm-desktop-store--skills-for id)))

(provide 'lispm-desktop-store-catalog)
;;; lispm-desktop-store-catalog.el ends here
