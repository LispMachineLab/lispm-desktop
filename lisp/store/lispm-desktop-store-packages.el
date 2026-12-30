;;; lispm-desktop-store-packages.el --- Packages for Store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-store.el.

;;; Code:

(require 'lispm-desktop-store-installer)
(require 'lispm-desktop-loading)
(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'package)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")

(defvar lispm-desktop-store-install-in-background)
(declare-function lispm-desktop-store--busy-p "store/lispm-desktop-store-jobs" (id))
(declare-function lispm-desktop-store--queue "store/lispm-desktop-store-jobs" (items action &optional then before))
(declare-function lispm-desktop-store--done "store/lispm-desktop-store-jobs" (job))
(declare-function lispm-desktop-store--fail "store/lispm-desktop-store-jobs" (job reason))
(declare-function lispm-desktop-store--rollback-and-fail "store/lispm-desktop-store-jobs" (job reason))
(declare-function lispm-desktop-store--delete-package "store/lispm-desktop-store-jobs" (package))
(declare-function lispm-desktop-store--register "store/lispm-desktop-store-maintenance" (id props))
(declare-function lispm-desktop-store--read-item "store/lispm-desktop-store-grid" (prompt &optional predicate))
(declare-function lispm-desktop-store--render "store/lispm-desktop-store-search" ())
(defvar lispm-desktop-store-installed)
(defvar lispm-desktop-store-buffer-name)
(defvar lispm-desktop-store--status-text)
(declare-function lispm-desktop-store--remember-default "lispm-desktop-store" (id))
(declare-function lispm-desktop-finder-folder-changed "lispm-desktop-finder" (key))
(declare-function lispm-desktop-console-report "lispm-desktop-console"
                  (kind source message &optional details))

;;;; Installing, removing, updating

(defun lispm-desktop-store--status (text)
  "Say TEXT on the App Store's placard and in Console; nil for none.
The window is drawn at once, as what follows may keep Emacs busy."
  (when-let* ((buffer (get-buffer lispm-desktop-store-buffer-name)))
    (with-current-buffer buffer
      (setq lispm-desktop-store--status-text text)
      (force-mode-line-update))
    (when text
      (redisplay t)))
  (when (and text (fboundp 'lispm-desktop-console-report))
    (lispm-desktop-console-report 'note "App Store" text)))

(defun lispm-desktop-store--names (items)
  "Return the names of ITEMS, (ID . PROPERTIES), as a phrase."
  (lispm-desktop-platinum-quoted-names (mapcar (lambda (item) (plist-get (cdr item) :name)) items)))

(defun lispm-desktop-store--confirm (question detail preview action)
  "Ask QUESTION in an alert, DETAIL under it, and return non-nil to go on.
PREVIEW, a text, shows under the grid meanwhile; ACTION names the button
going on."
  (lispm-desktop-store--call-with-preview
   preview
   (lambda ()
     (eq 'go (lispm-ui-alert 'caution question
                             `((,(lispm-desktop-tr "Cancel") cancel cancel) (,action go default))
                             detail)))))

(defconst lispm-desktop-store-preview-buffer-name " *App Store Preview*"
  "Name of the buffer showing what an item brings while an alert asks.")

(defun lispm-desktop-store--call-with-preview (text function)
  "Call FUNCTION with TEXT, when non-nil, shown under the App Store's grid
meanwhile, in a pane of the window, or in a window of its own."
  (if (null text)
      (funcall function)
    (let ((buffer (get-buffer-create lispm-desktop-store-preview-buffer-name)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert text)
          (goto-char (point-min)))
        (unless (derived-mode-p 'org-mode)
          (delay-mode-hooks (org-mode)))
        (setq buffer-read-only t
              truncate-lines nil
              word-wrap t)
        (setq-local word-wrap-by-category t
                    lispm-desktop-platinum-window-title (lambda () (lispm-desktop-tr "What It Brings"))))
      (unwind-protect
          (if-let* ((frame (lispm-desktop-app-window-frame 'store)))
              (let ((window (split-window (frame-root-window frame) nil 'below)))
                (set-window-buffer window buffer)
                (redisplay t)
                (unwind-protect (funcall function)
                  (when (window-live-p window)
                    (delete-window window))))
            (save-window-excursion
              (pop-to-buffer buffer)
              (redisplay t)
              (funcall function)))
        (kill-buffer buffer)))))

(defun lispm-desktop-store--preview (item)
  "Return what installing ITEM brings, as text to read first, in the
language LispM speaks."
  (pcase-let ((`(,_ . ,props) item))
    (concat
     "* " (if (eq (plist-get props :kind) 'extension)
              (lispm-desktop-tr "%s, extension" (plist-get props :name))
            (lispm-desktop-tr "%s, application" (plist-get props :name)))
     "\n\n"
     (pcase (plist-get props :package)
       ('nil (concat (lispm-desktop-tr "Built into Emacs.") "\n"))
       ((and package (pred symbolp))
        (concat (lispm-desktop-tr "The package %s, from the package archives (%s)."
                                  package (mapconcat #'car package-archives ", "))
                "\n"))
       (`(,name . ,spec)
        (concat (lispm-desktop-tr "The package %s, from %s at commit %s."
                                  name (plist-get spec :url) (plist-get spec :rev))
                "\n")))
     (when-let* ((program (plist-get props :program)))
       (concat (lispm-desktop-tr "It runs %s, found at %s." program (lispm-desktop-store--find-program program)) "\n"))
     (mapconcat (lambda (need)
                  (concat (lispm-desktop-tr "With it, %s, for %s: %s." (lispm-desktop-needs-name need)
                                            (lispm-desktop-needs-get need :for)
                                            (lispm-desktop-needs-install-command need))
                          "\n"))
                (lispm-desktop-store--needs-to-install props)))))

(defun lispm-desktop-store--items-needs (items)
  "Return what ITEMS need that is missing and the Installer installs, each
need once."
  (seq-uniq (mapcan (lambda (item) (lispm-desktop-store--needs-to-install (cdr item))) items)
            (lambda (need other) (equal (lispm-desktop-needs-key need) (lispm-desktop-needs-key other)))))

(defun lispm-desktop-store--needs-to-install (props)
  "Return what the item of PROPS needs that is missing and the Installer
installs, a stand-in there or not."
  (seq-filter #'lispm-desktop-needs-installable-p
              (lispm-desktop-needs-missing (plist-get props :needs) t)))

(defun lispm-desktop-store--built-in-p (props)
  "Return non-nil when PROPS describe an application built into Emacs."
  (and (eq (plist-get props :kind) 'app) (null (plist-get props :package))))

(defun lispm-desktop-store--skill-preview (skill)
  "Return what installing SKILL, (ID . PROPERTIES), with what it requires
brings, as text to read first, in the language LispM speaks."
  (pcase-let ((`(,_ . ,props) skill))
    (concat "* " (lispm-desktop-tr "%s, skill for agents" (plist-get props :name)) "\n\n"
            (plist-get props :description) "\n")))

(defun lispm-desktop-store--confirm-install (items)
  "Show what ITEMS bring and ask whether to install them; non-nil if so.
The skills coming with them are said too.  Applications built into Emacs
are only made applications: nothing asks."
  (or (seq-every-p (lambda (item) (lispm-desktop-store--built-in-p (cdr item))) items)
      (let ((skills (lispm-desktop-store--skills-coming items)))
        (lispm-desktop-store--confirm
         (lispm-desktop-tr "Install %s?" (lispm-desktop-store--names items))
         (concat (lispm-desktop-tr
                  "Its code will run in Emacs as your own does; where it comes from is shown under the window.")
                 (when-let* ((needs (lispm-desktop-store--items-needs items)))
                   (concat "  " (lispm-desktop-needs-detail needs t)))
                 (when skills
                   (concat "  " (lispm-desktop-tr-n "It brings agents the skill %s." "It brings agents the skills %s."
                                                    (length skills) (lispm-desktop-store--names skills)))))
         (mapconcat #'identity (append (mapcar #'lispm-desktop-store--preview items)
                                       (mapcar #'lispm-desktop-store--skill-preview skills))
                    "\n")
         (lispm-desktop-tr "Install")))))

(defun lispm-desktop-store--to-install (id &optional from)
  "Return the items installing the item ID brings, those it requires first
and those installed, or being installed, left out.  FROM, the ID of an
item requiring ID, leaves ID out too while it is being installed."
  (let ((items (lispm-desktop-store-items))
        (order nil)
        (visiting nil))
    (cl-labels ((visit (id from)
                  (unless (or (assq id order) (lispm-desktop-store-installed-p id)
                              ;; Asked for before: waiting, or installing.
                              (and from (lispm-desktop-store--busy-p id)))
                    (when (memq id visiting)
                      (user-error (lispm-desktop-tr "The App Store's items %s require each other") id))
                    (push id visiting)
                    (let ((item (or (assq id items)
                                    (user-error (lispm-desktop-tr "%s requires %s, which no catalog lists") from id))))
                      (dolist (required (plist-get (cdr item) :requires))
                        (visit required id))
                      (push item order)))))
      (visit id from))
    (nreverse order)))

(defun lispm-desktop-store--update-requires (id props)
  "Return the items updating the item ID to PROPS installs first: those
its catalog says it requires now, and what they require, those
installed, or being installed, left out."
  (seq-uniq (mapcan (lambda (required) (lispm-desktop-store--to-install required id))
                    (plist-get props :requires))
            (lambda (item other) (eq (car item) (car other)))))

(defun lispm-desktop-store--check-program (props)
  "Signal a `user-error' when the item of PROPS needs a newer Emacs, or a
program PATH lacks, saying how to install it."
  (when-let* ((emacs (lispm-desktop-store--newer-emacs props)))
    (user-error (lispm-desktop-tr "%s runs in Emacs %d or later; this is Emacs %s")
                (plist-get props :name) emacs emacs-version))
  (when-let* ((program (lispm-desktop-store--missing-program props)))
    (if-let* ((install (plist-get props :install)))
        (user-error (lispm-desktop-tr "%s needs `%s', which is not on PATH; install it with: %s")
                    (plist-get props :name) program install)
      (user-error (lispm-desktop-tr "%s needs `%s', which is not on PATH") (plist-get props :name) program))))

(defun lispm-desktop-store--keep (id props &rest installed)
  "Keep that the item ID, of PROPS, is installed as INSTALLED, a plist, says.
Saving it is not said in the echo area: the window shows it."
  (let ((inhibit-message t))
    (customize-save-variable
     'lispm-desktop-store-installed
     (append (assq-delete-all id (copy-alist lispm-desktop-store-installed))
             (list (cons id (append installed (lispm-desktop-store--plist-without
                                               props :installed :owned))))))
    (lispm-desktop-store--remember-default id)
    (lispm-desktop-store--applications-changed)))

(defun lispm-desktop-store--forget (id)
  "Forget that the item ID is installed."
  ;; An older profile may remove its existing item before the first idle
  ;; bootstrap has recorded that it was already installed.
  (lispm-desktop-store--remember-default id)
  (customize-save-variable 'lispm-desktop-store-installed
                           (assq-delete-all id (copy-alist lispm-desktop-store-installed)))
  (lispm-desktop-store--applications-changed))

(defun lispm-desktop-store--applications-changed ()
  "Show the applications installed as they are now in the Applications
folder, when the Finder window shows it."
  (when (fboundp 'lispm-desktop-finder-folder-changed)
    (lispm-desktop-finder-folder-changed 'applications))
  (run-hooks 'lispm-desktop-store-changed-hook))

(defun lispm-desktop-store--package-present (props)
  "Return where the package of the item of PROPS is already: `built-in' for
none to install, `installed' for a package installed, `load-path' for an
item's feature on the load path without a package, as a checkout's; nil
when it is to be installed."
  (let ((package (plist-get props :package))
        (feature (plist-get props :feature)))
    (cond ((null package) 'built-in)
          ((package-installed-p (lispm-desktop-store--package-name package)) 'installed)
          ((and feature (locate-library (symbol-name feature))) 'load-path))))

(defmacro lispm-desktop-store--quietly (&rest body)
  "Run BODY showing none of the buffers it would show, as the log of the
package's compilation, which would split the App Store's window."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (let ((display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t))))
       ,@body)))

(defun lispm-desktop-store--install-here (job present)
  "Do JOB, an install, in this Emacs, which waits meanwhile, the pointer a
watch over the App Store: its package is installed unless PRESENT, as
`lispm-desktop-store--package-present' says."
  (pcase-let* ((`(,_ . ,props) (lispm-desktop-store-job-item job))
               (package (plist-get props :package))
               (installed (pcase present
                            ('nil
                             (lispm-desktop-store--status (lispm-desktop-tr "Installing %s…" (plist-get props :name)))
                             (unwind-protect
                                 (lispm-desktop-with-loading lispm-desktop-store-buffer-name
                                   (lispm-desktop-store--quietly
                                     (lispm-desktop-store--install-package package)))
                               (lispm-desktop-store--status nil)))
                            ;; A checkout's: no package of the App Store's
                            ;; to update or delete.
                            ('load-path "load-path")
                            ('built-in "built-in")
                            ;; Installed already: taken as the catalog pins it.
                            (_ (if (consp package)
                                   (plist-get (cdr package) :rev)
                                 (or (lispm-desktop-store--package-version package) "installed"))))))
    (lispm-desktop-store--installed-as job installed (not present))))

(defun lispm-desktop-store--installed-as (job installed owned)
  "End JOB, an install, its package installed as INSTALLED, OWNED when the
App Store installed it: keep it, and make it take part, an application
one of the desktop's, an extension loaded.  It is kept only once it takes
part: a package that cannot be loaded is not left installed."
  (pcase-let ((`(,id . ,props) (lispm-desktop-store-job-item job)))
    (if-let* ((failure (lispm-desktop-store--failure-of (lambda () (lispm-desktop-store--register id props)))))
        (if (lispm-desktop-store-job-repair job)
            (lispm-desktop-store--rollback-and-fail
             job (lispm-desktop-tr "It cannot be loaded: %s" failure))
          (when owned
            (lispm-desktop-store--quietly
              (lispm-desktop-store--delete-package (plist-get props :package))))
          (lispm-desktop-store--fail job (lispm-desktop-tr "It cannot be loaded: %s" failure)))
      (lispm-desktop-store--keep id props :installed installed :owned owned)
      (lispm-desktop-store--sync-skills)
      (lispm-desktop-store--done job))))

(defun lispm-desktop-store--failure-of (function)
  "Call FUNCTION; return nil, or what the error it signalled says."
  (condition-case err
      (progn (funcall function) nil)
    (error (error-message-string err))))

(defun lispm-desktop-store--warn-missing-managers (items)
  "Warn when ITEMS need `:brew' or `:cargo' and neither manager is installed."
  (when-let* ((needs (lispm-desktop-store--items-needs items))
              (managed (seq-filter (lambda (need)
                                     (memq (car (lispm-desktop-needs-provider need))
                                           '(brew cask cargo)))
                                   needs))
              ((not (lispm-desktop-needs-brew)))
              ((not (or (executable-find "cargo")
                        (lispm-desktop-needs--in-cargo-directory "cargo")))))
    (let* ((who (string-join (mapcar (lambda (item) (plist-get (cdr item) :name)) items) ", "))
           (names (string-join (mapcar #'lispm-desktop-needs-name managed) ", "))
           (warning (lispm-desktop-tr
                     "App Store: %s needs %s, and neither Homebrew nor Cargo is installed"
                     who names)))
      (lispm-desktop-console-report 'warning "App Store" warning)
      (message "%s" warning))))

(defun lispm-desktop-store-install (id &optional noconfirm)
  "Install the item ID, and the items it requires first, once confirmed.
They are installed one after another, in the background, see
`lispm-desktop-store-install-in-background', each item's progress shown
in its place in the App Store's window; then what they need beyond
Emacs, in the Installer, the alert having asked for it too.  The skills
coming with them come once they are installed.  NOCONFIRM, as when an
agent installs it once the user approved, asks nothing."
  (interactive (list (lispm-desktop-store--read-item
                      (lispm-desktop-tr "Install: ") (lambda (id) (not (lispm-desktop-store-installed-p id))))))
  (when (lispm-desktop-store--busy-p id)
    (user-error (lispm-desktop-tr "%s is being installed already")
                (plist-get (cdr (assq id (lispm-desktop-store-items))) :name)))
  (let ((items (lispm-desktop-store--to-install id)))
    ;; Nothing is asked about what could not run here.
    (dolist (item items)
      (lispm-desktop-store--check-program (cdr item)))
    (when (and items (or noconfirm (lispm-desktop-store--confirm-install items)))
      (lispm-desktop-store--warn-missing-managers items)
      (lispm-desktop-store--queue
       items 'install
       (when-let* ((needs (lispm-desktop-store--items-needs items)))
         (lambda ()
           (lispm-desktop-needs-install needs (string-join (mapcar (lambda (item) (plist-get (cdr item) :name))
                                                                   items)
                                                           ", ")
                                        (lambda (_) (lispm-desktop-store--render)))))))))

(provide 'lispm-desktop-store-packages)
;;; lispm-desktop-store-packages.el ends here
