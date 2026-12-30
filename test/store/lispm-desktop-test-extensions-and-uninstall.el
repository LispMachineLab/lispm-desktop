;;; lispm-desktop-test-extensions-and-uninstall.el --- Extensions and uninstall tests  -*- lexical-binding: t; -*-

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

;; Loaded by lispm-desktop-test.el after the shared fixtures.

;;; Code:

(defvar lispm-desktop-test--extension-events nil
  "What the test extension's library did: `loaded', `unloaded', newest first.")

(defmacro lispm-desktop-test--with-extension (feature &rest body)
  "Run BODY with `extension-directory', a temporary directory, first on the
load path, where BODY may write FEATURE's library with
`lispm-desktop-test--write-extension'.  FEATURE is unloaded after."
  (declare (indent 1))
  `(let* ((extension-directory (make-temp-file "lispm-desktop-test-extension" t))
          (load-path (cons extension-directory load-path)))
     (unwind-protect
         (progn ,@body)
       (when (featurep ,feature)
         (unload-feature ,feature t))
       (delete-directory extension-directory t))))

(defun lispm-desktop-test--write-extension (directory feature)
  "Write FEATURE's library in DIRECTORY: it pushes `loaded' to
`lispm-desktop-test--extension-events' when loaded and `unloaded' when
unloaded."
  (with-temp-file (expand-file-name (format "%s.el" feature) directory)
    (insert (format "(push 'loaded lispm-desktop-test--extension-events)
(defun %s-unload-function () (push 'unloaded lispm-desktop-test--extension-events) nil)
(provide '%s)\n" feature feature))))

(ert-deftest lispm-desktop-test-store-install-requirements-first ()
  "Installing an extension installs the application it requires first,
both asked about at once; each is kept with its package pinned to its
commit, the application made one of the desktop's and the extension
loaded."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--with-extension 'lispm-desktop-test-ext
      (setq lispm-desktop-test--extension-events nil)
      (lispm-desktop-test--store-catalog
       "https://example.org/store"
       '((elfeed :kind app :name "Elfeed" :command elfeed :category news
                 :package (elfeed :url "https://example.org/elfeed" :rev "0123456789abcdef"))
         (ext :kind extension :name "Ext" :feature lispm-desktop-test-ext :requires (elfeed)
              :package (lispm-desktop-test-ext :url "https://example.org/ext" :rev "fedcba9876543210"))))
      (let ((asked nil) (packages nil) (pinned nil))
        (cl-letf (((symbol-function 'lispm-desktop-store--confirm)
                   (lambda (question &rest _) (push question asked) t))
                  ((symbol-function 'package-installed-p) (lambda (name &rest _) (memq name packages)))
                  ((symbol-function 'package-vc-install)
                   (lambda (spec rev)
                     (push (list spec rev) pinned)
                     (push (car spec) packages)
                     (when (eq (car spec) 'lispm-desktop-test-ext)
                       (lispm-desktop-test--write-extension extension-directory 'lispm-desktop-test-ext)))))
          (lispm-desktop-store-install 'ext)
          (should (equal asked '("Install “Elfeed” and “Ext”?")))
          (should (equal pinned '(((lispm-desktop-test-ext :url "https://example.org/ext") "fedcba9876543210")
                                  ((elfeed :url "https://example.org/elfeed") "0123456789abcdef"))))
          (should (equal (mapcar #'car lispm-desktop-store-installed) '(elfeed ext)))
          (dolist (id '(elfeed ext))
            (should (plist-get (cdr (assq id lispm-desktop-store-installed)) :owned))
            (should-not (lispm-desktop-store-update-available-p id)))
          (should (equal (plist-get (alist-get 'elfeed lispm-desktop-apps) :name) "Elfeed"))
          (should-not (assq 'ext lispm-desktop-apps))
          (should (featurep 'lispm-desktop-test-ext))
          (should (equal lispm-desktop-test--extension-events '(loaded))))))))

(ert-deftest lispm-desktop-test-store-extension-needs-its-program ()
  "An extension whose program is not on PATH is not installed, and nothing
asked: its button does nothing, and what it needs is said with the
command installing it."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/store"
     '((ext :kind extension :name "Ext" :feature lispm-desktop-test-ext
            :program "lispm-desktop-test-no-such-program" :install "brew install ext"
            :package (lispm-desktop-test-ext :url "u" :rev "r"))))
    (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) (error "Asked"))))
      (let ((props (cdr (assq 'ext (lispm-desktop-store-items)))))
        (should (equal (lispm-desktop-store--action 'ext props) '("Get")))
        (should (string-search "brew install ext" (lispm-desktop-store--description props))))
      (let ((err (should-error (lispm-desktop-store-install 'ext) :type 'user-error)))
        (should (string-search "brew install ext" (cadr err))))
      (should-error (lispm-desktop-store-act 'ext) :type 'user-error)
      (let ((lispm-ui-intercept-in-tests t)
            (lispm-ui-in-gui-action t)
            (alerted nil))
        (cl-letf (((symbol-function 'lispm-ui-alert)
                   (lambda (icon message buttons &optional detail)
                     (setq alerted (list icon message (mapcar #'cadr buttons) detail))
                     'ok)))
          (lispm-desktop-store-act 'ext)
          (should (equal alerted
                         (list 'caution
                               (lispm-desktop-tr "%s needs `%s', which is not on PATH"
                                                 "Ext" "lispm-desktop-test-no-such-program")
                               '(copy ok)
                               "Install with: brew install ext")))))
      (should-not lispm-desktop-store-installed))))

(ert-deftest lispm-desktop-test-store-extension-installs-its-needs ()
  "An extension's needs come with it, as an app's: Get installs it, the
alert saying what comes along, and the Installer installs the need once
it is loaded; its page offers Install Missing meanwhile, and the
commands the need names offer it.  Uninstalled, it lets them run again,
and Uninstall All has the Installer uninstall what it alone needed."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--with-extension 'lispm-desktop-test-ext
      (setq lispm-desktop-test--extension-events nil)
      (let ((need '(program "lispm-desktop-test-no-such-program" :for "running agents"
                            :brew "owner/tap/lispm-desktop-test-no-such-program"
                            :commands (lispm-desktop-test--agent)))
            (lispm-desktop-needs--guards nil)
            (details nil) (installs nil) (uninstalls nil) (packages nil))
        (defalias 'lispm-desktop-test--agent #'ignore)
        (lispm-desktop-test--store-catalog
         "https://example.org/store"
         `((ext :kind extension :name "Ext" :feature lispm-desktop-test-ext :needs (,need)
                :package (lispm-desktop-test-ext :url "https://example.org/ext" :rev "fedcba9876543210"))))
        (unwind-protect
            (cl-letf (((symbol-function 'lispm-desktop-store--confirm)
                       (lambda (_question detail &rest _) (push detail details) t))
                      ((symbol-function 'package-installed-p) (lambda (name &rest _) (memq name packages)))
                      ((symbol-function 'package-vc-install)
                       (lambda (spec _rev)
                         (push (car spec) packages)
                         (lispm-desktop-test--write-extension extension-directory 'lispm-desktop-test-ext)))
                      ((symbol-function 'lispm-desktop-store--delete-package) #'ignore)
                      ((symbol-function 'lispm-desktop-needs-install)
                       (lambda (needs who _then)
                         (push (list (mapcar #'lispm-desktop-needs-name needs) who (featurep 'lispm-desktop-test-ext))
                               installs)))
                      ((symbol-function 'lispm-desktop-needs-brewed-p) (lambda (_need) t))
                      ((symbol-function 'lispm-ui-alert) (lambda (&rest _) 'all))
                      ((symbol-function 'lispm-desktop-needs-uninstall)
                       (lambda (needs who &rest _) (push (list (mapcar #'lispm-desktop-needs-name needs) who)
                                                         uninstalls))))
              (let ((props (cdr (assq 'ext (lispm-desktop-store-items)))))
                (should (equal (lispm-desktop-store--action 'ext props) '("Get" . install)))
                (should (equal (lispm-desktop-store--install-commands props)
                               "brew install owner/tap/lispm-desktop-test-no-such-program")))
              (lispm-desktop-store-install 'ext)
              (should (string-search "lispm-desktop-test-no-such-program" (car details)))
              (should (equal installs '((("lispm-desktop-test-no-such-program") "Ext" t))))
              (should (equal (car (lispm-desktop-store--action 'ext (cdr (assq 'ext (lispm-desktop-store-items)))))
                             "Installed"))
              (with-temp-buffer
                (setq-local lispm-desktop-store--view 'item
                            lispm-desktop-store--selected 'ext)
                (should (assoc "Install Missing" (lispm-desktop-store--item-buttons))))
              (should (assq 'lispm-desktop-test--agent lispm-desktop-needs--guards))
              (lispm-desktop-store-uninstall 'ext)
              (should-not (assq 'lispm-desktop-test--agent lispm-desktop-needs--guards))
              (should (equal uninstalls '((("lispm-desktop-test-no-such-program") "Ext"))))
              (should-not (featurep 'lispm-desktop-test-ext))
              (should-not lispm-desktop-store-installed))
          (lispm-desktop-needs-unguard 'lispm-desktop-test--agent)
          (fmakunbound 'lispm-desktop-test--agent))))))

(ert-deftest lispm-desktop-test-store-extension-from-a-checkout ()
  "An extension whose library is on the load path already, as a
checkout's, is loaded from there: no package is installed, nor deleted
when it is removed, which unloads it."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--with-extension 'lispm-desktop-test-ext
      (setq lispm-desktop-test--extension-events nil)
      (lispm-desktop-test--write-extension extension-directory 'lispm-desktop-test-ext)
      (lispm-desktop-test--store-catalog
       "https://example.org/store"
       '((ext :kind extension :name "Ext" :feature lispm-desktop-test-ext
              :package (lispm-desktop-test-ext :url "u" :rev "abc"))))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t))
                ((symbol-function 'package-vc-install) (lambda (&rest _) (error "Installed")))
                ((symbol-function 'lispm-desktop-store--delete-package) (lambda (&rest _) (error "Deleted"))))
        (lispm-desktop-store-install 'ext)
        (should-not (plist-get (cdr (assq 'ext lispm-desktop-store-installed)) :owned))
        (should (equal (car (lispm-desktop-store--action 'ext (cdr (assq 'ext (lispm-desktop-store-items)))))
                       "Installed"))
        ;; The catalog pinning another commit is no update of the checkout's.
        (setf (plist-get (cdr (plist-get (cdr (assq 'ext (plist-get (car lispm-desktop-store--catalogs) :items)))
                                         :package))
                         :rev)
              "def")
        (should-not (lispm-desktop-store-update-available-p 'ext))
        (should (equal (lispm-desktop-store--version 'ext (cdr (assq 'ext (lispm-desktop-store-items))))
                       "load path"))
        (lispm-desktop-store-uninstall 'ext)
        (should-not (featurep 'lispm-desktop-test-ext))
        (should (equal lispm-desktop-test--extension-events '(unloaded loaded)))
        (should-not lispm-desktop-store-installed)))))

(defun lispm-desktop-test--write-application (directory feature key)
  "Write FEATURE's library in DIRECTORY, making the application KEY itself,
as Stickies does: it says what KEY does, under names and an icon of its
own the App Store's catalog overrides, and pushes `loaded', `activated'
and `unloaded' to `lispm-desktop-test--extension-events'."
  (with-temp-file (expand-file-name (format "%s.el" feature) directory)
    (insert (format "(push 'loaded lispm-desktop-test--extension-events)
(lispm-desktop-define-app '%s :name \"Own Name\" :icon \"own-icon\"
  :activate (lambda () (push 'activated lispm-desktop-test--extension-events))
  :running #'ignore)
(defun %s-unload-function () (push 'unloaded lispm-desktop-test--extension-events) nil)
(provide '%s)\n" key feature feature))))

(ert-deftest lispm-desktop-test-store-app-making-itself ()
  "An application whose package makes it itself, as Stickies does, is
loaded when installed and unloaded when removed, its windows going with
it.  It does what its library says; what it is called, its category and
its description are its catalog's, the library's icon standing in for
one the catalog lacks."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--with-extension 'lispm-desktop-test-ext
      (setq lispm-desktop-test--extension-events nil)
      (lispm-desktop-test--write-application extension-directory 'lispm-desktop-test-ext 'notes)
      (lispm-desktop-test--store-catalog
       "https://example.org/store"
       '((notes :kind app :name "Notes" :category productivity :description "Notes on the desktop."
                :feature lispm-desktop-test-ext
                :package (lispm-desktop-test-ext :url "u" :rev "abc"))))
      ;; Its clone lost its icon since it was read.
      (delete-file (lispm-desktop-store--file (cdr (assq 'notes (lispm-desktop-store-items))) "icons/test.svg"))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t)))
        (lispm-desktop-store-install 'notes)
        (should (featurep 'lispm-desktop-test-ext))
        (let ((app (alist-get 'notes lispm-desktop-apps)))
          (should (equal (plist-get app :name) "Notes"))
          (should (equal (plist-get app :icon) "own-icon"))
          (should (eq (plist-get app :category) 'productivity))
          (should (equal (plist-get app :description) "Notes on the desktop."))
          (should (plist-get app :store))
          (should (eq (plist-get app :running) #'ignore))
          (should (functionp (plist-get app :menus)))
          (should-not (plist-member app :visible)))
        (lispm-desktop-store-open 'notes)
        (should (equal lispm-desktop-test--extension-events '(activated loaded)))
        ;; Made again at the next start, as it was.
        (lispm-desktop-store--register-installed)
        (should (equal (plist-get (alist-get 'notes lispm-desktop-apps) :name) "Notes"))
        (lispm-desktop-store-uninstall 'notes)
        (should-not (featurep 'lispm-desktop-test-ext))
        (should-not (assq 'notes lispm-desktop-apps))
        (should (equal lispm-desktop-test--extension-events '(unloaded activated loaded)))
        (should-not lispm-desktop-store-installed)))))

(ert-deftest lispm-desktop-test-store-app-library-making-none ()
  "An application of a :feature whose library makes no application of
the item's ID cannot be installed: its install fails, saying so, and
the library is not kept as installed."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--with-extension 'lispm-desktop-test-ext
      (lispm-desktop-test--write-extension extension-directory 'lispm-desktop-test-ext)
      (lispm-desktop-test--store-catalog
       "https://example.org/store"
       '((notes :kind app :name "Notes" :category productivity :feature lispm-desktop-test-ext
                :package (lispm-desktop-test-ext :url "u" :rev "abc"))))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t)))
        (lispm-desktop-store-install 'notes)
        (should-not lispm-desktop-store-installed)
        (should-not (assq 'notes lispm-desktop-apps))
        (let ((job (lispm-desktop-store--job 'notes)))
          (should (eq (lispm-desktop-store-job-state job) 'failed))
          (should (string-search "defines no application notes" (lispm-desktop-store-job-error job))))))))

(ert-deftest lispm-desktop-test-store-extension-that-cannot-load ()
  "An extension whose feature cannot be loaded is not kept as installed,
and the package installed for it is deleted again; its install failed,
saying why, and its button tries again."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/store"
     '((ext :kind extension :name "Ext" :feature lispm-desktop-test-no-such-feature
            :package (lispm-desktop-test-no-such-feature :url "u" :rev "r"))))
    (let ((packages nil) (deleted nil))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t))
                ((symbol-function 'package-installed-p) (lambda (name &rest _) (memq name packages)))
                ((symbol-function 'package-vc-install) (lambda (spec _rev) (push (car spec) packages)))
                ((symbol-function 'lispm-desktop-store--delete-package) (lambda (package) (push package deleted))))
        (lispm-desktop-store-install 'ext)
        (should-not lispm-desktop-store-installed)
        (should (equal deleted '((lispm-desktop-test-no-such-feature :url "u" :rev "r"))))
        (let ((job (lispm-desktop-store--job 'ext)))
          (should (eq (lispm-desktop-store-job-state job) 'failed))
          (should (string-prefix-p "It cannot be loaded" (lispm-desktop-store-job-error job))))
        (should (equal (lispm-desktop-store--action 'ext (cdr (assq 'ext (lispm-desktop-store-items))))
                       '("Try Again" . install)))
        (should (string-prefix-p "It could not be installed: It cannot be loaded"
                                 (lispm-desktop-store--failure 'ext)))))))

(ert-deftest lispm-desktop-test-store-built-in-asks-nothing ()
  "An application built into Emacs is only made an application: nothing is
asked and no package installed."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog "https://example.org/store"
                                       '((calculator :kind app :name "Calculator" :command calc)))
    (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) (error "Asked")))
              ((symbol-function 'package-install) (lambda (&rest _) (error "Installed"))))
      (lispm-desktop-store-install 'calculator)
      (should (lispm-desktop-store-installed-p 'calculator))
      (should-not (plist-get (cdr (assq 'calculator lispm-desktop-store-installed)) :owned))
      (should (assq 'calculator lispm-desktop-apps))
      (should (equal (mapcar (lambda (item) (plist-get item :label))
                             (lispm-desktop-store-application-items))
                     '("Calculator"))))))

(ert-deftest lispm-desktop-test-store-declined-installs-nothing ()
  "Declining the alert installs nothing."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog "https://example.org/store"
                                       '((emms :kind app :name "EMMS" :command emms :package emms)))
    (cl-letf (((symbol-function 'lispm-desktop-store--confirm) #'ignore)
              ((symbol-function 'package-install) (lambda (&rest _) (error "Installed"))))
      (lispm-desktop-store-install 'emms)
      (should-not lispm-desktop-store-installed))))

(ert-deftest lispm-desktop-test-store-uninstall ()
  "Uninstalling an application deletes the package the App Store installed
and leaves one there before; each is forgotten."
  (lispm-desktop-test--with-store
    (setq lispm-desktop-store-installed
          '((elfeed :kind app :name "Elfeed" :command elfeed :package (elfeed :url "u" :rev "r")
                    :installed "r" :owned t)
            (emms :kind app :name "EMMS" :command emms :package emms :installed "1.0")))
    (lispm-desktop-store--register-installed)
    (should (assq 'emms lispm-desktop-apps))
    (let ((deleted nil))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t))
                ((symbol-function 'lispm-desktop-store--delete-package) (lambda (package) (push package deleted))))
        (dolist (id '(elfeed emms))
          (lispm-desktop-store-uninstall id))
        (should (equal deleted '((elfeed :url "u" :rev "r"))))
        (should-not lispm-desktop-store-installed)
        (should-not (assq 'elfeed lispm-desktop-apps))
        (should-not (assq 'emms lispm-desktop-apps))))))

(ert-deftest lispm-desktop-test-store-uninstall-says-who-needs-it ()
  "Uninstalling an item says which installed items require it."
  (let ((lispm-desktop-store-installed
         '((elfeed :kind app :name "Elfeed" :command elfeed :package elfeed)
           (ext :kind extension :name "Ext" :feature ext :package ext :requires (elfeed)))))
    (should (string-search "“Ext” needs it"
                           (lispm-desktop-store--remove-detail
                            'elfeed (cdr (assq 'elfeed lispm-desktop-store-installed)))))
    (should (string-search "leaves the editor"
                           (lispm-desktop-store--remove-detail
                            'ext (cdr (assq 'ext lispm-desktop-store-installed)))))))

(ert-deftest lispm-desktop-test-store-needs-left-over ()
  "An app leaves what Homebrew installed for it alone: a program another
app needs stays, and so do one Homebrew did not install and Apple's
command line tools."
  (lispm-desktop-test--with-store
    (let ((op '(program "op" :for "reading vaults" :cask "1password-cli"))
          (mpv '(program "mpv" :for "playing music" :brew "mpv"))
          (tagger '(program "tagger" :for "reading tags" :brew "tagger"))
          (cc '(program "cc" :for "building" :xcode t)))
      (setq lispm-desktop-store-installed
            `((vault :kind app :name "Vault" :command vault :needs (,op ,mpv ,tagger ,cc) :installed "built-in")
              (music :kind app :name "Music" :command music :needs (,mpv) :installed "built-in")))
      (cl-letf (((symbol-function 'lispm-desktop-needs-brewed-p)
                 (lambda (need) (member (lispm-desktop-needs-name need) '("op" "mpv")))))
        (should (equal (lispm-desktop-store--needs-leftovers 'vault) (list op)))
        (should-not (lispm-desktop-store--needs-leftovers 'music))))))

(ert-deftest lispm-desktop-test-store-packages-left-over ()
  "An app's package leaves the packages only it needed, those needing
another first: not those chosen by hand, nor another's, nor those a
package staying requires, nor one outside `package-user-dir'; and none
when the App Store did not install its package."
  (lispm-desktop-test--with-store
    (let* ((package-user-dir (file-name-as-directory (make-temp-file "lispm-test-elpa" t)))
           (desc (lambda (name requires &optional directory)
                   (list name (package-desc-create
                               :name name :reqs (mapcar (lambda (required) (list required '(0))) requires)
                               :dir (or directory (expand-file-name (symbol-name name) package-user-dir))))))
           (package-alist (list (funcall desc 'vault '(dep-a shared chosen site emacs))
                                (funcall desc 'dep-a '(dep-b))
                                (funcall desc 'dep-b nil)
                                (funcall desc 'shared nil)
                                (funcall desc 'leftover '(shared))
                                (funcall desc 'chosen nil)
                                (funcall desc 'site nil "/usr/share/emacs/site-lisp/site")))
           (package-selected-packages '(vault chosen))
           (package-vc-selected-packages nil)
           (props '(:kind app :name "Vault" :command vault :package (vault :url "u" :rev "r")
                          :installed "r" :owned t)))
      (unwind-protect
          (progn
            (setq lispm-desktop-store-installed (list (cons 'vault props)))
            (should (equal (lispm-desktop-store--package-leftovers 'vault props) '(dep-a dep-b)))
            (should-not (lispm-desktop-store--package-leftovers 'vault (plist-put (copy-sequence props) :owned nil))))
        (delete-directory package-user-dir t)))))

(ert-deftest lispm-desktop-test-store-uninstall-all-or-alone ()
  "Uninstalling an app that leaves programs and packages asks in an alert
of three buttons: Cancel keeps it; Uninstall, the default, uninstalls it
alone; and Uninstall All also deletes the packages and has the Installer
uninstall the programs."
  (lispm-desktop-test--with-store
    (let ((op '(program "op" :for "reading vaults" :cask "1password-cli"))
          (asked nil) (deleted nil) (uninstalled nil) (answer nil))
      (cl-letf (((symbol-function 'lispm-desktop-store--needs-leftovers) (lambda (_) (list op)))
                ((symbol-function 'lispm-desktop-store--package-leftovers) (lambda (&rest _) '(dep-a)))
                ((symbol-function 'lispm-ui-alert)
                 (lambda (_icon question buttons detail)
                   (push (list question (mapcar #'car buttons) detail) asked)
                   answer))
                ((symbol-function 'lispm-desktop-store--delete-package) (lambda (package) (push package deleted)))
                ((symbol-function 'lispm-desktop-needs-uninstall)
                 (lambda (needs who &rest _) (push (cons who needs) uninstalled))))
        (dolist (choice '(cancel item all))
          (setq lispm-desktop-store-installed
                `((vault :kind app :name "Vault" :command vault :needs (,op)
                         :package (vault :url "u" :rev "r") :installed "r" :owned t))
                answer choice deleted nil uninstalled nil)
          (lispm-desktop-store--register-installed)
          (lispm-desktop-store-uninstall 'vault)
          (pcase choice
            ('cancel (should (assq 'vault lispm-desktop-store-installed))
                     (should-not deleted))
            ('item (should-not lispm-desktop-store-installed)
                   (should-not (assq 'vault lispm-desktop-apps))
                   (should (equal deleted '((vault :url "u" :rev "r"))))
                   (should-not uninstalled))
            ('all (should-not lispm-desktop-store-installed)
                  (should (equal deleted '(dep-a (vault :url "u" :rev "r"))))
                  (should (equal uninstalled (list (cons "Vault" (list op))))))))
        (pcase-let ((`(,question ,labels ,detail) (car asked)))
          (should (equal question "Uninstall “Vault”?"))
          (should (equal labels '("Uninstall All" "Cancel" "Uninstall")))
          (should (string-search "Its package vault is deleted." detail))
          (should (string-search "It brought op from Homebrew and the package dep-a, which nothing else uses: Uninstall leaves them, Uninstall All removes them too."
                                 detail)))))))

(ert-deftest lispm-desktop-test-store-uninstall-says-what-it-leaves ()
  "The alert names what is left by name, each kind in its own words."
  (let ((op '(program "op" :for "reading vaults" :cask "1password-cli"))
        (mpv '(program "mpv" :for "playing music" :brew "mpv")))
    (should (equal (lispm-desktop-store--leftovers-text (list op) nil)
                   "It brought op from Homebrew, which nothing else uses: Uninstall leaves it, Uninstall All uninstalls it too."))
    (should (equal (lispm-desktop-store--leftovers-text (list op mpv) nil)
                   "It brought op and mpv from Homebrew, which nothing else uses: Uninstall leaves them, Uninstall All uninstalls them too."))
    (should (equal (lispm-desktop-store--leftovers-text nil '(dash s))
                   "It brought the packages dash and s, which nothing else uses: Uninstall leaves them, Uninstall All deletes them too."))))

(ert-deftest lispm-desktop-test-store-item-menu ()
  "An item's right-click menu holds what the File menu does to it: its
button's action, Get Info, opening its page, which its page disables,
Make Alias on Desktop, which only an application installed enables, then
Uninstall…, which only an item installed enables."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog "https://example.org/first"
                                       '((calculator :kind app :name "Calculator" :command calc)))
    (with-current-buffer (lispm-desktop-store--buffer)
      (setq lispm-desktop-store--selected 'calculator))
    (let ((items (lispm-desktop-store--item-items)))
      (should (equal (plist-get (car items) :label) "Get"))
      (should (equal (plist-get (nth 1 items) :label) "Get Info"))
      (should (plist-get (nth 1 items) :enabled))
      (should (equal (plist-get (nth 2 items) :label) "Make Alias on Desktop"))
      (should-not (plist-get (nth 2 items) :enabled))
      (should (equal (plist-get (nth 3 items) :label) "Uninstall…"))
      (should-not (plist-get (nth 3 items) :enabled))
      (should-not (memq 'separator items)))
    (setq lispm-desktop-store-installed '((calculator :kind app :name "Calculator" :command calc :installed "built-in")))
    (lispm-desktop-store--register-installed)
    (let ((lispm-desktop-aliases nil))
      (should (plist-get (nth 2 (lispm-desktop-store--item-items)) :enabled))
      (should (plist-get (nth 3 (lispm-desktop-store--item-items)) :enabled))
      (lispm-desktop-store-make-alias-selected)
      (should (equal lispm-desktop-aliases '(calculator)))
      (should-not (plist-get (nth 2 (lispm-desktop-store--item-items)) :enabled))
      (should (eq (keymap-lookup lispm-desktop-store-mode-map "M-m") 'lispm-desktop-store-make-alias-selected))
      ;; Uninstalled, its alias goes with it.
      (lispm-desktop-store-uninstall 'calculator t)
      (should-not lispm-desktop-aliases))
    (with-current-buffer (lispm-desktop-store--buffer)
      (setq lispm-desktop-store--view 'item))
    (should-not (plist-get (nth 1 (lispm-desktop-store--item-items)) :enabled))))

(ert-deftest lispm-desktop-test-popup-position-of-a-buffer-position ()
  "A buffer position is placed where it shows, not taken for a character
typed, as Emacs takes any integer for an event."
  (cl-letf (((symbol-function 'posn-at-point)
             (lambda (&optional position window)
               (let ((position (or position (point))))
                 (list (or window (selected-window)) position (cons 5 (if (eql position 34) 7 0)) 0 nil position
                       '(0 . 0) nil '(0 . 0) '(1 . 1))))))
    (let ((body (window-body-pixel-edges (selected-window))))
      (should (equal (lispm-desktop-popup-frame-xy 34)
                     (cons (+ (car body) 5) (+ (nth 1 body) 7)))))))

(ert-deftest lispm-desktop-test-store-updates ()
  "An update is ready once the catalog pins a package to another commit;
updating checks it out again, loads an extension anew, and then none is
ready."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--with-extension 'lispm-desktop-test-ext
      (setq lispm-desktop-test--extension-events nil)
      (lispm-desktop-test--write-extension extension-directory 'lispm-desktop-test-ext)
      (lispm-desktop-test--store-catalog
       "https://example.org/store"
       '((elfeed :kind app :name "Elfeed" :command elfeed :package (elfeed :url "u" :rev "new"))
         (ext :kind extension :name "Ext" :feature lispm-desktop-test-ext
              :package (lispm-desktop-test-ext :url "v" :rev "new"))))
      (setq lispm-desktop-store-installed
            '((elfeed :kind app :name "Elfeed" :command elfeed :package (elfeed :url "u" :rev "old")
                      :catalog "https://example.org/store" :installed "old" :owned t)
              (ext :kind extension :name "Ext" :feature lispm-desktop-test-ext
                   :package (lispm-desktop-test-ext :url "v" :rev "old")
                   :catalog "https://example.org/store" :installed "old" :owned t)))
      (lispm-desktop-store--register-installed)
      (should (lispm-desktop-store-update-available-p 'elfeed))
      (should (equal (lispm-desktop-store--action 'ext (cdr (assq 'ext (lispm-desktop-store-items))))
                     '("Update" . update)))
      (let ((repinned nil))
        (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t))
                  ((symbol-function 'lispm-desktop-store-installer--update)
                   (lambda (name rev _former &optional _assets) (push (cons name rev) repinned) rev)))
          (lispm-desktop-store-update 'elfeed)
          (lispm-desktop-store-act 'ext)
          (should (equal repinned '((lispm-desktop-test-ext . "new") (elfeed . "new"))))
          (should (equal lispm-desktop-test--extension-events '(loaded unloaded loaded)))
          (should (plist-get (cdr (assq 'elfeed lispm-desktop-store-installed)) :owned))
          (should-not (lispm-desktop-store-update-available-p 'elfeed))
          (should-not (lispm-desktop-store-update-available-p 'ext))
          (should-error (lispm-desktop-store-update 'ext) :type 'user-error))))))

(ert-deftest lispm-desktop-test-store-requirement-missing ()
  "An item requiring one no catalog lists is not installed."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog "https://example.org/store"
                                       '((ext :kind extension :name "Ext" :feature ext
                                              :package ext :requires (elfeed))))
    (should-error (lispm-desktop-store-install 'ext) :type 'user-error)))

(provide 'lispm-desktop-test-extensions-and-uninstall)
;;; lispm-desktop-test-extensions-and-uninstall.el ends here
