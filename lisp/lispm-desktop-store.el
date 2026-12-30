;;; lispm-desktop-store.el --- The App Store: applications and extensions  -*- lexical-binding: t; -*-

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

;; The App Store installs what LispM runs beyond what it ships with:
;;
;;   Applications  Emacs packages, each in a window of its own on the
;;                 desktop, see lispm-desktop-app-window.el, with the
;;                 desktop's interface, see lispm-desktop-app-ui.el: a
;;                 reader of feeds, a music player, Emacs's calculator,
;;                 its games
;;   Extensions    packages adding to the editor, as an agent its CLI
;;                 runs (`lispm-agents-define'): Hermes
;;
;; It lists them from catalogs: git repositories holding a catalog.eld,
;; LispMachineLab/lispm-store by default (`lispm-desktop-store-catalogs').
;; Each is cloned under `lispm-desktop-store-directory' and its catalog
;; read as data, never evaluated, in the format lispm-desktop-catalog.el
;; describes and checks, the one LispMachineLab/lispm-store's own check
;; loads too: an item it finds an error in is left out, saying why.
;; `lispm-desktop-store-check-catalog' lists what it finds wrong with a
;; catalog, for those writing one.
;;
;; An application becomes the desktop's in one way, at its install and at
;; every start (`lispm-desktop-store--register-app'): its catalog says
;; what it is called, its icon, category and description, and what it
;; needs (`lispm-desktop-store-app-metadata'); how it opens is the App
;; Store's for one with a :command, run in the application's window, or
;; its library's for one with a :feature, running windows of its own as
;; Stickies does: loaded first, the library is made the application under
;; the item's ID with `lispm-desktop-define-app', by a file of the
;; desktop's for it (lispm-desktop-app-stickies.el), and is unloaded
;; (`unload-feature') when the application is uninstalled.  An
;; extension's :feature, loaded, makes it take part in the editor;
;; unloaded, it takes part no more.  An extension needing a :program can
;; be installed only while that program is on PATH; :install says how to
;; install the program.  An item's :needs are the programs, libraries and
;; applications it uses beyond Emacs, as EMMS a player and the Holon
;; extension Holon's program, each as lispm-desktop-needs.el says: Get
;; installs those missing with the item, in the Installer, the alert
;; asking for both; its information says what is missing, Install Missing
;; installs it, an app's window offers it, see lispm-desktop-app-ui.el,
;; and the commands a need names offer it too.  Uninstall All uninstalls
;; what nothing else needs.
;; :category, one of `lispm-desktop-store-categories', as Classic AI, the
;; programs of AI's first decades, ELIZA's Doctor, SHRDLU and MYCIN, and
;; :subtitle, a few words, place an application in the window; an
;; extension is in Extensions, or in AI Harness when it brings an agent
;; into the editor, as Hermes, and says so with its :category.
;; :requires names the items installed before.  Items of other kinds, as
;; LispM's roles, are not the App Store's: it passes them over.
;;
;; A catalog's skills, LispM Agent's manuals of what its applications and
;; extensions let agents do, come with them: never shown in the grid nor
;; installed on their own, each is installed once everything it
;; :requires is, and uninstalled with it, see
;; `lispm-desktop-store--sync-skills'.  An item's page names the skills
;; it gives agents, and the alerts installing and uninstalling it say
;; they come and go.
;;
;; The distribution's default items are installed once in the background;
;; removing one keeps it removed at later starts and installer runs.
;; Beyond those defaults, nothing new is installed unasked: where a package comes from is shown
;; under the window while an alert asks, as before an update asked for,
;; with what changes.  The updates of what was installed install by
;; themselves, unless `lispm-desktop-store-update-automatically' says
;; otherwise, in Control Panels' Software Update: the App Store looks
;; for them whenever Software Update checks, and installs them when
;; LispM is idle.  What was installed is kept with Customize in
;; `lispm-desktop-store-installed', so the applications and extensions
;; are back at the next start without a look at the network.
;;
;; Packages are installed and updated in an Emacs of their own, in the
;; background, one after another (`lispm-desktop-store-install-in-background',
;; lispm-desktop-store-installer.el), so the desktop goes on meanwhile.
;; The item's button gives way to a progress bar, Mac OS 9's, its
;; subtitle to what is being done: waiting, downloading, building; its
;; information says how far, and its button under the grid, Stop, stops
;; it, what it installed undone.  One that fails says why in its
;; information, its button reads Try Again, and Show Log shows what its
;; Emacs said.
;;
;; The window is laid out as the Mac App Store's, in Mac OS 9's forms:
;; a search field over the categories down the left, the items of the
;; one chosen as icons in a grid, each with its button, Get, Open or
;; Update, in pages of as many as fit, Previous and Next under them.
;; What is typed in the field is looked for in every category as typing
;; pauses, the best matches first.  An item clicked opens its page in
;; place of the grid: its icon and name large, its banner, its
;; introduction, Markdown its catalog gives (lispm-desktop-markdown.el),
;; whose links open as clicked, and its information, who made it and
;; under what licence among it; its push buttons under them; Go Back
;; goes back to the grid, on the page it was.  The window never scrolls:
;; an item's page longer than the grid's page shows in pages too, turned
;; as the grid's are.  An item a catalog lists without the whole of its
;; listing, its banner and introduction among it, is not shown.  The
;; keyboard does all of it: C-f, C-b, C-n and C-p go from icon to icon,
;; on an item's page C-n and C-p from page to page, ] and [, or C-v and
;; M-v, from page to page, M-n and M-p from category to category, RET or
;; i opens the selected item's page, DEL or M-[ goes back, Space presses
;; its button, / or C-s goes to the search field, which RET or C-n leaves
;; and C-g empties, u updates, D uninstalls, . stops an install, l shows
;; the log of one that failed, o opens a link of an item's introduction,
;; g checks the catalogs, + installs from a git URL, Tab goes to the push
;; buttons and q closes.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'package)
(require 'delsel)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-ui-ask)
(require 'lispm-ui-modal)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-app-ui)
(require 'lispm-desktop-store-installer)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-update)
(require 'lispm-desktop-loading)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-catalog)
(require 'lispm-desktop-markdown)
(require 'lispm-desktop-tty-images)
(require 'lispm-ui-frp)

(declare-function lispm-desktop-auth-prompt-active-p "lispm-desktop-auth" ())
(defvar lispm-desktop-setup--in-progress)
(require 'lispm-exec)

(declare-function lispm-desktop-kernel-exec "lispm-desktop-kernel" (program args callback &rest keys))

(declare-function lispm-ui-menu "lispm-ui-menu" (items &optional x y align))
(declare-function lispm-desktop-popup-frame-xy "lispm-desktop-popup" (position))
(declare-function lispm-desktop-finder-open-directory "lispm-desktop-finder" (directory))
(declare-function lispm-desktop-finder-folder-changed "lispm-desktop-finder" (key))
(declare-function lispm-desktop--darken "lispm-desktop-surface" (svg))
(declare-function lispm-desktop-alias-possible-p "lispm-desktop-surface" (app))
(declare-function lispm-desktop-make-alias "lispm-desktop-surface" (app))
(declare-function lispm-desktop-remove-alias "lispm-desktop-surface" (app))
(declare-function project-remember-projects-under "project" (dir &optional recursive))
(declare-function lispm-desktop-console-error "lispm-desktop-console"
                  (source message &optional details))
(declare-function lispm-desktop-console-report "lispm-desktop-console"
                  (kind source message &optional details))
(declare-function lispm-desktop-characters--sync-apps "lispm-desktop-characters" ())
(declare-function lispm-desktop-characters-app-menu-items "lispm-desktop-characters" (app))
(declare-function lispm-desktop-bundles-folder-items "lispm-desktop-bundles" ())
(declare-function lispm-desktop-bundles-menu-items "lispm-desktop-bundles" ())
(defvar package-vc-selected-packages)
(defvar find-library-source-path)
(defvar lispm-desktop-finder-folders)
(defvar lispm-desktop-context-menu-function)
(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)

(defgroup lispm-desktop-store nil
  "The App Store: applications and extensions to install."
  :group 'lispm-desktop)

(defcustom lispm-desktop-store-catalogs '("https://github.com/LispMachineLab/lispm-store")
  "The catalogs the App Store lists: git repositories holding a catalog.eld.
An item of an earlier catalog hides one of the same name in a later one."
  :type '(repeat string)
  :group 'lispm-desktop-store)

(defcustom lispm-desktop-store-update-automatically nil
  "Non-nil means the updates of what the App Store installed install by
themselves once found: when LispM has been idle a minute, an application
once its window is closed.  nil means they wait in the App Store's
Updates.  The App Store looks for them whenever Software Update checks
for LispM's own, and as it opens."
  :type 'boolean
  :group 'lispm-desktop-store)

(defcustom lispm-desktop-store-directory (locate-user-emacs-file "lispm-store/")
  "Directory the catalogs are cloned in, a directory each."
  :type 'directory
  :group 'lispm-desktop-store)

(defcustom lispm-desktop-store-installed nil
  "What the App Store installed, in the order installed: (ID . PROPERTIES).
PROPERTIES are the item's, as its catalog listed it, with :catalog, the
catalog's repository; :installed, what is installed: a package's commit
or version; and :owned, non-nil when the App Store installed the item's
package itself, so that it deletes it too."
  :type '(alist :key-type symbol :value-type plist)
  :group 'lispm-desktop-store)

(defcustom lispm-desktop-store-default-items nil
  "Items the distribution installs once, through the App Store.
Removing one in the App Store keeps it removed at subsequent starts.
Set this to nil to install no defaults."
  :type '(repeat symbol)
  :group 'lispm-desktop-store)

(defcustom lispm-desktop-store-defaults-installed nil
  "Default items that were installed successfully at least once.
This history is kept when an item is removed, so starting LispM or
running its installer again does not undo the user's removal."
  :type '(repeat symbol)
  :group 'lispm-desktop-store)

(defvar lispm-desktop-store--defaults-attempted nil
  "Default items whose installation was attempted during this Emacs.
Failures can be retried in the App Store or at the next start.")

(defconst lispm-desktop-store-kinds
  `((app ,(lispm-desktop-tr-noop "Applications") ,(lispm-desktop-tr-noop "Application"))
    (extension ,(lispm-desktop-tr-noop "Extensions") ,(lispm-desktop-tr-noop "Extension")))
  "The kinds of item the App Store installs: (KIND GROUP NAME), GROUP and
NAME in English, translated where shown.")

(defconst lispm-desktop-store-categories
  `((all ,(lispm-desktop-tr-noop "All"))
    (news ,(lispm-desktop-tr-noop "News"))
    (music ,(lispm-desktop-tr-noop "Music"))
    (social ,(lispm-desktop-tr-noop "Social"))
    (productivity ,(lispm-desktop-tr-noop "Productivity"))
    (utilities ,(lispm-desktop-tr-noop "Utilities"))
    (games ,(lispm-desktop-tr-noop "Games"))
    (classic-ai ,(lispm-desktop-tr-noop "Classic AI"))
    (ai-harness ,(lispm-desktop-tr-noop "AI Harness"))
    (extensions ,(lispm-desktop-tr-noop "Extensions"))
    (updates ,(lispm-desktop-tr-noop "Updates")))
  "The categories down the App Store's left side, in order: (CATEGORY NAME),
NAME in English, translated where shown.
An application names its :category in its catalog; an extension is in
Extensions unless it names one of `lispm-desktop-catalog-extension-categories',
as AI Harness.  All holds every item and Updates those an update is ready
for; a category holding nothing is left out.")

(defconst lispm-desktop-store-buffer-name " *App Store*"
  "Name of the App Store's window's buffer.")

(defvar-local lispm-desktop-store--category 'all
  "The category shown, a key of `lispm-desktop-store-categories'.")

(defvar-local lispm-desktop-store--filter nil
  "What the search field holds, which the items shown match, see
`lispm-desktop-store-search', or nil.")

(defvar-local lispm-desktop-store--selected nil
  "The ID of the item selected, or nil.")

(defvar-local lispm-desktop-store--grid-page 0
  "Which page of the grid shows, the first 0.")

(defvar-local lispm-desktop-store--status-text nil
  "What the App Store is doing, for its placard, or nil.")

(defvar-local lispm-desktop-store--pressed nil
  "The item whose button the mouse holds pushed in, or nil.")

(defvar-local lispm-desktop-store--width nil
  "The width in pixels the window was drawn for.")

(defvar-local lispm-desktop-store--face-cookie nil
  "The remapping giving the window its platinum.")

(defconst lispm-desktop-store-margin 12
  "Pixels between the window's edges and what it holds.")

(defconst lispm-desktop-store-sidebar-width 132
  "Width in pixels of the list of categories, its outline included.")

(defconst lispm-desktop-store-category-height 20
  "Height in pixels of a category's row, as of a row of Mac OS 9's lists.")

(defconst lispm-desktop-store-tile-width 116
  "Narrowest an item of the grid is, in pixels: its icon, name and button.")

(defconst lispm-desktop-store-tile-height 112
  "Height in pixels of an item of the grid, and of a line of the grid.")

(defvar lispm-desktop-store-grid-map)
(defvar lispm-desktop-store--jobs)

(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")

(require 'lispm-desktop-store-packages "store/lispm-desktop-store-packages")

(require 'lispm-desktop-store-jobs "store/lispm-desktop-store-jobs")

(require 'lispm-desktop-store-maintenance "store/lispm-desktop-store-maintenance")

(require 'lispm-desktop-store-grid "store/lispm-desktop-store-grid")

(require 'lispm-desktop-store-details "store/lispm-desktop-store-details")

(require 'lispm-desktop-store-search "store/lispm-desktop-store-search")

(require 'lispm-desktop-store-commands "store/lispm-desktop-store-commands")

;;;; Setup

(defvar lispm-desktop-store--startup-scheduled nil
  "Non-nil once this Emacs has scheduled the Store's startup work.")

(defun lispm-desktop-store-startup (&optional extensions-only)
  "Load installed items and schedule their skills and defaults once.
With EXTENSIONS-ONLY, load extensions without application windows or
Desktop chrome, as in the distribution's terminal startup mode."
  (lispm-desktop-store--register-installed extensions-only)
  (unless lispm-desktop-store--startup-scheduled
    (setq lispm-desktop-store--startup-scheduled t)
    ;; The catalog may take a moment to read.  Agents can use the skills
    ;; already copied while this work waits for the first idle period.
    (run-with-idle-timer 2 nil #'lispm-desktop-store--sync-skills-at-start)
    (unless noninteractive
      (run-with-idle-timer 2 nil #'lispm-desktop-store--start-defaults))))

(defun lispm-desktop-store--remember-default (id)
  "Remember that default ID was installed, even if it is later removed."
  (when (and (memq id lispm-desktop-store-default-items)
             (not (memq id lispm-desktop-store-defaults-installed)))
    (let ((inhibit-message t))
      (customize-save-variable 'lispm-desktop-store-defaults-installed
                               (append lispm-desktop-store-defaults-installed (list id))))))

(defun lispm-desktop-store--pending-defaults ()
  "Return defaults not installed before, including on older profiles."
  (dolist (id lispm-desktop-store-default-items)
    (when (lispm-desktop-store-installed-p id)
      (lispm-desktop-store--remember-default id)))
  (seq-difference lispm-desktop-store-default-items lispm-desktop-store-defaults-installed))

(defun lispm-desktop-store--install-defaults ()
  "Queue defaults found in the catalogs, at most once per start.
The usual install path records success; a failed attempt remains in
the App Store for inspection and can be retried at the next start."
  (dolist (id (lispm-desktop-store--pending-defaults))
    (when (and (assq id (lispm-desktop-store-items))
               (not (memq id lispm-desktop-store--defaults-attempted))
               (not (lispm-desktop-store--busy-p id)))
      (push id lispm-desktop-store--defaults-attempted)
      (condition-case err
          (lispm-desktop-store-install id t)
        (error (message (lispm-desktop-tr "App Store: %s: %s") id (error-message-string err)))))))

(defun lispm-desktop-store--start-defaults ()
  "Begin installing defaults without waiting for the network.
Use cached catalogs first; fetch them when a pending default is absent.
The catalog-ready path queues any defaults found after the fetch."
  (if (and (not noninteractive) (lispm-desktop-store--startup-blocked-p))
      (run-with-idle-timer 2 nil #'lispm-desktop-store--start-defaults)
    (when (lispm-desktop-store--pending-defaults)
      (lispm-desktop-store-read-catalogs)
      (lispm-desktop-store--install-defaults)
      (when (and (not lispm-desktop-store--checking)
                 (seq-some (lambda (id) (not (assq id (lispm-desktop-store-items))))
                           (lispm-desktop-store--pending-defaults)))
        (condition-case err
            (lispm-desktop-store-check-for-updates)
          (error (message (lispm-desktop-tr "App Store: %s: %s")
                          (mapconcat #'symbol-name (lispm-desktop-store--pending-defaults) ", ")
                          (error-message-string err))))))))

(defun lispm-desktop-store-install-defaults-batch ()
  "Install the distribution's defaults before its batch installer exits.
Use the same catalog and background jobs as a normal startup.  A
failed install signals an error, and is retried at a later start."
  (unless noninteractive
    (error "This entry point is only for the batch installer"))
  (lispm-desktop-store--start-defaults)
  (while (or lispm-desktop-store--checking
              (seq-some #'lispm-desktop-store--busy-p lispm-desktop-store-default-items))
    (accept-process-output nil 0.1))
  (when-let* ((pending (lispm-desktop-store--pending-defaults)))
    (error "Default App Store items could not be installed: %s"
           (mapconcat #'symbol-name pending ", "))))

(defun lispm-desktop-setup-store ()
  "Make the App Store an application, the Applications folder a folder of
the Finder, and the applications and extensions installed take part,
with their skills."
  (lispm-desktop-define-app 'store :name "App Store" :icon "app-store"
                            :menus #'lispm-desktop-store-menus
                            :activate #'lispm-desktop-store-show
                            :visible #'lispm-desktop-store-open-p)
  (setf (alist-get 'applications lispm-desktop-finder-folders)
        `(:title ,(lispm-desktop-tr-noop "Applications") :icon "applications"
                 :items lispm-desktop-store--folder-items :trash ,(lispm-desktop-tr-noop "Uninstall…")))
  (lispm-desktop-store-startup)
  (add-hook 'lispm-desktop-update-check-hook #'lispm-desktop-store--check-along)
  (add-hook 'lispm-desktop-platinum-scroll-bar-functions #'lispm-desktop-store--scroll-bar)
  (add-hook 'enable-theme-functions (lambda (&rest _) (lispm-desktop-store--render)) 95))

(provide 'lispm-desktop-store)
;;; lispm-desktop-store.el ends here
