;;; lispm-desktop-surface.el --- The desktop behind every window  -*- lexical-binding: t; -*-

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

;; Mac OS 9's desktop lay behind every window, and its icons opened the
;; disks, the applications and the Trash.  Here the desktop is a workspace
;; of its own, the one Emacs starts in, and one of the applications (see
;; lispm-desktop-apps.el): in front, its menus are File and Special.  Where another
;; workspace's main area holds nothing, the desktop's colour shows there,
;; without its icons, as the desktop seen through.
;;
;; Its icons stand down the right edge, where Mac OS 9 put them: the home
;; disk at the top, Emacs, the browser, the Applications folder, the App
;; Store and the Control Panels folder under it, the Trash in the bottom
;; corner.
;; A click selects an icon, darkening it and inverting its name, and a
;; double click opens it; the arrow keys select, Return or Command-O opens.
;; An icon is dragged anywhere on the desktop, a translucent copy of it
;; and its name following the mouse pixel by pixel while the icon itself
;; stays drawn selected, and is dropped on the grid the column lies on, in
;; the free cell nearest, once the button rises; Arrange Icons, in the
;; View menu and the desktop's right-click menu, puts every icon back
;; where it stood at first.
;;
;; An application's alias goes on the desktop from its menu, in the
;; Applications folder or the App Store (Make Alias on Desktop): it opens
;; the application as the application's own icon would, its name set in
;; italics, as Mac OS 9 set an alias's.  It takes the column's first free
;; cell, the column going on to the left once it reaches the Trash, and
;; leaves the desktop from its menu, with Command-Delete, or dragged onto
;; the Trash; the application stays.
;;
;;   window --size--> layout: each icon where it was put, from the edges
;;                    nearest it, or in the column; the Trash at the bottom
;;   icon --selected--> its SVG with every colour halved

;;; Code:

(require 'cl-lib)
(declare-function w32-shell-execute "w32fns.c" (operation document &optional parameters show-flag))
(require 'color)
(require 'face-remap)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-look)
(require 'lispm-desktop-platinum)
(require 'lispm-ui-modal)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-tty-images)
(require 'lispm-ui-frp)
(require 'lispm-exec)

(declare-function lispm-desktop-browser-show "lispm-desktop-browser" ())
(declare-function lispm-desktop-settings-open-folder "lispm-desktop-settings" ())
(declare-function lispm-browser-available-p "lispm-browser" ())
(declare-function lispm-desktop-editor-activate "lispm-desktop-editor" ())
(declare-function lispm-desktop-finder-home "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-open-directory "lispm-desktop-finder" (directory))
(declare-function lispm-desktop-finder-shown-p "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-can-open-p "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-open "lispm-desktop-finder" (&optional external))
(declare-function lispm-desktop-finder-close "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder--buffer "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-real-p "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-trash-label "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-trash-p "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-alias-p "lispm-desktop-finder" ())
(defvar lispm-desktop-finder--selected)
(defvar lispm-desktop-finder--had-focus)
(declare-function lispm-desktop-main-area--windows "lispm-desktop-interface" ())

(defconst lispm-desktop-buffer-name " *Desktop*"
  "Name of the desktop's buffer; the leading space keeps it out of buffer lists.")

(defconst lispm-desktop-empty-buffer-name " *Desktop Background*"
  "Name of the buffer showing the desktop's colour without its icons.
A workspace's main area shows it where it holds nothing else.")

(defconst lispm-desktop-tab-name "Desktop"
  "Name of the desktop's own workspace.")

(defun lispm-desktop--browser-p ()
  "Return non-nil when the embedded browser can run in this Emacs."
  (and (fboundp 'lispm-browser-available-p) (lispm-browser-available-p)))

(defun lispm-desktop--editor-icon ()
  "Return the current look's desktop icon for Emacs, or Emacs's own."
  ;; LispM UI resolves the symbol directly from Emacs's data directory.
  (or (lispm-desktop-platinum-resolve-icon "emacs") 'emacs))

(defvar lispm-desktop-items
  `((home :label ,(lispm-desktop-tr-noop "Home") :icon "hard-disk-32" :command lispm-desktop-finder-home
          :help ,(lispm-desktop-tr-noop "Your home folder, in a Finder window"))
    (editor :label "Emacs" :icon-function lispm-desktop--editor-icon :command lispm-desktop-editor-activate
            :help ,(lispm-desktop-tr-noop "The editor: your projects, agents and shells"))
    (browser :label ,(lispm-desktop-tr-noop "Browser") :icon "netscape" :command lispm-desktop-browser-show
             :visible lispm-desktop--browser-p :help ,(lispm-desktop-tr-noop "The web browser"))
    (applications :label ,(lispm-desktop-tr-noop "Applications") :icon "applications-32"
                  :command lispm-desktop-store-open-applications
                  :help ,(lispm-desktop-tr-noop "The applications installed, and the App Store installing more"))
    (store :label "App Store" :icon "app-store-32" :command lispm-desktop-store-show
           :help ,(lispm-desktop-tr-noop "Applications and extensions to install"))
    (control-panels :label ,(lispm-desktop-tr-noop "Control Panels") :icon "control-panels-32"
                    :command lispm-desktop-settings-open-folder
                    :help ,(lispm-desktop-tr-noop "The control panels: appearance, desktop, keyboard, Internet"))
    (trash :label ,(lispm-desktop-tr-noop "Trash") :icon-function lispm-desktop--trash-icon
           :command lispm-desktop-open-trash :bottom t :help ,(lispm-desktop-tr-noop "What was thrown away")))
  "The desktop's icons, from the top: (KEY . PROPERTIES).
:label names an icon, :icon is as `lispm-ui-icon-file' takes it
\(the 32-pixel drawing, or Emacs's own scalable icon), or :icon-function
returns it as it changes, as the Trash's does; :command opens it
and :help describes it.  :label and :help are in English, translated
where shown, see `lispm-desktop--item-label'.  :visible, when given, is a
function deciding whether the icon shows; :bottom puts it in the bottom
corner, as Mac OS 9 kept the Trash there.  An icon whose key is an
application's, as Emacs's, stands for it: no alias of it is made, see
`lispm-desktop-aliases'.")

(defun lispm-desktop--item-label (spec)
  "Return the name of the desktop icon whose properties are SPEC, in the
language LispM speaks: an alias's is its application's."
  (if-let* ((app (plist-get spec :alias)))
      (or (lispm-desktop-apps-name app) (symbol-name app))
    (lispm-desktop-tr (plist-get spec :label))))

(defun lispm-desktop--item-help (spec)
  "Return what the desktop icon whose properties are SPEC is, in the
language LispM speaks."
  (if (plist-get spec :alias)
      (lispm-desktop-tr "An alias of %s" (lispm-desktop--item-label spec))
    (lispm-desktop-tr (plist-get spec :help))))

(defconst lispm-desktop-icon-size 32
  "Side in pixels of a desktop icon.")

(defconst lispm-desktop-column 80
  "Width in pixels of the column the icons stand in, their names included.")

(defconst lispm-desktop-margin 12
  "Pixels between the icons' column and the desktop's top, right and bottom.")

(defconst lispm-desktop-gap 18
  "Pixels between an icon's name and the next icon.")

(defun lispm-desktop-left-column-edge ()
  "Return the right edge of the left icon column, including wide labels.
Use the standard cell until the desktop has been drawn."
  (let ((edge (+ lispm-desktop-margin lispm-desktop-column))
        (center (+ lispm-desktop-margin (/ lispm-desktop-column 2))))
    (when-let* ((buffer (get-buffer lispm-desktop-buffer-name)))
      (pcase-dolist (`(,_ ,left ,_ ,right ,_) (buffer-local-value 'lispm-desktop--hits buffer))
        (when (<= left center right)
          (setq edge (max edge right)))))
    edge))

;;;; Commands the icons run

(defun lispm-desktop--trash-directory ()
  "Return the directory holding the Trash's files."
  (if (lispm-desktop-macos-p)
      (expand-file-name "~/.Trash")
    (expand-file-name "Trash/files" (or (getenv "XDG_DATA_HOME") "~/.local/share"))))

(defun lispm-desktop-open-trash ()
  "Open the Trash: in the file manager where Emacs may read it.
macOS lets only programs with Full Disk Access read the Trash; without it,
the system's own Trash window opens instead.  On Windows, open the Recycle
Bin in Explorer.  Readable, it opens in a Finder window."
  (interactive)
  (if (lispm-desktop-windows-p)
      (when (fboundp 'w32-shell-execute)
        (w32-shell-execute "open" "explorer.exe" "shell:RecycleBinFolder"))
    (let ((directory (lispm-desktop--trash-directory)))
      (if (ignore-errors (directory-files directory))
          (lispm-desktop-finder-open-directory directory)
        (if (lispm-desktop-macos-p)
            (call-process "open" nil 0 nil directory)
          (user-error (lispm-desktop-tr "The Trash cannot be read: %s") directory))))))

;;;; The Trash

(defvar lispm-desktop--trash-full nil
  "Non-nil when the Trash was last found holding something.")

(defvar lispm-desktop-trash-full-signal (lispm-ui-signal nil #'eq)
  "Reactive FRP signal holding non-nil when the Trash holds items.")

(defvar lispm-desktop--trash-watch nil
  "File-notify descriptor watching the Trash directory when readable.")

(defun lispm-desktop-trash-full-p ()
  "Return non-nil when the Trash holds something.
Where Emacs may read the Trash its items are counted.  macOS lets only
programs with Full Disk Access read it, but it can still be measured: on
APFS a folder's link count is two more than its entries, and the one
hidden entry an emptied Trash keeps, Finder's .DS_Store, can be looked
for by name.  On Windows, return nil."
  (unless (lispm-desktop-windows-p)
    (let ((directory (lispm-desktop--trash-directory)))
      ;; Two names are enough: only one of them can be Finder's .DS_Store.
      (if-let* ((names (ignore-errors
                         (directory-files directory nil directory-files-no-dot-files-regexp t 2))))
          (and (seq-remove (lambda (name) (equal name ".DS_Store")) names) t)
        (when-let* ((attributes (file-attributes directory)))
          (> (- (file-attribute-link-number attributes) 2
                (if (file-exists-p (expand-file-name ".DS_Store" directory)) 1 0))
             0))))))

(defun lispm-desktop--trash-icon ()
  "Return the Trash's icon: full or empty, as it was last found."
  (if lispm-desktop--trash-full "trash-full-32" "trash-32"))

(defun lispm-desktop-check-trash ()
  "Look whether the Trash holds something, and redraw the desktop when that
changed, as Mac OS 9's Trash bulged once something was thrown away."
  (let ((full (lispm-desktop-trash-full-p)))
    (unless (eq full lispm-desktop--trash-full)
      (setq lispm-desktop--trash-full full)
      (lispm-ui-signal-set lispm-desktop-trash-full-signal full)
      (when (get-buffer lispm-desktop-buffer-name)
        (lispm-desktop--render)))))

(defvar lispm-desktop--trash-timer nil
  "Timer looking at the Trash every few seconds.")

(defun lispm-desktop--trash-tick ()
  "Look at the Trash while the desktop is shown: hidden, as in Focus Mode
or with an application out on its own, its icon is nowhere to be seen."
  (when (and (lispm-desktop-icon-side)
             (get-buffer-window lispm-desktop-buffer-name 'visible))
    (lispm-desktop-check-trash)))

;;;; Settings

(defvar lispm-desktop-surface-settings-signal (lispm-ui-signal nil #'equal)
  "Reactive FRP signal snapshotting desktop surface appearance settings.")

(defun lispm-desktop--sync-settings-signal ()
  "Update `lispm-desktop-surface-settings-signal' with current surface settings."
  (when (and (boundp 'lispm-desktop-color)
             (boundp 'lispm-desktop-picture)
             (boundp 'lispm-desktop-picture-position)
             (boundp 'lispm-desktop-icon-places)
             (boundp 'lispm-desktop-aliases))
    (lispm-ui-signal-set
     lispm-desktop-surface-settings-signal
     (list lispm-desktop-color lispm-desktop-picture lispm-desktop-picture-position
           lispm-desktop-icon-places lispm-desktop-aliases))))

(defun lispm-desktop--setting-changed (&rest _)
  "Redraw the desktop once one of its settings changed."
  (run-at-time 0 nil
               (lambda ()
                 (lispm-ui-frp-batch
                   (lispm-desktop--sync-settings-signal)
                   (lispm-desktop--paint)))))

(defcustom lispm-desktop-color nil
  "Colour of the desktop, or nil for the theme's background tinted with its
accent.  `lispm-desktop-picture', when set, lies over it."
  :type '(choice (const :tag "From the theme" nil) color)
  :group 'lispm-desktop)

(defcustom lispm-desktop-picture nil
  "A picture covering the desktop, an image file, or nil for none.
`lispm-desktop-picture-position' says how it covers it."
  :type '(choice (const :tag "None" nil) file)
  :group 'lispm-desktop)

(defcustom lispm-desktop-picture-position 'fill
  "How `lispm-desktop-picture' covers the desktop, as Mac OS 9's Desktop
Pictures placed one: `fill' the whole desktop, cropped to it; `fit' it
whole, the desktop's colour around; `center' at its own size; `tile'
repeated over the desktop."
  :type '(choice (const fill) (const fit) (const center) (const tile))
  :group 'lispm-desktop)

(defcustom lispm-desktop-icon-places nil
  "Where the desktop's icons were put, by key of `lispm-desktop-items':
\((KEY . PLACE) ...).  PLACE gives the pixels between the icon, its name
included, and the desktop's edges nearest it: :left or :right, and :top
or :bottom, so an icon near the right edge stays there as the desktop
changes size.  Icons with no place stand in the column at the right edge.
Dragging an icon sets this."
  :type '(alist :key-type symbol :value-type plist)
  :group 'lispm-desktop)

(defcustom lispm-desktop-aliases nil
  "Applications whose aliases stand on the desktop, by key of
`lispm-desktop-apps', in the order they were made.  An alias's key on
the desktop is its application's, as in `lispm-desktop-icon-places'; it
shows while its application is one, as the Applications folder lists it,
see `lispm-desktop--alias-app-p'.  Making and removing an alias sets
this, see `lispm-desktop-make-alias'."
  :type '(repeat symbol)
  :group 'lispm-desktop)

(defun lispm-desktop-picture-file-p (&optional file)
  "Return expanded FILE (or `lispm-desktop-picture') when it is a regular file."
  (let ((target (or file lispm-desktop-picture)))
    (when (and (stringp target) (not (string-empty-p target)))
      (let ((expanded (expand-file-name target)))
        (and (file-regular-p expanded)
             (file-readable-p expanded)
             expanded)))))

(defun lispm-desktop-choose-picture (file)
  "Cover the desktop with picture FILE, now and at every later start."
  (interactive (list (read-file-name (lispm-desktop-tr "Desktop picture: ") "~/Pictures/" nil t)))
  (customize-save-variable 'lispm-desktop-picture
                           (and (lispm-desktop-picture-file-p file)
                                (abbreviate-file-name file))))

(defun lispm-desktop-remove-picture ()
  "Show the desktop's colour without a picture, now and at every later start."
  (interactive)
  (customize-save-variable 'lispm-desktop-picture nil))

;;;; Drawing
;;
;; The desktop is one SVG the size of its window: its colour, the picture
;; over it, and its icons with their names; a click is matched against
;; where each icon was drawn.  An icon's SVG is nested in it as it is,
;; Emacs's own icon included, its namespaces carried along.

(defface lispm-desktop-label nil
  "Face of a desktop icon's name: the theme's text on its background."
  :group 'lispm-desktop-platinum)

(defface lispm-desktop-label-selected nil
  "Face of a selected desktop icon's name: inverted, as Mac OS 9's was."
  :group 'lispm-desktop-platinum)

(declare-function lispm-desktop-genera-listener-self-insert "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-backspace "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-kill-input "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-abort "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-yank "lispm-desktop-genera" (&optional text))
(declare-function lispm-desktop-genera-listener-complete "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-history-previous "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-history-next "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-insert-canvas "lispm-desktop-genera"
                  (image width height &optional cursor-xy native))
(defvar lispm-desktop-genera--welcome-cursor-xy)

(defun lispm-desktop-self-insert ()
  "Type into `Dynamic Lisp Listener 1' when the desktop has no icons."
  (interactive)
  (when (and (null (lispm-desktop-icon-side))
             (fboundp 'lispm-desktop-genera-listener-self-insert))
    (call-interactively #'lispm-desktop-genera-listener-self-insert)))

(defun lispm-desktop-backspace ()
  "Delete a character in `Dynamic Lisp Listener 1' when the desktop has no icons."
  (interactive)
  (when (and (null (lispm-desktop-icon-side))
             (fboundp 'lispm-desktop-genera-listener-backspace))
    (call-interactively #'lispm-desktop-genera-listener-backspace)))

(defun lispm-desktop-kill-input ()
  "Clear the input line in `Dynamic Lisp Listener 1' when the desktop has no icons."
  (interactive)
  (when (and (null (lispm-desktop-icon-side))
             (fboundp 'lispm-desktop-genera-listener-kill-input))
    (call-interactively #'lispm-desktop-genera-listener-kill-input)))

(defun lispm-desktop-yank (&optional text)
  "Yank TEXT (or the top of the kill ring) into `Dynamic Lisp Listener 1'."
  (interactive)
  (when (and (null (lispm-desktop-icon-side))
             (fboundp 'lispm-desktop-genera-listener-yank))
    (lispm-desktop-genera-listener-yank text)))

(defun lispm-desktop-tab ()
  "Select the next desktop icon, or complete in `Dynamic Lisp Listener 1'."
  (interactive)
  (if (lispm-desktop-icon-side)
      (lispm-desktop-select-next)
    (when (fboundp 'lispm-desktop-genera-listener-complete)
      (call-interactively #'lispm-desktop-genera-listener-complete))))

(defvar lispm-desktop-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (keymap-set map "<remap> <self-insert-command>" #'lispm-desktop-self-insert)
    (keymap-set map "<remap> <scroll-up-command>" #'lispm-desktop-scroll-up)
    (keymap-set map "<remap> <scroll-down-command>" #'lispm-desktop-scroll-down)
    (keymap-set map "<remap> <mwheel-scroll>" #'lispm-desktop-mouse-scroll)
    (keymap-set map "<remap> <pixel-scroll-precision>" #'lispm-desktop-mouse-scroll)
    (cl-loop for ch from 32 to 126 do
             (define-key map (vector ch) #'lispm-desktop-self-insert))
    (keymap-set map "DEL" #'lispm-desktop-backspace)
    (keymap-set map "<backspace>" #'lispm-desktop-backspace)
    (keymap-set map "C-u" #'lispm-desktop-kill-input)
    (keymap-set map "C-k" #'lispm-desktop-kill-input)
    (keymap-set map "C-y" #'lispm-desktop-yank)
    (keymap-set map "M-v" #'lispm-desktop-yank)
    (keymap-set map "s-v" #'lispm-desktop-yank)
    (keymap-set map "M-p" #'lispm-desktop-select-previous)
    (keymap-set map "M-n" #'lispm-desktop-select-next)
    (keymap-set map "<down-mouse-1>" #'lispm-desktop-mouse-select)
    (keymap-set map "<mouse-1>" #'ignore)
    (keymap-set map "<double-down-mouse-1>" #'ignore)
    (keymap-set map "<double-mouse-1>" #'lispm-desktop-mouse-open)
    (keymap-set map "<drag-mouse-1>" #'ignore)
    (keymap-set map "<down-mouse-3>" #'lispm-desktop-context-menu)
    (keymap-set map "<mouse-3>" #'ignore)
    (keymap-set map "<down>" #'lispm-desktop-select-next)
    (keymap-set map "<right>" #'lispm-desktop-select-next)
    (keymap-set map "C-n" #'lispm-desktop-select-next)
    (keymap-set map "C-f" #'lispm-desktop-select-next)
    (keymap-set map "TAB" #'lispm-desktop-tab)
    (keymap-set map "<tab>" #'lispm-desktop-tab)
    (keymap-set map "<up>" #'lispm-desktop-select-previous)
    (keymap-set map "<left>" #'lispm-desktop-select-previous)
    (keymap-set map "C-p" #'lispm-desktop-select-previous)
    (keymap-set map "C-b" #'lispm-desktop-select-previous)
    (keymap-set map "<backtab>" #'lispm-desktop-select-previous)
    (keymap-set map "RET" #'lispm-desktop-open)
    (keymap-set map "<return>" #'lispm-desktop-open)
    (keymap-set map "M-o" #'lispm-desktop-open)
    (keymap-set map "M-<down>" #'lispm-desktop-open)
    (keymap-set map "<escape>" #'lispm-desktop-deselect)
    (keymap-set map "C-g" #'lispm-desktop-deselect)
    (keymap-set map "M-DEL" #'lispm-desktop-remove-from-desktop)
    (keymap-set map "M-<backspace>" #'lispm-desktop-remove-from-desktop)
    ;; The icon selected moves with Meta added to the keys moving the
    ;; selection, as dragging it would.
    (keymap-set map "C-M-f" #'lispm-desktop-move-icon-right)
    (keymap-set map "C-M-b" #'lispm-desktop-move-icon-left)
    (keymap-set map "C-M-n" #'lispm-desktop-move-icon-down)
    (keymap-set map "C-M-p" #'lispm-desktop-move-icon-up)
    map)
  "Keymap of the desktop.")

(require 'lispm-desktop-surface-render "surface/lispm-desktop-surface-render")

(require 'lispm-desktop-surface-interaction "surface/lispm-desktop-surface-interaction")

;;;; Aliases

(defun lispm-desktop-alias-possible-p (app)
  "Return non-nil when an alias of APP, a key of `lispm-desktop-apps', can
be made on the desktop: APP is one an alias can stand for, see
`lispm-desktop--alias-app-p', and neither an alias of it nor an icon of
the desktop's own standing for it, as Emacs's, is there yet."
  (and (lispm-desktop--alias-app-p app)
       (not (memq app lispm-desktop-aliases))
       (not (assq app lispm-desktop-items))))

(defun lispm-desktop--read-app (prompt)
  "Read with PROMPT the name of an application an alias can be made of;
return its key."
  (let ((names (seq-keep (pcase-lambda (`(,app . ,_))
                           (when (lispm-desktop-alias-possible-p app)
                             (cons (lispm-desktop-apps-name app) app)))
                         lispm-desktop-apps)))
    (unless names
      (user-error (lispm-desktop-tr "Every application is on the desktop already")))
    (cdr (assoc (completing-read prompt names nil t) names))))

(defun lispm-desktop-make-alias (app)
  "Make an alias of the application APP on the desktop, as Mac OS 9's Make
Alias did, and select it.  It opens APP as APP's own icon would, and
stands in the column's first free cell; it is there at every later
start, see `lispm-desktop-aliases'."
  (interactive (list (lispm-desktop--read-app (lispm-desktop-tr "Make an alias of: "))))
  (let ((name (or (lispm-desktop-apps-name app) (symbol-name app))))
    (unless (lispm-desktop-alias-possible-p app)
      (user-error (if (lispm-desktop--alias-app-p app)
                      (lispm-desktop-tr "“%s” is already on the desktop")
                    (lispm-desktop-tr "“%s” cannot have an alias on the desktop"))
                  name))
    (customize-save-variable 'lispm-desktop-aliases (append lispm-desktop-aliases (list app)))
    (lispm-desktop--select app)
    (message (lispm-desktop-tr "An alias of “%s” is on the desktop") name)))

(defun lispm-desktop-remove-alias (app)
  "Take the alias of the application APP off the desktop, and forget where
it stood; APP itself stays."
  (when (memq app lispm-desktop-aliases)
    (customize-save-variable 'lispm-desktop-aliases (remq app lispm-desktop-aliases))
    (when (assq app lispm-desktop-icon-places)
      (customize-save-variable 'lispm-desktop-icon-places
                               (assq-delete-all app (copy-alist lispm-desktop-icon-places))))
    (when-let* ((buffer (get-buffer lispm-desktop-buffer-name)))
      (with-current-buffer buffer
        (when (eq lispm-desktop--selected app)
          (setq lispm-desktop--selected nil)))
      (lispm-desktop--render))))

(defun lispm-desktop-remove-from-desktop ()
  "Take the alias selected off the desktop, as Command-Delete threw an
alias away in Mac OS 9; its application stays.  The desktop's own icons
stay where they are."
  (interactive)
  (let* ((key (or (buffer-local-value 'lispm-desktop--selected (lispm-desktop-buffer))
                  (user-error (lispm-desktop-tr "No icon is selected"))))
         (spec (lispm-desktop--item key)))
    (unless (plist-get spec :alias)
      (user-error (lispm-desktop-tr "“%s” cannot be taken off the desktop") (lispm-desktop--item-label spec)))
    (lispm-desktop-remove-alias key)))

;;;; Painting

(defvar-local lispm-desktop--background nil
  "Face remapping cookies colouring a desktop buffer.")

(defvar-local lispm-desktop--drawn-coach-mark nil
  "The coach mark drawn on the desktop the last time it was rendered.")

(declare-function lispm-desktop-genera--native-root-p "lispm-desktop-genera" (&optional window))
(declare-function lispm-desktop-genera--welcome-colors "lispm-desktop-genera" ())

(defun lispm-desktop--paint-buffer (buffer)
  "Colour BUFFER as the desktop, its fringes included."
  (with-current-buffer buffer
    (mapc #'face-remap-remove-relative lispm-desktop--background)
    (if (and (equal (buffer-name buffer) lispm-desktop-buffer-name)
             (fboundp 'lispm-desktop-genera--native-root-p)
             (lispm-desktop-genera--native-root-p))
        (pcase-let ((`(,bg ,fg . ,_) (lispm-desktop-genera--welcome-colors)))
          (setq lispm-desktop--background
                (list (face-remap-add-relative 'default :background bg :foreground fg)
                      (face-remap-add-relative 'fringe :background fg))))
      (setq lispm-desktop--background
            (list (face-remap-add-relative 'default :background (lispm-desktop--color))
                  (face-remap-add-relative 'fringe :background (lispm-desktop--color)))))))

(defun lispm-desktop--paint ()
  "Colour the desktop, its background and its names from the palette."
  (when lispm-ui-current-palette
    (let ((content (lispm-ui-color :content))
          (text (lispm-ui-color :text)))
      (set-face-attribute 'lispm-desktop-label nil
                          :inherit 'lispm-ui-list :background content :foreground text)
      (set-face-attribute 'lispm-desktop-label-selected nil
                          :inherit 'lispm-ui-list :background text :foreground content)
      (dolist (name (list lispm-desktop-buffer-name lispm-desktop-empty-buffer-name))
        (when-let* ((buffer (get-buffer name)))
          (lispm-desktop--paint-buffer buffer)))
      (when-let* ((buffer (get-buffer lispm-desktop-buffer-name)))
        (with-current-buffer buffer
          (setq-local mode-line-format (lispm-desktop-mode-line-format))
          (force-mode-line-update t))
        (lispm-desktop--render)))))

(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)

(cl-defgeneric lispm-desktop-mode-line-format ()
  "Return the `mode-line-format' of the root desktop buffer, or nil,
configured by `:mode-line' in `lispm-ui-look-define'."
  (lispm-desktop-look-property :mode-line))

(defun lispm-desktop--bare ()
  "Strip the current buffer's windows to the desktop: no title bar, no
bottom edge, no cursor, fringes or line numbers, and its one line never
wrapped, which would hold a column for the wrapping mark.  Visual line
mode is turned off first: turned off, it restores the lines it found."
  (visual-line-mode -1)
  (setq-local mode-line-format (lispm-desktop-mode-line-format)
              header-line-format nil
              tab-line-format nil
              cursor-type nil
              truncate-lines t
              auto-hscroll-mode nil
              scroll-margin 0
              scroll-conservatively 101
              auto-window-vscroll nil
              line-spacing 0
              ;; Fringes on both sides, however thin, keep Emacs from holding
              ;; the last column of the text area for its truncation mark,
              ;; which a picture as wide as the window would stop short of.
              left-fringe-width 1
              right-fringe-width 1
              show-trailing-whitespace nil
              evil-emacs-state-cursor '(nil)
              evil-normal-state-cursor '(nil))
  (when (fboundp 'display-line-numbers-mode)
    (display-line-numbers-mode -1)))

(declare-function mwheel-scroll "mwheel" (event &optional arg))
(declare-function pixel-scroll-precision "pixel-scroll" (event))

(defun lispm-desktop--scrollable-p (window)
  "Return non-nil when the desktop buffer in WINDOW overflows and may scroll.
SVG surfaces (`lispm-desktop--image' non-nil) never scroll; native text
surfaces scroll only when their content exceeds WINDOW's body height."
  (and (null lispm-desktop--image)
       (window-live-p window)
       (eq (window-buffer window) (current-buffer))
       (if (display-graphic-p (window-frame window))
           (> (cdr (window-text-pixel-size window (point-min) (point-max)))
              (window-body-height window t))
         (> (count-lines (point-min) (point-max))
            (window-body-height window)))))

(defun lispm-desktop-scroll-up (&optional arg)
  "Scroll the desktop up by ARG only when its content overflows the window."
  (interactive "^P")
  (when (lispm-desktop--scrollable-p (selected-window))
    (scroll-up-command arg)))

(defun lispm-desktop-scroll-down (&optional arg)
  "Scroll the desktop down by ARG only when its content overflows the window."
  (interactive "^P")
  (when (lispm-desktop--scrollable-p (selected-window))
    (scroll-down-command arg)))

(defun lispm-desktop-mouse-scroll (event)
  "Handle mouse-wheel EVENT on the desktop only when content overflows."
  (interactive "e")
  (let* ((posn (event-start event))
         (win (or (and posn (windowp (posn-window posn)) (posn-window posn))
                  (selected-window))))
    (when (and (window-live-p win)
               (with-current-buffer (window-buffer win)
                 (lispm-desktop--scrollable-p win)))
      (if (bound-and-true-p pixel-scroll-precision-mode)
          (pixel-scroll-precision event)
        (mwheel-scroll event)))))

(defun lispm-desktop--scroll-guard (window start)
  "Keep desktop buffers anchored at `(point-min)' whenever they do not overflow."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer))
             (not (lispm-desktop--scrollable-p window)))
    (unless (eql start (point-min))
      (set-window-start window (point-min) t))
    (unless (zerop (window-vscroll window t))
      (set-window-vscroll window 0 t))))

(define-derived-mode lispm-desktop-mode special-mode "Desktop"
  "Major mode of the desktop, the place behind every window.
\\{lispm-desktop-mode-map}"
  (lispm-desktop--bare)
  (setq-local revert-buffer-function (lambda (&rest _) (lispm-desktop--render))
              lispm-desktop-paste-function #'lispm-desktop-yank
              lispm-desktop-context-menu-function #'lispm-desktop--keyboard-menu)
  (add-hook 'window-scroll-functions #'lispm-desktop--scroll-guard nil t)
  (add-hook 'window-size-change-functions #'lispm-desktop--on-window-change nil t)
  (add-hook 'window-buffer-change-functions #'lispm-desktop--on-window-change nil t)
  (add-hook 'lispm-desktop-tty-images-ready-hook #'lispm-desktop--render))

(defvar-keymap lispm-desktop-empty-mode-map
  :doc "Keymap of the desktop's background: nothing to click."
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'ignore
  "q" #'ignore)

(define-derived-mode lispm-desktop-empty-mode special-mode "Desktop"
  "Major mode of the desktop's colour without its icons, the background of
a workspace whose main area holds nothing else."
  (lispm-desktop--bare))

(defun lispm-desktop-buffer ()
  "Return the desktop's buffer, made when missing."
  (or (get-buffer lispm-desktop-buffer-name)
      (with-current-buffer (get-buffer-create lispm-desktop-buffer-name)
        (lispm-desktop-mode)
        (setq lispm-desktop--background nil)
        (lispm-desktop--paint)
        (current-buffer))))

(defun lispm-desktop-empty-buffer ()
  "Return the desktop's background buffer, made when missing."
  (or (get-buffer lispm-desktop-empty-buffer-name)
      (with-current-buffer (get-buffer-create lispm-desktop-empty-buffer-name)
        (lispm-desktop-empty-mode)
        (when lispm-ui-current-palette
          (lispm-desktop--paint-buffer (current-buffer)))
        (current-buffer))))

;;;; The desktop's workspace

(defun lispm-desktop-show-in-new-tab (buffer)
  "Show BUFFER in the window of a workspace being made, in place; return nil.
This is how a `tab-bar-new-tab-choice' shows a new workspace's first
buffer.  A buffer returned to tab-bar instead is shown by
`switch-to-buffer', which obeys `display-buffer-alist' while the old
workspace's window is still the one selected: from a session's window,
an agent's or a terminal's, the buffer would be put beside the session,
and the session carried into the new workspace; from the desktop, a
document would be sent to the editor."
  (let ((window (selected-window)))
    (set-window-dedicated-p window nil)
    (set-window-buffer window buffer)
    (set-window-start window 1))
  nil)

(defun lispm-desktop--new-tab-empty ()
  "Show the desktop's colour in a workspace being made; return nil.
A `tab-bar-new-tab-choice', see `lispm-desktop-show-in-new-tab'."
  (lispm-desktop-show-in-new-tab (lispm-desktop-empty-buffer)))

(defun lispm-desktop--new-tab-desktop ()
  "Show the desktop in its workspace being made; return nil.
A `tab-bar-new-tab-choice', see `lispm-desktop-show-in-new-tab'."
  (lispm-desktop-show-in-new-tab (lispm-desktop-buffer)))

(defun lispm-desktop--tab-p (&optional frame)
  "Return non-nil when FRAME, by default the selected one, is in the
desktop's workspace."
  (equal (alist-get 'name (tab-bar--current-tab nil frame)) lispm-desktop-tab-name))

(defvar lispm-desktop-empty-function nil
  "Function filling WINDOW, its one argument, of a workspace whose main area
holds nothing; it returns nil to leave WINDOW to the desktop's colour.
The editor shows Emacs's own startup screen there.")

(defun lispm-desktop-show (&optional window)
  "Show the desktop in WINDOW, by default the selected window.
In the desktop's workspace it shows with its icons; in any other, where
the main area holds nothing else, what `lispm-desktop-empty-function' shows,
or the desktop's bare colour."
  (let ((window (or window (selected-window))))
    (set-window-dedicated-p window nil)
    (cond ((lispm-desktop--tab-p (window-frame window))
           (set-window-buffer window (lispm-desktop-buffer))
           (lispm-desktop--render window))
          ((and lispm-desktop-empty-function (funcall lispm-desktop-empty-function window)))
          (t (set-window-buffer window (lispm-desktop-empty-buffer))))))

(defun lispm-desktop-p (&optional window)
  "Return non-nil when WINDOW, by default the selected one, shows the desktop."
  (member (buffer-name (window-buffer window))
          (list lispm-desktop-buffer-name lispm-desktop-empty-buffer-name)))

(defun lispm-desktop--select-tab (&optional frame)
  "Select the desktop's workspace in FRAME, made when missing: the desktop
alone, filling the frame."
  (with-selected-frame (or frame (selected-frame))
    (let ((already (lispm-desktop--tab-p)))
      (if-let* ((index (tab-bar--tab-index-by-name lispm-desktop-tab-name)))
          (unless already
            (tab-bar-select-tab (1+ index)))
        (let ((tab-bar-new-tab-choice #'lispm-desktop--new-tab-desktop))
          (tab-bar-new-tab))
        (tab-bar-rename-tab lispm-desktop-tab-name))
      (let ((window (car (lispm-desktop-main-area--windows))))
        (when (or (not already)
                  (cdr (window-list nil 'no-mini))
                  (not (eq (window-buffer window) (get-buffer lispm-desktop-buffer-name)))
                  (zerop (buffer-size (window-buffer window))))
          (when (or (cdr (window-list nil 'no-mini)) (not (lispm-desktop-p window)))
            (let ((ignore-window-parameters t))
              (delete-other-windows window)))
          (lispm-desktop-show window))))))

(defvar lispm-desktop-activate-hook nil
  "Hook run when the desktop comes in front, as windows left over it show.")

(defun lispm-desktop-activate ()
  "Bring the desktop in front: its workspace, the floating editor left over it."
  (interactive)
  (let ((screen (lispm-desktop-apps-screen)))
    (unless (eq (selected-frame) screen)
      (if (or (not (framep screen)) (frame-visible-p screen))
          (select-frame-set-input-focus screen)
        (select-frame screen 'norecord)))
    (lispm-desktop--select-tab screen))
  (lispm-desktop-apps-set-frontmost 'desktop)
  (run-hooks 'lispm-desktop-activate-hook))

(defun lispm-desktop--on-new-workspace (&rest _)
  "Show the desktop's colour in a new workspace that opened onto *scratch*."
  (let ((window (selected-window)))
    (when (and (equal (buffer-name (window-buffer window)) "*scratch*")
               (not (window-parameter window 'window-side)))
      (lispm-desktop-show window))))

;;;; The desktop's menus

(defun lispm-desktop--file-items ()
  "Return the items of the desktop's File menu.  Open, Close Window, Make
Alias on Desktop and Move to Trash act on the Finder window when it had
the keyboard last, else on the desktop, where an alias selected is
removed in place of being moved to the Trash."
  (let* ((finder (and (fboundp 'lispm-desktop-finder-shown-p) (lispm-desktop-finder-shown-p)))
         (in-finder (and finder (bound-and-true-p lispm-desktop-finder--had-focus)))
         (selected (buffer-local-value 'lispm-desktop--selected (lispm-desktop-buffer)))
         (alias (and selected (not in-finder) (plist-get (lispm-desktop--item selected) :alias))))
    `((:label ,(lispm-desktop-tr "New Folder…") :action lispm-desktop-finder-new-folder
              :enabled ,(and finder (lispm-desktop-finder-real-p) t))
      (:label ,(lispm-desktop-tr "Open") :action ,(if in-finder 'lispm-desktop-finder-open 'lispm-desktop-open)
              :enabled ,(if in-finder (lispm-desktop-finder-can-open-p) (and selected t)))
      (:label ,(lispm-desktop-tr "Close Window") :action lispm-desktop-finder-close :enabled ,(and finder t))
      separator
      (:label ,(lispm-desktop-tr "Make Alias on Desktop") :action lispm-desktop-finder-make-alias :key "M-m"
              :enabled ,(and in-finder (lispm-desktop-finder-alias-p)))
      ,(if alias
           `(:label ,(lispm-desktop-tr "Remove from Desktop") :action lispm-desktop-remove-from-desktop
                    :key "M-DEL")
         `(:label ,(if in-finder (lispm-desktop-finder-trash-label) (lispm-desktop-tr "Move to Trash"))
                  :action lispm-desktop-finder-move-to-trash :key "M-DEL"
                  :enabled ,(and in-finder (lispm-desktop-finder-trash-p))))
      separator
      ,@(mapcar (lambda (item)
                  (list :label (lispm-desktop--item-label (cdr item))
                        :action (plist-get (cdr item) :command)))
                (lispm-desktop--items)))))

(defun lispm-desktop--special-items ()
  "Return the items of the desktop's Special menu, Mac OS 9's last ones,
and last, where its Logout was, LispM started in Focus Mode, its
terminal, from then on, where LispM Agent has it; Focus Mode now is in
the Application menu."
  `(,@(when (fboundp 'restart-emacs)
        `((:label ,(lispm-desktop-tr "Restart") :action restart-emacs)))
    (:label ,(lispm-desktop-tr "Shut Down") :action save-buffers-kill-emacs)
    ,@(when (lispm-desktop-lispm-terminal-available-p)
        `(separator
          (:label ,(lispm-desktop-tr "Start in Focus Mode…") :action lispm-desktop-start-as-terminal)))))

(defun lispm-desktop--view-items ()
  "Return the items of the desktop's View menu."
  (lispm-desktop--arrange-items))

(defvar lispm-desktop-help-items-function nil
  "Function returning the items of the desktop's Help menu, as
`lispm-ui-menu' takes them, or nil for no Help menu.")

(defun lispm-desktop--help-items ()
  "Return the items of the desktop's Help menu."
  (funcall lispm-desktop-help-items-function))

(defun lispm-desktop-menus ()
  "Return the desktop's menus, for the menu bar while it is in front: as
the Finder's, File, View, Go and Special, and Help last, when there is
help to give, see `lispm-desktop-help-items-function'."
  `((lispm-desktop-menu-file ,(lispm-desktop-tr "File") lispm-desktop--file-items)
    (lispm-desktop-menu-view ,(lispm-desktop-tr "View") lispm-desktop--view-items)
    (lispm-desktop-menu-go ,(lispm-desktop-tr "Go") lispm-desktop-finder--go-items)
    (lispm-desktop-menu-special ,(lispm-desktop-tr "Special") lispm-desktop--special-items)
    ,@(when lispm-desktop-help-items-function
        `((lispm-desktop-menu-help ,(lispm-desktop-tr "Help") lispm-desktop--help-items)))))

(defun lispm-desktop--scroll-bar (buffer)
  "Say no scroll bar for BUFFER, the desktop or its empty window.
This is one of `lispm-desktop-platinum-scroll-bar-functions'."
  (let ((mode (buffer-local-value 'major-mode buffer)))
    (and (or (provided-mode-derived-p mode 'lispm-desktop-mode)
             (provided-mode-derived-p mode 'lispm-desktop-empty-mode))
         'no)))

(defun lispm-desktop--coach-mark-changed (mark)
  "Redraw the desktop only when the coach mark changed or was present."
  (let ((buf (get-buffer lispm-desktop-buffer-name)))
    (when (or mark (and buf (buffer-local-value 'lispm-desktop--drawn-coach-mark buf)))
      (lispm-desktop--render))))

(defun lispm-desktop-setup-desktop ()
  "Put the desktop behind every window, and start Emacs on it.
Its settings take effect when changed however they are, a `setq' in
personal.el included, its icons' names follow a change of language, and
the Trash is looked at every few seconds."
  (setq initial-buffer-choice #'lispm-desktop-empty-buffer
        tab-bar-new-tab-choice #'lispm-desktop--new-tab-empty)
  (dolist (setting '(lispm-desktop-color lispm-desktop-picture lispm-desktop-picture-position
                     lispm-desktop-icon-places lispm-desktop-aliases))
    (add-variable-watcher setting #'lispm-desktop--setting-changed))
  (lispm-desktop-check-trash)
  (unless lispm-desktop--trash-timer
    (setq lispm-desktop--trash-timer (run-with-timer 5 5 #'lispm-desktop--trash-tick)))
  (add-hook 'tab-bar-tab-post-open-functions #'lispm-desktop--on-new-workspace)
  ;; Windows' outlines are drawn over the desktop's colour, and closing
  ;; the main area's last window uncovers the desktop.
  (setq lispm-desktop-platinum-desktop-color-function #'lispm-desktop--color
        lispm-desktop-platinum-last-window-function #'lispm-desktop-show)
  (add-hook 'lispm-desktop-platinum-scroll-bar-functions #'lispm-desktop--scroll-bar)
  (add-hook 'enable-theme-functions (lambda (&rest _) (lispm-desktop--paint)) 90)
  ;; The icons' names are drawn in the language LispM speaks, and their
  ;; layout follows the look.
  (add-hook 'lispm-desktop-language-changed-hook #'lispm-desktop--paint)
  (add-hook 'lispm-desktop-look-changed-hook #'lispm-desktop--paint)
  (add-hook 'lispm-desktop-platinum-coach-mark-functions #'lispm-desktop--coach-mark-changed)
  (add-hook 'window-setup-hook #'lispm-desktop-activate 95))

(provide 'lispm-desktop-surface)
;;; lispm-desktop-surface.el ends here
