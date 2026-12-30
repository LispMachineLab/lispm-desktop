;;; lispm-finder.el --- Graphical Finder file manager and file chooser  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
;; Version: 0.3.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: files, convenience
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

;; A graphical file manager and file/folder chooser inspired by Mac OS 9's
;; Finder: a folder's items laid out as large 32x32 icons over their names,
;; with a classic header strip counting the items and available disk space,
;; an enclosing-folder button at the top left, path navigation, keyboard
;; type-select, and context menus.
;;
;; It serves both as an interactive file manager (`lispm-finder',
;; `lispm-finder-open-directory', `lispm-finder-home') and as the modal
;; file and directory chooser (`lispm-finder-choose-file',
;; `lispm-finder-choose-directory', defined in `lispm-finder-choose.el')
;; for `lispm-ui-choose-file-function'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui)
(require 'lispm-finder-i18n)

(declare-function image-size "image.c" (spec &optional pixels frame))
(declare-function w32-shell-execute "w32fns.c" (operation document &optional parameters show-flag))
(declare-function lispm-finder--choose-header "lispm-finder-choose" ())
(declare-function lispm-finder--directory-only-p "lispm-finder-choose" ())
(declare-function lispm-finder-choose-open-or-confirm "lispm-finder-choose" (&optional double-click))
(declare-function lispm-finder-choose-cancel "lispm-finder-choose" ())

(defgroup lispm-finder nil
  "Graphical Finder file manager and file chooser."
  :group 'files)

(defconst lispm-finder-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory LispM Finder is loaded from.")

(defconst lispm-finder-icon-directory
  (let ((local (expand-file-name "icons/" lispm-finder-directory)))
    (if (file-directory-p local)
        local
      (expand-file-name "icons/" lispm-ui-directory)))
  "Directory of LispM Finder's SVG icons.")

(defun lispm-finder-icon-file (name)
  "Return the SVG file for icon NAME in `lispm-finder-icon-directory', or nil."
  (when (or (stringp name) (symbolp name))
    (let ((file (expand-file-name (format "%s.svg" name) lispm-finder-icon-directory)))
      (and (file-readable-p file) file))))

(add-hook 'lispm-ui-icon-functions #'lispm-finder-icon-file 90)

(defconst lispm-finder-buffer-name " *Finder*"
  "Name of the Finder window's buffer.")

(defconst lispm-finder-choose-buffer-name " *Finder Choose*"
  "Name of the modal Finder chooser buffer.")

(defconst lispm-finder-cell-width 100
  "Width in pixels of an item's cell in the window: its icon and its name.")

(defconst lispm-finder-icon-size 32
  "Side in pixels of an item's icon.")

(defvar lispm-finder--had-focus nil
  "Non-nil while the Finder window was the last focused window.")

(defvar-local lispm-finder--directory nil
  "The folder the window shows.")

(defvar-local lispm-finder--back nil
  "Folders shown before this one, the last first.")

(defvar-local lispm-finder--forward nil
  "Folders gone back from, the nearest first.")

(defvar-local lispm-finder--items nil
  "The folder's items in the order shown: (NAME . FOLDER-P) for a
directory on disk, (NAME ICON APP) for a folder of
`lispm-finder-folders'.")

(defvar-local lispm-finder--selected nil
  "Name of the primary selected item, or nil.")

(defvar-local lispm-finder--selected-app nil
  "Key of the application the selected item is, or nil.
A folder of `lispm-finder-folders' names its items in the language
LispM speaks, so an item is found again by the application it is,
see `lispm-finder--read-again'.")

(defvar-local lispm-finder--columns 1
  "Items a row of the window holds, as last drawn.")

(defvar-local lispm-finder--typed nil
  "(TEXT . TIME): the letters typed to select an item, and when.")

(defvar-local lispm-finder--choosing nil
  "Non-nil in a Finder buffer acting as a modal file or folder chooser.")

(defvar-local lispm-finder--predicate nil
  "Predicate filtering files shown in chooser mode, or nil for all.")

(defvar-local lispm-finder--choose-title nil
  "Title of the modal chooser window.")

(defvar-local lispm-finder--choose-result nil
  "Result chosen in modal chooser mode: a path string or `cancel'.")

(defvar-local lispm-finder--state-signal nil
  "Reactive `lispm-ui-signal' holding `(DIRECTORY ITEMS SELECTED)' for this buffer.")

(defvar-local lispm-finder--icon-names nil
  "Hash table caching resolved icon names by `(DIRECTORY . ITEM)'.")

(defvar-local lispm-finder--rendered-key nil
  "Signature of the last rendered state in this Finder buffer.")

;;;; Host integration hooks and callbacks

(defvar lispm-finder-show-function nil
  "Function called with (BUFFER DIRECTORY) to present the Finder window.
When nil, `pop-to-buffer' displays BUFFER.")

(defvar lispm-finder-close-function nil
  "Function called with no arguments to close the Finder window.
When nil, the window showing `lispm-finder-buffer-name' is deleted or buried.")

(defvar lispm-finder-shown-function nil
  "Function called with no arguments returning non-nil when Finder is open.
When nil, checks whether `lispm-finder-buffer-name' has a live window.")

(defvar lispm-finder-open-file-function nil
  "Function called with FILE to open a regular file from Finder.
When nil, `find-file' is used.")

(defvar lispm-finder-bundle-p-function nil
  "Function called with PATH returning non-nil for opaque application bundles.
When non-nil, opening PATH calls `lispm-finder-open-file-function' instead
of descending into PATH as a regular folder.")

(defvar lispm-finder-bundle-icon-function nil
  "Function called with PATH returning the icon name or file for a bundle.
Used when `lispm-finder-bundle-p-function' returns non-nil for PATH.")

(defvar lispm-finder-open-external-function nil
  "Function called with FILE to open an item in the system's default app.
When nil, `open' on macOS, `xdg-open', or `browse-url-of-file' is used.")

(defvar lispm-finder-modal-show-function nil
  "Function called with (BUFFER TITLE WIDTH HEIGHT) to show the modal chooser.
Must return a cleanup function of no arguments.  When nil,
`lispm-finder--modal-show-default' is used.")

(defvar lispm-finder-drag-to-trash-function nil
  "Function called with (ICON NAME) to drag an item to the Trash.
Returns non-nil when dropped on the Trash.")

(defvar lispm-finder-drag-function nil
  "Host function called with (ICON LABEL EVENT HOVER) to track a press.
Call HOVER with a buffer position in the source window, or nil elsewhere.
Return its folder name at release, `trash', `cancel', `miss', or
`miss-no-trash' on a desktop without a Trash icon.  Return nil on a click.")

(defvar lispm-finder-trash-changed-function nil
  "Function called with no arguments after moving a file to the system Trash.")

(defvar lispm-finder-alias-possible-function nil
  "Function called with APP key returning non-nil if an alias can be made.")

(defvar lispm-finder-make-alias-function nil
  "Function called with APP key to create an alias.")

(defvar lispm-finder-tty-p-function nil
  "Optional function `(FRAME)` returning non-nil when FRAME is a text terminal.")

(defvar lispm-finder-tty-images-p-function nil
  "Function returning non-nil when the text terminal supports inline images.")

(defvar lispm-finder-tty-images-show-function nil
  "Function called with (WINDOW ICONS) to place inline images on a text terminal.")

(defvar lispm-finder-text-items-function nil
  "Optional function `(WINDOW PROPS)` rendering text-terminal items in WINDOW.")

(defvar lispm-finder-render-function nil
  "Optional function rendering the Finder buffer.")

(defvar lispm-finder-press-function nil
  "Optional function `(START PRESSED-P COMMAND)` tracking header button presses.")

(defvar lispm-finder-translate-function nil
  "Optional function `(MESSAGE)` translating virtual folder titles and labels.")

(defvar lispm-finder-frame-xy-function nil
  "Function called with EVENT or buffer position returning (X . Y) in frame pixels.")

(defvar lispm-finder-menu-augment-function nil
  "Function called with (ITEMS WINDOW) to augment context menu items.")

(defvar lispm-finder-rendered-hook nil
  "Hook run in the Finder buffer at the end of `lispm-finder--render'.")

(defvar lispm-finder-extra-item-properties nil
  "Additional text property symbols set to an item's name on rendered items.")

(defvar lispm-finder-extra-target-properties nil
  "Additional text property symbols set on header and footer press targets.")

(defvar lispm-finder--pointer-selection-p nil
  "Non-nil when a pointer gesture must preserve the viewport.")

(defvar lispm-finder-item-map)

(cl-pushnew 'lispm-finder-target lispm-ui-target-properties)

(require 'lispm-finder-items "model/lispm-finder-items")
(require 'lispm-finder-selection "interaction/lispm-finder-selection")

;;;; Drawing

(defvar-keymap lispm-finder-item-map
  :doc "Keymap of an item: a press selects it, a double click opens it."
  "<down-mouse-3>" #'lispm-finder-context-menu
  "<mouse-3>" #'ignore)

(lispm-finder--bind-selection lispm-finder-item-map)
(keymap-set lispm-finder-item-map "<double-mouse-1>" #'lispm-finder-mouse-open)

(require 'lispm-finder-render)

;;;; Going places

(defun lispm-finder--buffer ()
  "Return the current Finder buffer if inside one, else the main Finder buffer."
  (if (or (derived-mode-p 'lispm-finder-mode)
          (local-variable-p 'lispm-finder--directory))
      (current-buffer)
    (if-let* ((choose-buf (get-buffer lispm-finder-choose-buffer-name))
              ((get-buffer-window choose-buf t)))
        choose-buf
      (or (get-buffer lispm-finder-buffer-name)
          (with-current-buffer (get-buffer-create lispm-finder-buffer-name)
            (lispm-finder-mode)
            (current-buffer))))))

(defmacro lispm-finder--in (&rest body)
  "Run BODY in the active Finder buffer."
  (declare (indent 0) (debug t))
  `(with-current-buffer (lispm-finder--buffer) ,@body))

(defun lispm-finder-state-signal ()
  "Return the reactive `lispm-ui-signal' of the Finder buffer.
Its value is `(DIRECTORY ITEMS SELECTED)'."
  (lispm-finder--in
    (unless (lispm-ui-signal-p lispm-finder--state-signal)
      (lispm-finder--sync-state-signal))
    lispm-finder--state-signal))

(defun lispm-finder-real-p ()
  "Return non-nil when the Finder window shows a directory on disk."
  (lispm-finder--in (and lispm-finder--directory (stringp lispm-finder--directory))))

(defun lispm-finder--parent (directory)
  "Return the folder enclosing DIRECTORY, or nil at the top."
  (when (stringp directory)
    (let ((parent (file-name-directory (directory-file-name directory))))
      (unless (or (null parent) (equal parent directory)) parent))))

(defun lispm-finder--path-items (_window)
  "Return the menu of the shown folder's path: the folder and each parent."
  (let ((folders nil)
        (directory (lispm-finder--in lispm-finder--directory)))
    (while directory
      (push directory folders)
      (setq directory (lispm-finder--parent directory)))
    (mapcar (lambda (folder)
              (list :label (lispm-finder--title folder)
                    :action (lambda () (lispm-finder--go folder t))))
            (nreverse folders))))

(defun lispm-finder--call-render (&rest args)
  "Call `lispm-finder-render-function' or `lispm-finder--render' with ARGS."
  (apply (or lispm-finder-render-function #'lispm-finder--render) args))

(defun lispm-finder--go (directory &optional record select selection)
  "Show DIRECTORY with SELECT focused, recording history when RECORD is set.
On refresh retain surviving items from SELECTION."
  (lispm-finder--in
    (let* ((target-dir (if (lispm-finder--folder directory)
                           directory
                         (file-name-as-directory (expand-file-name directory))))
           (items (lispm-finder--read target-dir))
           (valid-select (and select (car (assoc select items)))))
      (when (and record lispm-finder--directory)
        (push lispm-finder--directory lispm-finder--back)
        (setq lispm-finder--forward nil))
      (setq lispm-finder--directory target-dir
            lispm-finder--items items
            lispm-finder--rendered-key nil)
      (lispm-finder--restore-selection valid-select selection)
      (when (hash-table-p lispm-finder--icon-names)
        (clrhash lispm-finder--icon-names))
      (when (stringp lispm-finder--directory)
        (setq default-directory lispm-finder--directory))
      (lispm-finder--sync-state-signal)
      (lispm-finder--call-render))))

(defun lispm-finder-back ()
  "Show the folder shown before this one."
  (interactive)
  (lispm-finder--in
    (when-let* ((previous (pop lispm-finder--back)))
      (push lispm-finder--directory lispm-finder--forward)
      (lispm-finder--go previous))))

(defun lispm-finder-forward ()
  "Show again the folder gone back from."
  (interactive)
  (lispm-finder--in
    (when-let* ((next (pop lispm-finder--forward)))
      (push lispm-finder--directory lispm-finder--back)
      (lispm-finder--go next))))

(defun lispm-finder-up ()
  "Show the enclosing folder, the folder left selected in it."
  (interactive)
  (lispm-finder--in
    (when-let* ((parent (lispm-finder--parent lispm-finder--directory)))
      (lispm-finder--go parent t
                        (unless (and lispm-finder--choosing
                                     (lispm-finder--directory-only-p))
                          (lispm-finder--title lispm-finder--directory))))))

(defun lispm-finder-refresh ()
  "Read the folder again."
  (interactive)
  (lispm-finder--in
    (let ((app lispm-finder--selected-app)
          (sel lispm-finder--selected))
      (lispm-finder--go lispm-finder--directory nil sel lispm-finder--selection)
      (when (and app (not lispm-finder--selected-app))
        (setq lispm-finder--selected-app app)
        (lispm-finder--read-again)
        (lispm-finder--call-render)))))

(defun lispm-finder-folder-changed (key)
  "Read the virtual folder KEY of `lispm-finder-folders' again if shown."
  (when-let* ((buffer (get-buffer lispm-finder-buffer-name))
              ((eq (buffer-local-value 'lispm-finder--directory buffer) key)))
    (with-current-buffer buffer
      (lispm-finder--call-render))))

(defun lispm-finder--edit (file)
  "Open FILE in the editor."
  (if lispm-finder-open-file-function
      (funcall lispm-finder-open-file-function file)
    (find-file file)))

(defun lispm-finder--open-external (file)
  "Open FILE with the system's default application outside Emacs."
  (let ((expanded (expand-file-name file)))
    (cond (lispm-finder-open-external-function
           (funcall lispm-finder-open-external-function expanded))
          ((eq system-type 'darwin)
           (call-process "open" nil 0 nil expanded))
          ((and (eq system-type 'windows-nt) (fboundp 'w32-shell-execute))
           (w32-shell-execute "open" expanded))
          ((executable-find "xdg-open")
           (call-process "xdg-open" nil 0 nil expanded))
          (t
           (browse-url-of-file expanded)))))

(defun lispm-finder-multiple-p ()
  "Return non-nil when Finder has more than one item selected."
  (lispm-finder--in (and (cdr (lispm-finder--selection-names)) t)))

(defun lispm-finder--require-single ()
  "Refuse operations that would silently use just one of several items."
  (when (lispm-finder-multiple-p)
    (user-error "%s" (lispm-finder-tr "Select a single item to open"))))

(defun lispm-finder-open-external ()
  "Open the selected disk item in the system's default application."
  (interactive)
  (let ((target (lispm-finder--in
                  (lispm-finder--require-single)
                  (unless (and (lispm-finder-real-p) lispm-finder--selected)
                    (user-error "%s" (lispm-finder-tr "Select an item first")))
                  (lispm-finder--child-path lispm-finder--selected lispm-finder--directory))))
    (lispm-finder--open-external target)))

(defun lispm-finder-open (&optional external)
  "Open the selected item: a folder in the window, a file in the editor.
With prefix argument EXTERNAL, open a disk item in the system's default app."
  (interactive "P")
  (if (lispm-finder--in lispm-finder--choosing)
      (lispm-finder-choose-open-or-confirm)
    (let ((action nil)
          (ext-path nil)
          (edit-path nil))
      (lispm-finder--in
        (lispm-finder--require-single)
        (when-let* ((name lispm-finder--selected))
          (if (lispm-finder--folder lispm-finder--directory)
              (setq action (nth 2 (assoc name (lispm-finder--folder-items lispm-finder--directory))))
            (let ((path (lispm-finder--child-path name lispm-finder--directory)))
              (cond (external (setq ext-path path))
                    ((and lispm-finder-bundle-p-function
                          (funcall lispm-finder-bundle-p-function path))
                     (setq edit-path path))
                    ((file-directory-p path) (lispm-finder--go path t))
                    (t (setq edit-path path)))))))
      (cond (ext-path (lispm-finder--open-external ext-path))
            (edit-path (lispm-finder--edit edit-path))
            (action (funcall action))))))

(defun lispm-finder--real-only ()
  "Refuse to change the folder shown unless it is a directory on disk."
  (unless (lispm-finder-real-p)
    (user-error (lispm-finder-tr "Nothing can be made or renamed in “%s”")
                (lispm-finder--in (lispm-finder--title lispm-finder--directory)))))

(require 'lispm-finder-names "model/lispm-finder-names")

(declare-function lispm-ui-choose-file-in-minibuffer "lispm-ui-ask" (title file directory predicate))
(declare-function lispm-ui-choose-remember "lispm-ui-file-dialog" (file))

(defun lispm-finder-directory (&optional buffer)
  "Return the directory or virtual folder key shown in BUFFER.
When BUFFER is nil, inspects the active Finder buffer; when BUFFER is a
buffer or buffer name, returns nil if that buffer is not live."
  (let ((buf (if buffer (get-buffer buffer) (lispm-finder--buffer))))
    (when (buffer-live-p buf)
      (buffer-local-value 'lispm-finder--directory buf))))

(defun lispm-finder-new-folder (name)
  "Make a folder called NAME and select it, prompting when NAME is nil."
  (interactive (list nil))
  (lispm-finder--in
    (lispm-finder--real-only)
    (lispm-finder--set-item-name name)))

(defun lispm-finder--trash-action (name)
  "Return the function throwing the item NAME of the folder shown away, or nil."
  (lispm-finder--in
    (cond ((null name) nil)
          ((stringp lispm-finder--directory)
           (let ((file (lispm-finder--child-path name lispm-finder--directory)))
             (lambda ()
               (move-file-to-trash file)
               (when lispm-finder-trash-changed-function
                 (funcall lispm-finder-trash-changed-function))
               (message (lispm-finder-tr "“%s” was moved to the Trash") name)
               t)))
          (t (nth 3 (assoc name (lispm-finder--folder-items lispm-finder--directory)))))))

(defun lispm-finder--app (name)
  "Return the key of the application the item NAME of the folder shown is, or nil."
  (lispm-finder--in
    (and name (lispm-finder--folder lispm-finder--directory)
         (nth 2 (assoc name lispm-finder--items)))))

(defun lispm-finder-alias-p ()
  "Return non-nil when an alias of the item selected can be made on the desktop."
  (when-let* ((app (lispm-finder--app (lispm-finder--in lispm-finder--selected))))
    (and lispm-finder-alias-possible-function
         (funcall lispm-finder-alias-possible-function app))))

(defun lispm-finder-make-alias ()
  "Make an alias of the application selected on the desktop."
  (interactive)
  (let ((name (or (lispm-finder--in lispm-finder--selected)
                  (user-error (lispm-finder-tr "Select an item first")))))
    (let ((app (or (lispm-finder--app name)
                   (user-error (lispm-finder-tr "“%s” cannot have an alias on the desktop") name))))
      (if lispm-finder-make-alias-function
          (funcall lispm-finder-make-alias-function app)
        (user-error (lispm-finder-tr "“%s” cannot have an alias on the desktop") name)))))

(defun lispm-finder-trash-label ()
  "Return what the menu item throwing the selected item away reads."
  (if-let* ((label (plist-get (lispm-finder--folder (lispm-finder--in lispm-finder--directory))
                              :trash)))
      (funcall (or lispm-finder-translate-function #'lispm-finder-tr) label)
    (lispm-finder-tr "Move to Trash")))

(defun lispm-finder-trash-p ()
  "Return non-nil when the item selected can be thrown away."
  (and (lispm-finder--trash-action (lispm-finder--in lispm-finder--selected)) t))

(defun lispm-finder--throw-away (name action)
  "Throw the item NAME away with ACTION; select the item after it."
  (pcase-let ((`(,directory . ,next)
               (lispm-finder--in
                 (let* ((names (mapcar #'car lispm-finder--items))
                        (index (or (seq-position names name) 0)))
                   (cons lispm-finder--directory
                         (or (nth (1+ index) names) (and (> index 0) (nth (1- index) names))))))))
    (condition-case err
        (when (funcall action)
          (lispm-finder--go directory nil next))
      (error
       (lispm-ui-alert 'stop (lispm-finder-tr "“%s” could not be thrown away." name)
                       `((,(lispm-finder-tr "OK") ok default))
                       (error-message-string err))))))

(defun lispm-finder--trash-many (names)
  "Move disk entries in NAMES to the Trash, stopping on the first error."
  (let* ((dir lispm-finder--directory)
         (paths (mapcar (lambda (name) (lispm-finder--child-path name dir)) names))
         (chosen (lispm-finder--name-set names))
         (selection (seq-find (lambda (item) (not (gethash (car item) chosen)))
                              lispm-finder--items))
         (sources (lispm-finder--drop-source-ids names dir))
         (pending paths))
    (unless (and (stringp dir)
                 (if sources
                     (seq-every-p #'cdr sources)
                   (and (= (length names) (length (lispm-finder--in-display-order names)))
                        (seq-every-p #'file-attributes paths))))
      (user-error "%s" (lispm-finder-tr "The selection has changed")))
    (unwind-protect
        (condition-case err
            (while pending
              ;; A prior Trash operation can run handlers or wait for input.
              ;; Do not discard a replacement at the next local path.
              (when (and sources
                         (not (equal (cdar sources) (lispm-finder--drop-id (car pending)))))
                (user-error "%s" (lispm-finder-tr "The selection has changed")))
              (move-file-to-trash (car pending))
              (setq pending (cdr pending)
                    sources (cdr sources)))
          (file-error
           (lispm-ui-alert
            'stop (lispm-finder-tr "“%s” could not be thrown away."
                                   (file-name-nondirectory (car pending)))
            `((,(lispm-finder-tr "OK") ok default))
            (error-message-string err))))
      (lispm-finder--go dir nil (if pending (file-name-nondirectory (car pending))
                                  (car selection)))
      (when (and lispm-finder-trash-changed-function (not (eq pending paths)))
        (funcall lispm-finder-trash-changed-function)))))

(defun lispm-finder-move-to-trash ()
  "Move all selected items to the Trash."
  (interactive)
  (lispm-finder--in
    (let ((names (lispm-finder--selection-names)))
      (cond
       ((cdr names) (lispm-finder--trash-many names))
       (names
        (let ((name (car names)))
          (lispm-finder--throw-away
           name (or (lispm-finder--trash-action name)
                    (user-error (lispm-finder-tr "“%s” cannot be thrown away") name)))))))))

(defun lispm-finder-rename (name)
  "Rename the single selected item to NAME, prompting when NAME is nil."
  (interactive (list nil))
  (lispm-finder--in
    (lispm-finder--real-only)
    (lispm-finder--set-item-name name (lispm-finder--rename-target))))

;;;; Pointer gestures

(require 'lispm-finder-drop "interaction/lispm-finder-drop")

(defun lispm-finder--drag (name)
  "Drag the selection from NAME, returning nil for a plain click."
  (lispm-finder--in
    (lispm-finder--drag-selection name)))

(defun lispm-finder--popup-xy (target)
  "Return (X . Y) in frame pixels for TARGET (an event or buffer position)."
  (if lispm-finder-frame-xy-function
      (funcall lispm-finder-frame-xy-function target)
    (let* ((posn (if (integerp target) (posn-at-point target) (event-start target)))
           (win (or (and posn (posn-window posn)) (selected-window)))
           (edges (window-inside-pixel-edges win))
           (xy (or (and posn (posn-x-y posn)) '(0 . 0))))
      (cons (+ (car edges) (car xy))
            (+ (cadr edges) (cdr xy))))))

(defvar lispm-ui-menu-outside-context-function)

(defun lispm-finder-context-menu (event)
  "Pop up the menu of the item right-clicked by EVENT, or of the folder.
A secondary press elsewhere in the grid closes the old menu before
selecting the new target.  Never recurse or requeue a stale click."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (buffer (window-buffer window))
         (next event))
    (while (and next (window-live-p window) (eq (window-buffer window) buffer))
      (let* ((press next)
             (last-input-event press)
             (lispm-ui-menu-outside-context-function
              (lambda (down)
                (let ((pos (event-start down)))
                  (when (and (eq (posn-window pos) window)
                             (null (posn-area pos))
                             (integerp (posn-point pos)))
                    (setq next down))))))
        (setq next nil)
        (lispm-finder-mouse-select press)
        (lispm-finder--menu (lispm-finder--popup-xy press))))))

(defun lispm-finder--item-position (name &optional label)
  "Return where the item NAME is drawn in the window's buffer: its icon, or
with LABEL its name under it; nil where it is not."
  (or (lispm-finder--grid-position name label)
      (let ((position (point-min))
            (found nil))
        (while (and position (< position (point-max)) (or label (not found)))
          (when (equal (or (get-text-property position 'lispm-finder-item)
                           (seq-some (lambda (prop) (get-text-property position prop))
                                     lispm-finder-extra-item-properties))
                       name)
            (setq found position))
          (let ((next (next-single-property-change position 'lispm-finder-item)))
            (dolist (prop lispm-finder-extra-item-properties)
              (when-let* ((p (next-single-property-change position prop)))
                (setq next (if next (min next p) p))))
            (setq position next)))
        found)))

(defun lispm-finder--keyboard-menu ()
  "Pop up the menu of the item selected, under its name, or of the folder."
  (interactive)
  (lispm-finder--in
    (let* ((label (and lispm-finder--selected
                       (lispm-finder--item-position lispm-finder--selected t)))
           (xy (lispm-finder--popup-xy (or label (window-start)))))
      (lispm-finder--menu
       (if-let* ((posn (and label (posn-at-point label))))
           (cons (car xy) (+ (cdr xy) (cdr (posn-object-width-height posn))))
         xy)))))

(defun lispm-finder--copy-paths ()
  "Copy literal child paths of the selection, one per line."
  (when (and (stringp lispm-finder--directory) lispm-finder--selected)
    (kill-new (mapconcat (lambda (name)
                           (lispm-finder--child-path name lispm-finder--directory))
                         (lispm-finder--selection-names) "\n"))))

(defun lispm-finder--menu-items (names)
  "Build commands for selected NAMES in this buffer."
  (let* ((selected (car names))
         (real (stringp lispm-finder--directory))
         (single (null (cdr names)))
         (file (and selected real single))
         (items
          `((:label ,(lispm-finder-tr "Open") :action lispm-finder-open :key "RET"
                   :enabled ,(and selected single))
            (:label ,(lispm-finder-tr "Open with System")
                    :action lispm-finder-open-external :key "M-O" :enabled ,file)
            separator
            (:label ,(lispm-finder-tr "New Folder…") :action lispm-finder-new-folder :enabled ,real)
            (:label ,(lispm-finder-tr "Rename…") :action lispm-finder-rename :key "F2" :enabled ,file)
            ,@(when lispm-finder-make-alias-function
                `((:label ,(lispm-finder-tr "Make Alias on Desktop")
                          :action lispm-finder-make-alias :key "M-m"
                          :enabled ,(lispm-finder-alias-p))))
            (:label ,(lispm-finder-trash-label) :action lispm-finder-move-to-trash :key "M-DEL"
                    :enabled ,(lispm-finder-trash-p))
            (:label ,(lispm-finder-tr "Copy Path") :enabled ,(and selected real t)
                    :action lispm-finder--copy-paths))))
    (if lispm-finder-menu-augment-function
        (funcall lispm-finder-menu-augment-function items (selected-window))
      items)))

(defun lispm-finder--defer-actions (items)
  "Copy ITEMS so the minibuffer menu returns a choice before running it.
The fallback flattens all submenus, including dynamically supplied ones."
  (mapcar
   (lambda (item)
     (cond
      ((not (consp item)) item)
      ((plist-get item :submenu)
       (let ((sub (plist-get item :submenu)))
         (plist-put (copy-sequence item) :submenu
                    (lispm-finder--defer-actions (if (functionp sub) (funcall sub) sub)))))
      ((plist-get item :action)
       (plist-put (copy-sequence item) :action
                  (lambda () (throw 'lispm-finder-choice item))))
      (t item)))
   items))

(defun lispm-finder--menu (xy)
  "Pop up the current selection's menu at XY, checking its target on dispatch."
  (let* ((buffer (lispm-finder--buffer))
         (directory (buffer-local-value 'lispm-finder--directory buffer))
         (names (with-current-buffer buffer (lispm-finder--selection-names)))
         (items (with-current-buffer buffer (lispm-finder--menu-items names)))
         (ids (with-current-buffer buffer
                (lispm-finder--drop-source-ids names directory)))
         (choice (if (lispm-ui-popup-available-p)
                     (lispm-ui-menu-choose items (car xy) (cdr xy))
                   (catch 'lispm-finder-choice
                     (lispm-ui-menu (lispm-finder--defer-actions items) (car xy) (cdr xy))
                     nil))))
    ;; Completion and popups can run timers, change focus or outlive Finder.
    (when choice
      (unless (and (buffer-live-p buffer)
                   (eq (window-buffer (selected-window)) buffer)
                   (with-current-buffer buffer
                     (and (equal directory lispm-finder--directory)
                          (equal names (lispm-finder--selection-names))
                          (equal ids (lispm-finder--drop-source-ids names directory)))))
        (user-error "%s" (lispm-finder-tr "The selection has changed")))
      (with-current-buffer buffer (lispm-ui-menu-run choice)))))

(defun lispm-finder--graphic-binding (command)
  "Return a conditional key binding running COMMAND only on a graphic display."
  `(menu-item "" ,command :filter ,(lambda (cmd) (and (display-graphic-p) cmd))))

(defvar-keymap lispm-finder-mode-map
  :doc "Keymap of the Finder window."
  :parent (make-sparse-keymap)
  "<down-mouse-3>" #'lispm-finder-context-menu
  "<mouse-3>" #'ignore
  "<right>" #'lispm-finder-select-right
  "<left>" #'lispm-finder-select-left
  "<down>" #'lispm-finder-select-down
  "<up>" #'lispm-finder-select-up
  "S-<right>" #'lispm-finder-extend
  "S-<left>" #'lispm-finder-extend
  "S-<down>" #'lispm-finder-extend
  "S-<up>" #'lispm-finder-extend
  "C-a" #'lispm-finder-select-all
  "M-a" #'lispm-finder-select-all
  "s-a" #'lispm-finder-select-all
  "<f2>" #'lispm-finder-rename
  "C-f" #'lispm-finder-select-right
  "C-b" #'lispm-finder-select-left
  "C-n" #'lispm-finder-select-down
  "C-p" #'lispm-finder-select-up
  "TAB" #'lispm-finder-select-right
  "<backtab>" #'lispm-finder-select-left
  "RET" #'lispm-finder-open
  "M-o" #'lispm-finder-open
  "M-O" #'lispm-finder-open-external
  "M-<down>" #'lispm-finder-open
  "M-<up>" #'lispm-finder-up
  "M-<left>" #'lispm-finder-back
  "M-<right>" #'lispm-finder-forward
  "DEL" #'lispm-finder-up
  "M-[" (lispm-finder--graphic-binding #'lispm-finder-back)
  "M-]" (lispm-finder--graphic-binding #'lispm-finder-forward)
  "M-N" #'lispm-finder-new-folder
  "M-m" #'lispm-finder-make-alias
  "M-DEL" #'lispm-finder-move-to-trash
  "M-<backspace>" #'lispm-finder-move-to-trash
  "M-r" #'lispm-finder-refresh
  "M-w" #'lispm-finder-close
  "<menu>" #'lispm-finder--keyboard-menu
  "S-<f10>" #'lispm-finder--keyboard-menu
  "<escape>" #'lispm-finder-deselect
  "C-g" #'lispm-finder-deselect
  "<remap> <self-insert-command>" #'lispm-finder-type-select)

(lispm-finder--bind-selection lispm-finder-mode-map)

(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)

(define-derived-mode lispm-finder-mode special-mode "Finder"
  "Major mode of the Finder window: a folder's items as large icons.
\\{lispm-finder-mode-map}"
  (setq-local header-line-format '(:eval (lispm-finder--header))
              cursor-type nil
              cursor-in-non-selected-windows nil
              evil-emacs-state-cursor '(nil)
              evil-normal-state-cursor '(nil)
              truncate-lines t
              left-fringe-width 0
              right-fringe-width 0
              show-trailing-whitespace nil)
  (when (fboundp 'display-line-numbers-mode)
    (display-line-numbers-mode -1))
  (face-remap-add-relative 'default 'lispm-ui-list)
  (face-remap-add-relative 'header-line '(:box nil :underline nil :overline nil))
  (add-hook 'window-size-change-functions #'lispm-finder--call-render nil t))

;;;; Finder window commands

;;;###autoload
(defun lispm-finder-open-directory (directory)
  "Show DIRECTORY in the Finder window.
DIRECTORY is a directory's name, or a key of `lispm-finder-folders'."
  (interactive (list (read-directory-name (lispm-finder-tr "Folder: ") nil default-directory 'lambda)))
  (let ((buffer (lispm-finder--buffer)))
    (if lispm-finder-show-function
        (funcall lispm-finder-show-function buffer directory)
      (with-current-buffer buffer
        (lispm-finder--go directory (and lispm-finder--directory t)))
      (pop-to-buffer buffer)
      (setq lispm-finder--had-focus t)
      (with-current-buffer buffer
        (lispm-finder--call-render)))))

;;;###autoload
(defalias 'lispm-finder #'lispm-finder-open-directory)

;;;###autoload
(defun lispm-finder-home ()
  "Show the home folder in the Finder window."
  (interactive)
  (lispm-finder-open-directory "~"))

(defun lispm-finder-close ()
  "Close the Finder window."
  (interactive)
  (if (lispm-finder--in lispm-finder--choosing)
      (lispm-finder-choose-cancel)
    (if lispm-finder-close-function
        (funcall lispm-finder-close-function)
      (when-let* ((buffer (get-buffer lispm-finder-buffer-name)))
        (when-let* ((win (get-buffer-window buffer t)))
          (if (> (length (window-list (window-frame win))) 1)
              (delete-window win)
            (quit-window nil win)))
        (kill-buffer buffer)))))

(defun lispm-finder-shown-p ()
  "Return non-nil while the Finder window is open."
  (if lispm-finder-shown-function
      (funcall lispm-finder-shown-function)
    (and (get-buffer lispm-finder-buffer-name)
         (get-buffer-window (get-buffer lispm-finder-buffer-name) t)
         t)))

(defun lispm-finder-had-focus-p ()
  "Return non-nil when the Finder window last held keyboard focus."
  (and lispm-finder--had-focus t))

(defun lispm-finder-set-focus (focused)
  "Record whether the Finder window currently holds focus as FOCUSED."
  (setq lispm-finder--had-focus (and focused t)))

(defun lispm-finder-selected-item (&optional buffer)
  "Return the selected item name in Finder BUFFER (default current buffer)."
  (let ((buf (if buffer (get-buffer buffer) (current-buffer))))
    (when (buffer-live-p buf)
      (buffer-local-value 'lispm-finder--selected buf))))

(defun lispm-finder-selected-app (&optional buffer)
  "Return the selected application key in Finder BUFFER (default current buffer)."
  (let ((buf (if buffer (get-buffer buffer) (current-buffer))))
    (when (buffer-live-p buf)
      (buffer-local-value 'lispm-finder--selected-app buf))))

(defun lispm-finder-choosing-p (&optional buffer)
  "Return non-nil when Finder BUFFER (default current buffer) is a modal chooser."
  (let ((buf (if buffer (get-buffer buffer) (current-buffer))))
    (and (buffer-live-p buf)
         (buffer-local-value 'lispm-finder--choosing buf)
         t)))

(defun lispm-finder-choose-title (&optional buffer)
  "Return the modal chooser title in Finder BUFFER (default current buffer)."
  (let ((buf (if buffer (get-buffer buffer) (current-buffer))))
    (when (buffer-live-p buf)
      (buffer-local-value 'lispm-finder--choose-title buf))))

(defun lispm-finder-can-go-back-p (&optional buffer)
  "Return non-nil when Finder BUFFER (default current buffer) has back history."
  (let ((buf (if buffer (get-buffer buffer) (current-buffer))))
    (and (buffer-live-p buf)
         (buffer-local-value 'lispm-finder--back buf)
         t)))

(defun lispm-finder-can-go-forward-p (&optional buffer)
  "Return non-nil when Finder BUFFER (default current buffer) has forward history."
  (let ((buf (if buffer (get-buffer buffer) (current-buffer))))
    (and (buffer-live-p buf)
         (buffer-local-value 'lispm-finder--forward buf)
         t)))

(defalias 'lispm-finder-child-path #'lispm-finder--child-path)
(defalias 'lispm-finder-path-items #'lispm-finder--path-items)
(defalias 'lispm-finder-keyboard-menu #'lispm-finder--keyboard-menu)

(autoload 'lispm-finder-choose-mode "lispm-finder-choose"
  "Major mode for modal Finder file and directory chooser buffers." t)
(autoload 'lispm-finder-choose-file "lispm-finder-choose"
  "Choose a file or folder using a modal Finder icon-grid window.")
(autoload 'lispm-finder-choose-directory "lispm-finder-choose"
  "Choose a directory using a modal Finder icon-grid window.")
(autoload 'lispm-finder-choose-confirm "lispm-finder-choose"
  "Confirm the selected file or current directory in chooser mode." t)
(autoload 'lispm-finder-choose-open-selected "lispm-finder-choose"
  "Open the selected folder in chooser mode." t)
(autoload 'lispm-finder-choose-open-or-confirm "lispm-finder-choose"
  "Open a selected folder or confirm the selected file in chooser mode." t)
(autoload 'lispm-finder-choose-cancel "lispm-finder-choose"
  "Cancel the active modal Finder chooser." t)
(autoload 'lispm-finder-choose-path-menu "lispm-finder-choose"
  "Show the enclosing path menu in chooser mode." t)
(autoload 'lispm-finder-choose-go-home "lispm-finder-choose"
  "Navigate to the user's home directory in chooser mode." t)
(autoload 'lispm-finder-choose-header "lispm-finder-choose"
  "Return the header-line string for modal Finder chooser mode.")
(autoload 'lispm-finder-choose-footer "lispm-finder-choose"
  "Return the mode-line footer string for modal Finder chooser mode.")
(autoload 'lispm-finder-modal-show-default "lispm-finder-choose"
  "Display the modal Finder chooser buffer in a default popup window.")

(defvar-keymap lispm-finder-choose-mode-map
  :doc "Keymap of the modal Finder chooser."
  :parent lispm-finder-mode-map
  "RET" #'lispm-finder-choose-confirm
  "C-c C-c" #'lispm-finder-choose-confirm
  "C-c C-k" #'lispm-finder-choose-cancel
  "M-o" #'lispm-finder-choose-open-selected
  "M-<down>" #'lispm-finder-choose-open-selected
  "^" #'lispm-finder-up
  "/" #'lispm-finder-choose-path-menu
  "~" #'lispm-finder-choose-go-home
  "q" #'lispm-finder-choose-cancel
  "M-w" #'lispm-finder-choose-cancel
  "<escape>" #'lispm-finder-choose-cancel
  "C-g" #'lispm-finder-choose-cancel)

(setq lispm-ui-choose-file-function #'lispm-finder-choose-file)

(provide 'lispm-finder)

;;; lispm-finder.el ends here
