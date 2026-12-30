;;; lispm-finder-drop.el --- Finder folder and Trash drops  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; The host tracks a primary-button gesture and resolves the visible
;; window.  Finder owns the selection, hover feedback and filesystem.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-finder-i18n)
(require 'lispm-finder-items "model/lispm-finder-items")

(defvar lispm-finder--press-event nil
  "Mouse press starting the current Finder gesture.")
(defvar lispm-finder--choosing)
(defvar lispm-finder--directory)
(defvar lispm-finder--items)
(defvar lispm-finder--grid)
(defvar lispm-finder-bundle-p-function)
(defvar lispm-finder-drag-function)
(defvar lispm-finder-drag-to-trash-function)

(declare-function lispm-finder--selection-names "lispm-finder-selection" ())
(declare-function lispm-finder--trash-action "lispm-finder" (name))
(declare-function lispm-finder-move-to-trash "lispm-finder" ())
(declare-function lispm-finder--go "lispm-finder"
                  (directory &optional record select selection))
(declare-function lispm-finder--grid-label "lispm-finder-grid" (name))
(declare-function lispm-finder--paint-cell "lispm-finder-grid" (name selected))
(declare-function lispm-ui-alert "lispm-ui-ask" (icon message buttons &optional detail))

;;;; Local, same-volume moves

(define-error 'lispm-finder-drop-invalid "The file or folder changed" 'file-error)
(define-error 'lispm-finder-drop-conflict "The destination already exists" 'file-error)

(defun lispm-finder--drop-child-p (name)
  "Return non-nil if NAME denotes a direct child, including literal ~."
  (and (stringp name) (not (member name '("" "." "..")))
       (equal name (file-name-nondirectory name))))

(defun lispm-finder--drop-id (path)
  "Identify the directory entry at PATH without following symlinks."
  (when-let* ((attributes (file-attributes path))
              ((file-attribute-inode-number attributes))
              ((file-attribute-device-number attributes)))
    (file-attribute-file-identifier attributes)))

(defun lispm-finder--drop-source-ids (names directory)
  "Snapshot the file identities of NAMES in local DIRECTORY."
  (when (and (stringp directory) (not (file-remote-p directory)))
    (mapcar (lambda (name)
              (cons name (and (lispm-finder--drop-child-p name)
                              (if lispm-finder--grid
                                  (gethash name lispm-finder--grid)
                                (assoc name lispm-finder--items #'equal))
                              (lispm-finder--drop-id
                               (lispm-finder--child-path name directory)))))
            names)))

(defun lispm-finder--drop-folder-id (name sources)
  "Return NAME's identity if eligible to receive local SOURCES.
Decline symlink and application destinations, a selected folder itself,
and moves across devices where rename could become copy and delete."
  (when-let* ((sources)
              ((not (assoc name sources #'equal)))
              ((lispm-finder--drop-child-p name))
              ((cdr (assoc name lispm-finder--items #'equal)))
              (path (lispm-finder--child-path name lispm-finder--directory))
              (attrs (file-attributes path))
              ((eq (file-attribute-type attrs) t))
              ((not (and lispm-finder-bundle-p-function
                         (funcall lispm-finder-bundle-p-function path))))
              ((file-writable-p path))
              ((file-writable-p lispm-finder--directory))
              (device (file-attribute-device-number attrs)))
    (when (seq-every-p (pcase-lambda (`(,_name ,_inode ,source-device))
                         (equal device source-device))
                       sources)
      (file-attribute-file-identifier attrs))))

(cl-defstruct (lispm-finder--move (:constructor lispm-finder--make-move))
  "A reversible direct-child rename guarded by its original file identity."
  name from to id)

(defun lispm-finder--drop-plan (sources folder folder-id)
  "Plan all moves of SOURCES to FOLDER, verifying FOLDER-ID and collisions."
  (unless (and folder-id
               (equal folder-id (lispm-finder--drop-folder-id folder sources)))
    (signal 'lispm-finder-drop-invalid (list folder)))
  (let ((target (lispm-finder--child-path folder lispm-finder--directory)))
    (mapcar
     (pcase-lambda (`(,name . ,id))
       (let ((from (lispm-finder--child-path name lispm-finder--directory))
             (to (lispm-finder--child-path name target)))
         (unless (and id (equal id (lispm-finder--drop-id from)))
           (signal 'lispm-finder-drop-invalid (list name)))
         ;; A dangling symlink also occupies its name.
         (when (file-attributes to)
           (signal 'lispm-finder-drop-conflict (list name)))
         (lispm-finder--make-move :name name :from from :to to :id id)))
     sources)))

(defun lispm-finder--drop-rename (move folder-id &optional undo)
  "Perform MOVE or its UNDO, checking FOLDER-ID and both paths again."
  (let* ((old (lispm-finder--move-from move))
         (new (lispm-finder--move-to move))
         (from (if undo new old))
         (to (if undo old new))
         (folder (directory-file-name (file-name-directory new))))
    (unless (and (equal folder-id (lispm-finder--drop-id folder))
                 (equal (lispm-finder--move-id move) (lispm-finder--drop-id from)))
      (signal 'lispm-finder-drop-invalid (list from)))
    (when (file-attributes to)
      (signal 'lispm-finder-drop-conflict (list (lispm-finder--move-name move))))
    (rename-file from to nil)))

(defun lispm-finder--drop-restore (moves folder-id)
  "Undo MOVES in reverse completion order, checking FOLDER-ID.
Return the names that could not be returned to their original paths."
  (let ((inhibit-quit t))
    (seq-keep (lambda (move)
                (condition-case nil
                    (progn (lispm-finder--drop-rename move folder-id t) nil)
                  (file-error (lispm-finder--move-name move))))
              moves)))

(defun lispm-finder--drop-into (sources folder folder-id)
  "Move SOURCES into FOLDER with FOLDER-ID or recover completed moves."
  (let (done committed unrestored)
    (condition-case failure
        (unwind-protect
            (progn
              (dolist (move (lispm-finder--drop-plan sources folder folder-id))
                ;; Record each rename before accepting another quit.
                (let ((inhibit-quit t))
                  (lispm-finder--drop-rename move folder-id)
                  (push move done)))
              (setq committed t))
          (unless committed
            (setq unrestored (lispm-finder--drop-restore done folder-id))))
      ((file-error quit)
       (when unrestored (lispm-finder--go lispm-finder--directory nil folder))
       (lispm-ui-alert
        'stop
        (if (eq (car failure) 'lispm-finder-drop-conflict)
            (lispm-finder-tr "“%s” already exists in “%s”." (cadr failure) folder)
          (lispm-finder-tr "Could not move items into “%s”." folder))
        `((,(lispm-finder-tr "OK") ok default))
        (if unrestored
            (lispm-finder-tr "Could not restore these items from “%s”: %s"
                             folder (string-join unrestored ", "))
          (lispm-finder-tr "No items were moved.")))))
    (when committed
      (lispm-finder--go lispm-finder--directory nil folder))))


;;;; Gesture lifetime

(defun lispm-finder--drop-hit (point)
  "Return the name at POINT in the source grid, including the icon margin."
  (when (and point (<= (point-min) point) (< point (point-max)))
    (or (get-text-property point 'lispm-finder-item)
        (get-text-property point 'lispm-finder-nearby))))

(defun lispm-finder--drop-paint (name selected)
  "Draw NAME as SELECTED without changing selection or moving the viewport."
  (when (and name lispm-finder--grid)
    (with-silent-modifications
      (lispm-finder--paint-cell name selected))))

(defun lispm-finder--drop-current-p (directory names)
  "Check that Finder is still showing DIRECTORY with NAMES selected."
  (and (not lispm-finder--choosing)
       (equal directory lispm-finder--directory)
       (equal names (lispm-finder--selection-names))))

(defun lispm-finder--drop-track (icon label sources)
  "Track ICON and LABEL for SOURCES and return (RESULT . FOLDER-ID).
Highlight only the current eligible folder, never changing selection."
  (let ((buffer (current-buffer))
        (directory lispm-finder--directory)
        candidate folder-id highlighted)
    (cl-labels
        ((clear ()
           (when (and highlighted (buffer-live-p buffer))
             (with-current-buffer buffer
               (when (equal directory lispm-finder--directory)
                 (lispm-finder--drop-paint
                  highlighted (member highlighted (lispm-finder--selection-names))))))
           (setq highlighted nil))
         (hover (point)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (let ((name (and (equal directory lispm-finder--directory)
                                (lispm-finder--drop-hit point))))
                 (unless (equal name candidate)
                   (clear)
                   (setq candidate name
                         folder-id (and name (lispm-finder--drop-folder-id name sources)))
                   (when (and folder-id
                              (condition-case nil
                                  (lispm-finder--drop-plan sources name folder-id)
                                (file-error nil)))
                     (setq highlighted name)
                     (lispm-finder--drop-paint name t)))
                 ;; Keep a conflicting target identifiable so release can
                 ;; explain which name is taken instead of silently missing.
                 (and folder-id name))))))
      (unwind-protect
          (let ((result (funcall lispm-finder-drag-function icon label
                                 lispm-finder--press-event #'hover)))
            (cons result (and (equal result candidate) folder-id)))
        (clear)))))

(defun lispm-finder--drag-selection (name)
  "Track the selection held by NAME and return non-nil for a non-click."
  (when-let* (((not lispm-finder--choosing))
              (names (lispm-finder--selection-names))
              ((member name names))
              (item (assoc name lispm-finder--items #'equal))
              ((lispm-finder--trash-action name))
              (directory lispm-finder--directory)
              (icon (lispm-finder--icon-name directory item)))
    (let* ((buffer (current-buffer))
           (sources (lispm-finder--drop-source-ids names directory))
           (drop
            (cond
             ((and lispm-finder-drag-function lispm-finder--press-event)
              (let* ((count (length names))
                     (text (lispm-finder--grid-label name))
                     (label (if (= count 1) text (format "%s  ×%d" text count))))
                (lispm-finder--drop-track icon label sources)))
             ((and lispm-finder-drag-to-trash-function
                   (funcall lispm-finder-drag-to-trash-function icon name))
              '(trash))))
           (result (car drop)))
      (when (and result (buffer-live-p buffer))
        (with-current-buffer buffer
          (when (lispm-finder--drop-current-p directory names)
            (pcase result
              ('trash
               (if (or (lispm-finder--folder directory)
                       (and sources (seq-every-p #'cdr sources)
                            (equal sources (lispm-finder--drop-source-ids names directory))))
                   (lispm-finder-move-to-trash)
                 (message "%s" (lispm-finder-tr "No items were moved."))))
              ('miss (message "%s" (lispm-finder-tr "Drop on a folder or the Trash.")))
              ('miss-no-trash
               (message "%s" (lispm-finder-tr
                              "Drop on a folder. Use Move to Trash (M-DEL) to discard items.")))
              ((pred stringp) (lispm-finder--drop-into sources result (cdr drop)))))))
      (and result t))))

(provide 'lispm-finder-drop)
;;; lispm-finder-drop.el ends here
