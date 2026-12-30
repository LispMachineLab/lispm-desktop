;;; lispm-finder-items.el --- Items for Finder  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-finder.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui)

(defvar lispm-finder--directory)
(defvar lispm-finder--items)
(defvar lispm-finder--selected)
(defvar lispm-finder--selected-app)
(defvar lispm-finder--predicate)
(defvar lispm-finder--state-signal)
(defvar lispm-finder--icon-names)
(defvar lispm-finder-bundle-p-function)
(defvar lispm-finder-bundle-icon-function)

;;;; Items

(defvar lispm-finder-folders nil
  "Virtual folders shown as Finder shows a directory on disk: (KEY . PROPERTIES).
KEY, a symbol, stands for the folder where a directory's name would.
:title names the folder, in English, translated where shown, see
`lispm-finder--title'; :icon gives its small icon as `lispm-ui-icon-file'
takes it, and :items is a function returning its items, each
\(NAME ICON ACTION TRASH APP): NAME as shown, ICON its large icon,
ACTION a function opening it, TRASH, when given, a function throwing it
away, returning non-nil once it is gone, and APP, when given, the key of
the application it is; :trash names the menu item doing so, in English,
by default \"Move to Trash\".  Nothing is made or renamed in such a folder.")

(defun lispm-finder--folder (directory)
  "Return the properties of DIRECTORY when it is a virtual folder."
  (and directory (symbolp directory) (alist-get directory lispm-finder-folders)))

(defun lispm-finder--folder-items (directory)
  "Return the items of DIRECTORY, one of `lispm-finder-folders'."
  (funcall (plist-get (lispm-finder--folder directory) :items)))

(defun lispm-finder--child-path (name directory)
  "Return the path of child entry NAME inside DIRECTORY without `~' expansion."
  (expand-file-name (concat "./" name) directory))

(defun lispm-finder--read (directory &optional predicate)
  "Return DIRECTORY's items by name, hidden ones left out.
An item of a directory on disk is (NAME . FOLDER-P); an item of a folder
of `lispm-finder-folders' is (NAME ICON APP).  When PREDICATE is non-nil
\(or `lispm-finder--predicate' is set in the current buffer), non-folder
files must satisfy it."
  (let ((pred (or predicate lispm-finder--predicate)))
    (sort (if (lispm-finder--folder directory)
              (mapcar (lambda (item) (list (car item) (nth 1 item) (nth 4 item)))
                      (lispm-finder--folder-items directory))
            (delq nil
                  (mapcar (lambda (name)
                            (let* ((full (lispm-finder--child-path name directory))
                                   (dir-p (file-directory-p full)))
                              (when (or dir-p (null pred) (funcall pred full))
                                (cons name dir-p))))
                          (ignore-errors (directory-files directory nil "\\`[^.]" t)))))
          (lambda (a b) (string-collate-lessp (car a) (car b) nil t)))))

(defun lispm-finder--icon-name (directory item)
  "Return the name of the large icon of ITEM of DIRECTORY."
  (if (lispm-finder--folder directory)
      (or (nth 1 item) "document-32")
    (unless (hash-table-p lispm-finder--icon-names)
      (setq lispm-finder--icon-names (make-hash-table :test #'equal)))
    (when (> (hash-table-count lispm-finder--icon-names) 1024)
      (clrhash lispm-finder--icon-names))
    (let ((key (cons directory item)))
      (or (gethash key lispm-finder--icon-names)
          (puthash key (lispm-finder--file-icon-name directory item)
                   lispm-finder--icon-names)))))

(defun lispm-finder--file-icon-name (directory item)
  "Return the name of the large icon of ITEM of DIRECTORY, a directory."
  (let ((path (lispm-finder--child-path (car item) directory)))
    (if (cdr item)
        (cond ((and lispm-finder-bundle-p-function
                    (funcall lispm-finder-bundle-p-function path))
               (or (and lispm-finder-bundle-icon-function
                        (funcall lispm-finder-bundle-icon-function path))
                   "applications-32"))
              ((file-exists-p (lispm-finder--child-path ".git" path)) "folder-git-32")
              (t "folder-32"))
      (let* ((name (concat (lispm-ui-file-icon-name path) "-32"))
             (file (lispm-ui-icon-file name)))
        (if (and file (file-exists-p file)) name "document-32")))))

(defun lispm-finder--sync-state-signal ()
  "Synchronize the buffer-local reactive `lispm-finder--state-signal'."
  (unless (lispm-ui-signal-p lispm-finder--state-signal)
    (setq lispm-finder--state-signal (lispm-ui-signal nil)))
  (lispm-ui-signal-set lispm-finder--state-signal
                       (list lispm-finder--directory
                             lispm-finder--items
                             lispm-finder--selected)))

(defun lispm-finder--read-again ()
  "Read the items of the folder shown again when it is a virtual folder."
  (when-let* ((directory lispm-finder--directory)
              ((lispm-finder--folder directory)))
    (setq lispm-finder--items (lispm-finder--read directory))
    (let ((item (or (and lispm-finder--selected-app
                         (seq-find (lambda (other)
                                     (equal (nth 2 other) lispm-finder--selected-app))
                                   lispm-finder--items))
                    (assoc lispm-finder--selected lispm-finder--items))))
      (setq lispm-finder--selected (car-safe item)
            lispm-finder--selected-app (nth 2 item)))
    (lispm-finder--sync-state-signal)))

(provide 'lispm-finder-items)
;;; lispm-finder-items.el ends here
