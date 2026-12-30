;;; lispm-finder-names.el --- Literal Finder item names  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Capture the rename target before opening a modal form.  Validate in
;; the form and again on submission, since disk contents can change.

;;; Code:

(require 'subr-x)
(require 'lispm-ui)
(require 'lispm-finder-i18n)

(defvar lispm-finder--directory)
(defvar lispm-ui-intercepting nil)
(defvar lispm-ui--intercepting nil)
(defvar lispm-ui-form-select-initial)
(defvar lispm-ui-form-preserve-spaces)
(declare-function lispm-ui-form-prompt "lispm-ui-form-dress" (prompt &rest args))
(declare-function lispm-finder--child-path "lispm-finder-items" (name directory))
(declare-function lispm-finder--drop-source-ids "lispm-finder-drop" (names directory))
(declare-function lispm-finder--selection-names "lispm-finder-selection" ())
(declare-function lispm-finder--go "lispm-finder"
                  (directory &optional record select selection))

(defun lispm-finder--rename-target ()
  "Return the single selected name, rejecting ambiguous actions."
  (pcase (lispm-finder--selection-names)
    (`(,name) name)
    ('nil (user-error "%s" (lispm-finder-tr "Select an item first")))
    (_ (user-error "%s" (lispm-finder-tr "Select a single item to rename")))))

(defun lispm-finder--validate-item-name (name)
  "Return NAME literally or report a blank or non-child name."
  (when (or (not (stringp name))
            (string-blank-p name)
            (member name '("." ".."))
            (string-match-p "[/\\\0]" name))
    (user-error "%s" (lispm-finder-tr "Invalid name: “%s”" (or name ""))))
  name)

(defun lispm-finder--name-collision (name)
  "Return a localised conflict message for NAME."
  (lispm-finder-tr "There is already an item called “%s” here" name))

(defun lispm-finder--name-taken-p (directory old name)
  "Return non-nil if NAME in DIRECTORY exists independently of OLD.
A case-only change may refer to the same directory entry on disk.
Do not equate different links that happen to have the same target."
  (let ((path (lispm-finder--child-path name directory)))
    (and (or (file-exists-p path) (file-symlink-p path))
         (not (and old (string-equal-ignore-case old name)
                   (file-name-case-insensitive-p directory)
                   (not (member name (directory-files directory nil nil t))))))))

(defun lispm-finder--name-problem (directory old name)
  "Return a validation message for NAME replacing OLD in DIRECTORY, or nil.
A nil OLD denotes a new folder."
  (unless (and old (equal old name))
    (condition-case err
        (progn
          (lispm-finder--validate-item-name name)
          (when (lispm-finder--name-taken-p directory old name)
            (lispm-finder--name-collision name)))
      (user-error (error-message-string err)))))

(defun lispm-finder--name-selection (name folder)
  "Return a file stem length for NAME, or t to select a whole FOLDER name."
  (if (or folder (string-empty-p (or (file-name-extension name) "")))
      t
    (length (file-name-sans-extension name))))

(defun lispm-finder--read-string (prompt initial selection validate)
  "Read literal text with PROMPT and INITIAL, applying SELECTION and VALIDATE.
Use the same modal field for keyboard and pointer commands.  Older
forms accept only :initial and trim names, so keep spaced initial
values in the minibuffer on those versions."
  (let ((literal (boundp 'lispm-ui-form-preserve-spaces))
        (lispm-ui-form-select-initial selection))
    (if (and (not noninteractive)
             (fboundp 'lispm-ui-form-prompt)
             (lispm-ui-popup-available-p)
             (or literal (equal initial (string-trim initial))))
        (if literal
            (let ((lispm-ui-form-preserve-spaces t))
              (lispm-ui-form-prompt prompt :initial initial :validate validate))
          (lispm-ui-form-prompt prompt :initial initial))
      (let ((lispm-ui-intercepting t)
            (lispm-ui--intercepting t))
        (read-string prompt initial)))))

(defun lispm-finder--commit-name (directory old name)
  "In DIRECTORY, rename OLD to NAME or make NAME if OLD is nil.
Return a localised conflict message if another item appeared."
  (let ((path (lispm-finder--child-path name directory)))
    (condition-case nil
        (progn
          (if old
              (rename-file (lispm-finder--child-path old directory) path)
            (make-directory path))
          nil)
      (file-already-exists (lispm-finder--name-collision name)))))

(defun lispm-finder--set-item-name (name &optional old)
  "Rename OLD or create a new folder in the Finder buffer.
When NAME is nil, prompt until the name is accepted or cancelled."
  (let* ((directory lispm-finder--directory)
         (names (and old (list old)))
         (ids (lispm-finder--drop-source-ids names directory))
         (folder (or (not old)
                     (file-directory-p (lispm-finder--child-path old directory))))
         (prompt (if old (lispm-finder-tr "Rename to: ")
                   (lispm-finder-tr "Name of the new folder: ")))
         (draft (or name old (lispm-finder-tr "untitled folder")))
         (validate (lambda (value) (lispm-finder--name-problem directory old value)))
         (problem nil)
         (done nil))
    (while (not done)
      (unless name
        (setq draft
              (save-selected-window
                (lispm-finder--read-string
                 (if problem (concat problem ". " prompt) prompt)
                 draft (lispm-finder--name-selection draft folder) validate))))
      (setq problem (funcall validate draft))
      (cond
       ((or (null draft) (equal draft old)) (setq done t))
       (problem nil)
       ((and (string-prefix-p "." draft)
             (not (save-selected-window
                    (lispm-ui-confirm
                     (lispm-finder-tr "Use “%s” and hide this item in Finder?" draft)))))
        (setq done t))
       ((or (not (equal directory lispm-finder--directory))
            (and old (not (equal names (lispm-finder--selection-names))))
            (not (equal ids (lispm-finder--drop-source-ids names directory))))
        (user-error "%s" (lispm-finder-tr "The selection has changed")))
       ((setq problem (lispm-finder--commit-name directory old draft)))
       (t
        (setq done t)
        (lispm-finder--go directory nil draft)))
      (when (and problem name)
        (user-error "%s" problem)))))

(provide 'lispm-finder-names)
;;; lispm-finder-names.el ends here
