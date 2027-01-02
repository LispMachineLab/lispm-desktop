;;; lispm-desktop-files-scenarios.el --- Finder file and chooser checks  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; All changes target the private disk of a single scenario.  Only the
;; text returned by naming dialogs and the free-space reading are fixed.

;;; Code:

(require 'ert-x)
(require 'lispm-desktop-visual)
(require 'lispm-finder-choose)

(defun lispm-desktop-visual--with-disk (scenario)
  "Run SCENARIO with an empty disk and a private Finder buffer."
  (ert-with-temp-directory disk
    (let ((root (expand-file-name "Disk/Inbox/" disk))
          ;; Give the chooser footer a stable path even in a temporary home.
          (directory-abbrev-alist
           (list (cons (concat "\\`" (regexp-quote (file-name-as-directory disk))) "~/"))))
      (make-directory root t)
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'lispm-finder--available-space)
                     (lambda (_directory) 1073741824)))
            (funcall scenario root)))))))

(defun lispm-desktop-visual--finder-name (key name initial selection)
  "Send KEY and enter NAME, checking the prompt's INITIAL text and SELECTION."
  (let (asked)
    (cl-letf (((symbol-function 'lispm-finder--read-string)
               (lambda (_prompt draft selected validate)
                 (should-not asked)
                 (should (equal draft initial))
                 (should (equal selected selection))
                 (should-not (funcall validate name))
                 (setq asked t)
                 name)))
      (lispm-desktop-automation-key key))
    (should asked)
    (should (equal name (lispm-finder-selected-item)))))

(ert-deftest lispm-desktop-visual-finder-files ()
  "Create, enter and rename a folder, then rename a file on the private disk."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage 'files '(create empty rename-folder collision rename-file))
  (lispm-desktop-visual--with-disk
   (lambda (root)
     (with-temp-file (expand-file-name "Note.txt" root) (insert "Draft"))
     (lispm-finder-mode)
     (setq-local mode-line-format nil)
     (lispm-finder--go root)
     (let ((idle (lispm-desktop-visual-step "idle" :see "Note.txt")))
       (lispm-desktop-visual--finder-name
        "M-N" "Files" (lispm-finder-tr "untitled folder") t)
       (should (file-directory-p (expand-file-name "Files" root)))
       (let ((created (lispm-desktop-visual-step "created" :see "Files" :changed idle)))
         (lispm-desktop-visual-cover 'files 'create)
         (lispm-desktop-visual-step "empty" :key "RET" :changed created)
         (should-not lispm-finder--items)
         (should (file-equal-p (lispm-finder-directory) (expand-file-name "Files" root)))
         (should-not (lispm-desktop-automation-text-positions "Note.txt"))
         (lispm-desktop-visual-step "parent" :key "DEL" :same created)
         (lispm-desktop-visual-cover 'files 'empty)
         (lispm-desktop-visual--finder-name "<f2>" "Archive" "Files" t)
         (should-not (file-exists-p (expand-file-name "Files" root)))
         (should (file-directory-p (expand-file-name "Archive" root)))
         (let* ((moved (lispm-desktop-visual-step "archive" :see "Archive" :changed created))
                (note (lispm-desktop-visual-step "note" :click "Note.txt" :changed moved)))
           (lispm-desktop-visual-cover 'files 'rename-folder)
           (should-error (lispm-finder-rename "Archive") :type 'user-error)
           (should (file-directory-p (expand-file-name "Archive" root)))
           (lispm-desktop-visual-step "conflict" :key "M-r" :same note)
           (lispm-desktop-visual-cover 'files 'collision)
           (lispm-desktop-visual--finder-name "<f2>" "Memo.txt" "Note.txt" 4)
           (lispm-desktop-visual-step "renamed" :see "Memo.txt" :changed note)
           (should-not (file-exists-p (expand-file-name "Note.txt" root)))
           (with-temp-buffer
             (insert-file-contents (expand-file-name "Memo.txt" root))
             (should (equal (buffer-string) "Draft")))
           (lispm-desktop-visual-cover 'files 'rename-file)))))))

(ert-deftest lispm-desktop-visual-finder-grid ()
  "Exercise vertical ranges, keyboard limits and selection across a refresh."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage 'grid '(bounds vertical range refresh))
  (lispm-desktop-visual--with-disk
   (lambda (root)
     (dotimes (i 20)
       (with-temp-file (expand-file-name (format "Row%02d" i) root) (insert "Data")))
     (lispm-finder-mode)
     (setq-local mode-line-format nil)
     (lispm-finder--go root)
     (let* ((first (lispm-desktop-visual-step "first" :click "Row00"))
            (index lispm-finder--columns)
            (below (format "Row%02d" index))
            (region (lispm-desktop-visual-glyph-region
                     (lispm-desktop-visual-wait-for-text below))))
       (should (< 1 index (length lispm-finder--items)))
       (lispm-desktop-visual-step "edge" :key "<up>" :same first)
       (lispm-desktop-visual-cover 'grid 'bounds)
       (lispm-desktop-visual-step "below" :key "<down>" :changed first :region region)
       (should (equal (lispm-finder-selected-item) below))
       (lispm-desktop-visual-step "above" :key "<up>" :same first)
       (lispm-desktop-visual-cover 'grid 'vertical)
       (let ((range (lispm-desktop-visual-step "range" :key "S-<down>" :changed first :region region))
             (names (mapcar #'car (seq-take lispm-finder--items (1+ index)))))
         (should (equal (lispm-finder--selection-names) names))
         (lispm-desktop-visual-step "shrink" :key "S-<up>" :same first)
         (lispm-desktop-visual-cover 'grid 'range)
         (lispm-desktop-automation-key "S-<down>")
         ;; Another process removes the focused item while the grid is open.
         (delete-file (expand-file-name below root))
         (lispm-desktop-visual-step "refreshed" :key "M-r" :changed range :region region)
         (should-not (lispm-desktop-automation-text-positions below))
         (should (equal (lispm-finder--selection-names) (butlast names)))
         (lispm-desktop-visual-cover 'grid 'refresh))))))

(ert-deftest lispm-desktop-visual-finder-chooser ()
  "Navigate a filtered file chooser, then confirm a directory and cancel."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage 'chooser '(filter enter file directory cancel))
  (lispm-desktop-visual--with-disk
   (lambda (root)
     (make-directory (expand-file-name "Docs" root))
     (dolist (name '("Skip.el" "Intro.org" "Docs/Notes.org"))
       (with-temp-file (expand-file-name name root) (insert "Notes")))
     (lispm-finder-choose-mode)
     (setq-local lispm-finder--predicate (lambda (path) (string-suffix-p ".org" path)))
     (lispm-finder--go root)
     (let ((idle (lispm-desktop-visual-step "filtered" :see "Intro.org")))
       (should (equal (mapcar #'car lispm-finder--items) '("Docs" "Intro.org")))
       (should-not (lispm-desktop-automation-text-positions "Skip.el"))
       (should-not (lispm-finder--choose-target-path))
       (lispm-desktop-visual-cover 'chooser 'filter)
       (let* ((folder (lispm-desktop-visual-step "open" :click "Docs" :changed idle))
              (inside (lispm-desktop-visual-step "inside" :key "RET"
                                                :see "Notes.org" :changed folder)))
         (should-not lispm-finder--choose-result)
         (lispm-desktop-visual-cover 'chooser 'enter)
         (lispm-desktop-visual-step "file" :click "Notes.org" :changed inside)
         (lispm-desktop-automation-key "RET")
         (should (equal lispm-finder--choose-result (expand-file-name "Docs/Notes.org" root)))
         (lispm-desktop-visual-cover 'chooser 'file))
       (setq-local lispm-finder--predicate #'file-directory-p
                   lispm-finder--choose-result nil)
       (lispm-finder--go root)
       (let ((folders (lispm-desktop-visual-step "folders" :see "Docs" :changed idle)))
         (should (equal (mapcar #'car lispm-finder--items) '("Docs")))
         (lispm-desktop-visual-step "directory" :key "TAB" :changed folders)
         (lispm-desktop-automation-key "RET")
         (should (equal lispm-finder--choose-result (expand-file-name "Docs/" root)))
         (lispm-desktop-visual-cover 'chooser 'directory)
         (setq-local lispm-finder--choose-result nil)
         (lispm-desktop-automation-key "<escape>")
         (should (eq lispm-finder--choose-result 'cancel))
         (lispm-desktop-visual-cover 'chooser 'cancel))))))

(provide 'lispm-desktop-files-scenarios)
;;; lispm-desktop-files-scenarios.el ends here
