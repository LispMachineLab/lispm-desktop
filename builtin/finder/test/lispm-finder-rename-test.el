;;; lispm-finder-rename-test.el --- Finder rename tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Real disk operations run in a disposable directory.  Modal tests
;; exercise the normal widgets and submit handlers in a batch window.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-finder)
(require 'lispm-ui-form)

(defmacro lispm-finder-rename-test--with-file (name &rest body)
  "Show NAME in a temporary Finder directory, then run BODY."
  (declare (indent 1) (debug (form body)))
  (let ((directory (make-symbol "directory"))
        (initial (make-symbol "initial")))
    `(let ((,directory (make-temp-file "finder-rename-" t))
           (,initial ,name)
           (lispm-finder-render-function #'ignore))
       (unwind-protect
           (save-window-excursion
             (with-temp-buffer
               (switch-to-buffer (current-buffer))
               (lispm-finder-mode)
               (with-temp-file (lispm-finder--child-path ,initial ,directory)
                 (insert "original"))
               (lispm-finder--go ,directory nil ,initial)
               ,@body))
         (delete-directory ,directory t)))))

(defun lispm-finder-rename-test--modal (edit)
  "Press F2, run EDIT in the form and verify its focus cleanup."
  (let ((finder (current-buffer))
        (window (selected-window))
        (lispm-ui-form-modal-show-function
         (lambda (buffer)
           (select-window (split-window-below))
           (switch-to-buffer buffer)
           nil))
        (lispm-ui-form-prompt-function nil)
        (lispm-ui-current-palette nil)
        (transient-mark-mode t)
        (delete-selection-mode nil)
        (noninteractive nil))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
              ((symbol-function 'recursive-edit) edit))
      (should (eq (key-binding [f2]) #'lispm-finder-rename))
      (unwind-protect
          (call-interactively (key-binding [f2]))
        (should (eq (selected-window) window))
        (should (eq (window-buffer window) finder))))))

(ert-deftest lispm-finder-rename-literal-and-unchanged ()
  "Do not even call the filesystem rename primitive for an unchanged name."
  (skip-unless (not (eq system-type 'windows-nt)))
  (lispm-finder-rename-test--with-file " a.txt "
    (cl-letf (((symbol-function 'rename-file)
               (lambda (&rest _) (ert-fail "Unexpected rename"))))
      (lispm-finder-rename " a.txt "))
    (should (equal lispm-finder--selected " a.txt "))
    (lispm-finder-rename " b.txt ")
    (should (file-exists-p " b.txt "))
    (should-not (file-exists-p "b.txt"))
    (should-not (file-exists-p " a.txt "))
    (should (equal lispm-finder--selected " b.txt "))))

(ert-deftest lispm-finder-rename-modal-accepts-spaces-and-edits-only-the-stem ()
  "Keep the literal initial value and leave the extension after typing."
  (skip-unless (boundp 'lispm-ui-form-preserve-spaces))
  (skip-unless (not (eq system-type 'windows-nt)))
  (lispm-finder-rename-test--with-file " Orig.txt "
    (lispm-finder-rename-test--modal #'lispm-ui-form-submit)
    (should (file-exists-p " Orig.txt "))
    (lispm-finder-rename-test--modal
     (lambda ()
       (should (equal " Orig" (buffer-substring-no-properties
                                (region-beginning) (region-end))))
       (execute-kbd-macro "Hi")
       (lispm-ui-form-submit)))
    (should (equal lispm-finder--selected "Hi.txt "))
    (should (file-exists-p "Hi.txt "))
    (should-not (file-exists-p " Orig.txt "))))

(ert-deftest lispm-finder-rename-stem-respects-dots-and-folders ()
  "Preserve only the last file extension and select dotted folders in full."
  (should (= 7 (lispm-finder--name-selection "one.two.txt" nil)))
  (should (eq t (lispm-finder--name-selection "one.two.txt" t)))
  (should (eq t (lispm-finder--name-selection "no-extension" nil)))
  (should (eq t (lispm-finder--name-selection "trailing." nil))))

(ert-deftest lispm-finder-rename-case-only ()
  "A case-only change on the same entry is not a destination conflict."
  (lispm-finder-rename-test--with-file "Orig.txt"
    (lispm-finder-rename "orig.txt")
    (should (member "orig.txt" (directory-files default-directory)))
    (should (equal lispm-finder--selected "orig.txt"))))

(ert-deftest lispm-finder-rename-refuses-replaced-source ()
  "Do not rename an unrelated file created under the source name."
  (lispm-finder-rename-test--with-file "Orig.txt"
    (skip-unless (lispm-finder--drop-id "Orig.txt"))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _)
                 (rename-file "Orig.txt" "first.txt")
                 (with-temp-file "Orig.txt" (insert "replacement"))
                 "New.txt")))
      (should-error (call-interactively #'lispm-finder-rename) :type 'user-error))
    (should (file-exists-p "Orig.txt"))
    (should (file-exists-p "first.txt"))
    (should-not (file-exists-p "New.txt"))))

(ert-deftest lispm-finder-rename-old-ui-fallback ()
  "Pass only :initial to older forms and protect names they would trim."
  (let ((noninteractive nil))
    (let ((lispm-ui-form-preserve-spaces nil))
      (makunbound 'lispm-ui-form-preserve-spaces)
      (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
                ((symbol-function 'lispm-ui-form-prompt)
                 (cl-function (lambda (_prompt &key initial) initial)))
                ((symbol-function 'read-string)
                 (lambda (_prompt initial &rest _)
                   (should (equal initial " old "))
                   initial)))
        (should (equal "old" (lispm-finder--read-string "Name" "old" t #'ignore)))
        (should (equal " old "
                       (lispm-finder--read-string "Name" " old " t #'ignore)))))))

(ert-deftest lispm-finder-rename-localised-conflict-is-editable ()
  "Keep the same modal field after a collision and allow correction."
  (skip-unless (boundp 'lispm-ui-form-preserve-spaces))
  (lispm-finder-rename-test--with-file "Orig.txt"
    (with-temp-file "Used.txt" (insert "taken"))
    (let ((lispm-finder-language 'zh-Hans))
      (lispm-finder-rename-test--modal
       (lambda ()
         (execute-kbd-macro "Used")
         (should-error (lispm-ui-form-submit) :type 'user-error)
         (let ((msg (alist-get :value (lispm-ui-form-errors))))
           (should (string-match-p "同名" msg))
           (should-not (string-match-p "/" msg)))
         (should (equal (lispm-ui-form-value :value) "Used.txt"))
         (lispm-ui-form-select-field)
         (execute-kbd-macro "Free.txt")
         (lispm-ui-form-submit))))
    (should (equal lispm-finder--selected "Free.txt"))
    (should-not (file-exists-p "Orig.txt"))
    (with-temp-buffer
      (insert-file-contents "Used.txt")
      (should (equal (buffer-string) "taken")))
    (with-temp-buffer
      (insert-file-contents "Free.txt")
      (should (equal (buffer-string) "original")))))

(ert-deftest lispm-finder-rename-cancel-restores-focus-and-selection ()
  "Cancel an edited name without changing a directory entry."
  (lispm-finder-rename-test--with-file "Orig.txt"
    (should
     (eq 'cancelled
         (condition-case nil
             (lispm-finder-rename-test--modal
              (lambda ()
                (execute-kbd-macro "Hi")
                (lispm-ui-form-cancel)))
           (quit 'cancelled))))
    (should (equal lispm-finder--selected "Orig.txt"))
    (should (file-exists-p "Orig.txt"))
    (should-not (file-exists-p "Hi.txt"))))

(ert-deftest lispm-finder-rename-explicit-hidden-name-confirmation ()
  "A dotfile disappears from the grid only after an explicit confirmation."
  (lispm-finder-rename-test--with-file "Orig.txt"
    (let (agreed)
      (cl-letf (((symbol-function 'lispm-ui-confirm)
                 (lambda (prompt &rest _)
                   (should (string-match-p "[.]secret" prompt))
                   agreed)))
        (lispm-finder-rename ".secret")
        (should (equal lispm-finder--selected "Orig.txt"))
        (should (file-exists-p "Orig.txt"))
        (should-not (file-exists-p ".secret"))
        (setq agreed t)
        (lispm-finder-rename ".secret")
        (should (file-exists-p ".secret"))
        (should-not (file-exists-p "Orig.txt"))
        (should-not (lispm-finder--selection-names))))))

(ert-deftest lispm-finder-rename-rejects-ambiguous-and-invalid-targets ()
  "Refuse multi-selection, invalid components and existing destinations."
  (lispm-finder-rename-test--with-file "Orig.txt"
    (make-directory "folder")
    (with-temp-file "taken" (insert "other file"))
    (dolist (name '("folder" "taken" "" "  " "." ".." "a/b" "a\\b" "a\0b"))
      (should-error (lispm-finder-rename name) :type 'user-error))
    (lispm-finder--select-items "Orig.txt" '("Orig.txt" "taken"))
    (should-error (lispm-finder-rename "new") :type 'user-error)
    (lispm-finder--select nil)
    (should-error (call-interactively #'lispm-finder-rename) :type 'user-error)
    (should (file-directory-p "folder"))
    (should (file-exists-p "Orig.txt"))
    (should-not (file-exists-p "new"))))

(ert-deftest lispm-finder-rename-refuses-dangling-link ()
  "Keep a dangling symlink intact even when its target does not exist."
  (skip-unless (not (eq system-type 'windows-nt)))
  (lispm-finder-rename-test--with-file "Orig.txt"
    (make-symbolic-link "absent" "dangling")
    (should-error (lispm-finder-rename "dangling") :type 'user-error)
    (should (file-symlink-p "dangling"))
    (should (file-exists-p "Orig.txt"))))

(ert-deftest lispm-finder-rename-retries-late-conflict-with-last-draft ()
  "The minibuffer retries a collision after validation, retaining the draft."
  (lispm-finder-rename-test--with-file "Orig.txt"
    (let ((read-count 0)
          (rename (symbol-function 'rename-file)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (prompt initial &rest _)
                   (pcase (cl-incf read-count)
                     (1 (should (equal initial "Orig.txt")) "Used.txt")
                     (2 (should (equal initial "Used.txt"))
                        (should (string-match-p "Used.txt" prompt))
                        (should-not (string-match-p "/" prompt))
                        "Free.txt")
                     (_ (ert-fail "Unexpected retry")))))
                ((symbol-function 'rename-file)
                 (lambda (source dest &optional overwrite)
                   (should-not overwrite)
                   (when (= read-count 1)
                     (with-temp-file dest (insert "racing writer")))
                   (funcall rename source dest))))
        (call-interactively #'lispm-finder-rename))
      (should (equal lispm-finder--selected "Free.txt"))
      (should (file-exists-p "Free.txt"))
      (with-temp-buffer
        (insert-file-contents "Used.txt")
        (should (equal (buffer-string) "racing writer"))))))

(provide 'lispm-finder-rename-test)
;;; lispm-finder-rename-test.el ends here
