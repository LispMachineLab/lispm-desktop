;;; lispm-finder-drop-test.el --- Finder drop regressions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise drag callbacks on real files in a disposable folder.  The
;; desktop host is replaced at the public drag callback boundary.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-finder)

(defun lispm-finder-drop-test--run (callback)
  "Run CALLBACK in a temporary Finder grid with two selected disk files."
  (let ((directory (make-temp-file "finder-drop-" t)))
    (unwind-protect
        (with-temp-buffer
          (lispm-finder-mode)
          (let ((default-directory (file-name-as-directory directory))
                (lispm-finder--press-event '(down-mouse-1 (nil)))
                (lispm-finder-language 'en)
                (lispm-finder-render-function #'ignore)
                (lispm-finder-bundle-p-function nil)
                (inhibit-read-only t))
            (make-directory "Box")
            (make-directory "Nested")
            (with-temp-file "Alpha" (insert "alpha"))
            (with-temp-file "Beta" (insert "beta"))
            (with-temp-file "./~" (insert "literal"))
            (lispm-finder--go directory nil "Beta" '("Alpha" "Beta"))
            (lispm-finder--insert-grid 5 (lispm-finder--selection-names))
            (funcall callback)))
      (delete-directory directory t))))

(defun lispm-finder-drop-test--hover (_icon _label _event hover)
  "Return the folder resolved by HOVER over its icon."
  (funcall hover (lispm-finder--grid-position "Box" nil)))

(defun lispm-finder-drop-test--contents (file)
  "Read FILE literally from the disposable test folder."
  (with-temp-buffer
    (insert-file-contents-literally file)
    (buffer-string)))

(ert-deftest lispm-finder-drop-test-highlight-does-not-select ()
  "A folder accepts hits on the icon, margin and label without selecting."
  (lispm-finder-drop-test--run
   (lambda ()
     (let* ((icon (lispm-finder--grid-position "Box" nil))
            (label (lispm-finder--grid-position "Box" t))
            (lispm-finder-drag-function
             (lambda (_icon text _event hover)
               (should (string-match-p "×2" text))
               (should-not (funcall hover (lispm-finder--grid-position "Alpha" nil)))
               (dolist (position (list icon (1- icon) label))
                 (should (equal (funcall hover position) "Box"))
                 (should (eq (get-text-property label 'face)
                             'lispm-finder-label-selected))
                 (should (equal (lispm-finder--selection-names) '("Alpha" "Beta"))))
               (should-not (funcall hover nil))
               (should (eq (get-text-property label 'face) 'lispm-finder-label))
               (funcall hover icon)
               'cancel)))
       (should (lispm-finder--drag "Alpha"))
       (should (eq (get-text-property label 'face) 'lispm-finder-label))
       (should (equal lispm-finder--selected "Beta"))
       (should (file-exists-p "Alpha"))
       (should (file-exists-p "Beta"))))))

(ert-deftest lispm-finder-drop-test-move-multiple-and-literal-entries ()
  "A drag from a secondary item moves the whole group, including folders."
  (lispm-finder-drop-test--run
   (lambda ()
     (let ((lispm-finder-drag-function #'lispm-finder-drop-test--hover))
       (lispm-finder--set-selection "Nested" '("Alpha" "Nested" "~"))
       (should (lispm-finder--drag "Alpha"))
       (should (file-exists-p "Beta"))
       (should (file-directory-p "Box/Nested"))
       (should (equal (lispm-finder-drop-test--contents "Box/Alpha") "alpha"))
       (should (equal (lispm-finder-drop-test--contents "Box/~") "literal"))
       (dolist (name '("Alpha" "Nested" "~"))
         (should-not (file-exists-p (concat "./" name)))
         (should-not (assoc name lispm-finder--items)))
       (should (equal (lispm-finder--selection-names) '("Box")))))))

(ert-deftest lispm-finder-drop-test-conflict-checks-the-entire-set-first ()
  "A conflict in the second file prevents the first rename as well."
  (lispm-finder-drop-test--run
   (lambda ()
     (let ((lispm-finder-drag-function #'lispm-finder-drop-test--hover)
           alert)
       (with-temp-file "Box/Beta" (insert "original"))
       (cl-letf (((symbol-function 'lispm-ui-alert)
                  (lambda (&rest args) (setq alert args)))
                 ((symbol-function 'rename-file)
                  (lambda (&rest _) (ert-fail "Preflight allowed a partial move"))))
         (should (lispm-finder--drag "Alpha")))
       (should (string-match-p "Beta" (cadr alert)))
       (should (equal (lispm-finder-drop-test--contents "Box/Beta") "original"))
       (should (equal (lispm-finder--selection-names) '("Alpha" "Beta")))))))

(ert-deftest lispm-finder-drop-test-rollback-never-overwrites ()
  "Recover completed moves or identify a file that could not be restored."
  (dolist (occupied '(nil t))
    (lispm-finder-drop-test--run
     (lambda ()
       (let ((lispm-finder-drag-function #'lispm-finder-drop-test--hover)
             (rename (symbol-function 'rename-file))
             alert)
         (cl-letf (((symbol-function 'lispm-ui-alert)
                    (lambda (&rest args) (setq alert args)))
                   ((symbol-function 'rename-file)
                    (lambda (source target &optional overwrite)
                      (should-not overwrite)
                      (if (string-equal (file-name-nondirectory source) "Beta")
                          (progn
                            (when occupied (with-temp-file "Alpha" (insert "new")))
                            (signal 'file-error '("simulated")))
                        (funcall rename source target nil)))))
           (should (lispm-finder--drag "Alpha")))
         (should alert)
         (should (equal (lispm-finder-drop-test--contents "Beta") "beta"))
         (should-not (file-exists-p "Box/Beta"))
         (if occupied
             (progn
               (should (equal (lispm-finder-drop-test--contents "Alpha") "new"))
               (should (equal (lispm-finder-drop-test--contents "Box/Alpha") "alpha"))
               (should (string-match-p "Alpha" (nth 3 alert))))
           (should (equal (lispm-finder-drop-test--contents "Alpha") "alpha"))
           (should-not (file-exists-p "Box/Alpha"))))))))

(ert-deftest lispm-finder-drop-test-exclude-invalid-destinations ()
  "Never move into a selected folder, an application or a link."
  (lispm-finder-drop-test--run
   (lambda ()
     (let ((sources (lispm-finder--drop-source-ids '("Box") lispm-finder--directory)))
       (dolist (name '("Alpha" "Box" "." ".." "../Nested"))
         (should-not (lispm-finder--drop-folder-id name sources)))
       (should-not (lispm-finder--drop-folder-id "Nested" '(("Box" 1 other-volume))))
       (cl-letf (((symbol-function 'file-writable-p) #'ignore))
         (should-not (lispm-finder--drop-folder-id "Nested" sources)))
       (let ((lispm-finder-bundle-p-function #'always))
         (should-not (lispm-finder--drop-folder-id "Nested" sources)))
       (unless (eq system-type 'windows-nt)
         (make-symbolic-link "Nested" "Alias")
         (make-symbolic-link "Missing" "Nested/Box")
         (lispm-finder-refresh)
         (should-not (lispm-finder--drop-folder-id "Alias" sources))
         (should-error (lispm-finder--drop-plan
                        sources "Nested" (lispm-finder--drop-folder-id "Nested" sources))
                       :type 'lispm-finder-drop-conflict))))))

(ert-deftest lispm-finder-drop-test-stale-source-or-folder ()
  "Reject a folder or source replaced during a drag."
  (dolist (name '("Alpha" "Box"))
    (lispm-finder-drop-test--run
     (lambda ()
       (let ((lispm-finder-drag-function
              (lambda (icon label event hover)
                (prog1 (lispm-finder-drop-test--hover icon label event hover)
                  (rename-file name "Old")
                  (if (equal name "Box") (make-directory name)
                    (with-temp-file name (insert "replacement"))))))
             alert)
         (cl-letf (((symbol-function 'lispm-ui-alert)
                    (lambda (&rest args) (setq alert args))))
           (should (lispm-finder--drag "Alpha")))
         (should alert)
         (should (file-exists-p "Alpha"))
         (should-not (file-exists-p "Box/Alpha"))
         (should (file-exists-p "Beta")))))))

(ert-deftest lispm-finder-drop-test-cleanup-and-invalidated-selection ()
  "Restore the highlight after interruption and reject a changed selection."
  (lispm-finder-drop-test--run
   (lambda ()
     (let* ((label (lispm-finder--grid-position "Box" t))
            (lispm-finder-drag-function
             (lambda (icon text event hover)
               (lispm-finder-drop-test--hover icon text event hover)
               (signal 'file-error '("interrupted")))))
       (should-error (lispm-finder--drag "Alpha") :type 'file-error)
       (should (eq (get-text-property label 'face) 'lispm-finder-label)))
     (let ((lispm-finder-drag-function
            (lambda (icon text event hover)
              (prog1 (lispm-finder-drop-test--hover icon text event hover)
                (lispm-finder--select "Beta")))))
       (should (lispm-finder--drag "Alpha"))
       (should (equal (lispm-finder--selection-names) '("Beta")))
       (should (file-exists-p "Alpha"))
       (should (file-exists-p "Beta"))))))

(ert-deftest lispm-finder-drop-test-cancel-click-miss-and-trash ()
  "Distinguish a click from rejection, provide guidance and commit once."
  (lispm-finder-drop-test--run
   (lambda ()
     (let* ((result nil)
            (lispm-finder-drag-function (lambda (&rest _) result))
            hints trashed)
       (cl-letf (((symbol-function 'message)
                  (lambda (fmt &rest args) (push (apply #'format fmt args) hints)))
                 ((symbol-function 'lispm-finder-move-to-trash)
                  (lambda () (push (lispm-finder--selection-names) trashed))))
         (should-not (lispm-finder--drag "Alpha"))
         (dolist (outcome '(cancel miss miss-no-trash))
           (setq result outcome)
           (should (lispm-finder--drag "Alpha")))
         (should (string-match-p "M-DEL" (car hints)))
         (should-not trashed)
         (setq result 'trash)
         (should (lispm-finder--drag "Alpha"))
         (should (equal trashed '(("Alpha" "Beta"))))
         (rename-file "Alpha" "Old")
         (should (lispm-finder--drag "Alpha"))
         (should (equal trashed '(("Alpha" "Beta")))))))))

(ert-deftest lispm-finder-drop-test-batch-trash-stops-on-replacement ()
  "Do not trash a name replaced while an earlier item was being discarded."
  (lispm-finder-drop-test--run
   (lambda ()
     (let* (trashed (changes 0)
           (lispm-finder-trash-changed-function (lambda () (cl-incf changes))))
       (cl-letf (((symbol-function 'move-file-to-trash)
                  (lambda (path &rest _)
                    (push (file-name-nondirectory path) trashed)
                    (rename-file path "Discarded")
                    (rename-file "Beta" "Saved")
                    (with-temp-file "Beta" (insert "replacement")))))
         (should-error (lispm-finder-move-to-trash) :type 'user-error))
       (should (equal trashed '("Alpha")))
       (should (= changes 1))
       (should (equal (lispm-finder--selection-names) '("Beta")))
       (should (equal (lispm-finder-drop-test--contents "Beta") "replacement"))
       (should (equal (lispm-finder-drop-test--contents "Saved") "beta"))))))

(provide 'lispm-finder-drop-test)
;;; lispm-finder-drop-test.el ends here
