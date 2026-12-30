;;; lispm-desktop-watchdog-targets.el --- Targets for Watchdog  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-watchdog.el.

;;; Code:

(require 'seq)

(declare-function lispm-watchdog-suppressed-file "lispm-desktop-watchdog" (&optional profile-dir))
(declare-function lispm-watchdog--canonical-dir "lispm-desktop-watchdog" (directory))
(declare-function lispm-watchdog--write-eld "lispm-desktop-watchdog" (file data &optional header))
(declare-function lispm-watchdog-suppressed-targets "lispm-desktop-watchdog" (&optional profile-dir))

(defun lispm-watchdog-unsuppress-components (components &optional profile-dir)
  "Clear suppression entries only for directories present in COMPONENTS."
  (let ((existing (lispm-watchdog-suppressed-targets profile-dir)))
    (when existing
      (let* ((dirs (mapcar (lambda (comp)
                             (lispm-watchdog--canonical-dir (plist-get comp :directory)))
                           components))
             (remaining (seq-remove (lambda (entry) (member (car entry) dirs)) existing)))
        (if remaining
            (lispm-watchdog--write-eld
             (lispm-watchdog-suppressed-file profile-dir)
             remaining
             ";; Revisions suppressed after automatic update rollback.")
          (lispm-watchdog-clear-suppressed profile-dir))
        remaining))))

(defun lispm-watchdog-target-suppressed-p (directory target &optional profile-dir)
  "Return non-nil when TARGET revision for DIRECTORY is suppressed."
  (when-let* ((targets (lispm-watchdog-suppressed-targets profile-dir))
              ((and (stringp directory) (stringp target) (file-exists-p directory))))
    (let* ((key (lispm-watchdog--canonical-dir directory))
           (entry (assoc key targets)))
      (and entry (equal (cdr entry) target)))))

(defun lispm-watchdog-clear-suppressed (&optional profile-dir)
  "Clear suppressed rollback targets under PROFILE-DIR."
  (let ((file (lispm-watchdog-suppressed-file profile-dir)))
    (when (file-exists-p file)
      (delete-file file))))

(provide 'lispm-desktop-watchdog-targets)
;;; lispm-desktop-watchdog-targets.el ends here
