;;; lispm-desktop-settings-updates.el --- Updates for Settings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-settings.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-update)
(require 'lispm-desktop-emacs)
(require 'lispm-desktop-store)
(require 'lispm-desktop-loading)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-settings-preferences "settings/lispm-desktop-settings-preferences")

(declare-function lispm-desktop-settings-category "lispm-desktop-settings" (panel))
(declare-function lispm-desktop-settings--buffer-name "lispm-desktop-settings" (category))

(defun lispm-desktop-settings--when (time)
  "Return TIME as the Software Update panel tells it: today at 23:50, or
on a day before, 18 October 2026 at 09:12."
  (if (equal (format-time-string "%F" time) (format-time-string "%F"))
      (lispm-desktop-format-time "today at %H:%M" time)
    (lispm-desktop-format-time "%-d %B %Y at %H:%M" time)))

(defun lispm-desktop-settings--truncate (text width)
  "Return TEXT cut to WIDTH characters, an ellipsis standing for the rest."
  (truncate-string-to-width text width nil nil "…"))

(defvar lispm-desktop-settings--update-loading nil
  "The loading Software Update's check is, while it runs.")

(defun lispm-desktop-settings--update-loading ()
  "Show the watch on the pointer over the control panel of Software Update
while it checks."
  (cond ((and (lispm-desktop-update-checking-p) (not lispm-desktop-settings--update-loading))
         (setq lispm-desktop-settings--update-loading
               (lispm-desktop-loading-start
                (lispm-desktop-settings--buffer-name (lispm-desktop-settings-category 'update)))))
        ((and (not (lispm-desktop-update-checking-p)) lispm-desktop-settings--update-loading)
         (lispm-desktop-loading-stop lispm-desktop-settings--update-loading)
         (setq lispm-desktop-settings--update-loading nil))))

(defun lispm-desktop-settings--update-kept (kept)
  "Insert the warning and Clean button for KEPT checkouts blocking updates."
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Local changes prevent updating; clean them before updating."))
  (dolist (result kept)
    (insert (lispm-desktop-settings--indent)
            (propertize (lispm-desktop-update-title result) 'face 'bold))
    (when-let* ((reason (plist-get result :reason)))
      (insert (propertize (concat " — " (lispm-desktop-tr reason)) 'face 'shadow)))
    (insert "\n"))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button
   (lispm-desktop-tr "Clean…") #'lispm-desktop-update-clean-with-agent
   (lispm-desktop-tr "Start an agent task to inspect and clean local changes"))
  (insert "  "
          (propertize (lispm-desktop-tr "starts an agent task to clean local changes")
                      'face 'shadow)
          "\n"))

(defun lispm-desktop-settings--update-status ()
  "Insert what Software Update is doing, or found last: a line telling it,
or a line an update, Restart to Update after them."
  (let* ((updates (lispm-desktop-update-updates))
         (pending (append updates (lispm-desktop-update-restarts)))
         (kept (lispm-desktop-update-kept-releases))
         (failed (seq-filter (lambda (result) (eq (plist-get result :state) 'failed))
                             (lispm-desktop-update-results)))
         (checked (lispm-desktop-update-last-check)))
    (cond
     ((lispm-desktop-update-checking-p)
      (lispm-desktop-settings--note (lispm-desktop-tr "Checking for updates…")))
     (pending
      (dolist (update pending)
        (let* ((changes (plist-get update :changes))
               (head (if changes
                         (lispm-desktop-tr-n "%s, %d change" "%s, %d changes" (length changes)
                                             (lispm-desktop-update-title update) (length changes))
                       (lispm-desktop-update-title update))))
          (insert (lispm-desktop-settings--indent) (propertize head 'face 'bold))
          (when changes
            (insert (propertize (concat ": " (lispm-desktop-settings--truncate
                                              (car changes) (max 10 (- 58 (length head)))))
                                'face 'shadow)))
          (insert "\n")))
      (insert (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button (lispm-desktop-tr "Restart to Update") #'lispm-desktop-update-restart
                                      (lispm-desktop-tr "Restart LispM, installing the updates as it quits"))
      (insert "  " (propertize (cond ((lispm-desktop-update-needs-installer-p)
                                      (lispm-desktop-tr "install.sh remakes LispM.app"))
                                     ((lispm-desktop-update-installs-on-quit-p)
                                      (lispm-desktop-tr "or as LispM quits"))
                                     (t (lispm-desktop-tr "or later, from here")))
                               'face 'shadow)
              "\n")
      (when kept
        (insert "\n")
        (lispm-desktop-settings--update-kept kept)))
     (kept
      (lispm-desktop-settings--update-kept kept))
     (failed
      (dolist (result failed)
        (lispm-desktop-settings--note
         (lispm-desktop-settings--truncate (lispm-desktop-tr "%s could not be checked: %s"
                                                             (plist-get result :name)
                                                             (lispm-desktop-tr (plist-get result :reason)))
                                           64))))
     (checked
      (lispm-desktop-settings--paragraph (lispm-desktop-tr "LispM is up to date; checked %s."
                                                           (lispm-desktop-settings--when checked))))
     (t (lispm-desktop-settings--note (lispm-desktop-tr "Not checked yet."))))))

(defun lispm-desktop-settings--show-store-updates ()
  "Show the App Store's Updates."
  (lispm-desktop-store-show)
  (lispm-desktop-store-show-category 'updates))

(defun lispm-desktop-settings--applications ()
  "Insert the part of the Software Update panel about the App Store's
applications and extensions: whether their updates install by
themselves, and which wait."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Applications"))
  (lispm-desktop-settings--check-box
   (lispm-desktop-tr "Update applications automatically") lispm-desktop-store-update-automatically
   (lambda () (lispm-desktop-settings--save 'lispm-desktop-store-update-automatically
                                            (not lispm-desktop-store-update-automatically)))
   (if lispm-desktop-store-update-automatically
       (lispm-desktop-tr "when LispM is idle, an application once closed")
     (lispm-desktop-tr "they wait in the App Store")))
  (if-let* ((updates (lispm-desktop-store-updates)))
      (progn
        (insert (lispm-desktop-settings--indent)
                (lispm-desktop-tr "%s can be updated" (lispm-desktop-store--update-names updates)) "  ")
        (lispm-desktop-settings--button (lispm-desktop-tr "Show Updates") #'lispm-desktop-settings--show-store-updates
                                        (lispm-desktop-tr "Show them in the App Store's Updates"))
        (insert "\n"))
    (lispm-desktop-settings--paragraph (lispm-desktop-tr "The applications from the App Store are up to date."))))

(defun lispm-desktop-settings--rollback-update ()
  "Confirm and schedule rolling back the last Software Update."
  (when (if (and (not noninteractive)
                 (fboundp 'lispm-ui-popup-available-p)
                 (lispm-ui-popup-available-p)
                 (fboundp 'lispm-ui-alert))
            (eq (lispm-ui-alert
                 'caution
                 (lispm-desktop-tr "Roll back to the previous LispM version and restart?")
                 `((,(lispm-desktop-tr "Cancel") cancel cancel)
                   (,(lispm-desktop-tr "Restart") rollback default)))
                'rollback)
          (y-or-n-p (lispm-desktop-tr "Roll back to the previous LispM version and restart?")))
    (lispm-desktop-update-rollback)))

(defun lispm-desktop-settings--update-recovery ()
  "Insert rollback and skipped-update controls in the Software Update panel."
  (let ((suppressed (lispm-desktop-update-suppressed-releases))
        (rollback-p (lispm-desktop-update-rollback-available-p)))
    (when suppressed
      (insert "\n")
      (lispm-desktop-settings--note
       (lispm-desktop-tr "A previous update failed to start and was rolled back."))
      (insert (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button
       (lispm-desktop-tr "Retry Update") #'lispm-desktop-update-retry-suppressed
       (lispm-desktop-tr "Clear the skipped version and check for updates again"))
      (insert "\n"))
    (when rollback-p
      (insert "\n" (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button
       (lispm-desktop-tr "Roll Back Last Update…") #'lispm-desktop-settings--rollback-update
       (lispm-desktop-tr "Restore the previous version and restart LispM"))
      (insert "\n"))))

(defun lispm-desktop-settings--update ()
  "Insert the Software Update panel: Update Now, what it found, how it
checks and installs by itself, and what is installed."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Software Update"))
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Checks for new versions of LispM and of the App Store's applications."))
  (lispm-desktop-settings--icon-button "software-update-32" (lispm-desktop-tr "Update Now") #'lispm-desktop-update-now
                                       (lispm-desktop-tr "Check for updates now"))
  (lispm-desktop-settings--update-status)
  (lispm-desktop-settings--update-recovery)
  (lispm-desktop-settings--heading (lispm-desktop-tr "Automatic Updates"))
  (lispm-desktop-settings--check-box
   (lispm-desktop-tr "Check for updates automatically") lispm-desktop-update-check-automatically
   (lambda () (lispm-desktop-settings--save 'lispm-desktop-update-check-automatically
                                            (not lispm-desktop-update-check-automatically))))
  (insert (lispm-desktop-settings--indent) (lispm-desktop-settings--indent))
  (lispm-desktop-settings--radio-button (lispm-desktop-tr "Every day") (eq lispm-desktop-update-schedule 'daily)
                                        (lambda () (lispm-desktop-settings--save 'lispm-desktop-update-schedule 'daily))
                                        (lispm-desktop-tr "Check once a day"))
  (insert "   ")
  (lispm-desktop-settings--radio-button (lispm-desktop-tr "Every week") (eq lispm-desktop-update-schedule 'weekly)
                                        (lambda () (lispm-desktop-settings--save 'lispm-desktop-update-schedule 'weekly))
                                        (lispm-desktop-tr "Check once a week"))
  (insert "\n")
  (lispm-desktop-settings--check-box
   (lispm-desktop-tr "Ask me before installing updates") (not lispm-desktop-update-install-automatically)
   (lambda () (lispm-desktop-settings--save 'lispm-desktop-update-install-automatically
                                            (not lispm-desktop-update-install-automatically)))
   (if lispm-desktop-update-install-automatically
       (lispm-desktop-tr "else, as LispM quits")
     (lispm-desktop-tr "they wait for Restart")))
  (lispm-desktop-settings--heading (lispm-desktop-tr "Release Channel"))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--radio-button
   (lispm-desktop-tr "Stable") (eq lispm-desktop-update-channel 'stable)
   (lambda ()
     (lispm-desktop-settings--save 'lispm-desktop-update-channel 'stable)
     (lispm-desktop-update-set-channel 'stable))
   (lispm-desktop-tr "Tested releases only"))
  (insert "   ")
  (lispm-desktop-settings--radio-button
   (lispm-desktop-tr "Beta") (eq lispm-desktop-update-channel 'beta)
   (lambda ()
     (lispm-desktop-settings--save 'lispm-desktop-update-channel 'beta)
     (lispm-desktop-update-set-channel 'beta))
   (lispm-desktop-tr "Pre-releases before stable"))
  (insert "\n")
  (lispm-desktop-settings--applications)
  (lispm-desktop-settings--heading (lispm-desktop-tr "Installed"))
  (let ((kept (seq-filter (lambda (result) (eq (plist-get result :state) 'kept))
                          (lispm-desktop-update-results))))
    (pcase-dolist (`(,name ,directory ,version) (lispm-desktop-update-installed))
      (insert (lispm-desktop-settings--indent) name
              (propertize " " 'display `(space :align-to (,(lispm-desktop-px 150))))
              (or version "?"))
      (when-let* ((result (seq-find (lambda (result) (equal (plist-get result :directory) directory)) kept)))
        (insert "  " (propertize (lispm-desktop-tr "left as it is: %s" (lispm-desktop-tr (plist-get result :reason))) 'face 'shadow)))
      (insert "\n")))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Show Log") #'lispm-desktop-update-show-log
                                  (lispm-desktop-tr "List the updates ready, and what Software Update installed"))
  (insert "\n"))

(defun lispm-desktop-settings--emacs-note (build)
  "Return the note after the radio button of BUILD, a build of Emacs
install.sh offers."
  (let ((major (plist-get build :major)))
    (cond ((eql major emacs-major-version) (lispm-desktop-tr "running now"))
          ((plist-get build :development)
           (if-let* ((date (lispm-desktop-emacs-build-date build)))
               (lispm-desktop-tr "experimental, built %s" date)
             (lispm-desktop-tr "experimental")))
          (t (lispm-desktop-tr "the default")))))

(defun lispm-desktop-settings--emacs-status ()
  "Insert where switching Emacs stands: a download's progress and Cancel,
Restart to Switch once ready, or why it could not be."
  (let ((target (lispm-desktop-emacs-target)))
    (cond
     ((lispm-desktop-emacs-staging-p)
      (let ((name (lispm-desktop-emacs-name target))
            (progress (lispm-desktop-emacs-progress)))
        (insert (lispm-desktop-settings--indent)
                (propertize (if (and progress (< progress 100))
                                (lispm-desktop-tr "Downloading %s… %d%%" name (floor progress))
                              (lispm-desktop-tr "Making LispM.app of %s…" name))
                            'face 'shadow)
                "  ")
        (lispm-desktop-settings--button (lispm-desktop-tr "Cancel") #'lispm-desktop-emacs-cancel
                                        (lispm-desktop-tr "Stop, and stay on this Emacs"))
        (insert "\n")))
     ((lispm-desktop-emacs-staged)
      (insert (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button (lispm-desktop-tr "Restart to Switch") #'lispm-desktop-emacs-restart
                                      (lispm-desktop-tr "Quit LispM, switch LispM.app to it, and open it again"))
      (insert "  " (propertize (lispm-desktop-tr "%s is ready" (lispm-desktop-emacs-name target)) 'face 'shadow) "\n"))
     (lispm-desktop-emacs-problem
      (lispm-desktop-settings--paragraph
       (lispm-desktop-tr "It could not be made ready: %s" lispm-desktop-emacs-problem))))))

(defun lispm-desktop-settings--emacs-kernel ()
  "Insert the Kernel panel's Emacs Kernel group: the Emacs LispM runs on,
which LispM.app switches."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Emacs Kernel"))
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "LispM runs on %s." (lispm-desktop-emacs-name emacs-major-version emacs-version)))
  (if (not (lispm-desktop-emacs-app))
      (lispm-desktop-settings--paragraph
       (lispm-desktop-tr "Only LispM.app switches its Emacs; in an Emacs of your own, install another yourself."))
    (let ((chosen (or (lispm-desktop-emacs-target) emacs-major-version)))
      (dolist (build (lispm-desktop-emacs-builds))
        (let ((major (plist-get build :major)))
          (lispm-desktop-settings--radio
           (lispm-desktop-emacs-name major (plist-get build :version)) (eql major chosen)
           (lambda () (lispm-desktop-emacs-stage major))
           (lispm-desktop-settings--emacs-note build)))))
    (lispm-desktop-settings--emacs-status)
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "Switching downloads the other Emacs, keeps LispM.app as it is in ~/.lispm/backup, puts the new one in its place, and restarts LispM."))
    (when-let* ((backup (lispm-desktop-emacs-backup)))
      (lispm-desktop-settings--paragraph
       (lispm-desktop-tr "Kept: LispM.app on %s, to switch back to at once."
                         (lispm-desktop-emacs-name (plist-get backup :major)))))))

(provide 'lispm-desktop-settings-updates)
;;; lispm-desktop-settings-updates.el ends here
