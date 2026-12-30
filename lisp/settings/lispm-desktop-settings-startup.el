;;; lispm-desktop-settings-startup.el --- Startup for Settings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-settings.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-kernel)
(require 'lispm-desktop-startup)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-settings-models "settings/lispm-desktop-settings-models")
(require 'lispm-desktop-settings-preferences "settings/lispm-desktop-settings-preferences")

(declare-function lispm-desktop-settings--when "settings/lispm-desktop-settings-updates" (time))
(declare-function lispm-desktop-settings--truncate "settings/lispm-desktop-settings-updates" (text width))
(declare-function lispm-desktop-settings--emacs-kernel "settings/lispm-desktop-settings-updates" ())
(defvar lispm-sandbox-levels)
(defvar lispm-services)
(declare-function lispm-desktop-settings-refresh-kernel "lispm-desktop-settings" ())
(declare-function lispm-sandbox-level-name "lispm-sandbox" (level))
(declare-function lispm-service-name "lispm-services" (id))
(declare-function lispm-service-description "lispm-services" (id))
(declare-function lispm-service-level "lispm-services" (id))
(declare-function lispm-service-managed-p "lispm-services" (id))
(declare-function lispm-service-set-level "lispm-services" (id level &optional save))

(defvar lispm-desktop-settings--kernel-timer nil
  "Timer drawing the Kernel panel again while it tells how far lispm-kernel is.")

(defvar lispm-desktop-settings--kernel-timer-deadline nil
  "Float-time deadline of `lispm-desktop-settings--kernel-timer'.")

(defun lispm-desktop-settings--kernel-later (&optional delay)
  "Draw the Kernel panel again after DELAY seconds (default 0.5), while shown."
  (let* ((secs (or delay 0.5))
         (target (+ (float-time) secs)))
    (when (or (not (timerp lispm-desktop-settings--kernel-timer))
              (null lispm-desktop-settings--kernel-timer-deadline)
              (< target lispm-desktop-settings--kernel-timer-deadline))
      (when (timerp lispm-desktop-settings--kernel-timer)
        (cancel-timer lispm-desktop-settings--kernel-timer))
      (setq lispm-desktop-settings--kernel-timer-deadline target
            lispm-desktop-settings--kernel-timer
            (run-at-time secs nil
                         (lambda ()
                           (setq lispm-desktop-settings--kernel-timer nil
                                 lispm-desktop-settings--kernel-timer-deadline nil)
                           (lispm-desktop-settings-refresh-kernel)))))))

(defun lispm-desktop-settings--kernel-status ()
  "Insert how lispm-kernel stands, and the button doing what can be done
about it; keep drawing it while it changes by itself."
  (pcase (lispm-desktop-kernel-status)
    ('(off)
     (lispm-desktop-settings--paragraph (lispm-desktop-tr "Off: Emacs reads the sessions itself.")))
    ('(draining)
     (lispm-desktop-settings--paragraph (lispm-desktop-tr "Finishing pending work…"))
     (insert "\n" (lispm-desktop-settings--indent))
     (lispm-desktop-settings--button
      (lispm-desktop-tr "Restart")
      (lambda () (message "%s" (lispm-desktop-tr "Finishing pending work…")))
      (lispm-desktop-tr "Finishing pending work…"))
     (insert "\n")
     (lispm-desktop-settings--kernel-later))
    (`(installing ,fraction)
     (lispm-desktop-settings--paragraph
      (if fraction
          (lispm-desktop-tr "Getting what it needs… %d%%" (floor (* 100 fraction)))
        (lispm-desktop-tr "Getting what it needs…")))
     (insert "\n" (lispm-desktop-settings--indent))
     (lispm-desktop-settings--button (lispm-desktop-tr "Show Installer") #'lispm-desktop-needs-show
                                     (lispm-desktop-tr "Show how far the Installer is"))
     (insert "\n")
     (lispm-desktop-settings--kernel-later))
    (`(running ,pid ,since)
     (lispm-desktop-settings--paragraph
      (let ((version (lispm-desktop-kernel-version)))
        (cond ((and pid since version)
               (lispm-desktop-tr "Version %s, running as process %d since %s." version pid
                                 (lispm-desktop-settings--when since)))
              ((and pid since)
               (lispm-desktop-tr "Running as process %d since %s." pid (lispm-desktop-settings--when since)))
              (version (lispm-desktop-tr "Version %s, running." version))
              (t (lispm-desktop-tr "Running.")))))
     (insert "\n" (lispm-desktop-settings--indent))
     (lispm-desktop-settings--button (lispm-desktop-tr "Restart") #'lispm-desktop-kernel-restart
                                     (lispm-desktop-tr "Stop lispm-kernel and start it again"))
     (insert "\n"))
    (`(exited ,why ,at)
     (lispm-desktop-settings--paragraph
      (concat (lispm-desktop-tr "It stopped: %s." why) "  "
              (if (> at (float-time))
                  (lispm-desktop-tr "It starts again by itself %s." (lispm-desktop-settings--when at))
                (lispm-desktop-tr "It starts again by itself once the sidebar reads sessions."))))
     (insert "\n" (lispm-desktop-settings--indent))
     (lispm-desktop-settings--button (lispm-desktop-tr "Restart Now") #'lispm-desktop-kernel-restart
                                     (lispm-desktop-tr "Start lispm-kernel again now"))
     (insert "\n")
     (lispm-desktop-settings--kernel-later))
    (`(stopped ,why)
     (lispm-desktop-settings--paragraph
      (if why
          (lispm-desktop-tr "It does not run: %s." (string-remove-suffix "." why))
        (lispm-desktop-tr "It does not run.")))
     (insert "\n" (lispm-desktop-settings--indent))
     (lispm-desktop-settings--button (lispm-desktop-tr "Try Again") #'lispm-desktop-kernel-restart
                                     (lispm-desktop-tr "Try again to turn lispm-kernel on"))
     (insert "\n"))))

(defun lispm-desktop-settings--kernel ()
  "Insert the Kernel panel: whether LispM Kernel runs LispM's background
work, and how it stands, a change taking effect at once; then the Emacs
LispM runs on, which LispM.app switches."
  (lispm-desktop-settings--heading (lispm-desktop-tr "LispM Kernel"))
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "LispM's own runtime, a Common Lisp program beside Emacs: it reads the agents' sessions in the background, so that Emacs never waits on them."))
  (lispm-desktop-settings--check-box
   (lispm-desktop-tr "Use LispM Kernel") lispm-desktop-kernel
   (lambda () (lispm-desktop-settings--save 'lispm-desktop-kernel (not lispm-desktop-kernel))))
  (insert "\n")
  (lispm-desktop-settings--kernel-status)
  (insert "\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "A change takes effect at once, and nothing needs restarting.  What it lacks, the Installer gets."))
  (insert "\n")
  (let* ((raw-pref (default-value 'lispm-desktop-kernel-experimental-plan))
         (plan-on (lispm-desktop-kernel-experimental-plan-effective-p)))
    (lispm-desktop-settings--check-box
     (lispm-desktop-tr "Experimental: Algebraic Plan IR")
     plan-on
     (lambda ()
       (lispm-desktop-settings--save
        'lispm-desktop-kernel-experimental-plan
        (not plan-on))))
    (if (eq raw-pref 'inherit)
        (progn
          (insert "\n")
          (lispm-desktop-settings--paragraph
           (lispm-desktop-tr "following lispm-kernel default")))
      (insert "\n" (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button
       (lispm-desktop-tr "Follow lispm-kernel Default")
       (lambda ()
         (lispm-desktop-settings--save
          'lispm-desktop-kernel-experimental-plan
          'inherit))
       (lispm-desktop-tr "Stop overriding lispm-kernel-experimental-plan"))
      (insert "\n")))
  (insert "\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Enables algebraic Plan IR, stamp caching, and opt-in agent wave scheduling in lispm-kernel (via LISPM_KERNEL_EXPERIMENTAL_PLAN or --experimental-plan).  Takes effect when lispm-kernel starts or restarts."))
  (pcase (lispm-desktop-kernel-experimental-plan-state)
    ('pending
     (lispm-desktop-settings--kernel-later))
    ('unconfirmed
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "Waiting for lispm-kernel handshake; restart if it stays unresponsive.")))
    ('env-forced
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "LISPM_KERNEL_EXPERIMENTAL_PLAN is set in the environment and keeps Plan IR enabled.")))
    ('launcher-forced
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "Plan IR is enabled by the configured kernel launcher.")))
    ('launcher-blocked
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "The configured kernel launcher did not enable Plan IR.")))
    ('unsupported
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "Experimental Plan IR requires a newer lispm-kernel client.")))
    ('not-activated
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "lispm-kernel started without Plan IR enabled (check the kernel binary or launcher).")))
    ('active
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "Active in lispm-kernel.")))
    ('restart-needed
     (insert "\n")
     (lispm-desktop-settings--paragraph
      (lispm-desktop-tr "Restart lispm-kernel to apply the Experimental Plan IR change."))))
  (lispm-desktop-settings--emacs-kernel))

(defun lispm-desktop-settings--startup-added-p (item)
  "Return non-nil when a startup item of ITEM's name is there already."
  (member (lispm-desktop-startup-item-name item)
          (mapcar #'lispm-desktop-startup-item-name lispm-desktop-startup-items)))

(defun lispm-desktop-settings--startup-add-item (item)
  "Add ITEM, a startup item, after the others.  A service's :sandbox is
the level it then runs at however it starts, kept as its own."
  (when (lispm-desktop-settings--startup-added-p item)
    (user-error (lispm-desktop-tr "There is already a startup item called “%s”")
                (lispm-desktop-startup-item-name item)))
  (when-let* ((id (plist-get item :service)))
    (lispm-service-set-level id (plist-get item :sandbox) t)
    (setq item (lispm-desktop-startup-item-with item :sandbox nil)))
  (lispm-desktop-settings--save 'lispm-desktop-startup-items
                                (append lispm-desktop-startup-items (list item))))

(defun lispm-desktop-settings--startup-offer (item label)
  "Return the menu item labelled LABEL adding ITEM, a startup item: checked,
and not to be chosen, when it is there already."
  (let ((added (lispm-desktop-settings--startup-added-p item)))
    (list :label label :checked (and added t) :enabled (not added)
          :action (lambda () (lispm-desktop-settings--startup-add-item item)))))

(defun lispm-desktop-settings--startup-app-items ()
  "Return the items of the Application submenu of Add…: the applications,
by name."
  (sort (mapcar (pcase-lambda (`(,key . ,properties))
                  (lispm-desktop-settings--startup-offer (list :app key)
                                                         (lispm-desktop-tr (plist-get properties :name))))
                lispm-desktop-apps)
        (lambda (a b) (string-lessp (downcase (plist-get a :label)) (downcase (plist-get b :label))))))

(defun lispm-desktop-settings--startup-service-items ()
  "Return the items of the Service submenu of Add…: each service a package
offers, with a submenu of the sandbox levels it may run at, the one it
has checked."
  (mapcar (pcase-lambda (`(,id . ,_))
            (let ((added (lispm-desktop-settings--startup-added-p (list :service id))))
              (list :label (lispm-service-name id) :checked (and added t) :enabled (not added)
                    :submenu (mapcar (pcase-lambda (`(,level . ,_))
                                       (list :label (lispm-sandbox-level-name level)
                                             :checked (and (lispm-service-managed-p id)
                                                           (eq (lispm-service-level id) level))
                                             :action (lambda ()
                                                       (lispm-desktop-settings--startup-add-item
                                                        (list :service id :sandbox level)))))
                                     lispm-sandbox-levels))))
          lispm-services))

(defun lispm-desktop-settings--startup-add-items ()
  "Return the items of the menu Add… pops up: what LispM can open at
startup, applications and services in submenus of their own."
  (let ((apps (lispm-desktop-settings--startup-app-items)))
    `((:label ,(lispm-desktop-tr "Application") :enabled ,(and apps t) :submenu ,apps)
      (:label ,(lispm-desktop-tr "Document or Folder…") :action lispm-desktop-settings--startup-add-file)
      (:label ,(lispm-desktop-tr "Program, Run in the Background…")
              :action lispm-desktop-settings--startup-add-program)
      ;; Where LispM Agent has services, and a package offers one.
      ,@(when (bound-and-true-p lispm-services)
          `((:label ,(lispm-desktop-tr "Service, in the Sandbox")
                    :submenu ,(lispm-desktop-settings--startup-service-items))))
      separator
      (:label ,(lispm-desktop-tr "Emacs Command…") :action lispm-desktop-settings--startup-add-command))))

(defun lispm-desktop-settings--startup-add-file ()
  "Ask for a document or folder, and open it at startup."
  (lispm-desktop-settings--startup-add-item
   (list :file (abbreviate-file-name (read-file-name (lispm-desktop-tr "Document or folder: ") nil nil t)))))

(defun lispm-desktop-settings--startup-add-program ()
  "Ask for a program, as a shell command, where it runs and its name, and
run it in the background at startup."
  (let ((command (string-trim (read-string (lispm-desktop-tr "Program, as a shell command: ")))))
    (when (string-empty-p command)
      (user-error (lispm-desktop-tr "Type the command running the program")))
    (let* ((directory (abbreviate-file-name
                       (file-name-as-directory
                        (read-directory-name (lispm-desktop-tr "Run it in: ") "~/" nil t))))
           (default (lispm-desktop-startup-program-name command))
           (name (string-trim (read-string (lispm-desktop-tr "Name: ") default))))
      (lispm-desktop-settings--startup-add-item
       `(:program ,command
         ,@(unless (equal directory "~/") (list :directory directory))
         ,@(unless (or (string-empty-p name) (equal name default)) (list :name name)))))))

(defun lispm-desktop-settings--startup-add-command ()
  "Ask for an Emacs command, and call it at startup."
  (lispm-desktop-settings--startup-add-item
   (list :command (intern (completing-read (lispm-desktop-tr "Emacs command: ") obarray #'commandp t)))))

(defun lispm-desktop-settings--startup-add ()
  "Pop up what LispM can open at startup under the button pressed, and add
the one chosen to the startup items, after the others."
  (lispm-desktop-settings--popup-under-button (lispm-desktop-settings--startup-add-items)))

(defun lispm-desktop-settings--startup-items-menu (action)
  "Return a menu of the startup items, by name, calling ACTION with the
index of the one chosen."
  (seq-map-indexed (lambda (item index)
                     (list :label (lispm-desktop-startup-item-name item)
                           :action (lambda () (funcall action index))))
                   lispm-desktop-startup-items))

(defun lispm-desktop-settings--startup-remove ()
  "Pop up the startup items under the button pressed, and take the one
chosen out of them.  What it opened stays open; a program or service it
runs runs on, a service at the sandbox level it has."
  (lispm-desktop-settings--popup-under-button
   (lispm-desktop-settings--startup-items-menu
    (lambda (index)
      (lispm-desktop-settings--save 'lispm-desktop-startup-items
                                    (append (seq-take lispm-desktop-startup-items index)
                                            (seq-drop lispm-desktop-startup-items (1+ index))))))))

(defun lispm-desktop-settings--startup-open ()
  "Pop up the startup items under the button pressed, and open the one
chosen now; a program's or service's output shows."
  (lispm-desktop-settings--popup-under-button
   (lispm-desktop-settings--startup-items-menu
    (lambda (index) (lispm-desktop-startup-open-item (nth index lispm-desktop-startup-items) t)))))

(defun lispm-desktop-settings--startup-toggle (index)
  "Turn the startup item at INDEX off when it is on, on when it is off."
  (lispm-desktop-settings--save
   'lispm-desktop-startup-items
   (seq-map-indexed (lambda (item i)
                      (if (= i index)
                          (lispm-desktop-startup-item-with item :disabled (not (plist-get item :disabled)))
                        item))
                    lispm-desktop-startup-items)))

(defun lispm-desktop-settings--startup-item-note (item)
  "Return what the Startup panel says of ITEM after its name."
  (pcase (lispm-desktop-startup-item-kind item)
    ('app (lispm-desktop-tr "application"))
    ('file (let* ((file (expand-file-name (plist-get item :file)))
                  (in (abbreviate-file-name (file-name-directory (directory-file-name file)))))
             (if (file-directory-p file)
                 (lispm-desktop-tr "folder in %s" in)
               (lispm-desktop-tr "document in %s" in))))
    ;; How it runs first, as the command may be cut short.
    ('program (lispm-desktop-tr "%s: %s"
                                (pcase (lispm-desktop-startup-program-status item)
                                  ('running (lispm-desktop-tr "running"))
                                  (`(exited . ,(and code (pred integerp))) (lispm-desktop-tr "stopped, exit %d" code))
                                  (`(exited . ,_) (lispm-desktop-tr "stopped"))
                                  (_ (lispm-desktop-tr "program")))
                                (plist-get item :program)))
    ('service
     (let ((id (plist-get item :service)))
       (if (not (lispm-desktop-startup-service-p id))
           (lispm-desktop-tr "service, not installed")
         (let ((status (pcase (lispm-desktop-startup-service-status item)
                         ('running (lispm-desktop-tr "running"))
                         (`(exited . ,(and code (pred integerp))) (lispm-desktop-tr "stopped, exit %d" code))
                         (`(failed . ,_) (lispm-desktop-tr "could not start"))
                         (_ (lispm-desktop-tr "service"))))
               (level (lispm-service-level id))
               (description (or (lispm-service-description id) "")))
           (if (eq level 'none)
               (lispm-desktop-tr "%s, no sandbox: %s" status description)
             (lispm-desktop-tr "%s, sandbox %s: %s" status (lispm-sandbox-level-name level) description))))))
    ('command (let ((command (symbol-name (plist-get item :command))))
                (if (equal command (lispm-desktop-startup-item-name item))
                    (lispm-desktop-tr "Emacs command")
                  (lispm-desktop-tr "Emacs command %s" command))))
    (_ (lispm-desktop-tr "names nothing to open"))))

(defun lispm-desktop-settings--startup ()
  "Insert the Startup panel: what LispM starts as, whether the computer
opens it at login, and the startup items LispM opens once started."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Start As"))
  (lispm-desktop-settings--radio (lispm-desktop-tr "Desktop") (eq lispm-desktop-start-as 'desktop)
                                 (lambda () (lispm-desktop-settings--save 'lispm-desktop-start-as 'desktop))
                                 (lispm-desktop-tr "Windows, menus and applications"))
  (lispm-desktop-settings--radio (lispm-desktop-tr "Focus Mode") (eq lispm-desktop-start-as 'terminal)
                                 (lambda () (lispm-desktop-settings--save 'lispm-desktop-start-as 'terminal))
                                 (lispm-desktop-tr "Sessions and a listener, by keyboard"))
  (insert "\n")
  (lispm-desktop-settings--note (lispm-desktop-tr "Takes effect at the next start."))
  (lispm-desktop-settings--heading (lispm-desktop-tr "Login"))
  (if (not (lispm-desktop-startup-login-file))
      (lispm-desktop-settings--paragraph (lispm-desktop-tr "This system gives LispM no way to open at login."))
    (lispm-desktop-settings--check-box
     (lispm-desktop-tr "Open LispM when you log in") (lispm-desktop-startup-login-p)
     (lambda () (lispm-desktop-open-at-login (not (lispm-desktop-startup-login-p)))))
    (lispm-desktop-settings--note
     (lispm-desktop-settings--truncate (lispm-desktop-tr "Opens %s." (lispm-desktop-startup-login-description)) 62))
    (when (eq system-type 'darwin)
      (lispm-desktop-settings--paragraph (lispm-desktop-tr "System Settings lists it in its Login Items."))))
  (lispm-desktop-settings--heading (lispm-desktop-tr "Startup Items"))
  (lispm-desktop-settings--paragraph (lispm-desktop-tr "Opened once LispM has started, in this order:"))
  (if (null lispm-desktop-startup-items)
      (lispm-desktop-settings--note (lispm-desktop-tr "None."))
    (seq-do-indexed
     (lambda (item index)
       (let ((name (lispm-desktop-startup-item-name item)))
         (lispm-desktop-settings--check-box
          name (not (plist-get item :disabled))
          (lambda () (lispm-desktop-settings--startup-toggle index))
          (lispm-desktop-settings--truncate (lispm-desktop-settings--startup-item-note item)
                                            (max 12 (- 54 (length name)))))))
     lispm-desktop-startup-items))
  (insert "\n" (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Add…") #'lispm-desktop-settings--startup-add
                                  (lispm-desktop-tr "Add an application, a document, a program or a command"))
  (when lispm-desktop-startup-items
    (insert " ")
    (lispm-desktop-settings--button (lispm-desktop-tr "Remove…") #'lispm-desktop-settings--startup-remove
                                    (lispm-desktop-tr "Take an item out of the startup items"))
    (insert " ")
    (lispm-desktop-settings--button (lispm-desktop-tr "Open…") #'lispm-desktop-settings--startup-open
                                    (lispm-desktop-tr "Open an item now, or show a program's output")))
  (insert "\n\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "A program or a service runs in the background while LispM runs, a service in the sandbox, and stops as LispM quits; its output is in its own buffer.")))

(provide 'lispm-desktop-settings-startup)
;;; lispm-desktop-settings-startup.el ends here
