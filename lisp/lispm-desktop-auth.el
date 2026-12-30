;;; lispm-desktop-auth.el --- Opening LispM's secrets at the start  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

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

;; LispM Auth keeps LispM's keys encrypted, in a store opened with a
;; password.  The desktop opens it once, at the start, and only when an
;; application about to start declares that it uses secrets: the desktop
;; itself by default, and `lispm' whenever LispM starts.  An ordinary
;; start, of applications that declare nothing, asks for no password and
;; touches none of the encrypted data.
;;
;; An application opened on its own starts LispM out of sight, see
;; lispm-desktop-standalone.el.  Its bundle names it with
;; --lispm-app=KEY, and only that application is judged: an application
;; that declares nothing, as a game does, never shows the password page,
;; nor opens the store.  Without KEY, a start out of sight judges
;; nothing, which is safer than asking for every application.
;;
;; What the desktop declares is a declaration of LispM Auth's
;; (`lispm-auth-set-app-requires-password'), kept with the store, not
;; here: Control Panels changes it, and the desktop reads it at the next
;; start.  LispM itself always declares, and Control Panels cannot revoke
;; that; LispM's own start and Focus Mode call
;; `lispm-desktop-auth-start-lispm' for it.
;;
;; LispM Auth is a system component, installed by the desktop's dependency
;; bootstrap.  Its service is installed from the client's pinned release.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-i18n)

(declare-function lispm-auth-install-service "lispm-auth" (&optional archive))
(declare-function lispm-auth-service-program "lispm-auth" ())
(declare-function lispm-auth--service-program "lispm-auth" ())
(declare-function lispm-auth-service-platform "lispm-auth" ())
(declare-function lispm-auth--service-platform "lispm-auth" ())
(defvar lispm-auth-service-program)
(declare-function lispm-auth-app-requires-password-p "lispm-auth" (app))
(declare-function lispm-auth-start-app "lispm-auth" (app))
(declare-function lispm-auth-start-apps "lispm-auth" (apps))
(declare-function lispm-auth-store-exists-p "lispm-auth" ())
(declare-function lispm-auth-locked-p "lispm-auth" ())
(declare-function lispm-auth-unlock-window "lispm-auth" ())
(declare-function lispm-auth--auto-lock "lispm-auth" ())
(declare-function lispm-auth-reset-store "lispm-auth" (&optional confirm))
(declare-function lispm-auth-set-app-requires-password "lispm-auth" (app required))
(declare-function lispm-auth-page-logo-file "lispm-auth" ())
(declare-function lispm-auth--page-logo-file "lispm-auth" ())
(declare-function lispm-auth-page-read "lispm-auth" (prompt confirm message))
(declare-function lispm-auth-page-redraw "lispm-auth" (page))
(declare-function lispm-auth--page-redraw "lispm-auth" (page))
(declare-function lispm-auth-page-windowed-p "lispm-auth" (page))
(declare-function lispm-auth--page-windowed-p "lispm-auth" (page))
(declare-function lispm-auth-read-password "lispm-auth" (prompt &optional confirm))
(declare-function lispm-auth--read-password "lispm-auth" (prompt &optional confirm))
(declare-function lispm-terminal-p "lispm-terminal" (&optional frame))
(declare-function lispm-desktop-started-as-terminal-p "lispm-desktop-start-as" ())
(declare-function lispm-desktop-apps-screen "lispm-desktop-apps" (&optional frame))
(declare-function lispm-desktop-apps-hidden-p "lispm-desktop-apps" (&optional screen))
(declare-function lispm-auth-dialog-minibuffer-window "lispm-auth" (&optional screen))
(declare-function lispm-auth--dialog-minibuffer-window "lispm-auth" (&optional screen))
(declare-function lispm-desktop-coherence--minibuffer "lispm-desktop-coherence" (screen))
(declare-function lispm-desktop-platinum-scroll-sync "lispm-desktop-platinum-scroll" ())
(declare-function lispm-desktop-assistant-ensure-progress "lispm-desktop-assistant" (&optional status))
(declare-function lispm-desktop-assistant-confirm-update "lispm-desktop-assistant" (template &rest args))
(declare-function lispm-desktop-assistant--visible-p "lispm-desktop-assistant" ())
(declare-function lispm-desktop-assistant--package-message "lispm-desktop-assistant" (original format-string &rest args))
(declare-function lispm-desktop-assistant--tr-status "lispm-desktop-assistant" (status &rest args))
(defvar lispm-auth-service-directory)
(defvar lispm-auth-service-version)
(defvar lispm-desktop-console--quiet)
(defvar lispm-auth-page-logo)
(defvar lispm-auth-page-window-draw-function)
(defvar lispm-auth-page-window-event-function)
(defvar lispm-auth-page-windowed)
(defvar lispm-auth-force-fullscreen)
(defvar lispm-auth--force-fullscreen)
(defvar lispm-auth-translate-function)
(defvar lispm-auth-hidden-predicate)
(defvar lispm-auth-terminal-mode-predicate)
(defvar lispm-auth-screen-frame-function)
(defvar lispm-auth-minibuffer-frame-function)
(defvar lispm-auth-window-sync-functions)
(defvar lispm-auth-dialog-frame-predicate)
(defvar lispm-auth-dialog-frame-parameters)
(defvar lispm-auth-windowed-frame-predicate)
(defvar lispm-auth-auto-lock-hook)
(defvar lispm--auth-started)
(defvar lispm-desktop--screen)
(defvar lispm-desktop-auth--locking nil
  "Non-nil while `lispm-desktop-auth--lock-screen' is active.")
(defvar lispm-desktop-auth--background-lock nil
  "Non-nil while `lispm-desktop-auth--lock-screen' locked in the background.")
(defvar lispm-desktop-auth--prompting nil
  "Non-nil while LispM Auth is reading a password interactively.")
(defconst lispm-desktop-auth--directory
  (file-name-directory
   (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "The desktop's directory, a checkout of lispm-desktop.")

(define-error 'lispm-desktop-auth-cancelled
  "LispM Auth store was not opened; startup cancelled"
  'user-error)

(defconst lispm-desktop-auth--messages
  (list (lispm-desktop-tr-noop "Current password")
        (lispm-desktop-tr-noop "New password")
        (lispm-desktop-tr-noop "Enter it again")
        (lispm-desktop-tr-noop "LispM password")
        (lispm-desktop-tr-noop "Enter the new password again:")
        (lispm-desktop-tr-noop "LispM password:")
        (lispm-desktop-tr-noop "New LispM password:")
        (lispm-desktop-tr-noop "Choose a password for %s's secrets.  It is asked for at each start.")
        (lispm-desktop-tr-noop "Return verifies the current password.")
        (lispm-desktop-tr-noop "Return confirms")
        (lispm-desktop-tr-noop "Esc cancels")
        (lispm-desktop-tr-noop "C-r resets the store")
        (lispm-desktop-tr-noop "Type the password.")
        (lispm-desktop-tr-noop "The passwords do not match.  Try again.")
        (lispm-desktop-tr-noop "Wrong password.  Try again (%d of %d).")
        (lispm-desktop-tr-noop "Permanently delete all encrypted API keys and secrets in LispM Auth (conversations and files are untouched; keys must be entered again)?")
        (lispm-desktop-tr-noop "Type RESET to confirm deleting all LispM Auth secrets:")
        (lispm-desktop-tr-noop "LispM Auth: store reset cancelled.")
        (lispm-desktop-tr-noop "LispM Auth: the secret store has been reset."))
  "Messages shown by LispM Auth's password page.")

(defun lispm-desktop-auth--tr (message &rest args)
  "Translate MESSAGE with ARGS in the desktop's catalog."
  (cond
   ((and (equal message "Return opens the store.") (null args))
    (lispm-desktop-tr "Return unlocks LispM."))
   ((and (stringp message) (null args)
         (string-match "\\`Wrong password\\.  Try again (\\([0-9]+\\) of \\([0-9]+\\))\\.\\'"
                       message))
    (lispm-desktop-tr "Wrong password.  Try again (%d of %d)."
                      (string-to-number (match-string 1 message))
                      (string-to-number (match-string 2 message))))
   (t
    (apply #'lispm-desktop-tr message args))))

(defun lispm-desktop-auth--clear-echo ()
  "Clear echoed keys and any minibuffer message while reading a password."
  (clear-this-command-keys)
  (when (and (not noninteractive) (current-message))
    (let ((message-log-max nil))
      (message nil))))

(defun lispm-desktop-auth--page-resettable-p (page)
  "Return non-nil when PAGE offers `C-r' to reset the store."
  (if (plist-member page :reset)
      (and (plist-get page :reset) t)
    (and (plist-get page :change) t)))

(defun lispm-desktop-auth--patch-legacy-footer (page)
  "Return the localized footer string for legacy Auth PAGE."
  (string-join
   (delq nil
         (list (lispm-desktop-tr "Return confirms")
               (lispm-desktop-tr "Esc cancels")
               (and (plist-get page :change)
                    (lispm-desktop-tr "C-p changes the password"))
               (and (lispm-desktop-auth--page-resettable-p page)
                    (lispm-desktop-tr "C-r resets the store"))))
   "        "))

(defun lispm-desktop-auth--patch-legacy-auth ()
  "Equip an older `lispm-auth' client with translation and echo suppression."
  (unless (or (fboundp 'lispm-auth-translate) (fboundp 'lispm-auth--tr))
    (defalias 'lispm-auth--tr #'lispm-desktop-auth--tr)
    (when (fboundp 'lispm-auth--page-read)
      (advice-add
       'lispm-auth--page-read :around
       (lambda (orig prompt confirm message)
         (let ((echo-keystrokes 0))
           (lispm-desktop-auth--clear-echo)
           (unwind-protect
               (funcall orig prompt confirm
                        (and message (lispm-desktop-auth--tr message)))
             (lispm-desktop-auth--clear-echo))))))
    (when (fboundp 'lispm-auth--page-handle)
      (advice-add
       'lispm-auth--page-handle :before
       (lambda (&rest _) (lispm-desktop-auth--clear-echo))))
    (dolist (fn '(lispm-auth--page-title
                  lispm-auth--page-placeholder
                  lispm-auth--page-prompt))
      (when (fboundp fn)
        (advice-add fn :filter-return #'lispm-desktop-auth--tr)))
    (when (fboundp 'lispm-auth--page-answer)
      (advice-add
       'lispm-auth--page-answer :filter-return
       (lambda (str)
         (if (stringp str)
             (let ((face (get-text-property 0 'face str)))
               (propertize (lispm-desktop-auth--tr (substring-no-properties str))
                           'face face))
           str))))
    (when (fboundp 'lispm-auth--page-footer)
      (advice-add 'lispm-auth--page-footer :override
                  #'lispm-desktop-auth--patch-legacy-footer))
    (when (fboundp 'lispm-auth--page-lines)
      (advice-add
       'lispm-auth--page-lines :filter-return
       (lambda (lines)
         (mapcar (lambda (line)
                   (if (and (stringp line)
                            (equal (substring-no-properties line)
                                   "Encrypted Secrets"))
                       (propertize (lispm-desktop-tr "Encrypted Secrets")
                                   'face (get-text-property 0 'face line))
                     line))
                 lines))))))

(defconst lispm-desktop-auth-hidden-switch "--lispm-hidden"
  "The option LispM is started with to keep its desktop out of sight.
It is `lispm-desktop-standalone-switch'; kept here too, so that this
file does not need the standalone's to load.")

(defconst lispm-desktop-auth-app-switch "--lispm-app"
  "The option an application opened on its own starts LispM with.
Its value, the application's key as `lispm-desktop-apps' names it,
tells LispM Auth which application this start is for.")

(defcustom lispm-desktop-auth-apps '(desktop)
  "Applications the desktop starts that are told it uses secrets.
LispM Auth asks for the store's password at a start when one of these
declares that it uses secrets.  The desktop itself declares by default,
until Control Panels revokes it; LispM always declares, and is opened
when it starts whether or not it is named here, see
`lispm-desktop-auth-start-lispm'."
  :type '(repeat symbol)
  :group 'lispm-desktop)

(defcustom lispm-desktop-auth-lispm-apps '(lispm lispm-agent agent)
  "Keys that name LispM itself when it is opened on its own.
An application opened on its own is judged by its own key, but LispM
Agent always declares that it uses secrets, as LispM does; a bundle
made for it opens LispM's store whichever of these keys it was made
with."
  :type '(repeat symbol)
  :group 'lispm-desktop)

(defun lispm-desktop-auth--service-program ()
  "Resolve the Auth service executable, preferring the public API."
  (if (fboundp 'lispm-auth-service-program)
      (lispm-auth-service-program)
    (lispm-auth--service-program)))

(defun lispm-desktop-auth--service-platform ()
  "Return the Auth service platform triple, preferring the public API."
  (cond
   ((fboundp 'lispm-auth-service-platform) (lispm-auth-service-platform))
   ((fboundp 'lispm-auth--service-platform) (lispm-auth--service-platform))))

(defun lispm-desktop-auth--page-logo-file ()
  "Return the Auth page logo file, preferring the public API."
  (cond
   ((fboundp 'lispm-auth-page-logo-file) (lispm-auth-page-logo-file))
   ((fboundp 'lispm-auth--page-logo-file) (lispm-auth--page-logo-file))))

(defun lispm-desktop-auth--page-redraw (page)
  "Redraw Auth PAGE, preferring the public API."
  (cond
   ((fboundp 'lispm-auth-page-redraw) (lispm-auth-page-redraw page))
   ((fboundp 'lispm-auth--page-redraw) (lispm-auth--page-redraw page))))

(defun lispm-desktop-auth--page-windowed-p (page)
  "Return non-nil when Auth PAGE is windowed, preferring the public API."
  (cond
   ((fboundp 'lispm-auth-page-windowed-p) (lispm-auth-page-windowed-p page))
   ((fboundp 'lispm-auth--page-windowed-p) (lispm-auth--page-windowed-p page))))

(defun lispm-desktop-auth--dialog-minibuffer-window (screen)
  "Return the dialog minibuffer window for SCREEN, preferring the public API."
  (cond
   ((fboundp 'lispm-auth-dialog-minibuffer-window)
    (lispm-auth-dialog-minibuffer-window screen))
   ((fboundp 'lispm-auth--dialog-minibuffer-window)
    (lispm-auth--dialog-minibuffer-window screen))))

(defun lispm-desktop-auth--read-password-fn ()
  "Return the Auth password reader function, preferring the public API."
  (if (fboundp 'lispm-auth-read-password)
      #'lispm-auth-read-password
    #'lispm-auth--read-password))

(defun lispm-desktop-auth--force-fullscreen-p ()
  "Return non-nil when Auth fullscreen unlock is forced."
  (or (bound-and-true-p lispm-auth-force-fullscreen)
      (bound-and-true-p lispm-auth--force-fullscreen)))

(defun lispm-desktop-auth--terminal-mode-p ()
  "Return non-nil when LispM Desktop is running in terminal mode."
  (and (or (and (fboundp 'lispm-desktop-started-as-terminal-p)
                (lispm-desktop-started-as-terminal-p))
           (and (fboundp 'lispm-terminal-p)
                (lispm-terminal-p)))
       t))

(defun lispm-desktop-auth--minibuffer-window (screen)
  "Return the host minibuffer window for standalone Auth dialogs on SCREEN."
  (let ((target (or screen (lispm-desktop-auth--screen))))
    (when (and target (fboundp 'lispm-desktop-coherence--minibuffer))
      (when-let* ((frame (lispm-desktop-coherence--minibuffer target)))
        (and (frame-live-p frame) (minibuffer-window frame))))))

(defun lispm-desktop-auth--sync-window (win)
  "Synchronize Platinum scrollbars on WIN when displaying a password page."
  (when (and (window-live-p win)
             (window-parameter win 'lispm-desktop-platinum-scroll-frame)
             (fboundp 'lispm-desktop-platinum-scroll-sync))
    (lispm-desktop-platinum-scroll-sync)))

(defun lispm-desktop-auth--dialog-frame-p (frame)
  "Return non-nil when FRAME is a Desktop Auth dialog frame."
  (and (framep frame)
       (frame-parameter frame 'lispm-desktop-auth-dialog)
       t))

(defun lispm-desktop-auth--windowed-frame-p (frame)
  "Return non-nil when FRAME requires a windowed Auth dialog."
  (and (framep frame)
       (or (frame-parameter frame 'lispm-desktop-hidden)
           (frame-parameter frame 'lispm-desktop-window)
           (frame-parameter frame 'lispm-desktop-out))
       t))

(defun lispm-desktop-auth--bind-host-hooks ()
  "Bind `lispm-auth' host-integration hooks to Desktop callbacks."
  (setq lispm-auth-translate-function #'lispm-desktop-auth--tr
        lispm-auth-hidden-predicate #'lispm-desktop-auth-started-hidden-p
        lispm-auth-terminal-mode-predicate #'lispm-desktop-auth--terminal-mode-p
        lispm-auth-screen-frame-function #'lispm-desktop-auth--screen
        lispm-auth-minibuffer-frame-function #'lispm-desktop-auth--minibuffer-window
        lispm-auth-dialog-frame-predicate #'lispm-desktop-auth--dialog-frame-p
        lispm-auth-windowed-frame-predicate #'lispm-desktop-auth--windowed-frame-p)
  (when (boundp 'lispm-auth-window-sync-functions)
    (add-hook 'lispm-auth-window-sync-functions #'lispm-desktop-auth--sync-window))
  (when (boundp 'lispm-auth-dialog-frame-parameters)
    (add-to-list 'lispm-auth-dialog-frame-parameters '(lispm-desktop-auth-dialog . t))))

(defun lispm-desktop-auth-ensure ()
  "Load LispM Auth, here or in a checkout beside the desktop's.
Once it is loaded, LispM Auth draws its password pages the way the
desktop does: the pages that set a password, and every page of an
application opened on its own, as a window on LispM's frame; the page
LispM's own start asks the password on fills the window.  Return
non-nil when LispM Auth is loaded."
  (when (or (require 'lispm-auth nil t)
            (let ((directory (seq-find
                              (lambda (dir)
                                (file-exists-p (expand-file-name "lispm-auth.el" dir)))
                              (list (expand-file-name "../runtime/auth"
                                                      lispm-desktop-auth--directory)
                                    (expand-file-name "../lispm-auth"
                                                      lispm-desktop-auth--directory)))))
              (when directory
                (add-to-list 'load-path directory)
                (require 'lispm-auth nil t))))
    (lispm-desktop-auth--bind-host-hooks)
    (lispm-desktop-auth--patch-legacy-auth)
    (when (and (boundp 'lispm-auth-page-logo)
               (or (null lispm-auth-page-logo)
                   (not (and (stringp lispm-auth-page-logo)
                             (file-readable-p lispm-auth-page-logo))))
               (not (lispm-desktop-auth--page-logo-file)))
      (let ((fallback (or (and (fboundp 'lispm-ui-icon-file)
                               (ignore-errors (lispm-ui-icon-file 'lambda)))
                          (expand-file-name "icons/lispm-lambda.png"
                                            lispm-desktop-auth--directory))))
        (when (and (stringp fallback) (file-readable-p fallback))
          (setq lispm-auth-page-logo fallback))))
    (when (boundp 'lispm-auth-page-window-event-function)
      (setq lispm-auth-page-window-event-function
            #'lispm-desktop-auth--setup-page-event))
    (when (fboundp 'lispm-auth--page-read)
      (advice-add 'lispm-auth--page-read :around
                  #'lispm-desktop-auth--around-page-read))
    (when (fboundp 'lispm-auth--page-show)
      (advice-add 'lispm-auth--page-show :around
                  #'lispm-desktop-auth--around-page-show))
    (when (fboundp 'lispm-auth--ensure-process)
      (advice-add 'lispm-auth--ensure-process :before
                  #'lispm-desktop-auth--before-ensure-process))
    (if (boundp 'lispm-auth-auto-lock-hook)
        (add-hook 'lispm-auth-auto-lock-hook
                  #'lispm-desktop-auth--on-auto-lock)
      (when (fboundp 'lispm-auth--auto-lock)
        (advice-add 'lispm-auth--auto-lock :after
                    #'lispm-desktop-auth--on-auto-lock)))
    (when (fboundp 'lispm-auth-store-exists-p)
      (setq lispm-auth-page-window-draw-function
            #'lispm-desktop-auth--setup-page-draw
            ;; An application opened on its own asks for the password in a
            ;; window; LispM's own start asks for it across the window.
            lispm-auth-page-windowed
            (and (lispm-desktop-auth-started-hidden-p) t)))
    t))

(defun lispm-desktop-auth--screen ()
  "Return the desktop's main screen frame, or nil."
  (or (bound-and-true-p lispm-desktop--screen)
      (and (fboundp 'lispm-desktop-apps-screen)
           (lispm-desktop-apps-screen))))

(defun lispm-desktop-auth-started-hidden-p ()
  "Return non-nil when LispM was started with its desktop out of sight,
as for an application opened on its own."
  (let ((screen (lispm-desktop-auth--screen)))
    (if (and (not noninteractive)
             screen
             (frame-live-p screen)
             (fboundp 'lispm-desktop-apps-hidden-p))
        (lispm-desktop-apps-hidden-p screen)
      (and (member lispm-desktop-auth-hidden-switch command-line-args) t))))

(defun lispm-desktop-auth-command-line-app ()
  "Return the application key this start was given with --lispm-app, or nil."
  (let ((arguments command-line-args)
        (app nil))
    (while (and arguments (not app))
      (let ((argument (pop arguments)))
        (cond ((equal argument "--") (setq arguments nil))
              ((string-match "\\`--?lispm-app=\\(.*\\)\\'" argument)
               (when-let* ((value (match-string 1 argument)))
                 (unless (string-empty-p value)
                   (setq app (intern value)))))
              ((equal argument lispm-desktop-auth-app-switch)
               (when-let* ((value (pop arguments)))
                 (unless (string-empty-p value)
                   (setq app (intern value))))))))
    app))

(defun lispm-desktop-auth--switch (switch)
  "Take the application's key off the command line, which
`lispm-desktop-auth-command-line-app' has read already.  This is a
function of `command-switch-alist'."
  ;; The key is given as --lispm-app=KEY; otherwise the next word is it.
  (unless (string-match-p "\\`--?lispm-app=" (or switch ""))
    (pop command-line-args-left)))

(add-to-list 'command-switch-alist
             (cons "-lispm-app" #'lispm-desktop-auth--switch))

(defun lispm-desktop-auth--apps (&optional given)
  "Return the applications this start asks LispM Auth about.
An application opened on its own is GIVEN when passed explicitly, or the
one named with --lispm-app; a start out of sight that names none asks
about none.  Otherwise GIVEN, defaulting to `lispm-desktop-auth-apps'."
  (if (lispm-desktop-auth-started-hidden-p)
      (or given
          (when-let* ((app (lispm-desktop-auth-command-line-app)))
            (list app)))
    (or given lispm-desktop-auth-apps)))

(require 'lispm-desktop-auth-page "auth/lispm-desktop-auth-page")

(defun lispm-desktop-auth--before-ensure-process ()
  "Ensure the Auth service binary is installed before starting its process."
  (unless noninteractive
    (lispm-desktop-auth-ensure-service)))

(defun lispm-desktop-auth--existing-service-program ()
  "Return the newest installed `lispm-auth-service' executable, or nil."
  (when (and (boundp 'lispm-auth-service-directory)
             (stringp lispm-auth-service-directory)
             (file-directory-p lispm-auth-service-directory)
             (or (fboundp 'lispm-auth-service-platform)
                 (fboundp 'lispm-auth--service-platform)))
    (let* ((platform (lispm-desktop-auth--service-platform))
           (versions (and platform
                          (sort (directory-files lispm-auth-service-directory nil
                                                 "\\`v?[0-9]" t)
                                (lambda (a b)
                                  (version-list-<
                                   (or (ignore-errors
                                         (version-to-list (string-remove-prefix "v" b)))
                                       '(0))
                                   (or (ignore-errors
                                         (version-to-list (string-remove-prefix "v" a)))
                                       '(0))))))))
      (seq-some (lambda (ver)
                  (let ((prog (expand-file-name
                               (concat ver "/" platform "/lispm-auth-service")
                               lispm-auth-service-directory)))
                    (and (file-regular-p prog)
                         (file-executable-p prog)
                         prog)))
                versions))))

(defun lispm-desktop-auth-ensure-service ()
  "Install the Auth service when absent, without replacing a configured one."
  (condition-case err
      (lispm-desktop-auth--service-program)
    (lispm-auth-unavailable
     (when lispm-auth-service-program
       (signal (car err) (cdr err)))
     (let ((existing (lispm-desktop-auth--existing-service-program))
           (ver (or (bound-and-true-p lispm-auth-service-version) "latest")))
       (if (and existing
                (not noninteractive)
                (not (if (fboundp 'lispm-desktop-assistant-confirm-update)
                         (lispm-desktop-assistant-confirm-update
                          "Update LispM Auth service to %s? " ver)
                       (y-or-n-p (format "Update LispM Auth service to %s? " ver)))))
           (setq lispm-auth-service-program existing)
         (let ((opened-progress
                (and (not noninteractive)
                     (fboundp 'lispm-desktop-assistant-ensure-progress)
                     (not (and (fboundp 'lispm-desktop-assistant--visible-p)
                               (lispm-desktop-assistant--visible-p)))
                     (or (bound-and-true-p lispm-desktop-setup--in-progress)
                         (not (bound-and-true-p lispm-desktop--set-up))))))
           (when opened-progress
             (lispm-desktop-assistant-ensure-progress "Installing LispM Auth service…"))
           (when (not (and (fboundp 'lispm-desktop-assistant--visible-p)
                           (lispm-desktop-assistant--visible-p)))
             (message "Installing LispM Auth service…")
             (unless noninteractive
               (redisplay t)))
           (unwind-protect
               (condition-case install-error
                   (if (and (fboundp 'lispm-desktop-assistant--visible-p)
                            (lispm-desktop-assistant--visible-p)
                            (fboundp 'lispm-desktop-assistant--package-message))
                       (progn
                         (advice-add 'message :around #'lispm-desktop-assistant--package-message)
                         (unwind-protect
                             (lispm-auth-install-service)
                           (advice-remove 'message #'lispm-desktop-assistant--package-message)))
                     (lispm-auth-install-service))
                 (error
                  (error "LispM Auth service installation failed: %s; check the service installation or configure lispm-auth-service-program"
                         (error-message-string install-error))))
             (when (and opened-progress
                        (not (bound-and-true-p lispm-desktop-first-start))
                        (fboundp 'lispm-desktop-assistant-close))
               (lispm-desktop-assistant-close)))
           (lispm-desktop-auth--service-program)))))))

(defun lispm-desktop-auth-prepare (&optional apps)
  "Load Auth and prepare its service when APPS require a password."
  (let* ((startup-apps (lispm-desktop-auth--apps apps))
         (target-apps (mapcar (lambda (app)
                                (if (and (lispm-desktop-auth-started-hidden-p)
                                         (memq app lispm-desktop-auth-lispm-apps))
                                    'lispm
                                  app))
                              startup-apps)))
    (if (null target-apps)
        nil
      (condition-case err
          (if (not (lispm-desktop-auth-ensure))
              (if (seq-some (lambda (app)
                              (or (eq app 'desktop)
                                  (memq app lispm-desktop-auth-lispm-apps)))
                            target-apps)
                  (error "LispM Auth is not installed")
                nil)
            (when (or (not (fboundp 'lispm-auth-app-requires-password-p))
                      (seq-some #'lispm-auth-app-requires-password-p target-apps))
              (lispm-desktop-auth-ensure-service))
            t)
        (error
         (display-warning 'lispm-desktop
                          (format "LispM Auth is unavailable: %s. Password protection is unavailable."
                                  (error-message-string err)) :warning)
         nil)))))

(defun lispm-desktop-auth-will-prompt-p (&optional apps)
  "Return non-nil when `lispm-desktop-auth-setup' will prompt interactively.
APPS defaults to `lispm-desktop-auth-apps'.  A prompt is needed only in an
interactive, non-hidden session when at least one application requires a
password and the store is still locked."
  (let ((target-apps (lispm-desktop-auth--apps apps)))
    (and (not noninteractive)
         (not (lispm-desktop-auth-started-hidden-p))
         target-apps
         (fboundp 'lispm-auth-app-requires-password-p)
         (seq-some #'lispm-auth-app-requires-password-p target-apps)
         (or (not (fboundp 'lispm-auth-locked-p))
             (lispm-auth-locked-p)))))

(defun lispm-desktop-auth-setup (&optional apps)
  "Open LispM's secrets at the start, asking for their password once.
APPS, applications, default to `lispm-desktop-auth-apps'.  The store is
opened only when one of them declares that it uses secrets, so a start
of applications that declare nothing asks nothing.  Started out of sight
for an application opened on its own, only that application is judged.
A required store that remains locked stops interactive startup; batch
installation does not ask for a password."
  (let ((apps (lispm-desktop-auth--apps apps))
        (echo-keystrokes 0)
        (lispm-desktop-console--quiet t))
    (cond ((null apps))
          ((and (lispm-desktop-auth-started-hidden-p)
                (memq (car apps) lispm-desktop-auth-lispm-apps))
           (lispm-desktop-auth-start-lispm))
          (t
           (when (lispm-desktop-auth-ensure)
             (setq lispm--auth-started t)
             (let ((opened (lispm-auth-start-apps apps)))
               (when (and (not noninteractive) (not opened)
                          (or (not (fboundp 'lispm-auth-store-exists-p))
                              (lispm-auth-store-exists-p))
                          (seq-some #'lispm-auth-app-requires-password-p apps))
                 (signal 'lispm-desktop-auth-cancelled
                         '("LispM Auth store was not opened; startup cancelled")))
               opened))))))

(defun lispm-desktop-auth-start-lispm ()
  "Open LispM's secrets for LispM itself, which always declares.
This is Focus Mode's and LispM's terminal's start, and the start out of
sight for LispM Agent: it does not depend on the desktop's declaration,
which Control Panels may revoke."
  (when (lispm-desktop-auth-prepare '(lispm))
    (setq lispm--auth-started t)
    (let* ((echo-keystrokes 0)
           (lispm-desktop-console--quiet t)
           (opened (lispm-auth-start-app 'lispm)))
      (when (and (not noninteractive) (not opened)
                 (or (not (fboundp 'lispm-auth-store-exists-p))
                     (lispm-auth-store-exists-p)))
        (signal 'lispm-desktop-auth-cancelled
                '("LispM Auth store was not opened; startup cancelled")))
      opened)))

(defun lispm-desktop-auth-available-p ()
  "Return non-nil when LispM Auth is here.
Its functions already being here counts: loading its file then would
define them again, over any a caller has put in their place."
  (or (fboundp 'lispm-auth-store-exists-p)
      (and (lispm-desktop-auth-ensure) t)))

(defun lispm-desktop-auth-status ()
  "Return how LispM's password stands, as a sentence the user sees."
  (unless (lispm-desktop-auth-available-p)
    (user-error "%s" (lispm-desktop-tr "LispM Auth is not available.")))
  (cond ((not (lispm-auth-store-exists-p))
         (lispm-desktop-tr "No password is set yet. LispM makes one the first time it starts."))
        ((lispm-auth-locked-p)
         (lispm-desktop-tr "The password is set, and the store is locked."))
        (t
         (lispm-desktop-tr "The password is set, and the store is open for this session."))))

(require 'lispm-desktop-auth-lock "auth/lispm-desktop-auth-lock")

(defun lispm-desktop-security ()
  "LispM's security settings, chosen in the minibuffer.
Change or set the password, lock or reset the store, and say whether the
Desktop asks for the password when it starts.  Choices and passwords use
the native minibuffer; C-g or Done leaves."
  (interactive)
  (unless (lispm-desktop-auth-available-p)
    (user-error "%s" (lispm-desktop-tr "LispM Auth is not available.")))
  (when noninteractive
    (user-error "%s" (lispm-desktop-tr "Security settings need an interactive Emacs.")))
  (let ((enable-recursive-minibuffers t)
        (done nil))
    (while (not done)
      (let* ((store (lispm-auth-store-exists-p))
             (locked (lispm-auth-locked-p))
             (actions
              (append
               (list (cons (lispm-desktop-tr (if store "Change Password…" "Set Password…"))
                           'change))
               (when (and store (not locked))
                 (list (cons (lispm-desktop-tr "Lock Now") 'lock)))
               (when (and store (fboundp 'lispm-auth-reset-store))
                 (list (cons (lispm-desktop-tr "Reset Store…") 'reset)))
               (list (cons (format "%s %s"
                                   (if (lispm-auth-app-requires-password-p 'desktop) "[x]" "[ ]")
                                   (lispm-desktop-tr "Ask for the password when the Desktop starts"))
                           'desktop))
               (list (cons (lispm-desktop-tr "Done") 'done))))
             (choice (condition-case nil
                         (completing-read
                          (format "%s  " (lispm-desktop-auth-status))
                          (mapcar #'car actions) nil t)
                       (quit nil))))
        (if (null choice)
            (setq done t)
          (pcase (cdr (assoc choice actions))
            ('change
             (let ((lispm-desktop-auth--minibuffer-password t))
               (lispm-desktop-auth-change-password)))
            ('lock (lispm-desktop-auth-lock))
            ('reset (lispm-desktop-auth-reset-store))
            ('desktop
             (condition-case err
                 (lispm-auth-set-app-requires-password
                  'desktop (not (lispm-auth-app-requires-password-p 'desktop)))
               (error (message "%s" (error-message-string err)))))
            (_ (setq done t))))))))

(provide 'lispm-desktop-auth)
;;; lispm-desktop-auth.el ends here
