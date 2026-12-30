;;; lispm-desktop-auth-lock.el --- Password dialogs and screen locking  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Coordinate password changes, locking, unlocking and resetting the store.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'lispm-ui)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-auth-page "auth/lispm-desktop-auth-page")

(declare-function lispm-auth-app-requires-password-p "lispm-auth" (app))
(declare-function lispm-auth-store-exists-p "lispm-auth" ())
(declare-function lispm-auth-locked-p "lispm-auth" ())
(declare-function lispm-auth-unlock "lispm-auth" (&optional mode))
(declare-function lispm-auth-unlock-fullscreen "lispm-auth" ())
(declare-function lispm-auth-lock "lispm-auth" ())
(declare-function lispm-auth-change-password "lispm-auth" (&optional new-password))
(declare-function lispm-auth-reset-store "lispm-auth" (&optional confirm))
(declare-function lispm-terminal-p "lispm-terminal" (&optional frame))
(declare-function lispm-desktop-started-as-terminal-p "lispm-desktop-start-as" ())
(declare-function lispm-desktop-apps-screen "lispm-desktop-apps" (&optional frame))
(declare-function lispm-desktop-apps-windows "lispm-desktop-apps" (&optional screen))
(declare-function lispm-desktop-platinum-hide-window "lispm-desktop-platinum" (frame))
(declare-function lispm-desktop-platinum-show-window "lispm-desktop-platinum" (frame))
(declare-function server-send-string "server" (proc string))
(declare-function server-quote-arg "server" (arg))
(declare-function lispm-desktop-auth--clear-echo "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth--dialog-minibuffer-window "lispm-desktop-auth" (screen))
(declare-function lispm-desktop-auth--read-password-fn "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth--terminal-mode-p "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth--screen "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-started-hidden-p "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-available-p "lispm-desktop-auth" ())

(defvar lispm-desktop-console--quiet)
(defvar lispm-auth-page-windowed)
(defvar lispm-auth-force-fullscreen)
(defvar lispm-auth--force-fullscreen)
(defvar lispm-auth-password-function)
(defvar lispm-desktop-auth--locking)
(defvar lispm-desktop-auth--background-lock)

(defvar lispm-desktop-auth--minibuffer-password nil
  "Non-nil to ask for passwords in the native minibuffer.")

(defun lispm-desktop-auth--call-in-dialog (function)
  "Call FUNCTION in a temporary child frame over the desktop when possible."
  (lispm-desktop-auth--clear-echo)
  (let ((echo-keystrokes 0)
        (inhibit-message t)
        (lispm-desktop-console--quiet t)
        (lispm-auth-page-windowed t))
    (lispm-desktop-auth--call-in-dialog-1 function)))

(defun lispm-desktop-auth--dialog-parameters (parent screen width height)
  "Return the frame parameters for a WIDTH by HEIGHT modal Auth dialog."
  (let ((screen-w (if parent (frame-pixel-width screen) (display-pixel-width)))
        (screen-h (if parent (frame-pixel-height screen) (display-pixel-height)))
        (z-order (+ 50 (if (boundp 'lispm-desktop-form--modal-stack)
                           (* 5 (length (symbol-value 'lispm-desktop-form--modal-stack)))
                         0)))
        (palette (lispm-desktop-auth--setup-page-palette)))
    `((parent-frame . ,parent)
      (lispm-desktop-auth-dialog . t)
      (top-visible . ,z-order)
      ,@(unless parent '((z-group . above)))
      (minibuffer . ,(when (not parent)
                       (lispm-desktop-auth--dialog-minibuffer-window screen)))
      (undecorated . t)
      (visibility . nil)
      (no-accept-focus . nil)
      (left . ,(max 0 (/ (- screen-w width) 2)))
      (top . ,(max 0 (/ (- screen-h height) 2)))
      (width . (text-pixels . ,width))
      (height . (text-pixels . ,height))
      (background-color . ,(lispm-ui-grey palette #xDD))
      (foreground-color . ,(or (plist-get palette :text) "#000000"))
      (internal-border-width . 0)
      (child-frame-border-width . 0)
      (left-fringe . 0)
      (right-fringe . 0)
      (vertical-scroll-bars . nil)
      (horizontal-scroll-bars . nil)
      (menu-bar-lines . 0)
      (tool-bar-lines . 0)
      (tab-bar-lines . 0)
      (unsplittable . t)
      (no-other-frame . t)
      (no-special-glyphs . t)
      (line-spacing . 0)
      (cursor-type . nil)
      (desktop-dont-save . t))))

(defun lispm-desktop-auth--call-in-dialog-1 (function)
  "Call FUNCTION in a child frame when Desktop can display one."
  (if (or noninteractive (not (display-graphic-p))
          lispm-desktop-auth--minibuffer-password
          (eq lispm-auth-password-function #'read-passwd)
          (not (fboundp 'lispm-desktop-apps-screen)))
      (funcall function)
    (let* ((previous (selected-frame))
           (screen (lispm-desktop-apps-screen))
           (parent (and (not (lispm-desktop-auth-started-hidden-p))
                        (or (not (framep screen))
                            (and (frame-live-p screen)
                                 (eq (frame-visible-p screen) t)))
                        screen))
           (screen-w (if parent (frame-pixel-width screen) (display-pixel-width)))
           (screen-h (if parent (frame-pixel-height screen) (display-pixel-height)))
           (width (min lispm-desktop-auth-setup-page-width screen-w))
           (height (min lispm-desktop-auth-setup-page-height screen-h))
           (after-make-frame-functions nil)
           (before-make-frame-hook nil)
           (frame (make-frame
                   (lispm-desktop-auth--dialog-parameters
                    parent screen width height))))
      (unwind-protect
          (progn
            (let ((window (frame-root-window frame)))
              (when (window-live-p window)
                (set-window-fringes window 0 0)
                (set-window-margins window 0 0)))
            (when (fboundp 'lispm-ui-popup-set-size)
              (lispm-ui-popup-set-size frame width height))
            (make-frame-visible frame)
            (when (frame-live-p frame)
              (raise-frame frame))
            (when (and (not parent) (framep screen) (frame-live-p screen)
                       (eq (frame-visible-p screen) t))
              (ignore-errors (make-frame-invisible screen t)))
            (select-frame-set-input-focus frame)
            (with-selected-frame frame (funcall function)))
        (when (frame-live-p frame)
          (ignore-errors (make-frame-invisible frame t))
          (delete-frame frame t))
        (when (and (not parent) (framep screen) (frame-live-p screen)
                   (eq (frame-visible-p screen) t))
          (ignore-errors (make-frame-invisible screen t)))
        (when (frame-live-p previous)
          (if (or (not (framep previous))
                  (and (eq (frame-visible-p previous) t)
                       (not (and (eq previous screen)
                                 (lispm-desktop-auth-started-hidden-p)))))
              (select-frame-set-input-focus previous)
            (select-frame previous 'norecord)))))))

(defun lispm-desktop-auth-change-password ()
  "Change LispM's password using Auth's password reader.
In Focus Mode, or when requested by the security menu, use the native
minibuffer.  Otherwise use Auth's password page.  Auth verifies the old
password when a store exists, then asks for the new one twice.  Return
`changed', `unchanged' or `failed'; the user sees a message saying which."
  (interactive)
  (unless (lispm-desktop-auth-available-p)
    (user-error "%s" (lispm-desktop-tr "LispM Auth is not available.")))
  (let ((lispm-auth-password-function
         (if (or lispm-desktop-auth--minibuffer-password
                 (and (fboundp 'lispm-desktop-started-as-terminal-p)
                      (lispm-desktop-started-as-terminal-p))
                 (and (fboundp 'lispm-terminal-p) (lispm-terminal-p)))
             #'read-passwd
           (and (boundp 'lispm-auth-password-function)
                lispm-auth-password-function))))
    (condition-case err
      (if (lispm-desktop-auth--call-in-dialog #'lispm-auth-change-password)
          (progn
            (message "%s" (lispm-desktop-tr "The password has changed."))
            'changed)
        (message "%s" (lispm-desktop-tr "The password is unchanged."))
        'unchanged)
    (quit
     (message "%s" (lispm-desktop-tr "The password is unchanged."))
     'unchanged)
    (user-error
     (let ((msg (error-message-string err)))
       (if (string-match-p "unchanged\\'" msg)
           (message "%s" (lispm-desktop-tr "The password is unchanged."))
         (message "%s" msg)))
     'unchanged)
    (error
     (message "%s" (error-message-string err))
     'failed))))

(defun lispm-desktop-auth--on-auto-lock ()
  "Show the lock screen when an idle timer locks the store on the desktop."
  (when (and (not noninteractive)
             (not lispm-desktop-auth--locking)
             (bound-and-true-p lispm-desktop--set-up)
             (not (bound-and-true-p lispm-desktop-setup--in-progress))
             (not (lispm-desktop-auth-started-hidden-p))
             (fboundp 'lispm-auth-locked-p)
             (lispm-auth-locked-p)
             (fboundp 'lispm-auth-app-requires-password-p)
             (lispm-auth-app-requires-password-p 'desktop))
    (lispm-desktop-auth--lock-screen)))

(defun lispm-desktop-auth--frame-depth-under (frame ancestor)
  "Return positive parent-chain depth of live FRAME under ANCESTOR, or nil."
  (when (and (framep frame) (frame-live-p frame) (not (eq frame ancestor)))
    (let ((parent (frame-parent frame))
          (seen (list frame))
          (depth 1))
      (while (and parent
                  (frame-live-p parent)
                  (not (eq parent ancestor))
                  (not (memq parent seen)))
        (push parent seen)
        (setq parent (frame-parent parent)
              depth (1+ depth)))
      (and (eq parent ancestor) depth))))

(defun lispm-desktop-auth--visible-descendants (screen)
  "Return visible live descendant child frames of SCREEN, outermost first."
  (when (and (framep screen) (frame-live-p screen))
    (mapcar #'cdr
            (seq-sort-by
             #'car #'<
             (seq-keep (lambda (f)
                         (when-let* (((frame-live-p f))
                                     ((frame-visible-p f))
                                     (depth (lispm-desktop-auth--frame-depth-under
                                             f screen)))
                           (cons depth f)))
                       (frame-list))))))

(defun lispm-desktop-auth--app-focused-p ()
  "Return non-nil when any live graphical frame currently holds OS input focus.
When the display does not report focus state (`unknown'), return non-nil
so interactive locking still focuses the lock screen."
  (if (and (display-graphic-p) (fboundp 'frame-focus-state))
      (let ((known nil)
            (focused nil))
        (dolist (f (frame-list))
          (when (frame-live-p f)
            (let ((state (condition-case nil
                             (frame-focus-state f)
                           (error 'unknown))))
              (cond
               ((eq state t) (setq known t focused t))
               ((null state) (setq known t))))))
        (if known focused t))
    t))

(defun lispm-desktop-auth--prepare-lock-screen (screen &optional focus)
  "Make SCREEN visible and chrome-free for locking, returning saved state.
Raise SCREEN only when FOCUS is non-nil so background auto-locking does
not pull the lock screen above other applications."
  (when (and (display-graphic-p) (framep screen) (frame-live-p screen))
    (let* ((hidden (frame-parameter screen 'lispm-desktop-hidden))
           (visibility (frame-visible-p screen))
           (tab-bar (frame-parameter screen 'tab-bar-lines))
           (state (list :hidden hidden
                        :visibility visibility
                        :tab-bar-lines tab-bar)))
      (when hidden
        ;; Suspend Coherence's hidden-screen marker while locked so its watch
        ;; timer does not restore the desktop over the lock screen.
        (set-frame-parameter screen 'lispm-desktop-hidden nil)
        (when (plist-get hidden :undecorated)
          (set-frame-parameter screen 'undecorated t)))
      (set-frame-parameter screen 'tab-bar-lines 0)
      (unless (eq visibility t)
        (make-frame-visible screen)
        (when focus
          (raise-frame screen)))
      state)))

(defun lispm-desktop-auth--restore-lock-screen (screen state windows children previous)
  "Restore SCREEN's STATE, WINDOWS, CHILDREN and PREVIOUS focus after unlock."
  (when (and state (framep screen) (frame-live-p screen))
    (set-frame-parameter screen 'tab-bar-lines (plist-get state :tab-bar-lines)))
  (dolist (child children)
    (when (frame-live-p child)
      (ignore-errors (make-frame-visible child))))
  (dolist (frame windows)
    (when (frame-live-p frame)
      (lispm-desktop-platinum-show-window frame)))
  (when (and state (framep screen) (frame-live-p screen))
    (let ((hidden (plist-get state :hidden))
          (visibility (plist-get state :visibility)))
      (cond
       (hidden
        (set-frame-parameter screen 'lispm-desktop-hidden hidden)
        (if (plist-get hidden :out-of-sight)
            (progn
              (dolist (child (lispm-desktop-auth--visible-descendants screen))
                (ignore-errors (make-frame-invisible child t)))
              (ignore-errors (make-frame-invisible screen t)))
          (when (plist-get hidden :undecorated)
            (set-frame-parameter screen 'undecorated nil))
          (ignore-errors (iconify-frame screen))))
       ((null visibility)
        (ignore-errors (make-frame-invisible screen t)))
       ((eq visibility 'icon)
        (ignore-errors (iconify-frame screen))))))
  (when (frame-live-p previous)
    (if (or (not (framep previous))
            (eq (frame-visible-p previous) t))
        (select-frame-set-input-focus previous)
      (select-frame previous 'norecord))))

(defun lispm-desktop-auth--guard-server-filter (orig proc string)
  "Reject `emacsclient' requests while `lispm-desktop-auth--locking' is non-nil.
Prevents remote eval or file-open requests from executing Elisp or
painting over the active lock screen."
  (if (bound-and-true-p lispm-desktop-auth--locking)
      (ignore-errors
        (let ((msg (lispm-desktop-tr "LispM is locked.")))
          (when (fboundp 'server-send-string)
            (server-send-string
             proc
             (concat "-error "
                     (if (fboundp 'server-quote-arg)
                         (server-quote-arg msg)
                       msg)
                     "\n")))
          (when (process-live-p proc)
            (delete-process proc))))
    (funcall orig proc string)))

(with-eval-after-load 'server
  (advice-add 'server-process-filter :around
              #'lispm-desktop-auth--guard-server-filter))

(defun lispm-desktop-auth--lock-screen ()
  "Show the lock screen until the store is opened again.
Hide the desktop's visible application windows and child frames during
authentication, unhide a Coherence-hidden screen while locked, and restore
everything once unlocked."
  (when (and (not noninteractive) (not lispm-desktop-auth--locking))
    (let ((lispm-desktop-auth--locking t))
      (message "%s" (lispm-desktop-tr "LispM is locked."))
      (let* ((echo-keystrokes 0)
             (lispm-desktop-console--quiet t)
             (focused (lispm-desktop-auth--app-focused-p))
             (lispm-desktop-auth--background-lock (not focused))
             (previous (selected-frame))
             (screen (or (lispm-desktop-auth--screen) previous))
             (windows (when (and (display-graphic-p)
                                 (fboundp 'lispm-desktop-apps-windows))
                        (seq-filter #'frame-visible-p
                                    (lispm-desktop-apps-windows screen))))
             (children nil)
             (state nil)
             (lispm-auth-page-windowed nil)
             (lispm-auth-force-fullscreen t)
             (lispm-auth--force-fullscreen t)
             (lispm-auth-password-function
              (if (lispm-desktop-auth--terminal-mode-p)
                  #'read-passwd (lispm-desktop-auth--read-password-fn))))
        (unwind-protect
            (progn
              (dolist (frame windows)
                (lispm-desktop-platinum-hide-window frame))
              (setq children (when (display-graphic-p)
                               (lispm-desktop-auth--visible-descendants screen)))
              (dolist (child (reverse children))
                (ignore-errors (make-frame-invisible child t)))
              (setq state (lispm-desktop-auth--prepare-lock-screen screen focused))
              (with-selected-frame screen
                (when focused
                  (select-frame-set-input-focus screen))
                (while (lispm-auth-locked-p)
                  (condition-case nil
                      (if (fboundp 'lispm-auth-unlock-fullscreen)
                          (lispm-auth-unlock-fullscreen)
                        (lispm-auth-unlock))
                    (quit nil)
                    (user-error nil)))))
          ;; Never reveal the application windows after a failed unlock.
          (unless (lispm-auth-locked-p)
            (lispm-desktop-auth--restore-lock-screen
             screen state windows children previous)))))))

(defun lispm-desktop-auth-lock ()
  "Lock LispM's store now, forgetting its keys until the password is given.
Return `locked' or `no-store'."
  (interactive)
  (unless (lispm-desktop-auth-available-p)
    (user-error "%s" (lispm-desktop-tr "LispM Auth is not available.")))
  (cond ((not (lispm-auth-store-exists-p))
         (message "%s" (lispm-desktop-tr "No password is set yet."))
         'no-store)
        ((lispm-auth-locked-p)
         (lispm-desktop-auth--lock-screen)
         'locked)
        (t
         (lispm-auth-lock)
         (lispm-desktop-auth--lock-screen)
         'locked)))

(defun lispm-desktop-auth-reset-store ()
  "Reset LispM's encrypted secret store after double confirmation.
Conversations and files are left untouched; encrypted API keys and
secrets are deleted so a new password may be set.  Return `reset',
`no-store' or `cancelled'."
  (interactive)
  (unless (lispm-desktop-auth-available-p)
    (user-error "%s" (lispm-desktop-tr "LispM Auth is not available.")))
  (cond ((not (lispm-auth-store-exists-p))
         (message "%s" (lispm-desktop-tr "No password is set yet."))
         'no-store)
        ((not (fboundp 'lispm-auth-reset-store))
         (user-error "%s" (lispm-desktop-tr "A newer LispM Auth client is required to reset the store.")))
        ((lispm-auth-reset-store)
         'reset)
        (t 'cancelled)))

(provide 'lispm-desktop-auth-lock)
;;; lispm-desktop-auth-lock.el ends here
