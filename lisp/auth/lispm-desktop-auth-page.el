;;; lispm-desktop-auth-page.el --- Password setup and prompt display  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Draw password setup and manage the prompt window and cursor.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-i18n)

(declare-function lispm-auth--page-redraw "lispm-auth" (page))
(declare-function lispm-terminal-p "lispm-terminal" (&optional frame))
(declare-function lispm-desktop-started-as-terminal-p "lispm-desktop-start-as" ())
(declare-function lispm-desktop-platinum-scroll-sync "lispm-desktop-platinum-scroll" ())
(declare-function lispm-desktop-auth--tr "lispm-desktop-auth" (message &rest args))
(declare-function lispm-desktop-auth--page-resettable-p "lispm-desktop-auth" (page))
(declare-function lispm-desktop-auth--page-redraw "lispm-desktop-auth" (page))
(declare-function lispm-desktop-auth--page-windowed-p "lispm-desktop-auth" (page))
(declare-function lispm-desktop-auth--force-fullscreen-p "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-started-hidden-p "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth--call-in-dialog "auth/lispm-desktop-auth-lock" (function))

(defvar lispm-auth-page-window-draw-function)
(defvar lispm-auth-page-windowed)
(defvar lispm-desktop-installer-screen--locked)
(defvar lispm-desktop-auth--locking)
(defvar lispm-desktop-auth--background-lock)
(defvar lispm-desktop-auth--prompting)

;;;; The page that sets the password

;; On the first start LispM asks which language it speaks, how text is
;; edited and which appearance it wears on a page of the setup
;; assistant's: a window in the middle of the desktop, in Platinum.  The
;; password it asks for next is asked for the same way: a window in
;; LispM's own frame, where it is chosen and entered again, and said there
;; that it cannot be recovered.  An application opened on its own asks for
;; the password in a window too.  LispM's own start, at the password a
;; store already has, fills the window with the page instead: the lock
;; screen it is.

(defconst lispm-desktop-auth-setup-page-width 520
  "Width in pixels of the window that asks for a password.")

(defconst lispm-desktop-auth-setup-page-height 240
  "Height in pixels of the window that asks for a password.")

(defconst lispm-desktop-auth--setup-page-margin 20
  "Pixels left clear between the password window's sides and its
contents.")

(defun lispm-desktop-auth--setup-page-palette ()
  "Return the palette the password window is drawn in."
  (let ((palette (or (bound-and-true-p lispm-ui-current-palette)
                     (ignore-errors (lispm-ui-palette-update)))))
    (if (and palette
             (not (equal (plist-get palette :desktop)
                         (plist-get palette :content))))
        palette
      (or (bound-and-true-p lispm-desktop-assistant--palette)
          (if (and (fboundp 'lispm-ui-derive-palette)
                   (fboundp 'lispm-ui-merge-palette))
              (lispm-ui-merge-palette
               (lispm-ui-derive-palette "#FFFFFF" "#000000" "#777777" "#3163FF")
               '(:desktop "#666699" :chrome "#DDDDDD" :header "#CCCCCC"
                 :light "#FFFFFF" :shade "#BBBBBB" :frame "#EEEEEE"))
            '(:desktop "#666699" :content "#FFFFFF" :chrome "#DDDDDD"
              :light "#FFFFFF" :text "#000000" :muted "#777777"
              :outline "#000000" :alert-dark "#CE3131"))))))

(defun lispm-desktop-auth--setup-page-title (page)
  "Return the title of the password window showing PAGE."
  (if (eq (plist-get page :operation) 'change)
      (lispm-desktop-tr "Change Password")
    (pcase (plist-get page :stage)
      ((or 'new 'again) (lispm-desktop-tr "Set a Password"))
      (_ "LispM"))))

(defun lispm-desktop-auth--setup-page-label (page)
  "Return the label of the field PAGE asks its password in."
  (pcase (plist-get page :stage)
    ('current (lispm-desktop-tr "Current password:"))
    ('new (lispm-desktop-tr "New password:"))
    ('again (lispm-desktop-tr "Repeat password:"))
    (_ (lispm-desktop-tr "Password:"))))

(defun lispm-desktop-auth--setup-page-detail (page)
  "Return what PAGE says under its heading, before its field."
  (pcase (plist-get page :stage)
    ('new (lispm-desktop-tr "Choose a password for LispM's secrets."))
    ('again (lispm-desktop-tr "Enter the new password again."))
    (_ (lispm-desktop-tr "Enter the password for LispM's secrets."))))

(defun lispm-desktop-auth--setup-page-answer (page)
  "Return what PAGE says under its field: the message, or what Return does."
  (if-let* ((message (plist-get page :message)))
      (lispm-desktop-auth--tr message)
    (pcase (plist-get page :stage)
      ('new (lispm-desktop-tr "It is asked for at each start, and cannot be recovered."))
      ('again (lispm-desktop-tr "It is asked for at each start."))
      ('current (lispm-desktop-tr "Return verifies the current password."))
      (_ (lispm-desktop-tr "Return unlocks LispM.")))))

(defun lispm-desktop-auth--setup-page-lock (svg palette x y size)
  "Draw a padlock SIZE pixels square on SVG at X, Y, in PALETTE.
It is drawn as Mac OS 9 drew its own: black outline, a lit metal body,
and a keyhole."
  (let* ((unit (/ size 32.0))
         (ink (or (plist-get palette :text) "#000000"))
         (metal (lispm-ui-grey palette #xC8))
         (lit (lispm-ui-grey palette #xFF)))
    ;; The shackle: a ring whose lower half the body covers.
    (svg-circle svg (+ x (* unit 16)) (+ y (* unit 12)) (* unit 7)
                :fill "none" :stroke ink :stroke-width (* unit 2.5))
    (svg-rectangle svg (+ x (* unit 5)) (+ y (* unit 12))
                   (* unit 22) (* unit 16) :rx (* unit 2)
                   :fill metal :stroke ink :stroke-width (* unit 1.5))
    ;; The body is lit along its top and left, as a Platinum icon is.
    (lispm-ui-svg-fill svg (+ x (* unit 7)) (+ y (* unit 14))
                       (* unit 18) 1 lit)
    ;; The keyhole.
    (svg-circle svg (+ x (* unit 16)) (+ y (* unit 18)) (* unit 2.2)
                :fill ink :stroke "none")
    (svg-rectangle svg (+ x (* unit 15.1)) (+ y (* unit 18))
                   (* unit 1.8) (* unit 5) :fill ink :stroke "none")))

(defun lispm-desktop-auth--setup-page-field (svg palette page x y width height)
  "Draw PAGE's masked password field on SVG at X, Y, WIDTH by HEIGHT pixels."
  (svg-rectangle svg x y width height
                 :fill (or (plist-get palette :content) "#FFFFFF")
                 :stroke (or (plist-get palette :outline) "#000000")
                 :stroke-width 1)
  (let* ((password (or (plist-get page :password) ""))
         (padding 7)
         (step 9)
         (left (+ x padding))
         (centre (+ y (/ height 2)))
         (dots (min (length password) (max 1 (/ (- width (* 2 padding)) step)))))
    (dotimes (index dots)
      (svg-circle svg (+ left 4 (* index step)) centre 3
                  :fill (or (plist-get palette :text) "#000000")
                  :stroke "none"))
    ;; The caret after the last character, as a field has one.
    (lispm-ui-svg-fill svg (+ left (* dots step)) (- centre 6) 1 12
                       (or (plist-get palette :outline) "#000000"))))

(defun lispm-desktop-auth--setup-page-buttons (cx cw cy ch)
  "Return the Cancel and Confirm button bounds inside CX, CW, CY, CH."
  (let* ((cancel-label (lispm-desktop-tr "Cancel"))
         (confirm-label (lispm-desktop-tr "Confirm"))
         (cancel-w (max 80 (if (fboundp 'lispm-ui-push-button-width)
                               (lispm-ui-push-button-width cancel-label)
                             80)))
         (confirm-w (max 80 (if (fboundp 'lispm-ui-push-button-width)
                                (lispm-ui-push-button-width confirm-label)
                              80)))
         (right (- (+ cx cw) lispm-desktop-auth--setup-page-margin))
         (confirm-x (- right confirm-w 10))
         (cancel-x (- confirm-x cancel-w 10))
         (button-y (- (+ cy ch) 30)))
    (list :y button-y
          :cancel (list cancel-x cancel-w cancel-label)
          :confirm (list confirm-x confirm-w confirm-label))))

(defun lispm-desktop-auth--draw-setup-footer (svg palette page cx cy cw ch margin muted)
  "Draw the bottom rule, action buttons, and key hint of PAGE into SVG."
  (let ((field-width (- cw (* 2 margin))))
    (lispm-ui-svg-fill svg (+ cx margin) (- (+ cy ch) 40) field-width 1
                       (lispm-ui-grey palette #xB4))
    (lispm-ui-svg-fill svg (+ cx margin) (- (+ cy ch) 39) field-width 1
                       (lispm-ui-grey palette #xFF))
    (pcase-let* ((buttons (lispm-desktop-auth--setup-page-buttons cx cw cy ch))
                 (button-y (plist-get buttons :y))
                 (`(,cancel-x ,cancel-w ,cancel-label) (plist-get buttons :cancel))
                 (`(,confirm-x ,confirm-w ,confirm-label) (plist-get buttons :confirm))
                 (change (and (plist-get page :change)
                              (lispm-desktop-tr "C-p changes the password")))
                 (reset (and (lispm-desktop-auth--page-resettable-p page)
                             (lispm-desktop-tr "C-r resets the store"))))
      (lispm-ui-svg-push-button svg cancel-x button-y palette cancel-label cancel-w)
      (lispm-ui-svg-push-button svg confirm-x button-y palette confirm-label confirm-w)
      (cond
       ((and change reset)
        (lispm-ui-svg-content
         svg change (+ cx margin) (- button-y 5) 14 muted 'lispm-ui-small)
        (lispm-ui-svg-content
         svg reset (+ cx margin) (+ button-y 9) 14 muted 'lispm-ui-small))
       ((or change reset)
        (lispm-ui-svg-content
         svg (or change reset) (+ cx margin) button-y 16 muted 'lispm-ui-small))))))

(defun lispm-desktop-auth--setup-page-svg (width height page palette)
  "Return an SVG WIDTH by HEIGHT pixels of PAGE as a window on the desktop.
PAGE is a page asking for LispM's password; PALETTE colours it."
  (let* ((lispm-desktop-look 'platinum)
         (lispm-ui-look 'platinum)
         (w lispm-desktop-auth-setup-page-width)
         (h lispm-desktop-auth-setup-page-height)
         (x (max 0 (/ (- width w) 2)))
         (y (max 0 (/ (- height h) 2)))
         (viewport (lispm-desktop-platinum-page-viewport width height w h))
         (canvas (plist-get viewport :canvas))
         (svg (svg-create width height :viewBox (apply #'format "0 0 %d %d" canvas)))
         (text (or (plist-get palette :text) "#000000"))
         (paper (lispm-ui-grey palette #xDD))
         (muted (lispm-ui-ensure-contrast (or (plist-get palette :muted) "#777777") paper))
         (margin lispm-desktop-auth--setup-page-margin)
         (title (propertize (lispm-desktop-auth--setup-page-title page)
                            'face 'lispm-ui-title)))
    (lispm-ui-svg-fill svg 0 0 (car canvas) (cadr canvas)
                       (if (or (> width w) (> height h))
                           (or (plist-get palette :desktop) "#6E6E6E")
                         paper))
    (pcase-let* ((`(,left ,top ,right ,bottom) (lispm-desktop-platinum-frame-margins))
                 (cx (+ x left))
                 (cy (+ y top lispm-ui-title-bar-height))
                 (cw (- w left right))
                 (ch (- h top bottom lispm-ui-title-bar-height))
                 (field-width (- cw (* 2 margin))))
      (lispm-ui-svg-embed
       svg (lispm-desktop-platinum-draw-window-frame palette w h :active t)
       x y w h)
      (let ((bar (lispm-ui-title-layout
                  cw (lispm-ui-text-width title 'lispm-ui-title)
                  '(nil nil nil))))
        (lispm-ui-svg-embed
         svg (lispm-ui-draw-title-part
              palette cw :active t :ridges (plist-get bar :ridges)
              :label (lispm-desktop-platinum-fit title (plist-get bar :title))
              :label-x (plist-get bar :label-x))
         cx (1+ y) cw lispm-ui-title-bar-height))
      (lispm-ui-svg-fill svg cx cy cw ch paper)
      ;; The lock, the heading, and what the page asks for.
      (lispm-desktop-auth--setup-page-lock
       svg palette (+ cx margin) (+ cy 16) 32)
      (lispm-ui-svg-content
       svg (propertize (if (eq (plist-get page :operation) 'change)
                           (lispm-desktop-tr "Change Password")
                         (lispm-desktop-tr "Encrypted Secrets"))
                       'face '(:height 1.4))
       (+ cx 68) (+ cy 12) 26 text 'lispm-ui-title)
      (let ((top (+ cy 42)))
        (dolist (line (lispm-desktop-core--ui-alert-wrap
                       (lispm-desktop-auth--setup-page-detail page)
                       (- cw 88) 'lispm-ui-list))
          (lispm-ui-svg-content svg line (+ cx 68) top 16 text 'lispm-ui-list)
          (setq top (+ top 16)))
        ;; The field, named by its label.
        ;; A wrapped introduction still needs room for two lines of feedback
        ;; above the rule.  Keep at least six pixels between it and the field.
        (setq top (max (+ cy 76) (+ top 6)))
        (lispm-ui-svg-content svg (lispm-desktop-auth--setup-page-label page)
                              (+ cx margin) top 16 text 'lispm-ui-list)
        (setq top (+ top 20))
        (lispm-desktop-auth--setup-page-field
         svg palette page (+ cx margin) top field-width 22)
        ;; What Return does, or why the password is asked for again.
        (setq top (+ top 32))
        (let ((color (if (plist-get page :message)
                         (lispm-ui-ensure-contrast
                          (or (plist-get palette :alert-dark) "#CE3131") paper)
                       muted)))
          (dolist (line (lispm-desktop-core--ui-alert-wrap
                         (lispm-desktop-auth--setup-page-answer page)
                         field-width 'lispm-ui-list))
            (lispm-ui-svg-content svg line (+ cx margin) top 16 color
                                  'lispm-ui-list)
            (setq top (+ top 16)))))
      ;; A rule above the keys at the foot, lit under.
      (lispm-desktop-auth--draw-setup-footer svg palette page cx cy cw ch margin muted)
      svg)))

(defun lispm-desktop-auth--setup-page-event (_page event)
  "Map a mouse EVENT on PAGE's buttons to an Auth action."
  (let* ((lispm-desktop-look 'platinum)
         (lispm-ui-look 'platinum)
         (posn (or (event-end event) (event-start event)))
         (window (posn-window posn))
         (pixel (posn-object-x-y posn)))
    (when (and (windowp window) (consp pixel))
      (let* ((width (window-body-width window t))
             (height (window-body-height window t))
             (w lispm-desktop-auth-setup-page-width)
             (h lispm-desktop-auth-setup-page-height)
             (xy (lispm-desktop-platinum-page-point
                  (lispm-desktop-platinum-page-viewport width height w h)
                  (car pixel) (cdr pixel)))
             (x (max 0 (/ (- width w) 2)))
             (y (max 0 (/ (- height h) 2))))
        (pcase-let* ((`(,left ,top ,right ,bottom) (lispm-desktop-platinum-frame-margins))
                     (cx (+ x left))
                     (cy (+ y top lispm-ui-title-bar-height))
                     (cw (- w left right))
                     (ch (- h top bottom lispm-ui-title-bar-height))
                     (buttons (lispm-desktop-auth--setup-page-buttons cx cw cy ch))
                     (button-y (plist-get buttons :y))
                     (`(,cancel-x ,cancel-w ,_) (plist-get buttons :cancel))
                     (`(,confirm-x ,confirm-w ,_) (plist-get buttons :confirm)))
          (when (and xy (<= button-y (cdr xy))
                     (< (cdr xy) (+ button-y lispm-ui-button-height)))
            (cond ((and (<= cancel-x (car xy)) (< (car xy) (+ cancel-x cancel-w))) 'cancel)
                  ((and (<= confirm-x (car xy)) (< (car xy) (+ confirm-x confirm-w))) 'confirm))))))))

(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)
(defvar evil-insert-state-cursor)
(defvar evil-motion-state-cursor)

(defun lispm-desktop-auth--hide-page-cursor (&optional page)
  "Hide the cursor in PAGE's buffer and window (including Evil cursor states)."
  (let ((buf (or (and page (plist-get page :buffer))
                 (get-buffer " *LispM Password*"))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq-local cursor-type nil
                    cursor-in-non-selected-windows nil
                    evil-emacs-state-cursor '(nil)
                    evil-normal-state-cursor '(nil)
                    evil-insert-state-cursor '(nil)
                    evil-motion-state-cursor '(nil)))
      (when-let* ((win (get-buffer-window buf t))
                  ((window-live-p win)))
        (internal-show-cursor win nil)
        (when (and (window-parameter win 'lispm-desktop-platinum-scroll-frame)
                   (fboundp 'lispm-desktop-platinum-scroll-sync))
          (lispm-desktop-platinum-scroll-sync))
        (set-window-scroll-bars win 0 nil 0 nil)))))

(defun lispm-desktop-auth--dialog-prompt-p ()
  "Return non-nil when a password read should open a modal Platinum dialog."
  (let ((frame (selected-frame)))
    (and (not noninteractive)
         (display-graphic-p)
         (not (lispm-desktop-auth--force-fullscreen-p))
         (not (bound-and-true-p lispm-desktop-auth--locking))
         (not (and (fboundp 'lispm-desktop-started-as-terminal-p)
                   (lispm-desktop-started-as-terminal-p)))
         (not (and (fboundp 'lispm-terminal-p)
                   (lispm-terminal-p)))
         (not (frame-parameter frame 'lispm-auth-dialog))
         (not (frame-parameter frame 'lispm-desktop-auth-dialog))
         (or (bound-and-true-p lispm-auth-page-windowed)
             (lispm-desktop-auth-started-hidden-p)
             (frame-parameter frame 'lispm-desktop-hidden)
             (frame-parameter frame 'lispm-desktop-window)
             (frame-parameter frame 'lispm-desktop-out)
             (and (bound-and-true-p lispm-desktop--set-up)
                  (not (bound-and-true-p lispm-desktop-setup--in-progress)))))))

(defun lispm-desktop-auth-prompt-active-p ()
  "Return non-nil when an Auth password page or lock screen is active."
  (or (bound-and-true-p lispm-desktop-auth--locking)
      (bound-and-true-p lispm-desktop-auth--prompting)
      (bound-and-true-p lispm-desktop-installer-screen--locked)
      (when-let* ((buf (get-buffer " *LispM Password*")))
        (and (buffer-live-p buf)
             (window-live-p (get-buffer-window buf t))))))

(defun lispm-desktop-auth--around-page-read (orig prompt confirm message)
  "Open a dedicated Platinum dialog frame for password prompts when needed.
ORIG is `lispm-auth--page-read', called with PROMPT, CONFIRM and MESSAGE.
Used when LispM is started hidden for a standalone application, when the
desktop is out of sight, when `lispm-auth-page-windowed' is non-nil,
when the selected frame is a floating or Coherence window, or whenever
the desktop has finished setting up and prompts on demand."
  (let ((lispm-desktop-auth--prompting t))
    (if (lispm-desktop-auth--dialog-prompt-p)
        (lispm-desktop-auth--call-in-dialog
         (lambda () (funcall orig prompt confirm message)))
      (funcall orig prompt confirm message))))

(defun lispm-desktop-auth--main-leaf-window (frame)
  "Return a live non-side leaf window on FRAME, or its first live window."
  (or (and (framep frame)
           (seq-find (lambda (w) (not (window-parameter w 'window-side)))
                     (window-list frame 'no-mini)))
      (seq-find (lambda (w) (not (window-parameter w 'window-side)))
                (window-list nil 'no-mini))
      (and (window-live-p (window-main-window frame))
           (window-main-window frame))
      (frame-first-window frame)))

(defun lispm-desktop-auth--sole-window-on-frame (frame buffer &optional zero-margins)
  "Ensure BUFFER occupies the sole non-minibuffer window on FRAME.
Delete side windows such as `*Emacs*' and the sidebar, clear restrictive
window parameters, and zero fringes and margins when ZERO-MARGINS is non-nil."
  (let ((target-frame (and (framep frame) frame)))
    (when (and target-frame (frame-live-p target-frame)
               (fboundp 'walk-window-subtree))
      (walk-window-subtree
       (lambda (w) (set-window-parameter w 'window-atom nil))
       (frame-root-window target-frame) t))
    (when-let* ((target (or (and (buffer-live-p buffer)
                                 (get-buffer-window buffer target-frame))
                            (lispm-desktop-auth--main-leaf-window frame))))
      (when (window-live-p target)
        (select-window target 'norecord)))
    (dolist (win (window-list target-frame 'no-mini))
      (when (and (window-live-p win)
                 (window-parameter win 'window-side)
                 (> (length (window-list target-frame 'no-mini)) 1))
        (let ((ignore-window-parameters t))
          (ignore-errors (delete-window win)))))
    (let ((ignore-window-parameters t))
      (delete-other-windows (selected-window)))
    (let ((win (selected-window)))
      (when (window-live-p win)
        (set-window-dedicated-p win nil)
        (when zero-margins
          (set-window-fringes win 0 0)
          (set-window-margins win 0 0))
        (dolist (p '(window-side window-slot window-atom
                     no-other-window no-delete-other-windows))
          (set-window-parameter win p nil))
        (when (buffer-live-p buffer)
          (set-window-buffer win buffer))))))

(defun lispm-desktop-auth--prepare-page-window (frame windowed)
  "Prepare FRAME and the selected window for an Auth page before showing it."
  (add-hook 'lispm-auth-page-mode-hook #'lispm-desktop-auth--hide-page-cursor)
  (when (fboundp 'lispm-auth--page-redraw)
    (advice-add 'lispm-auth--page-redraw :before #'lispm-desktop-auth--hide-page-cursor))
  (when (and (window-live-p (selected-window))
             (or (window-minibuffer-p (selected-window))
                 (window-dedicated-p (selected-window))
                 (window-parameter (selected-window) 'window-side)))
    (when-let* ((main (lispm-desktop-auth--main-leaf-window frame)))
      (when (window-live-p main)
        (select-window main))))
  (let ((window (selected-window)))
    (when (and (window-live-p window)
               (window-parameter window 'lispm-desktop-platinum-scroll-frame)
               (fboundp 'lispm-desktop-platinum-scroll-sync))
      (lispm-desktop-platinum-scroll-sync)))
  (when (and (display-graphic-p frame) (not windowed))
    (let* ((palette (lispm-desktop-auth--setup-page-palette))
           (content (or (plist-get palette :content)
                        (face-attribute 'default :background nil 'default)
                        "#FFFFFF"))
           (text (or (plist-get palette :text)
                     (face-attribute 'default :foreground nil 'default)
                     "#000000")))
      (set-frame-parameter frame 'background-color content)
      (set-frame-parameter frame 'foreground-color text)
      (set-face-background 'fringe content frame))))

(defun lispm-desktop-auth--page-cleanup
    (frame saved-bg saved-fg saved-fringe was-invisible)
  "Return a `kill-buffer-hook' callback restoring FRAME after an Auth page closes."
  (lambda ()
    (when (and (frame-live-p frame) (not (frame-parent frame)))
      (let ((bg (or saved-bg
                    (and (bound-and-true-p lispm-ui-current-palette)
                         (plist-get lispm-ui-current-palette :content))
                    (face-attribute 'default :background nil 'default)))
            (fg (or saved-fg
                    (and (bound-and-true-p lispm-ui-current-palette)
                         (plist-get lispm-ui-current-palette :text))
                    (face-attribute 'default :foreground nil 'default))))
        (when (stringp bg)
          (set-frame-parameter frame 'background-color bg))
        (when (stringp fg)
          (set-frame-parameter frame 'foreground-color fg)))
      (set-face-background 'fringe (or saved-fringe 'unspecified) frame)
      (dolist (face '(window-divider window-divider-first-pixel window-divider-last-pixel))
        (set-face-attribute face frame :foreground 'unspecified))
      (when (fboundp 'lispm-desktop-assistant--restore-echo-area)
        (lispm-desktop-assistant--restore-echo-area))
      (when was-invisible
        (ignore-errors (make-frame-invisible frame t))))))

(defun lispm-desktop-auth--delete-other-for-page (real-delete frame window interactive)
  "Delete windows other than WINDOW on FRAME via REAL-DELETE, clearing side locks."
  (when (and (framep frame) (frame-live-p frame) (fboundp 'walk-window-subtree))
    (walk-window-subtree
     (lambda (w) (set-window-parameter w 'window-atom nil))
     (frame-root-window frame) t))
  (let ((target (or window (selected-window))))
    (when (and (window-live-p target) (window-parameter target 'window-side))
      (when-let* ((main (lispm-desktop-auth--main-leaf-window frame)))
        (when (window-live-p main)
          (select-window main 'norecord)
          (setq target (and window main)))))
    (let ((ignore-window-parameters t))
      (funcall real-delete target interactive))
    (let ((w (or target (selected-window))))
      (when (window-live-p w)
        (set-window-dedicated-p w nil)
        (dolist (p '(window-side window-slot window-atom
                     no-other-window no-delete-other-windows))
          (set-window-parameter w p nil))))))

(defun lispm-desktop-auth--ensure-fullscreen-page (frame page)
  "Ensure full-screen PAGE occupies the sole window of FRAME without side chrome."
  (let* ((target-frame (and (framep frame) frame))
         (windows (window-list target-frame 'no-mini))
         (buf (or (plist-get page :buffer) (get-buffer " *LispM Password*"))))
    (when (and (buffer-live-p buf)
               (or (> (length windows) 1)
                   (seq-some (lambda (w) (window-parameter w 'window-side)) windows)
                   (not (eq (window-buffer (car windows)) buf))))
      (lispm-desktop-auth--sole-window-on-frame frame buf t)
      (lispm-desktop-auth--page-redraw page))))

(defun lispm-desktop-auth--around-page-show (orig page)
  "Ensure the window and frame are prepared before showing PAGE."
  (let* ((frame (selected-frame))
         (windowed (and (not noninteractive)
                        (lispm-desktop-auth--page-windowed-p page)))
         (was-invisible (and (not noninteractive)
                             (frame-live-p frame)
                             (not (frame-visible-p frame))))
         (saved-bg (and (not noninteractive)
                        (display-graphic-p frame)
                        (frame-parameter frame 'background-color)))
         (saved-fg (and (not noninteractive)
                        (display-graphic-p frame)
                        (frame-parameter frame 'foreground-color)))
         (saved-fringe (and (not noninteractive)
                            (display-graphic-p frame)
                            (face-background 'fringe frame nil))))
    (when (not noninteractive)
      (lispm-desktop-auth--prepare-page-window frame windowed))
    (let ((ignore-window-parameters t)
          (switch-to-buffer-obey-display-actions nil)
          (real-delete-other-windows (symbol-function 'delete-other-windows))
          (real-redisplay (symbol-function 'redisplay)))
      (prog1
          (cl-letf (((symbol-function 'delete-other-windows)
                     (lambda (&optional window interactive)
                       (lispm-desktop-auth--delete-other-for-page
                        real-delete-other-windows frame window interactive)))
                    ((symbol-function 'redisplay)
                     (lambda (&optional force)
                       (when (and (plist-get page :buffer)
                                  (buffer-live-p (plist-get page :buffer))
                                  (zerop (buffer-size (plist-get page :buffer)))
                                  (lispm-desktop-auth--page-windowed-p page))
                         (with-current-buffer (plist-get page :buffer)
                           (let ((inhibit-read-only t))
                             (lispm-desktop-auth--setup-page-draw page))))
                       (funcall real-redisplay force))))
            (funcall orig page))
        (when (and (not noninteractive) (not windowed) (frame-live-p frame))
          (let ((switch-to-buffer-obey-display-actions nil))
            (lispm-desktop-auth--ensure-fullscreen-page frame page)))
        (when (and (or windowed was-invisible)
                   (not (bound-and-true-p lispm-desktop-auth--background-lock))
                   (frame-live-p frame)
                   (frame-visible-p frame))
          (raise-frame frame)
          (select-frame-set-input-focus frame))
        (lispm-desktop-auth--hide-page-cursor page)
        (when (and (not noninteractive) (frame-live-p frame) (display-graphic-p frame))
          (when-let* ((buf (plist-get page :buffer))
                      ((buffer-live-p buf)))
            (with-current-buffer buf
              (add-hook 'kill-buffer-hook
                        (lispm-desktop-auth--page-cleanup
                         frame saved-bg saved-fg saved-fringe was-invisible)
                        nil t))))))))

(defun lispm-desktop-auth--scroll-bar (buffer)
  "Say no scroll bar for BUFFER when it is a password page.
This is one of `lispm-desktop-platinum-scroll-bar-functions'."
  (and (or (equal (buffer-name buffer) " *LispM Password*")
           (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                    'lispm-auth-page-mode))
       'no))

(add-hook 'lispm-desktop-platinum-scroll-bar-functions #'lispm-desktop-auth--scroll-bar)

(defun lispm-desktop-auth--setup-page-draw (page)
  "Draw PAGE, a page asking for LispM's password, as a window.
PAGE's buffer is current and empty, and its frame is over the desktop,
whose colour shows around the window as the setup assistant's page does.
This is `lispm-auth-page-window-draw-function'."
  (setq-local left-fringe-width 0
              right-fringe-width 0
              left-margin-width 0
              right-margin-width 0
              vertical-scroll-bar nil
              horizontal-scroll-bar nil
              auto-hscroll-mode nil
              hscroll-margin 0
              scroll-margin 0
              fringe-indicator-alist nil)
  (let ((table (or buffer-display-table
                   (setq buffer-display-table (make-display-table)))))
    (set-display-table-slot table 'truncation (vector))
    (set-display-table-slot table 'wrap (vector)))
  (let* ((frame (plist-get page :frame))
         (window (get-buffer-window (current-buffer) t))
         (palette (lispm-desktop-auth--setup-page-palette))
         (child-p (and (framep frame)
                       (or (frame-parent frame)
                           (frame-parameter frame 'lispm-desktop-auth-dialog))))
         (bg (if child-p
                 (lispm-ui-grey palette #xDD)
               (or (plist-get palette :desktop) "#6E6E6E"))))
    (when (and (windowp window) (window-live-p window))
      (when (and (window-parameter window 'lispm-desktop-platinum-scroll-frame)
                 (fboundp 'lispm-desktop-platinum-scroll-sync))
        (lispm-desktop-platinum-scroll-sync))
      (set-window-scroll-bars window 0 nil 0 nil)
      (set-window-fringes window 0 0)
      (set-window-margins window 0 0))
    (let ((width (if window (window-body-width window t)
                   (frame-pixel-width frame)))
          (height (if window (window-body-height window t)
                    (frame-pixel-height frame))))
      ;; What the image leaves bare shows in the frame's own colours.
      (when (frame-live-p frame)
        (dolist (parameter `((background-color . ,bg)
                             (foreground-color . ,(or (plist-get palette :text) "#000000"))))
          (unless (equal (frame-parameter frame (car parameter)) (cdr parameter))
            (set-frame-parameter frame (car parameter) (cdr parameter))))
        (when (framep frame)
          (set-face-background 'fringe bg frame)
          (unless child-p
            (dolist (face '(window-divider window-divider-first-pixel window-divider-last-pixel))
              (set-face-attribute face frame :foreground bg))
            (when (fboundp 'lispm-desktop-assistant--color-echo-area)
              (lispm-desktop-assistant--color-echo-area bg)))
          (when (window-live-p (minibuffer-window frame))
            (set-window-fringes (minibuffer-window frame) 0 0))))
      (insert (propertize " " 'display
                          (svg-image (lispm-desktop-auth--setup-page-svg
                                      width height page palette)
                                     :ascent 100 :scale 1)))
      (goto-char (point-min))
      (when (and (windowp window) (window-live-p window))
        (set-window-point window (point-min))
        (set-window-start window (point-min) t)
        (set-window-hscroll window 0)))))

(provide 'lispm-desktop-auth-page)
;;; lispm-desktop-auth-page.el ends here
