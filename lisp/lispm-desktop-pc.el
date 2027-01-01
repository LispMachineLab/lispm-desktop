;;; lispm-desktop-pc.el --- The PC looks' family: Windows 3.2 and OS/2 2.0  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; The family `pc': the looks of PC systems drawn alike, Windows 3.2's
;; (lispm-desktop-win3.el) and OS/2 2.0's (lispm-desktop-os2.el).  Their
;; windows open with a system menu box and close with minimize and
;; maximize; their message boxes centre a row of buttons under a caption;
;; their controls are grey rectangles, lit along the top and left and
;; shaded along the bottom and right.  This file draws what they draw
;; alike, by each look's metrics:
;;
;;   :box-width     a title bar box's width, a line parting it included
;;   :system-icon   non-nil when the system menu box shows the window's icon
;;   :bevels        the bevels, a plist from a name to (TOP-LEFT
;;                  BOTTOM-RIGHT), the palette's keys of the lines along a
;;                  rectangle's top and left, outermost first, and along its
;;                  bottom and right, see `lispm-ui-svg-edges';
;;                  :shadow names `lispm-desktop-pc-shadow'.  A look names
;;                  :raised and :pushed, toolbar buttons up and down,
;;                  :button and :button-pushed, push buttons inside their
;;                  outline, :tab, the Control Strip's end, :dialog, a
;;                  message box's frame, and :menu, a menu's, if any
;;   :button-cut    non-nil when push buttons have their corners cut
;;   :button-focus  how far in a push button's focus is dotted
;;   :alert-gap :alert-bottom  pixels between a message box's buttons, and
;;                  under them
;;   :dialog-ground :dialog-inset :dialog-body  a message box's ground, how
;;                  far in its :dialog bevel stands, and its body's colour
;;   :strip-lines   the lines under a header strip, top first
;;   :strip-ink     the Control Strip's marks
;;   :tree-box      a disclosure box's outline
;;   :group-side    a group box's side: its line, then the pane
;;   :radio-sunk :radio-dot  whether an option button is sunk in a grey
;;                  ring, and its dot's radius
;;   :child-frame-border :dividers  the colours round child frames, and of
;;                  a divider, its first pixel and its last
;;   :menu-inset    how far in from a menu's sides its highlight stands
;;   :menu-separator  (INSET LINE...), a menu's separator, its lines from
;;                  INSET to INSET from the sides
;;   :submenu-button  non-nil when a submenu's arrow stands on a button
;;
;; colours named by the palette's keys.  A look names its words too: the
;; help of its title bar's boxes, :box-help, and the items of its system
;; menu, :system-menu, each marked with `lispm-desktop-tr-noop'.  What a
;; look draws its own way it draws in methods of its own: the title bar's
;; stretches and boxes, see `lispm-desktop-pc-draw-caption', a menu
;; item's label, the message box's icons, and the rest of its controls.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui-look-pc)
(require 'lispm-desktop-look)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-strip)
(require 'lispm-desktop-i18n)

;;;; Colours and bevels (delegated to `lispm-ui-look-pc')

(defalias 'lispm-desktop-pc-shadow #'lispm-ui-pc-shadow)
(defalias 'lispm-desktop-pc-color #'lispm-ui-pc-color)
(defalias 'lispm-desktop-pc-colors #'lispm-ui-pc-colors)
(defalias 'lispm-desktop-pc-svg-bevel #'lispm-ui-pc-svg-bevel)
(defalias 'lispm-desktop-pc-svg-raise #'lispm-ui-pc-svg-raise)
(defalias 'lispm-desktop-pc-caption-colors #'lispm-ui-pc-caption-colors)

;;;; Title bars

(defalias 'lispm-desktop-pc-draw-caption #'lispm-ui-pc-draw-caption)
(defalias 'lispm-desktop-pc-draw-system-box #'lispm-ui-pc-draw-system-box)

(cl-defgeneric lispm-desktop-pc-draw-caption-button (palette kind &optional pressed)
  "Return an SVG of a title bar button of KIND, `minimize' or `maximize',
the look's :box-width wide, in PALETTE, PRESSED or not.")

(defun lispm-desktop-pc-window-zoomed-p (window)
  "Return non-nil when WINDOW is maximized."
  (when (window-live-p window)
    (let ((frame (window-frame window)))
      (and (or (frame-parameter frame 'lispm-desktop-platinum-zoom)
               (frame-parameter frame 'lispm-desktop-finder-unzoom)
               (let ((saved (frame-parameter frame 'lispm-desktop-platinum-unzoom)))
                 (and saved (eq (car saved) window))))
           t))))

(defun lispm-desktop-pc-window-minimized-p (window)
  "Return non-nil when WINDOW is minimized."
  (when (window-live-p window)
    (let ((frame (window-frame window)))
      (and (or (lispm-desktop-platinum-rolled-up-height frame)
               (window-parameter window 'lispm-desktop-platinum-shade))
           t))))

(defun lispm-desktop-pc--screen-xy (window x y)
  "Return X, Y in WINDOW's frame as (SCREEN-X . SCREEN-Y) in its root screen frame."
  (let* ((frame (and (window-live-p window) (window-frame window)))
         (parent (and frame (frame-parent frame)))
         (border (if parent (or (frame-parameter frame 'child-frame-border-width) 0) 0))
         (pos (if parent (frame-position frame) '(0 . 0))))
    (cons (+ (car pos) border x) (+ (cdr pos) border y))))

(defvar lispm-ui-menu-outside-click-function)

(defun lispm-desktop-pc--on-system-box-p (window pos)
  "Return non-nil when POS is on WINDOW's system menu box."
  (and (eq (posn-window pos) window)
       (eq (posn-area pos) 'tab-line)
       (eq (lispm-desktop-platinum--press-target pos) 'close)))

(defun lispm-desktop-pc--double-click-p (window opening down up elapsed)
  "Check OPENING and DOWN/UP on WINDOW's box, falling back to ELAPSED ms.
Use event times when available so a slow menu draw cannot lose the click."
  (and double-click-time (lispm-ui-modal-mouse-up-p opening)
       (lispm-desktop-pc--on-system-box-p window (event-end opening))
       (lispm-desktop-pc--on-system-box-p window (event-start down))
       (lispm-desktop-pc--on-system-box-p window (event-end up))
       (or (eq double-click-time t)
           (let ((first (posn-timestamp (event-end opening)))
                 (second (posn-timestamp (event-start down))))
             (if (and first second (> first 0) (> second 0))
                 (<= 0 (- second first) double-click-time)
               (or (memq 'double (event-modifiers down))
                   (<= elapsed double-click-time)))))))

(defun lispm-desktop-pc-system-menu (&optional window)
  "Drop WINDOW's system menu from its system menu box, as Windows and OS/2
did: Restore, Minimize, Maximize, Move, Resize and Close, those WINDOW cannot do
disabled, in the look's own words, its :system-menu, followed by Switch To
items for the desktop's applications.  A second click on the system menu
box while the menu is up closes WINDOW, as double-clicking Windows 3.2's
Control-Menu box did."
  (interactive (list (selected-window)))
  (let ((window (if (window-live-p window) window (selected-window))))
    (pcase-let* ((`(,_ ,zoom ,collapse) (lispm-desktop-platinum-window-controls window))
                 (zoomed (lispm-desktop-pc-window-zoomed-p window))
                 (minimized (lispm-desktop-pc-window-minimized-p window))
                 (`(,left ,top ,_ ,_) (window-pixel-edges window))
                 (margins (lispm-desktop-platinum-window-box-margins window))
                 (`(,restore ,minimize ,maximize ,close)
                  (mapcar #'lispm-desktop-tr (lispm-ui-look-get :system-menu)))
                 (apps (and (not noninteractive)
                            (fboundp 'lispm-desktop-apps-application-items)
                            (lispm-desktop-apps-application-items)))
                 (`(,sx . ,sy)
                  (lispm-desktop-pc--screen-xy
                   window
                   (+ left (lispm-desktop-look-box-margin (car margins)))
                   (+ top (window-tab-line-height window))))
                 (frame (window-frame window))
                 (buffer (window-buffer window))
                 (opening last-input-event)
                 (opened (float-time))
                 (click nil)
                 (chosen
                  (let ((lispm-ui-menu-parent (or (frame-parent frame) frame))
                        (lispm-ui-menu-outside-click-function
                         (lambda (down up) (setq click (cons down up)))))
                    (lispm-ui-menu
                     (append
                      (list (list :label restore
                                  :enabled (and (or (and zoom zoomed) (and collapse minimized)) t)
                                  :action (lambda ()
                                            (if minimized
                                                (lispm-desktop-platinum-collapse-window window)
                                              (lispm-desktop-platinum-zoom-window window))))
                            (list :label minimize :enabled (and collapse (not minimized) t)
                                  :action (lambda () (lispm-desktop-platinum-collapse-window window)))
                            (list :label maximize :enabled (and zoom (not zoomed) t)
                                  :action (lambda () (lispm-desktop-platinum-zoom-window window))))
                      (lispm-desktop-platinum-window-geometry-items frame (or minimized zoomed))
                      (list 'separator
                            (list :label close
                                  :action (lambda () (lispm-desktop-platinum-close-window window))))
                      (when apps (cons 'separator apps)))
                     sx sy))))
      ;; Older UI releases only expose the final event of the drained click.
      (when (and (not (boundp 'lispm-ui-menu-outside-click-function))
                 (eq (car-safe last-input-event) 'double-mouse-1))
        (setq click (cons last-input-event last-input-event)))
      (when (and (null chosen) click (window-live-p window)
                 (eq buffer (window-buffer window))
                 (lispm-desktop-pc--double-click-p
                  window opening (car click) (cdr click) (* 1000 (- (float-time) opened))))
        (lispm-desktop-platinum-close-window window))
      chosen)))

(cl-defmethod lispm-desktop-platinum-window-menu (window &context (lispm-desktop-look (lispm-ui-look-family pc)))
  "Pop up WINDOW's PC system menu (Control-Menu)."
  (lispm-desktop-pc-system-menu window))

(defun lispm-desktop-pc--caption-palette (palette active)
  "Return PALETTE for the caption state ACTIVE.
Windows reserves the solid navy bar for the active document when the
editor fills the screen.  A floating editor keeps its normal caption."
  (if-let* (((eq active 'workspace))
            ((eq lispm-desktop-look 'win3))
            (ink (plist-get palette :workspace-title-text)))
      (lispm-ui-merge-palette palette (list :title (plist-get palette :chrome) :title-text ink))
    palette))

(cl-defmethod lispm-desktop-platinum-draw-title-bar (width active icon title modified controls
                                                           &context (lispm-desktop-look (lispm-ui-look-family pc))
                                                           &optional pressed status _edges margins)
  "Return a PC title bar WIDTH pixels wide reading TITLE.
The system menu box drops the window's menu, showing ICON where the look
does, minimize collapses it and maximize zooms it; inactive windows keep
their buttons, as Windows' and OS/2's did.  MODIFIED marks the title with
a star; STATUS follows it."
  (pcase-let* ((face (if active 'lispm-ui-title 'lispm-ui-title-inactive))
               (`(,close ,zoom ,collapse) controls)
               (room (plist-get (lispm-ui-title-layout width width controls margins) :title))
               (label (lispm-desktop-platinum-title-label title (and modified " *") status room face))
               (layout (lispm-ui-title-layout width (string-pixel-width label) controls margins))
               (`(,lead . ,trail) (plist-get layout :margins))
               (start (plist-get layout :start))
               (end (plist-get layout :end))
               (title-help (lispm-desktop-platinum-title-help status controls))
               (palette (lispm-desktop-pc--caption-palette lispm-ui-current-palette active))
               (icon (and (lispm-ui-look-metric :system-icon) icon))
               (zoomed (lispm-desktop-pc-window-zoomed-p (selected-window)))
               (`(,system-help ,minimize-help ,maximize-help)
                (mapcar #'lispm-desktop-tr (lispm-ui-look-get :box-help))))
    (cl-flet ((caption (from to &optional text)
                (let ((w (- to from)))
                  (propertize " " 'display
                              (lispm-ui-look-image
                               (list 'caption w active
                                     (and text (lispm-ui-content-key text))
                                     (- (plist-get layout :label-x) from))
                               (lambda ()
                                 (lispm-desktop-pc-draw-caption
                                  palette w active text
                                  (- (plist-get layout :label-x) from))))
                              'keymap lispm-desktop-platinum-title-map
                              'help-echo title-help)))
              (button (kind box command help &optional double-command)
                (lispm-desktop-platinum-box-button
                 (propertize " " 'display
                             (lispm-ui-look-image
                              (list 'button kind (eq pressed box)
                                    (and (eq kind 'system) icon (lispm-ui-content-key icon)))
                              (lambda ()
                                (if (eq kind 'system)
                                    (lispm-desktop-pc-draw-system-box palette (eq pressed box) icon)
                                  (lispm-desktop-pc-draw-caption-button palette kind (eq pressed box))))))
                 box command help double-command)))
      (concat
       (when (> lead 0) (caption 0 lead))
       (when close
         (button 'system 'close #'lispm-desktop-pc-system-menu system-help
                 #'lispm-desktop-platinum-close-window))
       (caption start end label)
       (when collapse
         (button 'minimize 'collapse #'lispm-desktop-platinum-collapse-window minimize-help))
       (when zoom
         (button (if zoomed 'restore 'maximize)
                 'zoom #'lispm-desktop-platinum-zoom-window maximize-help))
       (when (> trail 0) (caption 0 trail))))))

(cl-defmethod lispm-desktop-platinum-shade-or-zoom (window &context (lispm-desktop-look (lispm-ui-look-family pc)))
  "Maximize or restore WINDOW on a double click of a PC title bar.
When WINDOW is minimized to its caption, restore it first."
  (if (lispm-desktop-pc-window-minimized-p window)
      (lispm-desktop-platinum-collapse-window window)
    (cl-call-next-method)))

(defconst lispm-desktop-pc-minimized-width 160
  "Width in pixels of a PC floating window minimized to the desktop's bottom.")

(defun lispm-desktop-pc--minimized-spot (frame width height)
  "Return (LEFT . TOP) at the bottom-left of FRAME's desktop for a
minimized window of outer size WIDTH by HEIGHT pixels."
  (let* ((area (and lispm-desktop-platinum-window-area-function
                    (funcall lispm-desktop-platinum-window-area-function frame)))
         (left0 (if area (+ (nth 0 area) 8) 8))
         (top0 (if area (nth 1 area) 28))
         (right (if area (+ (nth 0 area) (nth 2 area) -8) 800))
         (bottom (if area (+ (nth 1 area) (nth 3 area) -8) 600))
         (step-x (+ width 8))
         (step-y (+ height 6))
         (x left0)
         (y (max top0 (- bottom height)))
         (others (seq-filter (lambda (f)
                               (and (not (eq f frame))
                                    (frame-live-p f)
                                    (frame-visible-p f)
                                    (frame-parameter f 'lispm-desktop-pc-minimized)))
                             (frame-list))))
    (while (and (> y top0)
                (seq-some (lambda (other)
                            (pcase-let ((`(,ox . ,oy) (lispm-desktop-platinum-window-position other)))
                              (and (< (abs (- ox x)) (/ step-x 2))
                                   (< (abs (- oy y)) (/ step-y 2)))))
                          others))
      (setq x (+ x step-x))
      (when (> (+ x width) right)
        (setq x left0
              y (max top0 (- y step-y)))))
    (cons x y)))

(cl-defmethod lispm-desktop-platinum-roll-up (frame height
                                                    &context (lispm-desktop-look (lispm-ui-look-family pc)))
  "Minimize FRAME on a PC desktop: roll it to its caption bar, shrink a floating
window to `lispm-desktop-pc-minimized-width' and park it at the bottom-left."
  (let ((floating (and (framep frame) (frame-parameter frame 'lispm-desktop-window)))
        (pos (and (framep frame) (lispm-desktop-platinum-window-position frame)))
        (width (and (framep frame) (frame-text-width frame))))
    (cl-call-next-method frame (if floating (min height lispm-ui-title-bar-height) height))
    (when floating
      (set-frame-parameter frame 'lispm-desktop-pc-minimized
                           (list (car pos) (cdr pos) width))
      (set-frame-width frame lispm-desktop-pc-minimized-width nil t)
      (pcase-let* ((`(,ml ,mt ,mr ,mb) (lispm-desktop-platinum-window-margins frame))
                   (outer-w (+ (frame-pixel-width frame) ml mr))
                   (outer-h (+ (frame-pixel-height frame) mt mb))
                   (`(,x . ,y) (lispm-desktop-pc--minimized-spot frame outer-w outer-h)))
        (lispm-desktop-platinum-move-window frame (+ x ml) (+ y mt))
        (lispm-desktop-platinum-frame-update frame)))))

(cl-defmethod lispm-desktop-platinum-roll-down (frame height
                                                      &context (lispm-desktop-look (lispm-ui-look-family pc)))
  "Restore minimized FRAME on a PC desktop to its original place, width and HEIGHT."
  (let ((saved (and (framep frame) (frame-parameter frame 'lispm-desktop-pc-minimized))))
    (when saved
      (set-frame-parameter frame 'lispm-desktop-pc-minimized nil))
    (cl-call-next-method frame height)
    (when saved
      (pcase-let ((`(,left ,top ,width) saved))
        (set-frame-width frame width nil t)
        (lispm-desktop-platinum-move-window frame left top)
        (lispm-desktop-platinum-frame-update frame)))))

;;;; Menus

(defalias 'lispm-desktop-pc-menu-label #'lispm-ui-pc-menu-label)
(defvaralias 'lispm-desktop-pc-alert-border 'lispm-ui-pc-alert-border)
(defalias 'lispm-desktop-pc-svg-alert-icon #'lispm-ui-pc-svg-alert-icon)
(defvaralias 'lispm-desktop-pc-scroll-button 'lispm-ui-pc-scroll-button)

;;;; Controls (desktop chrome parts; `lispm-ui-*' controls live in `lispm-ui-look-pc')

(cl-defmethod lispm-desktop-platinum--draw-header-ground (svg width palette
                                                              &context (lispm-desktop-look (lispm-ui-look-family pc)))
  "Draw on SVG the ground of a PC header strip WIDTH pixels wide, in
PALETTE: grey over the look's :strip-lines."
  (let* ((h lispm-desktop-platinum-header-strip-height)
         (lines (lispm-desktop-pc-colors palette (lispm-ui-look-metric :strip-lines))))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :chrome))
    (seq-do-indexed (lambda (color i)
                      (lispm-ui-svg-paint svg 0 (+ (- h (length lines)) i) width 1 color))
                    lines)))

(cl-defmethod lispm-desktop-platinum-draw-header-strip (palette width
                                                                &context (lispm-desktop-look (lispm-ui-look-family pc))
                                                                &optional label left)
  "Return a PC look's strip under a title bar WIDTH pixels wide: its
ground, LABEL centred in the small font above its lines, clear of LEFT
pixels of opening before it."
  (let* ((h lispm-desktop-platinum-header-strip-height)
         (left (or left 0))
         (svg (svg-create width h)))
    (lispm-desktop-platinum--draw-header-ground svg width palette)
    (when label
      (let ((x (- (/ (- (+ left width) (lispm-ui-text-width label 'lispm-ui-small))
                     2)
                  left)))
        (lispm-ui-svg-content svg label (if (> left 0) (max 8 x) x) 0
                              (- h (length (lispm-ui-look-metric :strip-lines)))
                              (plist-get palette :text) 'lispm-ui-small)))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-tab-edge (palette width
                                                            &context (lispm-desktop-look (lispm-ui-look-family pc)))
  "Return the pane's edge WIDTH pixels wide beside tabs: grey above, the
pane's lit line and the pane below."
  (let* ((h lispm-desktop-platinum-tab-height)
         (svg (svg-create width (+ h 3))))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 h width 1 (plist-get palette :light))
    (lispm-ui-svg-paint svg 0 (1+ h) width 2 (plist-get palette :content))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-placard (palette width height
                                                           &context (lispm-desktop-look (lispm-ui-look-family pc))
                                                           &key label font state)
  "Return a status panel WIDTH by HEIGHT pixels, sunk into the grey:
shaded along its top and left, lit along its bottom and right, on an
inactive window (STATE `inactive') as on the active one, as Windows'."
  (ignore state)
  (let ((svg (svg-create width height)))
    (lispm-ui-svg-paint svg 0 0 width height (plist-get palette :chrome))
    (lispm-ui-svg-edges svg 0 0 width height
                        (list (lispm-desktop-pc-shadow palette)) (list (plist-get palette :light)))
    (when label
      (let ((font (or font (lispm-ui-svg-font 'lispm-ui-list))))
        (lispm-ui-svg-label svg label (/ width 2.0)
                            (round (+ (/ height 2.0) (* 0.35 (plist-get font :size))))
                            (plist-get palette :text) font)))
    svg))

;;;; The desktop and the Control Strip

(defun lispm-desktop-pc-task-menu (&optional x y)
  "Pop up the PC Task List menu at X, Y: the open applications and windows,
Program Manager actions, and Arrange Icons, as double-clicking Windows 3.2's
desktop did."
  (interactive)
  (let ((apps (cond ((fboundp 'lispm-desktop-apps-menu-items)
                     (lispm-desktop-apps-menu-items))
                    ((fboundp 'lispm-desktop-apps-application-items)
                     (lispm-desktop-apps-application-items))))
        (lambda-items (and lispm-desktop-platinum-lambda-items-function
                           (lispm-desktop-platinum-lambda-items)))
        (arrange (lispm-desktop--arrange-items)))
    (lispm-ui-menu
     (append (when apps (append apps '(separator)))
             (when lambda-items (append lambda-items '(separator)))
             arrange)
     x y)))

(defun lispm-desktop-pc-mouse-task-menu (event)
  "Open the PC Task List menu when double-clicking the bare desktop at EVENT."
  (pcase-let ((`(,x . ,y) (lispm-desktop-popup-frame-xy event)))
    (lispm-desktop-pc-task-menu x y)))

(cl-defmethod lispm-desktop-platinum-draw-strip-segment (palette kind
                                                                 &context (lispm-desktop-look (lispm-ui-look-family pc))
                                                                 &key state icon menu focused behind side)
  "Return a segment of the Control Strip, as a PC toolbar drew its
buttons, its marks in the look's :strip-ink, the tab at its end grey in
the :tab bevel: KIND, STATE, ICON, MENU, FOCUSED, BEHIND and SIDE are as
Platinum's take them."
  (let* ((h lispm-desktop-platinum-strip-height)
         (w (lispm-desktop-platinum-strip-segment-width kind))
         (svg (svg-create w h))
         (ink (lispm-desktop-pc-color palette (lispm-ui-look-metric :strip-ink)))
         (shadow (lispm-desktop-pc-shadow palette)))
    (if (eq kind 'tab)
        (let ((x (if (eq side 'right) 4 0)))
          (lispm-ui-svg-paint svg 0 0 w h (or behind (plist-get palette :desktop)))
          (lispm-desktop-pc-svg-raise svg x 0 13 h palette :tab)
          (dotimes (i 4)
            (lispm-ui-svg-paint svg (+ x 4) (+ 6 (* 3 i)) 5 1 shadow)))
      (lispm-ui-svg-bevel-button svg 0 0 palette w h
                                 :state (and (memq state '(pressed disabled)) state))
      (pcase kind
        ('collapse (lispm-ui-svg-paint svg 4 11 7 2 ink))
        ((or 'left 'right)
         (lispm-ui-svg-arrow svg 5 8 4 kind (if (eq state 'disabled) shadow ink)))
        ('module
         (when focused
           (lispm-ui-svg-dotted svg 2 2 (- w 4) (- h 4) (plist-get palette :text)))
         (cond ((stringp icon) (lispm-ui-svg-icon svg icon 3 4 16))
               (icon (lispm-ui-svg-embed svg icon 3 4 16 16)))
         (when menu
           (lispm-ui-svg-arrow svg 20 10 3 'down ink)))))
    svg))

;;;; Faces

(cl-defmethod lispm-desktop-platinum-apply-look-faces (palette &context (lispm-desktop-look (lispm-ui-look-family pc)))
  "Set the faces the PC looks draw otherwise than Platinum, in PALETTE:
lists and dialogs on the window colour, rows without Platinum's lit
lines, status panels sunk into the grey, child frames and dividers in
the look's :child-frame-border and :dividers."
  (let ((pane (plist-get palette :content))
        (shadow (lispm-desktop-pc-shadow palette)))
    (set-face-attribute 'lispm-desktop-platinum-list-body nil :background pane)
    (set-face-attribute 'lispm-desktop-platinum-sorted nil :background pane)
    (set-face-attribute 'lispm-desktop-platinum-row-group nil
                        :background (or (lispm-ui-blend pane (plist-get palette :chrome) 0.25)
                                        'unspecified))
    (set-face-attribute 'lispm-desktop-platinum-row nil :overline 'unspecified)
    (dolist (face '(lispm-desktop-platinum-placard lispm-desktop-platinum-placard-inactive))
      (set-face-attribute face nil :background (plist-get palette :chrome)
                          :box `(:line-width (1 . 1) :color ,shadow :style pressed-button)))
    (set-face-attribute 'lispm-desktop-platinum-header nil
                        :background (plist-get palette :chrome) :foreground (plist-get palette :text)
                        :box `(:line-width (1 . 4) :color ,(plist-get palette :chrome)))
    (set-face-attribute 'tooltip nil :background (plist-get palette :menu)
                        :foreground (plist-get palette :menu-text))
    (set-face-attribute 'child-frame-border nil
                        :background (lispm-desktop-pc-color palette (lispm-ui-look-metric :child-frame-border)))
    ;; Tiled windows meet across a border, between its first and last pixels.
    (pcase-let ((`(,divider ,first ,last) (lispm-desktop-pc-colors palette (lispm-ui-look-metric :dividers))))
      (set-face-attribute 'window-divider nil :foreground divider)
      (set-face-attribute 'window-divider-first-pixel nil :foreground first)
      (set-face-attribute 'window-divider-last-pixel nil :foreground last))))

(provide 'lispm-desktop-pc)
;;; lispm-desktop-pc.el ends here
