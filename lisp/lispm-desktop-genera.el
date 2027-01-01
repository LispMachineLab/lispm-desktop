;;; lispm-desktop-genera.el --- Symbolics Genera's look and Dynamic Windows chrome  -*- lexical-binding: t; -*-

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

;; The standalone look `genera': the high-contrast 1-bit monochrome
;; Dynamic Windows interface inspired by Symbolics Open Genera 2.0,
;; adapted for LispM Desktop and completely independent of both Mac OS 9
;; (`platinum') and Windows 3.2 (`pc'):
;;
;;   screen      full-screen `Dynamic Lisp Listener 1' with no desktop
;;               icons, no top menu bar, and no bottom-left Control Strip
;;   headers     paper-white pane label bars with bold-italic black titles,
;;               a 1-bit Command Menu box at the left, and Bury / Expand
;;               boxes at the right
;;   frames      1-bit double-rule Dynamic Windows borders (3px outer black
;;               rule, 2px white gap, 1px inner black rule)
;;   scrollbars  1-bit vertical and horizontal tracks with empty square
;;               end-boxes (`□') and 45-degree diagonal-hatched (`////')
;;               elevator bars
;;   who-line    white-ground Who-Line and 2-line inverse-video black Mouse
;;               Documentation Line at the bottom of the screen
;;   menus       1-bit Command Menus on paper white, framed in black with a
;;               2px drop edge, items inverted in solid black under the mouse

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui-base)
(require 'lispm-ui-text)
(require 'lispm-ui-look-genera)
(require 'lispm-desktop-look)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-welcome)

(defconst lispm-desktop-genera-button-width 18
  "Width in pixels of a Genera pane label bar's 1-bit control boxes.")

(defconst lispm-desktop-genera-box-width (1+ lispm-desktop-genera-button-width)
  "Width in pixels of a Genera pane label bar box including its dividing rule.")

(defconst lispm-desktop-genera-scroll-button 16
  "Size in pixels of a Genera scroll bar's square end-box.")

(defconst lispm-desktop-genera-alert-border 6
  "Depth in pixels of a Genera notification dialog's double-rule border.")

(defconst lispm-desktop-genera-families
  '("JetBrains Mono" "SF Mono" "Menlo" "Monaco" "Cascadia Mono" "Consolas" "DejaVu Sans Mono" "Courier")
  "Font families of Genera's label bars, Command Menus and Who-Line.")

(defconst lispm-desktop-genera-who-line-format
  '((:eval (lispm-desktop-genera-who-line)))
  "LispM's Who-Line on the root screen in the `genera' look.")

(defconst lispm-desktop-genera--doc-height 36
  "Pixel height of the two-line Mouse Documentation Line.")

(defconst lispm-desktop-genera--footer-height (+ lispm-desktop-genera--doc-height 28)
  "Pixels reserved for the pane label, scroll bar and documentation.")

(lispm-ui-look-extend
 'genera
 :description (lispm-desktop-tr-noop "Symbolics Genera's monochrome Dynamic Windows: inverse-video labels, Who-Line and Command Menus")
 :theme 'genera
 :icons '("genera")
 :menu-bar nil
 :control-strip nil
 :icon-side nil
 :floating-apps t
 :title-double-click 'zoom
 :placards #'lispm-desktop-genera-placards
 :mode-line lispm-desktop-genera-who-line-format
 :desktop-footer #'lispm-desktop-genera--desktop-footer
 :background-menu #'lispm-desktop-genera-system-menu
 :background-double-click #'lispm-desktop-genera-mouse-system-menu
 :background-open #'lispm-desktop-genera-listener-ret)

(defun lispm-desktop-genera--look-p (&optional look)
  "Return `genera' when LOOK is `genera' or inherits from `genera'."
  (let ((name (or look lispm-desktop-look)))
    (and (or (eq name 'genera)
             (eq (lispm-ui-look-get :parent name) 'genera)
             (eq (lispm-ui-look-family name) 'genera))
         'genera)))

(cl-generic-define-generalizer lispm-desktop-genera--generalizer
  50 (lambda (look &rest _) `(lispm-desktop-genera--look-p ,look))
  (lambda (tag &rest _) (and (eq tag 'genera) '((lispm-desktop-genera-look genera)))))

(cl-defmethod cl-generic-generalizers ((_specializer (head lispm-desktop-genera-look)))
  "Support for (lispm-desktop-genera-look genera) specializers."
  (list lispm-desktop-genera--generalizer))

;;;; Paper-white bold-italic pane headers and Pane Command Menu

(defalias 'lispm-desktop-genera--ink-label #'lispm-ui-genera-ink-label)
(defalias 'lispm-desktop-genera-draw-caption #'lispm-ui-genera-draw-caption)

(defun lispm-desktop-genera-draw-box (palette kind &optional pressed)
  "Return an SVG of a Genera 1-bit pane header box of KIND (`menu',
`collapse', `zoom' or `restore'), inverted in solid black when PRESSED."
  (let* ((w lispm-desktop-genera-button-width)
         (h lispm-ui-title-bar-height)
         (svg (svg-create (1+ w) h))
         (outline (plist-get palette :outline))
         (bg (if pressed outline (plist-get palette :content)))
         (fg (if pressed (plist-get palette :content) outline)))
    (if (eq kind 'menu)
        (progn
          (lispm-ui-svg-paint svg 0 0 w (1- h) bg)
          (lispm-ui-svg-paint svg w 0 1 h outline)
          (lispm-ui-svg-paint svg 0 (1- h) w 1 outline)
          (dolist (dy '(-4 0 4))
            (lispm-ui-svg-paint svg 4 (+ (/ h 2) dy -1) (- w 8) 1 fg)))
      (lispm-ui-svg-paint svg 0 0 1 h outline)
      (lispm-ui-svg-paint svg 1 0 w (1- h) bg)
      (lispm-ui-svg-paint svg 1 (1- h) w 1 outline)
      (pcase kind
        ('collapse
         (lispm-ui-svg-paint svg 5 (- h 7) (- w 8) 2 fg))
        ('restore
         (lispm-ui-svg-outline svg 7 4 7 6 fg)
         (lispm-ui-svg-paint svg 4 7 7 6 bg)
         (lispm-ui-svg-outline svg 4 7 7 6 fg)
         (lispm-ui-svg-paint svg 4 7 7 2 fg))
        (_
         (lispm-ui-svg-outline svg 5 4 (- w 8) (- h 9) fg)
         (lispm-ui-svg-paint svg 5 4 (- w 8) 2 fg))))
    svg))

(defvar lispm-desktop-editor--frame)
(declare-function lispm-desktop-editor-activate "lispm-desktop-editor" ())
(declare-function lispm-desktop-editor-close "lispm-desktop-editor" ())
(declare-function lispm-desktop-editor-kill "lispm-desktop-editor" ())
(declare-function lispm-desktop-browser-workspace-p "lispm-desktop-browser" ())
(declare-function lispm-desktop-app-window-id "lispm-desktop-app-window" (frame))
(declare-function lispm-desktop-app-window-kill "lispm-desktop-app-window" (id-or-frame))

(defun lispm-desktop-genera-bury-window (&optional window)
  "Bury WINDOW (or the selected window) in Open Genera style:
hide its floating pane behind `Dynamic Lisp Listener 1' without killing
its buffers, or bury the buffer of a split pane."
  (interactive)
  (let* ((window (if (window-live-p window) window (selected-window)))
         (frame (window-frame window)))
    (cond
     ((window-parameter window 'window-side)
      (lispm-desktop-platinum-close-window window))
     ((and (bound-and-true-p lispm-desktop-editor--frame)
           (eq frame lispm-desktop-editor--frame)
           (fboundp 'lispm-desktop-editor-close))
      (lispm-desktop-editor-close))
     ((and (frame-live-p frame)
           (frame-parameter frame 'lispm-desktop-window))
      (set-frame-parameter frame 'lispm-desktop-buried t)
      (let ((next (lispm-desktop-apps-focus-after frame)))
        (lispm-desktop-platinum-hide-window frame)
        (unless (or next (lispm-desktop-apps-hidden-p))
          (when (fboundp 'lispm-desktop-activate)
            (lispm-desktop-activate)))))
     ((and (fboundp 'lispm-desktop-browser-workspace-p)
           (lispm-desktop-browser-workspace-p))
      (when (fboundp 'lispm-desktop-activate)
        (lispm-desktop-activate)))
     ((window-combined-p window)
      (with-selected-window window
        (bury-buffer))))))

(defun lispm-desktop-genera-kill-window (&optional window)
  "Kill WINDOW (or the selected window) in Open Genera style:
destroy its floating application, Finder or Emacs frame and clear its
residual state, or close a split pane."
  (interactive)
  (let* ((window (if (window-live-p window) window (selected-window)))
         (frame (window-frame window))
         (buffer (window-buffer window)))
    (cond
     ((eq (window-parameter window 'window-side) 'left)
      (lispm-desktop-platinum-close-window window))
     ((equal (buffer-name buffer) lispm-desktop-buffer-name)
      (message "Dynamic Lisp Listener 1 is the root screen."))
     ((and (bound-and-true-p lispm-desktop-editor--frame)
           (eq frame lispm-desktop-editor--frame))
      (if (and (not (lispm-desktop-platinum--box-function window :close))
               (not (window-parameter window 'window-side))
               (cdr (lispm-desktop-platinum-main-windows frame)))
          (lispm-desktop-platinum-close-window window)
        (if (fboundp 'lispm-desktop-editor-kill)
            (lispm-desktop-editor-kill)
          (lispm-desktop-editor-close))))
     ((and (frame-live-p frame)
           (frame-parameter frame 'lispm-desktop-window)
           (fboundp 'lispm-desktop-app-window-kill))
      (if (and (not (window-parameter window 'window-side))
               (not (window-parameter window 'lispm-desktop-chrome))
               (cdr (lispm-desktop-platinum-main-windows frame))
               (not (lispm-desktop-app-window-id frame)))
          (lispm-desktop-platinum-close-window window)
        (lispm-desktop-app-window-kill (or (lispm-desktop-app-window-id frame) frame))))
     ((and (fboundp 'lispm-desktop-browser-workspace-p)
           (lispm-desktop-browser-workspace-p)
           (fboundp 'lispm-desktop-app-window-kill))
      (lispm-desktop-app-window-kill 'browser))
     (t
      (lispm-desktop-platinum-close-window window)))))

(defun lispm-desktop-genera--frame-screen-xy (frame x y)
  "Return X, Y in FRAME as (SCREEN-X . SCREEN-Y) on its root screen."
  (if-let* ((_ (frame-live-p frame))
            (parent (lispm-desktop-platinum-window-parent frame)))
      (pcase-let ((`(,wx . ,wy) (lispm-desktop-platinum-window-position frame))
                  (border (or (frame-parameter frame 'child-frame-border-width) 0)))
        (cons (+ wx border x) (+ wy border y)))
    (cons x y)))

(defun lispm-desktop-genera--window-screen-xy (window x y)
  "Return X, Y in WINDOW's frame as (SCREEN-X . SCREEN-Y) on the root screen."
  (lispm-desktop-genera--frame-screen-xy
   (and (window-live-p window) (window-frame window)) x y))

(defun lispm-desktop-genera--desktop-only-label-p (label)
  "Return non-nil when LABEL names a desktop-icon command irrelevant to Genera."
  (and (stringp label)
       (member label
               (list "Make Alias on Desktop"
                     "Remove from Desktop"
                     (and (fboundp 'lispm-desktop-tr)
                          (lispm-desktop-tr "Make Alias on Desktop"))
                     (and (fboundp 'lispm-desktop-tr)
                          (lispm-desktop-tr "Remove from Desktop"))))))

(defun lispm-desktop-genera--active-items (items)
  "Return menu ITEMS filtered to actionable, enabled commands in Genera.
Drops disabled items (`:enabled nil'), desktop-icon-only items, and submenus
whose active items are empty."
  (let ((out nil))
    (dolist (item items)
      (cond
       ((eq item 'separator)
        (push 'separator out))
       ((consp item)
        (let ((enabled (if (plist-member item :enabled)
                           (plist-get item :enabled)
                         t))
              (label (plist-get item :label))
              (submenu (plist-get item :submenu))
              (action (plist-get item :action)))
          (when (and enabled
                     (not (lispm-desktop-genera--desktop-only-label-p label)))
            (cond
             (submenu
              (if (functionp submenu)
                  (let ((copy (copy-sequence item)))
                    (plist-put copy :submenu
                               (lambda ()
                                 (lispm-desktop-genera--active-items
                                  (funcall submenu))))
                    (push copy out))
                (let ((active-sub (lispm-desktop-genera--active-items submenu)))
                  (when active-sub
                    (let ((copy (copy-sequence item)))
                      (plist-put copy :submenu active-sub)
                      (push copy out))))))
             (action
              (push item out))))))))
    (lispm-desktop-genera--dedup-items (nreverse out))))

(defun lispm-desktop-genera-window-operation-items (&optional window)
  "Return Dynamic Windows operation items for WINDOW (or the selected window).
Derived from `lispm-desktop-platinum-window-controls' and floating frame state."
  (let* ((window (if (window-live-p window) window (selected-window)))
         (frame (window-frame window))
         (floating (and (frame-live-p frame)
                        (frame-parameter frame 'lispm-desktop-window))))
    (pcase-let ((`(,close ,zoom ,_collapse)
                 (lispm-desktop-platinum-window-controls window)))
      (lispm-desktop-genera--active-items
       (list (list :label "Bury"
                   :enabled (and (or floating (window-combined-p window)) t)
                   :action (lambda () (lispm-desktop-genera-bury-window window)))
             (list :label "Expand"
                   :enabled (and zoom t)
                   :action (lambda () (lispm-desktop-platinum-zoom-window window)))
             (list :label "Move"
                   :enabled (and floating t)
                   :action (lambda ()
                             (when (frame-live-p frame)
                               (lispm-desktop-platinum-drag-outline frame 'move))))
             (list :label "Reshape"
                   :enabled (and floating t)
                   :action (lambda ()
                             (when (frame-live-p frame)
                               (lispm-desktop-platinum-drag-outline frame 'grow))))
             'separator
             (list :label "Kill"
                   :enabled (and close t)
                   :action (lambda () (lispm-desktop-genera-kill-window window)))
             (list :label "Refresh"
                   :action #'redraw-display))))))

(defun lispm-desktop-genera-window-menu (&optional window x y)
  "Pop up Genera's Pane Command Menu for WINDOW at X, Y (or under its label)."
  (interactive (list (selected-window)))
  (let ((window (if (window-live-p window) window (selected-window))))
    (pcase-let* ((`(,left ,top ,_ ,_) (window-pixel-edges window))
                 (margins (lispm-desktop-platinum-window-box-margins window))
                 (`(,sx . ,sy)
                  (if (and x y)
                      (lispm-desktop-genera--window-screen-xy window x y)
                    (lispm-desktop-genera--window-screen-xy
                     window
                     (+ left (lispm-desktop-look-box-margin (car margins)))
                     (+ top (window-tab-line-height window)))))
                 (frame (window-frame window))
                 (app-menus (lispm-desktop-genera-app-menu-items))
                 (select-items (and (not noninteractive)
                                    (lispm-desktop-genera-select-items))))
      (let ((lispm-ui-menu-parent
             (or (lispm-desktop-platinum-window-parent frame) frame)))
        (lispm-ui-menu
         (lispm-desktop-genera--active-items
          (append
           (lispm-desktop-genera-window-operation-items window)
           (when app-menus (cons 'separator app-menus))
           (list 'separator
                 (list :label "Select"
                       :submenu #'lispm-desktop-genera-select-items)
                 (list :label "Create"
                       :submenu (lambda () (lispm-desktop-genera-create-items t))))
           (when select-items (cons 'separator select-items))))
         sx sy)))))

(cl-defmethod lispm-desktop-platinum-window-menu (window &context (lispm-desktop-look (lispm-desktop-genera-look genera)))
  "Pop up WINDOW's Genera Pane Command Menu."
  (lispm-desktop-genera-window-menu window))

(defun lispm-desktop-genera-mouse-window-menu (event)
  "Pop up Genera's Pane Command Menu where EVENT right-clicked a pane label."
  (interactive "e")
  (let* ((posn (event-start event))
         (window (or (and posn (windowp (posn-window posn)) (posn-window posn))
                     (selected-window)))
         (xy (lispm-desktop-popup-frame-xy event)))
    (when (windowp window)
      (select-window window))
    (lispm-desktop-genera-window-menu window (car xy) (cdr xy))))

(defvar lispm-desktop-genera-title-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map lispm-desktop-platinum-title-map)
    (keymap-set map "<tab-line> <down-mouse-2>" #'lispm-desktop-genera-mouse-window-menu)
    (keymap-set map "<tab-line> <mouse-2>" #'ignore)
    (keymap-set map "<tab-line> <down-mouse-3>" #'lispm-desktop-genera-mouse-window-menu)
    (keymap-set map "<tab-line> <mouse-3>" #'ignore)
    (keymap-set map "<tab-line> C-<down-mouse-1>" #'lispm-desktop-genera-mouse-window-menu)
    (keymap-set map "<tab-line> C-<mouse-1>" #'ignore)
    map)
  "Keymap of a Genera Dynamic Windows pane label bar:
Mouse-L drags the pane (`Move'); Mouse-R (or Mouse-M / C-Mouse-L) opens
the Pane Command Menu (`Bury', `Kill', `Move', `Reshape', `Expand',
`Select', `Create').")

(cl-defmethod lispm-desktop-platinum-draw-title-bar (width active _icon title modified controls
                                                           &context (lispm-desktop-look (lispm-desktop-genera-look genera))
                                                           &optional _pressed status _edges margins)
  "Return a Genera Dynamic Windows pane header WIDTH pixels wide reading TITLE:
a pure paper-white label bar with bold-italic black text and a 1px bottom
rule, without PC or Mac button boxes."
  (pcase-let* ((face (if active 'lispm-ui-title 'lispm-ui-title-inactive))
               (layout (lispm-ui-title-layout width width controls margins))
               (label-x (plist-get layout :label-x))
               (label (lispm-desktop-platinum-title-label
                       title (and modified " *") status (plist-get layout :title) face))
               (palette lispm-ui-current-palette))
    (propertize " " 'display
                (lispm-ui-look-image
                 (list 'genera-caption width active
                       (and label (lispm-ui-content-key label))
                       label-x)
                 (lambda ()
                   (lispm-desktop-genera-draw-caption
                    palette width active label label-x)))
                'keymap lispm-desktop-genera-title-map
                'help-echo (lispm-desktop-platinum-status-help
                            "Mouse-L: Drag to Move;  Mouse-R: Window Operations (Bury, Kill, Reshape, Expand, Select, Create)"
                            status))))

;;;; 1-bit Dynamic Windows double-rule pane frames and grow box

(cl-defmethod lispm-desktop-platinum-draw-window-frame (palette width height
                                                                &context (lispm-desktop-look (lispm-desktop-genera-look genera))
                                                                &key active)
  "Return a Genera 1-bit double-rule window frame WIDTH by HEIGHT pixels:
a thick 3px outer black border (1px when inactive), a paper-white gap, and an
inner 1px black rule around the pane."
  (let* ((w width)
         (h height)
         (svg (svg-create w h))
         (outline (plist-get palette :outline))
         (band (plist-get palette :content)))
    (lispm-ui-svg-paint svg 0 0 w h band)
    (lispm-ui-svg-outline svg 0 0 w h outline)
    (when active
      (lispm-ui-svg-outline svg 1 1 (- w 2) (- h 2) outline)
      (lispm-ui-svg-outline svg 2 2 (- w 4) (- h 4) outline))
    (lispm-ui-svg-paint svg 5 1 1 (- h 7) outline)
    (lispm-ui-svg-paint svg (- w 7) 1 1 (- h 7) outline)
    (lispm-ui-svg-paint svg 5 (- h 7) (- w 11) 1 outline)
    svg))

(cl-defmethod lispm-desktop-platinum-draw-grow-box (palette height
                                                            &context (lispm-desktop-look (lispm-desktop-genera-look genera)))
  "Return a 1-bit Genera corner resize box, sixteen pixels square, in PALETTE."
  (let* ((s 16)
         (svg (svg-create s height))
         (y (/ (- height s) 2))
         (outline (plist-get palette :outline)))
    (lispm-ui-svg-paint svg 0 0 s height (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 y s s (plist-get palette :content))
    (lispm-ui-svg-outline svg 0 y s s outline)
    (lispm-ui-svg-paint svg 4 (+ y 10) 7 2 outline)
    (lispm-ui-svg-paint svg 9 (+ y 5) 2 7 outline)
    svg))

;;;; 1-bit Desktop Chrome (controls, menus, alerts and scroll bars live in `lispm-ui-look-genera')

(cl-defmethod lispm-desktop-platinum--draw-header-ground (svg width palette
                                                              &context (lispm-desktop-look (lispm-desktop-genera-look genera)))
  "Draw on SVG the ground of a Genera header strip WIDTH pixels wide:
paper white over a 1px black rule."
  (let ((h lispm-desktop-platinum-header-strip-height))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :content))
    (lispm-ui-svg-paint svg 0 (1- h) width 1 (plist-get palette :outline))))

(cl-defmethod lispm-desktop-platinum-draw-header-strip (palette width
                                                                &context (lispm-desktop-look (lispm-desktop-genera-look genera))
                                                                &optional label left)
  "Return a Genera strip under a pane header WIDTH pixels wide."
  (let* ((h lispm-desktop-platinum-header-strip-height)
         (left (or left 0))
         (svg (svg-create width h)))
    (lispm-desktop-platinum--draw-header-ground svg width palette)
    (when label
      (let ((x (- (/ (- (+ left width) (lispm-ui-text-width label 'lispm-ui-small))
                     2)
                  left)))
        (lispm-ui-svg-content svg label (if (> left 0) (max 8 x) x) 0 (1- h)
                              (plist-get palette :outline) 'lispm-ui-small)))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-placard (palette width height
                                                           &context (lispm-desktop-look (lispm-desktop-genera-look genera))
                                                           &key label font state)
  "Return a Genera Who-Line plate WIDTH by HEIGHT pixels: a crisp 1px
black-outlined box on paper white with a 1px drop edge when active."
  (let ((svg (svg-create width height))
        (outline (plist-get palette :outline))
        (active (not (eq state 'inactive)))
        (pressed (eq state 'pressed)))
    (lispm-ui-svg-paint svg 0 0 width height
                        (if pressed outline (plist-get palette (if active :content :chrome))))
    (lispm-ui-svg-outline svg 0 0 width height outline)
    (when active
      (lispm-ui-svg-paint svg 1 (1- height) (1- width) 1 outline)
      (lispm-ui-svg-paint svg (1- width) 1 1 (1- height) outline))
    (when label
      (let ((font (or font (lispm-ui-svg-font 'lispm-ui-list))))
        (lispm-ui-svg-label svg label (/ width 2.0)
                            (round (+ (/ height 2.0) (* 0.35 (plist-get font :size))))
                            (if pressed (plist-get palette :content) outline) font)))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-tab (palette label width
                                                       &context (lispm-desktop-look (lispm-desktop-genera-look genera))
                                                       &key front face)
  "Return a 1-bit Genera tab WIDTH pixels wide reading LABEL: inverse-video
black when in FRONT, paper white outlined in black when behind."
  (let* ((face (or face 'lispm-ui-title))
         (h lispm-desktop-platinum-tab-height)
         (w width)
         (svg (svg-create w (+ h 3)))
         (outline (plist-get palette :outline))
         (bg (if front outline (plist-get palette :content)))
         (fg (if front (plist-get palette :content) outline)))
    (lispm-ui-svg-paint svg 0 0 w (+ h 3) (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 (1+ h) w 2 (plist-get palette :content))
    (lispm-ui-svg-paint svg 0 h w 1 outline)
    (lispm-ui-svg-paint svg 1 1 (- w 2) h bg)
    (lispm-ui-svg-outline svg 1 1 (- w 2) (1+ h) outline)
    (lispm-ui-svg-content
     svg (lispm-desktop-genera--ink-label label fg)
     (/ (- w (lispm-ui-text-width label face)) 2) 1 h fg face)
    svg))

(cl-defmethod lispm-desktop-platinum-draw-tab-edge (palette width
                                                            &context (lispm-desktop-look (lispm-desktop-genera-look genera)))
  "Return the pane's top edge WIDTH pixels wide beside Genera tabs."
  (let* ((h lispm-desktop-platinum-tab-height)
         (svg (svg-create width (+ h 3))))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 h width 1 (plist-get palette :outline))
    (lispm-ui-svg-paint svg 0 (1+ h) width 2 (plist-get palette :content))
    svg))

(cl-defmethod lispm-desktop--draw-icon (spec x y selected label-width family size ascent
                                             &context (lispm-desktop-look (lispm-desktop-genera-look genera)))
  "Return SVG of the icon SPEC in Genera's 1-bit monochrome style: its
label inverted in solid black when SELECTED."
  (let* ((palette lispm-ui-current-palette)
         (ground (if selected (plist-get palette :outline) (lispm-desktop--color)))
         (ink (if selected (plist-get palette :content) (plist-get palette :outline))))
    (concat
     (lispm-desktop--nest (lispm-desktop--item-icon spec) nil
                          (- (+ x (/ lispm-desktop-column 2)) (/ lispm-desktop-icon-size 2)) y)
     (lispm-desktop--icon-label spec x y label-width family size ascent ground ink))))

(require 'lispm-desktop-genera-agent "genera/lispm-desktop-genera-agent")

(require 'lispm-desktop-genera-welcome "genera/lispm-desktop-genera-welcome")

(cl-defmethod lispm-desktop--background (width height &context (lispm-desktop-look (lispm-desktop-genera-look genera))
                                               &optional picture)
  "Return SVG of LispM's `Dynamic Lisp Listener 1' screen WIDTH by HEIGHT:
a double-rule outer frame, 1-bit diagonal-hatched scroll bars, the
`Dynamic Lisp Listener 1' pane label, LispM's and GNU Emacs's logos,
system herald, Listener input and output,
and the 2-line inverse-video black Mouse Documentation Line."
  (if (and (stringp picture) (not (string-empty-p picture))
           (file-regular-p picture) (file-readable-p picture))
      (cl-call-next-method)
    (lispm-desktop-genera-welcome-svg width height nil)))

(cl-defmethod lispm-desktop--text-desktop (width height &context (lispm-desktop-look (lispm-desktop-genera-look genera))
                                                 &optional _image)
  "Return the `Dynamic Lisp Listener 1' welcome screen as text for TUI mode."
  (let ((cols (if (> width 240) (window-body-width) width))
        (rows (if (> height 120) (window-body-height) height)))
    (lispm-desktop-genera-welcome-text cols rows)))

(require 'lispm-desktop-genera-listener "genera/lispm-desktop-genera-listener")

(defun lispm-desktop-genera-system-menu (&optional x y window)
  "Pop up LispM's Genera System Menu at X, Y on the root screen for WINDOW."
  (interactive)
  (let* ((window (if (window-live-p window) window (selected-window)))
         (frame (window-frame window))
         (lispm-ui-menu-parent
          (or (lispm-desktop-platinum-window-parent frame) frame)))
    (lispm-ui-menu (lispm-desktop-genera-system-items window) x y)))

(cl-defmethod lispm-desktop-popup-augment-items (items &context (lispm-desktop-look (lispm-desktop-genera-look genera)) &optional window)
  "Include LispM's Genera System Menu items in right-click menus of any pane."
  (let* ((window (if (window-live-p window) window (selected-window)))
         (active (lispm-desktop-genera--active-items items))
         (system (lispm-desktop-genera-system-items window)))
    (lispm-desktop-genera--active-items
     (cond
      ((and (with-current-buffer (window-buffer window)
              (derived-mode-p 'lispm-finder-mode))
            system)
       (append active
               (list 'separator
                     (list :label (lispm-desktop-tr "LispM System Menu")
                           :submenu system))))
      (active (append active (cons 'separator system)))
      (t system)))))

(defun lispm-desktop-genera-mouse-system-menu (event)
  "Pop up LispM's System Menu where EVENT clicked."
  (interactive "e")
  (let* ((posn (event-start event))
         (window (or (and posn (windowp (posn-window posn)) (posn-window posn))
                     (selected-window)))
         (frame (window-frame window))
         (xy (lispm-desktop-popup-frame-xy event)))
    (pcase-let ((`(,sx . ,sy)
                 (lispm-desktop-genera--frame-screen-xy frame (car xy) (cdr xy))))
      (lispm-desktop-genera-system-menu sx sy window))))

(defun lispm-desktop-genera--press-placard (event target action)
  "Track EVENT over TARGET and call ACTION on the original pane on release."
  (when-let* (((lispm-ui-modal-mouse-down-p event))
              (start (event-start event))
              (window (posn-window start))
              ((window-live-p window))
              ((eq (posn-area start) 'mode-line))
              ((eq target (lispm-desktop-platinum--press-target start)))
              (buffer (window-buffer window))
              (tick (buffer-chars-modified-tick buffer))
              (same (lispm-desktop-platinum-same-target-p start))
              (unchanged (lambda ()
                           (and (window-live-p window)
                                (eq (window-buffer window) buffer)
                                (= tick (buffer-chars-modified-tick buffer))))))
    ;; Timers can replace the buffer or rewrite it in place.  A repaint
    ;; that changes only text properties leaves the same pane in place.
    (unwind-protect
        (lispm-desktop-platinum-press
         start
         (lambda (pos) (and (funcall unchanged) (funcall same pos)))
         (lambda () (when (funcall unchanged) (funcall action window))))
      ;; The shared tracker clears live windows.  A deleted window can
      ;; return with its parameters when a configuration is restored.
      (unless (window-live-p window)
        (set-window-parameter window 'lispm-ui-pressed nil)))))

(defun lispm-desktop-genera-mouse-bury-window (event)
  "Track EVENT on [Bury] and bury the pane if released on it."
  (interactive "e")
  (lispm-desktop-genera--press-placard event 'genera-bury #'lispm-desktop-genera-bury-window))

(defun lispm-desktop-genera-mouse-kill-window (event)
  "Track EVENT on [Kill] and close the pane if released on it."
  (interactive "e")
  (lispm-desktop-genera--press-placard event 'genera-kill #'lispm-desktop-genera-kill-window))

(defvar-keymap lispm-desktop-genera-who-line-map
  :doc "Keymap of Genera's Who-Line and Select placard."
  "<mode-line> <down-mouse-1>" #'lispm-desktop-genera-mouse-system-menu
  "<mode-line> <mouse-1>" #'ignore
  "<mode-line> <down-mouse-3>" #'lispm-desktop-genera-mouse-system-menu
  "<mode-line> <mouse-3>" #'ignore)

(defvar-keymap lispm-desktop-genera-bury-placard-map
  :doc "Keymap of Genera's `[Bury]' placard."
  "<mode-line> <down-mouse-1>" #'lispm-desktop-genera-mouse-bury-window
  "<mode-line> <mouse-1>" #'ignore
  "<mode-line> <drag-mouse-1>" #'ignore
  "<mode-line> <down-mouse-3>" #'lispm-desktop-genera-mouse-window-menu
  "<mode-line> <mouse-3>" #'ignore)

(defvar-keymap lispm-desktop-genera-kill-placard-map
  :doc "Keymap of Genera's `[Kill]' placard."
  "<mode-line> <down-mouse-1>" #'lispm-desktop-genera-mouse-kill-window
  "<mode-line> <mouse-1>" #'ignore
  "<mode-line> <drag-mouse-1>" #'ignore
  "<mode-line> <down-mouse-3>" #'lispm-desktop-genera-mouse-window-menu
  "<mode-line> <mouse-3>" #'ignore)

(defun lispm-desktop-genera-placards (active)
  "Return Genera's `[Select]', `[Bury]' and `[Kill]' placards at the left
of a window's bottom edge."
  (list (lispm-desktop-platinum-placard
         "[Select]"
         :active active :menu t :keymap lispm-desktop-genera-who-line-map
         :help "Click for LispM System Menu (Select / Create / Window Operations)")
        (lispm-desktop-platinum-placard
         "[Bury]"
         :active active :target 'genera-bury :keymap lispm-desktop-genera-bury-placard-map
         :help "Click to bury this pane behind Dynamic Lisp Listener 1")
        (lispm-desktop-platinum-placard
         "[Kill]"
         :active active :target 'genera-kill :keymap lispm-desktop-genera-kill-placard-map
         :help "Click to close (Kill) this pane")))

(defface lispm-desktop-genera-who-line
  '((t :background "#FFFFFF" :foreground "#000000" :overline "#000000"))
  "Face of LispM's white-ground Who-Line at screen bottom in the `genera' look."
  :group 'lispm-desktop)

(defun lispm-desktop-genera-who-line ()
  "Return LispM's bottom Who-Line in the `genera' look.
On the graphical native root Listener, attach the fixed bottom Genera chrome
SVG (pane label, horizontal bar, Mouse Documentation Line and Who-Line) as the
display property so scrolling buffer text never moves the bottom chrome."
  (let* ((width (window-body-width nil t))
         (state (if (and lispm-desktop-genera--listener-ai-active
                         (fboundp 'lispm-system-agent)
                         (fboundp 'lispm-agent-working-p)
                         (ignore-errors (lispm-agent-working-p (lispm-system-agent))))
                    (lispm-desktop-tr "Agent Run")
                  (lispm-desktop-tr "User Input")))
         (core (concat " [Select]   " state))
         (short (concat core "    LispM Desktop"))
         (dated (concat short "    " (format-time-string "%a %e %b %H:%M:%S")))
         (full (format "%s    %s@%s" dated (user-login-name) (system-name)))
         (line (seq-find
                (lambda (text)
                  (<= (lispm-ui-text-width (concat text " ") 'lispm-desktop-genera-who-line)
                      width))
                (list full dated short) core))
         (native-gui (and (display-images-p)
                          (equal (buffer-name) lispm-desktop-buffer-name)
                          (lispm-desktop-genera--native-root-p))))
    (if native-gui
        (propertize
         line
         'display (create-image
                   (lispm-desktop-genera--bottom-chrome-svg (window-pixel-width) line)
                   'svg t :scale 1 :ascent 'center)
         'face 'lispm-desktop-genera-who-line
         'keymap lispm-desktop-genera-who-line-map
         'help-echo (lispm-desktop-tr "LispM System Menu"))
      (propertize
       (concat line (propertize " " 'display '(space :align-to right)))
       'face 'lispm-desktop-genera-who-line
       'keymap lispm-desktop-genera-who-line-map
       'help-echo (lispm-desktop-tr "LispM System Menu")))))

(defun lispm-desktop-genera-sync-who-line ()
  "Sync the root screen's fixed chrome (`header-line', `mode-line' and fringes)."
  (when-let* ((buffer (get-buffer lispm-desktop-buffer-name)))
    (with-current-buffer buffer
      (let ((native (lispm-desktop-genera--native-root-p)))
        (setq-local mode-line-format (lispm-desktop-mode-line-format)
                    header-line-format (when native
                                         '((:eval (lispm-desktop-genera--header-chrome))))
                    left-fringe-width (if native 2 1)
                    right-fringe-width (if native 2 1))
        (dolist (win (get-buffer-window-list buffer nil t))
          (set-window-fringes win left-fringe-width right-fringe-width)))
      (force-mode-line-update t))))

(add-hook 'lispm-desktop-look-changed-hook #'lispm-desktop-genera-sync-who-line)
(add-hook 'lispm-desktop-mode-hook #'lispm-desktop-genera-sync-who-line)

(cl-defmethod lispm-desktop-platinum-apply-look-faces (palette &context (lispm-desktop-look (lispm-desktop-genera-look genera)))
  "Apply PALETTE to the Genera faces of LISPM-DESKTOP-LOOK.
Use outlined buttons, paper-white list bodies and placards, double-rule
dividers and the white-ground Who-Line."
  (let ((bg (plist-get palette :content))
        (fg (plist-get palette :outline)))
    (set-face-attribute 'lispm-desktop-platinum-list-body nil :background bg)
    (set-face-attribute 'lispm-desktop-platinum-sorted nil :background bg)
    (set-face-attribute 'lispm-desktop-platinum-row nil :overline 'unspecified)
    (set-face-attribute 'lispm-ui-button nil
                        :background bg :foreground fg
                        :box `(:line-width (1 . 1) :color ,fg))
    (dolist (face '(lispm-desktop-platinum-placard lispm-desktop-platinum-placard-inactive))
      (set-face-attribute face nil
                          :background bg :foreground fg
                          :box `(:line-width (1 . 1) :color ,fg)))
    (set-face-attribute 'lispm-desktop-platinum-header nil
                        :background bg :foreground fg
                        :box `(:line-width (1 . 1) :color ,fg))
    (set-face-attribute 'tooltip nil :background bg :foreground fg)
    (set-face-attribute 'child-frame-border nil :background fg)
    ;; Keep the five-pixel drag target.  Only the two edge pixels carry ink.
    (set-face-attribute 'window-divider nil :foreground bg)
    (set-face-attribute 'window-divider-first-pixel nil :foreground fg)
    (set-face-attribute 'window-divider-last-pixel nil :foreground fg)
    (set-face-attribute 'lispm-desktop-genera-who-line nil
                        :background bg :foreground fg
                        :overline fg
                        :family (face-attribute 'lispm-ui-list :family nil t)
                        :height 110 :weight 'normal))
  (lispm-desktop-genera-sync-who-line))

(provide 'lispm-desktop-genera)
;;; lispm-desktop-genera.el ends here
