;;; lispm-desktop-os2.el --- OS/2 2.0's Workplace Shell look for the chrome  -*- lexical-binding: t; -*-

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

;; The look `os2': the chrome drawn as OS/2 2.0's Workplace Shell drew
;; its windows, read off screenshots of OS/2 2.0 at 640 by 480:
;;
;;   title bars  the active one teal, its title white and bold, an inactive
;;               one pale grey, its title grey; grey lines along their top
;;               and bottom
;;   buttons     the system menu at the left, the window's own small icon
;;               on a raised square; minimize and maximize at the right,
;;               raised squares holding a small window and a large one
;;   borders     pale yellow round the active window, pale grey round the
;;               others, lit outside and grooved where the window starts
;;   menus       pale grey, raised, the item under the mouse in the
;;               highlight colour; a submenu's arrow on a small button
;;   controls    raised buttons outlined in black; scroll bars with arrow
;;               buttons at either end over a stippled track
;;   desktop     icons' titles straight on the desktop, a selected icon
;;               set on grey
;;
;; Every colour comes from the palette; the os2 theme supplies OS/2 2.0's
;; own scheme.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-desktop-look)
(require 'lispm-desktop-pc)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-i18n)

(defconst lispm-desktop-os2-button-width 18
  "Width in pixels of a title bar's buttons, the system menu's included.")

(lispm-ui-look-extend
 'os2
 :description (lispm-desktop-tr-noop "OS/2 2.0's Workplace Shell: teal title bars, pale yellow borders")
 :theme 'os2
 :icons '("os2")
 :menu-bar nil
 :control-strip nil
 :icon-side :left
 :floating-apps nil
 :title-double-click 'zoom
 :background-menu #'lispm-desktop-pc-task-menu
 :background-double-click #'lispm-desktop-pc-mouse-task-menu
 :box-help (list (lispm-desktop-tr-noop "System menu: restore, minimize, maximize, close")
                 (lispm-desktop-tr-noop "Minimize: roll up to the title bar")
                 (lispm-desktop-tr-noop "Maximize, or restore" "OS/2 2.0"))
 :system-menu (list (lispm-desktop-tr-noop "Restore" "OS/2 2.0") (lispm-desktop-tr-noop "Minimize" "OS/2 2.0")
                    (lispm-desktop-tr-noop "Maximize" "OS/2 2.0") (lispm-desktop-tr-noop "Close" "OS/2 2.0")))

;;;; Title bars

(cl-defmethod lispm-desktop-pc-draw-caption (palette width &context (lispm-desktop-look (eql os2))
                                                     &optional active label label-x)
  "Return an SVG of a stretch of title bar WIDTH pixels wide, in PALETTE:
the bar's colour, ACTIVE or not, between grey lines along its top and
bottom.  LABEL, as Emacs would show it in the titles' face, is drawn
from column LABEL-X in the bar's text colour."
  (pcase-let* ((h lispm-ui-title-bar-height)
               (svg (svg-create width h))
               (`(,ground . ,ink) (lispm-desktop-pc-caption-colors palette active))
               (shadow (lispm-desktop-pc-shadow palette)))
    (lispm-ui-svg-paint svg 0 0 width h ground)
    (lispm-ui-svg-paint svg 0 0 width 1 shadow)
    (lispm-ui-svg-paint svg 0 (1- h) width 1 shadow)
    (when label
      (let ((label (copy-sequence label)))
        (add-face-text-property 0 (length label) `(:foreground ,ink) nil label)
        (lispm-ui-svg-content
         svg label label-x 1 (- h 2) ink
         (if active 'lispm-ui-title 'lispm-ui-title-inactive))))
    svg))

(cl-defmethod lispm-desktop-pc-draw-system-box (palette &context (lispm-desktop-look (eql os2))
                                                        &optional pressed icon)
  "Return an SVG of the system menu button, the window's ICON on a raised
square, between the title bar's grey lines.  ICON is a string as Emacs
would show it, its image included, or nil; PRESSED pushes it in."
  (let* ((w lispm-desktop-os2-button-width)
         (h lispm-ui-title-bar-height)
         (svg (svg-create w h))
         (shadow (lispm-desktop-pc-shadow palette)))
    (lispm-ui-svg-paint svg 0 0 w h shadow)
    (lispm-desktop-pc-svg-raise svg 0 1 w (- h 2) palette (and pressed :pushed))
    (if icon
        (lispm-ui-svg-content svg icon 1 2 (- h 4) (plist-get palette :text)
                              'lispm-ui-list)
      (lispm-ui-svg-paint svg 4 9 10 2 (plist-get palette :text)))
    svg))

(cl-defmethod lispm-desktop-pc-draw-caption-button (palette kind &context (lispm-desktop-look (eql os2))
                                                            &optional pressed)
  "Return an SVG of a title bar button of KIND, `minimize', `maximize' or
`restore', raised between the title bar's grey lines: minimize holds a
small window marked at its corners, maximize a large one outlined,
restore a medium one.  PRESSED pushes it in."
  (let* ((w lispm-desktop-os2-button-width)
         (h lispm-ui-title-bar-height)
         (svg (svg-create w h))
         (ink (lispm-ui-legible (plist-get palette :chrome)
                                (plist-get palette :outline) (plist-get palette :text)))
         (shift (if pressed 1 0)))
    (lispm-ui-svg-paint svg 0 0 w h (lispm-desktop-pc-shadow palette))
    (lispm-desktop-pc-svg-raise svg 0 1 w (- h 2) palette (and pressed :pushed))
    (pcase kind
      ('minimize
       (lispm-ui-svg-pixels svg (+ 6 shift) (+ 7 shift)
                            '("##..##" "#....#" "......" "......" "#....#" "##..##")
                            `((?# . ,ink))))
      ('restore
       (lispm-ui-svg-outline svg (+ 6 shift) (+ 7 shift) 6 6 ink))
      (_
       (lispm-ui-svg-outline svg (+ 5 shift) (+ 6 shift) 8 8 ink)))
    svg))

;;;; Borders

(cl-defmethod lispm-desktop-platinum-draw-window-frame (palette width height
                                                                &context (lispm-desktop-look (eql os2))
                                                                &key active)
  "Return an OS/2 2.0 sizing border WIDTH by HEIGHT pixels, in PALETTE:
lit along its outer top and left, shaded and outlined along its outer
bottom and right, the border's colour between, pale yellow round the
ACTIVE window, and a groove where the window starts."
  (let* ((w width)
         (h height)
         (svg (svg-create w h))
         (light (plist-get palette :light))
         (shadow (lispm-desktop-pc-shadow palette)))
    (lispm-ui-svg-paint svg 0 0 w h (plist-get palette (if active :border :border-inactive)))
    (lispm-ui-svg-edges svg 0 0 w h (list light) (list (plist-get palette :outline) shadow))
    ;; The groove round the window: shaded where it is lit outside.
    (lispm-ui-svg-paint svg 5 1 1 (- h 7) shadow)
    (lispm-ui-svg-paint svg (- w 7) 1 1 (- h 7) light)
    (lispm-ui-svg-paint svg 5 (- h 7) (- w 11) 1 light)
    svg))

(cl-defmethod lispm-desktop-platinum-draw-grow-box (palette height
                                                            &context (lispm-desktop-look (eql os2)))
  "Return the corner a window resizes from, sixteen pixels square, raised
as OS/2's buttons were, a small window in a large one marking it."
  (let* ((s 16)
         (svg (svg-create s height))
         (y (/ (- height s) 2))
         (ink (plist-get palette :text)))
    (lispm-ui-svg-paint svg 0 0 s height (plist-get palette :chrome))
    (lispm-desktop-pc-svg-raise svg 0 y s s palette)
    (lispm-ui-svg-outline svg 4 (+ y 4) 9 9 ink)
    (lispm-ui-svg-outline svg 4 (+ y 8) 5 5 ink)
    svg))

;;;; The menu bar and menus

(cl-defmethod lispm-desktop-platinum-draw-menu-title (palette width
                                                              &context (lispm-desktop-look (eql os2))
                                                              &key label highlighted corner marked)
  "Return a stretch of an OS/2 2.0 menu bar WIDTH pixels wide, in PALETTE:
pale grey over a grey line, LABEL centred, HIGHLIGHTED in the highlight
colour.  CORNER and MARKED are Platinum's, not drawn."
  (ignore corner marked)
  (let* ((h lispm-desktop-platinum-menu-bar-height)
         (svg (svg-create width h)))
    (lispm-ui-svg-paint svg 0 0 width (1- h) (plist-get palette :menu))
    (lispm-ui-svg-paint svg 0 (1- h) width 1 (lispm-desktop-pc-shadow palette))
    (when highlighted
      (lispm-ui-svg-paint svg 0 1 width (- h 3) (plist-get palette :highlight)))
    (when label
      (let ((ink (plist-get palette (if highlighted :highlight-text :menu-text)))
            (label (copy-sequence label)))
        (add-face-text-property 0 (length label) `(:foreground ,ink) nil label)
        (lispm-ui-svg-content
         svg label
         (/ (- width (lispm-ui-text-width label 'lispm-desktop-platinum-menu-title)) 2)
         0 (1- h) ink 'lispm-desktop-platinum-menu-title)))
    svg))

;;;; Controls (desktop chrome parts; `lispm-ui-*' controls live in `lispm-ui-look-pc')

(cl-defmethod lispm-desktop-platinum-draw-tab (palette label width
                                                       &context (lispm-desktop-look (eql os2))
                                                       &key front face)
  "Return a notebook's tab WIDTH pixels wide reading LABEL, as OS/2 2.0's
settings notebooks drew theirs: raised, its top corners bevelled; the
tab in FRONT stands taller and opens into the page, one behind stands on
the page's lit edge."
  (let* ((face (or face 'lispm-ui-title))
         (h lispm-desktop-platinum-tab-height)
         (w width)
         (svg (svg-create w (+ h 3)))
         (page (plist-get palette :content))
         (light (plist-get palette :light))
         (shadow (lispm-desktop-pc-shadow palette))
         (top (if front 0 2))
         (bottom (if front (+ h 2) (1- h))))
    (lispm-ui-svg-paint svg 0 0 w (+ h 3) (plist-get palette :chrome))
    (unless front
      (lispm-ui-svg-paint svg 0 h w 1 light)
      (lispm-ui-svg-paint svg 0 (1+ h) w 2 page))
    (lispm-ui-svg-paint svg 1 (1+ top) (- w 2) (- bottom top) (if front page (plist-get palette :chrome)))
    (lispm-ui-svg-paint svg 3 top (- w 6) 1 light)
    (lispm-ui-svg-paint svg 2 (1+ top) 1 1 light)
    (lispm-ui-svg-paint svg 1 (+ top 2) 1 (- bottom top 1) light)
    (lispm-ui-svg-paint svg (- w 3) (1+ top) 1 1 shadow)
    (lispm-ui-svg-paint svg (- w 2) (+ top 2) 1 (- bottom top 1) shadow)
    (lispm-ui-svg-content
     svg label (/ (- w (lispm-ui-text-width label face)) 2) top (- h top)
     (plist-get palette :text) face)
    svg))

(cl-defmethod lispm-desktop-platinum-svg-progress-bar (svg x y width fraction palette
                                                           &context (lispm-desktop-look (eql os2)))
  "Draw on SVG at X, Y a progress bar WIDTH pixels wide, sunk into the
grey, FRACTION of it filled in the title bar's colour."
  (let* ((h lispm-desktop-platinum-progress-height)
         (inner (- width 2))
         (filled (round (* inner (min 1.0 (max 0.0 fraction))))))
    (lispm-ui-svg-paint svg x y width h (plist-get palette :content))
    (lispm-ui-svg-edges svg x y width h (list (lispm-desktop-pc-shadow palette))
                        (list (plist-get palette :light)))
    (lispm-ui-svg-paint svg (1+ x) (1+ y) filled (- h 2) (plist-get palette :title))))

;;;; The desktop

(cl-defmethod lispm-desktop--draw-icon (spec x y selected label-width family size ascent
                                             &context (lispm-desktop-look (eql os2)))
  "Return SVG of the icon SPEC with its title under it, as the Workplace
Shell drew icons on the desktop: the title straight on the desktop, and,
when SELECTED, icon and title set on the highlight colour.  See
`lispm-desktop--draw-icon'."
  (let* ((palette lispm-ui-current-palette)
         (desktop (lispm-desktop--color))
         (ink (if selected
                  (plist-get palette :highlight-text)
                (lispm-ui-legible desktop (plist-get palette :text) (plist-get palette :content))))
         (icon-left (- (+ x (/ lispm-desktop-column 2)) (/ lispm-desktop-icon-size 2)))
         (highlight (and selected (plist-get palette :highlight))))
    (concat
     (when selected
       (format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"%s\"/>"
               (- icon-left 2) (- y 2) (+ lispm-desktop-icon-size 4) (+ lispm-desktop-icon-size 4) highlight))
     (lispm-desktop--nest (lispm-desktop--item-icon spec) nil icon-left y)
     (lispm-desktop--icon-label spec x y label-width family size ascent highlight ink))))

(provide 'lispm-desktop-os2)
;;; lispm-desktop-os2.el ends here
