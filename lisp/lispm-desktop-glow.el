;;; lispm-desktop-glow.el --- Glowing looks for the chrome: phosphor and neon  -*- lexical-binding: t; -*-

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

;; Two looks of no real system, drawn alike: lines of light on dark glass.
;;
;;   phosphor   a green phosphor screen: scanned title bars with ridges
;;              either side of the title, Lisp falling down the desktop
;;   neon       neon over a city at night: title bars from magenta to
;;              violet, the title at their left, cyan lines, magenta
;;              accents, a signal split into cyan and magenta ghosts
;;
;; Both keep Mac OS 9's layout, as every look does.  Windows, menus and
;; buttons have their top left and bottom right corners cut; lines glow;
;; a window's two square corners carry bracket marks.  Both are made of
;; glass (lispm-desktop-glass.el): their themes paint windows in colours
;; dark enough to see through, and the corners cut away in black, which
;; glass makes clear.  Each brings a desktop picture of its own, under
;; pictures/, which a picture of the user's own replaces.
;;
;; Colours come from the palette.  Besides Platinum's, the themes name
;; the parts these looks add, each falling back on a colour every palette
;; has, so any theme draws them:
;;
;;   :glow       lines and their glow             (:accent)
;;   :hot        bracket marks, accents           (:highlight)
;;   :title-end  where an active title bar's gradient ends, and the bar
;;               of light down a menu's left      (:title)
;;   :bar :bar-text :bar-line  the menu bar, its titles and the line
;;               under it                         (:desktop :menu-text :glow)
;;   :track      a scroll bar's track             (:chrome)
;;   :pressed :pressed-text  a button held down   (:highlight-dark ...)
;;   :danger     the stop alert's sign            (:hot)
;;
;; The looks are of the family `glow', which the drawing methods here are
;; specialized on.  They differ by their metrics, see
;; `lispm-ui-look-metric': :title-style `scan' or `gradient', :glitch
;; for the split signal, and :solid-thumb for scroll thumbs filled rather
;; than outlined.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui-look-glow)
(require 'lispm-desktop-look)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-i18n)

(defconst lispm-desktop-glow-families
  '("JetBrains Mono" "SF Mono" "Roboto Mono" "Menlo" "Monaco" "Cascadia Mono" "Consolas" "DejaVu Sans Mono")
  "Font families of the glowing looks' titles, menus and lists, the first
installed one winning.")

(lispm-ui-look-extend
 'phosphor
 :description (lispm-desktop-tr-noop "Green phosphor on black glass, Lisp falling down the desktop")
 :theme 'phosphor
 :menu-bar t
 :control-strip t
 :icon-side :right
 :floating-apps t
 :title-double-click 'collapse
 :glass 4.0
 :picture "pictures/phosphor.jpg")

(lispm-ui-look-extend
 'neon
 :description (lispm-desktop-tr-noop "Cyan, magenta and violet neon over a city at night")
 :theme 'neon
 :menu-bar t
 :control-strip t
 :icon-side :right
 :floating-apps t
 :title-double-click 'collapse
 :glass 1.9
 :picture "pictures/neon.jpg")

(defconst lispm-desktop-glow-cut 8
  "Pixels cut off a window's top left and bottom right corners.")

(defconst lispm-desktop-glow-box-width 20
  "Width in pixels of a title bar's boxes, the gaps about them included.")

(defconst lispm-desktop-glow-barcode '(2 1 1 3 1 2 1 1 2 3 1 1 2 1 3 1 1 2)
  "Widths of the bars of the data strip on a neon title bar.")

;;;; Colours and parts

(defun lispm-desktop-glow-p ()
  "Return non-nil while the look in use glows, as phosphor and neon do:
it is of the family `glow', which the drawing methods of this file are
specialized on."
  (eq (lispm-ui-look-family) 'glow))

(defun lispm-desktop-glow-color (palette key)
  "Return the colour KEY of PALETTE, falling back as the Commentary says."
  (or (plist-get palette key)
      (pcase key
        (:glow (plist-get palette :accent))
        (:hot (plist-get palette :highlight))
        (:title-end (plist-get palette :title))
        (:bar (plist-get palette :desktop))
        (:bar-text (plist-get palette :menu-text))
        (:bar-line (lispm-desktop-glow-color palette :glow))
        (:track (plist-get palette :chrome))
        (:pressed (plist-get palette :highlight-dark))
        (:pressed-text (plist-get palette :highlight-text))
        (:danger (lispm-desktop-glow-color palette :hot)))
      (plist-get palette :text)))

(defun lispm-desktop-glow--on (color)
  "Return black or white, whichever stands out on COLOR."
  (lispm-ui-legible color "#000000" "#FFFFFF"))

(defun lispm-desktop-glow--node (parent tag &rest attributes)
  "Append a TAG element of ATTRIBUTES, a plist, to PARENT and return it."
  (let ((node (dom-node tag (cl-loop for (key value) on attributes by #'cddr
                                     collect (cons (intern (substring (symbol-name key) 1)) value)))))
    (dom-append-child parent node)
    node))

(defun lispm-desktop-glow--defs (svg)
  "Give SVG the glow filter `glow', which its glowing parts refer to."
  (let* ((defs (lispm-desktop-glow--node svg 'defs))
         (filter (lispm-desktop-glow--node defs 'filter :id "glow" :x "-50%" :y "-50%"
                                           :width "200%" :height "200%"))
         (merge (progn (lispm-desktop-glow--node filter 'feGaussianBlur :stdDeviation "1.2" :result "b")
                       (lispm-desktop-glow--node filter 'feMerge))))
    (lispm-desktop-glow--node merge 'feMergeNode :in "b")
    (lispm-desktop-glow--node merge 'feMergeNode :in "SourceGraphic")
    svg))

(defun lispm-desktop-glow--create (width height)
  "Return an SVG WIDTH by HEIGHT pixels with the glow filter in it."
  (lispm-desktop-glow--defs (svg-create width height)))

(defun lispm-desktop-glow--glowing (svg)
  "Return a group of SVG whose parts glow."
  (lispm-desktop-glow--node svg 'g :filter "url(#glow)"))

(defun lispm-desktop-glow-chamfer (x y width height cut &optional corners)
  "Return the path of the WIDTH by HEIGHT box at X, Y, its CORNERS cut by
CUT pixels: a list of `tl', `tr', `br' and `bl'."
  (let ((tl (memq 'tl corners)) (tr (memq 'tr corners))
        (br (memq 'br corners)) (bl (memq 'bl corners))
        (r (+ x width)) (b (+ y height)))
    (concat (format "M%s,%s " (if tl (+ x cut) x) y)
            (format "L%s,%s " (if tr (- r cut) r) y)
            (if tr (format "L%s,%s " r (+ y cut)) "")
            (format "L%s,%s " r (if br (- b cut) b))
            (if br (format "L%s,%s " (- r cut) b) "")
            (format "L%s,%s " (if bl (+ x cut) x) b)
            (if bl (format "L%s,%s " x (- b cut)) "")
            (format "L%s,%s Z" x (if tl (+ y cut) y)))))

(defun lispm-desktop-glow--path (svg d &rest attributes)
  "Draw the path D on SVG with ATTRIBUTES, a plist of SVG's own."
  (apply #'lispm-desktop-glow--node svg 'path :d d attributes))

(defun lispm-desktop-glow--line (svg x1 y1 x2 y2 color &optional width dash)
  "Draw a line on SVG from X1, Y1 to X2, Y2 in COLOR, WIDTH pixels, DASH."
  (apply #'lispm-desktop-glow--node svg 'line :x1 x1 :y1 y1 :x2 x2 :y2 y2
         :stroke color :stroke-width (or width 1)
         (and dash (list :stroke-dasharray dash))))

(defun lispm-desktop-glow--clear-corner (svg x y cut corner)
  "Paint CORNER of SVG, `tl' at X, Y or `br' ending there, black for CUT
pixels: glass makes it clear."
  (lispm-desktop-glow--path
   svg (pcase corner
         ('tl (format "M%s,%s L%s,%s L%s,%s Z" x y (+ x cut) y x (+ y cut)))
         ('br (format "M%s,%s L%s,%s L%s,%s Z" x y (- x cut) y x (- y cut))))
   :fill "#000000"))

;;;; Title bars

(defun lispm-desktop-glow--caption-ground (svg palette x width total active)
  "Paint SVG's title bar ground WIDTH pixels wide from X, a stretch of a
bar TOTAL pixels wide starting at column X of it, ACTIVE or not.
Phosphor scans an active bar with lines; neon runs it from :title to
:title-end along its whole width."
  (let ((h lispm-ui-title-bar-height))
    (if (not active)
        (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :title-inactive))
      (pcase (lispm-ui-look-metric :title-style)
        ('gradient
         (let* ((defs (lispm-desktop-glow--node svg 'defs))
                (gradient (lispm-desktop-glow--node defs 'linearGradient :id "title"
                                                    :gradientUnits "userSpaceOnUse"
                                                    :x1 (- x) :y1 0 :x2 (- total x) :y2 0)))
           (lispm-desktop-glow--node gradient 'stop :offset 0 :stop-color (plist-get palette :title))
           (lispm-desktop-glow--node gradient 'stop :offset 1
                                     :stop-color (lispm-desktop-glow-color palette :title-end))
           (lispm-desktop-glow--node svg 'rect :x 0 :y 0 :width width :height h :fill "url(#title)")))
        (_
         (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :title))
         (cl-loop for y from 1 below (- h 2) by 3
                  do (lispm-desktop-glow--node svg 'rect :x 0 :y y :width width :height 1
                                               :fill (lispm-desktop-glow-color palette :glow)
                                               :fill-opacity 0.18)))))
    ;; The line under the bar.
    (lispm-ui-svg-paint svg 0 (- h (if active 2 1)) width (if active 2 1)
                        (if active
                            (lispm-desktop-glow-color palette :glow)
                          (plist-get palette :border-inactive)))
    ;; The top left corner, cut.
    (when (= x 0)
      (lispm-desktop-glow--clear-corner svg 0 0 lispm-desktop-glow-cut 'tl))))

(defun lispm-desktop-glow-draw-caption (palette x width total active &optional label label-x title-width end)
  "Return an SVG of a title bar's stretch WIDTH pixels wide, in PALETTE.
It starts at column X of a bar TOTAL pixels wide; ACTIVE or not.  LABEL,
as Emacs would show it in the titles' face, is drawn from the bar's
column LABEL-X, TITLE-WIDTH pixels wide; an active phosphor bar draws
ridges either side of it, an active neon bar the data strip before END,
where the bar's boxes begin."
  (let* ((h lispm-ui-title-bar-height)
         (svg (lispm-desktop-glow--create width h))
         (ink (plist-get palette (if active :title-text :title-inactive-text))))
    (lispm-desktop-glow--caption-ground svg palette x width total active)
    (when active
      (pcase (lispm-ui-look-metric :title-style)
        ('gradient
         (when end
           (let ((bx (- end x 58)))
             (dolist (bw lispm-desktop-glow-barcode)
               (when (and (>= bx 0) (< (+ bx bw) width) (< bx (- end x 8)))
                 (lispm-ui-svg-paint svg bx 6 bw 9 ink))
               (setq bx (+ bx bw 1))))))
        (_
         (when (and label label-x title-width)
           (let ((left (- label-x x 10))
                 (right (+ (- label-x x) title-width 10)))
             (dolist (y '(7.5 12.5))
               (when (> left 4)
                 (lispm-desktop-glow--line svg 4 y left y ink 1))
               (when (< right (- width 4))
                 (lispm-desktop-glow--line svg right y (- width 4) y ink 1))))))))
    (when label
      (let ((label (copy-sequence label)))
        (add-face-text-property 0 (length label) `(:foreground ,ink) nil label)
        (lispm-ui-svg-content
         (if active (lispm-desktop-glow--glowing svg) svg)
         label (- label-x x) 0 (1- h) ink
         (if active 'lispm-ui-title 'lispm-ui-title-inactive))))
    svg))

(defun lispm-desktop-glow-draw-box (palette kind x total active &optional pressed)
  "Return an SVG of a title bar's box of KIND, `close', `collapse' or
`zoom', standing at column X of a bar TOTAL pixels wide: a square on the
bar's ground, filled when PRESSED.  Collapse holds a bar, zoom a square."
  (let* ((w lispm-desktop-glow-box-width)
         (h lispm-ui-title-bar-height)
         (svg (lispm-desktop-glow--create w h))
         (ink (plist-get palette (if active :title-text :title-inactive-text)))
         (accent (lispm-desktop-glow-color palette :glow))
         (bx 4.5) (by (+ (/ (- h 2 11) 2) 0.5)))
    (lispm-desktop-glow--caption-ground svg palette x w total active)
    (lispm-desktop-glow--node svg 'rect :x bx :y by :width 11 :height 11
                              :fill (if pressed ink "none") :stroke ink :stroke-width 1.5)
    (unless pressed
      (pcase kind
        ('close (when active
                  (lispm-ui-svg-paint svg (+ bx 3) (+ by 3) 5 5 accent)))
        ('collapse (lispm-desktop-glow--line svg (+ bx 2.5) (+ by 5.5) (+ bx 8.5) (+ by 5.5) ink 1.5))
        ('zoom (lispm-ui-svg-paint svg (+ bx 3) (+ by 3) 5 5 ink))))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-title-bar (width active _icon title modified controls
                                                           &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                           &optional pressed status _edges margins)
  "Return a glowing title bar WIDTH pixels wide reading TITLE.
The close box closes the window, collapse rolls it up and zoom zooms it.
MODIFIED marks the title with a star; STATUS follows it."
  (pcase-let* ((label (concat title (when modified " *") (when status (concat "  " status))))
               (face (if active 'lispm-ui-title 'lispm-ui-title-inactive))
               (`(,close ,zoom ,collapse) controls)
               (layout (lispm-ui-title-layout
                        width (lispm-ui-text-width label face) controls margins))
               (`(,lead . ,trail) (plist-get layout :margins))
               (start (plist-get layout :start))
               (end (plist-get layout :end))
               (label-x (plist-get layout :label-x))
               (label (let ((label (copy-sequence label)))
                        (add-face-text-property 0 (length label) face t label)
                        (lispm-desktop-platinum-fit label (plist-get layout :title))))
               (title-width (lispm-ui-text-width label face))
               (title-help (lispm-desktop-platinum-title-help status controls))
               (palette lispm-ui-current-palette)
               (b lispm-desktop-glow-box-width))
    (cl-flet ((caption (from to &optional text)
                (propertize " " 'display
                            (lispm-ui-look-image
                             (list 'caption from (- to from) width active
                                   (and text (lispm-ui-content-key text))
                                   label-x title-width end)
                             (lambda ()
                               (lispm-desktop-glow-draw-caption palette from (- to from) width active
                                                                text label-x title-width end)))
                            'keymap lispm-desktop-platinum-title-map
                            'help-echo title-help))
              (button (kind x command help)
                (lispm-desktop-platinum-box-button
                 (propertize " " 'display
                             (lispm-ui-look-image
                              (list 'box kind x width active (eq pressed kind))
                              (lambda ()
                                (lispm-desktop-glow-draw-box palette kind x width active
                                                             (eq pressed kind)))))
                 kind command help)))
      (concat
       (if close
           (concat (when (> lead 0) (caption 0 lead))
                   (button 'close lead #'lispm-desktop-platinum-close-window
                           (lispm-desktop-tr "Close this window")))
         (caption 0 start))
       (caption start end label)
       (when zoom
         (button 'zoom end #'lispm-desktop-platinum-zoom-window
                 (lispm-desktop-tr "Zoom this window")))
       (when collapse
         (button 'collapse (+ end (if zoom b 0)) #'lispm-desktop-platinum-collapse-window
                 (lispm-desktop-tr "Collapse this window to its title bar")))
       (when (> trail 0) (caption (- width trail) width))))))

;;;; Window frames and the grow box

(cl-defmethod lispm-desktop-platinum-draw-window-frame (palette width height
                                                                &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                                &key active)
  "Return a glowing window frame WIDTH by HEIGHT pixels, in PALETTE.
Black, which glass makes clear, but for a line round the window, its top
left and bottom right corners cut and glowing while ACTIVE, and bracket
marks at its two square corners.  The window stands at
`lispm-desktop-platinum-frame-inset'; its title bar and grow box cut
their corners in black, so the line shows through them."
  (let* ((w width) (h height)
         (svg (lispm-desktop-glow--create w h))
         (c lispm-desktop-glow-cut)
         (line (plist-get palette (if active :border :border-inactive)))
         (hot (lispm-desktop-glow-color palette :hot)))
    (lispm-ui-svg-paint svg 0 0 w h "#000000")
    (lispm-desktop-glow--path (if active (lispm-desktop-glow--glowing svg) svg)
                              (lispm-desktop-glow-chamfer 5.5 0.5 (- w 12) (- h 7) c '(tl br))
                              :fill "none" :stroke line :stroke-width 1)
    (when active
      (lispm-desktop-glow--path svg (format "M%s,0.75 H%s V%s" (- w 22) (- w 2.75) 16)
                                :fill "none" :stroke hot :stroke-width 1.5)
      (lispm-desktop-glow--path svg (format "M2.75,%s V%s H%s" (- h 22) (- h 2.75) 18)
                                :fill "none" :stroke hot :stroke-width 1.5))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-grow-box (palette height
                                                            &context (lispm-desktop-look (lispm-ui-look-family glow)))
  "Return the glowing looks' grow box, sixteen pixels wide, in PALETTE: the
window's bottom right corner cut away in black, three hatched lines
along the cut."
  (let* ((s 16)
         (svg (lispm-desktop-glow--create s height))
         (glow (lispm-desktop-glow-color palette :glow)))
    (lispm-ui-svg-paint svg 0 0 s height (lispm-desktop-glow-color palette :track))
    (lispm-desktop-glow--clear-corner svg s height lispm-desktop-glow-cut 'br)
    (dolist (d '(10 13 16))
      (lispm-desktop-glow--line svg (- s d -1) (- height 1.5) (- s 1.5) (- height d -1) glow 1))
    svg))

;;;; The menu bar and menus

(defun lispm-desktop-glow--ink-label (label ink)
  "Return LABEL coloured in INK, keeping its own faces under it."
  (let ((copy (copy-sequence label)))
    (add-face-text-property 0 (length copy) `(:foreground ,ink) nil copy)
    copy))

(cl-defmethod lispm-desktop-platinum-draw-menu-title (palette width
                                                              &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                              &key label highlighted corner marked)
  "Return a stretch of the glowing menu bar WIDTH pixels wide, in PALETTE:
dark, a glowing line under it, LABEL centred and glowing; HIGHLIGHTED
fills its stretch, as an open menu's title.  CORNER and MARKED are not
drawn."
  (ignore corner marked)
  (let* ((h lispm-desktop-platinum-menu-bar-height)
         (svg (lispm-desktop-glow--create width h)))
    (lispm-ui-svg-paint svg 0 0 width h
                        (if highlighted (plist-get palette :highlight)
                          (lispm-desktop-glow-color palette :bar)))
    (lispm-ui-svg-paint (lispm-desktop-glow--glowing svg) 0 (- h 2) width 2
                        (lispm-desktop-glow-color palette :bar-line))
    (when label
      (let ((ink (if highlighted (plist-get palette :highlight-text)
                   (lispm-desktop-glow-color palette :bar-text))))
        (lispm-ui-svg-content
         (if highlighted svg (lispm-desktop-glow--glowing svg))
         (lispm-desktop-glow--ink-label label ink)
         (/ (- width (lispm-ui-text-width label 'lispm-desktop-platinum-menu-title)) 2)
         0 (- h 2) ink 'lispm-desktop-platinum-menu-title)))
    svg))

;;;; Desktop Chrome Controls (`lispm-ui-*' controls, menus, alerts and scroll bars live in `lispm-ui-look-glow')

(cl-defmethod lispm-desktop-platinum--draw-header-ground (svg width palette
                                                              &context (lispm-desktop-look (lispm-ui-look-family glow)))
  "Draw on SVG the ground of a glowing header strip WIDTH pixels wide, in
PALETTE: the header colour over a dim line."
  (let ((h lispm-desktop-platinum-header-strip-height))
    (lispm-ui-svg-paint svg 0 0 width h (plist-get palette :header))
    (lispm-ui-svg-paint svg 0 (1- h) width 1 (plist-get palette :border-inactive))))

(cl-defmethod lispm-desktop-platinum-draw-header-strip (palette width
                                                                &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                                &optional label left)
  "Return the strip under a glowing title bar, WIDTH pixels wide: its
ground, LABEL centred in the small font, clear of LEFT pixels of opening
before it."
  (let* ((h lispm-desktop-platinum-header-strip-height)
         (left (or left 0))
         (svg (svg-create width h)))
    (lispm-desktop-platinum--draw-header-ground svg width palette)
    (when label
      (let ((x (- (/ (- (+ left width) (lispm-ui-text-width label 'lispm-ui-small))
                     2)
                  left)))
        (lispm-ui-svg-content svg label (if (> left 0) (max 8 x) x) 0 (1- h)
                              (plist-get palette :muted) 'lispm-ui-small)))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-tab (palette label width
                                                       &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                       &key front face)
  "Return a glowing tab WIDTH pixels wide reading LABEL: its top left corner
cut, outlined in the glow colour and opening into the pane when it is in
FRONT, dim and standing on the pane's line behind."
  (let* ((face (or face 'lispm-ui-title))
         (h lispm-desktop-platinum-tab-height)
         (w width)
         (svg (lispm-desktop-glow--create w (+ h 3)))
         (glow (lispm-desktop-glow-color palette :glow))
         (line (plist-get palette :border-inactive))
         (top (if front 0 2)))
    (lispm-ui-svg-paint svg 0 0 w (+ h 3) (plist-get palette :chrome))
    (unless front
      (lispm-ui-svg-paint svg 0 h w 1 glow))
    (lispm-desktop-glow--path svg (format "M0.5,%s V%s L%s,%s H%s V%s" (+ h (if front 3 0)) (+ top 6)
                                          6.5 (+ top 0.5) (- w 0.5) (+ h (if front 3 0)))
                              :fill (if front (plist-get palette :chrome) (plist-get palette :header))
                              :stroke (if front glow line))
    (lispm-ui-svg-content
     (if front (lispm-desktop-glow--glowing svg) svg)
     label (/ (- w (lispm-ui-text-width label face)) 2) top (- h top)
     (if front glow (plist-get palette :muted)) face)
    svg))

(cl-defmethod lispm-desktop-platinum-draw-tab-edge (palette width
                                                            &context (lispm-desktop-look (lispm-ui-look-family glow)))
  "Return the pane's edge WIDTH pixels wide beside glowing tabs: the
window's body above, the pane's glowing line, the pane below."
  (let* ((h lispm-desktop-platinum-tab-height)
         (svg (svg-create width (+ h 3))))
    (lispm-ui-svg-paint svg 0 0 width (+ h 3) (plist-get palette :chrome))
    (lispm-ui-svg-paint svg 0 h width 1 (lispm-desktop-glow-color palette :glow))
    svg))

(cl-defmethod lispm-desktop-platinum-draw-tab-close (palette
                                                     &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                     &key pressed)
  "Return the cross closing a tab: dim, in the glow colour while PRESSED."
  (let* ((s lispm-desktop-platinum-tab-close-size)
         (svg (svg-create s s))
         (ink (if pressed (lispm-desktop-glow-color palette :glow) (plist-get palette :muted))))
    (lispm-desktop-glow--line svg 3 3 (- s 3) (- s 3) ink 1.5)
    (lispm-desktop-glow--line svg (- s 3) 3 3 (- s 3) ink 1.5)
    svg))

(cl-defmethod lispm-desktop-platinum-draw-placard (palette width height
                                                           &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                           &key label font state)
  "Return a glowing placard WIDTH by HEIGHT pixels: the header colour,
outlined dimly, its corners cut, LABEL centred.  It is dim already, so an
inactive window's (STATE `inactive') is drawn alike."
  (ignore state)
  (let ((svg (svg-create width height)))
    (lispm-desktop-glow--path svg (lispm-desktop-glow-chamfer 0.5 0.5 (1- width) (1- height) 3 '(tl br))
                              :fill (plist-get palette :header) :stroke (plist-get palette :border-inactive))
    (when label
      (let ((font (or font (lispm-ui-svg-font 'lispm-ui-list))))
        (lispm-ui-svg-label svg label (/ width 2.0)
                            (round (+ (/ height 2.0) (* 0.35 (plist-get font :size))))
                            (plist-get palette :muted) font)))
    svg))

(cl-defmethod lispm-desktop-platinum-svg-progress-bar (svg x y width fraction palette
                                                           &context (lispm-desktop-look (lispm-ui-look-family glow)))
  "Draw on SVG at X, Y a glowing progress bar WIDTH pixels wide: a dark
track outlined dimly, FRACTION of it a glowing bar."
  (let* ((h lispm-desktop-platinum-progress-height)
         (filled (round (* (- width 4) (min 1.0 (max 0.0 fraction))))))
    (lispm-desktop-glow--path svg (lispm-desktop-glow-chamfer (+ x 0.5) (+ y 0.5) (1- width) (1- h) 3 '(tl br))
                              :fill (lispm-desktop-glow-color palette :track)
                              :stroke (plist-get palette :border-inactive))
    (when (> filled 0)
      (lispm-ui-svg-paint svg (+ x 2) (+ y 3) filled (- h 6) (lispm-desktop-glow-color palette :glow)))))

;;;; The Control Strip

(cl-defmethod lispm-desktop-platinum-draw-strip-segment (palette kind
                                                                 &context (lispm-desktop-look (lispm-ui-look-family glow))
                                                                 &key state icon menu focused behind side)
  "Return a segment of the glowing Control Strip: dark boxes outlined in the
glow colour holding their icons, the tab at its end a hot shape with
grips.  KIND, STATE, ICON, MENU, FOCUSED, BEHIND and SIDE are as
Platinum's take them."
  (let* ((h lispm-desktop-platinum-strip-height)
         (w (lispm-desktop-platinum-strip-segment-width kind))
         (svg (lispm-desktop-glow--create w h))
         (glow (lispm-desktop-glow-color palette :glow))
         (ink (if (eq state 'disabled) (plist-get palette :border-inactive) glow)))
    (if (eq kind 'tab)
        (let ((x (if (eq side 'right) 4 0)))
          (lispm-ui-svg-paint svg 0 0 w h (or behind (plist-get palette :desktop)))
          (lispm-desktop-glow--path (lispm-desktop-glow--glowing svg)
                                    (if (eq side 'right)
                                        (format "M%s,0 h9 v%s h-9 l-4,-6 v%s Z" (+ x 4) h (- 12 h))
                                      (format "M%s,0 h9 l4,6 v%s l-4,6 h-9 Z" x (- h 12)))
                                    :fill (lispm-desktop-glow-color palette :hot))
          (dotimes (i 4)
            (lispm-ui-svg-paint svg (+ x 4) (+ 6 (* 3 i)) 5 1
                                (lispm-desktop-glow--on (lispm-desktop-glow-color palette :hot)))))
      (lispm-ui-svg-paint svg 0 0 w h (if (eq state 'pressed) (lispm-desktop-glow-color palette :pressed)
                                        (lispm-desktop-glow-color palette :track)))
      (lispm-desktop-glow--node svg 'rect :x 0.5 :y 0.5 :width (1- w) :height (1- h) :fill "none"
                                :stroke (plist-get palette :border-inactive))
      (pcase kind
        ('collapse (lispm-ui-svg-paint svg 4 11 7 2 ink))
        ((or 'left 'right) (lispm-ui-svg-arrow svg 5 8 4 kind ink))
        ('module
         (when focused
           (lispm-desktop-glow--node svg 'rect :x 1.5 :y 1.5 :width (- w 3) :height (- h 3)
                                     :fill "none" :stroke (plist-get palette :focus)))
         (cond ((stringp icon) (lispm-ui-svg-icon svg icon 3 4 16))
               (icon (lispm-ui-svg-embed svg icon 3 4 16 16)))
         (when menu
           (lispm-ui-svg-arrow svg 20 10 3 'down ink)))))
    svg))

;;;; The desktop

(defun lispm-desktop-glow--icon-filter (palette)
  "Return the SVG filter drawing an icon as the glowing looks do: its shape
in the glow colour, as bright as it was light, glowing."
  (pcase-let ((`(,r ,g ,b) (or (lispm-ui-rgb (lispm-desktop-glow-color palette :glow))
                               '(1.0 1.0 1.0))))
    (format (concat "<defs><filter id=\"lispm-glow-icon\" x=\"-30%%\" y=\"-30%%\" width=\"160%%\" height=\"160%%\">"
                    "<feColorMatrix type=\"matrix\" values=\""
                    "%.3f %.3f %.3f 0 0 %.3f %.3f %.3f 0 0 %.3f %.3f %.3f 0 0 0 0 0 1 0\" result=\"tint\"/>"
                    "<feGaussianBlur in=\"tint\" stdDeviation=\"1.5\" result=\"blur\"/>"
                    "<feMerge><feMergeNode in=\"blur\"/><feMergeNode in=\"tint\"/></feMerge>"
                    "</filter></defs>")
            (* 0.4 r) (* 0.8 r) (* 0.3 r) (* 0.4 g) (* 0.8 g) (* 0.3 g) (* 0.4 b) (* 0.8 b) (* 0.3 b))))

(cl-defmethod lispm-desktop--draw-icon (spec x y selected label-width family size ascent
                                             &context (lispm-desktop-look (lispm-ui-look-family glow)))
  "Return SVG of the icon SPEC with its name under it, as the glowing looks
draw icons on the desktop: the icon in the glow colour on a dark plate,
its name on black, or in the highlight when SELECTED.  See
`lispm-desktop--draw-icon'."
  (let* ((palette lispm-ui-current-palette)
         (s lispm-desktop-icon-size)
         (center (+ x (/ lispm-desktop-column 2))))
    (concat
     (lispm-desktop-glow--icon-filter palette)
     (format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"#000000\" fill-opacity=\"0.6\"/>"
             (- center (/ s 2) 4) (- y 2) (+ s 8) (+ s 4))
     "<g filter=\"url(#lispm-glow-icon)\">"
     (lispm-desktop--nest (lispm-desktop--item-icon spec) nil (- center (/ s 2)) y)
     "</g>"
     (lispm-desktop--icon-label spec x y label-width family size ascent
                                (if selected (plist-get palette :highlight) "#000000")
                                (if selected (plist-get palette :highlight-text)
                                  (lispm-desktop-glow-color palette :glow))))))

;;;; Faces

(cl-defmethod lispm-desktop-platinum-apply-look-faces (palette &context (lispm-desktop-look (lispm-ui-look-family glow)))
  "Set the faces the glowing looks draw otherwise than Platinum, in PALETTE:
lists on the window's own glass, rows without lit lines, placards and
buttons outlined dimly, menus and tooltips framed in the glow colour."
  (let ((line (plist-get palette :border-inactive))
        (glow (lispm-desktop-glow-color palette :glow)))
    (set-face-attribute 'lispm-desktop-platinum-list-body nil :background (plist-get palette :chrome))
    (set-face-attribute 'lispm-desktop-platinum-sorted nil :background (plist-get palette :header))
    (set-face-attribute 'lispm-desktop-platinum-row nil :overline 'unspecified)
    (dolist (face '(lispm-desktop-platinum-placard lispm-desktop-platinum-placard-inactive))
      (set-face-attribute face nil :box `(:line-width (1 . 1) :color ,line) :background (plist-get palette :header)))
    (set-face-attribute 'lispm-desktop-platinum-header nil
                        :background (plist-get palette :header) :foreground (plist-get palette :text)
                        :box `(:line-width (1 . 4) :color ,(plist-get palette :header)))
    (set-face-attribute 'lispm-ui-button nil
                        :background (plist-get palette :header) :foreground glow
                        :box `(:line-width (1 . 1) :color ,glow))
    (set-face-attribute 'tooltip nil :background (plist-get palette :menu) :foreground (plist-get palette :menu-text))
    (set-face-attribute 'child-frame-border nil :background glow)
    (set-face-attribute 'window-divider nil :foreground line)
    (set-face-attribute 'window-divider-first-pixel nil :foreground line)
    (set-face-attribute 'window-divider-last-pixel nil :foreground line)))

(provide 'lispm-desktop-glow)
;;; lispm-desktop-glow.el ends here
