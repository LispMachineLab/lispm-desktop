;;; lispm-desktop-test-window-controls.el --- Window controls tests  -*- lexical-binding: t; -*-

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

;; Loaded by lispm-desktop-test.el after the shared fixtures.

;;; Code:

;;;; Controls

(defun lispm-desktop-test--platinum-palette ()
  "Return the palette the platinum theme gives: Mac OS 9's own colours."
  (let ((custom-theme-load-path (cons (expand-file-name "themes/" lispm-desktop-directory)
                                      custom-theme-load-path)))
    (unwind-protect
        (progn
          (load-theme 'platinum t)
          (lispm-ui-merge-palette
           (lispm-ui-derive-palette "#FFFFFF" "#000000" "#777777" "#6363CE")
           lispm-desktop-platinum-colors))
      (disable-theme 'platinum))))

(defun lispm-desktop-test--dracula-palette ()
  "Return the palette derived from Dracula's colours."
  (lispm-ui-derive-palette "#282a36" "#f8f8f2" "#6272a4" "#bd93f9"))

(defun lispm-desktop-test--pixel (svg x y)
  "Return the colour SVG paints the pixel at X, Y with, upcased, or nil.
Only rectangles count, the last painted over the pixel winning, as the
drawing functions draw their pixels as rectangles."
  (let ((color nil))
    (dolist (node (dom-children svg))
      (when (and (consp node) (eq (dom-tag node) 'rect))
        (let ((x0 (dom-attr node 'x)) (y0 (dom-attr node 'y))
              (fill (dom-attr node 'fill)))
          (when (and (numberp x0) (stringp fill) (not (equal fill "none"))
                     (<= x0 (+ x 0.5) (+ x0 (dom-attr node 'width)))
                     (<= y0 (+ y 0.5) (+ y0 (dom-attr node 'height))))
            (setq color (upcase fill))))))
    color))

(defun lispm-desktop-test--size (svg)
  "Return the width and height of SVG as a cons."
  (cons (dom-attr svg 'width) (dom-attr svg 'height)))

(ert-deftest lispm-desktop-test-images-without-svg ()
  "An Emacs built without SVG gets the chrome's images all the same, rather
than an error: the text under them shows instead."
  (cl-letf* ((available (symbol-function 'image-type-available-p))
             ((symbol-function 'image-type-available-p)
              (lambda (type) (and (not (eq type 'svg)) (funcall available type)))))
    (let ((image (lispm-ui-svg-image (svg-create 4 4))))
      (should (eq (car image) 'image))
      (should (eq (image-property image :type) 'svg))
      (should (string-prefix-p "<svg" (image-property image :data))))))

(ert-deftest lispm-desktop-test-grey-ramp ()
  "Platinum's greys come back as themselves; another theme's keep their order."
  (let ((platinum (lispm-desktop-test--platinum-palette))
        (dracula (lispm-desktop-test--dracula-palette)))
    (dolist (level '(#x00 #x22 #x77 #x88 #xAA #xCC #xDD #xEE #xFF))
      (should (equal (upcase (lispm-ui-grey platinum level))
                     (format "#%02X%02X%02X" level level level))))
    (cl-flet ((lum (level) (lispm-ui-luminance (lispm-ui-grey dracula level))))
      (should (< (lum #x22) (lum #x77) (lum #xAA) (lum #xDD) (lum #xFF))))))

(ert-deftest lispm-desktop-test-palette-new-keys ()
  "Every theme gets the ramp of the accent, the outline and the Control
Strip's greys; Platinum names Mac OS 9's."
  (let ((dracula (lispm-desktop-test--dracula-palette))
        (platinum (lispm-desktop-test--platinum-palette)))
    (dolist (key '(:outline :highlight :highlight-dark :highlight-text :thumb :thumb-light
                   :thumb-dark :focus :alert :alert-dark :strip :strip-light :strip-shade :strip-dark))
      (should (stringp (plist-get dracula key)))
      (should (stringp (plist-get platinum key))))
    (should (equal (plist-get platinum :highlight) "#333399"))
    (should (equal (plist-get platinum :thumb) "#9999FF"))
    (should (equal (plist-get platinum :focus) "#6666CC"))
    (should (equal (plist-get platinum :strip) "#C0C0C0"))
    ;; Text on a highlighted Dracula menu stays legible.
    (should (equal (plist-get dracula :highlight-text) "#f8f8f2"))))

(ert-deftest lispm-desktop-test-tabs ()
  "Tabs stand on the pane's edge: the one in front opens into the pane in
its colour, those behind are darker with the pane's outline under them."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (front (lispm-desktop-platinum-draw-tab palette "Desktop" 70 :front t))
         (back (lispm-desktop-platinum-draw-tab palette "Fonts" 50))
         (edge (lispm-desktop-platinum-draw-tab-edge palette 8)))
    (should (equal (lispm-desktop-test--size front) '(70 . 24)))
    (should (equal (lispm-desktop-test--size edge) '(8 . 24)))
    (cl-flet ((at (svg x y) (lispm-desktop-test--pixel svg x y)))
      ;; Rounded top corners, slanted sides.
      (should (equal (at back 0 0) "#DDDDDD"))
      (should (equal (at back 11 0) "#000000"))
      (should (equal (at back 0 20) "#222222"))
      (should (equal (at back 6 4) "#000000"))
      ;; Faces, and the pane's outline under the tab behind only.
      (should (equal (at back 25 10) "#CCCCCC"))
      (should (equal (at front 35 10) "#EEEEEE"))
      (should (equal (at back 25 21) "#000000"))
      (should (equal (at front 35 21) "#EEEEEE"))
      (should (equal (at edge 4 21) "#000000"))
      (should (equal (at edge 4 23) "#FFFFFF")))
    ;; Every label is black and none bold.
    (should (equal (dom-attr (car (dom-by-tag front 'text)) 'fill) "#000000"))
    (should (equal (dom-attr (car (dom-by-tag back 'text)) 'fill) "#000000"))))

(ert-deftest lispm-desktop-test-tab-close ()
  "A tab closes by a plain cross in a dark grey, on no ground of its own;
pressed, the cross is lit on a grey disc."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (cross (lispm-desktop-platinum-draw-tab-close palette))
         (pressed (lispm-desktop-platinum-draw-tab-close palette :pressed t)))
    (should (equal (lispm-desktop-test--size cross) '(11 . 11)))
    (should (= (length (dom-by-tag cross 'line)) 2))
    (should-not (dom-by-tag cross 'rect))
    (should-not (dom-by-tag cross 'circle))
    (should (equal (upcase (dom-attr (car (dom-by-tag cross 'line)) 'stroke)) "#444444"))
    (should (equal (upcase (dom-attr (car (dom-by-tag pressed 'circle)) 'fill)) "#777777"))
    (should (equal (upcase (dom-attr (car (dom-by-tag pressed 'line)) 'stroke)) "#FFFFFF"))))

(ert-deftest lispm-desktop-test-small-controls ()
  "Radio buttons, check boxes and placards draw at Mac OS 9's sizes."
  (let ((palette (lispm-desktop-test--dracula-palette)))
    (should (equal (lispm-desktop-test--size (lispm-ui-draw-radio palette t)) '(12 . 12)))
    (should (string-search "url(#sphere)" (format "%S" (lispm-ui-draw-radio palette nil))))
    (should (equal (lispm-desktop-test--size (lispm-ui-draw-check-box palette t)) '(14 . 14)))
    (should (dom-by-tag (lispm-ui-draw-check-box palette t) 'polyline))
    (should-not (dom-by-tag (lispm-ui-draw-check-box palette nil) 'polyline))
    (let ((placard (lispm-desktop-platinum-draw-placard palette 100 20 :label "9 items"
                                                        :font '(:family "Geneva" :size 10
                                                                :weight "normal" :synthetic nil))))
      (should (equal (lispm-desktop-test--size placard) '(100 . 20)))
      (should (equal (lispm-desktop-test--pixel placard 0 0)
                     (upcase (plist-get palette :outline)))))))

(ert-deftest lispm-desktop-test-window-frame ()
  "An active window's frame is outlined, lit from the top left, lined round
its content, and casts a shadow; beside the title bar it takes the bar's
lines; an inactive one lies flat in a dark grey outline."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (active (lispm-desktop-platinum-draw-window-frame palette 101 81 :active t))
         (inactive (lispm-desktop-platinum-draw-window-frame palette 101 81)))
    (should (equal (lispm-desktop-test--size active) '(101 . 81)))
    (cl-flet ((at (svg x y) (lispm-desktop-test--pixel svg x y)))
      ;; Left and right of the content: outline, band, the content's line.
      (should (equal (mapcar (lambda (x) (at active x 40)) '(0 1 2 3 4 5))
                     '("#000000" "#FFFFFF" "#CCCCCC" "#CCCCCC" "#999999" "#000000")))
      (should (equal (mapcar (lambda (x) (at active x 40)) '(94 95 96 97 98 99 100))
                     '("#000000" "#FFFFFF" "#CCCCCC" "#CCCCCC" "#999999" "#000000" "#000000")))
      ;; The bottom, and the shadow under it.
      (should (equal (mapcar (lambda (y) (at active 50 y)) '(74 75 76 77 78 79 80))
                     '("#000000" "#FFFFFF" "#CCCCCC" "#CCCCCC" "#999999" "#000000" "#000000")))
      ;; Beside the title bar: its lit top, its shade and its black line.
      (should (equal (at active 3 1) "#FFFFFF"))
      (should (equal (at active 3 10) "#CCCCCC"))
      (should (equal (at active 3 20) "#999999"))
      (should (equal (at active 3 21) "#000000"))
      (should (equal (at inactive 0 40) "#555555"))
      (should (equal (at inactive 2 40) "#DDDDDD")))))

(ert-deftest lispm-desktop-test-window-frame-strips ()
  "A window's frame is drawn in four strips round the window standing in
it: the top and bottom ones across it, the left and right ones between
them, beside the window.  Together they cover the frame but the window."
  (pcase-let* ((strips (lispm-desktop-platinum--frame-strips 101 81))
               (`(,left ,top ,right ,bottom) (lispm-desktop-platinum-frame-margins))
               (`(,inset-x . ,inset-y) lispm-desktop-platinum-frame-inset))
    (should (equal strips '((0 0 101 1) (0 1 6 73) (94 1 7 73) (0 74 101 7))))
    (should (equal (list left top) (list inset-x inset-y)))
    (should (= (apply #'+ (mapcar (lambda (strip) (* (nth 2 strip) (nth 3 strip))) strips))
               (- (* 101 81) (* (- 101 left right) (- 81 top bottom)))))))

(ert-deftest lispm-desktop-test-svg-part ()
  "A part of an SVG is an SVG its own size, showing through its view box
what the whole draws there, without the rectangles drawn elsewhere."
  (let* ((svg (lispm-desktop-platinum-draw-window-frame (lispm-desktop-test--platinum-palette) 101 81
                                                        :active t))
         (part (lispm-desktop-platinum--svg-part svg 94 1 7 73)))
    (should (equal (lispm-desktop-test--size part) '(7 . 73)))
    (should (equal (dom-attr part 'viewBox) "94 1 7 73"))
    (should (equal (dom-attr part 'xmlns) (dom-attr svg 'xmlns)))
    (should (< (length (dom-children part)) (length (dom-children svg))))
    (dolist (x (number-sequence 94 100))
      (dolist (y (number-sequence 1 73))
        (should (equal (lispm-desktop-test--pixel part x y) (lispm-desktop-test--pixel svg x y)))))))

(ert-deftest lispm-desktop-test-window-frame-text ()
  "A window's frame is drawn as its strips, each an image as large, on
lines no taller than their images, with space for the window between the
left and right strips."
  (skip-unless (image-type-available-p 'svg))
  (let* ((svg (lispm-desktop-platinum-draw-window-frame (lispm-desktop-test--platinum-palette) 101 81))
         (text (lispm-desktop-platinum--frame-text svg 101 81))
         (displays (seq-keep (lambda (i) (get-text-property i 'display text)) (number-sequence 0 (1- (length text))))))
    (should (equal (split-string text "\n") '(" " "   " " " "")))
    (dolist (i (seq-positions text ?\n))
      (should (eq (get-text-property i 'line-height text) t)))
    (should (equal (mapcar (lambda (display)
                             (if (eq (car display) 'space)
                                 (list (plist-get (cdr display) :width) (plist-get (cdr display) :height))
                               (with-temp-buffer
                                 (insert (image-property display :data))
                                 (let ((part (libxml-parse-xml-region (point-min) (point-max))))
                                   (list (dom-attr part 'width) (dom-attr part 'height))))))
                           displays)
                   '(("101" "1") ("6" "73") ((88) (73)) ("7" "73") ("101" "7"))))))

(defmacro lispm-desktop-test--with-frames (frames &rest body)
  "Run BODY among fake frames: FRAMES evaluates to a list of
\(NAME . PARAMETERS), symbols standing for frames, whose parameters the frame primitives read
and set; `parent-frame', `position', `size' and `visibility' stand for a
frame's parent, place, size and visibility.  In BODY, `moves' holds the
moves made, (FRAME X Y), the latest first, and `raised' the frames
raised, the latest first."
  (declare (indent 1))
  `(let ((parameters (mapcar (lambda (frame) (cons (car frame) (copy-tree (cdr frame)))) ,frames))
         (moves nil)
         (raised nil))
     (cl-flet ((frame-get (frame name) (alist-get name (alist-get frame parameters)))
               (frame-put (frame name value) (setf (alist-get name (alist-get frame parameters)) value)))
       (cl-letf (((symbol-function 'frame-live-p) (lambda (frame) (and (assq frame parameters) t)))
                 ((symbol-function 'frame-parameter) (lambda (frame name) (frame-get frame name)))
                 ((symbol-function 'set-frame-parameter) (lambda (frame name value) (frame-put frame name value)))
                 ((symbol-function 'modify-frame-parameters)
                  (lambda (frame alist) (pcase-dolist (`(,name . ,value) alist) (frame-put frame name value))))
                 ((symbol-function 'frame-parent) (lambda (&optional frame) (frame-get frame 'parent-frame)))
                 ((symbol-function 'frame-position) (lambda (&optional frame) (frame-get frame 'position)))
                 ((symbol-function 'set-frame-position)
                  (lambda (frame x y) (push (list frame x y) moves) (frame-put frame 'position (cons x y))))
                 ((symbol-function 'frame-visible-p) (lambda (frame) (frame-get frame 'visibility)))
                 ((symbol-function 'make-frame-visible) (lambda (&optional frame) (frame-put frame 'visibility t)))
                 ((symbol-function 'make-frame-invisible)
                  (lambda (&optional frame _force) (frame-put frame 'visibility nil)))
                 ((symbol-function 'raise-frame) (lambda (&optional frame) (push frame raised)))
                 ((symbol-function 'frame-pixel-width) (lambda (&optional frame) (car (frame-get frame 'size))))
                 ((symbol-function 'frame-pixel-height) (lambda (&optional frame) (cdr (frame-get frame 'size))))
                 ((symbol-function 'frame-text-width) (lambda (&optional frame) (car (frame-get frame 'size))))
                 ((symbol-function 'frame-text-height) (lambda (&optional frame) (cdr (frame-get frame 'size))))
                 ((symbol-function 'frame-edges)
                  (lambda (&optional frame _type)
                    (pcase-let ((`(,x . ,y) (frame-get frame 'position))
                                (`(,w . ,h) (frame-get frame 'size)))
                      (list x y (+ x w) (+ y h)))))
                 ((symbol-function 'frame-list) (lambda () (mapcar #'car parameters)))
                 ((symbol-function 'frame-list-z-order)
                  (lambda (&optional _) (seq-remove (lambda (frame) (frame-get frame 'parent-frame))
                                                    (mapcar #'car parameters))))
                 ((symbol-function 'lispm-desktop-platinum--frameable-p) #'ignore)
                 ((symbol-function 'lispm-desktop-platinum-frame-update) #'ignore))
         ,@body))))

(ert-deftest lispm-desktop-test-set-background ()
  "A frame's background is set only to a new colour: NS Emacs clears a frame
whenever its background is set."
  (lispm-desktop-test--with-frames '((frame (background-color . "#DDDDDD")))
    (let ((sets 0))
      (cl-letf* ((set (symbol-function 'set-frame-parameter))
                 ((symbol-function 'set-frame-parameter)
                  (lambda (frame name value) (cl-incf sets) (funcall set frame name value))))
        (lispm-desktop-platinum-set-background 'frame "#DDDDDD")
        (should (= sets 0))
        (lispm-desktop-platinum-set-background 'frame "#CCCCCC")
        (should (= sets 1))
        (should (equal (frame-parameter 'frame 'background-color) "#CCCCCC"))))))

(ert-deftest lispm-desktop-test-window-draws-its-own-frame ()
  "A floating window is framed unless it draws its own frame, as an
application's window may, Stickies' notes an edge of their colour."
  (let ((lispm-desktop-platinum-window-frames t)
        (lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
        (parameters '((window (lispm-desktop-window . t))
                      (note (lispm-desktop-window . t) (lispm-desktop-platinum-own-frame . t))
                      (screen))))
    (cl-letf (((symbol-function 'frame-live-p) #'always)
              ((symbol-function 'display-graphic-p) #'always)
              ((symbol-function 'frame-parameter)
               (lambda (frame parameter) (alist-get parameter (alist-get frame parameters)))))
      (should (lispm-desktop-platinum--frameable-p 'window))
      (should-not (lispm-desktop-platinum--frameable-p 'note))
      (should-not (lispm-desktop-platinum--frameable-p 'screen)))))

(defconst lispm-desktop-test--window-frames
  '((screen (position 0 . 0) (size 1200 . 800) (visibility . t))
    (outer (lispm-desktop-platinum-frames . window) (parent-frame . screen)
           (position 94 . 49) (size 413 . 308) (visibility . t))
    (window (lispm-desktop-window . t) (parent-frame . outer) (lispm-desktop-platinum-frame . outer)
            (position 6 . 1) (size 400 . 300) (visibility . t)))
  "A floating window in its frame over the screen, for
`lispm-desktop-test--with-frames'.")

(ert-deftest lispm-desktop-test-window-in-its-frame ()
  "A framed window stands in its frame, its parent: moved, raised, shown or
hidden, the frame is, the window going with it, as Mac OS 9 kept a
window's structure and content as one."
  (lispm-desktop-test--with-frames lispm-desktop-test--window-frames
      (should (eq (lispm-desktop-platinum-window-outer 'window) 'outer))
      (should (eq (lispm-desktop-platinum-window-outer 'screen) 'screen))
      (should (eq (lispm-desktop-platinum-window-frame-p 'outer) 'window))
      (should (lispm-desktop-platinum-chrome-frame-p 'outer))
      (should-not (lispm-desktop-apps-screen-p 'outer))
      (should (eq (lispm-desktop-platinum-window-parent 'window) 'screen))
      (should (eq (lispm-desktop-apps-window-screen 'window) 'screen))
      (should (equal (lispm-desktop-platinum-window-position 'window) '(100 . 50)))
      (lispm-desktop-platinum-move-window 'window 300 200)
      (should (equal moves '((outer 294 199))))
      (should (equal (frame-position 'window) '(6 . 1)))
      (should (equal (lispm-desktop-platinum-window-position 'window) '(300 . 200)))
      (should (equal (lispm-desktop-apps--geometry 'window) '(300 200 400 300)))
      (lispm-desktop-platinum-raise-window 'window)
      (should (equal raised '(window outer)))
      (lispm-desktop-platinum-hide-window 'window)
      (should-not (frame-visible-p 'outer))
      (should-not (frame-visible-p 'window))
      (lispm-desktop-platinum-show-window 'window)
      (should (frame-visible-p 'outer))
      (should (frame-visible-p 'window))))

(ert-deftest lispm-desktop-test-desktop-edges ()
  "The desktop lies under the menu bar, across the screen, down to the echo
area."
  (pcase-let ((`(,left ,top ,right ,bottom) (lispm-desktop-apps-desktop-edges (selected-frame)))
              (`(,_ ,echo-top ,_ ,_) (window-pixel-edges (minibuffer-window))))
    (should (= left 0))
    (should (= top (nth 1 (window-pixel-edges (frame-root-window)))))
    (should (= right (frame-native-width)))
    (should (= bottom echo-top))))

(defmacro lispm-desktop-test--with-desktop (frames &rest body)
  "Run BODY among the fake FRAMES, as `lispm-desktop-test--with-frames' does,
over a desktop from 0, 25 to 1200, 780: a menu bar 25 pixels high above
it, an echo area 20 pixels high below.  Frames take the sizes given them."
  (declare (indent 1))
  `(lispm-desktop-test--with-frames ,frames
       (cl-letf (((symbol-function 'lispm-desktop-apps-desktop-edges) (lambda (_) '(0 25 1200 780)))
                 ((symbol-function 'set-frame-size)
                  (lambda (frame width height &optional _)
                    (set-frame-parameter frame 'size (cons width height)))))
         ,@body)))

(ert-deftest lispm-desktop-test-window-kept-on-desktop-in-its-frame ()
  "A floating window is kept whole on the desktop with the frame drawn round
it, its outline, band and shadow: grown past the desktop, it shrinks
until its frame fills the desktop, under the menu bar and above the echo
area; let past an edge, it comes back until its frame is in.  A window
not framed keeps to its own edges, and one out on the computer's screen
is kept on that screen instead."
  (lispm-desktop-test--with-desktop lispm-desktop-test--window-frames
      (cl-flet ((outer-edges ()
                  ;; The frame is as large as its window and the margins.
                  (pcase-let ((`(,x . ,y) (frame-position 'outer))
                              (`(,width . ,height) (frame-parameter 'window 'size)))
                    (list x y (+ x width 13) (+ y height 8)))))
        (should (equal (lispm-desktop-platinum-window-margins 'window) '(6 1 7 7)))
        ;; Grown by its grow box past the desktop's bottom right.
        (lispm-desktop-apps--put 'window '(100 50 1300 900))
        (should (equal (frame-parameter 'window 'size) '(1187 . 747)))
        (should (equal (outer-edges) '(0 25 1200 780)))
        (should (equal (lispm-desktop-platinum-window-position 'window) '(6 . 26)))
        ;; Moved past the top left, and past the bottom right.
        (lispm-desktop-apps--put 'window '(-50 0 400 300))
        (should (equal (frame-parameter 'window 'size) '(400 . 300)))
        (should (equal (outer-edges) '(0 25 413 333)))
        (lispm-desktop-apps--put 'window '(1000 700 400 300))
        (should (equal (outer-edges) '(787 472 1200 780)))
        ;; Where it is kept, it stays.
        (setq moves nil)
        (lispm-desktop-apps--put 'window '(793 473 400 300))
        (should-not moves)))
  (lispm-desktop-test--with-desktop '((screen (position 0 . 0) (size 1200 . 800) (visibility . t))
                                      (window (lispm-desktop-window . t) (parent-frame . screen)
                                              (position 100 . 50) (size 400 . 300) (visibility . t)))
      (should (equal (lispm-desktop-platinum-window-margins 'window) '(0 0 0 0)))
      (lispm-desktop-apps--put 'window '(100 50 1300 900))
      (should (equal (frame-parameter 'window 'size) '(1200 . 755)))
      (should (equal (frame-position 'window) '(0 . 25))))
  (lispm-desktop-test--with-desktop lispm-desktop-test--window-frames
      (let ((kept nil))
        (cl-letf (((symbol-function 'lispm-desktop-apps--keep-on-screen)
                   (lambda (frame) (push frame kept))))
          (modify-frame-parameters 'outer '((parent-frame) (lispm-desktop-out . screen)))
          (set-frame-parameter 'window 'lispm-desktop-out 'screen)
          (lispm-desktop-apps--put 'window '(-50 0 1300 900))
          (lispm-desktop-apps-keep-on-desktop 'window)
          (should (equal kept '(window)))
          (should-not moves)
          (should (equal (frame-parameter 'window 'size) '(400 . 300)))))))

(defmacro lispm-desktop-test--with-edges (&rest body)
  "Run BODY with the floating window of `lispm-desktop-test--window-frames'
in its frame, the frame last given its size, 413 by 308 pixels.  In
BODY, `sizes' holds the sizes given the window, the latest first."
  (declare (indent 0))
  `(lispm-desktop-test--with-frames lispm-desktop-test--window-frames
       (let ((sizes nil))
         (set-frame-parameter 'outer 'lispm-desktop-platinum-size '(413 . 308))
         (set-frame-parameter 'outer 'lispm-desktop-platinum-sizes '((413 . 308)))
         (cl-letf (((symbol-function 'set-frame-size)
                    (lambda (frame width height &optional _)
                      (push (list frame width height) sizes)
                      (frame-put frame 'size (cons width height)))))
           ,@body))))

(ert-deftest lispm-desktop-test-window-frame-follows-edges ()
  "On macOS the window system resizes a window or its frame dragged by an
edge, behind Emacs's back.  Dragged by its left or top edge, the window
moves in its frame, which follows it there; dragged by its edge, the
frame changes alone, and the window takes the size it leaves it and
stands in it again."
  (lispm-desktop-test--with-edges
    (should-not (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should-not moves)
    ;; The window's top left corner, dragged in by 40 and 30 pixels.
    (frame-put 'window 'position '(46 . 31))
    (frame-put 'window 'size '(360 . 270))
    (should (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should (equal (frame-position 'outer) '(134 . 79)))
    (should (equal (frame-position 'window) '(6 . 1)))
    (should-not sizes))
  (lispm-desktop-test--with-edges
    ;; The frame's top left corner, dragged out by 60 and 40 pixels.
    (frame-put 'outer 'position '(34 . 9))
    (frame-put 'outer 'size '(473 . 348))
    (should (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should (equal sizes '((window 460 340))))
    (should (equal (frame-position 'outer) '(34 . 9)))
    ;; Emacs takes the window to stand in it still: it is moved anew.
    (should (equal moves '((window 6 1) (window 7 1)))))
  (lispm-desktop-test--with-edges
    ;; Dragged in past the least a window grows to.
    (frame-put 'outer 'size '(113 . 58))
    (should (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should (equal sizes (list (list 'window (car lispm-desktop-platinum-window-min-size)
                                     (cdr lispm-desktop-platinum-window-min-size))))))
  (lispm-desktop-test--with-edges
    ;; Rolled up, the window takes the frame's width only.
    (set-frame-parameter 'window 'lispm-desktop-platinum-rolled-up '(buffer . 300))
    (frame-put 'outer 'size '(463 . 348))
    (should (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should (equal sizes '((window 450 300))))))

(ert-deftest lispm-desktop-test-window-frame-keeps-its-own-sizes ()
  "The frame's size changing is no drag of its edge when it is a size it
was given lately, which the window system tells of late, when the
window's own size changed, or when the frame's font did, as with a theme:
the frame is then only given its size again."
  (lispm-desktop-test--with-edges
    (set-frame-parameter 'outer 'lispm-desktop-platinum-sizes '((413 . 308) (473 . 348)))
    (frame-put 'outer 'size '(473 . 348))
    (should-not (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should-not sizes))
  (lispm-desktop-test--with-edges
    (frame-put 'outer 'size '(473 . 348))
    (frame-put 'window 'size '(420 . 310))
    (should-not (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should-not sizes))
  (lispm-desktop-test--with-edges
    (set-frame-parameter 'outer 'lispm-desktop-platinum-font "Monaco 12")
    (set-frame-parameter 'outer 'font "Monaco 16")
    (frame-put 'outer 'size '(530 . 400))
    (should-not (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should-not sizes)
    (should-not moves))
  (lispm-desktop-test--with-edges
    ;; Not yet standing in it, as while it is being framed.
    (frame-put 'window 'parent-frame 'screen)
    (frame-put 'window 'position '(100 . 50))
    (should-not (lispm-desktop-platinum--frame-follow 'window 'outer))
    (should-not moves)))

(ert-deftest lispm-desktop-test-outline-geometry ()
  "Moving, a window's outline is a band two pixels thick round its outer
rectangle; growing, a line a pixel thick round it and, within, the
title bar's line, the content's lines and the grow box, where Mac OS 9's
GrowWindow drew them."
  (should (equal (lispm-desktop-platinum-outline-lines 'move 10 20 300 200)
                 '((10 20 300 2 nil) (10 218 300 2 nil) (10 22 196 2 t) (308 22 196 2 t))))
  (let ((lines (lispm-desktop-platinum-outline-lines 'grow 10 20 300 200 21)))
    (should (= (length lines) 10))
    (dolist (line '((10 20 300 1 nil) (10 219 300 1 nil) (10 21 198 1 t) (309 21 198 1 t)
                    ;; Under the title bar, from the content's left line to
                    ;; its right one, and round the content.
                    (15 41 289 1 nil) (15 42 171 1 t) (303 42 171 1 t) (15 213 289 1 nil)
                    ;; The grow box in the content's bottom right corner.
                    (288 198 15 1 nil) (288 199 14 1 t)))
      (should (member line lines)))
    (dolist (line lines)
      (pcase-let ((`(,x ,y ,length ,thickness ,vertical) line))
        (should (<= 10 x (+ x (if vertical thickness length)) 310))
        (should (<= 20 y (+ y (if vertical length thickness)) 220)))))
  (should (= 4 (length (lispm-desktop-platinum-outline-lines 'grow 10 20 300 200)))))

(ert-deftest lispm-desktop-test-outline-dots ()
  "The outline's dots are the 50% grey pattern lined up with the screen's
pixels: a checkerboard whose phase follows where the line is."
  (should (equal (lispm-desktop-platinum-dots 4 2 0)
                 (vector (bool-vector t nil t nil) (bool-vector nil t nil t))))
  (should (equal (lispm-desktop-platinum-dots 3 1 1) (vector (bool-vector nil t nil)))))

(ert-deftest lispm-desktop-test-outline-dots-image ()
  "The outline's dots are an XBM image of the bits, as large as they are."
  ;; CI's Emacs builds have no window system, and so no XBM images.
  (skip-unless (image-type-available-p 'xbm))
  ;; Bits are sized by `:data-width' and `:data-height': `:width' and
  ;; `:height' would scale the image, and make the spec invalid.
  (let ((image (lispm-desktop-platinum--dots-image 6 2 1)))
    (should (eq (plist-get (cdr image) :type) 'xbm))
    (should (equal (list (plist-get (cdr image) :data-width) (plist-get (cdr image) :data-height)) '(6 2)))
    (should-not (plist-member (cdr image) :width))))

(ert-deftest lispm-desktop-test-outline-keeps-thin ()
  "A frame kept to draw an outline's lines gets its font a pixel tall
back once a theme, or a change to the default face, gave it the default
font again, and is sized again in the desktop's colour; while it has
that font, it is left as it is."
  (lispm-desktop-test--with-frames '((line (font . "Monaco-1")
                                           (lispm-desktop-platinum-thin-font . "Monaco-1")
                                           (lispm-desktop-platinum-line . (1 14 0 nil 3))))
    (let ((sizes nil))
      (cl-letf (((symbol-function 'set-frame-font)
                 (lambda (font _keep frames)
                   (push (font-get font :size) sizes)
                   (dolist (frame frames)
                     (frame-put frame 'font (format "Monaco-%d" (font-get font :size))))))
                ((symbol-function 'lispm-desktop-platinum-desktop-color) (lambda () "#6666CC")))
        (lispm-desktop-platinum--keep-thin 'line)
        (should-not sizes)
        (should (frame-get 'line 'lispm-desktop-platinum-line))
        ;; A theme enabled: the default face's font, a line 16 pixels
        ;; tall, and the theme's background.
        (frame-put 'line 'font "Monaco-12")
        (frame-put 'line 'background-color "#FFFFFF")
        (lispm-desktop-platinum--keep-thin 'line)
        (should (equal sizes '(1)))
        (should (equal (frame-get 'line 'font) "Monaco-1"))
        (should (equal (frame-get 'line 'background-color) "#6666CC"))
        (should-not (frame-get 'line 'lispm-desktop-platinum-line))
        ;; A font that cannot be a pixel tall is not set again and again.
        (cl-letf (((symbol-function 'set-frame-font)
                   (lambda (_font _keep _frames) (push 'failed sizes))))
          (frame-put 'line 'font "Bitmap-13")
          (lispm-desktop-platinum--keep-thin 'line)
          (lispm-desktop-platinum--keep-thin 'line)
          (should (equal sizes '(failed 1))))))))

(ert-deftest lispm-desktop-test-drag-keeps-in-front ()
  "What a drag draws comes back over whatever came in front of it, and is
left where it is while it is in front."
  (let ((order '(window outer line-a line-b))
        (raised nil))
    (cl-letf (((symbol-function 'frame-list-z-order) (lambda (&optional _) order))
              ((symbol-function 'raise-frame) (lambda (frame) (push frame raised))))
      (lispm-desktop-platinum-keep-in-front '(line-a line-b) 'screen)
      (should (equal raised '(line-b line-a)))
      (setq raised nil order '(line-b window outer line-a))
      (lispm-desktop-platinum-keep-in-front '(line-a line-b) 'screen)
      (should-not raised)
      ;; On the computer's screen, the outline floats above by itself.
      (setq order '(window line-a))
      (lispm-desktop-platinum-keep-in-front '(line-a) nil)
      (should-not raised))))

(defmacro lispm-desktop-test--with-outline (script &rest body)
  "Run BODY with the framed window of `lispm-desktop-test--window-frames'
and a mouse following SCRIPT, a list of ((X . Y) . EVENT): each read
puts the mouse at X, Y on the computer's screen and gives EVENT, nil for
a read that waited in vain.  In BODY, `ran' counts the runs of
`lispm-desktop-platinum-frame-moved-functions', `outlines' holds the
outlines drawn, the latest first, and `sizes' the sizes given the window."
  (declare (indent 1))
  `(lispm-desktop-test--with-frames lispm-desktop-test--window-frames
       (let* ((script ,script)
              (pointer (car (car script)))
              (ran 0)
              (outlines nil)
              (sizes nil)
              (unread-command-events nil)
              (lispm-desktop-platinum-frame-moved-functions (list (lambda (_) (setq ran (1+ ran))))))
         (cl-letf (((symbol-function 'mouse-absolute-pixel-position) (lambda () pointer))
                   ((symbol-function 'read-event)
                    (lambda (&rest _)
                      (pcase-let ((`(,place . ,event) (pop script)))
                        (setq pointer place)
                        event)))
                   ((symbol-function 'lispm-desktop-platinum-show-outline)
                    (lambda (_parent lines _origin) (push lines outlines)))
                   ((symbol-function 'lispm-desktop-platinum-hide-outline) #'ignore)
                   ((symbol-function 'lispm-desktop-platinum-origin) (lambda (_) '(0 . 0)))
                   ((symbol-function 'select-frame-set-input-focus) #'ignore)
                   ((symbol-function 'set-frame-size)
                    (lambda (frame width height &optional _) (push (list frame width height) sizes))))
           ,@body))))

(ert-deftest lispm-desktop-test-outline-moves-the-window-once ()
  "Dragged by its outline, a window stays where it is while the outline
follows the mouse, and moves once the button rises, by as far as the
mouse went; the moved functions run once.  Escape or C-g leaves it where
it was; a press let go where it was is handed on as a click."
  (lispm-desktop-test--with-outline (list (cons '(500 . 300) nil) (cons '(510 . 305) nil)
                                          (cons '(530 . 320) '(mouse-movement (nil)))
                                          (cons '(560 . 340) nil)
                                          (cons '(560 . 340) '(drag-mouse-1 (nil) (nil))))
    (should (lispm-desktop-platinum-drag-outline 'window 'move))
    (should (equal moves '((outer 154 89))))
    (should (= ran 1))
    (should (= (length outlines) 3))
    (should (equal (car (car outlines)) '(154 89 413 2 nil)))
    (should (equal (car (car (last outlines))) '(104 54 413 2 nil))))
  (dolist (stop '(27 escape ?\C-g))
    (lispm-desktop-test--with-outline (list (cons '(500 . 300) nil) (cons '(580 . 360) nil)
                                            (cons '(580 . 360) stop))
      (should-not (lispm-desktop-platinum-drag-outline 'window 'move))
      (should outlines)
      (should-not moves)
      (should (= ran 0))))
  (lispm-desktop-test--with-outline (list (cons '(500 . 300) nil) (cons '(502 . 301) nil)
                                          (cons '(502 . 301) '(mouse-1 (nil))))
    (should-not (lispm-desktop-platinum-drag-outline 'window 'move))
    (should-not moves)
    (should-not outlines)
    (should (= ran 0))
    (should (equal unread-command-events '((mouse-1 (nil)))))))

(ert-deftest lispm-desktop-test-outline-measures-from-the-press ()
  "A fast drag can be over by the first absolute pointer sample.
The tab and mode line press positions count from the whole window."
  (let ((window (selected-window)))
    (cl-letf (((symbol-function 'window-frame) (lambda (&optional _) 'window))
              ((symbol-function 'window-pixel-edges) (lambda (&optional _) '(0 0 681 432)))
              ((symbol-function 'window-inside-pixel-edges) (lambda (&optional _) '(0 43 681 410)))
              ((symbol-function 'window-at-side-p) #'always))
      ;; The content frame is at (100,50) within the desktop.  Release
      ;; 100 pixels right and 20 down from (280,60), without a move event.
      (lispm-desktop-test--with-outline (list (cons '(380 . 80) '(drag-mouse-1 (nil) (nil))))
        (should (lispm-desktop-platinum--title-press
                 (list 'down-mouse-1 (list window 'tab-line '(180 . 10)))))
        (should (equal moves '((outer 194 69))))
        (should (= ran 1)))
      ;; A delayed first sample and a further move before button-up.
      (lispm-desktop-test--with-outline (list (cons '(790 . 490) nil)
                                              (cons '(804 . 499) '(drag-mouse-1 (nil) (nil))))
        (should (lispm-desktop-platinum--grow-press
                 (list 'down-mouse-1 (list window 'mode-line '(664 . 419)))))
        (should (member '(94 49 439 1 nil) (car (last outlines))))
        (should (equal sizes '((window 440 330))))
        (should (= ran 1))))))

(ert-deftest lispm-desktop-test-outline-anchor-on-another-screen ()
  "Window edges, nested frames and a negative monitor origin add up once."
  (let ((window (selected-window)))
    (lispm-desktop-test--with-frames lispm-desktop-test--window-frames
      (set-frame-parameter 'screen 'position '(-1200 . 125))
      (cl-letf (((symbol-function 'window-frame) (lambda (&optional _) 'window))
                ((symbol-function 'window-pixel-edges) (lambda (&optional _) '(33 50 351 302)))
                ((symbol-function 'window-inside-pixel-edges) (lambda (&optional _) '(45 71 351 280))))
        (should (equal (lispm-desktop-platinum--press-pixels
                        (list 'down-mouse-1 (list window 'tab-line '(83 . 10))))
                       '(-984 . 235)))
        (should (equal (lispm-desktop-platinum--press-pixels
                        (list 'down-mouse-1 (list window 1 '(83 . 10))))
                       '(-972 . 256)))
        (should-not (lispm-desktop-platinum--press-pixels '(down-mouse-1 (nil))))))))

(ert-deftest lispm-desktop-test-outline-ns-toolbar-offset ()
  "Native edges can include a 24 px toolbar absent from child coordinates."
  (let ((window (selected-window))
        (backend 'ns)
        (bottom 894))
    (lispm-desktop-test--with-frames lispm-desktop-test--window-frames
      (set-frame-parameter 'screen 'size '(1216 . 740))
      (cl-letf (((symbol-function 'framep) (lambda (_) backend))
                ((symbol-function 'window-frame) (lambda (&optional _) 'window))
                ((symbol-function 'window-pixel-edges) (lambda (&optional _) '(0 0 681 432)))
                ((symbol-function 'frame-edges)
                 (lambda (frame kind)
                   (should (eq frame 'screen))
                   (should (eq kind 'native-edges))
                   (list 168 130 1384 bottom))))
        (let ((press (list 'down-mouse-1 (list window 'tab-line '(180 . 10)))))
          (should (equal (lispm-desktop-platinum--press-pixels press) '(448 . 214)))
          (should (equal (lispm-desktop-apps--screen-origin 'screen) '(168 . 154)))
          (should (equal (lispm-desktop-coherence--screen-rectangle 'screen) '(168 154 1216 740)))
          (setq bottom 870)
          (should (equal (lispm-desktop-platinum--press-pixels press) '(448 . 190)))
          (setq bottom 894 backend 'x)
          (should (equal (lispm-desktop-platinum--press-pixels press) '(448 . 190)))
          ;; A detached note stores its location relative to the same view.
          (setq backend 'ns)
          (set-frame-parameter 'outer 'parent-frame nil)
          (set-frame-parameter 'outer 'position '(262 . 203))
          (set-frame-parameter 'window 'lispm-desktop-out 'screen)
          (should (equal (lispm-desktop-app-stickies--frame-geometry 'window)
                         '(100 50 400 300))))))))

(ert-deftest lispm-desktop-test-outline-growth-stops-at-the-desktop ()
  "Grow into the remaining 20 pixels without moving the opposite corner.
A move this small also stays inside.  Detached windows grow freely."
  (let ((lispm-desktop-platinum-window-area-function (lambda (_) '(0 25 1200 755)))
        (drag (list (cons '(500 . 300) nil)
                    (cons '(525 . 323) nil)
                    (cons '(539 . 338) '(drag-mouse-1 (nil) (nil)))))
        (start '(767 . 452)))
    (lispm-desktop-test--with-outline drag
      (set-frame-parameter 'outer 'position start)
      (should (lispm-desktop-platinum-drag-outline 'window 'grow))
      (should (= (length outlines) 1))
      (should (member '(767 452 433 1 nil) (car outlines)))
      (should (equal sizes '((window 420 320))))
      (should-not moves))
    (lispm-desktop-test--with-outline drag
      (set-frame-parameter 'outer 'position start)
      (should (lispm-desktop-platinum-drag-outline 'window 'move))
      (should (equal (caar outlines) '(787 472 413 2 nil)))
      (should (equal moves '((outer 787 472)))))
    (lispm-desktop-test--with-outline drag
      (set-frame-parameter 'outer 'parent-frame nil)
      (set-frame-parameter 'outer 'position start)
      (should (lispm-desktop-platinum-drag-outline 'window 'grow))
      (should (equal sizes '((window 439 338)))))))

(ert-deftest lispm-desktop-test-outline-keys-reverse-at-the-visible-edge ()
  "At a limit the first step back moves or shrinks by a full step."
  (let ((lispm-desktop-platinum-window-area-function (lambda (_) '(0 25 1200 755)))
        (lispm-desktop-platinum-window-drop-function nil)
        (keys (mapcar (lambda (key) (cons '(500 . 300) key))
                      '(right right down down left up return))))
    (dolist (kind '(move grow))
      (lispm-desktop-test--with-outline keys
        ;; With 23 pixels left on both axes, stepping back ends a pixel
        ;; from the start.  Mouse jitter filtering would discard that.
        (set-frame-parameter 'outer 'position '(764 . 449))
        (should (lispm-desktop-platinum-drag-outline 'window kind))
        (if (eq kind 'move)
            (should (equal moves '((outer 763 448))))
          (should (equal sizes '((window 399 299)))))
        (should (= ran 1))))))

(ert-deftest lispm-desktop-test-outline-blocked-at-edge ()
  "Outward motion alone at a hard stop draws and commits nothing."
  (let ((lispm-desktop-platinum-window-area-function (lambda (_) '(0 25 1200 755)))
        (lispm-desktop-platinum-window-drop-function nil))
    (dolist (kind '(move grow))
      (dolist (events '((((500 . 300) . right) ((500 . 300) . return))
                        (((500 . 300)) ((550 . 340) mouse-1 (nil)))
                        (((500 . 300)) ((550 . 340) drag-mouse-1 (nil) (nil)))))
        (lispm-desktop-test--with-outline events
          (set-frame-parameter 'outer 'position '(787 . 472))
          (should-not (lispm-desktop-platinum-drag-outline 'window kind))
          (should-not (or moves sizes outlines unread-command-events))
          (should (= ran 0)))))))

(ert-deftest lispm-desktop-test-outline-allows-a-drop-outside-the-desktop ()
  "Coherence can still take a window out by dragging most of it off screen."
  (let ((lispm-desktop-platinum-window-area-function (lambda (_) '(0 25 1200 755)))
        (lispm-desktop-platinum-window-drop-function #'lispm-desktop-coherence--drop-action)
        (lispm-desktop-coherence-drag-out t))
    (cl-letf (((symbol-function 'lispm-desktop-coherence-available-p) #'always))
      (lispm-desktop-test--with-outline (list (cons '(500 . 300) nil)
                                              (cons '(1500 . 300) '(drag-mouse-1 (nil) (nil))))
        (set-frame-parameter 'screen 'position '(-1200 . 125))
        (should (lispm-desktop-platinum-drag-outline 'window 'move))
        (should (equal (caar outlines) '(1094 49 413 2 nil)))
        (should (equal moves '((outer 1094 49))))
        (should (eq (lispm-desktop-coherence--drop-action 'window) 'out)))
      ;; Continuing outward by keyboard can still cross the drop threshold.
      (lispm-desktop-test--with-outline
          (append (make-list 10 '((500 . 300) . right)) '(((500 . 300) . return)))
        (set-frame-parameter 'outer 'position '(787 . 49))
        (should (lispm-desktop-platinum-drag-outline 'window 'move))
        (should (equal moves '((outer 1027 49))))
        (should (eq (lispm-desktop-coherence--drop-action 'window) 'out)))
      (let ((lispm-desktop-coherence-drag-out nil))
        (lispm-desktop-test--with-outline (list (cons '(500 . 300) nil)
                                                (cons '(1500 . 300) '(drag-mouse-1 (nil) (nil))))
          (should (lispm-desktop-platinum-drag-outline 'window 'move))
          (should (equal (caar outlines) '(787 49 413 2 nil)))
          (should (equal moves '((outer 787 49)))))))))

(ert-deftest lispm-desktop-test-outline-grows-the-window-once ()
  "Grown by its outline, a window is given its new size once, when the
button rises, and grows no smaller than its least."
  (lispm-desktop-test--with-outline (list (cons '(500 . 300) nil) (cons '(520 . 310) nil)
                                          (cons '(540 . 330) '(drag-mouse-1 (nil) (nil))))
    (should (lispm-desktop-platinum-drag-outline 'window 'grow))
    (should (equal sizes '((window 440 330))))
    (should-not moves)
    (should (= ran 1))
    (should (= (length (car outlines)) 10))
    (should (member '(94 49 453 1 nil) (car outlines))))
  (lispm-desktop-test--with-outline (list (cons '(500 . 300) nil)
                                          (cons '(0 . 0) '(drag-mouse-1 (nil) (nil))))
    (lispm-desktop-platinum-drag-outline 'window 'grow)
    (should (equal sizes (list (list 'window (car lispm-desktop-platinum-window-min-size)
                                     (cdr lispm-desktop-platinum-window-min-size)))))))

(ert-deftest lispm-desktop-test-track-ends-on-any-button ()
  "Any of the three buttons let go ends a drag, so that none sticks to the
pointer once every button is up; another button pressed on the way, or
the wheel, which X reports as buttons 4 and 5, does not end it."
  (dolist (release '((drag-mouse-1 (nil) (nil)) (mouse-2 (nil)) (drag-mouse-3 (nil) (nil))))
    (let ((script (list nil '(mouse-4 (nil)) '(down-mouse-3 (nil)) release)))
      (cl-letf (((symbol-function 'read-event)
                 (lambda (&rest _)
                   (if script (pop script) (error "The drag never ended")))))
        (should (equal (lispm-desktop-platinum-track #'ignore (lambda () '(10 . 10)) '(0 . 0))
                       (cons release '(10 . 10))))
        (should-not script)))))

(ert-deftest lispm-desktop-test-grow-box ()
  "The grow box is sixteen pixels square, outlined at top and left, ridged."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (box (lispm-desktop-platinum-draw-grow-box palette 16)))
    (should (equal (lispm-desktop-test--size box) '(16 . 16)))
    (cl-flet ((at (x y) (lispm-desktop-test--pixel box x y)))
      (should (equal (at 0 8) "#000000"))
      (should (equal (at 8 0) "#000000"))
      (should (equal (at 1 8) "#FFFFFF"))
      (should (equal (at 3 3) "#CCCCCC"))
      (should (equal (at 10 5) "#777777")))))

(ert-deftest lispm-desktop-test-header-strip ()
  "A window's header strip, under its title bar, is lit along its top,
platinum, and shaded along its bottom over a black line."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (strip (lispm-desktop-platinum-draw-header-strip palette 200 "3 items")))
    (should (equal (lispm-desktop-test--size strip) '(200 . 22)))
    (cl-flet ((at (x y) (lispm-desktop-test--pixel strip x y)))
      (should (equal (at 5 0) "#FFFFFF"))
      (should (equal (at 5 10) "#DDDDDD"))
      (should (equal (at 5 20) "#AAAAAA"))
      (should (equal (at 5 21) "#000000")))
    (should (dom-by-tag strip 'text))
    (should (eq (dom-tag (lispm-desktop-platinum-draw-header-strip
                          (lispm-desktop-test--dracula-palette) 200 "3 items"))
                'svg))))

(ert-deftest lispm-desktop-test-header-button ()
  "A header strip may open with a bevel button standing on its ground, six
pixels in; the rest of the strip keeps its label centred on the whole,
clear of the button."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (width (lispm-desktop-platinum-header-button-width "▲ home"))
         (button (lispm-desktop-platinum-draw-header-button palette "▲ home"))
         (pressed (lispm-desktop-platinum-draw-header-button palette "▲ home" 'pressed))
         (disabled (lispm-desktop-platinum-draw-header-button palette "▲" 'disabled)))
    (should (equal (lispm-desktop-test--size button) (cons width 22)))
    (cl-flet ((at (svg x y) (lispm-desktop-test--pixel svg x y)))
      (should (equal (at button 2 0) "#FFFFFF"))
      (should (equal (at button 2 10) "#DDDDDD"))
      (should (equal (at button 2 21) "#000000"))
      (should (equal (at button 6 2) "#666666"))
      (should (equal (at button 8 10) "#FFFFFF"))
      (should (equal (at button (1- width) 10) "#333333"))
      (should (equal (at button 10 18) "#333333"))
      (should (equal (at button 10 19) "#DDDDDD"))
      (should (equal (at pressed 6 10) "#111111"))
      (should (equal (at disabled 6 10) "#999999")))
    (should (dom-by-tag button 'text)))
  (let ((palette (lispm-desktop-test--platinum-palette)))
    (cl-flet ((label-x (svg) (dom-attr (car (dom-by-tag svg 'text)) 'x)))
      (should (= (label-x (lispm-desktop-platinum-draw-header-strip palette 200 "3 items" 100))
                 (- (label-x (lispm-desktop-platinum-draw-header-strip palette 300 "3 items")) 100)))
      (should (= (label-x (lispm-desktop-platinum-draw-header-strip palette 40 "3 items" 100)) 8)))))

(ert-deftest lispm-desktop-test-title-menu-from-keyboard ()
  "The title menu pops up under the mouse from a Command click, and from
the keyboard under the selected window's title."
  (let ((calls nil))
    (with-temp-buffer
      (setq-local lispm-desktop-platinum-title-menu-function
                  (lambda (_window) '((:label "Here" :action ignore))))
      (cl-letf (((symbol-function 'lispm-ui-menu)
                 (lambda (items &optional x y _align) (push (list items x y) calls))))
        (save-window-excursion
          (switch-to-buffer (current-buffer))
          (call-interactively #'lispm-desktop-platinum-title-menu)
          (lispm-desktop-platinum-title-menu (selected-window)))))
    (pcase-let ((`((,_ ,mouse-x ,mouse-y) (,items ,x ,y)) calls))
      (should (equal (plist-get (car items) :label) "Here"))
      (should (integerp x))
      (should (integerp y))
      (should-not mouse-x)
      (should-not mouse-y))))

(ert-deftest lispm-desktop-test-finder-path-menu ()
  "The Finder window counts its items in its header, and its title pops up
its folder's path, the folder first, each going there."
  (lispm-desktop-test--with-folder
    (unwind-protect
        (let ((root (file-name-as-directory folder)))
          (lispm-desktop-finder--go (expand-file-name "zeta" folder))
          (lispm-desktop-finder--in
            (should (eq lispm-desktop-platinum-title-menu-function #'lispm-desktop-finder--path-items))
            (should (equal header-line-format '(:eval (lispm-desktop-finder--header))))
            (let ((items (lispm-desktop-finder--path-items nil)))
              (should (equal (plist-get (car items) :label) "zeta"))
              (should (equal (plist-get (cadr items) :label) (lispm-desktop-finder--title root)))
              (funcall (plist-get (cadr items) :action)))
            (should (equal lispm-desktop-finder--directory root))))
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-finder-up-button ()
  "The Finder's header opens with a button naming the enclosing folder,
pressed to go there; at the top it is dimmed and does nothing."
  (lispm-desktop-test--with-folder
    (unwind-protect
        (let ((root (file-name-as-directory folder)))
          (lispm-desktop-finder--go (expand-file-name "zeta" folder))
          (lispm-desktop-finder--in
            (let* ((label (lispm-desktop-finder--up-label))
                   (button (lispm-desktop-finder--up-button label)))
              (should (equal (substring-no-properties label)
                             (concat "▲ " (lispm-desktop-finder--title root))))
              (should (eq (keymap-lookup (get-text-property 0 'keymap button)
                                         "<header-line> <down-mouse-1>")
                          #'lispm-desktop-finder--press-up)))
            (cl-letf (((symbol-function 'lispm-desktop-platinum-press)
                       (lambda (_position _pressed-p command) (funcall command))))
              (lispm-desktop-finder--press-up
               `(down-mouse-1 (,(selected-window) header-line (10 . 10) 0 nil nil (0 . 0) nil
                               (0 . 0) (0 . 0)))))
            (should (equal lispm-desktop-finder--directory root))
            (should (equal lispm-desktop-finder--selected "zeta")))
          (lispm-desktop-finder--go "/")
          (lispm-desktop-finder--in
            (should (equal (lispm-desktop-finder--up-label) "▲"))
            (should-not (get-text-property 0 'keymap (lispm-desktop-finder--up-button "▲")))))
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-control-strip-segments ()
  "The Control Strip's segments are 24 pixels tall in its own greys, each
parted from the next by a black line; a pressed module is darkened."
  (let ((palette (lispm-desktop-test--platinum-palette)))
    (dolist (kind '(collapse left right module tab))
      (should (equal (lispm-desktop-test--size (lispm-desktop-platinum-draw-strip-segment palette kind))
                     (cons (lispm-desktop-platinum-strip-segment-width kind) 24))))
    (let ((module (lispm-desktop-platinum-draw-strip-segment
                   palette 'module :menu t
                   :icon (expand-file-name "icons/os9/mail.svg" lispm-desktop-directory)))
          (pressed (lispm-desktop-platinum-draw-strip-segment palette 'module :state 'pressed))
          (disabled (lispm-desktop-platinum-draw-strip-segment palette 'left :state 'disabled)))
      (cl-flet ((at (svg x y) (lispm-desktop-test--pixel svg x y)))
        (should (equal (at module 10 0) "#000000"))
        (should (equal (at module 0 10) "#C0C0C0"))
        (should (equal (at module 1 10) "#FFFFFF"))
        (should (equal (at module 25 10) "#A0A0A0"))
        (should (equal (at module 26 10) "#808080"))
        (should (equal (at module 27 10) "#000000"))
        ;; The menu's triangle.
        (should (equal (at module 21 11) "#000000"))
        (should (equal (at pressed 10 12) "#808080"))
        (should (equal (at pressed 0 12) "#404040"))
        (should (equal (at disabled 0 12) "#808080")))
      (when (fboundp 'libxml-parse-xml-region)
        (should (dom-by-tag module 'svg))))))

(provide 'lispm-desktop-test-window-controls)
;;; lispm-desktop-test-window-controls.el ends here
