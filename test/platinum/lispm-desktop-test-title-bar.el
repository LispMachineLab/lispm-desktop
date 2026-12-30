;;; lispm-desktop-test-title-bar.el --- Title bar tests  -*- lexical-binding: t; -*-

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

;;;; Platinum

(defun lispm-desktop-test--box-in-corner-p (frame-width frame-height box)
  "Return non-nil when BOX, (X0 Y0 X1 Y1) in pixels, crosses a corner macOS
resizes a frame FRAME-WIDTH by FRAME-HEIGHT pixels from."
  (pcase-let ((`(,x0 ,y0 ,x1 ,y1) box))
    (seq-some (pcase-lambda (`(,side ,end . ,square))
                (let ((x (if (eq side 'left) 0 (- frame-width square)))
                      (y (if (eq end 'top) 0 (- frame-height square))))
                  (and (< x0 (+ x square)) (< x x1) (< y0 (+ y square)) (< y y1))))
              lispm-desktop-platinum-resize-corners)))

(defun lispm-desktop-test--outer-boxes (left right top margins)
  "Return the boxes nearest the ends of a title bar from LEFT to RIGHT, its
top at TOP, standing them at MARGINS: the close box and the last box, as
\(X0 Y0 X1 Y1) in pixels."
  (pcase-let ((s lispm-ui-title-box-size)
              (y (+ top lispm-desktop-platinum-box-top))
              (`(,lead . ,trail) margins))
    (list (list (+ left lead) y (+ left lead s) (+ y s))
          (list (- right trail s) y (- right trail) (+ y s)))))

(ert-deftest lispm-desktop-test-title-help-follows-the-window-and-look ()
  "A Win3 caption describes zoom, including when minimize is also available."
  (let* ((lispm-desktop-look 'win3)
         (lispm-ui-current-palette (lispm-desktop-test--theme-palette 'win3))
         (controls '(on on on)))
    (cl-letf (((symbol-function 'lispm-desktop-platinum--movable-p) #'always)
              ((symbol-function 'window-at-side-p) #'always))
      (let* ((bar (lispm-desktop-platinum-draw-title-bar 400 t nil "Notes" nil controls nil "Online"))
             (index (text-property-any 0 (length bar) 'keymap lispm-desktop-platinum-title-map bar))
             (help (get-text-property index 'help-echo bar)))
        (should (string-match-p "Online" help))
        (should (string-match-p "Drag to move" help))
        (should (string-match-p "Double-click to zoom or restore" help))
        (should-not (string-match-p "roll up" help))))
    (let ((lispm-desktop-look 'platinum))
      (cl-letf (((symbol-function 'lispm-desktop-platinum--movable-p) #'ignore))
        (let ((help (lispm-desktop-platinum-title-help nil controls)))
          (should (string-match-p "swap" help))
          (should (string-match-p "Double-click to roll up" help)))
        (should (string-match-p "zoom" (lispm-desktop-platinum-title-help nil '(on on nil))))
        (should-not (string-match-p "Double-click"
                                    (lispm-desktop-platinum-title-help nil '(on nil nil))))))))

(ert-deftest lispm-desktop-test-box-margins-clear-resize-corners ()
  "A title bar's outermost boxes stand clear of every corner macOS resizes
their frame from, and no further in than that takes, Mac OS 9's margin
the least.  A floating window's bar runs along its frame's top; rolled
up, the bar is the whole frame."
  (let ((margin lispm-ui-title-box-margin))
    (pcase-dolist (`(,geometry ,expected)
                   '(((400 300 0 400 0) (12 . 12))         ; a floating window
                     ((400 22 0 400 0) (12 . 15))          ; rolled up
                     ((400 300 0 400 8) (12 . 12))         ; the boxes' top row in the corners'
                     ((400 300 0 400 9) (3 . 3))           ; the boxes under the corners
                     ((400 300 5 390 0) (7 . 3))           ; the bar in from the frame's sides
                     ((1440 900 300 900 40) (3 . 3))))     ; a window amid the screen
      (pcase-let* ((`(,width ,height ,left ,right ,top) geometry)
                   (margins (apply #'lispm-desktop-platinum--box-margins geometry))
                   (`(,lead . ,trail) margins))
        (should (equal margins expected))
        (dolist (box (lispm-desktop-test--outer-boxes left right top margins))
          (should-not (lispm-desktop-test--box-in-corner-p width height box)))
        ;; A pixel further out, a box lies in a corner, unless it stood at
        ;; Mac OS 9's margin already.
        (pcase-let ((`(,close ,last) (lispm-desktop-test--outer-boxes
                                      left right top (cons (1- lead) (1- trail)))))
          (should (or (= lead margin) (lispm-desktop-test--box-in-corner-p width height close)))
          (should (or (= trail margin) (lispm-desktop-test--box-in-corner-p width height last))))))))

(ert-deftest lispm-desktop-test-resized-from-corners ()
  "macOS resizes an undecorated frame from its corners unless it is full
screen; a decorated frame, or one of another window system, it does not."
  (cl-flet ((resized (system parameters)
              (cl-letf (((symbol-function 'framep) (lambda (_) system))
                        ((symbol-function 'frame-parameter)
                         (lambda (_ parameter) (alist-get parameter parameters))))
                (lispm-desktop-platinum--resized-from-corners-p 'frame))))
    (should (resized 'ns '((undecorated . t))))
    (should (resized 'ns '((undecorated . t) (fullscreen . maximized))))
    (should-not (resized 'ns '((undecorated . t) (fullscreen . fullboth))))
    (should-not (resized 'ns nil))
    (should-not (resized 'x '((undecorated . t))))))

(ert-deftest lispm-desktop-test-window-box-margins ()
  "A window's title bar keeps Mac OS 9's margins unless the window system
resizes its frame from the corners; then they come of where the bar runs
in the frame, its right end before the window's divider and scroll bar."
  (let ((margin lispm-ui-title-box-margin))
    (should (equal (lispm-desktop-platinum-window-box-margins (selected-window))
                   (cons margin margin)))
    (cl-letf (((symbol-function 'lispm-desktop-platinum--resized-from-corners-p) #'always)
              ((symbol-function 'frame-native-width) (lambda (&optional _) 410))
              ((symbol-function 'frame-native-height) (lambda (&optional _) 300))
              ((symbol-function 'window-pixel-edges) (lambda (&optional _) '(0 0 410 300)))
              ((symbol-function 'window-right-divider-width) (lambda (&optional _) 4))
              ((symbol-function 'window-scroll-bar-width) (lambda (&optional _) 6)))
      ;; The bar ends ten pixels in from the frame's right, past where
      ;; the corner reaches less Mac OS 9's margin.
      (should (equal (lispm-desktop-platinum-window-box-margins (selected-window))
                     (cons 12 margin))))))

(defun lispm-desktop-test--bar-pieces (bar)
  "Return the pieces of title bar BAR in order, as (TARGET . WIDTH): TARGET
the box a piece is, or nil for the bar's ground, WIDTH its image's in
pixels."
  (mapcar (lambda (position)
            (let ((data (plist-get (cdr (get-text-property position 'display bar)) :data)))
              (cons (get-text-property position 'lispm-desktop-platinum-target bar)
                    (string-to-number
                     (dom-attr (with-temp-buffer
                                 (insert data)
                                 (libxml-parse-xml-region (point-min) (point-max)))
                               'width)))))
          (number-sequence 0 (1- (length bar)))))

(ert-deftest lispm-desktop-test-title-bar-stands-boxes-at-margins ()
  "A title bar stands its close box and its last box at the margins given,
its pieces filling its width."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (let* ((lispm-ui-current-palette (lispm-ui-derive-palette "#FFFFFF" "#000000"
                                                                                  "#777777" "#6363CE"))
         (s lispm-ui-title-box-size)
         (pieces (lispm-desktop-test--bar-pieces
                  (lispm-desktop-platinum-draw-title-bar 600 t nil "codex" nil '(on on on)
                                                          nil nil nil '(12 . 15)))))
    (should (= (apply #'+ (mapcar #'cdr pieces)) 600))
    (should (equal (seq-take pieces 2) `((nil . 12) (close . ,s))))
    (should (equal (last pieces 2) `((collapse . ,s) (nil . 15))))))

(ert-deftest lispm-desktop-test-boxes-draw ()
  "Every box kind draws, plain, modified and pressed, in Dracula too."
  (let ((palette (lispm-ui-derive-palette "#282a36" "#f8f8f2" "#6272a4" "#bd93f9")))
    (dolist (kind '(close zoom collapse))
      (should (eq (dom-tag (lispm-desktop-platinum-draw-box palette kind)) 'svg))
      (should (eq (dom-tag (lispm-desktop-platinum-draw-box palette kind t)) 'svg))
      (should (eq (dom-tag (lispm-desktop-platinum-draw-box palette kind nil t)) 'svg)))
    (should (eq (dom-tag (lispm-ui-draw-title-part palette 50 :active t :ridges '((0 . 49))))
                'svg))
    (should (eq (dom-tag (lispm-ui-draw-triangle palette t)) 'svg))))

(ert-deftest lispm-desktop-test-title-box-pixels ()
  "The close box is a recessed well round a dark frame, a bevel and a
square shaded from grey to white; the zoom and collapse boxes add their
glyphs; the bar is lit along its top, shaded along its bottom."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (close (lispm-desktop-platinum-draw-box palette 'close))
         (zoom (lispm-desktop-platinum-draw-box palette 'zoom))
         (collapse (lispm-desktop-platinum-draw-box palette 'collapse)))
    (should (equal (lispm-desktop-test--size close) '(13 . 21)))
    (cl-flet ((at (svg x y) (lispm-desktop-test--pixel svg x y)))
      (should (equal (at close 5 0) "#FFFFFF"))
      (should (equal (at close 5 1) "#CCCCCC"))
      (should (equal (at close 5 19) "#999999"))
      (should (equal (at close 5 20) "#000000"))
      (should (equal (at close 0 3) "#888888"))
      (should (equal (at close 12 15) "#FFFFFF"))
      (should (equal (at close 1 4) "#222222"))
      (should (equal (at close 2 5) "#FFFFFF"))
      (should (equal (at close 3 6) "#999999"))
      (should (equal (at close 9 12) "#FFFFFF"))
      (should (equal (at close 10 8) "#888888"))
      (should (equal (at zoom 7 6) "#222222"))
      (should (equal (at zoom 4 10) "#222222"))
      (should (equal (at collapse 6 8) "#222222"))
      (should (equal (at collapse 6 10) "#222222")))
    (let ((part (lispm-ui-draw-title-part palette 40 :active t :ridges '((2 . 30)))))
      (cl-flet ((at (x y) (lispm-desktop-test--pixel part x y)))
        ;; Six ridges, their ends engraved.
        (should (equal (at 2 3) "#FFFFFF"))
        (should (equal (at 2 4) "#CCCCCC"))
        (should (equal (at 3 4) "#777777"))
        (should (equal (at 30 4) "#777777"))
        (should (equal (at 30 3) "#CCCCCC"))
        (should (equal (at 10 13) "#FFFFFF"))
        (should (equal (at 10 15) "#CCCCCC"))))
    (let ((inactive (lispm-ui-draw-title-part palette 40)))
      (should (equal (lispm-desktop-test--pixel inactive 10 0) "#DDDDDD"))
      (should (equal (lispm-desktop-test--pixel inactive 10 20) "#555555")))))

(ert-deftest lispm-desktop-test-window-controls ()
  "A lone window zooms but cannot roll up; a side window only closes."
  (save-window-excursion
    (delete-other-windows)
    (should (equal (lispm-desktop-platinum-window-controls (selected-window)) '(on on nil)))
    (let ((below (split-window-below)))
      (should (equal (lispm-desktop-platinum-window-controls below) '(on on on))))
    (let ((side (display-buffer-in-side-window (get-buffer-create " lispm-desktop-test-side")
                                               '((side . left)))))
      (should (equal (lispm-desktop-platinum-window-controls side) '(on nil nil))))))

(ert-deftest lispm-desktop-test-chrome-controls ()
  "Chrome, such as the browser's address window, only closes, and its close
box runs the buffer's own close function."
  (save-window-excursion
    (delete-other-windows)
    (let ((chrome (split-window-below))
          (closed nil))
      (set-window-parameter chrome 'lispm-desktop-chrome t)
      (should (equal (lispm-desktop-platinum-window-controls chrome) '(on nil nil)))
      (with-temp-buffer
        (setq-local lispm-desktop-platinum-box-functions (list :close (lambda (window) (setq closed window))))
        (set-window-buffer chrome (current-buffer))
        (lispm-desktop-platinum-close-window chrome)
        (should (eq closed chrome))
        (should (buffer-live-p (current-buffer)))))))

(defun lispm-desktop-test--menu-bar-titles ()
  "Return the keys of the menu bar's left end."
  (mapcar #'car (lispm-desktop-platinum-menu-bar)))

(provide 'lispm-desktop-test-title-bar)
;;; lispm-desktop-test-title-bar.el ends here
