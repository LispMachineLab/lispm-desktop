;;; lispm-desktop-test-icons-and-drag.el --- Icons and drag tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-desktop-darkens-selected-icons ()
  "A selected icon is its SVG with every colour halved."
  (should (equal (lispm-desktop--darken "<rect fill=\"#FF8040\"/><rect fill=\"#000000\"/>")
                 "<rect fill=\"#7F4020\"/><rect fill=\"#000000\"/>")))

(ert-deftest lispm-desktop-test-desktop-items ()
  "The browser's icon shows where the browser can run; the Trash is last."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
    (should (equal (mapcar #'car (lispm-desktop--items))
                   '(home editor applications store control-panels trash))))
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'always))
    (should (equal (mapcar #'car (lispm-desktop--items))
                   '(home editor browser applications store control-panels trash)))))

(ert-deftest lispm-desktop-test-desktop-icons-stand-where-put ()
  "Icons with no place stand in the column at the right edge, the Trash in
the bottom corner; one put elsewhere stands there, measured from the edges
nearest it, kept whole on the desktop; the others keep to free cells."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
            ((symbol-function 'lispm-desktop--font) (lambda () '("Geneva" 12 10))))
    (pcase-let ((`(,cell-width . ,cell-height) (lispm-desktop--cell-size)))
      (let ((lispm-desktop-icon-places nil))
        (let ((layout (lispm-desktop--layout 800 600)))
          (should (equal (mapcar #'cdr layout)
                         `((,(- 800 lispm-desktop-margin cell-width) ,lispm-desktop-margin)
                           (,(- 800 lispm-desktop-margin cell-width)
                            ,(+ lispm-desktop-margin cell-height lispm-desktop-gap))
                           (,(- 800 lispm-desktop-margin cell-width)
                            ,(+ lispm-desktop-margin (* 2 (+ cell-height lispm-desktop-gap))))
                           (,(- 800 lispm-desktop-margin cell-width)
                            ,(+ lispm-desktop-margin (* 3 (+ cell-height lispm-desktop-gap))))
                           (,(- 800 lispm-desktop-margin cell-width)
                            ,(+ lispm-desktop-margin (* 4 (+ cell-height lispm-desktop-gap))))
                           (,(- 800 lispm-desktop-margin cell-width)
                            ,(- 600 lispm-desktop-margin cell-height)))))))
      ;; Home put at the top left; Emacs keeps its cell, the second.
      (let ((lispm-desktop-icon-places '((home :left 20 :top 30))))
        (let ((layout (lispm-desktop--layout 800 600)))
          (should (equal (cdr (seq-find (lambda (entry) (eq (car (car entry)) 'home)) layout))
                         '(20 30)))
          (should (equal (nth 2 (seq-find (lambda (entry) (eq (car (car entry)) 'editor)) layout))
                         lispm-desktop-margin))))
      ;; An icon put on Emacs's cell pushes it down the column.
      (let ((lispm-desktop-icon-places `((home :right ,lispm-desktop-margin :top ,lispm-desktop-margin)
                                         (trash :right ,lispm-desktop-margin :top ,lispm-desktop-margin))))
        (should (> (nth 2 (seq-find (lambda (entry) (eq (car (car entry)) 'editor))
                                    (lispm-desktop--layout 800 600)))
                   lispm-desktop-margin)))
      ;; A place past the edge is kept whole on the desktop.
      (should (equal (lispm-desktop--place-xy '(:left 2000 :top -5) 800 600)
                     (cons (- 800 cell-width) 0)))
      ;; Measured from the nearest edges, so it follows them.
      (should (equal (lispm-desktop--xy-place 700 500 800 600)
                     (list :right (- 800 700 cell-width) :bottom (- 600 500 cell-height))))
      (should (equal (lispm-desktop--xy-place 10 20 800 600) '(:left 10 :top 20)))
      (should (equal (lispm-desktop--place-xy (lispm-desktop--xy-place 700 20 800 600) 1000 600)
                     '(900 . 20))))))

(ert-deftest lispm-desktop-test-desktop-drop-keeps-the-others ()
  "Dropping an icon keeps every other where it stands and saves them all."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
            ((symbol-function 'lispm-desktop--font) (lambda () '("Geneva" 12 10)))
            ((symbol-function 'window-body-width) (lambda (&rest _) 800))
            ((symbol-function 'window-body-height) (lambda (&rest _) 601))
            ((symbol-function 'lispm-desktop--render) #'ignore)
            ((symbol-function 'customize-save-variable)
             (lambda (variable value) (set variable value))))
    (let ((lispm-desktop-icon-places nil)
          (pitch (+ (cdr (lispm-desktop--cell-size)) lispm-desktop-gap)))
      ;; Dropped near the top left, it lands on the grid cell nearest.
      (lispm-desktop--drop 'home 100 120 nil)
      (should (equal (alist-get 'home lispm-desktop-icon-places)
                     (list :left (+ lispm-desktop-margin lispm-desktop-column)
                           :top (+ lispm-desktop-margin (* 2 pitch)))))
      (should (equal (alist-get 'editor lispm-desktop-icon-places)
                     (lispm-desktop--xy-place (- 800 lispm-desktop-margin lispm-desktop-column)
                                              (+ lispm-desktop-margin pitch)
                                              800 600)))
      ;; Dropped on Emacs's cell, it takes the free cell nearest instead.
      (lispm-desktop--drop 'home (- 800 lispm-desktop-margin lispm-desktop-column)
                           (+ lispm-desktop-margin pitch 5) nil)
      (let ((home (lispm-desktop--place-xy (alist-get 'home lispm-desktop-icon-places) 800 600))
            (editor (lispm-desktop--place-xy (alist-get 'editor lispm-desktop-icon-places) 800 600)))
        (should-not (equal home editor))
        (should (lispm-desktop--cell-free-p home (list (list (car editor) (cdr editor))))))
      ;; Near the bottom right corner, it lines up with the Trash's row.
      (lispm-desktop--drop 'home (- 800 200) (- 600 lispm-desktop-margin 60) nil)
      (should (equal (plist-get (alist-get 'home lispm-desktop-icon-places) :bottom)
                     lispm-desktop-margin))
      (should (zerop (mod (- (plist-get (alist-get 'home lispm-desktop-icon-places) :right)
                             lispm-desktop-margin)
                          lispm-desktop-column)))
      (lispm-desktop-arrange-icons)
      (should-not lispm-desktop-icon-places))))

(ert-deftest lispm-desktop-test-desktop-drag-survives-empty-reads ()
  "Reads that come back empty, as the mouse is looked at between moves, do
not end the drag, nor do moves Emacs reports: the icon is still dropped
where it is let go."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
            ((symbol-function 'lispm-desktop--font) (lambda () '("Geneva" 12 10)))
            ((symbol-function 'window-body-width) (lambda (&rest _) 800))
            ((symbol-function 'window-body-height) (lambda (&rest _) 601))
            ((symbol-function 'window-inside-pixel-edges) (lambda (&rest _) '(0 0 800 601)))
            ((symbol-function 'lispm-desktop--copy-frames) (lambda (&rest _) '(icon . name)))
            ((symbol-function 'lispm-desktop--place-copy) #'ignore)
            ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
            ((symbol-function 'lispm-desktop--render) #'ignore)
            ((symbol-function 'customize-save-variable)
             (lambda (variable value) (set variable value))))
    (let* ((lispm-desktop-icon-places nil)
           (cell (lispm-desktop--cell-at 'home nil))
           (press (cons (+ (car cell) 40) (+ (cadr cell) 16)))
           (reads 0)
           (pointer press)
           (unread-command-events nil))
      (cl-letf (((symbol-function 'lispm-desktop--pointer) (lambda (_) pointer))
                ((symbol-function 'read-event)
                 (lambda (&rest _)
                   (setq reads (1+ reads))
                   (cond ((> reads 10) '(drag-mouse-1 (nil) (nil)))
                         ;; Every other read times out with nothing.
                         ((cl-oddp reads)
                          (setq pointer (cons (- (car pointer) 20) (+ (cdr pointer) 10)))
                          nil)
                         (t '(mouse-movement (nil)))))))
        (should (lispm-desktop--drag 'home nil press)))
      (should (equal (alist-get 'home lispm-desktop-icon-places)
                     (lispm-desktop--snap (- (car cell) 100) (+ (cadr cell) 50) 800 600
                                          (mapcar #'cdr (seq-remove
                                                         (lambda (entry) (eq (car (car entry)) 'home))
                                                         (lispm-desktop--layout 800 600))))))
      (should-not unread-command-events))))

(ert-deftest lispm-desktop-test-desktop-copy-follows-the-pointer ()
  "The dragged copy follows the pointer pixel by pixel, keeping it where it
grabbed the icon, and only the drop snaps the icon to the grid; Escape
gives the drag up, the icon left where it was."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
            ((symbol-function 'lispm-desktop--font) (lambda () '("Geneva" 12 10)))
            ((symbol-function 'window-body-width) (lambda (&rest _) 800))
            ((symbol-function 'window-body-height) (lambda (&rest _) 601))
            ((symbol-function 'window-inside-pixel-edges) (lambda (&rest _) '(0 0 800 601)))
            ((symbol-function 'lispm-desktop--copy-frames) (lambda (&rest _) '(icon . name)))
            ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
            ((symbol-function 'lispm-desktop--render) #'ignore)
            ((symbol-function 'customize-save-variable)
             (lambda (variable value) (set variable value))))
    (let* ((lispm-desktop-icon-places nil)
           (cell (lispm-desktop--cell-at 'home nil))
           (press (cons (+ (car cell) 40) (+ (cadr cell) 16)))
           (pointer press)
           (script nil)
           (placed nil)
           (unread-command-events nil))
      (cl-letf (((symbol-function 'lispm-desktop--pointer) (lambda (_) pointer))
                ((symbol-function 'lispm-desktop--place-copy)
                 (lambda (_frames _key x y _window) (push (cons x y) placed)))
                ((symbol-function 'read-event)
                 (lambda (&rest _)
                   (pcase-let ((`(,dx ,dy . ,event) (pop script)))
                     (setq pointer (cons (+ (car press) dx) (+ (cdr press) dy)))
                     event))))
        ;; A jitter shows no copy; then the copy goes wherever the pointer
        ;; does, by the pixel.
        (setq script '((-3 2) (-57 23) (-101 47) (-101 47 drag-mouse-1 (nil) (nil))))
        (should (lispm-desktop--drag 'home nil press))
        (should (equal placed (list (cons (- (car cell) 101) (+ (cadr cell) 47))
                                    (cons (- (car cell) 57) (+ (cadr cell) 23)))))
        ;; Let go, the icon is put on the grid cell nearest.
        (let ((saved (lispm-desktop--place-xy (alist-get 'home lispm-desktop-icon-places) 800 600)))
          (should (equal (lispm-desktop--xy-place (car saved) (cdr saved) 800 600)
                         (lispm-desktop--snap (- (car cell) 101) (+ (cadr cell) 47) 800 600
                                              (mapcar #'cdr (seq-remove
                                                             (lambda (entry) (eq (car (car entry)) 'home))
                                                             (lispm-desktop--layout 800 600))))))
          (should-not (equal saved (car placed)))
          ;; Escape, and nothing more moves.
          (setq placed nil
                script '((-30 40) (-30 40 . 27)))
          (lispm-desktop--drag 'home nil press)
          (should placed)
          (should (equal (lispm-desktop--place-xy (alist-get 'home lispm-desktop-icon-places) 800 600)
                         saved)))))))

(ert-deftest lispm-desktop-test-desktop-right-click-menu ()
  "A right click on the desktop offers Arrange Icons and the picture; on an
icon, Open first."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
    (let ((shown nil)
          (key nil)
          (lispm-desktop-icon-places '((home :left 10 :top 10))))
      (cl-letf (((symbol-function 'lispm-desktop--press-select)
                 (lambda (_) (with-current-buffer (lispm-desktop-buffer)
                               (setq lispm-desktop--selected key))))
                ((symbol-function 'lispm-desktop-popup-frame-xy) (lambda (_) '(0 . 0)))
                ((symbol-function 'lispm-ui-menu) (lambda (items &rest _) (setq shown items))))
        (lispm-desktop-context-menu nil)
        (should (equal (plist-get (car shown) :label) "Arrange Icons"))
        (should (plist-get (car shown) :enabled))
        (setq key 'home)
        (lispm-desktop-context-menu nil)
        (should (equal (plist-get (car shown) :label) "Open"))
        (should (member "Desktop Picture…"
                        (mapcar (lambda (item) (and (consp item) (plist-get item :label))) shown)))))))

;; An application of the desktop's test, opened by an alias.
(defmacro lispm-desktop-test--with-alias-apps (&rest body)
  "Run BODY with applications Calculator, of a large icon, and Plain, of
none, and no alias on the desktop, Customize only setting what it saves."
  (declare (indent 0))
  `(let ((lispm-desktop-apps (append lispm-desktop-apps
                                     (list (list 'calculator :name "Calculator" :icon "lispm"
                                                 :large-icon "applications-32" :activate #'ignore)
                                           (list 'plain :name "Plain" :icon "lispm" :activate #'ignore))))
         (lispm-desktop-aliases nil)
         (lispm-desktop-icon-places nil)
         (inhibit-message t))
     (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
               ((symbol-function 'lispm-desktop--font) (lambda () '("Geneva" 12 10)))
               ((symbol-function 'customize-save-variable)
                (lambda (variable value &rest _) (set variable value))))
       (with-current-buffer (lispm-desktop-buffer)
         (setq lispm-desktop--selected nil))
       ,@body)))

(ert-deftest lispm-desktop-test-desktop-aliases ()
  "An alias of an application with a large icon is made on the desktop
once, selected, and stands before the Trash, named as its application, in
italics, opening it; none is made of an application the desktop has an
icon of, as Emacs, or of one without a large icon.  Taken off the
desktop, it leaves no place behind, and the application stays."
  (lispm-desktop-test--with-alias-apps
    (let ((opened nil))
      (setf (plist-get (alist-get 'calculator lispm-desktop-apps) :activate)
            (lambda () (setq opened t)))
      (should (lispm-desktop-alias-possible-p 'calculator))
      (should-not (lispm-desktop-alias-possible-p 'editor))
      (should-not (lispm-desktop-alias-possible-p 'plain))
      (should-error (lispm-desktop-make-alias 'editor) :type 'user-error)
      (should-error (lispm-desktop-make-alias 'plain) :type 'user-error)
      (lispm-desktop-make-alias 'calculator)
      (should (equal lispm-desktop-aliases '(calculator)))
      (should (eq (buffer-local-value 'lispm-desktop--selected (lispm-desktop-buffer)) 'calculator))
      (should-not (lispm-desktop-alias-possible-p 'calculator))
      (should-error (lispm-desktop-make-alias 'calculator) :type 'user-error)
      (should (equal (mapcar #'car (lispm-desktop--items))
                     '(home editor applications store control-panels calculator trash)))
      (let ((spec (lispm-desktop--item 'calculator)))
        (should (equal (lispm-desktop--item-label spec) "Calculator"))
        (should (equal (lispm-desktop--item-help spec) "An alias of Calculator"))
        (should (equal (lispm-desktop--item-icon spec) "applications-32"))
        (should (string-search "font-style=\"italic\""
                               (lispm-desktop--draw-icon (plist-put (copy-sequence spec) :label "Calculator")
                                                         0 0 nil 60 "Geneva" 12 10)))
        (should-not (string-search "italic" (lispm-desktop--draw-icon
                                             (plist-put (copy-sequence (lispm-desktop--item 'home)) :label "Home")
                                             0 0 nil 60 "Geneva" 12 10))))
      (lispm-desktop-open)
      (should opened)
      ;; Shown, as the Application menu lists it, or not, it has its
      ;; alias; no longer an application, it has none.
      (setf (plist-get (alist-get 'calculator lispm-desktop-apps) :visible) #'ignore)
      (should (assq 'calculator (lispm-desktop--items)))
      (let ((lispm-desktop-apps (seq-remove (lambda (app) (eq (car app) 'calculator)) lispm-desktop-apps)))
        (should-not (assq 'calculator (lispm-desktop--items))))
      ;; Taken off from its menu, or with Command-Delete.
      (setq lispm-desktop-icon-places '((calculator :left 10 :top 10) (home :left 100 :top 10)))
      (with-current-buffer (lispm-desktop-buffer)
        (setq lispm-desktop--selected 'home))
      (should-error (lispm-desktop-remove-from-desktop) :type 'user-error)
      (with-current-buffer (lispm-desktop-buffer)
        (setq lispm-desktop--selected 'calculator))
      (should (eq (keymap-lookup lispm-desktop-mode-map "M-DEL") 'lispm-desktop-remove-from-desktop))
      (lispm-desktop-remove-from-desktop)
      (should-not lispm-desktop-aliases)
      (should (equal lispm-desktop-icon-places '((home :left 100 :top 10))))
      (should-not (buffer-local-value 'lispm-desktop--selected (lispm-desktop-buffer)))
      (should (assq 'calculator lispm-desktop-apps)))))

(ert-deftest lispm-desktop-test-desktop-alias-read-from-the-keyboard ()
  "M-x lispm-desktop-make-alias offers the applications an alias can be
made of, by name."
  (lispm-desktop-test--with-alias-apps
    (let ((offered nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt names &rest _)
                   (setq offered (mapcar #'car names))
                   "Calculator")))
        (should (eq (lispm-desktop--read-app "Alias: ") 'calculator)))
      (should (equal offered '("Calculator")))
      (setq lispm-desktop-aliases '(calculator))
      (should-error (lispm-desktop--read-app "Alias: ") :type 'user-error))))

(ert-deftest lispm-desktop-test-desktop-alias-menus ()
  "An alias's right-click menu offers to take it off the desktop, after
Open; so does the File menu, in place of Move to Trash."
  (lispm-desktop-test--with-alias-apps
    (setq lispm-desktop-aliases '(calculator))
    (let ((shown nil)
          (lispm-desktop-finder--had-focus nil))
      (cl-letf (((symbol-function 'lispm-desktop--press-select) #'ignore)
                ((symbol-function 'lispm-desktop-popup-frame-xy) (lambda (_) '(0 . 0)))
                ((symbol-function 'lispm-ui-menu) (lambda (items &rest _) (setq shown items)))
                ((symbol-function 'lispm-desktop-finder-shown-p) #'ignore))
        (cl-flet ((labels (items) (mapcar (lambda (item) (and (consp item) (plist-get item :label))) items)))
          (with-current-buffer (lispm-desktop-buffer)
            (setq lispm-desktop--selected 'home))
          (lispm-desktop-context-menu nil)
          (should-not (member "Remove from Desktop" (labels shown)))
          (should (member "Move to Trash" (labels (lispm-desktop--file-items))))
          (with-current-buffer (lispm-desktop-buffer)
            (setq lispm-desktop--selected 'calculator))
          (lispm-desktop-context-menu nil)
          (should (equal (seq-take (labels shown) 2) '("Open" "Remove from Desktop")))
          (should (equal (plist-get (nth 1 shown) :action) 'lispm-desktop-remove-from-desktop))
          (should (member "Remove from Desktop" (labels (lispm-desktop--file-items))))
          (should-not (member "Move to Trash" (labels (lispm-desktop--file-items))))
          (should (member "Calculator" (labels (lispm-desktop--file-items)))))))))

(ert-deftest lispm-desktop-test-desktop-column-goes-on-to-the-left ()
  "Icons with no place that would run past the Trash, as aliases made one
after another, go on in the next column to the left; the Trash keeps its
corner and no two icons share a cell."
  (lispm-desktop-test--with-alias-apps
    (setq lispm-desktop-apps
          (append lispm-desktop-apps
                  (mapcar (lambda (n) (list (intern (format "app%d" n)) :name (format "App %d" n)
                                            :large-icon "applications-32" :activate #'ignore))
                          '(1 2 3 4))))
    (setq lispm-desktop-aliases '(calculator app1 app2 app3 app4))
    (pcase-let* ((`(,cell-width . ,cell-height) (lispm-desktop--cell-size))
                 (pitch (+ cell-height lispm-desktop-gap))
                 ;; Five cells high.
                 (height (+ (* 2 lispm-desktop-margin) (* 5 pitch) (- lispm-desktop-gap)))
                 (layout (lispm-desktop--layout 800 height))
                 (cells (mapcar #'cdr layout))
                 (right (- 800 lispm-desktop-margin cell-width)))
      (should (= (lispm-desktop--rows height) 5))
      (should (= (length layout) 11))
      (should (equal (length (delete-dups (copy-sequence cells))) 11))
      (should (equal (alist-get 'trash (mapcar (lambda (entry) (cons (car (car entry)) (cdr entry))) layout))
                     (list right (- height lispm-desktop-margin cell-height))))
      ;; The first column holds four above the Trash; the rest go left.
      (should (= (seq-count (lambda (cell) (= (car cell) right)) cells) 5))
      (should (= (seq-count (lambda (cell) (= (car cell) (- right cell-width))) cells) 5))
      (should (= (seq-count (lambda (cell) (= (car cell) (- right (* 2 cell-width)))) cells) 1))
      (should (seq-every-p (lambda (cell) (<= 0 (cadr cell) (- height cell-height))) cells))
      ;; A desktop higher by less than a cell and its gap holds no more
      ;; above the Trash: the next would come closer to it than the gap.
      (let* ((height (+ height (- pitch (/ lispm-desktop-gap 2))))
             (cells (mapcar #'cdr (lispm-desktop--layout 800 height))))
        (should (= (lispm-desktop--rows height) 5))
        (should (= (seq-count (lambda (cell) (= (car cell) right)) cells) 5))
        (pcase-dolist (`(,x ,y) cells)
          (pcase-dolist (`(,ox ,oy) cells)
            (when (and (= x ox) (/= y oy))
              (should (>= (abs (- y oy)) pitch)))))))))

(ert-deftest lispm-desktop-test-desktop-alias-dragged-to-the-trash ()
  "An alias let go on the Trash leaves the desktop, the Trash drawn
selected while the pointer is on it; the desktop's own icons are only
moved, and an alias let go elsewhere is put on the grid."
  (lispm-desktop-test--with-alias-apps
    (setq lispm-desktop-aliases '(calculator))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 800))
              ((symbol-function 'window-body-height) (lambda (&rest _) 601))
              ((symbol-function 'window-inside-pixel-edges) (lambda (&rest _) '(0 0 800 601)))
              ((symbol-function 'lispm-desktop--copy-frames) (lambda (&rest _) '(icon . name)))
              ((symbol-function 'lispm-desktop--place-copy) #'ignore)
              ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
              ((symbol-function 'lispm-desktop--render) #'ignore))
      (let* ((cell (lispm-desktop--cell-at 'calculator nil))
             (press (cons (+ (car cell) 40) (+ (cadr cell) 16)))
             (trash (lispm-desktop--cell-at 'trash nil))
             (pointer press)
             (script nil)
             (selected nil)
             (unread-command-events nil))
        (cl-letf (((symbol-function 'lispm-desktop--pointer) (lambda (_) pointer))
                  ((symbol-function 'lispm-desktop--trash-at-p)
                   (lambda (x y _) (and (<= (car trash) x (+ (car trash) lispm-desktop-column))
                                        (<= (cadr trash) y (+ (cadr trash) 40)))))
                  ((symbol-function 'lispm-desktop--select) (lambda (key) (push key selected)))
                  ((symbol-function 'read-event)
                   (lambda (&rest _)
                     (pcase-let ((`(,x ,y . ,event) (pop script)))
                       (setq pointer (cons x y))
                       event))))
          (let ((over (cons (+ (car trash) 40) (+ (cadr trash) 16))))
            ;; Over the Trash and away again: put on the grid.
            (setq script `((,(car press) ,(+ (cdr press) 30))
                           (,(car over) ,(cdr over))
                           (,(- (car over) 300) ,(cdr over))
                           (,(- (car over) 300) ,(cdr over) drag-mouse-1 (nil) (nil))))
            (should (lispm-desktop--drag 'calculator nil press))
            (should (equal selected '(calculator trash)))
            (should (equal lispm-desktop-aliases '(calculator)))
            (should (assq 'calculator lispm-desktop-icon-places))
            ;; Given up over the Trash: it stays, selected again.
            (setq selected nil
                  script `((,(car over) ,(cdr over)) (,(car over) ,(cdr over) . 27)))
            (lispm-desktop--drag 'calculator nil press)
            (should (equal selected '(calculator trash)))
            (should (equal lispm-desktop-aliases '(calculator)))
            ;; Let go on the Trash: gone, and so is its place.
            (setq selected nil
                  press (let ((cell (lispm-desktop--cell-at 'calculator nil)))
                          (cons (+ (car cell) 40) (+ (cadr cell) 16)))
                  script `((,(car over) ,(cdr over)) (,(car over) ,(cdr over) drag-mouse-1 (nil) (nil))))
            (should (lispm-desktop--drag 'calculator nil press))
            (should-not lispm-desktop-aliases)
            (should-not (assq 'calculator lispm-desktop-icon-places))
            ;; The desktop's own icons never select the Trash.
            (setq selected nil
                  press (let ((cell (lispm-desktop--cell-at 'home nil)))
                          (cons (+ (car cell) 40) (+ (cadr cell) 16)))
                  script `((,(car over) ,(cdr over)) (,(car over) ,(cdr over) drag-mouse-1 (nil) (nil))))
            (lispm-desktop--drag 'home nil press)
            (should-not selected)
            (should (assq 'home lispm-desktop-icon-places))))))))

;; A right press used to select the icon by way of the left press, which
;; dragged it until the left button rose: the copy stuck to the pointer.
(ert-deftest lispm-desktop-test-desktop-right-press-never-drags ()
  "A right press on an icon selects it and pops up its menu at once, and
never drags it; a double click's release opens the icon once, nor drags."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
    (let ((selected nil)
          (dragged nil)
          (menus 0)
          (opened 0)
          (lispm-desktop--last-click nil)
          (lispm-desktop-finder--had-focus t))
      (cl-letf (((symbol-function 'select-window) #'ignore)
                ((symbol-function 'lispm-desktop-apps-set-frontmost) #'ignore)
                ((symbol-function 'lispm-desktop--item-at) (lambda (_) 'home))
                ((symbol-function 'lispm-desktop--select) (lambda (key) (setq selected key)))
                ((symbol-function 'lispm-desktop--drag) (lambda (&rest _) (setq dragged t)))
                ((symbol-function 'lispm-desktop-popup-frame-xy) (lambda (_) '(0 . 0)))
                ((symbol-function 'lispm-desktop--menu) (lambda (&rest _) (setq menus (1+ menus))))
                ((symbol-function 'lispm-desktop-open) (lambda () (setq opened (1+ opened)))))
        (lispm-desktop-context-menu '(down-mouse-3 (nil 1 (40 . 16) 0)))
        (should (eq selected 'home))
        (should (= menus 1))
        (should-not dragged)
        (should-not lispm-desktop-finder--had-focus)
        ;; The first click of a double click, then the second's release.
        (setq lispm-desktop--last-click (list 'home (float-time) '(40 . 16)))
        (lispm-desktop-mouse-open '(double-mouse-1 (nil 1 (40 . 16) 0)))
        (should (= opened 1))
        (should-not lispm-desktop--last-click)
        (should-not dragged)))))

(ert-deftest lispm-desktop-test-desktop-double-click-opens-not-drags ()
  "A double click opens the icon, even when its first click strayed a few
pixels; a press let go after a jitter is a click, and a drop back on the
icon's own cell saves nothing."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
            ((symbol-function 'lispm-desktop--font) (lambda () '("Geneva" 12 10)))
            ((symbol-function 'window-body-width) (lambda (&rest _) 800))
            ((symbol-function 'window-body-height) (lambda (&rest _) 601))
            ((symbol-function 'window-inside-pixel-edges) (lambda (&rest _) '(0 0 800 601)))
            ((symbol-function 'lispm-desktop--copy-frames) (lambda (&rest _) '(icon . name)))
            ((symbol-function 'lispm-desktop--place-copy) #'ignore)
            ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
            ((symbol-function 'lispm-desktop--render) #'ignore))
    (let* ((lispm-desktop-icon-places nil)
           (lispm-desktop--last-click nil)
           (saved nil)
           (opened nil)
           (cell (lispm-desktop--cell-at 'home nil))
           (press (cons (+ (car cell) 40) (+ (cadr cell) 16)))
           (pointer press)
           (moves nil)
           (unread-command-events nil))
      (cl-letf (((symbol-function 'customize-save-variable)
                 (lambda (variable value) (setq saved t) (set variable value)))
                ((symbol-function 'lispm-desktop-open) (lambda () (setq opened t)))
                ((symbol-function 'select-window) #'ignore)
                ((symbol-function 'lispm-desktop-apps-set-frontmost) #'ignore)
                ((symbol-function 'lispm-desktop--select) #'ignore)
                ((symbol-function 'lispm-desktop--item-at) (lambda (_) 'home))
                ((symbol-function 'lispm-desktop--pointer) (lambda (_) pointer))
                ((symbol-function 'read-event)
                 (lambda (&rest _)
                   (if moves
                       (progn (setq pointer (pop moves)) nil)
                     '(mouse-1 (nil))))))
        (let ((event `(down-mouse-1 (nil 1 ,press 0))))
          ;; A first click that jitters 3 and 4 pixels is a click.
          (setq moves (list (cons (+ (car press) 3) (+ (cdr press) 4))))
          (lispm-desktop-mouse-select event)
          (should-not saved)
          (should (eq (car lispm-desktop--last-click) 'home))
          ;; The second press, quick and close by, opens without dragging.
          (setq moves (list (cons (+ (car press) 40) (cdr press))))
          (lispm-desktop-mouse-select event)
          (should opened)
          (should-not saved)
          (should moves)
          ;; A drag that comes back to the icon's own cell saves nothing.
          (setq moves (list (cons (+ (car press) 10) (+ (cdr press) 9)))
                opened nil)
          (lispm-desktop-mouse-select event)
          (should-not opened)
          (should-not saved))))))

;; A press of the mouse at the start of a drag, for the tests.
(defvar lispm-desktop-test--press '(100 . 100))

(ert-deftest lispm-desktop-test-desktop-drag-to-trash ()
  "An item dragged out of a window over the desktop is let go on the Trash
when the pointer is on it, the Trash drawn selected meanwhile and the
icon selected before selected again after; let go elsewhere, given up
with Escape, or only clicked, it is not."
  (let* ((pointer lispm-desktop-test--press)
         (script nil)
         (selected nil)
         (placed nil))
    (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) 'desktop-window))
              ((symbol-function 'lispm-desktop--pointer) (lambda (_) pointer))
              ((symbol-function 'lispm-desktop--trash-at-p) (lambda (x _y _window) (> x 700)))
              ((symbol-function 'lispm-desktop--select) (lambda (key) (push key selected)))
              ((symbol-function 'lispm-desktop--copy-frames) (lambda (&rest _) '(icon . name)))
              ((symbol-function 'lispm-desktop--place-copy)
               (lambda (_frames _label x y _window) (push (cons x y) placed)))
              ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
              ((symbol-function 'read-event)
               (lambda (&rest _)
                 (pcase-let ((`(,dx ,dy . ,event) (pop script)))
                   (setq pointer (cons (+ (car lispm-desktop-test--press) dx) (+ (cdr lispm-desktop-test--press) dy)))
                   event))))
      (with-current-buffer (lispm-desktop-buffer)
        (setq lispm-desktop--selected 'home))
      ;; A click, the mouse barely moved: no copy, nothing let go.
      (setq script '((2 1 mouse-1 (nil))))
      (should-not (lispm-desktop-drag-to-trash "document-32" "notes.org"))
      (should-not placed)
      ;; Onto the Trash: the copy follows, its icon under the pointer.
      (setq script '((300 0) (650 20) (650 20 drag-mouse-1 (nil) (nil))))
      (should (lispm-desktop-drag-to-trash "document-32" "notes.org"))
      (should (equal (car placed) (cons (- 750 40) (- 120 16))))
      (should (equal selected '(home trash)))
      ;; Elsewhere, or given up on the Trash: not let go there.
      (setq script '((300 0) (300 0 drag-mouse-1 (nil) (nil))) selected nil)
      (should-not (lispm-desktop-drag-to-trash "document-32" "notes.org"))
      (should-not selected)
      (setq script '((650 20) (650 20 . escape)))
      (should-not (lispm-desktop-drag-to-trash "document-32" "notes.org"))
      (should (equal selected '(home trash))))
    (kill-buffer lispm-desktop-buffer-name)))

(ert-deftest lispm-desktop-test-desktop-draws-the-dragged-copy ()
  "The dragged copy is the icon alone and its name inverted, as Mac OS 9's
drag image was, no piece of the desktop about them; the icon stands
centred at the top of its cell, its name under it."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
            ((symbol-function 'lispm-desktop--font) (lambda () '("Geneva" 12 10)))
            ((symbol-function 'string-pixel-width) (lambda (&rest _) 40)))
    (let ((lispm-desktop-picture nil))
      (pcase-let ((`(,icon . ,name) (lispm-desktop--copy-svgs "hard-disk-32" "Home")))
        (should (string-match-p "width=\"32\" height=\"32\" viewBox=\"0 0 32 32\"" icon))
        (should-not (string-match-p (regexp-quote (lispm-desktop--color)) icon))
        (should-not (string-match-p "opacity" icon))
        (should (string-match-p (format "<rect width=\"48\" height=\"16\" fill=\"%s\"/>"
                                        (or (lispm-ui-color :text) "#000000"))
                                name))
        (should (string-match-p (format "fill=\"%s\">Home</text></svg>\\'"
                                        (or (lispm-ui-color :content) "#FFFFFF"))
                                name)))
      (should (equal (lispm-desktop--copy-place "Home" 100 50)
                     (list (cons (+ 100 40 -16) 50) (cons (+ 100 40 -24) (+ 50 32 4))))))))

(ert-deftest lispm-desktop-test-desktop-picture-scaled-copy ()
  "A picture filling the desktop is drawn from a copy scaled to it once one
is made; until then, and for a picture at its own size, from itself."
  (let* ((lispm-desktop-picture (expand-file-name "icons/os9/globe-32.svg" lispm-desktop-directory))
         (file lispm-desktop-picture)
         (time (file-attribute-modification-time (file-attributes file)))
         (started nil))
    (cl-letf (((symbol-function 'lispm-desktop--picture-size) (lambda (_) '(4000 . 3000)))
              ((symbol-function 'frame-scale-factor) (lambda (&rest _) 2.0))
              ((symbol-function 'lispm-desktop--scale-picture)
               (lambda (&rest args) (setq started args))))
      (let ((lispm-desktop-picture-position 'fill)
            (lispm-desktop--scaled nil))
        (should (equal (lispm-desktop--picture-file 800 600) file))
        (should (equal started (list file time 1600 1200)))
        (setq lispm-desktop--scaled (list file time 1600 1200 file))
        (setq started nil)
        (should (equal (lispm-desktop--picture-file 800 600) file))
        (should-not started)
        ;; Grown past the copy, the copy is made again.
        (lispm-desktop--picture-file 1000 600)
        (should started))
      (let ((lispm-desktop-picture-position 'center)
            (lispm-desktop--scaled nil))
        (setq started nil)
        (should (equal (lispm-desktop--picture-file 800 600) file))
        (should-not started)))))

(ert-deftest lispm-desktop-test-desktop-selects-and-names ()
  "The arrow keys step through the icons, wrapping; the selected one's name
is inverted, and a click finds the icon drawn under it, the Trash in the
bottom corner."
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
    (with-current-buffer (lispm-desktop-buffer)
      (setq lispm-desktop--selected nil)
      (lispm-desktop-select-next)
      (should (eq lispm-desktop--selected 'home))
      (lispm-desktop-select-previous)
      (should (eq lispm-desktop--selected 'trash))
      (lispm-desktop-select-previous)
      (should (eq lispm-desktop--selected 'control-panels))
      (setq lispm-desktop--selected 'home)
      (let ((svg (lispm-desktop--svg 800 600)))
        (should (string-match-p "fill=\"#000000\"/><text[^>]*fill=\"#FFFFFF\">Home</text>" svg))
        (should (string-match-p "fill=\"#FFFFFF\"/><text[^>]*fill=\"#000000\">Trash</text>" svg))
        (pcase-let ((`(,_ ,left ,top ,right ,bottom) (assq 'home lispm-desktop--hits)))
          (should (eq (lispm-desktop--key-at (/ (+ left right) 2) (/ (+ top bottom) 2)) 'home)))
        (should (> (nth 2 (assq 'trash lispm-desktop--hits)) 400))
        (should-not (lispm-desktop--key-at 10 10)))
      (lispm-desktop-deselect)
      (should-not lispm-desktop--selected))))

(ert-deftest lispm-desktop-test-desktop-picture ()
  "A desktop picture lies over the desktop's colour as its position says."
  (let ((lispm-desktop-picture (expand-file-name "icons/os9/globe-32.svg" lispm-desktop-directory)))
    (let ((lispm-desktop-picture-position 'fill))
      (should (string-match-p "<image href=\"globe-32.svg\"[^>]*xMidYMid slice"
                              (lispm-desktop--svg 800 600))))
    (let ((lispm-desktop-picture-position 'fit))
      (should (string-match-p "xMidYMid meet" (lispm-desktop--svg 800 600))))
    (let ((lispm-desktop-picture-position 'tile))
      (should (string-match-p "<pattern id=\"lispm-desktop-tile\"" (lispm-desktop--svg 800 600)))))
  (let ((lispm-desktop-picture nil)
        (lispm-desktop-color "#123456"))
    (let ((svg (lispm-desktop--svg 800 600)))
      (should (string-match-p "fill=\"#123456\"" svg))
      (should-not (string-match-p "<image" svg)))))

(ert-deftest lispm-desktop-test-desktop-color-is-hex ()
  "Any colour Emacs takes reaches the desktop's SVG written #RRGGBB: the
12-digit hex `read-color' returns, short hex, rgb:, and names, which a
graphic display resolves."
  (dolist (case '(("#483D8B" . "#483d8b")
                  ("#48483D3D8B8B" . "#483d8b")
                  ("#F00" . "#ff0000")
                  ("rgb:ff/80/00" . "#ff8000")
                  ("dark slate blue" . "#483d8b")
                  ("DarkSlateBlue" . "#483d8b")
                  ("gray50" . "#7f7f7f")))
    (should (equal (lispm-desktop--hex-color (car case)) (cdr case))))
  (should-not (lispm-desktop--hex-color "no such colour"))
  (should-not (lispm-desktop--hex-color ""))
  (should-not (lispm-desktop--hex-color nil))
  (cl-letf (((symbol-function 'display-graphic-p) #'always)
            ((symbol-function 'color-values)
             (lambda (color &optional _) (and (equal color "SystemWindow") '(65535 0 0)))))
    (should (equal (lispm-desktop--hex-color "SystemWindow") "#ff0000")))
  (let ((lispm-desktop-picture nil))
    (let ((lispm-desktop-color "dark slate blue"))
      (should (equal (lispm-desktop--color) "#483d8b"))
      (should (string-match-p "fill=\"#483d8b\"" (lispm-desktop--svg 800 600))))
    (let ((lispm-desktop-color "#48483D3D8B8B"))
      (should (equal (lispm-desktop--color) "#483d8b")))
    ;; A colour Emacs does not know leaves the desktop the theme's, not black.
    (let ((lispm-desktop-color "no such colour"))
      (should (equal (lispm-desktop--color)
                     (let ((lispm-desktop-color nil)) (lispm-desktop--color)))))))

(ert-deftest lispm-desktop-test-settings-choose-color-keeps-hex ()
  "The colour chosen is kept written #RRGGBB, as a name typed comes back
from `read-color' 12-digit; nothing, or no colour, is not kept."
  (let (saved)
    (cl-letf (((symbol-function 'lispm-desktop-settings--save)
               (lambda (variable value) (push (cons variable value) saved))))
      (dolist (answer '("#48483D3D8B8B" "" "no such colour"))
        (cl-letf (((symbol-function 'read-color) (lambda (&rest _) answer)))
          (lispm-desktop-settings--choose-color))))
    (should (equal saved '((lispm-desktop-color . "#483d8b"))))))

(provide 'lispm-desktop-test-icons-and-drag)
;;; lispm-desktop-test-icons-and-drag.el ends here
