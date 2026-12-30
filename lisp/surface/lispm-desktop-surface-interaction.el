;;; lispm-desktop-surface-interaction.el --- Interaction for Surface  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-surface.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-look)
(require 'lispm-desktop-platinum)
(require 'lispm-ui-modal)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-surface-render "surface/lispm-desktop-surface-render")

(defvar lispm-desktop-finder--had-focus)
(declare-function lispm-desktop--item-label "lispm-desktop-surface" (spec))
(defvar lispm-desktop-icon-size)
(defvar lispm-desktop-column)
(defvar lispm-desktop-margin)
(defvar lispm-desktop-gap)
(defvar lispm-desktop-picture)
(defvar lispm-desktop-icon-places)
(declare-function lispm-desktop-choose-picture "lispm-desktop-surface" (file))
(declare-function lispm-desktop-remove-picture "lispm-desktop-surface" ())
(declare-function lispm-desktop-remove-alias "lispm-desktop-surface" (app))
(declare-function lispm-desktop-remove-from-desktop "lispm-desktop-surface" ())
(declare-function lispm-desktop-buffer "lispm-desktop-surface" ())
(declare-function lispm-desktop-genera-listener-abort "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-history-previous "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-history-next "lispm-desktop-genera" ())

;;;; Selecting and opening

(defun lispm-desktop--select (key)
  "Select the desktop icon KEY, or none when KEY is nil, and redraw."
  (with-current-buffer (lispm-desktop-buffer)
    (unless (eq key lispm-desktop--selected)
      (setq lispm-desktop--selected key)
      (lispm-desktop--render))))

(defun lispm-desktop--key-at (x y)
  "Return the key of the desktop icon drawn at X, Y, or nil."
  (lispm-ui-modal-hit (mapcar (pcase-lambda (`(,key ,left ,top ,right ,bottom))
                                     (list key left top (- right left) (- bottom top)))
                                   (buffer-local-value 'lispm-desktop--hits (lispm-desktop-buffer)))
                           x y))

(defun lispm-desktop--item-at (event)
  "Return the key of the desktop icon mouse EVENT is over, or nil.
The desktop drawn in text names it in the text clicked."
  (let ((position (event-start event)))
    (or (when-let* ((point (posn-point position))
                    (buffer (and (windowp (posn-window position))
                                 (window-buffer (posn-window position)))))
          (get-text-property point 'lispm-desktop-item buffer))
        (when-let* ((xy (posn-object-x-y position)))
          (let* ((point (posn-point position))
                 (buffer (and (windowp (posn-window position))
                              (window-buffer (posn-window position))))
                 (off (and point (bufferp buffer)
                           (get-text-property point 'lispm-desktop-slice-offset buffer))))
            (lispm-desktop--key-at (+ (car xy) (or (car-safe off) 0))
                                   (+ (cdr xy) (or (cdr-safe off) 0))))))))

(defvar lispm-desktop--last-click nil
  "The last icon clicked without being dragged: (KEY TIME (X . Y)).")

(defconst lispm-desktop-double-click-fuzz 8
  "Pixels a double click's second press may stray from its first.")

(defun lispm-desktop--second-click-p (key press)
  "Return non-nil when a press at PRESS on icon KEY is a double click's
second: the same icon clicked, not dragged, close by and within
`double-click-time'.  Emacs tells a double click itself, but not once a
first click that moved a little was taken for a drag."
  (pcase lispm-desktop--last-click
    (`(,last-key ,time (,x . ,y))
     (and (eq last-key key)
          (numberp double-click-time)
          (< (- (float-time) time) (/ double-click-time 1000.0))
          (<= (+ (abs (- (car press) x)) (abs (- (cdr press) y)))
              lispm-desktop-double-click-fuzz)))))

(defun lispm-desktop--press-select (event)
  "Select the desktop icon mouse EVENT is over, or none on the desktop
between them, and bring the desktop in front; return the icon's key."
  (select-window (posn-window (event-start event)))
  (setq lispm-desktop-finder--had-focus nil)
  (lispm-desktop-apps-set-frontmost 'desktop)
  (let ((key (lispm-desktop--item-at event)))
    (lispm-desktop--select key)
    key))

(defun lispm-desktop-mouse-select (event)
  "Select the desktop icon pressed by EVENT, as Mac OS 9 did on the press,
or none on the desktop between them, and drag the icon while the button
is held, see `lispm-desktop--drag'.  A click on the desktop brings the
desktop in front."
  (interactive "e")
  (let ((key (lispm-desktop--press-select event))
        (press (posn-x-y (event-start event))))
    (cond ((null key) (setq lispm-desktop--last-click nil))
          ((lispm-desktop--second-click-p key press)
           ;; The second click of a double click: open, never drag.
           (setq lispm-desktop--last-click nil)
           (lispm-desktop-open))
          ((lispm-desktop--drag key (posn-window (event-start event)) press)
           (setq lispm-desktop--last-click nil))
          (t (setq lispm-desktop--last-click (list key (float-time) press))))))

(defconst lispm-desktop-drag-threshold 6
  "Pixels the mouse moves, held down on an icon, before the icon is dragged:
far enough that a hand clicking, or double clicking, does not drag.")

(defun lispm-desktop--pointer (window)
  "Return the mouse's place in WINDOW's text area, in pixels: (X . Y), or
nil when it is over no frame of WINDOW's.  Over a child frame, such as
the dragged copy, it is carried into WINDOW's frame through the child's
position, so no screen coordinates are involved, which macOS reports
askew in full screen."
  (pcase-let ((`(,frame ,x . ,y) (mouse-pixel-position))
              (screen (window-frame window)))
    (when (and x y)
      (while (and frame (not (eq frame screen)) (frame-parent frame))
        (pcase-let ((`(,left . ,top) (frame-position frame)))
          (setq x (+ x left)
                y (+ y top)
                frame (frame-parent frame))))
      (when (eq frame screen)
        (pcase-let ((`(,left ,top . ,_) (window-inside-pixel-edges window)))
          (cons (- x left) (- y top)))))))

(defun lispm-desktop--cell-at (key window)
  "Return where the cell of icon KEY stands on the desktop in WINDOW."
  (let ((width (window-body-width window t))
        (height (1- (window-body-height window t))))
    (cdr (seq-find (lambda (entry) (eq (car (car entry)) key))
                   (lispm-desktop--layout width height)))))

(defun lispm-desktop--snap (x y width height taken &optional stride here)
  "Return the place on the grid nearest a cell dropped at X, Y of a desktop
WIDTH by HEIGHT, among those no cell at TAKEN, a list of (X Y), covers.
HERE, the original (X Y), keeps its column after a language change.
Return nil when the original position is nearest or no free cell exists.
STRIDE is the horizontal spacing of the grid.  Its cells are counted
from the edges nearest the drop, as the column counts from the right edge
and the Trash from the bottom, so a dropped icon lines up with them."
  (pcase-let* ((`(,cell-width . ,cell-height) (lispm-desktop--cell-size))
               (pitch (+ cell-height lispm-desktop-gap))
               (horizontal (if (> (+ x (/ cell-width 2)) (/ width 2)) :right :left))
               (vertical (if (> (+ y (/ cell-height 2)) (/ height 2)) :bottom :top))
               (stride (or stride cell-width))
               (room (- width (* 2 lispm-desktop-margin) cell-width))
               (columns (max 1 (1+ (/ room stride))))
               (offsets (cl-loop for column below columns
                                 collect (+ lispm-desktop-margin (* column stride))))
               (rows (lispm-desktop--rows height))
               (cells nil))
    ;; A saved column need not lie on the current language's grid.
    (when (and here (<= 0 (car here) (- width cell-width)))
      (let ((offset (if (eq horizontal :right) (- width cell-width (car here)) (car here))))
        (if (= x (car here))
            (setq offsets (list offset))
          (cl-pushnew offset offsets))))
    (dolist (offset offsets)
      (dotimes (row rows)
        (let* ((place (list horizontal offset
                            vertical (+ lispm-desktop-margin (* row pitch))))
               (xy (lispm-desktop--place-xy place width height)))
          (push (list (+ (expt (- (car xy) x) 2) (expt (- (cdr xy) y) 2)) place xy) cells))))
    (setq cells (sort cells (lambda (a b) (< (car a) (car b)))))
    (let ((nearest (seq-find (lambda (cell) (lispm-desktop--cell-free-p (nth 2 cell) taken))
                             cells)))
      (when (and nearest
                 (or (not here)
                     (< (car nearest) (+ (expt (- (car here) x) 2)
                                         (expt (- (cadr here) y) 2)))))
        (nth 1 nearest)))))

(defun lispm-desktop--compact-drop (key place others width height)
  "Return new anchors if moving KEY to PLACE leaves OTHERS in place.
A new anchor can change which grid fits in WIDTH by HEIGHT.  Check the
actual redraw before saving, keeping unplaced icons automatic."
  (let* ((lispm-desktop-icon-places
          (cons (cons key place) (assq-delete-all key (copy-alist lispm-desktop-icon-places))))
         (layout (lispm-desktop--layout width height))
         (xy (lispm-desktop--place-xy place width height)))
    (cl-flet ((position-of (item)
                (cdr (seq-find (lambda (cell) (eq (caar cell) item)) layout))))
      (when (and (equal (position-of key) (list (car xy) (cdr xy)))
                 (seq-every-p (lambda (peer)
                                (equal (position-of (caar peer)) (cdr peer)))
                              others))
        lispm-desktop-icon-places))))

(defun lispm-desktop--drop (key x y window)
  "Leave icon KEY dropped with its cell's top left at X, Y of the desktop in
WINDOW, on the nearest free cell of the grid, see `lispm-desktop--snap'.
Every other icon is kept where it stands now, so that only KEY moves,
and the places are saved for the next start."
  (let* ((width (window-body-width window t))
         (height (1- (window-body-height window t)))
         (grid (lispm-desktop--grid width height))
         (layout (cadr grid))
         (compact (nth 2 grid))
         (others (seq-remove (lambda (entry) (eq (car (car entry)) key)) layout))
         (here (cdr (seq-find (lambda (entry) (eq (car (car entry)) key)) layout)))
         (place (lispm-desktop--snap x y width height (mapcar #'cdr others) (car grid) here))
         (places
          (when (and here place)
            (if compact
                (lispm-desktop--compact-drop key place others width height)
              (mapcar (pcase-lambda (`((,item . ,_) ,item-x ,item-y))
                        (cons item
                              (if (eq item key)
                                  place
                                (or (alist-get item lispm-desktop-icon-places)
                                    (lispm-desktop--xy-place item-x item-y width height)))))
                      layout)))))
    ;; Dropped back on its own cell, nothing moved: nothing is saved.
    (when (and places
               (not (equal (lispm-desktop--place-xy place width height)
                           (cons (car here) (cadr here)))))
      (customize-save-variable 'lispm-desktop-icon-places places))))

(defun lispm-desktop--move-selected (columns rows)
  "Move the icon selected COLUMNS cells right and ROWS down, as dropping it
there would: onto the nearest free cell of the grid, see
`lispm-desktop--snap'.  An icon in the way is passed, as a drop beside it
would land back on the icon's own cell."
  (let* ((buffer (lispm-desktop-buffer))
         (key (or (buffer-local-value 'lispm-desktop--selected buffer)
                  (user-error (lispm-desktop-tr "No icon is selected"))))
         (window (or (get-buffer-window buffer) (user-error (lispm-desktop-tr "The desktop is not shown"))))
         (here (lispm-desktop--cell-at key window)))
    (pcase-let ((`(,_ . ,cell-height) (lispm-desktop--cell-size)))
      (let ((pitch (+ cell-height lispm-desktop-gap))
            (stride (car (lispm-desktop--grid
                          (window-body-width window t) (1- (window-body-height window t)))))
            (step 1))
        (while (and (<= step 8) (equal (lispm-desktop--cell-at key window) here))
          (lispm-desktop--drop key
                               (+ (car here) (* step columns stride))
                               (+ (cadr here) (* step rows pitch))
                               window)
          (setq step (1+ step)))))
    (with-current-buffer buffer
      (lispm-desktop--render))))

(defun lispm-desktop-move-icon-right ()
  "Move the icon selected a cell right."
  (interactive)
  (lispm-desktop--move-selected 1 0))

(defun lispm-desktop-move-icon-left ()
  "Move the icon selected a cell left."
  (interactive)
  (lispm-desktop--move-selected -1 0))

(defun lispm-desktop-move-icon-down ()
  "Move the icon selected a cell down."
  (interactive)
  (lispm-desktop--move-selected 0 1))

(defun lispm-desktop-move-icon-up ()
  "Move the icon selected a cell up."
  (interactive)
  (lispm-desktop--move-selected 0 -1))

(declare-function lispm-ui-popup-make-frame "lispm-ui-popup" (parent))
(declare-function lispm-ui-popup-dispose "lispm-ui-popup" (frame))
(declare-function lispm-ui-popup-fill "lispm-ui-popup" (frame text))
(declare-function lispm-ui-popup-set-size "lispm-ui-popup" (frame width height))

(defconst lispm-desktop-drag-opacity 0.5
  "How opaque the dragged copy of an icon is, as Mac OS 9's drag image was.")

(defun lispm-desktop--copy-frames (icon label window)
  "Return the dragged copy of ICON over LABEL, over the desktop in WINDOW,
hidden: (ICON . NAME), a borderless frame each, see
`lispm-desktop--copy-svgs', translucent as a whole, as no part of a child
frame can be clear.  Two frames hold no more than the icon and its name,
so the copy paints no piece of the desktop over the icons and windows it
passes."
  (let ((parent (window-frame window))
        (svgs (lispm-desktop--copy-svgs icon label)))
    (cl-flet ((make (svg)
                (let* ((frame (lispm-ui-popup-make-frame parent))
                       (image (create-image svg 'svg t :scale 1 :ascent 100
                                            :base-uri default-directory))
                       (size (image-size image t)))
                  (modify-frame-parameters frame `((child-frame-border-width . 0)
                                                   (background-color . ,(lispm-desktop--color))
                                                   (alpha . ,lispm-desktop-drag-opacity)))
                  (lispm-ui-popup-fill frame (propertize " " 'display image))
                  (lispm-ui-popup-set-size frame (car size) (cdr size))
                  frame)))
      (cons (make (car svgs)) (make (cdr svgs))))))

(defun lispm-desktop--copy-place (label x y)
  "Return where the dragged copy of an icon named LABEL stands with its
cell's top left at X, Y: ((ICON-X . ICON-Y) (NAME-X . NAME-Y)), in the
desktop's pixels.  The icon is centred at the top of the cell, its name
under it, as an icon itself is drawn, see `lispm-desktop--draw-icon'."
  (let* ((label-width (+ 8 (string-pixel-width (propertize label 'face 'lispm-ui-list))))
         (center (+ x (/ lispm-desktop-column 2))))
    (list (cons (- center (/ lispm-desktop-icon-size 2)) y)
          (cons (- center (/ label-width 2)) (+ y lispm-desktop-icon-size 4)))))

(defun lispm-desktop--frame-box (frame screen)
  "Return where FRAME, a child of SCREEN or of one of its children, stands
over SCREEN's inside: (LEFT TOP RIGHT BOTTOM) in pixels, or nil when it
does not stand over SCREEN."
  (pcase-let ((`(,left . ,top) (frame-position frame))
              (parent (frame-parent frame)))
    (while (and parent (not (eq parent screen)))
      (pcase-let ((`(,x . ,y) (frame-position parent)))
        (setq left (+ left x) top (+ top y) parent (frame-parent parent))))
    (when parent
      (list left top (+ left (frame-pixel-width frame)) (+ top (frame-pixel-height frame))))))

(defun lispm-desktop--window-at (x y screen)
  "Return the floating window in front at X, Y of SCREEN's inside, a
frame, or nil where the desktop shows."
  (seq-find (lambda (frame)
              (and (frame-parameter frame 'lispm-desktop-window)
                   (frame-visible-p frame)
                   (pcase (lispm-desktop--frame-box frame screen)
                     (`(,left ,top ,right ,bottom)
                      (and (<= left x right) (<= top y bottom))))))
            (frame-list-z-order screen)))

(defun lispm-desktop--color-under (x y screen)
  "Return the colour of what lies at X, Y of SCREEN's inside: the background
of the floating window in front there, or else the desktop's colour."
  (if-let* ((frame (lispm-desktop--window-at x y screen)))
      (frame-parameter frame 'background-color)
    (lispm-desktop--color)))

(defun lispm-desktop--place-copy (frames label x y window)
  "Put the copy's FRAMES, (ICON . NAME), of an icon named LABEL, with its
cell at X, Y of the desktop in WINDOW, and show them.  What shows
between the icon's lines, translucent as the rest, is the colour of what
the icon passes over: the desktop's, or a floating window's."
  (pcase-let* ((`(,left ,top . ,_) (window-inside-pixel-edges window))
               (`((,icon-x . ,icon-y) (,name-x . ,name-y)) (lispm-desktop--copy-place label x y))
               (half (/ lispm-desktop-icon-size 2))
               (under (lispm-desktop--color-under (+ left icon-x half) (+ top icon-y half)
                                                  (window-frame window))))
    (lispm-desktop-platinum-set-background (car frames) under)
    (set-frame-position (car frames) (+ left icon-x) (+ top icon-y))
    (set-frame-position (cdr frames) (+ left name-x) (+ top name-y))
    (dolist (frame (list (car frames) (cdr frames)))
      (unless (frame-visible-p frame)
        (make-frame-visible frame)))
    ;; Over the windows too, as Mac OS 9's drag image went.
    (lispm-desktop-platinum-keep-in-front (list (car frames) (cdr frames)) (window-frame window))))

(defun lispm-desktop--drag (key window press)
  "Drag icon KEY of the desktop in WINDOW while the mouse button is held,
from PRESS, where it was pressed in WINDOW's text area: (X . Y).
Return non-nil when the icon was dragged, nil for a click.
Once the mouse has moved a few pixels, a translucent copy of the icon and
its name follows it pixel by pixel, as Mac OS 9's drag image did, in
small frames of their own, the icon itself staying where it is, drawn
selected.  The move is measured from the press, not from where the mouse
was once the icon was drawn selected, so the copy keeps the pointer
where it grabbed the icon.  Let go, the icon lands on the grid, see
`lispm-desktop--drop'.  Escape or C-g gives up, and a press let go where
it was only selects.  An alias is taken off the desktop once let go on
the Trash, drawn selected while the pointer is on it, as Mac OS 9's
darkened under what was dragged there."
  (pcase-let* ((`(,cell-x ,cell-y) (lispm-desktop--cell-at key window))
               (spec (lispm-desktop--item key))
               (label (lispm-desktop--item-label spec))
               (frames nil)
               (to nil)
               (over nil)
               (result
                (unwind-protect
                    (lispm-desktop-platinum-track
                     (lambda (delta)
                       (when (or to (> (+ (expt (car delta) 2) (expt (cdr delta) 2))
                                       (expt lispm-desktop-drag-threshold 2)))
                         (setq to (cons (+ cell-x (car delta)) (+ cell-y (cdr delta))))
                         (unless frames
                           (setq frames (lispm-desktop--copy-frames (lispm-desktop--item-icon spec) label window)))
                         (lispm-desktop--place-copy frames label (car to) (cdr to) window)
                         (when (plist-get spec :alias)
                           (let ((trash (lispm-desktop--trash-at-p (+ (car press) (car delta))
                                                                   (+ (cdr press) (cdr delta)) window)))
                             (unless (eq trash over)
                               (setq over trash)
                               (lispm-desktop--select (if trash 'trash key)))))))
                     (lambda () (lispm-desktop--pointer window))
                     press)
                  (when frames
                    (lispm-ui-popup-dispose (car frames))
                    (lispm-ui-popup-dispose (cdr frames))))))
    (cond ((and to (car result) over) (lispm-desktop-remove-alias key))
          ((and to (car result))
           (lispm-desktop--drop key (car to) (cdr to) window)
           (lispm-desktop--render window))
          (over (lispm-desktop--select key)))
    ;; Dragged or not: a press let go where it was is a click.
    (and to t)))

(defun lispm-desktop--trash-at-p (x y window)
  "Return non-nil when the desktop's Trash shows at X, Y of the desktop in
WINDOW, its text area: no floating window is in front of it there."
  (and (eq (lispm-desktop--key-at x y) 'trash)
       (pcase-let ((`(,left ,top . ,_) (window-inside-pixel-edges window)))
         (not (lispm-desktop--window-at (+ left x) (+ top y) (window-frame window))))))

(defun lispm-desktop--drag-pixel-p (xy)
  "Return non-nil for a complete pixel position XY."
  (and (integerp (car-safe xy)) (integerp (cdr-safe xy))))

(defun lispm-desktop--drag-event-pixel (position window)
  "Translate mouse POSITION to desktop WINDOW body pixels.
Dragging outside the initiating frame can yield a frame-relative
position instead of a text position.  Use only the desktop's frame
tree, as in `lispm-desktop--pointer', never screen coordinates."
  (when-let* ((target (posn-window position))
              (frame (cond ((frame-live-p target) target)
                           ((and (window-live-p target) (not (posn-area position)))
                            (window-frame target))))
              (xy (posn-x-y position))
              ((lispm-desktop--drag-pixel-p xy))
              (screen (window-frame window))
              (box (if (eq screen frame) '(0 0)
                     (lispm-desktop--frame-box frame screen))))
    (pcase-let ((`(,left ,top . ,_) (if (windowp target)
                                        (window-inside-pixel-edges target)
                                      '(0 0)))
                (`(,dx ,dy . ,_) (window-inside-pixel-edges window)))
      (cons (- (+ (car box) left (car xy)) dx)
            (- (+ (cadr box) top (cdr xy)) dy)))))

(defun lispm-desktop--drag-point (xy window source)
  "Return a text position in SOURCE under XY relative to desktop WINDOW.
Only accept the visible, frontmost application frame.  Hitting its
header, a neighbouring window or another application's content misses."
  (when (and xy (window-live-p source))
    (pcase-let* ((`(,left ,top . ,_) (window-inside-pixel-edges window))
                 (x (+ left (car xy))) (y (+ top (cdr xy)))
                 (screen (window-frame window))
                 (frame (window-frame source)))
      (when-let* (((eq frame (lispm-desktop--window-at x y screen)))
                  (box (lispm-desktop--frame-box frame screen))
                  (pos (posn-at-x-y (- x (car box)) (- y (cadr box)) frame))
                  ((eq (posn-window pos) source))
                  ((null (posn-area pos)))
                  (point (posn-point pos))
                  ((integerp point)))
        point))))

(defun lispm-desktop--drag-target (xy window source hover)
  "Test XY relative to desktop WINDOW and update SOURCE through HOVER."
  (let* ((trash (and xy (lispm-desktop-icon-side)
                     (lispm-desktop--trash-at-p (car xy) (cdr xy) window)))
         (folder (and hover (funcall hover (unless trash
                                             (lispm-desktop--drag-point xy window source))))))
    (cond (trash 'trash)
          (folder folder)
          ((lispm-desktop-icon-side) 'miss)
          (t 'miss-no-trash))))

(defun lispm-desktop--drag-release (release sample window source hover)
  "Validate RELEASE against the live SAMPLE in desktop WINDOW.
When a Finder SOURCE is known, the release and the poll must agree
on the destination identified by HOVER.  A queued click may already
be over by the time the first pointer sample arrives."
  (let ((target (lispm-desktop--drag-target sample window source hover)))
    (if (or (not source) (memq target '(miss miss-no-trash)))
        target
      (let ((end (lispm-desktop--drag-event-pixel (event-end release) window)))
        (if (and end (or (equal sample end)
                         (equal target (lispm-desktop--drag-target end window source hover))))
            target
          'cancel)))))

(defun lispm-desktop-drag-item (icon label &optional event hover)
  "Drag ICON and LABEL from primary press EVENT over the desktop.
Call HOVER on source text positions or nil when the pointer leaves.
Return the final folder name from HOVER, `trash', `miss' or
`miss-no-trash' at a valid drop, `cancel' on interruption, or nil on a
plain click.  Omit EVENT and HOVER for the legacy Trash-only gesture."
  (when-let* ((buffer (lispm-desktop-buffer))
              (window (get-buffer-window buffer 'visible))
              ((not (lispm-desktop-tty-p))))
    (let* ((source (and event (posn-window (event-start event))))
           (press (if event
                      (and (lispm-ui-modal-mouse-down-p event)
                           (window-live-p source)
                           (lispm-desktop--drag-event-pixel (event-start event) window))
                    (lispm-desktop--pointer window)))
           (origin (and source (window-live-p source) (window-buffer source)))
           (selected (buffer-local-value 'lispm-desktop--selected buffer))
           frames over sample)
      (cl-labels
          ((sample-pointer ()
             ;; The generic window tracker retains its last delta on
             ;; sample loss and permits keyboard motion.  Neither can
             ;; authorize a filesystem action.
             (setq sample (let ((xy (lispm-desktop--pointer window)))
                            (and (lispm-desktop--drag-pixel-p xy) xy)))
             (unless sample
               (when over
                 (lispm-desktop--select selected)
                 (setq over nil))
               (when hover (funcall hover nil)))
             sample)
           (paint (_delta)
             (when sample
               (let ((x (car sample)) (y (cdr sample)))
                 (when (or frames
                           (> (+ (expt (- x (car press)) 2) (expt (- y (cdr press)) 2))
                              (expt lispm-desktop-drag-threshold 2)))
                   (unless frames
                     (setq frames (lispm-desktop--copy-frames icon label window)))
                   (lispm-desktop--place-copy frames label (- x (/ lispm-desktop-column 2))
                                              (- y (/ lispm-desktop-icon-size 2)) window)
                   (let ((trash (eq (lispm-desktop--drag-target sample window source hover)
                                    'trash)))
                     (unless (eq over trash)
                       (setq over trash)
                       (lispm-desktop--select (if trash 'trash selected)))))))))
        (if (not (lispm-desktop--drag-pixel-p press))
            'cancel
          (unwind-protect
              (let ((release (car (lispm-desktop-platinum-track
                                   #'paint #'sample-pointer press))))
                ;; The graphical tracker polls the pointer on release,
                ;; even when unchanged.  Hit-test that sample afresh.
                (cond ((not (and sample (lispm-ui-modal-mouse-up-p release)
                                 (eq (event-basic-type release) 'mouse-1)
                                 (or (not source)
                                     (and (window-live-p source)
                                          (eq origin (window-buffer source))))))
                       'cancel)
                      (frames (lispm-desktop--drag-release release sample window source hover))))
            (when frames
              (lispm-ui-popup-dispose (car frames))
              (lispm-ui-popup-dispose (cdr frames)))
            (when over (lispm-desktop--select selected))))))))

(defun lispm-desktop-drag-to-trash (icon label)
  "Return non-nil for a primary-button drop of ICON and LABEL on Trash."
  (eq 'trash (lispm-desktop-drag-item icon label)))

(defun lispm-desktop-arrange-icons ()
  "Arrange the desktop's icons as they stood at first: down the column at
the right edge, the Trash in the bottom corner.  However they were
dragged about, this puts them back."
  (interactive)
  (customize-save-variable 'lispm-desktop-icon-places nil)
  (lispm-desktop--render))

(declare-function lispm-ui-menu "lispm-ui-menu" (items &optional x y align))
(declare-function lispm-desktop-popup-frame-xy "lispm-desktop-popup" (position))
(declare-function lispm-desktop-characters-app-menu-items "lispm-desktop-characters" (app))

(defun lispm-desktop--arrange-items ()
  "Return the menu items arranging the desktop's icons."
  `((:label ,(lispm-desktop-tr "Arrange Icons") :action lispm-desktop-arrange-icons
            :enabled ,(and lispm-desktop-icon-places t))))

(defun lispm-desktop--menu (x y &optional align)
  "Pop up the desktop's menu at X, Y of the frame.
ALIGN is as `lispm-ui-menu' takes it.  The menu has Open for
the icon selected, and Remove from Desktop for an alias, then Arrange
Icons and the desktop picture, as Mac OS 9's desktop offered them."
  (let ((selected (buffer-local-value 'lispm-desktop--selected (lispm-desktop-buffer))))
    (lispm-ui-menu
     `(,@(when selected
           `((:label ,(lispm-desktop-tr "Open") :action lispm-desktop-open :key "M-o")
             ,@(when (fboundp 'lispm-desktop-characters-app-menu-items)
                 (lispm-desktop-characters-app-menu-items selected))
             ,@(when (plist-get (lispm-desktop--item selected) :alias)
                 `((:label ,(lispm-desktop-tr "Remove from Desktop") :action lispm-desktop-remove-from-desktop
                           :key "M-DEL")))
             separator))
       ,@(lispm-desktop--arrange-items)
       separator
       (:label ,(lispm-desktop-tr "Desktop Picture…") :action lispm-desktop-choose-picture)
       (:label ,(lispm-desktop-tr "No Desktop Picture") :action lispm-desktop-remove-picture
               :enabled ,(and lispm-desktop-picture t)))
     x y align)))

(cl-defgeneric lispm-desktop-background-context-menu (x y &optional align)
  "Pop up the background context menu at X, Y on the bare desktop,
configured by `:background-menu' in `lispm-ui-look-define'."
  (if-let* ((menu (lispm-desktop-look-property :background-menu)))
      (funcall menu x y)
    (lispm-desktop--menu x y align)))

(defun lispm-desktop-context-menu (event)
  "Pop up the desktop's menu where EVENT right-clicked, of the icon there.
The press selects the icon but never drags it: only the left button
drags, and the drag would wait for that button to rise."
  (interactive "e")
  (let ((hit (lispm-desktop--press-select event))
        (xy (lispm-desktop-popup-frame-xy event)))
    (if hit
        (lispm-desktop--menu (car xy) (cdr xy))
      (lispm-desktop-background-context-menu (car xy) (cdr xy)))))

(defun lispm-desktop--keyboard-menu ()
  "Pop up the desktop's menu from the keyboard, under the icon selected,
see `lispm-desktop-context-menu-function'.  An icon in the right half of the
desktop has the menu end at its right, so it stays on the desktop."
  (let* ((buffer (lispm-desktop-buffer))
         (window (get-buffer-window buffer))
         (body (window-body-pixel-edges window))
         (hit (assq (buffer-local-value 'lispm-desktop--selected buffer)
                    (buffer-local-value 'lispm-desktop--hits buffer))))
    (if (null hit)
        (lispm-desktop-background-context-menu (+ (car body) 40) (+ (cadr body) 40))
      (pcase-let ((`(,_ ,left ,_ ,right ,bottom) hit))
        (if (> left (/ (window-body-width window t) 2))
            (lispm-desktop--menu (+ (car body) right) (+ (cadr body) bottom) 'right)
          (lispm-desktop--menu (+ (car body) left) (+ (cadr body) bottom)))))))

(cl-defgeneric lispm-desktop-background-double-click (event)
  "Act on a double click on the desktop's bare background, configured by
`:background-double-click' in `lispm-ui-look-define'.
Mac OS 9 does nothing; PC looks open the Task List; Genera opens the
System Menu."
  (when-let* ((action (lispm-desktop-look-property :background-double-click)))
    (funcall action event)))

(defun lispm-desktop-mouse-open (event)
  "Open the desktop icon double-clicked by EVENT, or act on a double click
on the bare desktop, see `lispm-desktop-background-double-click'.
EVENT is the second click's release: the button is up, so nothing drags."
  (interactive "e")
  (if (lispm-desktop--press-select event)
      (progn
        (setq lispm-desktop--last-click nil)
        (lispm-desktop-open))
    (lispm-desktop-background-double-click event)))

(defun lispm-desktop-deselect ()
  "Select no desktop icon: a click on the desktop itself, which brings the
desktop in front."
  (interactive)
  (setq lispm-desktop-finder--had-focus nil)
  (lispm-desktop-apps-set-frontmost 'desktop)
  (lispm-desktop--select nil)
  (when (and (null (lispm-desktop-icon-side))
             (fboundp 'lispm-desktop-genera-listener-abort))
    (call-interactively #'lispm-desktop-genera-listener-abort)))

(cl-defgeneric lispm-desktop-background-open ()
  "Act on pressing Open (Return) on the bare desktop with no icon selected,
configured by `:background-open' in `lispm-ui-look-define'."
  (when-let* ((action (lispm-desktop-look-property :background-open)))
    (if (commandp action)
        (call-interactively action)
      (funcall action))))

(defun lispm-desktop-open ()
  "Open the selected desktop icon, or act on the bare desktop via
`lispm-desktop-background-open'."
  (interactive)
  (if-let* ((key (buffer-local-value 'lispm-desktop--selected (lispm-desktop-buffer)))
            (command (plist-get (lispm-desktop--item key) :command)))
      (progn
        (lispm-desktop--select nil)
        (call-interactively command))
    (lispm-desktop-background-open)))

(defun lispm-desktop--step (direction)
  "Select the icon DIRECTION (1 or -1) from the selected one, wrapping around."
  (if (lispm-desktop-icon-side)
      (let* ((keys (mapcar #'car (lispm-desktop--items)))
             (index (seq-position keys lispm-desktop--selected)))
        (when keys
          (lispm-desktop--select (nth (lispm-ui-modal-cycle index direction (length keys)) keys))))
    (if (> direction 0)
        (when (fboundp 'lispm-desktop-genera-listener-history-next)
          (call-interactively #'lispm-desktop-genera-listener-history-next))
      (when (fboundp 'lispm-desktop-genera-listener-history-previous)
        (call-interactively #'lispm-desktop-genera-listener-history-previous)))))

(defun lispm-desktop-select-next ()
  "Select the next desktop icon down."
  (interactive)
  (lispm-desktop--step 1))

(defun lispm-desktop-select-previous ()
  "Select the next desktop icon up."
  (interactive)
  (lispm-desktop--step -1))

(provide 'lispm-desktop-surface-interaction)
;;; lispm-desktop-surface-interaction.el ends here
