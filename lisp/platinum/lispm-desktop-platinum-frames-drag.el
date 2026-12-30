;;; lispm-desktop-platinum-frames-drag.el --- Drag for Platinum Frames  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-platinum-frames.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-modal)
(require 'lispm-desktop-platinum-controls)

(defvar lispm-desktop-platinum-frame-moved-functions)
(declare-function lispm-desktop-platinum-window-outer "lispm-desktop-platinum-frames" (frame))
(declare-function lispm-desktop-platinum-raise-window "lispm-desktop-platinum-frames" (frame))
(defvar lispm-desktop-platinum-window-min-size)
(declare-function lispm-desktop-platinum-set-background "lispm-desktop-platinum-frames" (frame color))
(declare-function lispm-desktop-platinum-frame-update "lispm-desktop-platinum-frames" (frame))

;;;; Moving and growing windows
;;
;; Mac OS 9 moved a window by its outline: pressed in its title bar or its
;; frame, DragWindow had DragGrayRgn drag a dotted outline of the window
;; after the mouse, the window itself staying where it was, and only once
;; the button rose did MoveWindow put it there.  GrowWindow dragged an
;; outline at the window's new size from its grow box, the lines of its
;; title bar, its content and its grow box within, and the window was
;; drawn again once, at the end.  Both were drawn in the 50% grey pattern
;; inverted over the screen: every other pixel.
;;
;;   press --> outline follows the pointer --> release --> window moves once
;;                                         \-> Escape or C-g: nothing moves
;;
;; The outline is drawn in frames a line each, over what the window floats
;; over; on macOS a child frame is not clipped by its parent, so the
;; outline passes the desktop's edge on its way out.  The window system
;; inverts nothing an Emacs frame shows, so its dots are the theme's
;; outline over the desktop's colour.
;;
;; A text terminal draws nothing thinner than a cell, and tells where the
;; mouse is only in cells of the frame it is over.  There the window
;; itself follows the mouse, moving or growing as it goes, as windows of
;; text were dragged, and Escape or C-g puts it back.

(defconst lispm-desktop-platinum-grow-box-size 15
  "Pixels square of the grow box the outline of a window growing marks.")

(defcustom lispm-desktop-platinum-drag-interval 0.015
  "Seconds between two looks at the mouse while a window or an icon is
dragged.  On macOS Emacs reports a move of the mouse only once it leaves
the glyph it was over, and an image is one glyph, however large, so the
pointer is looked at itself."
  :type 'number
  :group 'lispm-desktop-platinum)

(defun lispm-desktop-platinum-outline-lines (kind x y width height &optional title)
  "Return the lines of the outline Mac OS 9 drew to move or grow a window.
KIND is `move' or `grow'; X, Y, WIDTH and HEIGHT are the window's outer
rectangle, its frame and shadow included.  Each line is
\(X Y LENGTH THICKNESS VERTICAL).
Moving, the outline is a band two pixels thick round the rectangle.
Growing, it is a line a pixel thick round it; given TITLE, the height
of the title bar of a window framed, the lines of its content follow
within: under the title bar, round the content inside the frame, and
round the grow box in the content's corner."
  (if (eq kind 'move)
      (list (list x y width 2 nil)
            (list x (+ y height -2) width 2 nil)
            (list x (+ y 2) (- height 4) 2 t)
            (list (+ x width -2) (+ y 2) (- height 4) 2 t))
    (append
     (list (list x y width 1 nil)
           (list x (+ y height -1) width 1 nil)
           (list x (1+ y) (- height 2) 1 t)
           (list (+ x width -1) (1+ y) (- height 2) 1 t))
     (when title
       ;; The content's black line, drawn by the frame: past the outline
       ;; and the band, and before the shadow, see
       ;; `lispm-desktop-platinum-draw-window-frame'.
       (let* ((left (+ x (1- (car lispm-desktop-platinum-frame-inset))))
              (right (+ x width -2 (- (1- (car lispm-desktop-platinum-frame-inset)))))
              (top (+ y title))
              (bottom (+ y height -2 (- (1- (car lispm-desktop-platinum-frame-inset)))))
              (across (1+ (- right left)))
              (down (1- (- bottom top)))
              (box lispm-desktop-platinum-grow-box-size))
         (list (list left top across 1 nil)
               (list left (1+ top) down 1 t)
               (list right (1+ top) down 1 t)
               (list left bottom across 1 nil)
               (list (- right box) (- bottom box) box 1 nil)
               (list (- right box) (1+ (- bottom box)) (1- box) 1 t)))))))

(defun lispm-desktop-platinum--strip-tab-ends (rows)
  "Return the column of each of ROWS' last outline pixel, its last #."
  (mapcar (lambda (row)
            (let ((i (length row)))
              (while (and (> i 0) (/= (aref row (1- i)) ?#))
                (setq i (1- i)))
              (1- i)))
          rows))

(defun lispm-desktop-platinum-strip-outline-lines (x y width side color)
  "Return the lines of the outline Mac OS 9 drew to move the Control Strip
by its tab, as `lispm-desktop-platinum-outline-lines' returns lines, each
with COLOR last, the colour it is drawn in solid: Mac OS 9 inverted what
was under it.  The outline is a band two pixels thick round the strip,
the strip's own outline and the pixel outside it, widening to four where
it steps round the tab's slanted end, as sampled from Mac OS 9.0.4.  The
strip is at X, Y, WIDTH pixels wide and `lispm-desktop-platinum-strip-height'
tall, its tab its last pixels, or its first when SIDE is `right', on the
screen's right edge."
  (let* ((h lispm-desktop-platinum-strip-height)
         (tab (- width (lispm-desktop-platinum-strip-segment-width 'tab)))
         (ends (vconcat (lispm-desktop-platinum--strip-tab-ends lispm-desktop-platinum--strip-tab)))
         (runs nil))
    ;; Each row's runs (ROW FROM TO) as on the left edge, the strip's top
    ;; row 0 and its outside -1 to its left.
    (push (list -1 -1 (+ tab (aref ends 0))) runs)
    (push (list 0 -1 (+ tab (aref ends 0) 1)) runs)
    (dotimes (i (- h 2))
      (let* ((row (1+ i))
             (end (aref ends row))
             (slanted (or (/= end (aref ends (1- row))) (/= end (aref ends (1+ row))))))
        (push (list row -1 0) runs)
        (push (list row (+ tab (if slanted (- end 2) end)) (+ tab end 1)) runs)))
    (push (list (1- h) -1 (+ tab (aref ends (1- h)) 1)) runs)
    (push (list h -1 (+ tab (aref ends (1- h)))) runs)
    (when (eq side 'right)
      (setq runs (mapcar (pcase-lambda (`(,row ,from ,to)) (list row (- width 1 to) (- width 1 from)))
                         runs)))
    ;; Runs alike in rows one under the other make one line.
    (let ((lines nil) (last nil))
      (dolist (run (sort runs (lambda (p q) (or (< (nth 1 p) (nth 1 q))
                                                (and (= (nth 1 p) (nth 1 q))
                                                     (or (< (nth 2 p) (nth 2 q))
                                                         (and (= (nth 2 p) (nth 2 q)) (< (car p) (car q)))))))))
        (if (and last (= (nth 1 run) (nth 1 last)) (= (nth 2 run) (nth 2 last))
                 (= (car run) (1+ (nth 3 last))))
            (setcar (nthcdr 3 last) (car run))
          (setq last (list (car run) (nth 1 run) (nth 2 run) (car run)))
          (push last lines)))
      (mapcar (pcase-lambda (`(,top ,from ,to ,bottom))
                (if (= top bottom)
                    (list (+ x from) (+ y top) (1+ (- to from)) 1 nil color)
                  (list (+ x from) (+ y top) (1+ (- bottom top)) (1+ (- to from)) t color)))
              (nreverse lines)))))

(defun lispm-desktop-platinum-inverse (color)
  "Return COLOR inverted, as Mac OS 9 drew over it with XOR.  A colour
written #RRGGBB is read as written; Emacs without a display reads it
only roughly."
  (let ((values (if (string-match (concat "\\`#\\([[:xdigit:]]\\{2\\}\\)\\([[:xdigit:]]\\{2\\}\\)"
                                          "\\([[:xdigit:]]\\{2\\}\\)\\'")
                                  color)
                    (mapcar (lambda (group) (string-to-number (match-string group color) 16)) '(1 2 3))
                  (mapcar (lambda (value) (/ value 257)) (color-values color)))))
    (apply #'format "#%02x%02x%02x" (mapcar (lambda (value) (- 255 value)) values))))

(defconst lispm-desktop-platinum--dot-bits-1
  (vector (bool-vector t) (bool-vector nil))
  "Precomputed 1-pixel XBM rows for checkerboard phases 0 and 1.")

(defconst lispm-desktop-platinum--dot-bits-2
  (vector (bool-vector t nil) (bool-vector nil t))
  "Precomputed 2-pixel XBM rows for checkerboard phases 0 and 1.")

(defvar lispm-desktop-platinum--dot-rows (make-hash-table :test #'equal)
  "Cached single XBM rows keyed by (WIDTH . PHASE).")

(defun lispm-desktop-platinum--dot-row (width phase)
  "Return an XBM bool-vector WIDTH wide whose bit COL is set for even PHASE+COL."
  (cond
   ((= width 1) (aref lispm-desktop-platinum--dot-bits-1 phase))
   ((= width 2) (aref lispm-desktop-platinum--dot-bits-2 phase))
   (t
    (let ((key (cons width phase)))
      (or (gethash key lispm-desktop-platinum--dot-rows)
          (let ((bits (make-bool-vector width nil))
                (col phase))
            (while (< col width)
              (aset bits col t)
              (setq col (+ col 2)))
            (when (>= (hash-table-count lispm-desktop-platinum--dot-rows) 256)
              (let ((drop 128)
                    (victims nil))
                (maphash (lambda (k _v)
                           (when (> drop 0)
                             (push k victims)
                             (setq drop (1- drop))))
                         lispm-desktop-platinum--dot-rows)
                (dolist (k victims)
                  (remhash k lispm-desktop-platinum--dot-rows))))
            (puthash key bits lispm-desktop-platinum--dot-rows)))))))

(defun lispm-desktop-platinum-dots (width height parity)
  "Return the 50% grey pattern WIDTH by HEIGHT pixels as XBM data: a vector
of rows, each a bool-vector, a pixel set where its column and row, PARITY
added, sum to an even number.  PARITY is that of the pattern's top left
corner on the screen, so the dots line up with the screen's pixels as
Mac OS 9's patterns did, wherever the line is."
  (let* ((p0 (logand parity 1))
         (row0 (lispm-desktop-platinum--dot-row width p0)))
    (if (<= height 1)
        (if (= height 1) (vector row0) (vector))
      (let ((row1 (lispm-desktop-platinum--dot-row width (logxor 1 p0))))
        (if (= height 2)
            (vector row0 row1)
          (let ((rows (make-vector height row0))
                (i 1))
            (while (< i height)
              (aset rows i row1)
              (setq i (+ i 2)))
            rows))))))

(defvar lispm-desktop-platinum--dots (make-hash-table :test #'equal)
  "Images of the outline's lines, by (WIDTH HEIGHT PARITY GENERATION).")

(defun lispm-desktop-platinum--evict-dots-cache ()
  "Evict stale or oldest-half entries from `lispm-desktop-platinum--dots'."
  (when (>= (hash-table-count lispm-desktop-platinum--dots) 400)
    (let ((gen lispm-ui-palette-generation))
      (maphash (lambda (k _v)
                 (when (and (consp k) (integerp (car k))
                            (let ((kgen (nth 3 k)))
                              (and (integerp kgen) (not (eql kgen gen)))))
                   (remhash k lispm-desktop-platinum--dots)))
               lispm-desktop-platinum--dots))
    (let ((count (hash-table-count lispm-desktop-platinum--dots)))
      (when (>= count 400)
        (let ((drop (/ count 2))
              (victims nil))
          (maphash (lambda (k _v)
                     (when (> drop 0)
                       (push k victims)
                       (setq drop (1- drop))))
                   lispm-desktop-platinum--dots)
          (dolist (k victims)
            (remhash k lispm-desktop-platinum--dots)))))))

(defun lispm-desktop-platinum--solid-image (width height color)
  "Return an image WIDTH by HEIGHT all in COLOR, for a solid line."
  (let ((key (list 'solid width height color)))
    (or (gethash key lispm-desktop-platinum--dots)
        (let ((rows (make-vector height (make-bool-vector width t))))
          (lispm-desktop-platinum--evict-dots-cache)
          (puthash key
                   (create-image rows 'xbm t :data-width width :data-height height :ascent 100
                                 :foreground color :background color)
                   lispm-desktop-platinum--dots)))))

(defun lispm-desktop-platinum--dots-image (width height parity)
  "Return an image of the outline's dots WIDTH by HEIGHT, see
`lispm-desktop-platinum-dots': the theme's outline over the desktop's colour."
  (let ((key (list width height parity lispm-ui-palette-generation)))
    (or (gethash key lispm-desktop-platinum--dots)
        (progn
          (lispm-desktop-platinum--evict-dots-cache)
          (puthash key
                   (create-image (lispm-desktop-platinum-dots width height parity) 'xbm t
                                 :data-width width :data-height height :ascent 100
                                 :foreground (lispm-ui-color :outline)
                                 :background (lispm-desktop-platinum-desktop-color))
                   lispm-desktop-platinum--dots)))))

(defvar lispm-desktop-platinum-desktop-color-function #'ignore
  "Function returning the colour the desktop is drawn in, or nil for the
theme's.")

(defun lispm-desktop-platinum-desktop-color ()
  "Return the desktop's colour: the one it is drawn in, or the theme's."
  (or (funcall lispm-desktop-platinum-desktop-color-function)
      (lispm-ui-color :desktop)))

(defvar lispm-desktop-platinum--outline-frames nil
  "The frames drawing outlines' lines, by what they are drawn over:
\(PARENT . FRAMES), PARENT nil for the computer's screen.")

(defun lispm-desktop-platinum--keep-thin (frame)
  "Give FRAME, a frame drawing a line of an outline, a font a pixel tall
unless it has it, so the frame can be a pixel thin.  Enabling a theme,
even the one enabled, or changing the default face gives every frame
the default face's font and the theme's background again: a frame kept
for the next outline would then be a line of text tall, a bar in the
theme's background across the window dragged."
  (unless (equal (frame-parameter frame 'font)
                 (frame-parameter frame 'lispm-desktop-platinum-thin-font))
    (ignore-errors (set-frame-font (font-spec :family (face-attribute 'default :family nil t) :size 1)
                                   nil (list frame)))
    ;; Kept as it came out, so a font that cannot be a pixel tall is not
    ;; set again at every line drawn.
    (set-frame-parameter frame 'lispm-desktop-platinum-thin-font (frame-parameter frame 'font))
    (lispm-desktop-platinum-set-background frame (lispm-desktop-platinum-desktop-color))
    ;; Sized under the other font, it is sized again.
    (set-frame-parameter frame 'lispm-desktop-platinum-line nil)
    (set-frame-parameter frame 'lispm-desktop-platinum-dims nil)))

(defun lispm-desktop-platinum--make-line-frame (parent)
  "Return a new frame to draw a line of an outline in, over PARENT, or on
the computer's screen, above its windows, when PARENT is nil.  Its font
is a pixel tall, so the frame can be a pixel thin."
  (let* ((buffer (generate-new-buffer " *lispm-desktop-outline*"))
         (frame (let ((after-make-frame-functions nil)
                      (before-make-frame-hook nil))
                  (make-frame
                   `((parent-frame . ,parent)
                     (minibuffer . nil) (no-accept-focus . t) (no-focus-on-map . t)
                     (undecorated . t) (unsplittable . t) (no-other-frame . t)
                     (skip-taskbar . t) (desktop-dont-save . t)
                     (internal-border-width . 0) (child-frame-border-width . 0)
                     (left-fringe . 0) (right-fringe . 0)
                     (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
                     (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
                     (line-spacing . 0) (cursor-type . nil) (no-special-glyphs . t)
                     (visibility . nil) (lispm-desktop-platinum-outline . t)
                     (background-color . ,(lispm-desktop-platinum-desktop-color))
                     ,@(unless parent '((z-group . above)))
                     (width . 2) (height . 1))))))
    (lispm-desktop-platinum--keep-thin frame)
    (with-current-buffer buffer
      (setq-local mode-line-format nil header-line-format nil tab-line-format nil
                  cursor-type nil cursor-in-non-selected-windows nil
                  truncate-lines t auto-hscroll-mode nil line-spacing 0))
    (let ((root (frame-root-window frame)))
      (set-window-buffer root buffer)
      (set-window-dedicated-p root t)
      (set-window-fringes root 0 0)
      (set-window-margins root 0 0))
    frame))

(defun lispm-desktop-platinum--line-frames (parent count)
  "Return COUNT frames to draw an outline's lines over PARENT, made when
missing and kept for the next outline."
  (setq lispm-desktop-platinum--outline-frames
        (seq-filter (lambda (entry) (or (null (car entry)) (frame-live-p (car entry))))
                    lispm-desktop-platinum--outline-frames))
  (let ((frames (seq-filter #'frame-live-p (alist-get parent lispm-desktop-platinum--outline-frames))))
    (while (< (length frames) count)
      (setq frames (append frames (list (lispm-desktop-platinum--make-line-frame parent)))))
    (setf (alist-get parent lispm-desktop-platinum--outline-frames) frames)
    frames))

(defun lispm-desktop-platinum--draw-line (frame line origin)
  "Draw LINE, a value of `lispm-desktop-platinum-outline-lines', in FRAME,
placed in the coordinates of what FRAME is drawn over.  ORIGIN, (X . Y),
is where those start on the computer's screen, which lines the dots up.
A line with a colour after its five values is drawn solid in it."
  (pcase-let* ((`(,x ,y ,length ,thickness ,vertical ,color) line)
               (width (max 1 (if vertical thickness length)))
               (height (max 1 (if vertical length thickness)))
               (parity (if color 0 (mod (+ x y (car origin) (cdr origin)) 2)))
               (dims (cons width height))
               (size (list width height parity color lispm-ui-palette-generation)))
    (lispm-desktop-platinum--keep-thin frame)
    (let ((had-line (frame-parameter frame 'lispm-desktop-platinum-line)))
      (unless (equal size had-line)
        (set-frame-parameter frame 'lispm-desktop-platinum-line size)
        (unless (equal dims (frame-parameter frame 'lispm-desktop-platinum-dims))
          (set-frame-parameter frame 'lispm-desktop-platinum-dims dims)
          (let ((window-min-width 1) (window-safe-min-width 1)
                (window-min-height 1) (window-safe-min-height 1)
                (frame-resize-pixelwise t))
            (set-frame-size frame width height t)))
        (with-current-buffer (window-buffer (frame-root-window frame))
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (propertize " " 'display
                                (if color
                                    (lispm-desktop-platinum--solid-image width height color)
                                  (lispm-desktop-platinum--dots-image width height parity))))))
        (set-window-start (frame-root-window frame) 1))
      (unless (and had-line (equal (frame-position frame) (cons x y)))
        (set-frame-position frame x y)))))

(defun lispm-desktop-platinum-keep-in-front (frames parent)
  "Raise FRAMES, children of PARENT, unless one of them is in front of
PARENT's children already.  Over the screen, the window clicked comes in
front once Emacs notices it was selected, and others may, while what a
drag draws is to stay over them all, as Mac OS 9 drew it over the
screen; a new child frame need not come in front either."
  (when (and parent frames (not (memq (car (frame-list-z-order parent)) frames)))
    (mapc #'raise-frame frames)))

(defun lispm-desktop-platinum-show-outline (parent lines origin)
  "Draw LINES over PARENT, or on the computer's screen when PARENT is nil,
ORIGIN as `lispm-desktop-platinum--draw-line' takes it; frames left over
from a longer outline are hidden."
  (let ((frames (lispm-desktop-platinum--line-frames parent (length lines)))
        (shown nil))
    (dolist (frame frames)
      (if-let* ((line (pop lines)))
          (progn
            (lispm-desktop-platinum--draw-line frame line origin)
            (unless (frame-visible-p frame)
              (make-frame-visible frame))
            (push frame shown))
        (when (frame-visible-p frame)
          (make-frame-invisible frame t))))
    ;; On the computer's screen the outline floats above all by itself.
    (lispm-desktop-platinum-keep-in-front shown parent)))

(defun lispm-desktop-platinum-hide-outline ()
  "Take every outline away."
  (dolist (entry lispm-desktop-platinum--outline-frames)
    (dolist (frame (cdr entry))
      (when (and (frame-live-p frame) (frame-visible-p frame))
        (make-frame-invisible frame t)))))

(defun lispm-desktop-platinum-view-edges (frame)
  "Return FRAME's view edges in the coordinates used by child frames.
On NS, native edges include the toolbar above the Emacs view even
when tool-bar-lines is zero.  The view ends at the native bottom.
Use its pixel height to exclude just the toolbar, retaining borders."
  (let ((edges (frame-edges frame 'native-edges)))
    (if (eq (framep frame) 'ns)
        (pcase-let ((`(,left ,_ ,right ,bottom) edges))
          (list left (- bottom (frame-pixel-height frame)) right bottom))
      edges)))

(defun lispm-desktop-platinum-origin (parent)
  "Return where PARENT's inside starts on the computer's screen, (X . Y),
or (0 . 0) when PARENT is nil, the computer's screen itself."
  (if (null parent)
      '(0 . 0)
    (pcase-let ((`(,left ,top . ,_) (lispm-desktop-platinum-view-edges parent)))
      (cons left top))))

(defun lispm-desktop-platinum-tty-pointer ()
  "Return where the mouse is on a text terminal, (COLUMN . LINE) counted
from the top left of its root frame, or nil while that is not known.
The terminal reports the mouse within the frame it is over, see
`mouse-position'; a child frame's place within its parent carries that
out to the root, which holds still while a window over it moves."
  (pcase-let ((`(,frame ,x . ,y) (mouse-position)))
    (when (and (frame-live-p frame) (numberp x) (numberp y))
      (while (frame-parent frame)
        (pcase-let ((`(,left . ,top) (frame-position frame)))
          (setq x (+ x left)
                y (+ y top)
                frame (frame-parent frame))))
      (cons x y))))

(defun lispm-desktop-platinum--track-key-step (event tty)
  "Return (DX . DY) when EVENT is a keyboard directional step, or nil.
TTY scales steps to character cells instead of pixels."
  (when event
    (let* ((mods (event-modifiers event))
           (basic (event-basic-type event))
           (mult (if (memq 'shift mods) 3 1))
           (sx (* mult (if tty 2 24)))
           (sy (* mult (if tty 1 24))))
      (cond ((or (eq basic 'left) (memq event '(?\C-b ?b))) (cons (- sx) 0))
            ((or (eq basic 'right) (memq event '(?\C-f ?f))) (cons sx 0))
            ((or (eq basic 'up) (memq event '(?\C-p ?p))) (cons 0 (- sy)))
            ((or (eq basic 'down) (memq event '(?\C-n ?n))) (cons 0 sy))))))

(defun lispm-desktop-platinum-track (step &optional pointer start key-limit)
  "Follow the mouse while its button is held, calling STEP with how far it
has moved from START, (DX . DY) in pixels, whenever that changes.
POINTER, a function of no arguments, tells where the mouse is, (X . Y),
or nil when it cannot; by default, on the computer's screen, and on a
text terminal in cells of its root frame, see
`lispm-desktop-platinum-tty-pointer'.  START is by default where the
mouse is when the drag begins.  The mouse is looked at every
`lispm-desktop-platinum-drag-interval' seconds; on a text terminal,
which reports every move from cell to cell, as each move or click comes,
and only then.
Return (EVENT . DELTA): EVENT the button's release (or Return/Space when
confirmed from the keyboard), or nil when Escape or C-g gave the drag up;
DELTA the last move, or nil when it never moved.
Mac OS 9's mouse had one button, so any of the three let go ends the
drag: none leaves it following the mouse once every button is up.
Arrow keys and C-b/C-f/C-p/C-n also step DELTA from the keyboard, and
Return or Space confirms.  Optional KEY-LIMIT maps a keyboard delta
to its constrained displacement for the next step back."
  (let* ((tty (lispm-desktop-tty-p))
         (pointer (or pointer
                      (if tty
                          #'lispm-desktop-platinum-tty-pointer
                        #'mouse-absolute-pixel-position)))
         (start (or start (funcall pointer) '(0 . 0)))
         (kb-dx 0)
         (kb-dy 0)
         (delta nil)
         (event nil)
         (done nil))
    (condition-case nil
        (track-mouse
          (setq track-mouse 'dragging)
          (while (not done)
            ;; A terminal's keys and mouse reports are sequences, which a
            ;; read given up halfway would lose: there it waits for them.
            (setq event (lispm-ui-modal-read-event (unless tty lispm-desktop-platinum-drag-interval)))
            (when (and (not tty) (mouse-movement-p event)
                       (fboundp 'lispm-ui-modal-coalesce-mouse-move))
              (setq event (lispm-ui-modal-coalesce-mouse-move event)))
            (let ((key-step (lispm-desktop-platinum--track-key-step event tty)))
              (cond ((or (eq event 'lispm-ui-touch-cancel)
                         (and event (lispm-ui-modal-cancel-p event)))
                     (setq done t event nil))
                    ((memq event '(return ?\r ?\n ?\s))
                     (setq done t))
                    ((and event (not (mouse-movement-p event))
                          (memq (event-basic-type event) '(mouse-1 mouse-2 mouse-3))
                          (seq-intersection (event-modifiers event) '(click drag)))
                     (setq done t))
                    (key-step
                     ;; Keep outward steps for a possible Coherence drop.
                     ;; Discard excess only on the axis reversing direction,
                     ;; without rebasing the absolute mouse position.
                     (when key-limit
                       (pcase-let ((`(,x . ,y) (funcall key-limit (cons kb-dx kb-dy))))
                         (when (< (* (car key-step) (- kb-dx x)) 0) (setq kb-dx x))
                         (when (< (* (cdr key-step) (- kb-dy y)) 0) (setq kb-dy y))))
                     (setq kb-dx (+ kb-dx (car key-step))
                           kb-dy (+ kb-dy (cdr key-step)))
                     (let* ((place (and (not tty) (funcall pointer)))
                            (mx (if place (- (car place) (car start)) 0))
                            (my (if place (- (cdr place) (cdr start)) 0)))
                       (setq delta (cons (+ mx kb-dx) (+ my kb-dy)))
                       (funcall step delta))))
              (when-let* (((not key-step))
                          ((if tty
                               ;; A terminal tells where the mouse is within
                               ;; the frame under it, as that frame stood when
                               ;; the event was read: a window moved since
                               ;; would put it askew, and the release of a drag
                               ;; comes after the move that brought it there.
                               (and event
                                    (or (mouse-movement-p event)
                                        (memq 'click (event-modifiers event))))
                             (or (not done) event)))
                          (place (funcall pointer))
                          (now (cons (+ (- (car place) (car start)) kb-dx)
                                     (+ (- (cdr place) (cdr start)) kb-dy)))
                          ((not (or (equal now delta) (and (null delta) (equal now '(0 . 0)))))))
                (setq delta now)
                (funcall step delta)))))
      (quit (setq event nil)))
    (cons event delta)))

(defun lispm-desktop-platinum--moved-p (delta &optional cells)
  "Return non-nil when DELTA, as `lispm-desktop-platinum-track' returns it,
is a move rather than a hand's jitter in a click; CELLS non-nil when it
counts a text terminal's cells."
  (lispm-ui-modal-moved-p delta cells))

(defconst lispm-desktop-platinum-window-min-size '(200 . 100)
  "The least a window grows to: (WIDTH . HEIGHT) of its text, in pixels.")

(defun lispm-desktop-platinum--window-min-size (frame)
  "Return the least floating window FRAME grows to, (WIDTH . HEIGHT) of its
text: `lispm-desktop-platinum-window-min-size', and on a text terminal a
cell for 8 of its pixels across and 16 down, as a window opens there,
see `lispm-desktop-app-window--tty-geometry'."
  (pcase-let ((`(,width . ,height) lispm-desktop-platinum-window-min-size))
    (if (lispm-desktop-tty-p frame)
        (cons (/ width 8) (/ height 16))
      (cons width height))))

(defun lispm-desktop-platinum--press-pixels (event)
  "Return the screen pixel of the initial mouse press EVENT, if known.
On NS a child frame's edges count from its parent's view origin.
A tab, header or mode line reports a position within the whole window, while
text reports a position within its body.  Use these coordinates only
for the anchor.  Motion and release still need absolute pointer samples,
even when the mouse stays over a single image glyph."
  (when-let* ((event)
              (posn (event-start event))
              (window (posn-window posn))
              ((window-live-p window))
              (xy (posn-x-y posn))
              ((and (consp xy) (numberp (car xy)) (numberp (cdr xy)))))
    (pcase-let* ((edges (if (memq (posn-area posn) '(tab-line header-line mode-line))
                            (window-pixel-edges window)
                          (window-inside-pixel-edges window)))
                 (x (+ (car edges) (car xy)))
                 (y (+ (cadr edges) (cdr xy)))
                 (frame (window-frame window)))
      (while (frame-parent frame)
        (pcase-let ((`(,left . ,top) (frame-position frame)))
          (setq x (+ x left)
                y (+ y top)
                frame (frame-parent frame))))
      (pcase-let ((`(,left . ,top) (lispm-desktop-platinum-origin frame)))
        (cons (+ left x) (+ top y))))))

(defvar lispm-desktop-platinum-window-area-function nil
  "Function returning the usable area for a floating window.
The area is (LEFT TOP WIDTH HEIGHT) in the coordinate system of
`lispm-desktop-platinum-window-position'.  It bounds moves, growth
and zoom over a desktop.  A detached window only uses it to zoom to
the host screen's work area.")

(defvar lispm-desktop-platinum-window-drop-function nil
  "Function of a floating window and its proposed outer rectangle.
Return `out' if dropped there, beyond the desktop, it would detach.")

(defun lispm-desktop-platinum--move-rectangle (frame rectangle area)
  "Fit FRAME's proposed outer RECTANGLE on AREA unless it would detach.
Keep out-of-desktop windows moving freely on their host screen."
  (if (not area) rectangle
    (pcase-let* ((`(,left ,top ,width ,height) area)
                 (`(,x ,y ,w ,h) rectangle)
                 (fit-x (max left (min x (- (+ left width) w))))
                 (fit-y (max top (min y (- (+ top height) h)))))
      (if (or (and (= x fit-x) (= y fit-y))
              (and lispm-desktop-platinum-window-drop-function
                   (eq 'out (funcall lispm-desktop-platinum-window-drop-function frame rectangle))))
          rectangle
        (list fit-x fit-y w h)))))

(defun lispm-desktop-platinum--grow-length (length delta least limit)
  "Grow LENGTH by DELTA, keeping between LEAST change and LIMIT size.
A window already outside a bound stays put on an untouched axis."
  (+ length (max (min 0 least)
                 (if limit (min delta (max 0 (- limit length))) delta))))

(defun lispm-desktop-platinum-drag-outline (frame kind &optional press)
  "Move floating window FRAME, KIND `move', or grow it, KIND `grow', by an
outline the mouse drags, as Mac OS 9's DragWindow and GrowWindow did.
PRESS is the original button-down event, absent for keyboard commands.
The outline follows the mouse from where the button was pressed, see
`lispm-desktop-platinum-outline-lines'; the window moves or grows once,
when the button rises, comes in front and has the keyboard, and
`lispm-desktop-platinum-frame-moved-functions' run.  Escape or C-g gives
up and leaves it where it was; a press let go where it was is a click,
handed on.  On a text terminal, which draws no outline, the window
itself comes in front with the keyboard as the button goes down and
follows the mouse, and goes back where it was when the drag is given
up.  Return non-nil when the window moved or grew."
  (let* ((outer (lispm-desktop-platinum-window-outer frame))
         (parent (frame-parent outer))
         (origin (lispm-desktop-platinum-origin parent))
         (live (lispm-desktop-tty-p frame))
         (anchor (unless live (lispm-desktop-platinum--press-pixels press)))
         (position (frame-position outer))
         (area (and parent (not live) lispm-desktop-platinum-window-area-function
                    (funcall lispm-desktop-platinum-window-area-function frame)))
         ;; Grow only into the free space below and to the right.
         (room (when (and area (eq kind 'grow))
                 (pcase-let ((`(,left ,top ,w ,h) area))
                   (cons (- (+ left w) (car position)) (- (+ top h) (cdr position))))))
         (width (frame-pixel-width outer))
         (height (frame-pixel-height outer))
         (initial (list (car position) (cdr position) width height))
         (text (cons (frame-text-width frame) (frame-text-height frame)))
         (title (and (eq kind 'grow) (not (eq outer frame)) lispm-ui-title-bar-height))
         (least (let ((smallest (lispm-desktop-platinum--window-min-size frame)))
                  (cons (- (car smallest) (car text)) (- (cdr smallest) (cdr text)))))
         (rectangle
          (lambda (delta)
            (if (eq kind 'move)
                (lispm-desktop-platinum--move-rectangle
                 frame (list (+ (car position) (car delta))
                             (+ (cdr position) (cdr delta)) width height) area)
              (list (car position) (cdr position)
                    (lispm-desktop-platinum--grow-length width (car delta) (car least) (car room))
                    (lispm-desktop-platinum--grow-length height (cdr delta) (cdr least) (cdr room))))))
         (keyboard nil)
         (key-limit
          (unless live
            (lambda (delta)
              (setq keyboard t)
              (pcase-let ((`(,x ,y ,w ,h) (funcall rectangle delta)))
                (if (eq kind 'move)
                    (cons (- x (car position)) (- y (cdr position)))
                  (cons (- w width) (- h height)))))))
         (place
          (lambda (bounds)
            (pcase-let ((`(,x ,y ,new-width ,new-height) bounds))
              (if (eq kind 'move)
                  (set-frame-position outer x y)
                (set-frame-size frame (+ (car text) (- new-width width))
                                (+ (cdr text) (- new-height height)) t)
                (lispm-desktop-platinum-frame-update frame)))))
         (shown nil)
         (preview
          (lambda (delta)
            ;; A key step back can land just one pixel from the initial
            ;; rectangle.  Jitter suppression applies to the mouse alone.
            (let* ((rect (and (or keyboard (lispm-desktop-platinum--moved-p delta))
                              (funcall rectangle delta)))
                   (next (unless (equal rect initial) rect)))
              (unless (equal shown next)
                (setq shown next)
                (if next
                    (lispm-desktop-platinum-show-outline
                     parent (apply #'lispm-desktop-platinum-outline-lines kind
                                   (append next (list title))) origin)
                  (lispm-desktop-platinum-hide-outline))))))
         (result
          (progn
            (when live
              (select-frame-set-input-focus frame)
              (lispm-desktop-platinum-raise-window frame))
            (unwind-protect
                (lispm-desktop-platinum-track
                 (if live (lambda (delta) (funcall place (funcall rectangle delta))) preview)
                 nil anchor key-limit)
              (lispm-desktop-platinum-hide-outline))))
         (event (car result))
         (delta (cdr result)))
    (cond ((and event (if live (lispm-desktop-platinum--moved-p delta t) shown))
           (unless live
             (funcall place shown))
           (select-frame-set-input-focus frame)
           (lispm-desktop-platinum-raise-window frame)
           (run-hook-with-args 'lispm-desktop-platinum-frame-moved-functions frame)
           t)
          (t
           ;; Given up, or a click: a window that followed the mouse goes
           ;; back where it was.
           (when (and live delta)
             (funcall place initial))
           (when event
             ;; A click: what a click there does, it does.
             (if (and (memq 'click (event-modifiers event))
                      (not (lispm-desktop-platinum--moved-p delta live)))
                 (push event unread-command-events)
               (select-frame-set-input-focus frame)))
           nil))))

(defun lispm-desktop-platinum-move-window-interactively (&optional frame)
  "Move floating window FRAME (or the selected floating frame) via outline.
Arrow keys or C-b/C-f/C-p/C-n move the outline (Shift moves faster),
Return or Space confirms, and Escape or C-g cancels."
  (interactive)
  (let ((frame (or frame (selected-frame))))
    (unless (and (frame-live-p frame) (frame-parameter frame 'lispm-desktop-window))
      (user-error "The selected window is not a floating window"))
    (message "Move window: arrow keys or C-f/C-b/C-n/C-p (Shift for fast), RET to confirm, C-g to cancel")
    (prog1 (lispm-desktop-platinum-drag-outline frame 'move)
      (message nil))))

(defun lispm-desktop-platinum-resize-window-interactively (&optional frame)
  "Resize floating window FRAME (or the selected floating frame) via outline.
Arrow keys or C-b/C-f/C-p/C-n resize the outline (Shift resizes faster),
Return or Space confirms, and Escape or C-g cancels."
  (interactive)
  (let ((frame (or frame (selected-frame))))
    (unless (and (frame-live-p frame) (frame-parameter frame 'lispm-desktop-window))
      (user-error "The selected window is not a floating window"))
    (message "Resize window: arrow keys or C-f/C-b/C-n/C-p (Shift for fast), RET to confirm, C-g to cancel")
    (prog1 (lispm-desktop-platinum-drag-outline frame 'grow)
      (message nil))))

(defun lispm-desktop-platinum-sweep-outline (&optional parent)
  "Sweep a rubber-band outline on PARENT with the mouse and return its geometry.
Return (LEFT TOP WIDTH HEIGHT) when dragged, (LEFT TOP nil nil) on a click,
`default' on Return/Space or non-graphical displays, or `cancel' on quit."
  (if (or noninteractive (lispm-desktop-tty-p parent) (not (display-graphic-p parent)))
      'default
    (let ((origin (lispm-desktop-platinum-origin parent))
          (min-size (lispm-desktop-platinum--window-min-size parent))
          (done nil))
      (message "Sweep a rectangle with the mouse to place the window (click for default size, RET for default, C-g to cancel)")
      (while (not done)
        (let ((ev (lispm-ui-modal-read)))
          (cond ((lispm-ui-modal-cancel-p ev)
                 (setq done 'cancel))
                ((or (lispm-ui-modal-confirm-p ev) (eq (lispm-ui-modal-role ev) 'press))
                 (setq done 'default))
                ((and (eventp ev)
                      (memq (event-basic-type ev) '(mouse-1 mouse-2 mouse-3))
                      (memq 'down (event-modifiers ev)))
                 (setq done 'mouse))
                ((and (eventp ev)
                      (memq (event-basic-type ev) '(mouse-1 mouse-2 mouse-3))
                      (memq 'click (event-modifiers ev)))
                 (let ((abs-pos (or (mouse-absolute-pixel-position) '(0 . 0))))
                   (setq done (list (- (car abs-pos) (car origin))
                                    (- (cdr abs-pos) (cdr origin))
                                    nil nil)))))))
      (message nil)
      (if (not (eq done 'mouse))
          done
        (let* ((start (or (mouse-absolute-pixel-position) '(0 . 0)))
               (sx (- (car start) (car origin)))
               (sy (- (cdr start) (cdr origin)))
               (rect (lambda (delta)
                       (let ((dx (car delta))
                             (dy (cdr delta)))
                         (list (+ sx (min 0 dx))
                               (+ sy (min 0 dy))
                               (max (car min-size) (abs dx))
                               (max (cdr min-size) (abs dy))))))
               (result
                (unwind-protect
                    (lispm-desktop-platinum-track
                     (lambda (delta)
                       (lispm-desktop-platinum-show-outline
                        parent
                        (apply #'lispm-desktop-platinum-outline-lines 'grow
                               (append (funcall rect delta) (list lispm-ui-title-bar-height)))
                        origin))
                     nil start)
                  (lispm-desktop-platinum-hide-outline)))
               (event (car result))
               (delta (cdr result)))
          (cond ((null event) 'cancel)
                ((lispm-desktop-platinum--moved-p delta)
                 (funcall rect delta))
                (t
                 (list sx sy nil nil))))))))

(provide 'lispm-desktop-platinum-frames-drag)
;;; lispm-desktop-platinum-frames-drag.el ends here
