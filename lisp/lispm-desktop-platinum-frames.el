;;; lispm-desktop-platinum-frames.el --- Floating windows: their frames, bottoms, moves and growth  -*- lexical-binding: t; -*-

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

;; What makes a child frame a Mac OS 9 window: the frame drawn round it,
;; its bottom edge with placards and the grow box, rolling it up into its
;; title bar, and moving and growing it by an outline.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-desktop-platinum-controls)
(require 'lispm-desktop-platinum-icons)
(require 'lispm-desktop-platinum-placards)
(require 'lispm-ui-modal)


;;;; A window's title, its moves and rolling it up


(defvar-local lispm-desktop-platinum-window-title nil
  "Title the window of this buffer shows instead of the buffer's own name:
a string, or a function returning one when the window is drawn, as a
title in words of the language LispM speaks is, see
lispm-desktop-i18n.el.")

(defun lispm-desktop-platinum-title-text (&optional buffer)
  "Return the title `lispm-desktop-platinum-window-title' gives BUFFER's window,
by default the current buffer's, or nil."
  (let ((title (buffer-local-value 'lispm-desktop-platinum-window-title (or buffer (current-buffer)))))
    (if (functionp title)
        (with-current-buffer (or buffer (current-buffer)) (funcall title))
      title)))

(defvar-local lispm-desktop-platinum-window-icon nil
  "Icon the window of this buffer shows before its title, a string.")

(defvar lispm-desktop-platinum-frame-moved-functions nil
  "Functions called with a floating window once it was moved or grown by
its outline, from its title bar, its frame or its grow box, so it can be
kept in place.")

(defvar lispm-desktop-platinum-window-framed-functions nil
  "Functions called with a floating window once a frame is drawn for it,
in `lispm-desktop-platinum-frame-window'.  What shows the window elsewhere,
as an application's process does, draws it again, its frame with it, now
that the window stands in one: what the process shows of the window has to
be of its frame.")

(defun lispm-desktop-platinum--movable-p (frame)
  "Return non-nil when FRAME moves by its title bar: a child frame, or a
floating window out on the computer's screen."
  (or (frame-parent frame) (frame-parameter frame 'lispm-desktop-window)))

(defconst lispm-desktop-platinum-resize-corners
  '((left top . 12) (right top . 12) (left bottom . 12) (right bottom . 15))
  "Where macOS takes a press on an undecorated frame as resizing it from a
corner: (SIDE END . SQUARE), a square SQUARE pixels on a side, in the
frame, at its SIDE and END.  Between the corners it takes three pixels
along each edge, and nothing outside the frame.  So AppKit reports a
borderless resizable window on macOS 27, as an undecorated frame is; see
\"Window frames\" in lispm-desktop-platinum-frames.el.")

(defun lispm-desktop-platinum--title-moves-frame-p (window)
  "Return non-nil when dragging WINDOW's title bar moves its frame."
  (and (lispm-desktop-platinum--movable-p (window-frame window))
       (window-at-side-p window 'top)))

(defun lispm-desktop-platinum--title-press (event)
  "Move the child frame whose top title bar EVENT pressed, as a window.
A window at the top of a child frame, such as the floating editor's
title strip, moves the frame by its outline, as Mac OS 9 moved a window
by its title, see `lispm-desktop-platinum-drag-outline'; elsewhere the
press does nothing and the release selects the window."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (when (and (window-live-p window) (lispm-desktop-platinum--title-moves-frame-p window))
      (lispm-desktop-platinum-drag-outline (window-frame window) 'move event))))

(defun lispm-desktop-platinum-space (width)
  "Return a blank WIDTH pixels wide."
  (propertize " " 'display `(space :width (,(max 0 width)))))

(defconst lispm-desktop-platinum--rolled-up-locals
  '((window-min-height . 1) (window-safe-min-height . 0)
    (window-resize-pixelwise . t) (window-scroll-functions . nil))
  "The values the buffer of a rolled-up window holds as its own.
A window keeps `window-min-height' lines and, under its tab line, a line
of `window-safe-min-height', rounded up to whole lines unless resized
pixelwise; with these, it may be as short as its tab line.  With no line
of its text in sight, Emacs scrolls it at every redisplay, so no
`window-scroll-functions' run on it: the scroll bars' would have Emacs
redisplay again at once, and again.")

(cl-defgeneric lispm-desktop-platinum-roll-up (frame height)
  "Roll floating window FRAME up to HEIGHT pixels, as Mac OS 9's
WindowShade rolled a window up into its title bar.  FRAME's one window
may be as short as its title bar, its tab line: its buffer holds the
values of `lispm-desktop-platinum--rolled-up-locals' until
`lispm-desktop-platinum-roll-down'.  FRAME stays a pixel taller than a
line of its font, as Emacs drops the tab line of a window no taller."
  (let ((buffer (window-buffer (frame-root-window frame))))
    (with-current-buffer buffer
      (pcase-dolist (`(,variable . ,value) lispm-desktop-platinum--rolled-up-locals)
        (set (make-local-variable variable) value)))
    (set-frame-parameter frame 'lispm-desktop-platinum-rolled-up
                         (cons buffer (frame-text-height frame)))
    (set-frame-height frame (max height (1+ (frame-char-height frame))) nil t)))

(defun lispm-desktop-platinum-rolled-up-height (frame)
  "Return the height in pixels of FRAME's text before it was rolled up, or
nil when FRAME is not rolled up."
  (cdr (frame-parameter frame 'lispm-desktop-platinum-rolled-up)))

(cl-defgeneric lispm-desktop-platinum-roll-down (frame height)
  "Roll floating window FRAME, rolled up by `lispm-desktop-platinum-roll-up',
down again to HEIGHT pixels."
  (when-let* ((buffer (car (frame-parameter frame 'lispm-desktop-platinum-rolled-up)))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (dolist (local lispm-desktop-platinum--rolled-up-locals)
        (kill-local-variable (car local)))))
  (set-frame-parameter frame 'lispm-desktop-platinum-rolled-up nil)
  (set-frame-height frame height nil t))

;;;; Window bottoms

(defvar-local lispm-desktop-platinum-info nil
  "What the bottom of this buffer's window says instead of the buffer's state.
List windows set it, as Finder's windows counted their items: a string,
or a function returning one when the window is drawn.  A function may
return a list of strings instead, each on a placard of its own, or nil
for none: an application's window says only what it has to say.")

(defconst lispm-desktop-platinum--grow-ridges
  '("wwwwwwwwwwwwwww" "w" "w" "w       ww" "w      w h" "w     w h ww" "w    w h w h"
    "w   w h w h ww" "w  w h w h w h" "w  ih w h w h" "w    w h w h" "w    ih w h"
    "w      w h" "w      ih" "w")
  "The inside of Mac OS 9's grow box, a row of pixels a string: lit along
its top and left (w), crossed by three diagonal ridges, each a lit line
beside a shaded one (h), softened at their lower ends (i).")

(cl-defgeneric lispm-desktop-platinum-draw-grow-box (palette height)
  "Return an SVG of the grow box, the ridged square in a window's corner.
It is sixteen pixels square, outlined along its top and left, in
PALETTE's greys, centred in HEIGHT pixels."
  (let* ((s 16)
         (svg (svg-create s height))
         (y (/ (- height s) 2)))
    (lispm-ui-svg-fill svg 0 0 s height (plist-get palette :chrome))
    (lispm-ui-svg-fill svg 0 y s s (plist-get palette :outline))
    (lispm-ui-svg-fill svg 1 (1+ y) (1- s) (1- s) (lispm-ui-grey palette #xCC))
    (lispm-ui-svg-pixel-map svg 1 (1+ y) lispm-desktop-platinum--grow-ridges
                                      `((?w . ,(lispm-ui-grey palette #xFF))
                                        (?h . ,(lispm-ui-grey palette #x77))
                                        (?i . ,(lispm-ui-grey palette #xAA))))
    svg))

(defun lispm-desktop-platinum--grow-press (event)
  "Resize the child frame whose grow box EVENT pressed, from its corner, by
its outline, as Mac OS 9's GrowWindow did, see
`lispm-desktop-platinum-drag-outline'.  Floating windows resize so;
elsewhere windows tile, and the grow box only marks the corner."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (frame (and (windowp window) (window-frame window))))
    (when (and frame (lispm-desktop-platinum--movable-p frame))
      (lispm-desktop-platinum-drag-outline frame 'grow event))))

(defvar lispm-desktop-platinum--grow-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "<mode-line> <down-mouse-1>" #'lispm-desktop-platinum--grow-press)
    (keymap-set map "<mode-line> <mouse-1>" #'ignore)
    map)
  "Keymap of the grow box.")

(defun lispm-desktop-platinum--grow-box ()
  "Return the grow box as a string, a corner of text on a text terminal."
  (propertize (if (lispm-desktop-tty-p) "◢" " ")
              'display (unless (lispm-desktop-tty-p)
                         (lispm-ui-image
                            (list 'grow)
                            (lambda () (lispm-desktop-platinum-draw-grow-box lispm-ui-current-palette
                                                                             lispm-desktop-platinum-title-height))))
              'keymap lispm-desktop-platinum--grow-map))

(defvar evil-mode-line-tag)

(defun lispm-desktop-platinum--titled-p ()
  "Return non-nil when the window whose bottom edge is drawn, selected while
it is, shows a title bar, which names its document."
  (let ((title (window-parameter (selected-window) 'tab-line-format)))
    (if title (not (eq title 'none)) tab-line-format)))

(defun lispm-desktop-platinum--between-placards ()
  "Return the gap between two placards: four pixels, a column on a text
terminal."
  (if (lispm-desktop-tty-p) 1 4))

(defun lispm-desktop-platinum--placards (placards)
  "Return PLACARDS, strings `lispm-desktop-platinum-placard' returned, set
side by side on a window's bottom edge."
  (mapconcat #'identity placards (if (lispm-desktop-tty-p)
                                     " "
                                   (lispm-desktop-platinum-space (lispm-desktop-platinum--between-placards)))))

(defvar lispm-desktop-platinum-active-function)

(defvar lispm-desktop-platinum--left-width nil
  "The window whose bottom edge was drawn last and the width of its left,
which its right, drawn next, fits beside.")

(defun lispm-desktop-platinum--bottom-active-p ()
  "Return non-nil when the window whose bottom edge is drawn is active."
  (or (mode-line-window-selected-p)
      (when-let* ((active lispm-desktop-platinum-active-function))
        (funcall active (selected-window)))))

(defun lispm-desktop-platinum-mode-line-left ()
  "The left of a window's bottom edge: the editing state, the document's
name where no title bar names it, and its placards, see
`lispm-desktop-platinum-document-placards'.  The title bar's close box
tells whether the document is saved.  A list window shows its
`lispm-desktop-platinum-info' instead."
  (let* ((active (lispm-desktop-platinum--bottom-active-p))
         (chrome (window-parameter (selected-window) 'lispm-desktop-chrome))
         (strut (if (lispm-desktop-tty-p) 1 8))
         (placards
          (if lispm-desktop-platinum-info
              (append
               (unless (or chrome (window-parameter (selected-window) 'window-side))
                 (lispm-desktop-platinum-look-placards active))
               (mapcar (lambda (text) (lispm-desktop-platinum-placard text :active active))
                       (seq-remove (lambda (s) (or (not (stringp s)) (string-empty-p s)))
                                   (ensure-list (if (functionp lispm-desktop-platinum-info)
                                                    (funcall lispm-desktop-platinum-info)
                                                  lispm-desktop-platinum-info)))))
            (append
             (when (and (bound-and-true-p evil-local-mode) (stringp evil-mode-line-tag))
               (list (lispm-desktop-platinum-placard
                      (string-trim (substring-no-properties evil-mode-line-tag) "[ <]+" "[> ]+")
                      :active active)))
             (unless (lispm-desktop-platinum--titled-p)
               (list (lispm-desktop-platinum-placard (or (lispm-desktop-platinum-title-text) (buffer-name))
                                                     :active active)))
             (lispm-desktop-platinum-document-placards active)))))
    (setq lispm-desktop-platinum--left-width
          (cons (selected-window)
                (+ strut
                   (apply #'+ (mapcar #'lispm-desktop-platinum-placard-width placards))
                   (* (lispm-desktop-platinum--between-placards) (length placards)))))
    (concat (propertize " " 'display (lispm-desktop-platinum--strut 8))
            (lispm-desktop-platinum--placards placards))))

(defun lispm-desktop-platinum--grow-box-visible-p (window)
  "Return non-nil when WINDOW can resize from its bottom-right grow box."
  (and (windowp window)
       (lispm-desktop-platinum--movable-p (window-frame window))
       (not (window-parameter window 'window-side))
       (not (window-parameter window 'lispm-desktop-chrome))))

(defun lispm-desktop-platinum-mode-line-right ()
  "The right of a window's bottom edge: the buffer's placards, see
`lispm-desktop-platinum-state-placards', those that fit beside the left,
see `lispm-desktop-platinum-fit-placards', and the grow box.  Only the
active window shows the grow box, and only where the window can be
resized; tiled and side windows cannot."
  (let* ((active (lispm-desktop-platinum--bottom-active-p))
         (gap (lispm-desktop-platinum--between-placards))
         (left (if (eq (car lispm-desktop-platinum--left-width) (selected-window))
                   (cdr lispm-desktop-platinum--left-width)
                 0))
         ;; The grow box and the blanks about it, and a gap from the left.
         (corner (if (lispm-desktop-tty-p) 4 (+ 6 16 3 (* 2 gap))))
         (parts (unless lispm-desktop-platinum-info
                  (lispm-desktop-platinum-fit-placards
                   (lispm-desktop-platinum-state-placards active)
                   (- (window-pixel-width) left corner) gap))))
    (concat (lispm-desktop-platinum--placards parts)
            (propertize " " 'display `(space :width (,(lispm-desktop-px 6))))
            (if (and active (lispm-desktop-platinum--grow-box-visible-p (selected-window)))
                (lispm-desktop-platinum--grow-box)
              (lispm-desktop-platinum-space (if (lispm-desktop-tty-p) 1 16)))
            (lispm-desktop-platinum-space (lispm-desktop-px 3)))))

(defun lispm-desktop-platinum--aligned-right ()
  "Measure and show the same right-hand placards for this window."
  ;; Emacs formats everything after the alignment marker to measure it.
  ;; Give it the rendered string so it needn't build the placards twice.
  (let* ((right (lispm-desktop-platinum-mode-line-right))
         (mode-line-format (list 'mode-line-format-right-align right)))
    (list "" (format-mode-line 'mode-line-format-right-align) right)))

(defconst lispm-desktop-platinum-mode-line-format
  '((:eval (lispm-desktop-platinum-mode-line-left))
    (:eval (lispm-desktop-platinum--aligned-right)))
  "The mode line of every window: its bottom edge, laid out as Mac OS 9's.")

;;;; Window frames
;;
;; A floating window (a child frame with the parameter
;; `lispm-desktop-window', as the Finder window, Control Panels, the
;; floating editor and browser) is framed as Mac OS 9 framed its windows,
;; and is one window, as Mac OS 9's was.  Its Window Manager kept a window
;; as one object: the structure its definition drew, about the content
;; the application drew.  Here the frame drawing a window's outline, lit
;; band, content line and drop shadow, see
;; `lispm-desktop-platinum-draw-window-frame', is the parent of the
;; window's own frame, which stands in it at
;; `lispm-desktop-platinum-frame-inset':
;;
;;   screen ── the window's frame ── the window: title bar, content, bottom
;;
;; The window system moves, orders, shows and hides a child frame with
;; its parent, so the two go together of themselves.  Kept here is only
;; what it leaves to Emacs: the frame is its window's size and the insets,
;; and drawn active while its window is.  Whatever moves, raises, shows or
;; hides a floating window does it to the frame carrying it, through
;; `lispm-desktop-platinum-move-window', `lispm-desktop-platinum-raise-window',
;; `lispm-desktop-platinum-show-window' and `lispm-desktop-platinum-hide-window'.
;; Pressed, the frame moves its window, as Mac OS 9's did; see "Moving and
;; growing windows" below.
;;
;; On macOS the window system also resizes an undecorated frame, as both
;; are, dragged by its edges, behind Emacs's back, and parts the two:
;;
;;   the window's left or top edge   the window moves in its frame, which
;;                                   follows it there
;;   the frame's edge                the frame alone changes, and the
;;                                   window takes the size it leaves it
;;
;; and the window is then kept in place as after its grow box.  A theme
;; changing the frame's font changes its size too, and that is only undone.

(defcustom lispm-desktop-platinum-window-frames t
  "Non-nil frames floating windows as Mac OS 9 framed its windows."
  :type 'boolean
  :group 'lispm-desktop-platinum)

(defun lispm-desktop-platinum-window-border ()
  "Return the border width a floating window's own frame takes: none
where its frame is drawn for it, a pixel of outline where it is not."
  (if lispm-desktop-platinum-window-frames 0 1))

(defun lispm-desktop-platinum--frameable-p (frame)
  "Return non-nil when FRAME is a floating window to be framed.
A window with the frame parameter `lispm-desktop-platinum-own-frame'
draws its own, as a Mac OS 9 window whose definition function drew a
structure of its own: Stickies' notes, an edge of their colour."
  (and lispm-desktop-platinum-window-frames lispm-ui-current-palette
       (frame-live-p frame) (display-graphic-p frame)
       (frame-parameter frame 'lispm-desktop-window)
       (not (frame-parameter frame 'lispm-desktop-platinum-own-frame))))

(defun lispm-desktop-platinum-window-frame-p (frame)
  "Return the floating window FRAME draws the frame of, or nil when FRAME
draws no window's frame."
  (let ((window (frame-parameter frame 'lispm-desktop-platinum-frames)))
    (and (frame-live-p window) window)))

(defun lispm-desktop-platinum-chrome-frame-p (frame)
  "Return non-nil when FRAME draws only a part of a window: its frame, or a
line of the outline a window moves or grows by."
  (or (frame-parameter frame 'lispm-desktop-platinum-frames)
      (frame-parameter frame 'lispm-desktop-platinum-outline)))

(defun lispm-desktop-platinum-window-outer (frame)
  "Return the frame carrying floating window FRAME: the frame drawing its
frame, its parent, or FRAME itself while it is not framed."
  (let ((parent (frame-parent frame)))
    (if (and parent (eq (frame-parameter parent 'lispm-desktop-platinum-frames) frame))
        parent
      frame)))

(defun lispm-desktop-platinum--framed-p (frame)
  "Return non-nil when floating window FRAME stands in a frame drawn for it."
  (not (eq (lispm-desktop-platinum-window-outer frame) frame)))

(defun lispm-desktop-platinum-window-parent (frame)
  "Return the frame floating window FRAME floats over, its screen, or nil
while it is out on the computer's screen, a window of its own."
  (frame-parent (lispm-desktop-platinum-window-outer frame)))

(defun lispm-desktop-platinum--inset (frame)
  "Return where floating window FRAME stands in the frame carrying it:
\(LEFT . TOP) pixels."
  (if (lispm-desktop-platinum--framed-p frame)
      lispm-desktop-platinum-frame-inset
    '(0 . 0)))

(defun lispm-desktop-platinum-frame-margins ()
  "Return what a window's frame takes around the window standing in it:
\(LEFT TOP RIGHT BOTTOM) pixels.  Past `lispm-desktop-platinum-frame-inset',
it is as wide on the right and at the bottom as on the left, and a pixel
of shadow more."
  (pcase-let ((`(,side . ,top) lispm-desktop-platinum-frame-inset))
    (list side top (1+ side) (1+ side))))

(defun lispm-desktop-platinum-page-viewport (width height min-width min-height)
  "Fit a page of at least MIN-WIDTH by MIN-HEIGHT into WIDTH by HEIGHT.
Keep the SVG canvas large enough to include all controls.  Its default
xMidYMid meet alignment centres the scaled canvas inside the image."
  (let* ((w (max width min-width))
         (h (max height min-height))
         (scale (min (/ (float width) w) (/ (float height) h))))
    (list :canvas (list w h) :scale scale
          :offset (cons (/ (- width (* scale w)) 2)
                        (/ (- height (* scale h)) 2)))))

(defun lispm-desktop-platinum-page-point (viewport x y)
  "Map image pixels X, Y to a page's SVG coordinates in VIEWPORT."
  (let ((offset (plist-get viewport :offset))
        (scale (plist-get viewport :scale)))
    (when (> scale 0)
      (cons (/ (- x (car offset)) scale)
            (/ (- y (cdr offset)) scale)))))

(defun lispm-desktop-platinum-window-margins (frame)
  "Return what the frame carrying floating window FRAME takes around it:
\(LEFT TOP RIGHT BOTTOM) pixels, see `lispm-desktop-platinum-frame-margins',
or none while FRAME is not framed."
  (if (lispm-desktop-platinum--framed-p frame)
      (lispm-desktop-platinum-frame-margins)
    (list 0 0 0 0)))

(defun lispm-desktop-platinum-window-position (frame)
  "Return where floating window FRAME stands, (X . Y) in pixels: over its
screen, counted from the screen's inside as a child frame's position is,
or on the computer's screen while it is out."
  (pcase-let ((`(,x . ,y) (frame-position (lispm-desktop-platinum-window-outer frame)))
              (`(,left . ,top) (lispm-desktop-platinum--inset frame)))
    (cons (+ x left) (+ y top))))

(defun lispm-desktop-platinum-move-window (frame x y)
  "Move floating window FRAME to X, Y, as `lispm-desktop-platinum-window-position'
counts: the frame carrying it moves, and it with the frame."
  (pcase-let ((`(,left . ,top) (lispm-desktop-platinum--inset frame)))
    (set-frame-position (lispm-desktop-platinum-window-outer frame) (- x left) (- y top))))

(defun lispm-desktop-platinum-raise-window (frame)
  "Raise floating window FRAME over the other windows, its frame with it.
Raised alone, a framed window would come up only within its frame."
  (let ((outer (lispm-desktop-platinum-window-outer frame)))
    (unless (eq outer frame)
      (raise-frame outer))
    (raise-frame frame)))

(defun lispm-desktop-platinum-show-window (frame)
  "Show floating window FRAME in its frame, framing it first when it is to
be framed, see `lispm-desktop-platinum-frame-window'."
  (set-frame-parameter frame 'lispm-desktop-buried nil)
  (let ((was-framed (lispm-desktop-platinum--framed-p frame)))
    (lispm-desktop-platinum-frame-window frame)
    (let ((outer (lispm-desktop-platinum-window-outer frame)))
      (unless (eq outer frame)
        (when was-framed
          (lispm-desktop-platinum-frame-update frame))
        (unless (frame-visible-p outer)
          (make-frame-visible outer)))
      (let ((before (unless (eq outer frame)
                      (lispm-desktop-platinum--frame-size frame))))
        (unless (frame-visible-p frame)
          (make-frame-visible frame))
        (unless (eq outer frame)
          (let ((after (lispm-desktop-platinum--frame-size frame)))
            (when (or (not (equal before after))
                      (not (= (frame-pixel-width outer) (car after)))
                      (not (= (frame-pixel-height outer) (cdr after))))
              (lispm-desktop-platinum-frame-update frame))))))))

(defun lispm-desktop-platinum-hide-window (frame)
  "Hide floating window FRAME, and its frame with it."
  (let ((outer (lispm-desktop-platinum-window-outer frame)))
    (make-frame-invisible frame t)
    (unless (eq outer frame)
      (make-frame-invisible outer t))))

(defvar lispm-desktop-platinum--frame-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "<down-mouse-1>" #'lispm-desktop-platinum--frame-press)
    (keymap-set map "<mouse-1>" #'ignore)
    (keymap-set map "<drag-mouse-1>" #'ignore)
    map)
  "Keymap of a window's frame: pressed, it moves its window.")

(defun lispm-desktop-platinum--make-window-frame (frame)
  "Return a new frame to draw the frame of floating window FRAME in, over
what FRAME floats over, not yet shown.  It takes no focus, and hooks run
for new frames do not see it."
  (let* ((buffer (generate-new-buffer " *lispm-desktop-window-frame*"))
         (outer (let ((after-make-frame-functions nil)
                      (before-make-frame-hook nil))
                  (make-frame
                   `((parent-frame . ,(frame-parent frame))
                     (minibuffer . nil) (no-accept-focus . t) (no-focus-on-map . t)
                     (undecorated . t) (unsplittable . t) (no-other-frame . t)
                     (skip-taskbar . t) (desktop-dont-save . t)
                     (internal-border-width . 0) (child-frame-border-width . 0)
                     (left-fringe . 0) (right-fringe . 0)
                     (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
                     (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
                     (line-spacing . 0) (cursor-type . nil) (no-special-glyphs . t)
                     (visibility . nil)
                     (background-color . ,(lispm-ui-color :chrome))
                     (lispm-desktop-platinum-frames . ,frame)
                     ;; Out on the computer's screen, it is the window's.
                     (lispm-desktop-out . ,(frame-parameter frame 'lispm-desktop-out))
                     (width . 2) (height . 1))))))
    (with-current-buffer buffer
      (setq-local mode-line-format nil header-line-format nil tab-line-format nil
                  cursor-type nil cursor-in-non-selected-windows nil
                  truncate-lines t auto-hscroll-mode nil
                  ;; About a window rolled up, the frame is shorter than
                  ;; the four lines Emacs otherwise keeps it to.
                  window-min-height 1)
      (use-local-map lispm-desktop-platinum--frame-map))
    (let ((root (frame-root-window outer)))
      (set-window-buffer root buffer)
      (set-window-dedicated-p root t)
      (set-window-fringes root 0 0))
    outer))

(defun lispm-desktop-platinum-frame-window (frame)
  "Frame floating window FRAME when it is to be framed and is not yet: the
frame drawing its frame takes its place, and FRAME stands in it.
Return FRAME."
  (when (and (lispm-desktop-platinum--frameable-p frame)
             (not (lispm-desktop-platinum--framed-p frame)))
    (pcase-let* ((`(,x . ,y) (frame-position frame))
                 (`(,left . ,top) lispm-desktop-platinum-frame-inset)
                 (outer (lispm-desktop-platinum--make-window-frame frame)))
      (set-frame-parameter frame 'lispm-desktop-platinum-frame outer)
      (lispm-desktop-platinum-frame-update frame)
      (set-frame-position outer (- x left) (- y top))
      (when (frame-visible-p frame)
        (make-frame-visible outer))
      (modify-frame-parameters frame `((parent-frame . ,outer)))
      ;; Emacs takes a frame just given a parent to be where it was asked
      ;; to be before.
      (lispm-desktop-platinum--stand-in-frame frame))
    (run-hook-with-args 'lispm-desktop-platinum-window-framed-functions frame))
  frame)

(defun lispm-desktop-platinum--stand-in-frame (frame)
  "Put floating window FRAME at the insets in the frame carrying it.  Emacs
may take FRAME to be there already while the window system has it
elsewhere; moved by a pixel first, it is placed anew."
  (pcase-let ((`(,left . ,top) lispm-desktop-platinum-frame-inset))
    (set-frame-position frame (1+ left) top)
    (set-frame-position frame left top)))

(defun lispm-desktop-platinum--frame-size (frame)
  "Return the size of the frame of floating window FRAME: (WIDTH . HEIGHT)
in pixels, FRAME's and its margins, see `lispm-desktop-platinum-frame-margins'."
  (pcase-let ((`(,left ,top ,right ,bottom) (lispm-desktop-platinum-frame-margins)))
    (cons (+ (frame-pixel-width frame) left right)
          (+ (frame-pixel-height frame) top bottom))))

(defvar lispm-desktop-platinum-window-min-size)

(defun lispm-desktop-platinum--frame-follow (frame outer)
  "Bring floating window FRAME and OUTER, the frame drawing its frame,
together again after the window system resized either from its edges, as
\"Window frames\" above tells.  Return non-nil when it had."
  (when (eq (frame-parent frame) outer)
    (pcase-let ((`(,left . ,top) lispm-desktop-platinum-frame-inset)
                (`(,x . ,y) (frame-position frame))
                (size (frame-parameter outer 'lispm-desktop-platinum-size)))
      (cond ((not (and (= x left) (= y top)))
             ;; The window's left or top edge: it moved in its frame, and
             ;; the frame follows it there.
             (pcase-let ((`(,outer-x . ,outer-y) (frame-position outer)))
               (set-frame-position outer (+ outer-x (- x left)) (+ outer-y (- y top))))
             (set-frame-position frame left top)
             t)
            ((and size
                  ;; None of the sizes it was given lately: the window
                  ;; system tells of each a while after it was set.
                  (not (member (cons (frame-pixel-width outer) (frame-pixel-height outer))
                               (frame-parameter outer 'lispm-desktop-platinum-sizes)))
                  ;; Neither the window's size changed nor the frame's font.
                  (equal (lispm-desktop-platinum--frame-size frame) size)
                  (equal (frame-parameter outer 'font)
                         (frame-parameter outer 'lispm-desktop-platinum-font)))
             ;; The frame's edge: the window takes the size it leaves it, a
             ;; rolled-up window only its width, and stands in it again,
             ;; where the frame's left or top edge went.
             (let ((least lispm-desktop-platinum-window-min-size)
                   (width (+ (frame-text-width frame) (- (frame-pixel-width outer) (car size))))
                   (height (+ (frame-text-height frame) (- (frame-pixel-height outer) (cdr size)))))
               (set-frame-size frame (max (car least) width)
                               (if (lispm-desktop-platinum-rolled-up-height frame)
                                   (frame-text-height frame)
                                 (max (cdr least) height))
                               t))
             (lispm-desktop-platinum--stand-in-frame frame)
             t)))))

(defvar lispm-desktop-platinum--resize-timers nil
  "Timers keeping windows resized from their edges in place: (FRAME . TIMER).")

(defun lispm-desktop-platinum--resized-from-edges (frame)
  "Keep floating window FRAME in place, as after its grow box, see
`lispm-desktop-platinum-frame-moved-functions', once the window system is
done resizing it from its edges, a step at a time."
  (when-let* ((timer (alist-get frame lispm-desktop-platinum--resize-timers)))
    (cancel-timer timer))
  (setf (alist-get frame lispm-desktop-platinum--resize-timers)
        (run-at-time 0.2 nil
                     (lambda ()
                       (setf (alist-get frame lispm-desktop-platinum--resize-timers nil t) nil)
                       (when (frame-live-p frame)
                         (run-hook-with-args 'lispm-desktop-platinum-frame-moved-functions frame))))))

(defun lispm-desktop-platinum-set-background (frame color)
  "Give FRAME the background COLOR, unless it has it already.
NS Emacs clears a frame whenever its background is set, to the colour it
has too, and a frame cleared just before the screen is updated shows
blank until it is drawn again."
  (unless (equal (frame-parameter frame 'background-color) color)
    (set-frame-parameter frame 'background-color color)))

(defun lispm-desktop-platinum--frame-strips (width height)
  "Return the strips a window's frame WIDTH by HEIGHT pixels is drawn in,
round the window standing in it, see `lispm-desktop-platinum-frame-margins':
the top, left, right and bottom ones, each (X Y WIDTH HEIGHT) in pixels.
The left and right strips run between the top and bottom ones."
  (pcase-let ((`(,left ,top ,right ,bottom) (lispm-desktop-platinum-frame-margins)))
    (let ((middle (max 0 (- height top bottom))))
      (list (list 0 0 width top)
            (list 0 top left middle)
            (list (- width right) top right middle)
            (list 0 (- height bottom) width bottom)))))

(defun lispm-desktop-platinum--svg-part (svg x y width height)
  "Return the part of SVG WIDTH by HEIGHT pixels from X, Y: an SVG that
size, showing what SVG draws there.  Rectangles wholly outside it are
left out, which spares writing and reading them again."
  (apply #'dom-node 'svg
         `((width . ,width) (height . ,height)
           (viewBox . ,(format "%d %d %d %d" x y width height))
           ,@(seq-remove (lambda (attribute) (memq (car attribute) '(width height viewBox)))
                         (dom-attributes svg)))
         (seq-remove
          (lambda (node)
            (and (consp node) (eq (dom-tag node) 'rect)
                 (let ((left (dom-attr node 'x)) (top (dom-attr node 'y))
                       (across (dom-attr node 'width)) (down (dom-attr node 'height)))
                   (and (numberp left) (numberp top) (numberp across) (numberp down)
                        (or (>= left (+ x width)) (<= (+ left across) x)
                            (>= top (+ y height)) (<= (+ top down) y))))))
          (dom-children svg))))

(defun lispm-desktop-platinum--frame-text (svg width height)
  "Return the text drawing SVG, a window's frame WIDTH by HEIGHT pixels:
each of its strips, see `lispm-desktop-platinum--frame-strips', an image
of its own, the top and bottom ones on lines of their own, the left and
right ones on a line with the window's place between them, left as space
under the window.  Emacs converts every pixel of an image it shows, so
one image of the whole frame took as long as the frame was large, a
tenth of a second for a large window; its strips take a few milliseconds,
however large the window."
  (pcase-let ((`(,top ,left ,right ,bottom) (lispm-desktop-platinum--frame-strips width height))
              ;; The line as tall as its images, the font's height aside.
              (newline (propertize "\n" 'line-height t)))
    (cl-flet ((strip (rectangle)
                (propertize " " 'display
                            (svg-image (apply #'lispm-desktop-platinum--svg-part svg rectangle)
                                       :ascent 100 :scale 1)))
              (shown-p (rectangle) (and (> (nth 2 rectangle) 0) (> (nth 3 rectangle) 0))))
      (concat (when (shown-p top)
                (concat (strip top) newline))
              (when (shown-p left)
                (concat (strip left)
                        (propertize " " 'display
                                    `(space :width (,(- width (nth 2 left) (nth 2 right)))
                                            :height (,(nth 3 left)) :ascent 100))
                        (strip right) newline))
              (when (shown-p bottom)
                (concat (strip bottom) newline))))))

(defvar lispm-desktop-platinum--frame-text-cache (make-hash-table :test #'equal)
  "Shared bounded cache of frame strip text by palette, look, size and active.")

(defun lispm-desktop-platinum--frame-text-cache-put (key value)
  "Store frame strip VALUE for KEY in `lispm-desktop-platinum--frame-text-cache'."
  (when (>= (hash-table-count lispm-desktop-platinum--frame-text-cache) 64)
    (let ((gen lispm-ui-palette-generation))
      (maphash (lambda (k _v)
                 (when (and (consp k) (integerp (car k)) (not (eql (car k) gen)))
                   (remhash k lispm-desktop-platinum--frame-text-cache)))
               lispm-desktop-platinum--frame-text-cache))
    (let ((count (hash-table-count lispm-desktop-platinum--frame-text-cache)))
      (when (>= count 64)
        (let ((drop (/ count 2))
              (victims nil))
          (maphash (lambda (k _v)
                     (when (> drop 0)
                       (push k victims)
                       (setq drop (1- drop))))
                   lispm-desktop-platinum--frame-text-cache)
          (dolist (k victims)
            (remhash k lispm-desktop-platinum--frame-text-cache))))))
  (puthash key value lispm-desktop-platinum--frame-text-cache))

(defun lispm-desktop-platinum-frame-update (frame)
  "Bring the frame of floating window FRAME up to date: as large as FRAME
and its margins, see `lispm-desktop-platinum-frame-margins', around FRAME
again when the window system resized either from its edges, and drawn
active while FRAME is selected."
  (when-let* ((outer (frame-parameter frame 'lispm-desktop-platinum-frame))
              ((frame-live-p outer))
              ((frame-live-p frame)))
    (when (lispm-desktop-platinum--frame-follow frame outer)
      (lispm-desktop-platinum--resized-from-edges frame))
    (let* ((size (lispm-desktop-platinum--frame-size frame))
           (width (car size))
           (height (cdr size))
           (active (eq frame (selected-frame)))
           (key (list lispm-ui-palette-generation lispm-ui-look width height active)))
      (unless (and (equal size (frame-parameter outer 'lispm-desktop-platinum-size))
                   ;; Emacs sizes a frame anew to whole lines as its fonts
                   ;; change, as with a theme.
                   (= (frame-pixel-width outer) width)
                   (= (frame-pixel-height outer) height))
        (set-frame-parameter outer 'lispm-desktop-platinum-size size)
        (set-frame-parameter outer 'lispm-desktop-platinum-sizes
                             (seq-take (cons size (remove size (frame-parameter outer 'lispm-desktop-platinum-sizes)))
                                       4))
        (let ((window-min-width 1) (window-safe-min-width 1)
              (window-min-height 1) (window-safe-min-height 1)
              (frame-resize-pixelwise t))
          (set-frame-size outer width height t)))
      ;; The font the frame was last sized in: changed, it changed the
      ;; frame's size, which no edge did.
      (unless (equal (frame-parameter outer 'font) (frame-parameter outer 'lispm-desktop-platinum-font))
        (set-frame-parameter outer 'lispm-desktop-platinum-font (frame-parameter outer 'font)))
      (unless (equal key (frame-parameter outer 'lispm-desktop-platinum-key))
        (set-frame-parameter outer 'lispm-desktop-platinum-key key)
        (lispm-desktop-platinum-set-background outer (lispm-ui-color :chrome))
        (let ((text (or (gethash key lispm-desktop-platinum--frame-text-cache)
                        (lispm-desktop-platinum--frame-text-cache-put
                         key
                         (lispm-desktop-platinum--frame-text
                          (lispm-desktop-platinum-draw-window-frame
                           lispm-ui-current-palette width height :active active)
                          width height))))
              (root (frame-root-window outer)))
          (with-current-buffer (window-buffer root)
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert text)))
          (set-window-start root 1))))))

(defvar lispm-desktop-platinum--deleting-outer nil
  "Non-nil while deleting an orphan outer window frame.")

(defun lispm-desktop-platinum-frames-sync (&optional frame &rest _)
  "Bring floating windows' frames up to date, and take away the frames of
windows gone.  A window's frame is its parent and goes with it, so
only its size and whether it is drawn active are left to follow, and the
two put together again after the window system resized either from its
edges: this runs as windows change size, as the selection changes and as
a theme is enabled.  Given a live FRAME, as the window hooks pass the
frame whose windows changed, only that window, or the window FRAME
frames, is brought up to date: the selection hooks pass both the frame
selected before and the one selected now.  On a deleted FRAME, remove its
orphan outer frame alone without updating unrelated windows.  Otherwise,
as a theme is enabled, update every floating window."
  (cond
   ((and (framep frame) (frame-live-p frame))
    (when-let* ((window (if (frame-parameter frame 'lispm-desktop-window)
                            frame
                          (lispm-desktop-platinum-window-frame-p frame)))
                ((not (frame-parameter window 'lispm-desktop-pooled))))
      (lispm-desktop-platinum-frame-update window)))
   ((framep frame)
    (unless lispm-desktop-platinum--deleting-outer
      (let ((lispm-desktop-platinum--deleting-outer t))
        (dolist (candidate (frame-list))
          (when (and (frame-live-p candidate)
                     (frame-parameter candidate 'lispm-desktop-platinum-frames)
                     (not (frame-live-p (frame-parameter candidate 'lispm-desktop-platinum-frames))))
            (let ((buffer (window-buffer (frame-root-window candidate))))
              (delete-frame candidate t)
              (kill-buffer buffer)))))))
   (t
    (let ((lispm-desktop-platinum--deleting-outer t))
      (dolist (candidate (frame-list))
        (cond ((frame-parameter candidate 'lispm-desktop-platinum-frames)
               (unless (frame-live-p (frame-parameter candidate 'lispm-desktop-platinum-frames))
                 (let ((buffer (window-buffer (frame-root-window candidate))))
                   (delete-frame candidate t)
                   (kill-buffer buffer))))
              ((and (frame-parameter candidate 'lispm-desktop-window)
                    (not (frame-parameter candidate 'lispm-desktop-pooled)))
               (lispm-desktop-platinum-frame-update candidate))))))))

(defun lispm-desktop-platinum--frame-moved (frame)
  "Bring the frame of a floating window up to date when FRAME, the window or
its frame, moved: the window system moves either resizing it from its
left or top edge.  This is a `move-frame-functions' function."
  (when-let* ((window (if (frame-parameter frame 'lispm-desktop-window)
                          frame
                        (lispm-desktop-platinum-window-frame-p frame)))
              ((not (frame-parameter window 'lispm-desktop-pooled))))
    (lispm-desktop-platinum-frame-update window)))

(defun lispm-desktop-platinum--frame-press (event)
  "Move the window whose frame EVENT pressed by its outline, as Mac OS 9's
frame did, see `lispm-desktop-platinum-drag-outline'."
  (interactive "e")
  (when-let* ((frame (lispm-desktop-platinum-window-frame-p
                      (window-frame (posn-window (event-start event))))))
    (lispm-desktop-platinum-drag-outline frame 'move event)))

(defun lispm-desktop-platinum-frames-enable ()
  "Frame floating windows as Mac OS 9 framed its windows, each frame as
large as its window and drawn active with it."
  (add-hook 'window-size-change-functions #'lispm-desktop-platinum-frames-sync)
  (add-hook 'window-selection-change-functions #'lispm-desktop-platinum-frames-sync)
  (add-hook 'enable-theme-functions #'lispm-desktop-platinum-frames-sync 90)
  (add-hook 'after-delete-frame-functions #'lispm-desktop-platinum-frames-sync)
  (add-hook 'move-frame-functions #'lispm-desktop-platinum--frame-moved))

(require 'lispm-desktop-platinum-frames-drag "platinum/lispm-desktop-platinum-frames-drag")

(provide 'lispm-desktop-platinum-frames)
;;; lispm-desktop-platinum-frames.el ends here
