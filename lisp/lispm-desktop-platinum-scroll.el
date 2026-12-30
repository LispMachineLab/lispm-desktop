;;; lispm-desktop-platinum-scroll.el --- Scroll bars  -*- lexical-binding: t; -*-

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

;; Mac OS 9's scroll bars, drawn in each window's right fringe: arrows, a
;; track and a thumb sized to the part of the buffer shown.  LispM UI
;; draws them; the desktop places their frames and handles scrolling.

;;; Code:

(require 'lispm-ui-scroll)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-desktop-platinum-frames)
(require 'lispm-desktop-platinum-control-frames "platinum/lispm-desktop-platinum-control-frames")
(require 'mwheel)

;;;; Scroll bars
;;
;; Mac OS 9's scroll bar runs down a window's right edge: a recessed
;; track, a thumb in the variation colour with grip ridges, and the two
;; arrow boxes together at its bottom, as Mac OS 9 placed them with its
;; proportional thumbs.  Each window that scrolls gets one, drawn as an
;; SVG in a child frame laid over the window's right fringe, which is
;; widened to make room:
;;
;;   window --geometry--> child frame position and height
;;   window --start, end, size--> thumb --SVG--> child frame's one line
;;
;; Bars follow the windows on every command and scroll; an inactive
;; window's bar, and one with nothing to scroll, lies flat, as Mac OS 9's
;; did.  Sessions (terminals and chats) scroll their own way and get none.

(defcustom lispm-desktop-platinum-scroll-bars t
  "Non-nil gives windows Mac OS 9's scroll bars.
See `lispm-desktop-platinum-scroll-sync'."
  :type 'boolean
  :group 'lispm-desktop-platinum)

(defvar lispm-desktop-platinum--scroll-bars nil
  "Alist of windows to the child frames holding their scroll bars.")

(defvar lispm-desktop-platinum--scroll-timer nil
  "Pending timer bringing the scroll bars up to date, if any.")

(defvar lispm-desktop-platinum-scroll-resize-delay 0.025
  "Seconds to coalesce scroll bar geometry updates during interactive resize.")

(defvar lispm-desktop-platinum--scroll-images (make-hash-table :test #'equal)
  "Bounded cache of scroll bar SVG images keyed by look, height, thumb and focus.")

(defvar lispm-desktop-platinum-scroll-bar-functions nil
  "Functions deciding whether a buffer's window gets a scroll bar, tried in
turn: each is called with the buffer and returns `yes', `no', or nil to
leave it to the next.  Without an answer, the main area's windows get
one and side windows do not.  Sessions, the browser's page and the
desktop say no; the sidebar's lists say yes.")

(defun lispm-desktop-platinum--scroll-window-p (window)
  "Return non-nil when WINDOW gets a scroll bar, see
`lispm-desktop-platinum-scroll-bar-functions'."
  (and (not (window-minibuffer-p window))
       (not (window-parameter window 'lispm-desktop-chrome))
       (let* ((buffer (window-buffer window))
              (name (buffer-name buffer))
              (mode (buffer-local-value 'major-mode buffer)))
         (and (not (provided-mode-derived-p mode 'lispm-auth-page-mode))
              (not (member name '(" *LispM Password*"
                                  "*LispM Setup*"
                                  "*LispM Setup Assistant*"
                                  "*LispM Installer*"
                                  " *lispm-tty-alert*"
                                  " *lispm-confirm-backdrop*"
                                  " *lispm-focus-backdrop*")))
              (pcase (run-hook-with-args-until-success 'lispm-desktop-platinum-scroll-bar-functions
                                                       buffer)
                ('yes t)
                ('no nil)
                (_ (not (window-parameter window 'window-side))))))))

(defvar lispm-desktop-platinum--scroll-map
  (let ((map (make-sparse-keymap)))
    (dolist (press '("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>"))
      (keymap-set map press #'lispm-desktop-platinum-scroll-press))
    (dolist (release '("<mouse-1>" "<double-mouse-1>" "<triple-mouse-1>" "<drag-mouse-1>"))
      (keymap-set map release #'ignore))
    ;; For a mouse event on a non-selected child frame, Emacs can
    ;; remap commands in the selected document.  Bind the wheel keys
    ;; directly on the image as well as remapping in the bar buffer.
    (dolist (event '(wheel-up wheel-down))
      (define-key map (vector event) #'lispm-desktop-platinum-scroll-wheel)
      (dolist (binding mouse-wheel-scroll-amount)
        (when (consp binding)
          (define-key map (vector (event-convert-list (append (car binding) (list event))))
                      #'lispm-desktop-platinum-scroll-wheel))))
    (keymap-set map "<touch-end>" #'lispm-desktop-platinum-scroll-wheel)
    (dolist (command '(pixel-scroll-precision pixel-scroll-start-momentum
                       mwheel-scroll mouse-wheel-text-scale))
      (define-key map (vector 'remap command) #'lispm-desktop-platinum-scroll-wheel))
    map)
  "Keymap of a scroll bar's buffer.")

(defun lispm-desktop-platinum--scroll-frame (window)
  "Return the child frame holding WINDOW's scroll bar, made when missing.
It takes no focus and hooks run for new frames do not see it."
  (let ((frame (window-parameter window 'lispm-desktop-platinum-scroll-frame)))
    (if (frame-live-p frame)
        frame
      (let* ((buffer (generate-new-buffer " *lispm-desktop-scroll-bar*"))
             (frame (let ((after-make-frame-functions nil)
                          (before-make-frame-hook nil))
                      (make-frame
                       `((parent-frame . ,(window-frame window))
                         (minibuffer . nil) (no-accept-focus . t) (no-focus-on-map . t)
                         (undecorated . t) (unsplittable . t) (no-other-frame . t)
                         (internal-border-width . 0) (child-frame-border-width . 0)
                         (left-fringe . 0) (right-fringe . 0)
                         (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
                         (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
                         (line-spacing . 0) (cursor-type . nil) (no-special-glyphs . t)
                         (desktop-dont-save . t) (visibility . nil)
                         (background-color . ,(lispm-ui-color :chrome))
                         (width . 2) (height . 1))))))
        (with-current-buffer buffer
          (setq-local mode-line-format nil
                      header-line-format nil
                      tab-line-format nil
                      cursor-type nil
                      cursor-in-non-selected-windows nil
                      display-line-numbers nil
                      truncate-lines t
                      line-spacing 0
                      ;; The bar's one line is as wide as the frame; scrolled
                      ;; sideways to show point after it, it would lose a column.
                      auto-hscroll-mode nil
                      lispm-desktop-platinum--scroll-target window)
          (use-local-map lispm-desktop-platinum--scroll-map))
        (let ((root (frame-root-window frame)))
          (set-window-buffer root buffer)
          (set-window-dedicated-p root t)
          (set-window-fringes root 0 0)
          (set-window-margins root 0 0))
        (set-frame-parameter frame 'lispm-desktop-platinum-scroll-target window)
        (set-window-parameter window 'lispm-desktop-platinum-scroll-frame frame)
        (push (cons window frame) lispm-desktop-platinum--scroll-bars)
        frame))))

(defvar-local lispm-desktop-platinum--scroll-target nil
  "The window whose scroll bar this buffer draws.")

(defconst lispm-desktop-platinum--scroll-insets
  (lispm-desktop-platinum-control-insets '(top bottom))
  "Top and bottom NS safe rows for a bar narrower than two corners.")

(defun lispm-desktop-platinum--scroll-position (frame x y height)
  "Place FRAME at X, Y with HEIGHT and return its top and bottom insets.
Return nil if the native resize corners cover the entire bar.
AppKit can resize a child behind Emacs's back, so compare actual
dimensions and position even when the desired geometry is unchanged."
  (unless (and (= (frame-pixel-width frame) lispm-ui-scroll-width)
               (= (frame-pixel-height frame) height))
    (let ((window-min-width 1) (window-safe-min-width 1)
          (window-min-height 1) (window-safe-min-height 1)
          (frame-resize-pixelwise t))
      (set-frame-size frame lispm-ui-scroll-width height t)))
  (unless (equal (frame-position frame) (cons x y))
    (set-frame-position frame x y))
  ;; AppKit needs a mapped window for the first probe.  Do not remap a
  ;; hidden fallback frame on every sync while it is still too short.
  (unless (or (frame-visible-p frame)
              (eq (frame-parameter frame 'lispm-desktop-control-ns) 'inset))
    (make-frame-visible frame))
  (if (not (lispm-desktop-platinum--control-pad-p frame))
      '(0 0)
    (if (> height (apply #'+ lispm-desktop-platinum--scroll-insets))
        (progn
          (unless (frame-visible-p frame) (make-frame-visible frame))
          lispm-desktop-platinum--scroll-insets)
      (when (frame-visible-p frame)
        (set-frame-parameter frame 'lispm-ui-scroll-thumb nil)
        (set-frame-parameter frame 'lispm-desktop-platinum-scroll-key nil)
        (make-frame-invisible frame t))
      nil)))

(defun lispm-desktop-platinum--scroll-layout-at (height top)
  "Place the controls of HEIGHT below TOP rows without mutating a shared layout."
  (let ((layout (lispm-ui-scroll-layout height)))
    (if (zerop top) layout
      (let ((placed (copy-sequence layout)))
        (dolist (key '(:track :up :down))
          (setq placed (plist-put placed key (+ top (plist-get layout key)))))
        placed))))

(defun lispm-desktop-platinum--scroll-drawing (height thumb active top bottom)
  "Draw a bar of HEIGHT with THUMB in frame coordinates and ACTIVE state.
TOP and BOTTOM reserve non-interactive rows on an unlocked NS child."
  (let* ((size (- height top bottom))
         (local (and thumb (cons (- (car thumb) top) (cdr thumb))))
         (bar (lispm-ui-draw-scroll-bar lispm-ui-current-palette size local active)))
    (if (zerop top) bar
      (let ((canvas (svg-create lispm-ui-scroll-width height)))
        (svg-rectangle canvas 0 0 lispm-ui-scroll-width height
                       :fill (lispm-ui-color :chrome))
        (dom-set-attribute bar 'y top)
        (dom-append-child canvas bar)
        canvas))))

(defun lispm-desktop-platinum--scroll-image (height thumb active top bottom)
  "Return cached scroll bar SVG image for HEIGHT, THUMB and ACTIVE state.
TOP and BOTTOM are the rows outside the controls."
  (let ((key (list lispm-ui-palette-generation (bound-and-true-p lispm-ui-look)
                   height thumb active top bottom)))
    (or (gethash key lispm-desktop-platinum--scroll-images)
        (progn
          (when (>= (hash-table-count lispm-desktop-platinum--scroll-images) 64)
            (let ((gen lispm-ui-palette-generation))
              (maphash (lambda (k _v)
                         (when (and (consp k) (integerp (car k)) (not (eql (car k) gen)))
                           (remhash k lispm-desktop-platinum--scroll-images)))
                       lispm-desktop-platinum--scroll-images))
            (let ((count (hash-table-count lispm-desktop-platinum--scroll-images)))
              (when (>= count 64)
                (let ((drop (/ count 2))
                      (victims nil))
                  (maphash (lambda (k _v)
                             (when (> drop 0)
                               (push k victims)
                               (setq drop (1- drop))))
                           lispm-desktop-platinum--scroll-images)
                  (dolist (k victims)
                    (remhash k lispm-desktop-platinum--scroll-images))))))
          (let ((svg (lispm-desktop-platinum--scroll-drawing
                      height thumb active top bottom)))
            (puthash key
                     (if (image-type-available-p 'svg)
                         (svg-image svg :ascent 100 :scale 1)
                       (list 'image :type 'svg
                             :data (with-temp-buffer (svg-print svg) (buffer-string))
                             :ascent 100 :scale 1))
                     lispm-desktop-platinum--scroll-images))))))

(declare-function doc-view-last-page-number "doc-view" ())
(declare-function doc-view-goto-page "doc-view" (page))
(declare-function doc-view-next-page "doc-view" (&optional arg))
(declare-function doc-view-previous-page "doc-view" (&optional arg))
(declare-function doc-view-next-line-or-next-page "doc-view" (&optional arg))
(declare-function doc-view-previous-line-or-previous-page "doc-view" (&optional arg))
(declare-function image-mode-window-get "image-mode" (prop &optional win))
(declare-function image-get-display-property "image-mode" ())
(declare-function image-display-size "image" (spec &optional pixels frame))
(declare-function image-next-line "image" (&optional n))
(declare-function image-previous-line "image" (&optional n))
(declare-function image-scroll-up "image" (&optional n))
(declare-function image-scroll-down "image" (&optional n))

(defun lispm-desktop-platinum--window-thumb (window height)
  "Compute WINDOW's thumb `(TOP . LENGTH)' for a bar of pixel HEIGHT.
The bar may be shorter than the viewport to leave NS corners clear."
  (let ((buffer (window-buffer window)))
    (with-current-buffer buffer
      (cond ((derived-mode-p 'doc-view-mode)
             (let ((page (or (and (fboundp 'image-mode-window-get)
                                  (image-mode-window-get 'page window))
                             1))
                   (total (or (and (fboundp 'doc-view-last-page-number)
                                   (ignore-errors (doc-view-last-page-number)))
                              1)))
               (and (> total 1)
                    (lispm-ui-scroll-thumb height (1- page) page 0 total))))
            ((derived-mode-p 'image-mode)
             (when-let* ((spec (and (fboundp 'image-get-display-property)
                                    (image-get-display-property)))
                         (img-h (and (fboundp 'image-display-size)
                                     (cdr (ignore-errors
                                            (image-display-size spec t (window-frame window))))))
                         (viewport (window-body-height window t))
                         ((> img-h viewport)))
               (let* ((start (window-vscroll window t))
                      (end (min img-h (+ start viewport))))
                 (lispm-ui-scroll-thumb height start end 0 img-h))))
            (t
             (lispm-ui-scroll-thumb height (window-start window)
                                    (window-end window t)
                                    (point-min) (point-max)))))))

(defvar lispm-desktop-platinum-scroll-ui-modes
  '(lispm-ui-form-mode
    lispm-finder-mode
    lispm-desktop-app-ui-mode
    lispm-security-mode
    lispm-security-finding-mode)
  "Major modes whose windows clamp downward scroll to keep the last line at bottom.")

(defvar lispm-desktop-platinum-scroll--clamping nil
  "Non-nil while `lispm-desktop-platinum-scroll--clamp-window' is adjusting start.")

(defun lispm-desktop-platinum-scroll-ui-window-p (window)
  "Return non-nil when WINDOW displays a LispM UI buffer that clamps bottom scroll."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (or (apply #'derived-mode-p lispm-desktop-platinum-scroll-ui-modes)
          (and (frame-parameter (window-frame window) 'lispm-desktop-window)
               (not (eq (frame-parameter (window-frame window) 'lispm-desktop-app) 'editor))
               (derived-mode-p 'special-mode))))))

(defun lispm-desktop-platinum-scroll--max-start (window)
  "Return the greatest `window-start' in WINDOW keeping the last line at bottom.
Measures visual pixel height via `window-text-pixel-size' without changing
`selected-window', so buffers with `line-spacing' or tall SVG controls still
scroll all the way to their final line."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (let* ((end (point-max))
             (body-h (max 1 (window-body-height window t)))
             (best nil))
        (goto-char end)
        (when (and (> (point) (point-min)) (bolp))
          (forward-char -1))
        (beginning-of-line)
        (setq best (point))
        (let ((done nil))
          (while (and (not done) (> (point) (point-min)))
            (let ((prev (save-excursion
                          (forward-line -1)
                          (point))))
              (if (= prev (point))
                  (setq done t)
                (let ((h (cdr (window-text-pixel-size window prev end t nil (1+ body-h)))))
                  (if (<= h body-h)
                      (progn
                        (goto-char prev)
                        (setq best prev))
                    (setq done t)))))))
        best))))

(defun lispm-desktop-platinum-scroll--clamp-window (window)
  "Clamp WINDOW's start so UI buffers never scroll past the last line."
  (when (and (not lispm-desktop-platinum-scroll--clamping)
             (lispm-desktop-platinum-scroll-ui-window-p window))
    (let ((lispm-desktop-platinum-scroll--clamping t)
          (max-start (lispm-desktop-platinum-scroll--max-start window)))
      (when (> (window-start window) max-start)
        (set-window-start window max-start t)))))

(defun lispm-desktop-platinum--scroll-step-fn (window down-p unit)
  "Return a zero-arg function scrolling WINDOW in direction DOWN-P by UNIT."
  (let ((mode (buffer-local-value 'major-mode (window-buffer window)))
        (ui-p (lispm-desktop-platinum-scroll-ui-window-p window)))
    (cond ((provided-mode-derived-p mode 'doc-view-mode)
           (cond ((and down-p (eq unit 'page)) #'doc-view-next-page)
                 ((eq unit 'page) #'doc-view-previous-page)
                 (down-p (lambda () (doc-view-next-line-or-next-page 1)))
                 (t (lambda () (doc-view-previous-line-or-previous-page 1)))))
          ((provided-mode-derived-p mode 'image-mode)
           (cond ((and down-p (eq unit 'page)) #'image-scroll-up)
                 ((eq unit 'page) #'image-scroll-down)
                 (down-p (lambda () (image-next-line 1)))
                 (t (lambda () (image-previous-line 1)))))
          ((and down-p ui-p)
           (lambda ()
             (let ((max-start (lispm-desktop-platinum-scroll--max-start window)))
               (when (< (window-start window) max-start)
                 (if (eq unit 'page) (scroll-up) (scroll-up 1))
                 (lispm-desktop-platinum-scroll--clamp-window window)))))
          ((and down-p (eq unit 'page)) #'scroll-up)
          ((eq unit 'page) #'scroll-down)
          (down-p (lambda () (scroll-up 1)))
          (t (lambda () (scroll-down 1))))))

(defun lispm-desktop-platinum--scroll-to-fraction (window fraction)
  "Move WINDOW's viewport to FRACTION in `[0.0, 1.0]' during thumb drag."
  (cond ((derived-mode-p 'doc-view-mode)
         (let ((total (or (and (fboundp 'doc-view-last-page-number)
                               (ignore-errors (doc-view-last-page-number)))
                          1)))
           (when (> total 1)
             (doc-view-goto-page (max 1 (min total (1+ (round (* fraction (1- total))))))))))
        ((derived-mode-p 'image-mode)
         (when-let* ((spec (and (fboundp 'image-get-display-property)
                                (image-get-display-property)))
                     (img-h (cdr (ignore-errors
                                   (image-display-size spec t (window-frame window)))))
                     (win-h (window-body-height window t))
                     ((> img-h win-h)))
           (set-window-vscroll window (round (* fraction (- img-h win-h))) t)))
        ((lispm-desktop-platinum-scroll-ui-window-p window)
         (let* ((max-start (lispm-desktop-platinum-scroll--max-start window))
                (span (max 0 (- max-start (point-min))))
                (position (+ (point-min) (round (* fraction span))))
                (target (min max-start
                             (save-excursion (goto-char position)
                                             (line-beginning-position)))))
           (set-window-start window target t)))
        (t
         (let* ((shown (- (window-end nil t) (window-start)))
                (span (max 0 (- (point-max) (point-min) shown)))
                (position (+ (point-min) (round (* fraction span)))))
           (set-window-start nil (save-excursion (goto-char position)
                                                 (line-beginning-position)))))))

(defun lispm-desktop-platinum--scroll-update (window)
  "Bring WINDOW's scroll bar up to date: place it, size it, draw it."
  (let ((width lispm-ui-scroll-width)
        (left-fringe (buffer-local-value 'left-fringe-width (window-buffer window))))
    (unless (and (equal (car (window-fringes window))
                        (or left-fringe (car (window-fringes window))))
                 (= (or (cadr (window-fringes window)) 0) width))
      (set-window-fringes window left-fringe width nil t))
    (let* ((frame (lispm-desktop-platinum--scroll-frame window))
           (inside (window-inside-pixel-edges window))
           (x (- (nth 2 (window-pixel-edges window))
                 (window-right-divider-width window)
                 (window-scroll-bar-width window)
                 width))
           (y (nth 1 inside))
           (height (max 1 (- (nth 3 inside) y))))
      (when-let* ((insets (lispm-desktop-platinum--scroll-position frame x y height)))
        (lispm-desktop-platinum--scroll-paint window frame height insets)))))

(defun lispm-desktop-platinum--scroll-paint (window frame height insets)
  "Draw WINDOW's bar in FRAME of HEIGHT pixels inside INSETS."
  (let* ((top (car insets))
         (bottom (cadr insets))
         (size (- height top bottom))
         (local (lispm-desktop-platinum--window-thumb window size))
         (thumb (and local (cons (+ top (car local)) (cdr local))))
         (active (eq window (frame-selected-window (window-frame window))))
         (key (list lispm-ui-palette-generation (bound-and-true-p lispm-ui-look)
                    height thumb active top bottom)))
    (unless (equal key (frame-parameter frame 'lispm-desktop-platinum-scroll-key))
      (set-frame-parameter frame 'lispm-desktop-platinum-scroll-key key)
      ;; Keep hit testing in step with the image until the next idle sync.
      (set-frame-parameter frame 'lispm-ui-scroll-thumb (and active thumb))
      (set-frame-parameter frame 'lispm-desktop-platinum-scroll-geometry
                           (lispm-desktop-platinum--scroll-layout-at size top))
      (lispm-desktop-platinum-set-background frame (lispm-ui-color :chrome))
      (let ((root (frame-root-window frame)))
        (with-current-buffer (window-buffer root)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (propertize " " 'keymap lispm-desktop-platinum--scroll-map
                                'display
                                (lispm-desktop-platinum--scroll-image height thumb active top bottom)))))
        (set-window-point root 1)
        (set-window-hscroll root 0)))))

(defun lispm-desktop-platinum--scroll-drop (window frame)
  "Take WINDOW's scroll bar, held in child FRAME, away."
  (when (frame-live-p frame)
    (let ((buffer (window-buffer (frame-root-window frame))))
      (delete-frame frame t)
      (kill-buffer buffer)))
  (when (window-live-p window)
    (let ((buffer (window-buffer window)))
      (set-window-parameter window 'lispm-desktop-platinum-scroll-frame nil)
      (set-window-fringes window
                          (buffer-local-value 'left-fringe-width buffer)
                          (buffer-local-value 'right-fringe-width buffer)
                          (buffer-local-value 'fringes-outside-margins buffer)))))

(defun lispm-desktop-platinum-scroll-sync ()
  "Give every window that wants a scroll bar its own, up to date, and
take the bars of windows gone or no longer wanting one away."
  (setq lispm-desktop-platinum--scroll-timer nil)
  (let ((wanted nil))
    (when (and lispm-desktop-platinum-scroll-bars lispm-ui-current-palette)
      (dolist (frame (frame-list))
        ;; Floating windows out on the computer's screen go without, as
        ;; they do over the desktop, and so do their frames and outlines.
        (when (and (frame-visible-p frame) (not (frame-parent frame))
                   (not (frame-parameter frame 'lispm-desktop-pooled))
                   (not (frame-parameter frame 'lispm-desktop-window))
                   (not (frame-parameter frame 'lispm-desktop-out))
                   (not (frame-parameter frame 'lispm-desktop-hidden))
                   (not (frame-parameter frame 'lispm-desktop-auth-dialog))
                   (not (and (not after-init-time)
                             (member "--lispm-hidden" command-line-args)))
                   (not (lispm-desktop-platinum-chrome-frame-p frame))
                   (display-graphic-p frame))
          (dolist (window (window-list frame 'no-mini))
            (when (lispm-desktop-platinum--scroll-window-p window)
              (push window wanted)
              (lispm-desktop-platinum--scroll-update window))))))
    (setq lispm-desktop-platinum--scroll-bars
          (seq-filter (pcase-lambda (`(,window . ,frame))
                        (or (and (memq window wanted) (frame-live-p frame))
                            (progn (lispm-desktop-platinum--scroll-drop window frame) nil)))
                      lispm-desktop-platinum--scroll-bars))))

(defun lispm-desktop-platinum--scroll-schedule (&rest _)
  "Bring the scroll bars up to date once Emacs has redisplayed."
  (unless (timerp lispm-desktop-platinum--scroll-timer)
    (setq lispm-desktop-platinum--scroll-timer
          (run-with-idle-timer 0 nil #'lispm-desktop-platinum-scroll-sync))))

(defun lispm-desktop-platinum--scroll-schedule-resize (&rest _)
  "Coalesce scroll bar sync during interactive resize."
  (if (and (not noninteractive) (> lispm-desktop-platinum-scroll-resize-delay 0))
      (progn
        (when (timerp lispm-desktop-platinum--scroll-timer)
          (cancel-timer lispm-desktop-platinum--scroll-timer))
        (setq lispm-desktop-platinum--scroll-timer
              (run-at-time lispm-desktop-platinum-scroll-resize-delay nil
                           #'lispm-desktop-platinum-scroll-sync)))
    (lispm-desktop-platinum--scroll-schedule)))

(defun lispm-desktop-platinum--scroll-in (window step)
  "Call STEP, a function of no arguments, with WINDOW selected; redraw its bar."
  (with-selected-window window
    (ignore-errors (funcall step)))
  (lispm-desktop-platinum--scroll-update window)
  (redisplay t))

(defun lispm-desktop-platinum--scroll-under-pointer (frame)
  "Return the live control under the pointer on the bar in FRAME.
Use screen pixels even when the mouse is outside the bar.  AppKit
can deliver no movement within one image glyph."
  (when-let* ((thumb (frame-parameter frame 'lispm-ui-scroll-thumb))
              (pointer (mouse-absolute-pixel-position))
              (origin (lispm-desktop-platinum-origin (frame-parent frame)))
              (offset (frame-position frame))
              (x (- (car pointer) (car origin) (car offset)))
              (y (- (cdr pointer) (cdr origin) (cdr offset)))
              ((<= 0 x (1- (frame-pixel-width frame))))
              ((<= 0 y (1- (frame-pixel-height frame)))))
    (lispm-desktop-platinum--scroll-hit
     (lispm-desktop-platinum--scroll-layout frame) thumb y)))

(defun lispm-desktop-platinum--scroll-repeat (window step frame hit)
  "Take STEP in WINDOW while the original control HIT is held in FRAME.
A page can move the thumb past the mouse in a single step.  Never
turn a held page press into another action or scroll a new buffer."
  (let ((buffer (window-buffer window)))
    (lispm-desktop-platinum--scroll-in window step)
    (when (sit-for 0.35)
      (while (and (sit-for 0.05)
                  (window-live-p window) (eq buffer (window-buffer window))
                  (frame-live-p frame) (frame-visible-p frame)
                  (eq (frame-parameter frame 'lispm-desktop-platinum-scroll-target) window)
                  (eq window (frame-selected-window (window-frame window)))
                  (equal hit (lispm-desktop-platinum--scroll-under-pointer frame)))
        (lispm-desktop-platinum--scroll-in window step)))))

(defun lispm-desktop-platinum-track-press (window motion &optional interval)
  "Track a primary press on WINDOW and return its release, or nil on cancel.
Call MOTION on mouse moves and, if INTERVAL is given, with nil after
INTERVAL seconds without an event.  Replay unrelated input in order
after the gesture, even on quit or a change of buffer."
  (let ((buffer (window-buffer window))
        (echo-keystrokes 0)
        deferred)
    (unwind-protect
        (track-mouse
          (catch 'released
            (while (and (window-live-p window) (eq buffer (window-buffer window)))
              (let ((event (if interval (lispm-ui-modal-read-event interval)
                             (lispm-ui-modal-read-event))))
                (cond
                 ((lispm-ui-modal-cancel-p event) (throw 'released nil))
                 ((not (and (window-live-p window) (eq buffer (window-buffer window))))
                  (when (and event (not (or (mouse-movement-p event)
                                            (lispm-ui-modal-mouse-up-p event))))
                    (push event deferred))
                  (throw 'released nil))
                 ((lispm-ui-modal-mouse-up-p event) (throw 'released event))
                 ((eq (car-safe event) 'switch-frame) (handle-switch-frame event))
                 ((or (null event) (mouse-movement-p event)) (funcall motion event))
                 (t
                  (push event deferred)
                  ;; A new press means we missed the original release.
                  (when (lispm-ui-modal-mouse-down-p event) (throw 'released nil))))))))
      (dolist (event deferred) (push event unread-command-events)))))

(defun lispm-desktop-platinum--scroll-mouse-y (frame)
  "Return the mouse's distance in pixels from scroll bar FRAME's top."
  ;; On Cocoa the bar's edges are relative to its parent.  Stay in
  ;; local coordinates unless the pointer has crossed to another frame.
  (pcase-let ((`(,over ,_ . ,y) (mouse-pixel-position))
              (parent (frame-parent frame)))
    (cond ((eq over frame) y)
          ((and y (eq over parent)) (- y (cdr (frame-position frame))))
          (t (when-let* ((position (mouse-absolute-pixel-position)))
               (- (cdr position) (cdr (lispm-desktop-platinum-origin parent))
                  (cdr (frame-position frame))))))))

(defun lispm-desktop-platinum--scroll-drag-y (frame event)
  "Return EVENT's Y in FRAME, polling only without usable coordinates."
  ;; Outside the bar, Emacs reports the originating frame in place
  ;; of its window.  Both share an origin on this borderless frame.
  (let* ((end (and event (event-end event)))
         (over (and end (posn-window end)))
         (origin (if (window-live-p over) (window-frame over) over)))
    (or (and (eq origin frame) (cdr (posn-x-y end)))
        (lispm-desktop-platinum--scroll-mouse-y frame))))

(defun lispm-desktop-platinum--scroll-layout (frame)
  "Return the displayed scroll bar layout in FRAME, even during a resize."
  (or (frame-parameter frame 'lispm-desktop-platinum-scroll-geometry)
      (lispm-ui-scroll-layout (frame-pixel-height frame))))

(defun lispm-desktop-platinum--scroll-drag (window frame grab thumb)
  "Drag WINDOW's thumb, held GRAB pixels from its top, until the button rises.
THUMB is its (TOP . LENGTH) when the drag began; FRAME holds the bar."
  (let* ((layout (lispm-desktop-platinum--scroll-layout frame))
         (from (plist-get layout :track))
         (travel (max 1 (- (plist-get layout :track-length) (cdr thumb))))
         (last-top (car thumb)))
    ;; A whole bar is one image glyph.  Cocoa can report no movement
    ;; inside it, so sample between events and use the actual release.
    (cl-labels ((move (event)
                  (when-let* (((frame-live-p frame))
                              (y (lispm-desktop-platinum--scroll-drag-y frame event))
                              (top (max from (min (+ from travel) (- y grab))))
                              ((/= top last-top)))
                    (setq last-top top)
                    (lispm-desktop-platinum--scroll-in
                     window
                     (lambda ()
                       (lispm-desktop-platinum--scroll-to-fraction
                        window (/ (float (- top from)) travel)))))))
      (when-let* ((release (lispm-desktop-platinum-track-press
                            window #'move lispm-desktop-platinum-drag-interval)))
        (move release)))))

(defun lispm-desktop-platinum--scroll-hit (layout thumb y)
  "Return the action at Y in scroll bar LAYOUT with visible THUMB.
The thumb drags, the arrows step a line, and the track steps a page.
The enclosing borders have no action."
  (let ((arrow (plist-get layout :arrow))
        (up (plist-get layout :up))
        (down (plist-get layout :down))
        (track (plist-get layout :track)))
    (cond
     ((<= down y (+ down arrow -1)) '(line . down))
     ((<= up y (+ up arrow -1)) '(line . up))
     ((<= track y (+ track (plist-get layout :track-length) -1))
      (cond ((< y (car thumb)) '(page . up))
            ((>= y (+ (car thumb) (cdr thumb))) '(page . down))
            (t 'drag))))))

(defun lispm-desktop-platinum-scroll-press (event)
  "Act on EVENT only while the scroll bar shows enabled controls."
  (interactive "e")
  (when-let* ((position (event-start event))
              (bar (posn-window position))
              ((window-live-p bar))
              (frame (window-frame bar))
              (thumb (frame-parameter frame 'lispm-ui-scroll-thumb))
              (window (frame-parameter frame 'lispm-desktop-platinum-scroll-target))
              ((window-live-p window))
              ((eq window (frame-selected-window (window-frame window))))
              (y (cdr (posn-x-y position)))
              (layout (lispm-desktop-platinum--scroll-layout frame)))
    (pcase (lispm-desktop-platinum--scroll-hit layout thumb y)
      ('drag (lispm-desktop-platinum--scroll-drag window frame (- y (car thumb)) thumb))
      (`(,unit . ,direction)
       (lispm-desktop-platinum--scroll-repeat
        window (lispm-desktop-platinum--scroll-step-fn window (eq direction 'down) unit)
        frame (cons unit direction))))))

(defun lispm-desktop-platinum-scroll-wheel (event)
  "Scroll the bar's document exactly as a wheel EVENT over its text.
Retarget the window without altering the event that Emacs supplied.
Preserve modifiers, acceleration, direction, line counts, pixel deltas
and the document mode's local wheel functions."
  (interactive "e")
  (when-let* ((start (event-start event))
              (bar (posn-window start))
              ((window-live-p bar))
              (frame (window-frame bar))
              (window (frame-parameter frame 'lispm-desktop-platinum-scroll-target))
              ((window-live-p window)))
    (with-selected-window window
      ;; A mode may bind the wheel to a command without an EVENT
      ;; argument (e.g. Calendar).  Supply both the interactive "e"
      ;; argument and the event variables used by mwheel and scaling.
      (let* ((input (cons (car event) (cons (cons window (cdr start)) (cddr event))))
             (last-input-event input)
             (last-command-event input)
             (last-nonmenu-event input)
             (binding (key-binding (vector (car event))))
             (command (or binding (unless (eq (car event) 'touch-end) #'mwheel-scroll))))
        (when (and (commandp command t)
                   (not (eq command #'lispm-desktop-platinum-scroll-wheel)))
          (call-interactively command nil (vector input)))))
    (when (and (window-live-p window) (frame-live-p frame)
               (eq (frame-parameter frame 'lispm-desktop-platinum-scroll-target) window))
      ;; The window-scroll hook runs on redisplay, after this first draw.
      (lispm-desktop-platinum-scroll--clamp-window window)
      (lispm-desktop-platinum--scroll-update window))))

(defun lispm-desktop-platinum--scroll-on-window-scroll (window _start)
  "Clamp UI window scroll bounds and schedule a scroll-bar refresh for WINDOW."
  (lispm-desktop-platinum-scroll--clamp-window window)
  (lispm-desktop-platinum--scroll-schedule))

(defun lispm-desktop-platinum-scroll-enable ()
  "Keep the scroll bars in step with windows, scrolling and selection."
  (add-hook 'post-command-hook #'lispm-desktop-platinum--scroll-schedule)
  (add-hook 'window-scroll-functions #'lispm-desktop-platinum--scroll-on-window-scroll)
  (add-hook 'window-size-change-functions #'lispm-desktop-platinum--scroll-schedule-resize)
  (add-hook 'window-selection-change-functions #'lispm-desktop-platinum--scroll-schedule)
  (add-hook 'window-buffer-change-functions #'lispm-desktop-platinum--scroll-schedule)
  (lispm-desktop-platinum--scroll-schedule))

(provide 'lispm-desktop-platinum-scroll)
;;; lispm-desktop-platinum-scroll.el ends here
