;;; lispm-desktop-assistant.el --- The first start's questions, filling the frame  -*- lexical-binding: t; -*-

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

;; The first start asks which language LispM speaks, how text is edited
;; and which appearance LispM wears.  Someone who has never seen Emacs would hardly notice a question
;; at the bottom of an empty frame, so the questions fill the frame
;; instead, as Mac OS Setup Assistant asked its own: a window on the
;; desktop, a question to a page, each choice a large button saying what it
;; does, and each appearance showing a small picture of LispM in its
;; colours.  The page is drawn in Platinum, before any theme is chosen.
;;
;; The language is asked first, and the next pages speak the one chosen.
;; Its eight choices, the computer's language and LispM's seven, each
;; named in itself, stand in two columns of smaller buttons.
;;
;; Every choice has a letter or a digit, shown on its button, that
;; chooses it.  Tab,
;; C-f and C-n ring the next choice, S-Tab, C-b and C-p the one before;
;; Return or Space chooses the one ringed, DEL goes back a question, and
;; Escape or C-g puts the questions off: LispM starts with the first
;; choices and asks again at the next start.  The mouse clicks them too.
;; Where no SVG can be drawn, as in a terminal, the questions are asked in
;; the minibuffer.

;;; Code:

(require 'cl-lib)
(require 'face-remap)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-ui-modal)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-assistant-view "assistant/lispm-desktop-assistant-view")

;;;; The page

(defun lispm-desktop-assistant--scroll-bar (buffer)
  "Say no scroll bar for BUFFER when it is the setup assistant or alert.
This is one of `lispm-desktop-platinum-scroll-bar-functions'."
  (and (member (buffer-name buffer)
               (list lispm-desktop-assistant-buffer-name
                     " *lispm-tty-alert*"
                     " *lispm-confirm-backdrop*"
                     " *lispm-focus-backdrop*"))
       'no))

(add-hook 'lispm-desktop-platinum-scroll-bar-functions #'lispm-desktop-assistant--scroll-bar)

(defvar lispm-desktop-assistant--saved-frame-colors nil
  "Cons (FRAME BG . FRINGE-BG) saved before colouring the frame as desktop.")

(defvar lispm-desktop-assistant--echo-remap-cookies nil
  "Alist of (BUFFER . COOKIES) remapping the echo area to the desktop colour.")

(defun lispm-desktop-assistant--color-echo-area (color)
  "Colour the idle minibuffer and echo area buffers with COLOR."
  (when (stringp color)
    (dolist (name '(" *Minibuf-0*" " *Echo Area 0*" " *Echo Area 1*"))
      (when-let* ((buf (get-buffer name)))
        (with-current-buffer buf
          (mapc #'face-remap-remove-relative
                (alist-get buf lispm-desktop-assistant--echo-remap-cookies))
          (setf (alist-get buf lispm-desktop-assistant--echo-remap-cookies)
                (list (face-remap-add-relative 'default :background color)
                      (face-remap-add-relative 'fringe :background color))))))))

(defun lispm-desktop-assistant--restore-echo-area ()
  "Remove face remappings added by `lispm-desktop-assistant--color-echo-area'."
  (pcase-dolist (`(,buf . ,cookies) lispm-desktop-assistant--echo-remap-cookies)
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (mapc #'face-remap-remove-relative cookies))))
  (setq lispm-desktop-assistant--echo-remap-cookies nil))

(defun lispm-desktop-assistant--save-frame-colors (frame)
  "Remember FRAME's background and fringe colours before changing them."
  (when (and (frame-live-p frame)
             (not (eq (car-safe lispm-desktop-assistant--saved-frame-colors) frame)))
    (setq lispm-desktop-assistant--saved-frame-colors
          (cons frame
                (cons (frame-parameter frame 'background-color)
                      (face-background 'fringe frame nil))))))

(defun lispm-desktop-assistant--restore-frame-colors ()
  "Restore the frame colours saved by `lispm-desktop-assistant--save-frame-colors'."
  (lispm-desktop-assistant--restore-echo-area)
  (when-let* ((saved lispm-desktop-assistant--saved-frame-colors)
              (frame (car saved))
              ((frame-live-p frame)))
    (let ((bg (or (cadr saved)
                  (and (bound-and-true-p lispm-ui-current-palette)
                       (plist-get lispm-ui-current-palette :content))
                  (face-attribute 'default :background nil 'default)))
          (fringe-bg (cddr saved)))
      (when (stringp bg)
        (set-frame-parameter frame 'background-color bg))
      (set-face-background 'fringe (or fringe-bg bg 'unspecified) frame)
      (dolist (face '(window-divider window-divider-first-pixel window-divider-last-pixel))
        (set-face-attribute face frame :foreground 'unspecified))))
  (setq lispm-desktop-assistant--saved-frame-colors nil))

(defun lispm-desktop-assistant-available-p ()
  "Return non-nil when the page can be drawn: an interactive Emacs showing SVG."
  (and (not noninteractive) (display-graphic-p) (image-type-available-p 'svg)))

(defun lispm-desktop-assistant--draw-tty (palette width height page)
  "Return a text rendering of PAGE in PALETTE for a terminal WIDTH by HEIGHT."
  (let* ((desktop (or (plist-get palette :desktop) "#666699"))
         (chrome (or (plist-get palette :chrome) "#DDDDDD"))
         (outline (or (plist-get palette :outline) "#000000"))
         (text (or (plist-get palette :text) "#000000"))
         (muted (or (plist-get palette :muted) "#555555"))
         (accent "#306ba4")
         (box-w (min (max 44 (- width 6)) 64))
         (inner-w (- box-w 2))
         (content-w (- inner-w 6))
         (title (concat " " (lispm-desktop-tr "Welcome to LispM") " "))
         (title-w (string-width title))
         (left-eq (max 2 (/ (- inner-w title-w) 2)))
         (right-eq (max 2 (- inner-w title-w left-eq)))
         (border-face `(:foreground ,outline :background ,chrome))
         (body-face `(:foreground ,text :background ,chrome))
         (muted-face `(:foreground ,muted :background ,chrome))
         (heading-face `(:foreground ,text :background ,chrome :weight bold))
         (shadow-face `(:foreground ,outline :background ,desktop))
         (top-bar (concat (propertize (concat "┌" (make-string left-eq ?═)) 'face border-face)
                          (propertize title 'face heading-face)
                          (propertize (concat (make-string right-eq ?═) "┐") 'face border-face)))
         (sep-bar (propertize (concat "├" (make-string inner-w ?─) "┤") 'face border-face))
         (bot-bar (concat (propertize (concat "└" (make-string inner-w ?─) "┘") 'face border-face)
                          (propertize "█" 'face shadow-face)))
         (shadow-bar (concat " " (propertize (make-string box-w ?▀) 'face shadow-face)))
         (heading (truncate-string-to-width
                   (or (plist-get page :title) (lispm-desktop-tr "Setting LispM up…"))
                   content-w))
         (details (lispm-desktop-core--ui-alert-wrap (or (plist-get page :detail) "") content-w 'lispm-ui-list))
         (logo (or (ignore-errors (lispm-ui-icon-picture "lambda" 16 nil chrome))
                   (list (propertize "  λ  " 'face `(:foreground ,accent :background ,chrome :weight bold)))))
         (done (or (plist-get page :progress) 0))
         (sub (or (plist-get page :subprogress) 0.0))
         (total (max 1 (or (plist-get page :total) 1)))
         (effective (min (float total) (+ (float done) (if (< done total) sub 0.0))))
         (bar-w (max 12 content-w))
         (filled (min bar-w (max 0 (round (/ (* bar-w effective) (float total))))))
         (bar (concat (propertize (make-string filled ?\s)
                                  'face `(:background ,accent :foreground "#ffffff"))
                      (propertize (make-string (- bar-w filled) ?\s)
                                  'face '(:background "#ffffff" :foreground "#222222"))))
         (count-str (format "%d / %d" done total))
         (status-str (truncate-string-to-width (or (plist-get page :status) "") content-w))
         (msg-str (truncate-string-to-width (or (plist-get page :message) "") content-w))
         (rows nil))
    (cl-flet ((make-row (content &optional face centered)
                (let* ((f (or face body-face))
                       (w (string-width content))
                       (pad-l (if centered (max 0 (/ (- inner-w w) 2)) 3))
                       (pad-r (max 0 (- inner-w pad-l w)))
                       (styled (copy-sequence content)))
                  (add-face-text-property 0 (length styled) f t styled)
                  (concat (propertize "│" 'face border-face)
                          (propertize (make-string pad-l ?\s) 'face body-face)
                          styled
                          (propertize (make-string pad-r ?\s) 'face body-face)
                          (propertize "│" 'face border-face)
                          (propertize "█" 'face shadow-face)))))
      (push top-bar rows)
      (push (concat sep-bar (propertize "█" 'face shadow-face)) rows)
      (push (make-row "") rows)
      (push (make-row heading heading-face) rows)
      (dolist (d details)
        (push (make-row d body-face) rows))
      (push (make-row "") rows)
      (dolist (l logo)
        (push (make-row l body-face t) rows))
      (push (make-row "") rows)
      (push (make-row bar) rows)
      (push (make-row count-str muted-face) rows)
      (push (make-row status-str body-face) rows)
      (push (make-row msg-str muted-face) rows)
      (push bot-bar rows)
      (push shadow-bar rows))
    (setq rows (nreverse rows))
    (let* ((box-h (length rows))
           (pad-top (max 0 (/ (- height box-h) 2)))
           (pad-left (make-string (max 0 (/ (- width (1+ box-w)) 2)) ?\s)))
      (concat (make-string pad-top ?\n)
              (mapconcat (lambda (r) (concat pad-left r)) rows "\n")))))

(defun lispm-desktop-assistant--root-frame (&optional frame)
  "Return the top-level parent frame of FRAME, by default the selected frame."
  (let ((frame (or frame (selected-frame))))
    (while (and (frame-live-p frame) (frame-parent frame))
      (setq frame (frame-parent frame)))
    frame))

(defvar lispm-desktop-assistant--palette nil
  "Platinum palette saved when the Setup Assistant opens.")

(defun lispm-desktop-assistant--keep-platinum-on-theme (&rest _)
  "Keep the Setup Assistant frame in Platinum while setup loads another theme."
  (when (and lispm-desktop-assistant--palette
             (lispm-desktop-assistant--visible-p))
    (let ((desktop (plist-get lispm-desktop-assistant--palette :desktop))
          (frame (and (window-live-p lispm-desktop-assistant--window)
                      (window-frame lispm-desktop-assistant--window))))
      (when (and (frame-live-p frame) (stringp desktop))
        (set-frame-parameter frame 'background-color desktop)
        (set-face-background 'fringe desktop frame)
        (set-face-attribute 'window-divider frame :foreground desktop)
        (set-face-attribute 'window-divider-first-pixel frame :foreground desktop)
        (set-face-attribute 'window-divider-last-pixel frame :foreground desktop))
      (lispm-desktop-assistant--color-echo-area desktop)
      (setq lispm-desktop-assistant--shown nil)
      (when lispm-desktop-assistant--last-page
        (lispm-desktop-assistant--show lispm-desktop-assistant--last-page nil nil)))))

(add-hook 'enable-theme-functions #'lispm-desktop-assistant--keep-platinum-on-theme 99)

(defun lispm-desktop-assistant--open ()
  "Fill the selected frame with the assistant's page, drawn in Platinum.
The Platinum theme is enabled for it when no theme is active yet; setting
LispM up afterwards loads the theme chosen."
  (let ((root (lispm-desktop-assistant--root-frame)))
    (when (and (frame-live-p root) (not (eq root (selected-frame))))
      (select-frame root)))
  (unless custom-enabled-themes
    (add-to-list 'custom-theme-load-path (expand-file-name "themes/" lispm-desktop-directory))
    (with-demoted-errors "LispM's Setup Assistant could not load Platinum: %S"
      (load-theme 'platinum t)))
  (lispm-ui-palette-update)
  (setq lispm-desktop-assistant--palette lispm-ui-current-palette)
  (let ((buffer (get-buffer-create lispm-desktop-assistant-buffer-name))
        (desktop (plist-get lispm-ui-current-palette :desktop)))
    ;; What the page leaves bare, the frame's border, the column kept for
    ;; the sign of a truncated line and the echo area's fringes, in the
    ;; desktop's colour too.  The theme loaded once LispM is set up
    ;; colours the frame anew.
    (lispm-desktop-assistant--save-frame-colors (selected-frame))
    (set-frame-parameter nil 'background-color desktop)
    (set-face-background 'fringe desktop (selected-frame))
    (lispm-desktop-assistant--color-echo-area desktop)
    (with-current-buffer buffer
      (face-remap-add-relative 'default :background desktop)
      (face-remap-add-relative 'fringe :background desktop)
      ;; One image fills the window, edge to edge: nothing about it.  The
      ;; window is never scrolled sideways to show point after it.
      (let ((table (or buffer-display-table
                       (setq buffer-display-table (make-display-table)))))
        (set-display-table-slot table 'truncation (vector))
        (set-display-table-slot table 'wrap (vector)))
      (setq-local auto-hscroll-mode nil
                  hscroll-margin 0)
      (setq-local mode-line-format nil
                  header-line-format nil
                  tab-line-format nil
                  cursor-type nil
                  cursor-in-non-selected-windows nil
                  evil-emacs-state-cursor '(nil)
                  evil-normal-state-cursor '(nil)
                  evil-insert-state-cursor '(nil)
                  evil-motion-state-cursor '(nil)
                  truncate-lines t
                  line-spacing nil
                  left-fringe-width 0
                  right-fringe-width 0
                  left-margin-width 0
                  right-margin-width 0
                  vertical-scroll-bar nil
                  horizontal-scroll-bar nil
                  indicate-empty-lines nil
                  show-trailing-whitespace nil
                  scroll-margin 0))
    (let ((message-log-max nil))
      (message nil))
    (let ((window (selected-window)))
      (set-window-dedicated-p window nil)
      (ignore-errors (delete-other-windows window))
      (setq window (selected-window))
      (set-window-dedicated-p window nil)
      (set-window-buffer window buffer)
      (when (and (window-parameter window 'lispm-desktop-platinum-scroll-frame)
                 (fboundp 'lispm-desktop-platinum-scroll-sync))
        (lispm-desktop-platinum-scroll-sync))
      (set-window-scroll-bars window 0 nil 0 nil)
      (set-window-fringes window 0 0)
      (set-window-margins window 0 0)
      (internal-show-cursor window nil)
      (setq lispm-desktop-assistant--window window
            lispm-desktop-assistant--shown nil))))

(defun lispm-desktop-assistant--show (page focused pressed)
  "Show PAGE filling the assistant's window, FOCUSED ringed, PRESSED held.
See `lispm-desktop-assistant-draw'.  Return PAGE's layout.  Nothing is
drawn again while the page and the window's size stay as they are."
  (let* ((window lispm-desktop-assistant--window)
         (frame (window-frame window))
         (palette (or lispm-desktop-assistant--palette lispm-ui-current-palette))
         (_ (when (and (frame-live-p frame)
                       (not (frame-parent frame))
                       (> (or (frame-parameter frame 'tab-bar-lines) 0) 0))
              (set-frame-parameter frame 'tab-bar-lines 0)))
         (graphic (display-graphic-p frame))
         (width (window-body-width window graphic))
         (height (window-body-height window graphic))
         (shown (list graphic width height page focused pressed lispm-ui-palette-generation)))
    (setq lispm-desktop-assistant--last-page page)
    (unless (equal shown lispm-desktop-assistant--shown)
      (setq lispm-desktop-assistant--shown shown)
      (when (and (window-parameter window 'lispm-desktop-platinum-scroll-frame)
                 (fboundp 'lispm-desktop-platinum-scroll-sync))
        (lispm-desktop-platinum-scroll-sync))
      (set-window-scroll-bars window 0 nil 0 nil)
      (set-window-fringes window 0 0)
      (set-window-margins window 0 0)
      (internal-show-cursor window nil)
      (when-let* ((desktop (plist-get palette :desktop)))
        (when (frame-live-p frame)
          (unless (equal (frame-parameter frame 'background-color) desktop)
            (set-frame-parameter frame 'background-color desktop))
          (set-face-background 'fringe desktop frame)
          (set-face-attribute 'window-divider frame :foreground desktop)
          (set-face-attribute 'window-divider-first-pixel frame :foreground desktop)
          (set-face-attribute 'window-divider-last-pixel frame :foreground desktop))
        (lispm-desktop-assistant--color-echo-area desktop))
      (with-current-buffer (window-buffer window)
        (setq-local cursor-type nil
                    cursor-in-non-selected-windows nil
                    evil-emacs-state-cursor '(nil)
                    evil-normal-state-cursor '(nil)
                    evil-insert-state-cursor '(nil)
                    evil-motion-state-cursor '(nil))
        (erase-buffer)
        (if graphic
            (insert (propertize " " 'display
                                (svg-image (lispm-desktop-assistant-draw palette
                                                                         width height page focused pressed)
                                           :ascent 100 :scale 1)))
          (insert (lispm-desktop-assistant--draw-tty palette
                                                     width height page)))
        (goto-char (point-min)))
      (set-window-point window (point-min))
      (set-window-start window (point-min) t)
      (redisplay t))
    (lispm-desktop-assistant--layout width height page)))

(defun lispm-desktop-assistant--read ()
  "Read the next event, a quit included, without quitting; nil after a while
without one, so that a window resized meanwhile is drawn again."
  (lispm-ui-modal-read 0.5))

(defun lispm-desktop-assistant--quit-p (event)
  "Return non-nil when EVENT quits Emacs: Command-Q, or the frame closed."
  (or (eq event 'ns-power-off)
      (eq (car-safe event) 'delete-frame)
      (and (integerp event) (memq 'super (event-modifiers event))
           (eq (event-basic-type event) ?q))))

(defun lispm-desktop-assistant--action (event page layout)
  "Return what EVENT does on PAGE, laid out as LAYOUT, or nil for nothing.
The value is (choose . INDEX), `confirm' (choose the choice ringed),
\(focus . STEP), `back', `later' (put the questions off) or `quit'; or,
for the mouse, (press . TARGET) as a button is pressed and
\(click . TARGET) as it is released, TARGET as
`lispm-desktop-assistant--target-at' returns it."
  (let ((choices (plist-get page :choices)))
    (cl-flet ((target (position)
                (when-let* (((posn-image position))
                            (xy (posn-object-x-y position)))
                  (lispm-desktop-assistant--target-at layout (car xy) (cdr xy)))))
      (cond
       ((and (characterp event)
             (cl-position (downcase event) choices :key (lambda (choice) (plist-get (cdr choice) :key))))
        (cons 'choose (cl-position (downcase event) choices
                                   :key (lambda (choice) (plist-get (cdr choice) :key)))))
       ((memq (lispm-ui-modal-role event) '(confirm press)) 'confirm)
       ((lispm-ui-modal-step event) (cons 'focus (lispm-ui-modal-step event)))
       ((eq (lispm-ui-modal-role event) 'back) (and (plist-get page :back) 'back))
       ((lispm-ui-modal-cancel-p event) 'later)
       ((lispm-desktop-assistant--quit-p event) 'quit)
       ((eq (car-safe event) 'down-mouse-1) (cons 'press (target (event-start event))))
       ((memq (car-safe event) '(mouse-1 drag-mouse-1)) (cons 'click (target (event-end event))))))))

(defun lispm-desktop-assistant--ask-on-page (questions)
  "Ask QUESTIONS on the assistant's page, one to a page.
Return the answers as an alist of (VARIABLE . VALUE) in QUESTIONS'
order, or nil when they were put off."
  (let ((index 0) (focused 0) (pressed nil) (held nil) (answers nil) (result nil))
    (while (not result)
      (let* ((question (nth index questions))
             (count (length (lispm-desktop-assistant--choices question)))
             (page (lispm-desktop-assistant--page question index (length questions)))
             (layout (lispm-desktop-assistant--show page focused pressed))
             (event (lispm-desktop-assistant--read))
             (action (and event (lispm-desktop-assistant--action event page layout))))
        (cl-labels ((answered (variable)
                    ;; The choice made before, when going back or forth.
                    (let ((question (assq variable questions)))
                      (or (cl-position (alist-get variable answers)
                                       (lispm-desktop-assistant--choices question) :key #'car)
                          0)))
                  (choose (choice)
                    (let ((value (car (nth choice (lispm-desktop-assistant--choices question)))))
                      (setf (alist-get (car question) answers) value)
                      ;; The next pages show it.
                      (when (plist-get (cdr question) :live)
                        (set-default (car question) value)))
                    (setq index (1+ index) held nil pressed nil)
                    (if (= index (length questions))
                        (setq result 'answered)
                      (setq focused (answered (car (nth index questions))))))
                  (blink (choice)
                    ;; A button chosen from the keyboard blinks as if pressed.
                    (lispm-ui-modal-flash 'button
                                               (lambda () (lispm-desktop-assistant--show page focused choice)))))
          (pcase action
            (`(choose . ,choice) (blink choice) (choose choice))
            ('confirm (blink focused) (choose focused))
            (`(focus . ,step) (setq focused (lispm-ui-modal-cycle focused step count)))
            ('back (setq index (1- index) held nil pressed nil
                         focused (answered (car (nth index questions)))))
            ('later (setq result 'later)
                    ;; Put off, the choices shown take their first again.
                    (dolist (question questions)
                      (when (plist-get (cdr question) :live)
                        (set-default (car question) (lispm-desktop-assistant-default question)))))
            ('quit (kill-emacs))
            (`(press . ,target) (setq held target pressed target))
            (`(click . ,target)
             (let ((was held))
               (setq held nil pressed nil)
               (cond ((null was))
                     ((not (equal target was)))
                     ((eq target 'back)
                      (setq index (1- index) focused (answered (car (nth index questions)))))
                     (t (setq focused target) (choose target)))))))))
    (when (eq result 'answered)
      (mapcar (lambda (question) (assq (car question) answers)) questions))))

;;;; In the minibuffer

(defun lispm-desktop-assistant--ask-in-minibuffer (questions)
  "Ask QUESTIONS in the minibuffer, one after another.
Return the answers as `lispm-desktop-assistant--ask-on-page' does; C-g
puts the questions off."
  (condition-case nil
      (seq-map-indexed
       (lambda (question index)
         (let* ((choices (lispm-desktop-assistant--choices question))
                (key (car (read-multiple-choice
                           (concat (if (= index 0) (concat (lispm-desktop-tr "Welcome to LispM.") "  ") "")
                                   (lispm-desktop-tr (plist-get (cdr question) :title)))
                           (mapcar (lambda (choice)
                                     (list (plist-get (cdr choice) :key)
                                           (downcase (plist-get (cdr choice) :label))
                                           (plist-get (cdr choice) :text)))
                                   choices))))
                (value (car (seq-find (lambda (choice) (eq (plist-get (cdr choice) :key) key)) choices))))
           (when (plist-get (cdr question) :live)
             (set-default (car question) value))
           (cons (car question) value)))
       questions)
    (quit nil)))

;;;; Asking

(defun lispm-desktop-assistant-ask (questions)
  "Ask QUESTIONS, entries of `lispm-desktop-assistant-questions'.
Return the answers as an alist of (VARIABLE . VALUE) in QUESTIONS'
order, or nil when they were put off.  They are asked on a page filling
the selected frame where it can be drawn, else in the minibuffer.  The
page then stays, saying LispM is being set up, until
`lispm-desktop-assistant-close'."
  (if (not (lispm-desktop-assistant-available-p))
      (lispm-desktop-assistant--ask-in-minibuffer questions)
    (condition-case err
        (progn
          (lispm-desktop-assistant--open)
          (let ((answers (lispm-desktop-assistant--ask-on-page questions)))
            (lispm-desktop-assistant--show (lispm-desktop-assistant--done-page questions answers) nil nil)
            answers))
      (error
       (lispm-desktop-assistant-close)
       (display-warning 'lispm-desktop (format (lispm-desktop-tr "LispM's Setup Assistant failed: %S") err))
       (lispm-desktop-assistant--ask-in-minibuffer questions)))))

(defun lispm-desktop-assistant-report (status)
  "Say STATUS, what setting LispM up is doing, on the page while it is shown."
  (when (lispm-desktop-assistant--visible-p)
    (lispm-desktop-assistant--show (plist-put (copy-sequence lispm-desktop-assistant--last-page)
                                              :status status)
                                   nil nil)))

(defun lispm-desktop-assistant--visible-p ()
  "Return non-nil when the assistant still occupies its window."
  (and (window-live-p lispm-desktop-assistant--window)
       (eq (window-buffer lispm-desktop-assistant--window)
           (get-buffer lispm-desktop-assistant-buffer-name))
       lispm-desktop-assistant--last-page))

(require 'lispm-desktop-assistant-progress "assistant/lispm-desktop-assistant-progress")

(defun lispm-desktop-assistant-close ()
  "Put the assistant's page away, if it is shown."
  (when (window-live-p lispm-desktop-assistant--window)
    (internal-show-cursor lispm-desktop-assistant--window t))
  (when (window-live-p (selected-window))
    (internal-show-cursor (selected-window) t))
  (when-let* ((focus-buf (get-buffer " *lispm-focus-backdrop*")))
    (kill-buffer focus-buf))
  (when-let* ((confirm-buf (get-buffer " *lispm-confirm-backdrop*")))
    (kill-buffer confirm-buf))
  (when-let* ((buffer (get-buffer lispm-desktop-assistant-buffer-name)))
    (when (and (window-live-p lispm-desktop-assistant--window)
               (eq (window-buffer lispm-desktop-assistant--window) buffer)
               (fboundp 'lispm-desktop-empty-buffer))
      (ignore-errors
        (set-window-buffer lispm-desktop-assistant--window
                           (lispm-desktop-empty-buffer))))
    (kill-buffer buffer))
  (let ((message-log-max nil))
    (message nil))
  (lispm-desktop-assistant--restore-frame-colors)
  (when (fboundp 'lispm-ui-palette-update)
    (lispm-ui-palette-update))
  (setq lispm-desktop-assistant--window nil
        lispm-desktop-assistant--shown nil
        lispm-desktop-assistant--last-page nil
        lispm-desktop-assistant--palette nil)
  (when (fboundp 'lispm-desktop-platinum-sync-menu-bar)
    (lispm-desktop-platinum-sync-menu-bar)))


(provide 'lispm-desktop-assistant)
;;; lispm-desktop-assistant.el ends here
