;;; lispm-desktop-automation-input.el --- Drive a desktop in process  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Run ordinary Emacs input through the command loop of an isolated
;; desktop.  The press and release belong to one macro so a tracking
;; press can consume the release itself.  No system input, focus
;; requests or model calls are involved.

;;; Code:

(require 'cl-lib)
(require 'text-property-search)
(require 'lispm-desktop-automation)

(defun lispm-desktop-automation--input-frame (window)
  "Resolve WINDOW as for a screenshot and reject changes during redisplay."
  (let* ((id (if (stringp window) (intern (string-trim window)) window))
         (frame (lispm-desktop-automation--resolve-target-frame id)))
    (redisplay t)
    (unless (eq frame (lispm-desktop-automation--resolve-target-frame id))
      (signal 'lispm-desktop-automation-target-error
              (list "Input target changed" window)))
    frame))

(defun lispm-desktop-automation--play (frame events)
  "Send EVENTS to FRAME without consuming pending user input."
  ;; Commands such as `push-button' read the last event even when called
  ;; later from Lisp.  A failed press must not leak into the caller.
  (let ((last-command-event last-command-event)
        (last-input-event last-input-event)
        (last-event-frame last-event-frame)
        (unread-command-events nil)
        (unread-input-method-events nil)
        (unread-post-input-method-events nil))
    (with-selected-frame frame
      (execute-kbd-macro events)))
  t)

(cl-defun lispm-desktop-automation-key (keys &key (window 'selected))
  "Run one complete command bound to KEYS in WINDOW.
Use Emacs `kbd' syntax, for example \"RET\".  WINDOW is
a screenshot target, by default the selected frame."
  (let ((frame (lispm-desktop-automation--input-frame window))
        (events (kbd keys)))
    (with-selected-frame frame
      (with-current-buffer (window-buffer)
        (let ((command (key-binding events t)))
          (unless (and (commandp command) (not (eq command 'undefined)))
            (signal 'lispm-desktop-automation-target-error
                    (list "Unbound or incomplete key sequence" keys))))))
    (lispm-desktop-automation--play frame events)))

(cl-defun lispm-desktop-automation-type (text &key (window 'selected))
  "Type the characters of TEXT through the active keymaps of WINDOW.
Use a screenshot target for WINDOW, by default the selected frame.
Control characters act as keystrokes.  Only use trusted test data."
  (cl-check-type text string)
  (lispm-desktop-automation--play
   (lispm-desktop-automation--input-frame window) (vconcat text)))

(defun lispm-desktop-automation--glyph (point window)
  "Return the mouse position for POINT if its glyph is visible in WINDOW."
  ;; `posn-at-point' can return an adjacent glyph for hidden text.
  (unless (invisible-p point)
    (let ((position (posn-at-point point window)))
      (and position (eql point (posn-point position)) position))))

(defun lispm-desktop-automation--literal-hit (text start end window)
  "Return a hit for visible literal TEXT from START to END in WINDOW."
  ;; A button can carry the same caption in its label and buffer text.
  ;; Resolve that control only once, through its label.
  (and (not (equal text (get-text-property start 'lispm-ui-label)))
       (cl-loop for pos = start then (next-single-char-property-change
                                       pos 'invisible nil end)
                while (< pos end)
                never (invisible-p pos))
       (lispm-desktop-automation--glyph (1- end) window)
       (lispm-desktop-automation--glyph start window)))

(defun lispm-desktop-automation--window-matches (text window)
  "Find positions of visible TEXT and image button labels in WINDOW."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (save-match-data
        (save-restriction
          (narrow-to-region (window-start window) (window-end window t))
          (let ((case-fold-search nil)
                matches)
            (goto-char (point-min))
            (while (search-forward text nil t)
              (let* ((start (match-beginning 0))
                     (hit (lispm-desktop-automation--literal-hit text start (point) window)))
                (when hit (push hit matches))
                (goto-char (1+ start))))
            (goto-char (point-min))
            (cl-loop for label = (text-property-search-forward 'lispm-ui-label text t)
                     while label
                     do (cl-loop with end = (prop-match-end label)
                                 for start = (prop-match-beginning label)
                                 then (next-single-char-property-change start 'button nil end)
                                 while (< start end)
                                 for hit = (lispm-desktop-automation--glyph start window)
                                 when hit do (push hit matches)))
            matches))))))

(cl-defun lispm-desktop-automation-text-positions (text &key (window 'selected))
  "List visible mouse positions matching TEXT in WINDOW.
Match case-sensitive literal buffer text or an exact `lispm-ui-label'.
Search all non-minibuffer panes of this screenshot target, by default
the selected frame.  Return nil for no matches."
  (unless (and (stringp text) (> (length text) 0))
    (signal 'lispm-desktop-automation-target-error (list "Empty locator" text)))
  (let ((frame (lispm-desktop-automation--input-frame window)))
    (cl-loop for pane in (window-list frame 'no-minibuffer)
             append (lispm-desktop-automation--window-matches text pane))))

(defun lispm-desktop-automation--click-position (position)
  "Send a left press and release at POSITION, including pointer samples."
  (lispm-desktop-display--teach-mouse-events)
  (pcase-let* ((pane (posn-window position))
               (frame (window-frame pane))
               (down (list 'down-mouse-1 position))
               (up (list 'mouse-1 position))
               (edges (if (posn-area position)
                          (window-pixel-edges pane)
                        (window-inside-pixel-edges pane)))
               (`(,left ,top . ,_) edges)
               (`(,dx . ,dy) (posn-x-y position))
               (x (+ left dx))
               (y (+ top dy))
               (absolute (if (display-graphic-p frame)
                             (lispm-desktop-platinum--press-pixels down)
                           (cons x y))))
    ;; The desktop samples the live pointer on mouse-up to decide
    ;; whether the gesture moved far enough to drag the icon.
    (cl-letf (((symbol-function 'mouse-pixel-position)
               (lambda () (cons frame (cons x y))))
              ((symbol-function 'mouse-absolute-pixel-position)
               (lambda () absolute))
              ((symbol-function 'mouse-position)
               (lambda ()
                 (cons frame (cons (/ x (frame-char-width frame))
                                   (/ y (frame-char-height frame)))))))
      (lispm-desktop-automation--play frame (vector down up)))))

(cl-defun lispm-desktop-automation-click (x y &key (window 'selected))
  "Click at X and Y in logical pixels of WINDOW's content frame.
WINDOW is a screenshot target, by default the selected frame.  Use
the origin of its inner edges, excluding any surrounding decoration."
  (let* ((frame (lispm-desktop-automation--input-frame window))
         (position (and (natnump x) (< x (frame-inner-width frame))
                        (natnump y) (< y (frame-inner-height frame))
                        (posn-at-x-y x y frame))))
    (unless (and position (window-live-p (posn-window position)))
      (signal 'lispm-desktop-automation-target-error
              (list "No clickable position" x y window)))
    (lispm-desktop-automation--click-position position)))

(cl-defun lispm-desktop-automation-click-text (text &key (window 'selected))
  "Click a unique visible TEXT match in WINDOW, by default the selected frame.
See `lispm-desktop-automation-text-positions' for the locator rules."
  (let ((hits (lispm-desktop-automation-text-positions text :window window)))
    (unless (length= hits 1)
      (signal 'lispm-desktop-automation-target-error
              (list "Expected one visible match" text window (length hits))))
    (lispm-desktop-automation--click-position (car hits))))

(provide 'lispm-desktop-automation-input)
;;; lispm-desktop-automation-input.el ends here
