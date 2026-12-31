;;; lispm-desktop-automation.el --- Screenshots for LispM Desktop  -*- lexical-binding: t; -*-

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

;; The macOS NS port lacks x-export-frames.  Render the same Emacs views
;; as the display module, including the editor inside its floating frame.
;; Other graphical builds can export the requested Emacs frame directly.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'bindat)
(require 'lispm-desktop-display)

(declare-function lispm-desktop-display-module-snapshot-frames
                  "lispm-desktop-display-module" (frame &rest children))
(declare-function x-export-frames "xfns.c" (&optional frames type))

(define-error 'lispm-desktop-automation-unavailable
              "LispM Desktop automation capability unavailable")
(define-error 'lispm-desktop-automation-target-error
              "LispM Desktop automation target error")

(cl-defstruct lispm-desktop-automation-capture
  "A screenshot file, its pixel dimensions and the frames it shows."
  path width height scale-x scale-y target-id layers)

(declare-function lispm-desktop-editor--in-workspace-p "lispm-desktop-editor" (&optional frame))
(defvar lispm-desktop-browser-workspace-name)

(defun lispm-desktop-automation--visible-target-p (frame)
  "Return non-nil if FRAME and its parents are visible desktop surfaces."
  (and (frame-live-p frame)
       (eq (frame-visible-p frame) t)
       (not (frame-parameter frame 'lispm-desktop-pooled))
       (not (frame-parameter frame 'lispm-desktop-buried))
       (not (frame-parameter frame 'lispm-desktop-hidden))
       (let ((parent (frame-parent frame)))
         (or (not parent) (lispm-desktop-automation--visible-target-p parent)))))

(defun lispm-desktop-automation--workspace-frame (id screen)
  "Return SCREEN only while it shows the foreground workspace of ID."
  (and (eq id (lispm-desktop-apps-frontmost))
       (lispm-desktop-apps-full-screen-p id)
       (lispm-desktop-apps-screen-p screen)
       (pcase id
         ('editor (and (fboundp 'lispm-desktop-editor--in-workspace-p)
                       (lispm-desktop-editor--in-workspace-p screen)))
         ('browser (and (bound-and-true-p lispm-desktop-browser-workspace-name)
                        (equal (alist-get 'name (tab-bar--current-tab nil screen))
                               lispm-desktop-browser-workspace-name))))
       screen))

(defun lispm-desktop-automation--named-frame (id)
  "Find the frontmost visible window of kind ID or its active workspace."
  ;; Match desktop_windows order.  Modal windows have a kind but no
  ;; registry entry, and several prompts may be open at the same time.
  (let* ((screen (lispm-desktop-apps-screen))
         (matches (lambda (frame)
                    (and (eq id (lispm-desktop-app-window-id frame))
                         (lispm-desktop-automation--visible-target-p frame)))))
    (or (seq-find matches (lispm-desktop-apps-windows-in-order screen))
        (seq-find matches (lispm-desktop-apps-windows-out-in-order screen))
        (seq-find matches (lispm-desktop-apps-windows screen))
        ;; A registered window can be on a different screen.  A stale
        ;; entry must not select another application or the screen behind it.
        (if-let* ((registered (lispm-desktop-app-window-frame id)))
            (and (eq id (lispm-desktop-app-window-id registered)) registered)
          (lispm-desktop-automation--workspace-frame id screen)))))

(defun lispm-desktop-automation--resolve-target-frame (window)
  "Find the open content frame named by WINDOW, or the desktop by default."
  (let ((frame (cond ((framep window) window)
                     ((memq window '(nil desktop)) (lispm-desktop-apps-screen))
                     ((eq window 'selected) (selected-frame))
                     (t (lispm-desktop-automation--named-frame window)))))
    (unless (lispm-desktop-automation--visible-target-p frame)
      (signal 'lispm-desktop-automation-target-error
              (list (format "No visible window matching %s" window))))
    frame))

(defun lispm-desktop-automation--frame-tree (root)
  "Return ROOT and its visible descendants in back-to-front paint order."
  (cons root
        (cl-loop for child in (reverse (frame-list-z-order root))
                 when (and (eq (frame-parent child) root)
                           (eq (frame-visible-p child) t))
                 append (lispm-desktop-automation--frame-tree child))))

(defun lispm-desktop-automation--ensure-snapshot (frame)
  "Load the NS snapshot function for FRAME, building it if needed."
  (unless (fboundp 'lispm-desktop-display-module-snapshot-frames)
    (when (featurep 'lispm-desktop-display-module)
      (signal 'lispm-desktop-automation-unavailable
              '("Restart Emacs to replace the older LispM display module")))
    ;; Standalone applications usually start this build.  A desktop
    ;; without any standalone windows may be using the module first here.
    ;; A cached build returns nil when called without a callback.
    (lispm-desktop-display-build)
    (with-timeout (15 (signal 'lispm-desktop-automation-unavailable
                              '("Display module still building. Retry the screenshot")))
      (while lispm-desktop-display--building
        (accept-process-output nil 0.05)))
    (lispm-desktop-display-load frame)
    ;; Exporting a window to a separate app also needs CAContext.  Taking
    ;; a snapshot needs only the views, so check the actual function.
    (unless (fboundp 'lispm-desktop-display-module-snapshot-frames)
      (signal 'lispm-desktop-automation-unavailable
              '("Cannot load the macOS display module. Check Xcode Command Line Tools and emacs-module.h")))))

(defun lispm-desktop-automation--ns-snapshot-png (frames)
  "Return a PNG of FRAMES drawn in order, including every child."
  (apply #'lispm-desktop-display-module-snapshot-frames
         (mapcar (lambda (frame)
                   (or (lispm-desktop-display--address frame)
                       (signal 'lispm-desktop-automation-unavailable
                               '("Cannot identify the Emacs view"))))
                 frames)))

(defun lispm-desktop-automation-png-dimensions (bytes)
  "Read the pixel dimensions of PNG BYTES or return nil on a bad header."
  (when (and (stringp bytes) (>= (length bytes) 33)
             (string-prefix-p "\211PNG\r\n\032\n\0\0\0\rIHDR" bytes))
    (let* ((header (bindat-unpack (bindat-type (width uint 32) (height uint 32))
                                  bytes 16))
           (width (alist-get 'width header))
           (height (alist-get 'height header)))
      (when (and (> width 0) (> height 0))
        (cons width height)))))

(defun lispm-desktop-automation--write-png (bytes path)
  "Write BYTES to PATH or a private temporary file and return its name."
  (let* ((file (if path (expand-file-name path)
                 (make-temp-file "lispm-screenshot-" nil ".png")))
         (coding-system-for-write 'no-conversion)
         (done nil))
    (unwind-protect
        (progn
          (write-region bytes nil file nil 'silent)
          (setq done t)
          file)
      (unless (or path done) (delete-file file)))))

(cl-defun lispm-desktop-automation-screenshot (&key window path (composite t))
  "Capture WINDOW to PATH or a temporary PNG.
WINDOW names a floating window, the desktop or the selected frame.
On macOS, COMPOSITE includes the floating frame and visible descendants."
  (let* ((id (if (stringp window) (intern (string-trim window)) (or window 'desktop)))
         (frame (lispm-desktop-automation--resolve-target-frame id))
         (ns (eq (window-system frame) 'ns)))
    (unless (display-graphic-p frame)
      (signal 'lispm-desktop-automation-unavailable
              '("Screenshot capture requires a graphical Emacs frame")))
    (cond (ns (lispm-desktop-automation--ensure-snapshot frame))
          ((not (fboundp 'x-export-frames))
           (signal 'lispm-desktop-automation-unavailable
                   '("This graphical Emacs build has no PNG frame exporter"))))
    (redisplay t)
    (unless (eq frame (lispm-desktop-automation--resolve-target-frame id))
      (signal 'lispm-desktop-automation-target-error '("Screenshot target changed")))
    (let* ((root (if (and ns composite) (lispm-desktop-platinum-window-outer frame) frame))
           (layers (if (and ns composite)
                       (lispm-desktop-automation--frame-tree root)
                     (list frame))))
      (unless (memq frame layers)
        (signal 'lispm-desktop-automation-target-error '("Missing content frame")))
      (let* ((bytes (if ns (lispm-desktop-automation--ns-snapshot-png layers)
                      (x-export-frames layers 'png)))
             (size (or (lispm-desktop-automation-png-dimensions bytes)
                       (signal 'lispm-desktop-automation-unavailable
                               '("Unable to capture all requested frames as PNG")))))
        (make-lispm-desktop-automation-capture
         :width (car size) :height (cdr size)
         :scale-x (/ (float (car size)) (frame-pixel-width root))
         :scale-y (/ (float (cdr size)) (frame-pixel-height root))
         :target-id id :layers layers
         :path (lispm-desktop-automation--write-png bytes path))))))

(provide 'lispm-desktop-automation)
;;; lispm-desktop-automation.el ends here
