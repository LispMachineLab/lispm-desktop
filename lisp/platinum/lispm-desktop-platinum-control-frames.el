;;; lispm-desktop-platinum-control-frames.el --- NS control frames  -*- lexical-binding: t; -*-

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

;; AppKit makes even a tiny borderless child frame resizable.  A whole
;; arrow, a scroll thumb or the collapsed Control Strip can belong to a
;; resize corner.  Protect these fixed-size controls only.  When AppKit
;; is unavailable, place each control inside the safe area instead.

;;; Code:

(require 'cl-lib)
(require 'lispm-desktop-platinum-frames)

(declare-function ns-do-applescript "nsfns.m" (script))

(defvar lispm-desktop-platinum--control-serial 0
  "Sequence for temporary native titles identifying newly shown controls.")

(defun lispm-desktop-platinum--control-lock-ns (frame)
  "Return non-nil if AppKit leaves FRAME's corners to the control.
Emacs's window-id on NS is not the NSWindow number.  Identify a newly
mapped child by a temporary title made from internal integers only.
Never change a decorated window or a top-level frame."
  (when-let* (((fboundp 'ns-do-applescript))
              (parent (frame-parent frame))
              ((or (eq (frame-parameter frame 'lispm-desktop-control-strip) t)
                   (when-let* ((target (frame-parameter frame 'lispm-desktop-platinum-scroll-target)))
                     (and (window-live-p target) (eq (window-frame target) parent)))))
              ((frame-parameter frame 'undecorated)))
    (let ((prior (frame-parameter frame 'title))
          (tag (format "LispM-control-%d-%d" (emacs-pid)
                       (cl-incf lispm-desktop-platinum--control-serial))))
      (unwind-protect
          (condition-case nil
              (progn
                (set-frame-parameter frame 'title tag)
                ;; Borderless is 0 and the resizable flag is 8.
                (equal "0"
                       (ns-do-applescript
                        (format "use framework \"AppKit\"
set theApp to current application's NSApplication's sharedApplication()
set controlWindow to missing value
repeat with w in theApp's |windows|()
  if (w's title() as text) is \"%s\" and (w's parentWindow()) is not missing value then
    if controlWindow is not missing value then return \"ambiguous\"
    set controlWindow to contents of w
  end if
end repeat
if controlWindow is missing value then return \"unavailable\"
if (controlWindow's styleMask() as integer) = 8 then controlWindow's setStyleMask:0
return (controlWindow's styleMask() as integer) as text" tag))))
            (error nil))
        (when (frame-live-p frame)
          (set-frame-parameter frame 'title prior))))))

(defun lispm-desktop-platinum--control-pad-p (frame)
  "Whether to keep the NS resize corners of FRAME clear.
Cache the AppKit result for the lifetime of this control frame."
  (when (and (eq system-type 'darwin) (eq (framep frame) 'ns))
    (let ((state (frame-parameter frame 'lispm-desktop-control-ns)))
      (unless state
        (setq state (if (lispm-desktop-platinum--control-lock-ns frame)
                        'fixed 'inset))
        (set-frame-parameter frame 'lispm-desktop-control-ns state))
      (eq state 'inset))))

(defun lispm-desktop-platinum-control-insets (edges)
  "Return space reserved at each of EDGES by the largest NS corner there."
  (mapcar (lambda (edge)
            (cl-loop for (side end . size) in lispm-desktop-platinum-resize-corners
                     when (memq edge (list side end)) maximize size))
          edges))

(provide 'lispm-desktop-platinum-control-frames)
;;; lispm-desktop-platinum-control-frames.el ends here
