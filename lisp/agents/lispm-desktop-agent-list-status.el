;;; lispm-desktop-agent-list-status.el --- Live session rows  -*- lexical-binding: t; -*-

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

;; A state transition affects a single row, even in an expanded project.
;; Keep its button and layout inputs until the next snapshot or refit.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'lispm-agents)
(require 'lispm-desktop-sidebar)

(defvar lispm-desktop-agent-list-buffer-name)
(defvar lispm-desktop-platinum-info)
(declare-function lispm-desktop-agent-list--info "lispm-desktop-agent-list" (sessions running reading &optional waiting))
(declare-function lispm-desktop-agent-list--running-label "lispm-desktop-agent-list" (buffer))
(declare-function lispm-desktop-agent-list--redraw "lispm-desktop-agent-list" ())
(declare-function lispm-desktop-agent-list--publish "lispm-desktop-agent-list" ())
(declare-function lispm-desktop-agent-list--mark-working "lispm-desktop-agent-list" ())

(cl-defstruct (lispm-desktop-agent-list--model
               (:constructor lispm-desktop-agent-list--make-model))
  "One reader snapshot shared across geometry and disclosure changes."
  groups running-ids counts agents live (trees (make-hash-table :test #'eq)))

(defvar-local lispm-desktop-agent-list--model nil
  "Grouped sessions and lazy project trees for this list's current snapshot.")

(defvar lispm-desktop-agent-list--refresh-timer nil
  "The idle timer of a pending sidebar re-render, or nil.")

(defvar lispm-desktop-agent-list--pending nil
  "Buffers with pending state changes, or t for a structural update.")

(defun lispm-desktop-agent-list--insert-row (buffer icon title meta action help properties &rest layout)
  "Insert a session row and retain the inputs of a live BUFFER's button.
ICON, TITLE, META, ACTION, HELP, PROPERTIES and LAYOUT are the arguments
to `lispm-desktop-sidebar-insert-entry'.  Only META changes with status."
  (let ((props properties))
    (when buffer
      (let ((repaint (lambda (label)
                       (apply #'lispm-desktop-agent-list--insert-row
                              buffer icon title label action help properties layout))))
        (setq props (cons 'lispm-desktop-agent-list-repaint (cons repaint props)))))
    (apply #'lispm-desktop-sidebar-insert-entry icon title meta action help props layout)))

(defun lispm-desktop-agent-list--sample (buffer)
  "Return (BUFFER IDENTITY LABEL) for one live sidebar entry.
A reused chat, a terminal claiming an ID, or a changed title or project
requires a fresh snapshot.  Progress text does not affect the brief label."
  (with-current-buffer buffer
    (list buffer
          (list (lispm-agents-of-buffer buffer) lispm-agents-buffer-session-id
                default-directory lispm-agents-buffer-title lispm-agents-buffer-launched)
          (lispm-desktop-agent-list--running-label buffer))))

(defun lispm-desktop-agent-list--label (buffer)
  "Use the last committed label for BUFFER during a refit or disclosure.
An intermediate state may disappear again before its idle update runs."
  (or (and lispm-desktop-agent-list--model
           (caddr (assq buffer (lispm-desktop-agent-list--model-live
                                lispm-desktop-agent-list--model))))
      (lispm-desktop-agent-list--running-label buffer)))

(defun lispm-desktop-agent-list--repaint (buffer label)
  "Replace BUFFER's visible row with LABEL, keeping its project and actions.
Buffers in folded groups will read their current label when disclosed."
  (when-let* ((start (text-property-any (point-min) (point-max)
                                        'lispm-desktop-agent-list-buffer buffer))
              (draw (get-text-property start 'lispm-desktop-agent-list-repaint)))
    (let ((inhibit-read-only t)
          (key (get-text-property start 'lispm-desktop-agent-list-project)))
      (goto-char start)
      (delete-region start (line-beginning-position 2))
      (funcall draw label)
      (put-text-property start (point) 'lispm-desktop-agent-list-project key))))

(defun lispm-desktop-agent-list--publish-live (model)
  "Update MODEL's live counts, bottom edge and state signal."
  (let* ((counts (lispm-desktop-agent-list--model-counts model))
         (live (mapcar #'car (lispm-desktop-agent-list--model-live model)))
         (running (seq-filter #'lispm-agents-running-p live)))
    (plist-put counts :running (length running))
    (setq lispm-desktop-platinum-info
          (lispm-desktop-agent-list--info
           (plist-get counts :sessions) (length running) (plist-get counts :reading)
           (seq-count #'lispm-agents-buffer-waiting-p running)))
    (lispm-desktop-agent-list--publish)))

(defun lispm-desktop-agent-list--update-status (model buffers)
  "Update BUFFERS in MODEL, returning nil if the snapshot must be rebuilt."
  (let ((live (lispm-desktop-agent-list--model-live model))
        changes)
    (when (cl-every
           (lambda (buffer)
             (when-let* ((old (assq buffer live))
                         (_ (buffer-live-p buffer))
                         (_ (lispm-agents-alive-p buffer))
                         (new (lispm-desktop-agent-list--sample buffer))
                         (_ (equal (cadr old) (cadr new))))
               ;; A different tool can keep the same brief label but change
               ;; its help text.  Numeric progress is absent from both.
               (unless (equal-including-properties (caddr old) (caddr new))
                 (push new changes))
               t))
           buffers)
      (when changes
        (lispm-desktop-sidebar-preserve-rows
         (lambda ()
           (dolist (change changes)
             (lispm-desktop-agent-list--repaint (car change) (caddr change)))
           (lispm-desktop-agent-list--mark-working)))
        (dolist (change changes)
          (setcdr (assq (car change) live) (cdr change)))
        (lispm-desktop-agent-list--publish-live model))
      t)))

(defun lispm-desktop-agent-list--flush ()
  "Apply the pending row updates, falling back to the normal list refresh."
  (let ((pending lispm-desktop-agent-list--pending)
        (list-buffer (get-buffer lispm-desktop-agent-list-buffer-name)))
    (setq lispm-desktop-agent-list--refresh-timer nil
          lispm-desktop-agent-list--pending nil)
    (unless (and list-buffer (consp pending)
                 (or noninteractive (get-buffer-window list-buffer t))
                 (with-current-buffer list-buffer
                   (and lispm-desktop-agent-list--model
                        (lispm-desktop-agent-list--update-status
                         lispm-desktop-agent-list--model pending))))
      (lispm-desktop-agent-list--redraw))))

(defun lispm-desktop-agent-list--refresh-when-idle (&optional buffer)
  "Coalesce state changes for BUFFER.  Without BUFFER request a full redraw.
A full redraw supersedes all status changes, in either arrival order."
  (unless lispm-desktop-agent-list--refresh-timer
    (setq lispm-desktop-agent-list--pending nil
          lispm-desktop-agent-list--refresh-timer
          (run-with-idle-timer 0.2 nil #'lispm-desktop-agent-list--flush)))
  (cond ((null buffer) (setq lispm-desktop-agent-list--pending t))
        ((listp lispm-desktop-agent-list--pending)
         (cl-pushnew buffer lispm-desktop-agent-list--pending))))

(provide 'lispm-desktop-agent-list-status)
;;; lispm-desktop-agent-list-status.el ends here
