;;; lispm-desktop-agent-list-resume.el --- Restored session rows  -*- lexical-binding: t; -*-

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

;; A known native session becomes live without changing the set of files.
;; Carry its row into the current opening order.  The reader remains the
;; authority for unmatched, out-of-date or structural changes.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'lispm-agents)
(require 'lispm-desktop-sidebar)
(require 'lispm-desktop-agent-list-status "agents/lispm-desktop-agent-list-status")

(defvar lispm-agents-resumed-session)
(defvar lispm-desktop-agent-list-buffer-name)
(declare-function lispm-desktop-agent-list-refresh "lispm-desktop-agent-list" ())
(declare-function lispm-desktop-agent-list--draw-group "lispm-desktop-agent-list" (group now))
(declare-function lispm-desktop-agent-list--mark-working "lispm-desktop-agent-list" ())
(declare-function lispm-desktop-agent-list--insert-session "lispm-desktop-agent-list"
                  (tree depth now running-ids chats directory))

(defun lispm-desktop-agent-list--current-resume-p (session buffer)
  "Whether SESSION still describes the native file opened in BUFFER.
A changed file may have a new title, parent or directory.  Let the normal
snapshot reconcile it, just as it does after a rename or archive action."
  (and (eq (plist-get session :agent) 'lispm)
       (buffer-live-p buffer)
       (eq (lispm-agents-of-buffer buffer) 'lispm)
       (equal (buffer-local-value 'lispm-agents-buffer-session-id buffer)
              (plist-get session :id))
       (when-let* ((file (plist-get session :file))
                   (attrs (file-attributes file)))
         (equal (plist-get session :time)
                (float-time (file-attribute-modification-time attrs))))))

(defun lispm-desktop-agent-list--promote (model group session buffer opened)
  "Record SESSION's newly live BUFFER and opening time OPENED in MODEL.
GROUP belongs to this snapshot.  Reuse its identity for the disclosure
button, and discard only its cached tree.  Chats always stay last."
  (plist-put group :sessions (cons session (remq session (plist-get group :sessions))))
  (plist-put group :running (cons buffer (plist-get group :running)))
  (plist-put group :opened opened)
  (when (lispm-agents-buffer-waiting-p buffer)
    (plist-put group :waiting t))
  (remhash group (lispm-desktop-agent-list--model-trees model))
  (unless (plist-get group :chats)
    (setf (lispm-desktop-agent-list--model-groups model)
          (cons group (remq group (lispm-desktop-agent-list--model-groups model)))))
  (push (plist-get session :id) (lispm-desktop-agent-list--model-running-ids model))
  (push (lispm-desktop-agent-list--sample buffer) (lispm-desktop-agent-list--model-live model)))

(defun lispm-desktop-agent-list--move-row (model group session position)
  "Promote SESSION at POSITION in GROUP, using the updated MODEL.
Redraw only this row for independent sessions.  For nested sessions
recompute the project so parentage and open disclosures stay intact."
  (let* ((inhibit-read-only t)
         (project 'lispm-desktop-agent-list-project)
         (beg (previous-single-property-change position project))
         (end (next-single-property-change position project nil (point-max)))
         (first (text-property-not-all (point-min) (point-max) project nil))
         (now (float-time)))
    (when (and (> beg first) (not (plist-get group :chats)))
      (transpose-regions first beg beg end)
      (setq position (+ first (- position beg))
            end (+ first (- end beg))
            beg first))
    (if (or (plist-get session :parent)
            (seq-some (lambda (item)
                        (and (eq (plist-get item :agent) 'lispm)
                             (equal (plist-get item :parent) (plist-get session :id))))
                      (plist-get group :sessions)))
        (progn
          (delete-region beg end)
          (goto-char beg)
          (lispm-desktop-agent-list--draw-group group now))
      (goto-char position)
      (delete-region position (line-beginning-position 2))
      (goto-char beg)
      (forward-line)
      (let ((start (point)))
        (lispm-desktop-agent-list--insert-session
         (list session) 1 now (lispm-desktop-agent-list--model-running-ids model)
         (plist-get group :chats) (plist-get group :dir))
        (put-text-property start (point) project (plist-get group :key))))
    (lispm-desktop-agent-list--mark-working)))

(defun lispm-desktop-agent-list--resume-row (session buffer)
  "Apply a confirmed SESSION opening in BUFFER to the visible snapshot.
Return nil if no visible row matches or a fresh snapshot must decide
the order, for example when opening times tie or the clock went back."
  (when-let* ((model lispm-desktop-agent-list--model)
              ;; A reused buffer may still have a different row pending removal.
              (_ (not (assq buffer (lispm-desktop-agent-list--model-live model))))
              (_ (not (member (plist-get session :id)
                              (lispm-desktop-agent-list--model-running-ids model))))
              (match (save-excursion
                       (goto-char (point-min))
                       (text-property-search-forward 'lispm-agents-session session #'equal)))
              (position (prop-match-beginning match))
              (known (get-text-property position 'lispm-agents-session))
              (key (get-text-property position 'lispm-desktop-agent-list-project))
              (groups (lispm-desktop-agent-list--model-groups model))
              (group (seq-find (lambda (item) (equal key (plist-get item :key))) groups))
              (_ (memq known (plist-get group :sessions)))
              (opened (buffer-local-value 'lispm-agents-buffer-launched buffer))
              (_ (> opened (max (plist-get group :opened) (plist-get (car groups) :opened)))))
    (lispm-desktop-agent-list--promote model group known buffer opened)
    (lispm-desktop-sidebar-preserve-rows
     (lambda () (lispm-desktop-agent-list--move-row model group known position)))
    (lispm-desktop-agent-list--publish-live model)
    t))

(defun lispm-desktop-agent-list--sessions-changed ()
  "Patch a known native opening, or refresh for all other notifications.
Older versions of Agent send no resume information."
  (unless (when-let* ((event (bound-and-true-p lispm-agents-resumed-session))
                      (list (get-buffer lispm-desktop-agent-list-buffer-name))
                      (_ (or noninteractive (get-buffer-window list t)))
                      (_ (lispm-desktop-agent-list--current-resume-p (car event) (cdr event))))
            (with-current-buffer list
              (lispm-desktop-agent-list--resume-row (car event) (cdr event))))
    (lispm-desktop-agent-list-refresh)))

(provide 'lispm-desktop-agent-list-resume)
;;; lispm-desktop-agent-list-resume.el ends here
