;;; lispm-desktop-test-session-resume.el --- Native session openings  -*- lexical-binding: t; -*-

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

;; Exercise both session-list notification protocols and compare the
;; incremental sidebar with the result of a subsequent full refit.

;;; Code:

(defun lispm-desktop-test--resume-rows ()
  "Return all displayed session IDs and their live buffers, in row order."
  (save-excursion
    (goto-char (point-min))
    (let (rows)
      (while (not (eobp))
        (when-let* ((session (get-text-property (point) 'lispm-agents-session)))
          (push (cons (plist-get session :id)
                      (get-text-property (point) 'lispm-desktop-agent-list-buffer))
                rows))
        (forward-line))
      (nreverse rows))))

(defun lispm-desktop-test--resume-list (check &optional nested overflow)
  "Call CHECK with a stopped session, a live target and a resume callback.
NESTED makes the target a child of a displayed row.  OVERFLOW adds a
longer tail of historical sessions.  Reads after initial rendering and
deferred rebuilds are failures."
  (let* ((dir (make-temp-file "desktop-resume-" t))
         (file (make-temp-file (expand-file-name "session-" dir)))
         (lispm-agents-state-file (expand-file-name "state" dir))
         (lispm-agents-session-readers nil)
         (lispm-agents-changed-hook nil)
         (lispm-agents-sessions-changed-hook '(lispm-desktop-agent-list--sessions-changed))
         (lispm-agents-show-function #'ignore)
         (lispm-desktop-agent-list-buffer-name (generate-new-buffer-name " *Resume list*"))
         (sidebar (get-buffer-create lispm-desktop-agent-list-buffer-name))
         (target (generate-new-buffer " *Resume chat*"))
         (time (float-time (file-attribute-modification-time (file-attributes file))))
         (session (list :agent 'lispm :id "old" :title "Restored" :cwd "/tmp/second/"
                        :file file :time time :started 10 :parent (when nested "sibling")))
         (sessions (list (list :agent 'lispm :id "first" :title "First" :started 30
                               :time time :cwd "/tmp/first/")
                         (list :agent 'lispm :id "sibling" :title "Sibling" :started 20
                               :time time :cwd "/tmp/second/")
                         session))
         (older (when overflow
                  (cl-loop for n from 1 to 4
                           collect (list :agent 'lispm :id (number-to-string n)
                                         :title "Earlier" :cwd "/tmp/second/"
                                         :time time :started n))))
         (active nil)
         (resume (lambda (item)
                   (setq active target)
                   (with-current-buffer target
                     (setq lispm-agents-buffer-session-id (plist-get item :id)
                           lispm-agents-buffer-launched (float-time)))
                   target))
         (lispm-agents-status-functions (list (lambda (_) '(:state blocked :kind permission)))))
    (unwind-protect
        (lispm-desktop-test--with-agents
            `((lispm :name "Native" :icon (identity "◎" nil)
                     :buffer-p ,(lambda (buffer) (eq buffer active))
                     :resume ,resume :sessions ,(lambda () (append sessions older))))
          (with-current-buffer sidebar
            (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200))
                      ((symbol-function 'lispm-desktop-agent-list--working-buffer)
                       (lambda (_) active)))
              (lispm-desktop-agent-list-mode)
              (when nested (setq lispm-desktop-agent-list--opened '((lispm . "sibling"))))
              (lispm-desktop-agent-list--render)
              (should (equal (mapcar #'car (seq-take (lispm-desktop-test--resume-rows) 3))
                             '("first" "sibling" "old")))
              (goto-char (text-property-any (point-min) (point-max) 'lispm-agents-session session))
              (cl-letf (((symbol-function 'lispm-agents-sessions-snapshot)
                         (lambda () (ert-fail "Reread all sessions")))
                        ((symbol-function 'lispm-desktop-agent-list--refresh-when-idle)
                         (lambda (&rest _) (ert-fail "Queued a full rebuild"))))
                (funcall check session target resume)))))
      (kill-buffer sidebar)
      (kill-buffer target)
      (delete-directory dir t))))

(defun lispm-desktop-test--opened-event (session target)
  "Send the SESSION and TARGET hint even when testing with an older Agent."
  (lispm-agents-session-opened 'lispm (plist-get session :id)
                               (buffer-local-value 'lispm-agents-buffer-launched target))
  (dlet ((lispm-agents-resumed-session (cons session target)))
    (run-hooks 'lispm-agents-sessions-changed-hook)))

(ert-deftest lispm-desktop-test-agent-list-restores-one-row ()
  "A known resume moves a project and its live row without redrawing siblings."
  (lispm-desktop-test--resume-list
   (lambda (session target resume)
     (let ((expected (list (cons "old" target) '("sibling") '("first"))))
       (cl-letf (((symbol-function 'lispm-desktop-agent-list--draw-group)
                  (lambda (&rest _) (ert-fail "Redrew the project"))))
         (if (boundp 'lispm-agents-resumed-session)
             (button-activate (button-at (point)))
           (funcall resume session)
           (lispm-desktop-test--opened-event session target)))
       (should (equal (lispm-desktop-test--resume-rows) expected))
       (should (eq (get-text-property (point) 'lispm-desktop-agent-list-buffer) target))
       (should (eq (get-text-property (overlay-start lispm-desktop-sidebar--current)
                                      'lispm-desktop-agent-list-buffer) target))
       (should (get-text-property (point) 'lispm-desktop-agent-list-repaint))
       (let ((counts (lispm-desktop-agent-list--model-counts lispm-desktop-agent-list--model)))
         (should (= (plist-get counts :running) 1))
         (should (= (plist-get counts :sessions) 3)))
       (should (string-search "1 waiting" lispm-desktop-platinum-info))
       (let ((lispm-agents-status-functions (list (lambda (_) '(:state idle))))
             (model lispm-desktop-agent-list--model))
         (should (lispm-desktop-agent-list--update-status model (list target)))
         (should (zerop (plist-get (lispm-desktop-agent-list--model-counts model) :running)))
         (should-not (string-search "waiting" lispm-desktop-platinum-info)))
       (button-activate (button-at (point)))
       (lispm-desktop-agent-list--refit)
       (should (equal (lispm-desktop-test--resume-rows) expected))))))

(ert-deftest lispm-desktop-test-agent-list-resume-keeps-preview-and-folds ()
  "A promoted project keeps its preview and other groups stay folded."
  (lispm-desktop-test--resume-list
   (lambda (session target resume)
     (pcase-let* ((model lispm-desktop-agent-list--model)
                  (`(,first ,second) (lispm-desktop-agent-list--model-groups model))
                  (key (plist-get second :key)))
       (lispm-desktop-agent-list--toggle-fold first)
       (funcall resume session)
       (lispm-desktop-test--opened-event session target)
       (should (equal (mapcar #'car (lispm-desktop-test--resume-rows))
                      '("old" "sibling" "4" "3" "2")))
       (lispm-desktop-agent-list--toggle-expanded key)
       (should (equal (mapcar #'car (lispm-desktop-test--resume-rows))
                      '("old" "sibling" "4" "3" "2" "1")))
       (lispm-desktop-agent-list--toggle-fold first)
       (should (equal (mapcar #'car (lispm-desktop-test--resume-rows))
                      '("old" "sibling" "4" "3" "2" "1" "first")))
       (should (eq (get-text-property (point) 'lispm-desktop-agent-list-buffer) target))))
   nil t))

(ert-deftest lispm-desktop-test-agent-list-restores-child-under-parent ()
  "A restored child stays under its parent when the project moves."
  (lispm-desktop-test--resume-list
   (lambda (session target resume)
     (funcall resume session)
     (lispm-desktop-test--opened-event (copy-sequence session) target)
     (should (equal (lispm-desktop-test--resume-rows)
                    (list '("sibling") (cons "old" target) '("first"))))
     (should (eq (get-text-property (point) 'lispm-desktop-agent-list-buffer) target)))
   t))

(ert-deftest lispm-desktop-test-agent-list-resume-refreshes-stale-and-hidden ()
  "Hidden, unknown or subsequently edited files and unhinted changes reread."
  (lispm-desktop-test--resume-list
   (lambda (session target resume)
     (funcall resume session)
     (let ((refreshes 0))
       (cl-letf (((symbol-function 'lispm-desktop-agent-list-refresh)
                  (lambda () (cl-incf refreshes))))
         (run-hooks 'lispm-agents-sessions-changed-hook)
         (lispm-desktop-test--opened-event (plist-put (copy-sequence session) :title "Old") target)
         (lispm-desktop-test--opened-event (plist-put (copy-sequence session) :time 0) target)
         ;; A pending exit or reset can leave this buffer on an unrelated row.
         (let ((model lispm-desktop-agent-list--model))
           (setf (lispm-desktop-agent-list--model-live model) (list (list target)))
           (lispm-desktop-test--opened-event session target)
           (setf (lispm-desktop-agent-list--model-live model) nil))
         (lispm-desktop-agent-list--toggle-fold
          (cadr (lispm-desktop-agent-list--model-groups lispm-desktop-agent-list--model)))
         (lispm-desktop-test--opened-event session target)
         (should (= refreshes 5)))))))

(provide 'lispm-desktop-test-session-resume)
;;; lispm-desktop-test-session-resume.el ends here
