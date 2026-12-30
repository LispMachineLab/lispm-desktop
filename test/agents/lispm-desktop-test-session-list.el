;;; lispm-desktop-test-session-list.el --- Session list tests  -*- lexical-binding: t; -*-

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

;; Loaded by lispm-desktop-test.el after the shared fixtures.

;;; Code:

(ert-deftest lispm-desktop-test-agent-list-trees-sessions ()
  "A session an agent started is drawn under the session that started it,
even from a different working directory,
once that one is opened by its triangle or the right arrow, and hidden
again by the left arrow; one that cannot be resumed says it is opened as
its transcript, and gets no Resume in its menu."
  (lispm-desktop-test--with-agents
      `((codex :name "Codex" :program "emacs" :icon (identity "◎" nil)
               :resumable ,(lambda (session) (not (plist-get session :parent)))
               :sessions ,(lambda ()
                            (let ((now (float-time)))
                              (list (list :agent 'codex :id "0199" :cwd "/tmp/project/"
                                          :title "Fix the build" :started (- now 30) :time (- now 30))
                                    (list :agent 'codex :id "0200" :cwd "/tmp/child-worktree/"
                                          :title "Find the failing test" :started (- now 20) :time (- now 20)
                                          :parent "0199")
                                    (list :agent 'codex :id "0201" :cwd "/tmp/project/"
                                          :title "Ship it" :started (- now 10) :time (- now 10)))))))
    (let ((lispm-agents--session-readers nil)
          (lispm-agents-state-file (make-temp-file "lispm-desktop-test-sessions"))
          (lispm-agents--archived 'unloaded))
      (with-current-buffer (get-buffer-create lispm-desktop-agent-list-buffer-name)
        (unwind-protect
            ;; Drawn wide enough for whole titles: a batch Emacs has no window.
            (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
             (cl-flet ((text () (buffer-substring-no-properties (point-min) (point-max)))
                      (triangle () (text-property-any (point-min) (point-max)
                                                      'lispm-desktop-agent-list-triangle t))
                      (lead-width (line)
                        "Return the width in pixels of LINE's lead, before its icon."
                        (save-excursion
                          (goto-char line)
                          (let ((width 0) done)
                            (while (and (not done) (not (eolp)))
                              (let ((display (get-text-property (point) 'display)))
                                (cond ((eq (get-text-property (point) 'lispm-desktop-sidebar-group-part)
                                           'open)
                                       (setq done t))
                                      ((and (consp display) (eq (car display) 'space))
                                       (setq width (+ width (car (plist-get (cdr display) :width))))
                                       (forward-char 1))
                                      ((or (get-text-property (point) 'lispm-desktop-agent-list-triangle)
                                           (eq (get-text-property (point) 'lispm-desktop-sidebar-group-part)
                                               'triangle))
                                       (setq width (+ width (lispm-desktop-px
                                                             lispm-desktop-sidebar-triangle-width)))
                                       (forward-char 1))
                                      (t (setq done t)))))
                            width))))
              (lispm-desktop-agent-list-mode)
              (lispm-desktop-agent-list--render)
              (should (string-search "Fix the build" (text)))
              (should (string-search "Ship it" (text)))
              (should-not (string-search "Find the failing test" (text)))
              ;; The session that started one has the triangle; the others none.
              (should (triangle))
              (should (equal (get-text-property (triangle) 'help-echo) "Show the sessions it started"))
              (should (= (count-lines (point-min) (point-max)) 4))
              (funcall (get-text-property (triangle) 'action) (triangle))
              (should (string-search "Find the failing test" (text)))
              (should (equal (get-text-property (triangle) 'help-echo) "Hide the sessions it started"))
              (should (= (count-lines (point-min) (point-max)) 5))
              ;; The child is a level deeper than its parent, right under it.
              (let ((parent (text-property-any (point-min) (point-max) 'lispm-agents-session
                                               (car (seq-filter
                                                     (lambda (s) (equal (plist-get s :id) "0199"))
                                                     (mapcar (lambda (position)
                                                               (get-text-property position 'lispm-agents-session))
                                                             (number-sequence (point-min) (1- (point-max))))))))
                    (child (save-excursion
                             (goto-char (point-min))
                             (search-forward "Find the failing test")
                             (line-beginning-position))))
                (should (= (line-number-at-pos child) (1+ (line-number-at-pos parent))))
                ;; Sessions stand one level in from their project, and
                ;; sub-sessions one level in from the session they belong to.
                (let ((parent-line (save-excursion (goto-char parent) (line-beginning-position)))
                      (group-line (save-excursion
                                    (goto-char (text-property-any (point-min) (point-max)
                                                                  'lispm-desktop-sidebar-group-part
                                                                  'open))
                                    (line-beginning-position))))
                  (should (= (lead-width parent-line)
                             (+ (lead-width group-line)
                                (lispm-desktop-px lispm-desktop-sidebar-indent))))
                  (should (= (lead-width child)
                             (+ (lead-width parent-line)
                                (lispm-desktop-px lispm-desktop-sidebar-indent)))))
                (should (string-match-p "Open the transcript of codex session 0200"
                                        (get-text-property child 'help-echo)))
                (should (string-match-p "Resume codex session 0199"
                                        (get-text-property parent 'help-echo)))
                ;; The arrows close and open it at point.
                (goto-char parent)
                (lispm-desktop-agent-list-close-sub-sessions)
                (should-not (string-search "Find the failing test" (text)))
                (lispm-desktop-agent-list-open-sub-sessions)
                (should (string-search "Find the failing test" (text)))
                (goto-char (save-excursion (goto-char (point-min)) (search-forward "Ship it")
                                           (line-beginning-position)))
                (should-error (lispm-desktop-agent-list-open-sub-sessions) :type 'user-error))))
          (kill-buffer)
          (delete-file lispm-agents-state-file))))))

(ert-deftest lispm-desktop-test-agent-list-resume-with-model-menu ()
  "A stopped session supporting a model override offers Resume with;
the action keeps the clicked session, and running or unsupported sessions
and transcripts that cannot be resumed do not offer it."
  ;; Older LispM Agent versions do not expose model-aware resume yet.
  (skip-unless (fboundp 'lispm-agents-session-model-resumable-p))
  (lispm-desktop-test--with-agents
      `((claude :name "Claude Code" :program "emacs"
                :resume-arguments ,(lambda (id) (list "--resume" id))
                :model-arguments ,(lambda (model) (list "--model" model))
                :resumable ,(lambda (session) (not (plist-get session :parent))))
        (other :name "Other" :program "emacs"))
    (let (shown acted)
      (with-temp-buffer
        (insert "Session")
        (save-window-excursion
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'lispm-desktop-popup-frame-xy) (lambda (_) '(10 . 20)))
                    ((symbol-function 'lispm-ui-menu)
                     (lambda (items &rest _) (setq shown items)))
                    ((symbol-function 'lispm-agents-session-buffer)
                     (lambda (id) (when (equal id "running") (current-buffer))))
                    ((symbol-function 'lispm-agents-archived-p) #'ignore)
                    ((symbol-function 'lispm-agents-session-act)
                     (lambda (action session) (setq acted (list action session)))))
            (cl-labels ((menu (session)
                          (put-text-property (point-min) (point-max) 'lispm-agents-session session)
                          (lispm-desktop-agent-list-context-menu
                           (list 'mouse-3 (list (selected-window) 1 '(0 . 0) 0)))
                          (seq-find (lambda (item)
                                      (and (listp item)
                                           (equal (plist-get item :label) "Resume with…")))
                                    shown)))
              (let* ((session '(:agent claude :id "stopped" :cwd "/tmp/project/"))
                     (item (menu session)))
                (should item)
                (should (equal (mapcar (lambda (entry) (plist-get entry :label))
                                      (seq-take shown 2))
                               '("Resume" "Resume with…")))
                (funcall (plist-get item :action))
                (should (equal acted (list 'resume-with session))))
              (should-not (menu '(:agent claude :id "running")))
              (should-not (menu '(:agent claude :id "child" :parent "stopped")))
              (should-not (menu '(:agent other :id "stopped")))
              ;; An older LispM Agent still offers its original actions.
              (cl-letf (((symbol-function 'lispm-agents-session-model-resumable-p) nil))
                (should-not (menu '(:agent claude :id "stopped")))
                (should (equal (plist-get (car shown) :label) "Resume"))))))))))

(ert-deftest lispm-desktop-test-agent-list-keeps-launch-order-while-waiting ()
  "Waiting and recent output do not move an older session above a newer
one.  The waiting session has its own status mark beside the label,
and the bottom edge counts it."
  (lispm-desktop-test--with-agents
      `((codex :name "Codex" :program "emacs" :icon (identity "◎" nil)
               :sessions ,(lambda ()
                            (let ((now (float-time)))
                              (list (list :agent 'codex :id "0199" :cwd "/tmp/project/"
                                          :title "Fix the build" :started (- now 30)
                                          :time now)
                                    (list :agent 'codex :id "0200" :cwd "/tmp/project/"
                                          :title "Ship it" :started (- now 10)
                                          :time (- now 10)))))))
    (let ((lispm-agents--session-readers nil)
          (lispm-agents-state-file (make-temp-file "lispm-desktop-test-sessions"))
          (lispm-agents--archived 'unloaded)
          (lispm-agents-terminal-live-p-function #'buffer-live-p)
          (terminal (get-buffer-create "*codex:project:0199*")))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
            (with-current-buffer terminal
              (setq major-mode 'lispm-desktop-term-mode
                    default-directory "/tmp/project/"
                    lispm-agents-buffer-session-id "0199"
                    lispm-desktop-term-status-records '((:state blocked :kind permission))))
            (should (equal (lispm-agents-buffer-status terminal) '(:state blocked :kind permission)))
            (should (equal (lispm-desktop-agent-list--running-label terminal) "needs approval"))
            (with-current-buffer (get-buffer-create lispm-desktop-agent-list-buffer-name)
              (unwind-protect
                  (progn
                    (lispm-desktop-agent-list-mode)
                    (lispm-desktop-agent-list--render)
                    (let ((fix (save-excursion (goto-char (point-min)) (search-forward "Fix the build")))
                          (ship (save-excursion (goto-char (point-min)) (search-forward "Ship it"))))
                      (should (< ship fix))
                      ;; Bold names identify projects, marks show waiting.
                      (should (string-search "! approval" (buffer-string)))
                      (should-not (string-search ":weight bold" (format "%S" (get-text-property (1- fix) 'face))))
                      (should-not (string-search ":weight bold" (format "%S" (get-text-property (1- ship) 'face))))
                      (should (equal lispm-desktop-platinum-info "2 sessions, 1 waiting, 1 running"))))
                (kill-buffer))))
        (kill-buffer terminal)
        (delete-file lispm-agents-state-file)))))

(ert-deftest lispm-desktop-test-agent-list-merges-unrecorded-terminals-by-opening ()
  "New terminals and resumed sessions share one opening order, regardless
of buffer focus.  The preview still counts only recorded root sessions."
  (let* ((now (float-time))
         (older (generate-new-buffer "*codex:older-unrecorded*"))
         (newer (generate-new-buffer "*codex:newer-unrecorded*"))
         (live (list older newer))
         (lispm-agents-terminal-live-p-function #'buffer-live-p)
         (lispm-agents--session-readers nil)
         (lispm-agents--archived nil)
         (lispm-agents-state-file (make-temp-file "lispm-desktop-test-opening"))
         (lispm-desktop-agent-list-project-preview 1))
    (unwind-protect
        (lispm-desktop-test--with-agents
            `((codex :name "Codex" :program "emacs" :icon (identity "◎" nil)
                     :sessions ,(lambda ()
                                  (list (list :agent 'codex :id "recorded" :cwd "/tmp/project/"
                                              :title "Resumed session" :started (- now 3600)
                                              :time (- now 3600))
                                        (list :agent 'codex :id "hidden" :cwd "/tmp/project/"
                                              :title "Older recorded session" :started (- now 7200)
                                              :time (- now 7200))))))
          (with-temp-file lispm-agents-state-file (insert "(:archived nil)"))
          (lispm-agents-session-opened 'codex "recorded" (- now 10))
          (cl-loop for terminal in live
                   for time in (list (- now 20) (- now 5))
                   for title in '("Older new terminal" "Newer new terminal")
                   do (with-current-buffer terminal
                        (setq major-mode 'lispm-desktop-term-mode
                              default-directory "/tmp/project/"
                              lispm-agents-buffer-agent 'codex
                              lispm-agents-buffer-title title
                              lispm-agents-buffer-launched time)))
          (cl-letf (((symbol-function 'lispm-agents-live-buffers) (lambda () live))
                    ((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
            (with-temp-buffer
              (lispm-desktop-agent-list-mode)
              (lispm-desktop-agent-list--render)
              (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                (should (< (string-search "Newer new terminal" text)
                           (string-search "Resumed session" text)))
                (should (< (string-search "Resumed session" text)
                           (string-search "Older new terminal" text)))
                (should-not (string-search "Older recorded session" text))
                (should (string-search "1 more…" text))
                ;; Selecting another terminal reverses buffer-list's MRU order.
                (setq live (reverse live))
                (lispm-desktop-agent-list--render)
                (should (equal text (buffer-substring-no-properties (point-min) (point-max)))))
              ;; A later resume moves the recorded session above both terminals.
              (lispm-agents-session-opened 'codex "recorded" now)
              (lispm-desktop-agent-list--render)
              (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                (should (< (string-search "Resumed session" text)
                           (string-search "Newer new terminal" text)))))))
      (mapc #'kill-buffer (list older newer))
      (delete-file lispm-agents-state-file))))

(ert-deftest lispm-desktop-test-agent-list-recent-resume-keeps-project-open ()
  "An old transcript resumed recently remains visible after its terminal
closes; explicit folding still wins."
  (let* ((now (float-time))
         (group (list :key "project" :time (- now (* 30 86400))
                      :opened (- now 10) :running nil)))
    (with-temp-buffer
      (should-not (lispm-desktop-agent-list--default-folded-p group now))
      (setq lispm-desktop-agent-list--folds '(("project" . t)))
      (should (lispm-desktop-agent-list--folded-p group now)))
    (plist-put group :opened (- now (* 8 86400)))
    (should (lispm-desktop-agent-list--default-folded-p group now))))

(ert-deftest lispm-desktop-test-agent-list-marks-the-session-at-work ()
  "The row of the agent buffer being worked on stands out in the agent
sidebar, under the highlight of the row at point: a running session's
row, else its terminal's.  The mark follows the user to another agent
buffer, stays while a buffer of no agent beside it has the keyboard, and
goes when no agent buffer is shown."
  (lispm-desktop-test--with-agents
      `((codex :name "Codex" :program "emacs" :icon (identity "◎" nil)
               :sessions ,(lambda ()
                            (let ((now (float-time)))
                              (list (list :agent 'codex :id "0199" :cwd "/tmp/project/"
                                          :title "Fix the build" :time (- now 30))
                                    (list :agent 'codex :id "0200" :cwd "/tmp/project/"
                                          :title "Ship it" :time (- now 10)))))))
    (let ((lispm-agents--session-readers nil)
          (lispm-agents-state-file (make-temp-file "lispm-desktop-test-sessions"))
          (lispm-agents--archived 'unloaded)
          (lispm-agents-terminal-live-p-function #'buffer-live-p)
          (session (get-buffer-create "*codex:project:0199*"))
          (fresh (get-buffer-create "*codex:project:new*"))
          (notes (get-buffer-create "*lispm-desktop-test-notes*"))
          (sidebar (get-buffer-create lispm-desktop-agent-list-buffer-name)))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
            (dolist (terminal (list session fresh))
              (with-current-buffer terminal
                (setq major-mode 'lispm-desktop-term-mode
                      default-directory "/tmp/project/")))
            (with-current-buffer session
              (setq lispm-agents-buffer-session-id "0199"))
            (with-current-buffer sidebar
              (lispm-desktop-agent-list-mode))
            (save-window-excursion
              (delete-other-windows)
              (cl-flet ((marked ()
                          (with-current-buffer sidebar
                            (when-let* ((overlay lispm-desktop-sidebar--current)
                                        ((overlay-buffer overlay)))
                              (buffer-substring-no-properties (overlay-start overlay)
                                                              (overlay-end overlay)))))
                        (follow (buffer)
                          (switch-to-buffer buffer)
                          (lispm-desktop-agent-list--follow-work))
                        (render ()
                          (with-current-buffer sidebar
                            (lispm-desktop-agent-list--render))))
                (switch-to-buffer session)
                (render)
                ;; The session's row, the whole line, under `hl-line''s.
                (should (string-search "Fix the build" (marked)))
                (should (string-suffix-p "\n" (marked)))
                (with-current-buffer sidebar
                  (should (eq (overlay-get lispm-desktop-sidebar--current 'face)
                              'lispm-desktop-platinum-row-current))
                  (should (< (overlay-get lispm-desktop-sidebar--current 'priority) -50)))
                ;; A terminal without a recorded session: its own row.
                (follow fresh)
                (should (string-search "new" (marked)))
                (should-not (string-search "Fix the build" (marked)))
                ;; A buffer of no agent beside the session leaves it marked.
                (follow session)
                (select-window (split-window))
                (follow notes)
                (should (string-search "Fix the build" (marked)))
                ;; No agent buffer shown, no row marked.
                (delete-other-windows)
                (follow notes)
                (should-not (marked))
                ;; Drawn anew, the list marks the row again.
                (follow session)
                (render)
                (should (string-search "Fix the build" (marked))))))
        (mapc #'kill-buffer (list session fresh notes sidebar))
        (delete-file lispm-agents-state-file)))))

(ert-deftest lispm-desktop-test-agent-list-hides-archived-running-sessions ()
  "An archived session is hidden with the terminal still running it, which
runs on; showing archived sessions shows it as running again."
  (lispm-desktop-test--with-agents
      `((codex :name "Codex" :program "emacs" :icon (identity "◎" nil)
               :sessions ,(lambda ()
                            (let ((now (float-time)))
                              (list (list :agent 'codex :id "0199" :cwd "/tmp/project/"
                                          :title "Fix the build" :time (- now 30))
                                    (list :agent 'codex :id "0200" :cwd "/tmp/project/"
                                          :title "Ship it" :time (- now 10)))))))
    (let ((lispm-agents--session-readers nil)
          (lispm-agents-state-file (make-temp-file "lispm-desktop-test-sessions"))
          (lispm-agents--archived 'unloaded)
          (lispm-agents-terminal-live-p-function #'buffer-live-p)
          (terminal (get-buffer-create "*codex:project:0199*")))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
            (with-current-buffer terminal
              (setq major-mode 'lispm-desktop-term-mode
                    default-directory "/tmp/project/"
                    lispm-agents-buffer-session-id "0199"))
            (lispm-agents-set-archived '(:agent codex :id "0199") t)
            (with-current-buffer (get-buffer-create lispm-desktop-agent-list-buffer-name)
              (unwind-protect
                  (cl-flet ((text () (buffer-substring-no-properties (point-min) (point-max))))
                    (lispm-desktop-agent-list-mode)
                    (lispm-desktop-agent-list--render)
                    (should-not (string-search "Fix the build" (text)))
                    (should (string-search "Ship it" (text)))
                    (should (equal lispm-desktop-platinum-info "1 session"))
                    ;; Hidden, not stopped.
                    (should (lispm-agents-running-p terminal))
                    (should (eq (lispm-agents-session-buffer "0199") terminal))
                    (setq lispm-desktop-agent-list--show-archived t)
                    (lispm-desktop-agent-list--render)
                    (should (string-search "Fix the build" (text)))
                    (should (equal lispm-desktop-platinum-info "2 sessions, 1 running")))
                (kill-buffer))))
        (kill-buffer terminal)
        (delete-file lispm-agents-state-file)))))

(ert-deftest lispm-desktop-test-agent-list-idle-agents-are-not-running ()
  "A session of an agent inside Emacs whose buffer is open but idle is
labelled idle and not counted as running; once the agent works, it is."
  (let* ((chat (generate-new-buffer "*lispm chat*"))
         (state 'idle)
         (lispm-agents-status-functions
          (list (lambda (buffer) (and (eq buffer chat) (list :state state))))))
    (lispm-desktop-test--with-agents
        `((lispm :name "LispM" :new ignore :icon (identity "λ" nil)
                 :buffer-p ,(lambda (buffer) (eq buffer chat))
                 :sessions ,(lambda ()
                              (list (list :agent 'lispm :id "0300" :cwd "/tmp/project/"
                                          :title "Plan the week" :time (- (float-time) 30))))))
      (let ((lispm-agents--session-readers nil)
            (lispm-agents-state-file (make-temp-file "lispm-desktop-test-sessions"))
            (lispm-agents--archived 'unloaded))
        (with-current-buffer chat
          (setq default-directory "/tmp/project/"
                lispm-agents-buffer-session-id "0300"))
        (unwind-protect
            (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
              (with-current-buffer (get-buffer-create lispm-desktop-agent-list-buffer-name)
                (unwind-protect
                    (cl-flet ((text () (buffer-substring-no-properties (point-min) (point-max))))
                      (lispm-desktop-agent-list-mode)
                      (lispm-desktop-agent-list--render)
                      (should (string-search "Plan the week" (text)))
                      (should (equal (lispm-desktop-agent-list--running-label chat) "idle"))
                      (should (equal lispm-desktop-platinum-info "1 session"))
                      (setq state 'working)
                      (lispm-desktop-agent-list--render)
                      (should (equal (lispm-desktop-agent-list--running-label chat) "working"))
                      (should (equal lispm-desktop-platinum-info "1 session, 1 running")))
                  (kill-buffer))))
          (kill-buffer chat)
          (delete-file lispm-agents-state-file))))))

(ert-deftest lispm-desktop-test-lispm-keeps-session-start-time ()
  "LispM's creation time reaches the common session sorter independently
of transcript updates."
  (let ((sessions (mapcar #'lispm-desktop-lispm--session
                          '((:id "older" :root "/tmp/project/" :title "Older"
                             :started 10 :time 30 :parent "parent")
                            (:id "newer" :root "/tmp/project/" :title "Newer"
                             :started 20 :time 20)))))
    (should (equal (plist-get (car sessions) :parent) "parent"))
    (should (equal (mapcar (lambda (session) (plist-get session :id))
                          (lispm-agents--sort-sessions sessions))
                   '("newer" "older")))))

(ert-deftest lispm-desktop-test-lispm-tags-opened-session-once ()
  "Tagging a newly opened or cleared session records its position once;
repeated state changes and transcript updates do not move it."
  ;; The accessors are inlined into `lispm-desktop-lispm--tag-buffer', so a
  ;; stub of `lispm-agent-id' would not be called: use a real agent.
  (let ((now 10) opened
        (agent (lispm-agent--create :id "original" :name 'assistant)))
    (cl-letf (((symbol-function 'lispm-desktop-lispm--buffer-agent) (lambda () agent))
              ((symbol-function 'float-time) (lambda (&optional _time) now))
              ((symbol-function 'lispm-agents-session-opened)
               (lambda (agent session time) (push (list agent session time) opened))))
      (with-temp-buffer
        (lispm-desktop-lispm--tag-buffer)
        (should (equal opened '((lispm "original" 10))))
        (setq now 20)
        (lispm-desktop-lispm--tag-buffer)
        (should (= lispm-agents-buffer-launched 10))
        (should (= (length opened) 1))
        (setq agent (lispm-agent--create :id "cleared" :name 'assistant))
        (lispm-desktop-lispm--tag-buffer)
        (should (= lispm-agents-buffer-launched 20))
        (should (equal opened '((lispm "cleared" 20) (lispm "original" 10)))))
      ;; Opening the recorded session in a new chat is a resume.
      (setq now 30)
      (with-temp-buffer
        (lispm-desktop-lispm--tag-buffer)
        (should (equal (car opened) '(lispm "cleared" 30)))))))

(ert-deftest lispm-desktop-test-lispm-user-turn-unarchives ()
  "A user turn unarchives its real agent; idle and unattended turns do not."
  (let ((lispm-agents-state-file (make-temp-file "lispm-desktop-test-sessions"))
        (lispm-agents--archived 'unloaded)
        (session '(:agent lispm :id "0300"))
        (agent (lispm-agent--create :name 'archive-test :id "0300"
                                    :state 'idle :attended nil)))
    (unwind-protect
        (dlet ((lispm-agents-changed-hook nil))
          (lispm-agents-set-archived session t)
          (lispm-desktop-lispm--changed agent)
          (should (lispm-agents-archived-p session))
          (setf (lispm-agent-state agent) 'acting)
          (lispm-desktop-lispm--changed agent)
          (should (lispm-agents-archived-p session))
          (setf (lispm-agent-attended agent) t)
          (lispm-desktop-lispm--changed agent)
          (should-not (lispm-agents-archived-p session)))
      (delete-file lispm-agents-state-file))))

(ert-deftest lispm-desktop-test-lispm-buffer-p-includes-background-helpers ()
  "In the chat interface, a conversation with a chat view is represented by
its chat buffer, while a background helper without a chat view is represented
by its session transcript buffer so it appears in the live roster and Work view."
  (dlet ((lispm-interface 'chat))
    (let* ((boss-transcript (generate-new-buffer " *lispm-test-boss-transcript*"))
           (boss-chat (generate-new-buffer "*lispm boss*"))
           (helper-transcript (generate-new-buffer " *lispm-test-helper-transcript*"))
           (boss (lispm-agent--create :id "boss-id" :name 'boss
                                      :buffer boss-transcript :view boss-chat))
           (helper (lispm-agent--create :id "helper-id" :name 'helper
                                        :buffer helper-transcript :view nil)))
      (unwind-protect
          (progn
            (with-current-buffer boss-transcript
              (setq-local lispm-session-mode t lispm-session-agent boss))
            (with-current-buffer boss-chat
              (setq-local major-mode 'lispm-chat-mode lispm-chat-agent boss))
            (with-current-buffer helper-transcript
              (setq-local lispm-session-mode t lispm-session-agent helper)
              (lispm-desktop-lispm--tag-buffer)
              (should-not lispm-desktop-conversation-buffer))
            (should (lispm-desktop-lispm-buffer-p boss-chat))
            (should-not (lispm-desktop-lispm-buffer-p boss-transcript))
            (should (lispm-desktop-lispm-buffer-p helper-transcript)))
        (mapc #'kill-buffer (list boss-transcript boss-chat helper-transcript))))))

(ert-deftest lispm-desktop-test-agent-list-refreshes-on-status-changes ()
  "An agent terminal's status refreshes the agent sidebar, once Emacs is
idle, when its label there changes; progress alone does not."
  (let ((lispm-desktop-agent-list--refresh-timer nil)
        (scheduled 0))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest _) (setq scheduled (1+ scheduled)) nil)))
      (with-current-buffer (get-buffer-create "*codex:lispm-desktop-test*")
        (unwind-protect
            (lispm-desktop-test--with-agents '((codex :name "Codex" :program "emacs"))
              (setq major-mode 'lispm-desktop-term-mode)
              (setq lispm-desktop-term-status-records '((:state working :progress 10)))
              (lispm-desktop-agent-list-refresh-on-status (current-buffer))
              (setq lispm-desktop-term-status-records '((:state working :progress 20)))
              (lispm-desktop-agent-list-refresh-on-status (current-buffer))
              (should (= scheduled 1))
              (should (equal (lispm-desktop-agent-list--running-label (current-buffer)) "working"))
              (setq lispm-desktop-term-status-records '((:state blocked :kind permission)))
              (lispm-desktop-agent-list-refresh-on-status (current-buffer))
              (should (= scheduled 2))
              (should (equal (lispm-desktop-agent-list--running-label (current-buffer)) "needs approval"))
              (setq lispm-desktop-term-status-records nil)
              (should (equal (lispm-desktop-agent-list--running-label (current-buffer)) "running")))
          (kill-buffer))))))

(ert-deftest lispm-desktop-test-agent-list-toolbar-combo-and-mru ()
  "The agent sidebar toolbar puts the combo button for the most recently
used harness and its dropdown menu on the left, followed by LispM's
standalone button."
  (let ((lispm-desktop-agent-list--last-used nil)
        (launched nil)
        (shown nil))
    (lispm-desktop-test--with-agents
        `((lispm :name "LispM" :built-in t :icon (identity "λ" nil) :text-icon "λ"
                 :command ,(lambda () (interactive) (push 'lispm launched)))
          (claude :name "Claude Code" :built-in t :program "emacs"
                  :icon (identity "C" nil) :text-icon "C" :key "c"
                  :command ,(lambda () (interactive) (push 'claude launched)))
          (codex :name "Codex" :built-in t :program "emacs"
                 :icon (identity "X" nil) :text-icon "X" :key "x"
                 :command ,(lambda () (interactive) (push 'codex launched)))
          (antigravity :name "Antigravity" :program "emacs"
                       :icon (identity "A" nil) :text-icon "A" :key "y"
                       :command ,(lambda () (interactive) (push 'antigravity launched)))
          (openclaw :name "OpenClaw" :program "emacs"
                    :icon (identity "O" nil) :text-icon "O" :key "o"
                    :command ,(lambda () (interactive) (push 'openclaw launched)))
          (hermes :name "Hermes" :program "emacs"
                  :icon (identity "H" nil) :text-icon "H" :key "h"
                  :command ,(lambda () (interactive) (push 'hermes launched))))
      ;; With no prior sessions, definition order holds: Claude Code on
      ;; the combo button plus the attached menu arrow on the left, then
      ;; LispM standalone.
      (let ((actions (lispm-desktop-agent-list--toolbar-actions
                      (lispm-agents-available) nil nil)))
        (should (equal (mapcar #'car actions) '("C+" "▾" "λ+")))
        (should-not (nth 4 (nth 0 actions)))
        (should (nth 4 (nth 1 actions)))
        (should-not (nth 4 (nth 2 actions))))
      ;; Recorded sessions reorder harnesses by most recent activity while
      ;; keeping LispM's standalone button after the combo button.
      (let* ((sessions '((:agent codex :id "1" :time 100)
                         (:agent antigravity :id "2" :time 300)
                         (:agent openclaw :id "3" :time 200)))
             (actions (lispm-desktop-agent-list--toolbar-actions
                       (lispm-agents-available) sessions nil)))
        (should (equal (mapcar #'car actions) '("A+" "▾" "λ+")))
        (cl-letf (((symbol-function 'lispm-agents-sessions-snapshot)
                   (lambda () (cons sessions nil)))
                  ((symbol-function 'lispm-agents-live-buffers) (lambda () nil))
                  ((symbol-function 'lispm-ui-menu)
                   (lambda (items &rest _) (setq shown items))))
          (lispm-desktop-agent-list-new-menu)
          (should (equal (mapcar (lambda (item) (plist-get item :label)) shown)
                         '("A New Antigravity Session"
                           "O New OpenClaw Session"
                           "X New Codex Session"
                           "C New Claude Code Session"
                           "H New Hermes Session")))
          ;; Choosing Hermes from the menu runs it and promotes it to the
          ;; combo button's direct action.
          (cl-letf (((symbol-function 'lispm-desktop-agent-list--redraw) #'ignore))
            (funcall (plist-get (car (last shown)) :action)))
          (should (equal launched '(hermes)))
          (should (equal (mapcar #'car (lispm-desktop-agent-list--toolbar-actions
                                        (lispm-agents-available) sessions nil))
                         '("H+" "▾" "λ+"))))))))

(ert-deftest lispm-desktop-test-title-bar-shows-program-status ()
  "A terminal's title bar shows what its program says it is doing."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (let* ((lispm-ui-current-palette (lispm-ui-derive-palette "#FFFFFF" "#000000"
                                                                                  "#777777" "#6363CE"))
         (bar (lispm-desktop-platinum-draw-title-bar 600 t nil "codex" nil '(on on nil) nil
                                                      (propertize "needs approval" 'face '(:foreground "#CE3131"))))
         (title (seq-find (lambda (position)
                            (equal (get-text-property position 'keymap bar) lispm-desktop-platinum-title-map))
                          (number-sequence 0 (1- (length bar)))))
         (data (plist-get (cdr (get-text-property title 'display bar)) :data))
         (svg (with-temp-buffer (insert data) (libxml-parse-xml-region (point-min) (point-max))))
         (texts (dom-by-tag svg 'text)))
    ;; The title is drawn in the bar, the status after it in its own colour.
    (should (seq-find (lambda (text) (string-search "codex" (dom-text text))) texts))
    (let ((status (seq-find (lambda (text) (string-search "needs approval" (dom-text text))) texts)))
      (should status)
      (should (equal (dom-attr status 'fill) "#CE3131")))))

(provide 'lispm-desktop-test-session-list)
;;; lispm-desktop-test-session-list.el ends here
