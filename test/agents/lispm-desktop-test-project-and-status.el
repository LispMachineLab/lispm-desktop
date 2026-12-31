;;; lispm-desktop-test-project-and-status.el --- Project and status tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-sidebar-group-separates-disclosure-and-opening ()
  "Mouse and keyboard activation distinguish the triangle from the folder row."
  (with-temp-buffer
    (let ((folds 0) (opens 0))
      (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
        (lispm-desktop-sidebar-insert-group
         t "Project" "Today" (lambda () (cl-incf folds)) "Fold project"
         nil (lambda () (cl-incf opens)) "Open project"))
      (let* ((triangle (text-property-any (point-min) (point-max)
                                          'lispm-desktop-sidebar-group-part 'triangle))
             (folder (text-property-any (point-min) (point-max)
                                        'lispm-desktop-sidebar-group-part 'open))
             (name (save-excursion (goto-char (point-min)) (search-forward "Project") (- (point) 7))))
        (should (button-at triangle))
        (should (button-at folder))
        (should (< (button-end (button-at triangle)) (button-start (button-at folder))))
        (button-activate (button-at name))
        (button-activate (button-at folder))
        (should (= opens 2))
        (should (= folds 0))
        (goto-char (point-min))
        (forward-button 1)
        (should (= (point) triangle))
        (push-button)
        (should (= folds 1))
        (should (= opens 2))
        (forward-button 1)
        (should (= (point) folder))
        (push-button)
        (should (= folds 1))
        (should (= opens 3))
        (should (equal (button-get (button-at triangle) 'help-echo) "Fold project"))
        (should (equal (button-get (button-at folder) 'help-echo) "Open project"))))))

(ert-deftest lispm-desktop-test-sidebar-group-without-open-action-does-not-fold-name ()
  "The previous argument list remains accepted, with disclosure on its triangle."
  (with-temp-buffer
    (let ((folds 0))
      (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
        (lispm-desktop-sidebar-insert-group nil "Project" nil (lambda () (cl-incf folds)) "Open"))
      (goto-char (point-min))
      (search-forward "Project")
      (should-not (button-at (1- (point))))
      (let ((triangle (text-property-any (point-min) (point-max)
                                         'lispm-desktop-sidebar-group-part 'triangle)))
        (button-activate (button-at triangle))
        (should (= folds 1))))))

(ert-deftest lispm-desktop-test-agent-list-project-folder-opens-without-changing-fold ()
  "Only the project triangle changes folding; folder/name delegate to Agent."
  (with-temp-buffer
    (let* ((now (float-time))
           (group (list :key "/tmp/project" :dir "/tmp/project" :time now :sessions nil))
           (opened nil) (redraws 0)
           (lispm-agents-open-project-functions
            (list (lambda (directory) (push directory opened) t))))
      (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200))
                ((symbol-function 'lispm-desktop-agent-list--redraw) (lambda () (cl-incf redraws)))
                ((symbol-function 'dired-noselect) (lambda (&rest _) (ert-fail "Handled click fell back to Dired"))))
        (lispm-desktop-agent-list--insert-project group now nil)
        (let ((triangle (text-property-any (point-min) (point-max)
                                           'lispm-desktop-sidebar-group-part 'triangle))
              (folder (text-property-any (point-min) (point-max)
                                         'lispm-desktop-sidebar-group-part 'open)))
          (button-activate (button-at folder))
          (should (equal opened '("/tmp/project")))
          (should-not lispm-desktop-agent-list--folds)
          (should (= redraws 0))
          (button-activate (button-at triangle))
          (should (lispm-desktop-agent-list--folded-p group now))
          (should (= redraws 1))
          (button-activate (button-at folder))
          (should (lispm-desktop-agent-list--folded-p group now))
          (should (= (length opened) 2))
          (should (= redraws 1))
          (button-activate (button-at triangle))
          (should-not (lispm-desktop-agent-list--folded-p group now))
          (should (= redraws 2)))))))

(ert-deftest lispm-desktop-test-project-work-uses-session-area ()
  "Agent and Office work modes follow host session layout without app markers."
  (should (eq lispm-agents-work-display-function #'lispm-desktop-agent--show-work))
  (dolist (mode '(lispm-agents-work-mode lispm-office-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (should-not lispm-desktop-conversation-buffer)
      (should (lispm-desktop-terminal-buffer-p (current-buffer))))))

(ert-deftest lispm-desktop-test-agent-focus-keeps-listener ()
  "Focus's conversation and work displays never enter a desktop workspace."
  (let ((source (generate-new-buffer " *Focus source*"))
        (target (generate-new-buffer " *Focus target*"))
        (side (generate-new-buffer " *Focus sessions*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer source)
          (let* ((listener (selected-window))
                 (sessions (display-buffer-in-side-window side '((side . left) (window-width . 20))))
                 (windows (window-list)))
            (set-window-dedicated-p listener t)
            (cl-letf (((symbol-function 'lispm-terminal-p) (lambda (&optional _) t))
                      ((symbol-function 'lispm-desktop-workspace-enter)
                       (lambda (&rest _) (ert-fail "Focus switched desktop workspaces")))
                      ((symbol-function 'lispm-desktop-sidebar-show-in-main)
                       (lambda (&rest _) (ert-fail "Focus entered desktop column layout"))))
              (dolist (show '(lispm-desktop-agent--show lispm-desktop-agent--show-work))
                (funcall show target)
                (should (eq (window-buffer listener) target))
                (should (eq (window-buffer sessions) side))
                (should (equal (window-list) windows))
                (should (eq (window-dedicated-p listener) t))
                (lispm-desktop-switch-to-buffer-in-place source listener)))))
      (mapc #'kill-buffer (list source target side)))))

(ert-deftest lispm-desktop-test-in-place-display-restores-dedication-on-error ()
  "An invalid replacement must not leave the session window undedicated."
  (save-window-excursion
    (delete-other-windows)
    (let ((window (selected-window)))
      (set-window-dedicated-p window t)
      (should-error (lispm-desktop-switch-to-buffer-in-place 42 window))
      (should (eq (window-dedicated-p window) t)))))

(ert-deftest lispm-desktop-test-agent-existing-session-replaces-dedicated-column ()
  "Unmarked restored sessions replace the session column, not the file column."
  (let ((source (generate-new-buffer " *Agent new*"))
        (target (generate-new-buffer " *Agent restored*"))
        (file (generate-new-buffer " *Agent file*")))
    (unwind-protect
        (lispm-desktop-test--with-layout
         (set-window-buffer nil source)
         (with-current-buffer source
           (setq-local lispm-desktop-conversation-buffer t))
         ;; Restored org transcripts can visit files before their mode is set.
         (with-current-buffer target
           (setq-local buffer-file-name "/tmp/lispm-restored-session.org"))
         (let* ((session (selected-window))
                (right (split-window-right))
                (windows (window-list)))
           (set-window-buffer right file)
           (set-window-dedicated-p session t)
           (select-window right)
           (cl-letf (((symbol-function 'lispm-terminal-p) (lambda (&optional _) nil))
                     ((symbol-function 'lispm-desktop-workspace-enter) (lambda (&rest _) nil))
                     ((symbol-function 'lispm-desktop-agent--workspace-name)
                      (lambda (_) '("test" . "/tmp/")))
                     ((symbol-function 'lispm-desktop-sidebar-current-view) #'ignore))
             (dolist (buffer (list target source target))
               (lispm-desktop-agent--show buffer)
               (should (eq (selected-window) session))
               (should (eq (window-buffer session) buffer))
               (should (eq (window-buffer right) file))
               (should (eq (window-dedicated-p session) t))
               (should (= (length (window-list)) (length windows)))))))
      (mapc #'kill-buffer (list source target file)))))

(ert-deftest lispm-desktop-test-agent-app-keeps-dedicated-content-window ()
  "The LispM app switches sessions without entering a workspace or splitting."
  (let ((source (generate-new-buffer " *Agent app new*"))
        (target (generate-new-buffer " *Agent app restored*"))
        (kind (frame-parameter nil 'lispm-desktop-window-kind)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (set-window-buffer nil source)
          (let ((window (selected-window)))
            (set-window-dedicated-p window t)
            (set-frame-parameter nil 'lispm-desktop-window-kind 'lispm)
            (cl-letf (((symbol-function 'lispm-terminal-p) (lambda (&optional _) nil))
                      ((symbol-function 'lispm-desktop-workspace-enter)
                       (lambda (&rest _) (ert-fail "App entered desktop workspace"))))
              (dolist (show '(lispm-desktop-agent--show lispm-desktop-agent--show-work))
                (funcall show target)
                (should (= (length (window-list)) 1))
                (should (eq (window-buffer window) target))
                (should (eq (window-dedicated-p window) t))
                (lispm-desktop-switch-to-buffer-in-place source)))))
      (set-frame-parameter nil 'lispm-desktop-window-kind kind)
      (mapc #'kill-buffer (list source target)))))

(ert-deftest lispm-desktop-test-agent-list-chats-delegates-to-agent ()
  "The Chats folder delegates its home directory without choosing a session."
  (with-temp-buffer
    (let ((lispm-agents-open-project-functions
           (list (lambda (directory)
                   (should (equal directory (directory-file-name (expand-file-name "~/"))))
                   'opened)))
          (now (float-time)))
      (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 1200)))
        (lispm-desktop-agent-list--insert-project
         (list :key 'chats :dir "~" :chats t :time now :sessions nil) now nil))
      (let ((folder (text-property-any (point-min) (point-max)
                                      'lispm-desktop-sidebar-group-part 'open)))
        (should (eq (button-activate (button-at folder)) 'opened)))
      (should-not lispm-desktop-agent-list--folds))))

(ert-deftest lispm-desktop-test-agent-list-follows-the-agents ()
  "The agents sidebar draws a session the user acted on at once, and what
the agents changed themselves once Emacs is idle, and only when it is up."
  (dlet ((lispm-agents-changed-hook nil)
         (lispm-agents-sessions-changed-hook nil)
         (lispm-agents-sessions-arrived-hook nil)
         (eat-exit-hook nil)
         (lispm-desktop-term-exit-functions nil)
         (lispm-desktop-term-status-functions nil))
    (let ((lispm-desktop-agent-list--refresh-timer nil)
          (refreshed 0)
          (scheduled 0))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (&rest _) (setq scheduled (1+ scheduled)) 'timer))
                ((symbol-function 'lispm-desktop-agent-list-refresh)
                 (lambda () (setq refreshed (1+ refreshed)))))
        (lispm-desktop-setup-agent-list)
        (run-hooks 'lispm-agents-sessions-changed-hook)
        (should (= refreshed 1))
        (should-not (get-buffer lispm-desktop-agent-list-buffer-name))
        (run-hooks 'lispm-agents-changed-hook)
        (should (= scheduled 0))
        (with-current-buffer (get-buffer-create lispm-desktop-agent-list-buffer-name)
          (unwind-protect
              (progn
                (run-hooks 'lispm-agents-changed-hook)
                (should (= scheduled 1)))
            (kill-buffer)))
        (should (= refreshed 1))))))

(ert-deftest lispm-desktop-test-agent-list-refreshes-after-agents-only ()
  "Only an agent terminal's exit refreshes the agent sidebar, and only once
Emacs is idle: reading transcripts must not stall the terminal scheduler."
  (let ((lispm-desktop-agent-list--refresh-timer nil)
        (scheduled 0))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest _) (setq scheduled (1+ scheduled)) 'timer))
              ((symbol-function 'lispm-desktop-agent-list-refresh)
               (lambda () (error "Refreshed synchronously")))
              ((symbol-function 'lispm-desktop-agent-list--redraw)
               (lambda () (error "Drawn synchronously"))))
      (with-temp-buffer
        (lispm-desktop-agent-list-refresh-on-exit (current-buffer) 0)
        (should (= scheduled 0)))
      (with-current-buffer (get-buffer-create "*claude:lispm-desktop-test*")
        (unwind-protect
            (lispm-desktop-test--with-agents '((claude :name "Claude Code" :program "emacs"))
              (setq major-mode 'lispm-desktop-term-mode)
              (lispm-desktop-agent-list-refresh-on-exit (current-buffer) 0)
              (lispm-desktop-agent-list-refresh-on-exit (current-buffer) 0)
              (should (= scheduled 1)))
          (kill-buffer))))))

(ert-deftest lispm-desktop-test-agent-list-rereads-only-when-asked ()
  "The agents sidebar has the sessions read anew only when the user
refreshes it or acts on a session.  Sessions arriving from a reader, the
agents changing, an agent's status or exit, a group folded, draw it again
with what the readers have, those once Emacs is idle; arrivals are drawn
whenever the sidebar is there, shown or not."
  (dlet ((lispm-agents-changed-hook nil)
         (lispm-agents-sessions-changed-hook nil)
         (lispm-agents-sessions-arrived-hook nil)
         (lispm-agents-reread-sessions-hook nil)
         (eat-exit-hook nil)
         (lispm-desktop-term-exit-functions nil)
         (lispm-desktop-term-status-functions nil))
    (let ((lispm-desktop-agent-list--refresh-timer nil)
          (idle nil)
          (events nil))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (_seconds _repeat function) (push function idle) 'timer))
                ((symbol-function 'lispm-desktop-sidebar-refresh-list)
                 (lambda (view) (push (list 'draw view) events))))
        (cl-flet ((when-idle ()
                    (let ((functions (reverse idle)))
                      (setq idle nil)
                      (mapc #'funcall functions)))
                  (happened ()
                    (prog1 (reverse events) (setq events nil))))
          (lispm-desktop-setup-agent-list)
          (add-hook 'lispm-agents-reread-sessions-hook (lambda () (push 'reread events)))
          ;; No sidebar, nothing to draw.
          (lispm-agents-sessions-arrived)
          (should-not idle)
          (let ((sidebar (get-buffer-create lispm-desktop-agent-list-buffer-name))
                (terminal (get-buffer-create "*codex:lispm-desktop-test*")))
            (unwind-protect
                (lispm-desktop-test--with-agents '((codex :name "Codex" :program "emacs"))
                  (should-not (get-buffer-window sidebar 'visible))
                  (lispm-agents-sessions-arrived)
                  (lispm-agents-sessions-arrived)
                  (should (= (length idle) 1))
                  (should-not events)
                  (when-idle)
                  (should (equal (happened) '((draw agents))))
                  (run-hooks 'lispm-agents-changed-hook)
                  (when-idle)
                  (should (equal (happened) '((draw agents))))
                  (with-current-buffer terminal
                    (setq major-mode 'lispm-desktop-term-mode
                          lispm-desktop-term-status-records '((:state working))))
                  (run-hook-with-args 'lispm-desktop-term-status-functions terminal)
                  (when-idle)
                  (should (equal (happened) '((draw agents))))
                  (run-hook-with-args 'lispm-desktop-term-exit-functions terminal 0)
                  (when-idle)
                  (should (equal (happened) '((draw agents))))
                  (with-current-buffer sidebar
                    (lispm-desktop-agent-list--toggle-expanded "/tmp/project/"))
                  (should (equal (happened) '((draw agents))))
                  ;; Asked: read anew, then drawn, at once.
                  (lispm-desktop-agent-list-refresh)
                  (should (equal (happened) '(reread (draw agents))))
                  (run-hooks 'lispm-agents-sessions-changed-hook)
                  (should (equal (happened) '(reread (draw agents))))
                  (should-not idle))
              (kill-buffer sidebar)
              (kill-buffer terminal))))))))

;;;;; Program status (OSC 7501)

(defun lispm-desktop-test--term-until (buffer predicate &optional seconds)
  "Run the terminal scheduler until PREDICATE holds in BUFFER, at most
SECONDS; return PREDICATE's value."
  (let ((deadline (+ (float-time) (or seconds 5)))
        (value nil))
    (while (and (not (setq value (with-current-buffer buffer (funcall predicate))))
                (< (float-time) deadline))
      (accept-process-output nil 0.02)
      (lispm-desktop-frame--tick))
    value))

(ert-deftest lispm-desktop-test-term-program-status ()
  "What a program reports of itself (OSC 7501) reaches its terminal's
buffer; what it finished is dismissed once the user types, and what it
was still doing ends with it."
  (lispm-desktop-test--with-term
      ((term "lispm-desktop-test-status" "/bin/sh"
             (list "-c" (concat "printf '\\033]7501;state=working:id=build:progress=40:app=make\\007'; "
                                "printf '\\033]7501;state=blocked:kind=permission:msg="
                                (base64-encode-string "Run tests?") "\\033\\\\'; "
                                "read line; printf '\\033]7501;state=done\\007'; read line; read line"))))
    (should (lispm-desktop-test--term-until
             term (lambda () (eq (plist-get (lispm-desktop-term-status) :state) 'blocked))))
    (with-current-buffer term
      (should (equal lispm-desktop-term-status-records
                     '((:id nil :state blocked :kind permission :progress nil :app nil :title nil
                            :msg "Run tests?")
                       (:id "build" :state working :kind nil :progress 40 :app "make" :title nil
                            :msg nil))))
      (should (equal (lispm-desktop-term-status-label (lispm-desktop-term-status)) "needs approval"))
      (should (memq term (lispm-desktop-term-waiting-buffers)))
      (lispm-desktop-term-send-string "\r"))
    (should (lispm-desktop-test--term-until
             term (lambda () (eq (plist-get (car lispm-desktop-term-status-records) :state) 'done))))
    ;; A task still working outweighs the program's own done.
    (should (eq (plist-get (lispm-desktop-term-status term) :state) 'working))
    (with-current-buffer term (lispm-desktop-term-send-string "\r"))
    (should (lispm-desktop-test--term-until
             term (lambda () (equal (mapcar (lambda (r) (plist-get r :id)) lispm-desktop-term-status-records)
                                    '("build")))))
    (should-not (memq term (lispm-desktop-term-waiting-buffers)))
    (with-current-buffer term (lispm-desktop-term-send-string "\r"))
    (lispm-desktop-test--term-wait term)
    (should-not (buffer-local-value 'lispm-desktop-term-status-records term))))

(ert-deftest lispm-desktop-test-term-program-status-query ()
  "A program asking whether the terminal takes status reports is answered,
before the answer to what it asks next."
  (lispm-desktop-test--with-term
      ((term "lispm-desktop-test-status-query" "/bin/sh"
             '("-c" "stty -icanon -echo min 0 time 10; printf '\\033]7501;?\\033\\\\\\033[c'; sleep 0.3; reply=$(dd bs=256 count=1 2>/dev/null); printf '%s\\n' \"$reply\" | tr '\\033' E")))
    (lispm-desktop-test--term-wait term)
    ;; Joined: the answers are longer than the terminal is wide.
    (let ((text (string-replace "\n" "" (with-current-buffer term
                                          (lispm-desktop-term-module-text lispm-desktop-term--terminal nil)))))
      (should (string-match-p
               (regexp-quote "E]7501;?:states=idle,working,done,blocked,error:kinds=permission,question,authE\\E[?")
               text)))))

(ert-deftest lispm-desktop-test-term-colour-scheme ()
  "A program asking whether the background is dark (DSR 996) is answered,
and one that asked to hear of it (DEC mode 2031) is told when the colours
Emacs gives turn the background from light to dark, and only then."
  (lispm-desktop-test--with-term
      ((term "lispm-desktop-test-scheme" "/bin/sh"
             '("-c" "read go; stty -icanon -echo min 0 time 30; printf '\\033[?996n\\033[?2031h'; a=$(dd bs=64 count=1 2>/dev/null); echo ready; b=$(dd bs=64 count=1 2>/dev/null); printf '[%s][%s]\\n' \"$a\" \"$b\" | tr '\\033' E")))
    (with-current-buffer term
      (let ((colours (lambda (background)
                       (lispm-desktop-term-module-set-colors
                        lispm-desktop-term--terminal
                        (vconcat (make-vector 16 "#808080") (list "#000000" background)))))
            (text (lambda ()
                    (string-replace "\n" "" (lispm-desktop-term-module-text lispm-desktop-term--terminal nil)))))
        (funcall colours "#ffffff")
        (lispm-desktop-term-send-string "\r")
        (should (lispm-desktop-test--term-until term (lambda () (string-match-p "ready" (funcall text)))))
        (funcall colours "#e8e8e8")
        (funcall colours "#1e1e1e")
        (lispm-desktop-test--term-wait term)
        (should (string-match-p (regexp-quote "[E[?997;2n][E[?997;1n]") (funcall text)))))))

(ert-deftest lispm-desktop-test-term-status-picks-what-matters ()
  "A terminal's status is the record that matters most to the user, and
its label says what the program waits for."
  (with-temp-buffer
    (setq lispm-desktop-term-status-records
          '((:id nil :state working :progress 30)
            (:id "a" :state done)
            (:id "b" :state blocked :kind question :msg "Which branch?")))
    (let ((record (lispm-desktop-term-status)))
      (should (equal (plist-get record :id) "b"))
      (should (equal (lispm-desktop-term-status-label record) "has a question"))
      (should (equal (get-text-property 0 'help-echo (lispm-desktop-term-status-label record))
                     "Which branch?")))
    (setq lispm-desktop-term-status-records '((:id nil :state working :progress 30) (:id "a" :state done)))
    (should (equal (lispm-desktop-term-status-label (lispm-desktop-term-status)) "working 30%"))
    (should (equal (lispm-desktop-term-status-label (lispm-desktop-term-status) t) "working"))
    (setq lispm-desktop-term-status-records nil)
    (should-not (lispm-desktop-term-status))))

(ert-deftest lispm-desktop-test-agent-next-waiting ()
  "\\`C-c a n' goes to the terminals waiting for the user, those blocked
first, then those failed or done, and round again."
  (should (eq (keymap-lookup lispm-agents-map "n") #'lispm-desktop-agent-next-waiting))
  (should-error (lispm-desktop-agent-next-waiting) :type 'user-error)
  (let ((buffers nil)
        (shown nil))
    (unwind-protect
        (progn
          (pcase-dolist (`(,name . ,state) '(("busy" . working) ("done" . done) ("asks" . blocked) ("quiet")))
            (with-current-buffer (generate-new-buffer (format " *lispm-desktop-test-%s*" name))
              (setq lispm-desktop-term--terminal 'fake)
              (when state
                (setq lispm-desktop-term-status-records (list (list :state state))))
              (push (current-buffer) buffers)))
          (setq buffers (nreverse buffers))
          (should (equal (lispm-desktop-term-waiting-buffers) (list (nth 2 buffers) (nth 1 buffers))))
          (cl-letf (((symbol-function 'lispm-desktop-agent-show-live) (lambda (buffer) (push buffer shown)))
                    ((symbol-function 'lispm-desktop-sidebar-show-in-main) (lambda (buffer) (push buffer shown))))
            (lispm-desktop-agent-next-waiting)
            (should (eq (car shown) (nth 2 buffers)))
            (with-current-buffer (nth 2 buffers) (lispm-desktop-agent-next-waiting))
            (should (eq (car shown) (nth 1 buffers)))
            (with-current-buffer (nth 1 buffers) (lispm-desktop-agent-next-waiting))
            (should (eq (car shown) (nth 2 buffers)))))
      (mapc #'kill-buffer buffers))))

(provide 'lispm-desktop-test-project-and-status)
;;; lispm-desktop-test-project-and-status.el ends here
