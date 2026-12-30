;;; lispm-desktop-test-terminal-startup.el --- Terminal startup tests  -*- lexical-binding: t; -*-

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

(defmacro lispm-desktop-test--with-agents (agents &rest body)
  "Run BODY with AGENTS, (AGENT . PROPERTIES), the only agents defined,
their keys bound in keymaps of the test's own."
  (declare (indent 1))
  `(let ((lispm-agents-defined nil)
         (lispm-agents--keys nil)
         (lispm-agents-map (make-sparse-keymap))
         (lispm-desktop-agent-list-mode-map (make-sparse-keymap)))
     (pcase-dolist (`(,agent . ,props) ,agents)
       (apply #'lispm-agents-define agent props))
     ,@body))

(ert-deftest lispm-desktop-test-claude-follows-emacs-theme ()
  "Claude Code starts with its theme \"auto\", asking the terminal for
Emacs's colours, unless its user chose a theme: in its user, project or
local settings, or in its old global configuration other than the default
\"dark\".  Settings it cannot read choose nothing."
  (let* ((home (make-temp-file "lispm-desktop-test-home" t))
         (project (expand-file-name "project/" home))
         (process-environment (cons (concat "HOME=" home) process-environment))
         (auto '("--settings" "{\"theme\":\"auto\"}")))
    (cl-flet ((put-json (file text)
                (make-directory (file-name-directory file) t)
                (with-temp-file file (insert text))))
      (unwind-protect
          (progn
            (make-directory project)
            (should (equal (lispm-agents-claude--arguments project) auto))
            (put-json (expand-file-name ".claude.json" home) "{\"numStartups\":3,\"theme\":\"dark\"}")
            (put-json (expand-file-name ".claude/settings.json" home) "{\"theme\":")
            (should (equal (lispm-agents-claude--arguments project) auto))
            (dolist (file (list (expand-file-name ".claude.json" home)
                                (expand-file-name ".claude/settings.json" home)
                                (expand-file-name ".claude/settings.json" project)
                                (expand-file-name ".claude/settings.local.json" project)))
              (put-json file "{\"permissions\":{},\"theme\":\"light-daltonized\"}")
              (should-not (lispm-agents-claude--arguments project))
              (put-json file "[]"))
            ;; Launched, Claude gets the arguments before its own.
            (let (command)
              (lispm-desktop-test--with-agents nil
                (lispm-agents-setup-claude)
                (cl-letf (((symbol-function 'lispm-agents-available-p) #'always)
                          ((symbol-function 'lispm-agents-ide-start) #'ignore)
                          ((symbol-function 'lispm-agents-claude--context) #'ignore)
                          ((symbol-function 'lispm-desktop-terminal-make)
                           (lambda (_name &rest program)
                             (setq command program)
                             (get-buffer-create " *lispm-desktop-test-launch*"))))
                  (unwind-protect
                      (lispm-agents-launch 'claude project "lispm-desktop-test-launch"
                                           '("--session-id" "x"))
                    (kill-buffer " *lispm-desktop-test-launch*"))))
              (should (equal command `("claude" ,@auto "--session-id" "x")))))
        (delete-directory home t)))))

(ert-deftest lispm-desktop-test-agents-type-into-desktop-terminals ()
  "Agents are given what they are sent, as typed, in the desktop's terminals."
  (should (eq lispm-agents-terminal-send-function #'lispm-desktop-terminal-send))
  (let (sent)
    (cl-letf (((symbol-function 'lispm-desktop-term-buffer-p) #'always)
              ((symbol-function 'lispm-desktop-term-send-string)
               (lambda (string buffer &optional paste) (push (list string buffer paste) sent))))
      (lispm-desktop-terminal-send 'terminal "\r")
      (lispm-desktop-terminal-paste 'terminal "text"))
    (should (equal sent '(("text" terminal t) ("\r" terminal nil))))))

(ert-deftest lispm-desktop-test-agent-list-says-it-is-reading ()
  "The agents sidebar's bottom edge counts the sessions and the terminals
running, and says when sessions are still being read."
  (should (equal (lispm-desktop-agent-list--info 1 0 nil) "1 session"))
  (should (equal (lispm-desktop-agent-list--info 3 2 nil) "3 sessions, 2 running"))
  (should (equal (lispm-desktop-agent-list--info 0 0 t) "0 sessions, still reading…"))
  (should (equal (lispm-desktop-agent-list--info 4 1 t) "4 sessions, 1 running, still reading…"))
  (should (equal (lispm-desktop-agent-list--info 4 2 nil 1) "4 sessions, 1 waiting, 2 running")))

(ert-deftest lispm-desktop-test-agent-terminals-know-their-agent ()
  "A terminal is an agent's when started for it, or named after it while
that agent is defined; a shell is no agent's."
  (lispm-desktop-test--with-agents
      '((codex :name "Codex" :program "emacs"))
    (let ((named (get-buffer-create "*codex:lispm-desktop-test*"))
          (tagged (get-buffer-create "*lispm-desktop-test-tagged*"))
          (shell (get-buffer-create "*zsh:lispm-desktop-test*")))
      (unwind-protect
          (progn
            (dolist (buffer (list named tagged shell))
              (with-current-buffer buffer (setq major-mode 'lispm-desktop-term-mode)))
            (with-current-buffer tagged (setq lispm-agents-buffer-agent 'codex))
            (should (eq (lispm-agents-of-buffer named) 'codex))
            (should (eq (lispm-agents-of-buffer tagged) 'codex))
            (should-not (lispm-agents-buffer-p shell))
            (lispm-agents-undefine 'codex)
            (should-not (lispm-agents-buffer-p named)))
        (mapc #'kill-buffer (list named tagged shell))))))

(cl-defstruct (lispm-desktop-test--server (:constructor lispm-desktop-test--server-make))
  "A server bound to a terminal in a test; STOPPED once it was stopped."
  stopped)

(cl-defmethod lispm-agents-context-stop ((server lispm-desktop-test--server))
  "Note that SERVER was stopped."
  (setf (lispm-desktop-test--server-stopped server) t))

(ert-deftest lispm-desktop-test-undefined-agent-stops-its-servers ()
  "Undefining an agent stops the servers of its terminals then, while its
code is loaded, and leaves the terminals and other agents' servers be;
the match data a caller holds survives telling terminals apart."
  (lispm-desktop-test--with-agents
      '((codex :name "Codex" :program "emacs") (claude :name "Claude Code" :program "emacs"))
    (let ((codex (get-buffer-create "*codex:lispm-desktop-test*"))
          (claude (get-buffer-create "*claude:lispm-desktop-test*"))
          (codex-server (lispm-desktop-test--server-make))
          (claude-server (lispm-desktop-test--server-make)))
      (unwind-protect
          (progn
            (with-current-buffer codex (setq lispm-agents-buffer-agent 'codex))
            (with-current-buffer claude (setq lispm-agents-buffer-agent 'claude))
            (lispm-agents-context-bind codex-server codex)
            (lispm-agents-context-bind claude-server claude)
            (with-temp-buffer
              (setq major-mode 'lispm-desktop-term-mode)
              (rename-buffer "*claude:lispm-desktop-test-2*")
              (string-match "\\(test\\)" "a test")
              (lispm-agents-buffer-p (current-buffer))
              (should (equal (match-beginning 1) 2)))
            (lispm-agents-undefine 'codex)
            (should (lispm-desktop-test--server-stopped codex-server))
            (should-not (lispm-desktop-test--server-stopped claude-server))
            (should (buffer-live-p codex)))
        (lispm-agents-context-release-all)
        (mapc #'kill-buffer (list codex claude))))))

(provide 'lispm-desktop-test-terminal-startup)
;;; lispm-desktop-test-terminal-startup.el ends here
