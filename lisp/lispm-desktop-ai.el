;;; lispm-desktop-ai.el --- The editor's agents, on the desktop  -*- lexical-binding: t; -*-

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

;; The editor's agents are LispM Agent's (lispm-agents.el): Claude Code
;; and Codex, which come with it, LispM's own (lispm-desktop-lispm.el)
;; and those the App Store adds, as Hermes.  They know no interface but
;; Emacs's; this module draws them into the desktop's:
;;
;; - they run in the desktop's terminals (lispm-desktop-term.el), Eat's
;;   while its module is not built;
;; - a session shows in its project's workspace, alone in a new one;
;; - a file an agent opens, or a change it proposes, shows in the main
;;   area's file column;
;; - their windows wear the agent's mark and the session's title;
;; - deleting a session asks with an alert;
;; - C-c a holds their commands, with n for the next terminal waiting
;;   for you.
;;
;; The names these had in the desktop, before they moved to LispM Agent,
;; stay as obsolete aliases, for extensions written with them.

;;; Code:

(require 'cl-lib)
(require 'lispm-agents)
(require 'lispm-agents-actions nil t)
(require 'lispm-agents-mcp)
(require 'lispm-agents-ide)
(require 'lispm-agents-claude)
(require 'lispm-agents-codex)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)

(declare-function lispm-desktop-terminal-make "lispm-desktop-term" (name program &rest args))
(declare-function lispm-desktop-terminal-live-p "lispm-desktop-term" (buffer))
(declare-function lispm-desktop-terminal-paste "lispm-desktop-term" (buffer text))
(declare-function lispm-desktop-terminal-send "lispm-desktop-term" (buffer text))
(declare-function lispm-desktop-term-waiting-buffers "lispm-desktop-term" ())
(declare-function lispm-desktop-platinum-main-window "lispm-desktop-platinum-titlebar" (&optional frame))
(declare-function lispm-desktop-apps-frontmost "lispm-desktop-apps" ())
(declare-function lispm-desktop-editor-frame "lispm-desktop-editor" ())
(declare-function lispm-agents-splash-buffer-p "lispm-agents-terminals" (&optional buffer))
(declare-function lispm-agents--splash-buffer-p "lispm-agents" (&optional buffer))
(declare-function lispm-desktop-sidebar-show-in-main "lispm-desktop-sidebar" (buffer))
(declare-function lispm-desktop-sidebar-current-view "lispm-desktop-sidebar" ())
(declare-function lispm-desktop-sidebar--list-buffer "lispm-desktop-sidebar" (view))
(declare-function lispm-desktop-sidebar-select "lispm-desktop-sidebar" (view))
(declare-function lispm-desktop-workspace-enter "lispm-desktop-interface" (name &optional directory))
(declare-function lispm-desktop-workspace-show-alone "lispm-desktop-interface" (buffer))
(declare-function lispm-desktop-main-area-display-file "lispm-desktop-interface" (buffer alist))
(declare-function lispm-agents-actions-mode "lispm-agents-actions" (&optional arg))
(declare-function lispm-ui-alert "lispm-ui-ask" (icon message buttons &optional detail))
(declare-function lispm-terminal-p "lispm-terminal" (&optional frame))
(defvar tabspaces-default-tab)
(defvar lispm-desktop-term-exit-functions)

(defconst lispm-desktop-agent-icon-directory
  (expand-file-name "icons" lispm-desktop-directory)
  "Directory of the desktop's image icons of agents.")

(defun lispm-desktop-agent--workspace-name (directory)
  "Return the workspace owning sessions run in DIRECTORY.
Sessions belong to their project root, so worktrees and subdirectories share
the repository's workspace; project-less chats share the default workspace."
  (let ((root (lispm-agents-project-root directory)))
    (if (eq root 'chats)
        (cons tabspaces-default-tab nil)
      (cons (file-name-nondirectory root) root))))

(defun lispm-desktop-agent--show (buffer)
  "Show agent BUFFER in Focus's listener or its desktop workspace.
Focus owns its frame layout; switching desktop workspaces there would
replace its Sessions pane before the Agent display action can run."
  (if (and (fboundp 'lispm-terminal-p) (lispm-terminal-p))
      (pop-to-buffer-same-window buffer)
    (lispm-desktop-agent--show-in-workspace buffer)))

(defun lispm-desktop-agent--show-work (buffer)
  "Show work view BUFFER in the host's existing session area.
Focus keeps its listener; other desktop frames keep their session column."
  (if (and (fboundp 'lispm-terminal-p) (lispm-terminal-p))
      (pop-to-buffer-same-window buffer)
    (lispm-desktop-sidebar-show-in-main buffer)))

(defun lispm-desktop-agent--show-in-workspace (buffer)
  "Show agent BUFFER in its project's workspace and select it.
In a workspace just created for it, BUFFER is shown alone; otherwise it is
placed as `lispm-desktop-sidebar-show-in-main' places terminals.  This is
the workspace branch of `lispm-agents-show-function'.  An open Agents
sidebar stays open when the session belongs to another workspace."
  (let* ((sidebar (and (eq (lispm-desktop-sidebar-current-view) 'agents)
                       (get-buffer-window (lispm-desktop-sidebar--list-buffer 'agents)
                                          (selected-frame))))
         (point (and sidebar (window-point sidebar)))
         (start (and sidebar (window-start sidebar)))
         (width (and sidebar (window-total-width sidebar))))
    (prog1
        (pcase-let ((`(,name . ,root) (lispm-desktop-agent--workspace-name
                                     (buffer-local-value 'default-directory buffer))))
          (if (lispm-desktop-workspace-enter name root)
              (lispm-desktop-workspace-show-alone buffer)
            (lispm-desktop-sidebar-show-in-main buffer)))
      ;; A workspace restores its own windows, which may have no sidebar.
      ;; Select only when missing: selecting an already open view hides it.
      (when (and sidebar (not (eq (lispm-desktop-sidebar-current-view) 'agents)))
        (save-selected-window
          (lispm-desktop-sidebar-select 'agents)
          (when-let* ((window (get-buffer-window (lispm-desktop-sidebar--list-buffer 'agents)
                                                (selected-frame))))
            (with-current-buffer (window-buffer window)
              ;; The session-changed hook redraws from the buffer's point.
              (goto-char (min point (point-max)))
              (set-window-point window (point))
              (set-window-start window (min start (point-max)) t))
            ;; Sidebar windows preserve their width; restore the user's size
            ;; while still respecting the destination frame's minimum sizes.
            (let ((delta (window-resizable window (- width (window-total-width window))
                                           t 'preserved)))
              (unless (zerop delta) (window-resize window delta t 'preserved)))))))))

(defun lispm-desktop-agent-next-waiting ()
  "Show the next terminal, or agent of LispM's, waiting for you.
Those blocked on an answer come first, then those that failed, then the
programs that finished, as they report themselves, see
`lispm-desktop-term-waiting-buffers' and `lispm-agents-waiting-buffers';
repeating the command goes on to the next one."
  (interactive)
  (let* ((all (delete-dups (append (lispm-agents-waiting-buffers)
                                   (lispm-desktop-term-waiting-buffers))))
         (waiting (seq-mapcat (lambda (state)
                                (seq-filter (lambda (buffer)
                                              (eq (plist-get (lispm-agents-buffer-status buffer) :state)
                                                  state))
                                            all))
                              '(blocked error done)))
         (next (or (cadr (memq (current-buffer) waiting)) (car waiting))))
    (unless next
      (user-error (lispm-desktop-tr "No terminal is waiting for you")))
    (if (lispm-agents-buffer-p next)
        (lispm-agents-show next)
      (lispm-desktop-sidebar-show-in-main next))))

(defun lispm-desktop-agent--confirm (question detail action)
  "Ask QUESTION, with DETAIL, in a stop alert offering ACTION or Cancel.
This is `lispm-agents-confirm-function' on the desktop."
  (eq 'go (lispm-ui-alert
           'stop question
           `((,(lispm-desktop-tr "Cancel") cancel cancel) (,action go default))
           detail)))

(defun lispm-desktop-agent--buffer-icon (buffer)
  "Return the mark of the agent whose session BUFFER holds, or nil.
This is one of `lispm-desktop-platinum-buffer-icon-functions'."
  (when (lispm-agents-buffer-p buffer)
    (lispm-agents-icon (lispm-agents-of-buffer buffer))))

(defvar lispm-agents-terminal-send-function)
(defvar lispm-agents-work-display-function)
(defvar lispm-agents-region-action-prepare-function nil)
(defvar lispm-agents-region-action-display-function nil)
(defvar lispm-agents-default-directory-function nil)
(defvar lispm-desktop-conversation-modes)
(defvar lispm-agents-actions-mode)
(defvar unload-function-defs-list)
(declare-function internal-delete-indirect-variable "eval.c" (symbol))

(defun lispm-desktop-agent--splash-buffer-p (&optional buffer)
  "Return non-nil when BUFFER is a splash, welcome, or sidebar list buffer."
  (cond
   ((fboundp 'lispm-agents-splash-buffer-p)
    (lispm-agents-splash-buffer-p buffer))
   ((fboundp 'lispm-agents--splash-buffer-p)
    (lispm-agents--splash-buffer-p buffer))
   (t
    (with-current-buffer (or buffer (current-buffer))
      (and (not buffer-file-name)
           (or (member (buffer-name) '("*Welcome to LispM*" "*LispM*" " *Desktop*"
                                       "*Agents*" "*AI History*" "*Tasks*" "*scratch*"))
               (derived-mode-p 'lispm-welcome-mode 'lispm-desktop-surface-mode
                               'lispm-agents-roster-mode)))))))

(defun lispm-desktop-agent--default-directory ()
  "Return the default directory for a new session on the desktop."
  (let* ((selected (selected-window))
         (main (lispm-desktop-platinum-main-window))
         (window (if (with-selected-window selected
                       (or (and (bound-and-true-p lispm-agents-work-directory)
                                (stringp lispm-agents-work-directory))
                           (and (bound-and-true-p lispm-finder--directory)
                                (stringp lispm-finder--directory))))
                     selected
                   main)))
    (with-selected-window window
      (cond
       ((and (lispm-desktop-agent--splash-buffer-p)
             (bound-and-true-p lispm-finder--had-focus)
             (get-buffer " *Finder*")
             (with-current-buffer " *Finder*"
               (and (bound-and-true-p lispm-finder--directory)
                    (stringp lispm-finder--directory)
                    (file-directory-p lispm-finder--directory))))
        (with-current-buffer " *Finder*"
          (file-name-as-directory (expand-file-name lispm-finder--directory))))
       ((and (lispm-desktop-agent--splash-buffer-p)
             (fboundp 'lispm-desktop-apps-frontmost)
             (eq (lispm-desktop-apps-frontmost) 'editor)
             (fboundp 'lispm-desktop-editor-frame)
             (let ((editor-win (lispm-desktop-platinum-main-window (lispm-desktop-editor-frame))))
               (and (window-live-p editor-win)
                    (not (eq editor-win window))
                    (not (lispm-desktop-agent--splash-buffer-p (window-buffer editor-win)))
                    editor-win)))
        (with-selected-window (lispm-desktop-platinum-main-window (lispm-desktop-editor-frame))
          (lispm-agents-project-directory)))
       (t
        (lispm-agents-project-directory))))))

(defun lispm-desktop-agent--prepare-region-action (_source-buffer)
  "Switch from Files or Shells into the Agents sidebar before a region action."
  (unless (and (fboundp 'lispm-terminal-p) (lispm-terminal-p))
    (when (memq (lispm-desktop-sidebar-current-view) '(files shells))
      (lispm-desktop-sidebar-select 'agents))))

(defun lispm-desktop-agent--display-region-action (agent-buffer source-buffer position)
  "Show AGENT-BUFFER in the session column and keep SOURCE-BUFFER at POSITION."
  (if (and (fboundp 'lispm-terminal-p) (lispm-terminal-p))
      (pop-to-buffer-same-window agent-buffer)
    (lispm-agents-show agent-buffer)
    (when (and (buffer-live-p source-buffer)
               (not (eq source-buffer agent-buffer)))
      (save-selected-window
        (let ((win (lispm-desktop-main-area-display-file source-buffer nil)))
          (when (and (window-live-p win) (integer-or-marker-p position))
            (set-window-point win
                              (with-current-buffer source-buffer
                                (max (point-min)
                                     (min (point-max) position))))))))))

(defconst lispm-desktop-ai--callbacks
  '((lispm-agents-terminal-make-function . lispm-desktop-terminal-make)
    (lispm-agents-terminal-live-p-function . lispm-desktop-terminal-live-p)
    (lispm-agents-terminal-paste-function . lispm-desktop-terminal-paste)
    (lispm-agents-terminal-send-function . lispm-desktop-terminal-send)
    (lispm-agents-show-function . lispm-desktop-agent--show)
    (lispm-agents-work-display-function . lispm-desktop-agent--show-work)
    (lispm-agents-region-action-prepare-function . lispm-desktop-agent--prepare-region-action)
    (lispm-agents-region-action-display-function . lispm-desktop-agent--display-region-action)
    (lispm-agents-main-window-function . lispm-desktop-platinum-main-window)
    (lispm-agents-default-directory-function . lispm-desktop-agent--default-directory)
    (lispm-agents-confirm-function . lispm-desktop-agent--confirm)
    (lispm-agents-context-display-action lispm-desktop-main-area-display-file))
  "Agent interface values owned by the desktop while attached.")

(defvar lispm-desktop-ai--attached nil
  "Non-nil while the desktop owns its Agent interface bindings.")

(defvar lispm-desktop-ai--presented nil
  "Non-nil while the desktop owns Agent window labels and global keys.")

(defvar lispm-desktop-ai--release-functions nil
  "Functions releasing the current attachment's bindings, newest first.")

(defun lispm-desktop-ai--bind (variable value)
  "Bind VARIABLE's default to VALUE until the desktop detaches.
Restore its previous default only while VALUE is still installed.
Buffer-local host overrides remain untouched."
  (let ((bound (default-boundp variable))
        (previous (and (default-boundp variable) (default-value variable))))
    (push (lambda ()
            (when (and (default-boundp variable) (eq (default-value variable) value))
              (if bound (set-default variable previous)
                (with-temp-buffer (makunbound variable)))))
          lispm-desktop-ai--release-functions)
    (set-default variable value)))

(defun lispm-desktop-ai--include (variable value)
  "Include VALUE in VARIABLE's default list until the desktop detaches.
Pre-existing entries, later additions and buffer-local lists remain untouched."
  (unless (and (default-boundp variable) (member value (default-value variable)))
    (let ((bound (default-boundp variable)))
      (push (lambda ()
              (when (default-boundp variable)
                (set-default variable (remove value (default-value variable)))
                (when (and (not bound) (null (default-value variable)))
                  (with-temp-buffer (makunbound variable)))))
            lispm-desktop-ai--release-functions)
      (set-default variable (cons value (and bound (default-value variable)))))))

(defun lispm-desktop-ai--add-hook (hook function)
  "Add FUNCTION to HOOK until the desktop detaches, if not present.
Keep existing hook depths and entries owned by another host."
  (unless (and (default-boundp hook) (member function (default-value hook)))
    (let ((bound (default-boundp hook)))
      (push (lambda ()
              ;; Hook APIs infer LOCAL when the current buffer has a local
              ;; hook without t, even when their LOCAL argument is nil.
              (with-temp-buffer (remove-hook hook function))
              (when (and (not bound) (null (default-value hook)))
                (with-temp-buffer (makunbound hook))))
            lispm-desktop-ai--release-functions)
      (with-temp-buffer (add-hook hook function)))))

(defun lispm-desktop-ai--bind-key (map key command)
  "Bind KEY in MAP to COMMAND until the desktop detaches.
Restore the previous binding unless another host has replaced COMMAND."
  (let ((previous (keymap-lookup map key)))
    (keymap-set map key command)
    (push (lambda ()
            (when (eq (keymap-lookup map key) command)
              (keymap-set map key previous)))
          lispm-desktop-ai--release-functions)))

(defun lispm-desktop-ai-uninstall ()
  "Detach the desktop's Agent interface, preserving later host changes.
Only bindings and list entries installed by this attachment are released."
  (let ((releases lispm-desktop-ai--release-functions)
        first-error)
    (setq lispm-desktop-ai--attached nil
          lispm-desktop-ai--presented nil
          lispm-desktop-ai--release-functions nil)
    (dolist (release releases)
      (condition-case err (funcall release)
        (error (unless first-error (setq first-error err)))))
    (when first-error (signal (car first-error) (cdr first-error)))))

(defun lispm-desktop-ai-install ()
  "Attach the desktop's Agent interface once, with its terminal ready.
Loading this library alone does not change the Agent host bindings."
  (unless lispm-desktop-ai--attached
    (require 'lispm-desktop-term)
    (require 'lispm-desktop-interface)
    (require 'lispm-desktop-sidebar)
    (let (complete)
      (unwind-protect
          (progn
            (pcase-dolist (`(,variable . ,value) lispm-desktop-ai--callbacks)
              (lispm-desktop-ai--bind variable value))
            (dolist (mode lispm-desktop-terminal-major-modes)
              (lispm-desktop-ai--include 'lispm-agents-terminal-modes mode))
            (dolist (mode '(lispm-agents-work-mode lispm-office-mode))
              (lispm-desktop-ai--include 'lispm-desktop-conversation-modes mode))
            (lispm-desktop-ai--add-hook 'lispm-desktop-term-exit-functions
                                        #'lispm-agents-context-terminal-exited)
            (lispm-desktop-ai--bind-key (default-value 'lispm-agents-map)
                                        "n" #'lispm-desktop-agent-next-waiting)
            (setq lispm-desktop-ai--attached t complete t))
        (unless complete (lispm-desktop-ai-uninstall))))))

(defun lispm-desktop-ai-unload-function ()
  "Release the Agent interface before this library is unloaded."
  (lispm-desktop-ai-uninstall)
  ;; Standard unloading visits variable aliases as variables: it kills the
  ;; Agent target's buffer-local values before unlinking the alias.  Emacs 30
  ;; also unbinds the target default and has no safe unlink primitive, so its
  ;; obsolete compatibility aliases must remain after this library unloads.
  (when (boundp 'unload-function-defs-list)
    (setq unload-function-defs-list
          (seq-remove
           (lambda (definition)
             (when (and (symbolp definition)
                        (not (eq definition (indirect-variable definition))))
               (when (fboundp 'internal-delete-indirect-variable)
                 (internal-delete-indirect-variable definition))
               t))
           unload-function-defs-list)))
  nil)

(defun lispm-desktop-setup-ai ()
  "Attach Agent window labels and global commands to the desktop.
Focus uses `lispm-desktop-ai-install' without these presentation bindings."
  (lispm-desktop-ai-install)
  (unless lispm-desktop-ai--presented
    (let (complete)
      (unwind-protect
          (progn
            (lispm-desktop-ai--add-hook 'lispm-desktop-platinum-buffer-icon-functions
                                        #'lispm-desktop-agent--buffer-icon)
            (lispm-desktop-ai--add-hook 'lispm-desktop-platinum-buffer-title-functions
                                        #'lispm-agents-buffer-label)
            (lispm-desktop-ai--bind-key (current-global-map) "C-c a"
                                        (default-value 'lispm-agents-map))
            (when (and (fboundp 'lispm-agents-actions-mode)
                       (not (bound-and-true-p lispm-agents-actions-mode)))
              (push (lambda ()
                      (when (bound-and-true-p lispm-agents-actions-mode)
                        (lispm-agents-actions-mode -1)))
                    lispm-desktop-ai--release-functions)
              (lispm-agents-actions-mode 1))
            (setq lispm-desktop-ai--presented t complete t))
        (unless complete (lispm-desktop-ai-uninstall))))))

;;;; Names of old

(defconst lispm-desktop-ai--moved
  '(("lispm-desktop-agent-context-" "lispm-agents-context-" arguments bind
     content display environment error handle parse path record-selection
     release release-all result selection selection-functions server stop tools
     visible-p)
    ("lispm-desktop-agent-mcp-" "lispm-agents-mcp-" start tools)
    ("lispm-desktop-agent-ide-" "lispm-agents-ide-" accept-diff connection
     diff-mode diff-mode-map diffs directory lock-directory p port reject-diff
     server start token tools)
    ("lispm-desktop-agent-claude-" "lispm-agents-claude-" icon new
     projects-directory sessions)
    ("lispm-desktop-agent-codex-" "lispm-agents-codex-" chats-directory
     index-file mcp-p new sessions sessions-directory token-variable)
    ("lispm-desktop-local-http-" "lispm-local-http-" headers max-request serve)
    ("lispm-desktop-websocket-" "lispm-websocket-" close guid max-message send
     serve)
    ("lispm-desktop-agents-" "lispm-agents-" changed-hook)
    ("lispm-desktop-setup-" "lispm-agents-setup-" claude codex)
    ("lispm-desktop-agent-" "lispm-agents-" add-key-map add-session-reader age
     append-json-line archived-p available available-p buffer-agent
     buffer-label buffer-launched buffer-p buffer-session-id buffer-title
     cached-session claim-sessions claim-slack content-text default-directory
     define delete-session emacs-buffer-agent file-sessions file-time
     fresh-name group-by-directory human-text-p icon image-icon
     independent-environment key-maps label-faces location-label map name new
     of-buffer project-directory props read-json-region read-transcript
     refresh-buffer-titles remove-session-reader rename-session
     reread-sessions-hook resume-session running-buffers running-ids running-p
     send-region session-act session-buffer session-copy-id session-embark-map
     session-marker-regexp session-open-directory session-open-transcript
     session-resume sessions sessions-arrived sessions-arrived-hook
     sessions-changed-hook sessions-list sessions-snapshot show state-file
     terminal-agent title-width toggle-archive-session transcript-head-bytes
     transcript-tail-bytes undefine uuid))
  "Names LispM Agent gave what moved there, as (FROM TO NAME...) entries.
FROM and TO are prefixes, NAME the rest.  Each FROM NAME stays,
obsolete, for TO NAME.")

(cl-defstruct (lispm-desktop-agent-mcp (:include lispm-agents-mcp) (:constructor nil))
  "Obsolete: `lispm-agents-mcp', for agents that include it by its old name.")

(define-obsolete-variable-alias 'lispm-desktop-agents 'lispm-agents-defined "0.9.0")
(pcase-dolist (`(,from ,to . ,names) lispm-desktop-ai--moved)
  (dolist (name names)
    (let ((old (intern (concat from (symbol-name name))))
          (new (intern (concat to (symbol-name name)))))
      (when (fboundp new)
        (define-obsolete-function-alias old new "0.9.0"))
      (when (boundp new)
        (define-obsolete-variable-alias old new "0.9.0"))
      (when (facep new)
        (put old 'face-alias new)
        (put old 'obsolete-face "0.9.0")))))

(provide 'lispm-desktop-ai)
;; The files that moved, required by their old names.
(provide 'lispm-desktop-agent-context)
(provide 'lispm-desktop-agent-mcp)
(provide 'lispm-desktop-agent-ide)
(provide 'lispm-desktop-agent-claude)
(provide 'lispm-desktop-agent-codex)
(provide 'lispm-desktop-local-http)
(provide 'lispm-desktop-websocket)
;;; lispm-desktop-ai.el ends here
