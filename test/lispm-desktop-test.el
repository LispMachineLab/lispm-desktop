;;; lispm-desktop-test.el --- Tests for lispm-desktop  -*- lexical-binding: t; -*-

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

;; Run with `make test'.  They need none of the packages lispm-desktop
;; installs: setup functions are not called, only what they decide with.

;;; Code:

(require 'ert)
(require 'lispm-desktop-deps)
;; Direct batch invocations (including Windows) may only have the UI root.
(unless (locate-library "lispm-kit-i18n-check")
  (lispm-desktop-deps-ensure 'lispm-ui))
(require 'lispm-kit-i18n-check)
;; lispm-agent is on the load path, used as it is: what its package
;; requires is for LispM's own agents, which no test runs.
(cl-letf (((symbol-function 'lispm-desktop-deps--requirements) #'ignore))
  (require 'lispm-desktop))

;; The words as the code writes them, whatever the computer's language.
(defvar lispm-language)
(setq lispm-desktop-language 'en
      lispm-language 'en)

(defun lispm-desktop-test--source-files (&optional directory pattern)
  "Return files under DIRECTORY matching PATTERN, including subdirectories.
DIRECTORY is relative to the desktop root and defaults to lisp/.
PATTERN is a file name regexp and defaults to all Lisp sources."
  (directory-files-recursively
   (expand-file-name (or directory "lisp") lispm-desktop-directory)
   (or pattern "\\.el\\'")))

;; Preserve the order in which helpers, macros and tests are defined.
(let ((directory (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (file '("agents/lispm-desktop-test-terminal-startup.el"
                  "startup/lispm-desktop-test-assistant.el"
                  "startup/lispm-desktop-test-guide.el"
                  "system/lispm-desktop-test-console-themes.el"
                  "system/lispm-desktop-test-dependencies.el"
                  "system/lispm-desktop-test-ui-migration.el"
                  "system/lispm-desktop-test-kernel.el"
                  "platinum/lispm-desktop-test-title-bar.el"
                  "surface/lispm-desktop-test-icons-and-drag.el"
                  "surface/lispm-desktop-test-render-replay.el"
                  "surface/lispm-desktop-test-render-transaction.el"
                  "surface/lispm-desktop-test-trash-finder-sidebar.el"
                  "surface/lispm-desktop-test-finder-drag.el"
                  "workspace/lispm-desktop-test-menus-and-buffers.el"
                  "platinum/lispm-desktop-test-window-controls.el"
                  "platinum/lispm-desktop-test-scrolling-and-watch.el"
                  "workspace/lispm-desktop-test-modals-bar-columns.el"
                  "applications/lispm-desktop-test-browser.el"
                  "settings/lispm-desktop-test-preferences-and-agents.el"
                  "settings/lispm-desktop-test-models-security-panels.el"
                  "workspace/lispm-desktop-test-coherence-and-standalone.el"
                  "workspace/lispm-desktop-test-display-and-frames.el"
                  "terminal/lispm-desktop-test-input-and-display.el"
                  "agents/lispm-desktop-test-project-and-status.el"
                  "agents/lispm-desktop-test-session-list.el"
                  "agents/lispm-desktop-test-session-resume.el"
                  "terminal/lispm-desktop-test-module-and-wheel.el"
                  "workspace/lispm-desktop-test-control-strip.el"
                  "applications/lispm-desktop-test-window-management.el"
                  "store/lispm-desktop-test-catalog.el"
                  "store/lispm-desktop-test-skills.el"
                  "system/lispm-desktop-test-desktop-skills.el"
                  "system/lispm-desktop-test-screenshot.el"
                  "system/lispm-desktop-test-screenshot-targets.el"
                  "system/lispm-desktop-test-screenshot-attachments.el"
                  "store/lispm-desktop-test-extensions-and-uninstall.el"
                  "store/lispm-desktop-test-background-install.el"
                  "store/lispm-desktop-test-categories-and-navigation.el"
                  "applications/lispm-desktop-test-markdown.el"
                  "system/lispm-desktop-test-software-update.el"
                  "system/lispm-desktop-test-emacs-runtime.el"
                  "applications/lispm-desktop-test-interface-and-yeetube.el"
                  "applications/lispm-desktop-test-stickies-and-chat.el"
                  "applications/lispm-desktop-test-requirements.el"
                  "applications/lispm-desktop-test-installers-and-players.el"
                  "startup/lispm-desktop-test-proxy-and-startup.el"
                  "startup/lispm-desktop-test-start-as-and-focus.el"
                  "looks/lispm-desktop-test-themes-and-families.el"
                  "looks/lispm-desktop-test-text-terminals.el"
                  "applications/lispm-desktop-test-forms-and-characters.el"
                  "system/lispm-desktop-test-language-and-tty-security.el"
                  "looks/lispm-desktop-test-window-chrome.el"
                  "looks/lispm-desktop-test-press-release.el"
                  "looks/lispm-desktop-test-welcome-and-genera.el"
                  "workspace/lispm-desktop-test-keyboard-and-sidebar.el"
                  "system/lispm-desktop-test-safety-and-kernel.el"
                  "system/lispm-desktop-test-performance-and-lifecycle.el"))
    (load (expand-file-name file directory) nil t t)))

(provide 'lispm-desktop-test)
;;; lispm-desktop-test.el ends here
