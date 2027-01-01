;;; lispm-desktop-settings.el --- Control Panels, as Mac OS 9's  -*- lexical-binding: t; -*-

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

;; The Control Panels folder, opened from the desktop's Control Panels
;; icon, is a Finder window holding a control panel for each category of
;; settings; the λ menu's Control Panels lists them too.  Each control
;; panel is an application of its own, as Mac OS 9's were, an alias of it
;; can stand on the desktop, and it opens in a window floating over the
;; desktop, titled with its name, its tabs choosing among its panels as
;; the Appearance control panel's did.  Few tabs to a window keep each
;; name whole in a language with long ones.
;;
;;   Appearance
;;     Appearance  the colour theme
;;     Desktop     the desktop's colour, its picture and how it covers it,
;;                 and Arrange Icons
;;   General
;;     Language    the language LispM speaks, see lispm-desktop-i18n.el
;;     Keyboard    Vim or Emacs keys
;;     Startup     whether the computer opens LispM at login, and the
;;                 startup items LispM opens once started, see
;;                 lispm-desktop-startup.el
;;   Internet
;;     Internet    the browser's home page and search address, its history
;;                 and its bookmarks
;;     Network     the proxy every connection LispM makes goes through, see
;;                 lispm-desktop-proxy.el
;;   Agents, shown once LispM Agent is loaded
;;     LispM       LispM Agent's own settings: the model its agents use,
;;                 what they may do unasked, how their conversations are
;;                 summed up and remembered, their roles and skills, see
;;                 LispM Agent's lispm-settings.el
;;     Sandbox     how strictly agents' shell commands and MCP servers are
;;                 confined, the rules of the Custom level, and the domains
;;                 they may reach, see LispM Agent's lispm-sandbox.el
;;   Security
;;     Security    LispM's password: changing it, locking the keys it opens,
;;                 and whether the Desktop's start asks for it, see
;;                 lispm-auth
;;   System
;;     Kernel      whether LispM Kernel, lispm-kernel, runs LispM's
;;                 background work, and how it stands, see
;;                 lispm-desktop-kernel.el; and the Emacs LispM.app runs
;;                 on, see lispm-desktop-emacs.el
;;     Software Update  Update Now, and how LispM checks for updates and
;;                 installs them by itself, see lispm-desktop-update.el;
;;                 whether the App Store's applications update by
;;                 themselves, and which can be
;;   Apps
;;     Apps        installed applications and extensions, their versions
;;                 and sources, opening and uninstalling them, see
;;                 lispm-desktop-app-manager.el
;;     Updates     whether the App Store's applications update by
;;                 themselves, and which can be updated, see
;;                 lispm-desktop-app-manager.el
;;
;; Each choice takes effect at once where it can, and is saved for the next
;; start with Customize, as the menus' choices are; personal.el can still
;; set any of them.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-form)
(require 'lispm-ui-window)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-update)
(require 'lispm-desktop-emacs)
(require 'lispm-desktop-kernel)
(require 'lispm-desktop-store)
(require 'lispm-desktop-app-manager)
(require 'lispm-desktop-proxy)
(require 'lispm-desktop-startup)
(require 'lispm-desktop-loading)
(require 'lispm-desktop-i18n)

(defvar lispm-desktop-color)
(defvar lispm-desktop-picture)
(defvar lispm-desktop-picture-position)
(defvar lispm-desktop-icon-places)
(defvar lispm-browser-home-url)
(defvar lispm-browser-search-url)
(defvar lispm-browser-history-size)
(declare-function lispm-desktop-choose-picture "lispm-desktop-surface" (file))
(declare-function lispm-desktop-remove-picture "lispm-desktop-surface" ())
(declare-function lispm-desktop-arrange-icons "lispm-desktop-surface" ())
(declare-function lispm-desktop--color "lispm-desktop-surface" ())
(declare-function lispm-desktop--hex-color "lispm-desktop-surface" (color))
(declare-function lispm-browser-history "lispm-browser-places" ())
(declare-function lispm-browser-clear-history "lispm-browser-places" ())
(declare-function lispm-browser-bookmarks "lispm-browser-places" ())
(declare-function lispm-desktop-browser-edit-bookmarks "lispm-desktop-browser-places" ())
(declare-function lispm-browser-available-p "lispm-browser" ())
(declare-function lispm-browser-proxy-followed-p "lispm-browser-proxy" ())
(defvar lispm-sandbox-level)
(defvar lispm-sandbox-levels)
(defvar lispm-sandbox-allowed-domains)
(defvar lispm-sandbox-srt-program)
(defvar lispm-sandbox-srt-version)
(defvar lispm-sandbox-custom)
(declare-function lispm-sandbox-set-level "lispm-sandbox" (level &optional save))
(declare-function lispm-sandbox-level-name "lispm-sandbox" (level))
(declare-function lispm-sandbox-level-description "lispm-sandbox" (&optional level))
(declare-function lispm-sandbox-rules "lispm-sandbox" (&optional level))
(declare-function lispm-sandbox-settings "lispm-sandbox" (&optional level extra))
(defvar lispm-services)
(declare-function lispm-service-name "lispm-services" (id))
(declare-function lispm-service-description "lispm-services" (id))
(declare-function lispm-service-level "lispm-services" (id))
(declare-function lispm-service-managed-p "lispm-services" (id))
(declare-function lispm-service-set-level "lispm-services" (id level &optional save))
(declare-function lispm-sandbox-customize "lispm-sandbox" (&optional from))
(declare-function lispm-sandbox-srt-status "lispm-sandbox" ())
(declare-function lispm-sandbox-install "lispm-sandbox" ())
(defvar lispm-efforts)
(defvar lispm-permission-classes)
(defvar lispm-permission-actions)
(defvar lispm-auto-approve-all)
(defvar lispm-compact-sizes)
(defvar lispm-compact-threshold)
(defvar lispm-compact-save-memory)
(defvar lispm-git)
(defvar lispm-prolog-enabled)
(defvar lispm-settings-variables)
(defvar lispm-default-role)
(defvar lispm-backends)
(defvar lispm-compact-idle)
(defvar lispm-memory-sizes)
(defvar lispm-memory-max-entries)
(defvar lispm-memory-model)
(defvar lispm-episodes)
(defvar lispm-skill-directories)
(defvar lispm-mcp-servers)
(defvar lispm-mcp-autostart)
(defvar lispm-security-guard)
(defvar lispm-security-toxic-flows)
(declare-function lispm-security-guard-active-p "lispm-security-guard" ())
(declare-function lispm-desktop-lispm-security "lispm-desktop-lispm" ())
(declare-function lispm-security "lispm-security" ())
(declare-function lispm-model-status "lispm-settings" ())
(declare-function lispm-model-choices "lispm-settings" ())
(declare-function lispm-set-model "lispm-settings" (backend model &optional save))
(declare-function lispm-set-effort "lispm-settings" (effort &optional save))
(declare-function lispm-set-auto-approve-all "lispm-settings" (flag &optional save))
(declare-function lispm-effort-name "lispm-settings" (effort))
(declare-function lispm-backend-actions "lispm-settings" ())
(declare-function lispm-backend-name "lispm-core" ())
(declare-function lispm-backend "lispm-core" (name))
(declare-function lispm-backend-get "lispm-settings" (name))
(declare-function lispm-backend-remove "lispm-settings" (name &optional save))
(declare-function lispm-backend-api-name "lispm-settings" (api))
(declare-function lispm-backend-form "lispm-backend-form" (&optional name))
(declare-function lispm-mcp-form "lispm-backend-form" (&optional name))
(declare-function lispm-skill-form "lispm-backend-form" ())
(declare-function lispm-model-setup-form "lispm-backend-form" ())
(defvar lispm-backend-form-show-function)
(declare-function lispm-skills "lispm-skills" (&optional agent))
(declare-function lispm-install-skill "lispm-skills" (source &optional noconfirm))
(declare-function lispm-create-skill "lispm-skills" (name description &optional instructions title no-open))
(declare-function lispm-delete-skill "lispm-skills" (name))
(declare-function lispm-trust-skill "lispm-skills" (file &optional distrust))
(declare-function lispm-skill-trusted-p "lispm-skills" (skill &optional text))
(declare-function lispm-skill-kind "lispm-settings" (skill))
(declare-function lispm-skill-tools "lispm-settings" (skill))
(declare-function lispm-skill-has-code-p "lispm-settings" (skill))
(declare-function lispm-mcp-start "lispm-mcp" (&optional server))
(declare-function lispm-mcp-stop "lispm-mcp" (&optional server))
(declare-function lispm-mcp-refresh "lispm-mcp" (&optional server))
(declare-function lispm-settings-mcp-get "lispm-settings" (name))
(declare-function lispm-settings-mcp-status "lispm-settings" (name))
(declare-function lispm-settings-mcp-remove "lispm-settings" (name &optional save))
(declare-function lispm-auth-app-requires-password-p "lispm-auth" (app))
(declare-function lispm-auth-set-app-requires-password "lispm-auth" (app required))
(declare-function lispm-auth-locked-p "lispm-auth" ())
(declare-function lispm-auth-store-exists-p "lispm-auth" ())
(declare-function lispm-auth-change-password "lispm-auth" (&optional new-password))
(declare-function lispm-auth-lock "lispm-auth" ())
(declare-function lispm-auth-set-auto-lock "lispm-auth" (minutes))
(declare-function lispm-auth-reset-store "lispm-auth" (&optional confirm))
(declare-function lispm-desktop-auth-change-password "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-lock "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-reset-store "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-status "lispm-desktop-auth" ())
(declare-function lispm-settings-set "lispm-settings" (variable value &optional save))
(declare-function lispm-permission-class-description "lispm-settings" (class))
(declare-function lispm-permission-action-name "lispm-settings" (action))
(declare-function lispm-default-permission "lispm-settings" (class))
(declare-function lispm-set-default-permission "lispm-settings" (class action &optional save))
(declare-function lispm-trusted-skill-files "lispm-settings" ())
(declare-function lispm-skill-name "lispm-skills" (file))
(declare-function lispm-default-role-choices "lispm-settings" ())
(declare-function lispm-set-compact-idle "lispm-settings" (on &optional save))
(declare-function lispm-memory-size "lispm-settings" ())
(declare-function lispm-memory-size-name "lispm-settings" (size))
(declare-function lispm-memory-size-note "lispm-settings" (size))
(declare-function lispm-set-memory-size "lispm-settings" (size &optional save))
(declare-function lispm-memory-model-choices "lispm-settings" ())
(declare-function lispm-set-memory-model "lispm-settings" (model &optional save))
(declare-function lispm-untrust-skill "lispm-settings" (file))
(declare-function lispm-compact-size "lispm-settings" ())
(declare-function lispm-compact-size-name "lispm-settings" (size))
(declare-function lispm-compact-size-note "lispm-settings" (size))
(declare-function lispm-set-compact-size "lispm-settings" (size &optional save))
(declare-function lispm-open-memory "lispm-settings" (file))
(declare-function lispm-set-default-role "lispm-settings" (role &optional save))
(declare-function lispm-skill-directory-builtin-p "lispm-settings" (directory))
(declare-function lispm-skill-directory-count "lispm-settings" (directory))
(declare-function lispm-add-skill-directory "lispm-settings" (directory &optional save))
(declare-function lispm-remove-skill-directory "lispm-settings" (directory &optional save))
(declare-function lispm-roles "lispm-core" ())
(declare-function lispm-role-name "lispm-core" (role))
(declare-function lispm-role-description "lispm-core" (role))

(defconst lispm-desktop-settings-panels
  `((themes ,(lispm-desktop-tr-noop "Appearance") lispm-desktop-settings--themes "appearance-32")
    (desktop ,(lispm-desktop-tr-noop "Desktop") lispm-desktop-settings--desktop "desktop-picture-32")
    (keyboard ,(lispm-desktop-tr-noop "Keyboard") lispm-desktop-settings--keyboard "keyboard-32")
    (language ,(lispm-desktop-tr-noop "Language") lispm-desktop-settings--language "language-32")
    (browser ,(lispm-desktop-tr-noop "Internet") lispm-desktop-settings--browser "globe-32"
             lispm-desktop-settings--browser-p)
    (network ,(lispm-desktop-tr-noop "Network") lispm-desktop-settings--network "network-32")
    (lispm ,(lispm-desktop-tr-noop "LispM") lispm-desktop-settings--lispm "lispm-32"
           lispm-desktop-settings--lispm-p)
    (skills ,(lispm-desktop-tr-noop "Skills") lispm-desktop-settings--skills "document-org-32"
            lispm-desktop-settings--skills-p)
    (mcp ,(lispm-desktop-tr-noop "MCP") lispm-desktop-settings--mcp "network-32"
         lispm-desktop-settings--mcp-p)
    (sandbox ,(lispm-desktop-tr-noop "Sandbox") lispm-desktop-settings--sandbox "sandbox-32"
             lispm-desktop-settings--sandbox-p)
    (security ,(lispm-desktop-tr-noop "Security") lispm-desktop-settings--security "security-32"
              lispm-desktop-settings--security-p)
    (startup ,(lispm-desktop-tr-noop "Startup") lispm-desktop-settings--startup "startup-32")
    (kernel ,(lispm-desktop-tr-noop "Kernel") lispm-desktop-settings--kernel "kernel-32")
    (update ,(lispm-desktop-tr-noop "Software Update") lispm-desktop-settings--update "software-update-32")
    (apps ,(lispm-desktop-tr-noop "Apps") lispm-desktop-app-manager-insert "applications-32")
    (app-updates ,(lispm-desktop-tr-noop "Updates") lispm-desktop-app-manager-insert-updates "software-update-32"))
  "The panels: (KEY LABEL INSERT ICON [VISIBLE]).
LABEL is in English, translated where shown, see
`lispm-desktop-settings-panel-label'.  INSERT fills the window with the
panel, ICON is its large icon, as the LispM bar finds it; VISIBLE, when
given, is a function deciding whether the panel shows.  Each is a tab of
a control panel, see `lispm-desktop-settings-categories'.")

(defconst lispm-desktop-settings-categories
  `((settings-appearance ,(lispm-desktop-tr-noop "Appearance") "appearance" "appearance-32"
                         (themes desktop))
    (settings-general ,(lispm-desktop-tr-noop "General") "keyboard" "language-32"
                      (language keyboard startup))
    (settings-internet ,(lispm-desktop-tr-noop "Internet") "globe" "network-32"
                       (browser network))
    (settings-agents ,(lispm-desktop-tr-noop "Agents") "lispm" "lispm-32"
                     (lispm skills mcp sandbox))
    (settings-system ,(lispm-desktop-tr-noop "System") "computer" "kernel-32"
                     (kernel update))
    (settings-security ,(lispm-desktop-tr-noop "Security") "security" "security-32"
                       (security))
    (settings-apps ,(lispm-desktop-tr-noop "Apps") "applications" "applications-32"
                   (apps app-updates)))
  "The control panels, a category of settings each, in the Control Panels
folder's order: (KEY LABEL ICON LARGE-ICON PANELS).  KEY is the control
panel's application, in `lispm-desktop-apps', and the kind of its window;
LABEL its name, in English, translated where shown, see
`lispm-desktop-settings-category-label'; ICON and LARGE-ICON its icons,
as `lispm-ui-icon-file' takes them, the large one in the
Control Panels folder; PANELS, keys of `lispm-desktop-settings-panels',
its window's tabs in their order.  A control panel shows while one of
its panels does.")

(defvar-local lispm-desktop-settings--category nil
  "The control panel whose window shows this buffer, a key of
`lispm-desktop-settings-categories'.")

(defvar-local lispm-desktop-settings--panel nil
  "The panel the control panel's window shows; nil, its first.")

(defvar lispm-desktop-settings--last-panel 'themes
  "The panel shown last, which `lispm-desktop-settings-show' shows again.")

(defun lispm-desktop-settings--browser-p ()
  "Return non-nil when the browser can run, and so has settings."
  (and (fboundp 'lispm-browser-available-p) (lispm-browser-available-p)))

(defun lispm-desktop-settings--sandbox-p ()
  "Return non-nil when LispM's agents can run in a sandbox, and so it has
settings: LispM Agent 0.3.0 or later is loaded."
  (and (featurep 'lispm-sandbox) (fboundp 'lispm-sandbox-set-level)))

(defun lispm-desktop-settings--lispm-p ()
  "Return non-nil when LispM Agent says what its settings are, for the
LispM panel: LispM Agent 0.6.0 or later is loaded."
  (and (featurep 'lispm-settings) (fboundp 'lispm-model-status)))

(defun lispm-desktop-settings--skills-p ()
  "Return non-nil when LispM Agent says what its skills are, for the
Skills panel."
  (and (lispm-desktop-settings--lispm-p) (fboundp 'lispm-skill-kind)))

(defun lispm-desktop-settings--mcp-p ()
  "Return non-nil when LispM Agent says what its MCP servers are, for the
MCP panel."
  (and (lispm-desktop-settings--lispm-p) (fboundp 'lispm-settings-mcp-status)))

(defun lispm-desktop-settings--panels (&optional category)
  "Return the panels that show here; with CATEGORY, a key of
`lispm-desktop-settings-categories', those of its control panel, in
their tabs' order."
  (let ((shown (seq-filter (lambda (panel)
                             (let ((visible (nth 4 panel)))
                               (or (not visible) (funcall visible))))
                           lispm-desktop-settings-panels)))
    (if category
        (delq nil (mapcar (lambda (key) (assq key shown))
                          (nth 4 (assq category lispm-desktop-settings-categories))))
      shown)))

(defun lispm-desktop-settings-panel-label (panel)
  "Return the name of PANEL, an entry of `lispm-desktop-settings-panels',
in the language LispM speaks."
  (lispm-desktop-tr (nth 1 panel)))

(defun lispm-desktop-settings--categories ()
  "Return the control panels that show here: those a panel of which does."
  (seq-filter (lambda (category) (lispm-desktop-settings--panels (car category)))
              lispm-desktop-settings-categories))

(defun lispm-desktop-settings-category-label (category)
  "Return the name of CATEGORY, an entry of
`lispm-desktop-settings-categories', in the language LispM speaks."
  (lispm-desktop-tr (nth 1 category)))

(defun lispm-desktop-settings-category (panel)
  "Return the control panel PANEL, a key of `lispm-desktop-settings-panels',
is a tab of: a key of `lispm-desktop-settings-categories'."
  (car (seq-find (lambda (category) (memq panel (nth 4 category)))
                 lispm-desktop-settings-categories)))

(defun lispm-desktop-settings-open-p (&optional category)
  "Return non-nil while the window of the control panel CATEGORY, a key of
`lispm-desktop-settings-categories', is open; without CATEGORY, while
that of any is."
  (if category
      (lispm-desktop-app-window-open-p category)
    (seq-some (lambda (category) (lispm-desktop-app-window-open-p (car category)))
              lispm-desktop-settings-categories)))

(require 'lispm-desktop-settings-preferences "settings/lispm-desktop-settings-preferences")

(require 'lispm-desktop-settings-models "settings/lispm-desktop-settings-models")

(require 'lispm-desktop-settings-skills-mcp "settings/lispm-desktop-settings-skills-mcp")

(require 'lispm-desktop-settings-sandbox "settings/lispm-desktop-settings-sandbox")

(require 'lispm-desktop-settings-startup "settings/lispm-desktop-settings-startup")

(require 'lispm-desktop-settings-updates "settings/lispm-desktop-settings-updates")

;;;; The window

(defvar-keymap lispm-desktop-settings-tab-map
  :doc "Keymap of a panel's tab."
  "<header-line> <down-mouse-1>" #'ignore
  "<header-line> <mouse-1>" #'lispm-desktop-settings-tab-click)

(defun lispm-desktop-settings-tab-click (event)
  "Show the panel whose tab EVENT clicked."
  (interactive "e")
  (when-let* ((string (posn-string (event-start event)))
              (panel (get-text-property (cdr string) 'lispm-desktop-settings-panel (car string))))
    (lispm-desktop-settings-select panel)))

(defun lispm-desktop-settings--tabs ()
  "Return the window's header line: a tab per panel of its control panel,
the shown one in front."
  (lispm-desktop-platinum-tabs
   (mapcar (lambda (panel)
             (let ((label (lispm-desktop-settings-panel-label panel)))
               (list label (eq (car panel) lispm-desktop-settings--panel)
                     'lispm-desktop-settings-panel (car panel) 'keymap lispm-desktop-settings-tab-map
                     'pointer 'arrow 'help-echo (lispm-desktop-tr "Show %s" label))))
           (lispm-desktop-settings--panels lispm-desktop-settings--category))
   (- (window-pixel-width) (window-right-divider-width))))

(defun lispm-desktop-settings--control-index ()
  "Return how many buttons come before point's, when point is on one."
  (when (button-at (point))
    (let ((count 0) (position (point-min)))
      (while (and (setq position (next-button position)) (< (button-start position) (point)))
        (setq count (1+ count)))
      count)))

(defvar-local lispm-desktop-settings-after-fill-functions nil
  "Functions run when the panel is filled and its groups framed.
They dress controls a panel inserted itself, such as an editable field.")

(defun lispm-desktop-settings--fill (buffer)
  "Fill BUFFER, a control panel's window's, with the panel it shows, point
kept; with none of its panels showing here, leave it empty."
  (with-current-buffer buffer
    (let* ((inhibit-read-only t)
           (inhibit-modification-hooks t)
           (line (line-number-at-pos))
           (panels (lispm-desktop-settings--panels lispm-desktop-settings--category))
           (panel (or (assq lispm-desktop-settings--panel panels) (car panels))))
      (setq lispm-desktop-settings--panel (car panel))
      (let* ((control (lispm-desktop-settings--control-index))
             (kernel-panel-p (eq (car panel) 'kernel))
             (focus-label
              (when-let* ((btn (and kernel-panel-p control (button-at (point)))))
                (or (button-get btn 'lispm-ui-label)
                    (buffer-substring-no-properties (button-start btn) (button-end btn)))))
             (focus-occ
              (when (and (stringp focus-label) (> (length focus-label) 0))
                (let ((here (button-start (button-at (point))))
                      (count 0))
                  (save-excursion
                    (goto-char (point-min))
                    (let ((b (next-button (point) t)))
                      (while (and b (< (button-start b) here))
                        (let ((lbl (or (button-get b 'lispm-ui-label)
                                       (buffer-substring-no-properties
                                        (button-start b) (button-end b)))))
                          (when (equal lbl focus-label)
                            (setq count (1+ count))))
                        (setq b (next-button b)))))
                  count))))
        (erase-buffer)
        (when panel
          (insert (propertize " " 'display '(space :height (10))) "\n")
          (funcall (nth 2 panel))
          (lispm-desktop-settings--frame-groups))
        (goto-char (point-min))
        (if control
            ;; The keyboard stays on the control it was on, even if sibling controls appear or disappear.
            (let ((matched nil))
              (let ((find-label
                     (lambda (target target-occ)
                       (let ((want-lbl (string-trim target))
                             (found nil)
                             (seen 0)
                             (b (next-button (point-min) t)))
                         (while (and b (not found))
                           (let ((lbl (string-trim
                                       (or (button-get b 'lispm-ui-label)
                                           (buffer-substring-no-properties
                                            (button-start b) (button-end b))))))
                             (when (equal lbl want-lbl)
                               (if (= seen target-occ)
                                   (setq found (button-start b))
                                 (setq seen (1+ seen)))))
                           (setq b (next-button b)))
                         found))))
                (when (and (stringp focus-label) (> (length focus-label) 0))
                  (setq matched (funcall find-label focus-label focus-occ))
                  (when (and (not matched)
                             (equal focus-label (lispm-desktop-tr "Follow lispm-kernel Default")))
                    (setq matched (funcall find-label
                                           (lispm-desktop-tr "Experimental: Algebraic Plan IR")
                                           0)))))
              (if matched
                  (goto-char matched)
                (dotimes (_ (1+ control)) (forward-button 1 nil nil t))))
          (forward-line (1- line))))
      (setq lispm-ui-focus nil)
      (lispm-ui-show-focus)
      (run-hooks 'lispm-desktop-settings-after-fill-functions)
      (force-mode-line-update))))

(defun lispm-desktop-settings-refresh-kernel ()
  "Redraw only the Kernel panel buffer when it is currently shown."
  (when (lispm-desktop-settings--shown-p 'kernel)
    (when-let* ((buffer (get-buffer (lispm-desktop-settings--buffer-name
                                     (lispm-desktop-settings-category 'kernel)))))
      (lispm-desktop-settings--fill buffer))))

(defun lispm-desktop-settings--render ()
  "Fill each control panel's window with the panel it shows, point kept."
  (dolist (category lispm-desktop-settings-categories)
    (when-let* ((buffer (get-buffer (lispm-desktop-settings--buffer-name (car category)))))
      (lispm-desktop-settings--fill buffer))))

(defun lispm-desktop-settings--shown-p (panel)
  "Return non-nil while the window of PANEL's control panel is open on it,
PANEL a key of `lispm-desktop-settings-panels'."
  (let ((category (lispm-desktop-settings-category panel)))
    (when-let* (((lispm-desktop-settings-open-p category))
                (buffer (get-buffer (lispm-desktop-settings--buffer-name category))))
      (eq (buffer-local-value 'lispm-desktop-settings--panel buffer) panel))))

(defun lispm-desktop-settings-select (panel)
  "Show PANEL, a key of `lispm-desktop-settings-panels', in the window of
its control panel; return the window's buffer."
  (setq lispm-desktop-settings--last-panel panel)
  (with-current-buffer (lispm-desktop-settings--buffer (lispm-desktop-settings-category panel))
    (setq lispm-desktop-settings--panel panel)
    (goto-char (point-min))
    (lispm-desktop-settings--fill (current-buffer))
    (current-buffer)))

(defun lispm-desktop-settings-next-panel (&optional back)
  "Show the next panel of the control panel, or the previous one when BACK."
  (interactive)
  (when-let* ((keys (mapcar #'car (lispm-desktop-settings--panels lispm-desktop-settings--category))))
    (let ((index (or (seq-position keys lispm-desktop-settings--panel) 0)))
      (lispm-desktop-settings-select (nth (mod (+ index (if back -1 1)) (length keys)) keys)))))

(defun lispm-desktop-settings-previous-panel ()
  "Show the previous panel."
  (interactive)
  (lispm-desktop-settings-next-panel t))

(defvar-local lispm-desktop-settings--width nil
  "The width in pixels the panel's group boxes were drawn for.")
(defvar-local lispm-desktop-settings--height nil
  "The height in lines the panel was drawn for.")

(defun lispm-desktop-settings--refit (window)
  "Draw the panel again once WINDOW's width or height changed, its group
boxes as wide as the pane, its lists as long as the pane is tall.  This is
a buffer-local `window-size-change-functions' function."
  (let ((width (window-body-width window t))
        (height (window-body-height window)))
    (unless (and (eql width lispm-desktop-settings--width)
                 (eql height lispm-desktop-settings--height))
      (setq lispm-desktop-settings--width width
            lispm-desktop-settings--height height)
      (lispm-desktop-settings--fill (window-buffer window)))))

(defun lispm-desktop-settings--widen ()
  "Widen each control panel's window that is open until its tabs show
whole, as far as its screen allows; a row of tabs still too wide cuts its
widest names short.  A language with longer names than the one the
window opened in needs it.  This is one of
`lispm-desktop-language-changed-hook'."
  (dolist (category lispm-desktop-settings-categories)
    (when-let* ((frame (lispm-desktop-app-window-frame (car category)))
                ((not (lispm-desktop-app-window-rolled-p frame)))
                (window (get-buffer-window (lispm-desktop-settings--buffer-name (car category)) frame)))
      (let ((short (- (+ (lispm-desktop-platinum-tabs-width
                          (mapcar #'lispm-desktop-settings-panel-label
                                  (lispm-desktop-settings--panels (car category))))
                         12)
                      (window-pixel-width window)))
            (most (- (if-let* ((screen (lispm-desktop-apps-window-screen frame)))
                         (frame-inner-width screen)
                       (display-pixel-width))
                     60)))
        (when (and (> short 0) (< (frame-text-width frame) most))
          (let ((frame-resize-pixelwise t))
            (set-frame-size frame (min most (+ (frame-text-width frame) short)) (frame-text-height frame) t))
          (lispm-desktop-platinum-frame-update frame)
          (lispm-desktop-apps-keep-on-desktop frame))))))

(defvar-keymap lispm-desktop-settings-mode-map
  :doc "Keymap of the control panel's window."
  :parent button-buffer-map
  "<right>" #'lispm-desktop-settings-next-panel
  "<left>" #'lispm-desktop-settings-previous-panel
  "C-f" #'lispm-desktop-settings-next-panel
  "C-b" #'lispm-desktop-settings-previous-panel
  "SPC" #'lispm-ui-push
  "q" #'lispm-desktop-settings-close
  "M-w" #'lispm-desktop-settings-close)

(define-derived-mode lispm-desktop-settings-mode lispm-desktop-app-window-mode "Control Panels"
  "Major mode of a control panel's window: a panel of settings, a tab each.
\\{lispm-desktop-settings-mode-map}"
  (setq-local lispm-desktop-platinum-info (lambda () (lispm-desktop-tr "Choices are kept for the next start."))
              header-line-format '(:eval (lispm-desktop-settings--tabs))
              ;; The control panel's name, whichever tab is in front.
              lispm-desktop-platinum-window-title
              (lambda ()
                (when-let* ((category (assq lispm-desktop-settings--category lispm-desktop-settings-categories)))
                  (lispm-desktop-settings-category-label category)))
              lispm-desktop-platinum-box-functions (list :close #'lispm-desktop-app-window-close-box
                                                         :collapse #'lispm-desktop-app-window-collapse-box))
  ;; The pane the tabs choose among, lighter than the window's platinum.
  (face-remap-add-relative 'default 'lispm-desktop-platinum-list-body)
  (add-hook 'window-size-change-functions #'lispm-desktop-settings--refit nil t)
  ;; The tabs fill the header line, their pane's edge under them.
  (face-remap-add-relative 'header-line '(:box nil :underline nil :overline nil))
  (add-hook 'post-command-hook #'lispm-ui-show-focus nil t)
  (hl-line-mode -1))

(with-eval-after-load 'lispm-desktop-platinum-scroll
  (add-to-list 'lispm-desktop-platinum-scroll-ui-modes 'lispm-desktop-settings-mode))

(defun lispm-desktop-settings--buffer-name (category)
  "Return the name of the buffer of CATEGORY's window, CATEGORY a key of
`lispm-desktop-settings-categories'."
  (format " *Control Panels: %s*" category))

(defun lispm-desktop-settings--buffer (category)
  "Return the buffer of CATEGORY's window, made when missing, CATEGORY a
key of `lispm-desktop-settings-categories'."
  (let ((name (lispm-desktop-settings--buffer-name category)))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (lispm-desktop-settings-mode)
          (setq lispm-desktop-settings--category category
                lispm-desktop-platinum-window-icon
                (lispm-ui-icon (nth 2 (assq category lispm-desktop-settings-categories))))
          (current-buffer)))))

(defun lispm-desktop-settings--default-geometry (category screen)
  "Return where CATEGORY's window opens first: about the middle of SCREEN,
wide enough for its tabs, each control panel's a little right of and
below the one before it in the Control Panels folder, as Mac OS 9
cascaded windows."
  (let ((step (* lispm-desktop-app-window-cascade
                 (or (seq-position (mapcar #'car lispm-desktop-settings-categories) category) 0)))
        (width (max 520 (+ (lispm-desktop-platinum-tabs-width
                            (mapcar #'lispm-desktop-settings-panel-label
                                    (lispm-desktop-settings--panels category)))
                           ;; The window's sides, and a little of the
                           ;; pane's edge after the last tab.
                           24)))
        (height 500))
    (list (+ (max 20 (/ (- (frame-inner-width screen) width) 2)) step)
          (+ (lispm-desktop-app-window-menu-bar-height screen) 50 step)
          width height)))

(dolist (category lispm-desktop-settings-categories)
  (let ((key (car category)))
    (lispm-desktop-app-window-define key
      :name (nth 1 category)
      :geometry (lambda (screen) (lispm-desktop-settings--default-geometry key screen))
      :buffer (lambda () (lispm-desktop-settings--buffer key))
      :roll 'chrome)))

(lispm-desktop-app-window-define 'backend-form
  :app 'settings-agents
  :name (lispm-desktop-tr-noop "Backend")
  :size '(560 . 680)
  :documents 'keep
  :app-ui nil
  :pool nil
  :close #'lispm-desktop-app-window-close-box)

(defun lispm-desktop-settings-show (&optional panel)
  "Open the window of PANEL's control panel over the desktop, showing PANEL,
a key of `lispm-desktop-settings-panels', or the panel shown last.  A
panel that does not show here gives way to the first that does."
  (interactive)
  (let* ((panel (or panel lispm-desktop-settings--last-panel))
         (panel (if (assq panel (lispm-desktop-settings--panels))
                    panel
                  (car (car (lispm-desktop-settings--panels)))))
         (category (lispm-desktop-settings-category panel)))
    (lispm-desktop-app-window-ensure category)
    (lispm-desktop-settings-select panel)
    (lispm-desktop-app-window-present category)))

(defun lispm-desktop-settings-show-category (category)
  "Open the window of the control panel CATEGORY, a key of
`lispm-desktop-settings-categories', over the desktop, showing the panel
it showed last; one of whose panels none shows here gives way to the
panel shown last."
  (if (not (lispm-desktop-settings--panels category))
      (lispm-desktop-settings-show)
    (lispm-desktop-app-window-ensure category)
    (lispm-desktop-settings--fill (lispm-desktop-settings--buffer category))
    (lispm-desktop-app-window-present category)))

(defun lispm-desktop-settings--current-category ()
  "Return the control panel of the current buffer, else the one in front."
  (or lispm-desktop-settings--category
      (car (assq (lispm-desktop-apps-frontmost) lispm-desktop-settings-categories))))

(defun lispm-desktop-settings-close ()
  "Close the window of the control panel, that of the current buffer or
the one in front; the desktop comes in front."
  (interactive)
  (when-let* ((category (lispm-desktop-settings--current-category)))
    (lispm-desktop-app-window-close category)))

;;;; Menus

(defun lispm-desktop-settings-panel-items ()
  "Return a menu item opening each control panel, as the λ menu's Control
Panels lists them, as Mac OS 9's Apple menu listed its control panels."
  (mapcar (lambda (category)
            (list :label (lispm-desktop-settings-category-label category)
                  :action (lambda () (lispm-desktop-settings-show-category (car category)))))
          (lispm-desktop-settings--categories)))

(defun lispm-desktop-settings--folder-items ()
  "Return the Control Panels folder's items, a control panel each, of which
an alias can be made on the desktop, see `lispm-desktop-finder-folders'."
  (mapcar (lambda (category)
            (list (lispm-desktop-settings-category-label category) (nth 3 category)
                  (lambda () (lispm-desktop-settings-show-category (car category)))
                  nil (car category)))
          (lispm-desktop-settings--categories)))

(declare-function lispm-desktop-finder-open-directory "lispm-desktop-finder" (directory))
(defvar lispm-desktop-finder-folders)

(defun lispm-desktop-settings-open-folder ()
  "Open the Control Panels folder in the Finder window: a control panel
each, as the Control Panels folder of Mac OS 9's System Folder."
  (interactive)
  (lispm-desktop-finder-open-directory 'control-panels))

(defun lispm-desktop-settings--file-items (category)
  "Return the items of the File menu of the control panel CATEGORY."
  `((:label ,(lispm-desktop-tr "Close Window")
            :action ,(lambda () (lispm-desktop-app-window-close category)))))

(defun lispm-desktop-settings--view-items (category)
  "Return the items of the View menu of the control panel CATEGORY: a
panel each, the shown one checked."
  (let ((shown (buffer-local-value 'lispm-desktop-settings--panel (lispm-desktop-settings--buffer category))))
    (mapcar (lambda (panel)
              (list :label (lispm-desktop-settings-panel-label panel)
                    :action (lambda () (lispm-desktop-settings-show (car panel)))
                    :checked (eq (car panel) shown)))
            (lispm-desktop-settings--panels category))))

(defun lispm-desktop-settings-menus (category)
  "Return the menus of the control panel CATEGORY, a key of
`lispm-desktop-settings-categories', for the menu bar while it is in front."
  `((lispm-desktop-settings-file ,(lispm-desktop-tr "File")
                                 ,(lambda () (lispm-desktop-settings--file-items category)))
    (lispm-desktop-settings-view ,(lispm-desktop-tr "View")
                                 ,(lambda () (lispm-desktop-settings--view-items category)))))

(defun lispm-desktop-settings--define-apps ()
  "Make each control panel an application, which the Application menu
lists while its window is open, as Mac OS 9's did.  Its large icon lets
an alias of it stand on the desktop; not built in, the Applications
folder leaves it out."
  (pcase-dolist (`(,key ,name ,icon ,large-icon . ,_) lispm-desktop-settings-categories)
    (lispm-desktop-define-app key :name name :icon icon :large-icon large-icon
                              :menus (lambda () (lispm-desktop-settings-menus key))
                              :activate (lambda () (lispm-desktop-settings-show-category key))
                              :visible (lambda () (lispm-desktop-settings-open-p key))
                              :listed-while-open t)))

(defun lispm-desktop-setup-settings ()
  "Make the control panels applications, a category of settings each, the
Control Panels folder holding them; their windows follow the application
in front and show the theme's colours when they change, and what is
chosen elsewhere: the sandbox level chosen with /sandbox in a chat, for
one."
  (lispm-desktop-settings--define-apps)
  (setf (alist-get 'control-panels lispm-desktop-finder-folders)
        `(:title ,(lispm-desktop-tr-noop "Control Panels") :icon "control-panels"
                 :items lispm-desktop-settings--folder-items))
  (add-hook 'enable-theme-functions (lambda (&rest _) (lispm-desktop-settings--render)) 95)
  (add-hook 'lispm-desktop-language-changed-hook #'lispm-desktop-settings--widen)
  (add-hook 'lispm-desktop-update-changed-hook #'lispm-desktop-settings--render)
  (add-hook 'lispm-desktop-update-changed-hook #'lispm-desktop-settings--update-loading)
  (add-hook 'lispm-desktop-startup-changed-hook #'lispm-desktop-settings--render)
  (add-hook 'lispm-desktop-emacs-changed-hook #'lispm-desktop-settings--render)
  ;; lispm-kernel's, once it is turned on.
  (add-hook 'lispm-kernel-program-obtained-functions
            (lambda (&rest _) (lispm-desktop-settings--render)))
  ;; LispM Agent's, which may be loaded later, or never.
  (setq lispm-backend-form-show-function #'lispm-desktop-settings--show-backend-form)
  (add-hook 'lispm-sandbox-change-hook #'lispm-desktop-settings--render)
  (add-hook 'lispm-settings-change-hook #'lispm-desktop-settings--render))

(defun lispm-desktop-settings--open-apps ()
  "Open the Apps control panel in Settings."
  (lispm-desktop-settings-show 'apps))

(setq lispm-desktop-app-manager-open-function #'lispm-desktop-settings--open-apps)

(provide 'lispm-desktop-settings)
;;; lispm-desktop-settings.el ends here
