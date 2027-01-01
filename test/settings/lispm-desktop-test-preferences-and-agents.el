;;; lispm-desktop-test-preferences-and-agents.el --- Preferences and agents tests  -*- lexical-binding: t; -*-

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

(defvar lispm-auth-password-function)

;;;; Settings

(ert-deftest lispm-desktop-test-settings-panels-draw ()
  "Each panel draws its settings: the themes, the desktop's picture and its
positions, the keys, the browser's pages."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'always)
            ((symbol-function 'lispm-browser-history) (lambda () '(("u" "t" 0 1))))
            ((symbol-function 'lispm-desktop-settings--security-p) #'always)
            ((symbol-function 'lispm-auth-store-exists-p) #'ignore)
            ((symbol-function 'lispm-auth-locked-p) #'ignore)
            ((symbol-function 'lispm-auth-app-requires-password-p) #'ignore)
            ((symbol-function 'lispm-browser-bookmarks) (lambda () nil)))
    (pcase-dolist (`(,panel ,title . ,labels)
                   '((themes "Appearance" "Dracula" "Platinum" "Windows 3.2")
                     (desktop "Appearance" "From the theme" "Fill" "Tile" "Arrange Icons")
                     (keyboard "General" "Vim keys" "Emacs keys" "next start")
                     (browser "Internet" "Home Page" "Clear History" "Edit Bookmarks")
                     (security "Security" "Password" "Applications" "Set Password…")
                     (network "Internet" "Proxy" "None" "HTTP" "SOCKS5" "Direct Connections")))
      (with-current-buffer (lispm-desktop-settings-select panel)
        (let ((text (concat (buffer-string)
                            ;; Push buttons draw their labels in their images.
                            (mapconcat #'identity
                                       (delq nil (mapcar (lambda (position)
                                                           (get-text-property position 'lispm-ui-label))
                                                         (number-sequence (point-min) (1- (point-max)))))
                                       " "))))
          (dolist (label labels)
            (should (string-search label text))))
        ;; The window is titled with its control panel's name.
        (should (equal (lispm-desktop-platinum-title-text) title))))))

(defun lispm-desktop-test--theme-notes (room column)
  "Check radio actions and note positions in ROOM, stacking if COLUMN is nil."
  (with-temp-buffer
    (let ((indent (lispm-desktop-settings--under-label 'radio))
          chosen)
      (cl-letf (((symbol-function 'lispm-desktop-settings--text-width) (lambda (_) room))
                ((symbol-function 'lispm-desktop-set-theme) (lambda (key) (setq chosen key))))
        (lispm-desktop-settings--themes)
        (goto-char (point-min))
        (pcase-dolist (`(,theme . ,props) lispm-desktop-themes)
          (let* ((button (forward-button 1))
                 (label (plist-get props :label))
                 (note (lispm-desktop-tr (plist-get props :note))))
            (push-button)
            (should (eq chosen theme))
            (goto-char (button-end button))
            (if column
                (progn
                  (should (equal (get-text-property (point) 'display)
                                 `(space :width (,(- column (string-pixel-width label))))))
                  (forward-char))
              (should (eolp))
              (forward-line 1)
              (should (equal-including-properties
                       indent (buffer-substring (point) (+ (point) (length indent)))))
              (forward-char (length indent)))
            (should (looking-at-p (regexp-quote note)))))))))

(ert-deftest lispm-desktop-test-settings-theme-notes-follow-the-longest-label ()
  "Align translated notes as a column or indent them all below the labels."
  (cl-letf (((symbol-function 'string-pixel-width)
             (lambda (text) (* 7 (string-width text))))
            ((symbol-function 'lispm-ui-look-image) (lambda (_key draw) (funcall draw)))
            ((symbol-function 'lispm-desktop-settings--appearance-preview) #'ignore)
            ((symbol-function 'lispm-desktop-settings--render) #'ignore))
    (dolist (lispm-desktop-language '(en zh-Hans))
      (let* ((column (+ 12 (string-pixel-width "Windows 3.2")))
             (fit (+ column (string-pixel-width
                             (lispm-desktop-tr "Symbolics Lisp Machine, monochrome")))))
        (lispm-desktop-test--theme-notes fit column)
        (lispm-desktop-test--theme-notes (1- fit) nil)))))

(ert-deftest lispm-desktop-test-settings-theme-preview-keeps-room-for-the-frame ()
  "Leave ten pixels inside the frame without dropping short-window previews."
  (dolist (room '(193 194 204))
    (with-temp-buffer
      (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) (selected-window)))
                ((symbol-function 'display-images-p) #'always)
                ((symbol-function 'image-type-available-p) #'always)
                ((symbol-function 'lispm-desktop-settings--text-width) (lambda (_) 440))
                ((symbol-function 'window-body-height) (lambda (&rest _) (+ room 80)))
                ((symbol-function 'window-text-pixel-size) (lambda (&rest _) '(440 . 80)))
                ((symbol-function 'lispm-ui-look-sized-image)
                 (lambda (&rest _) '(image :type svg :data "<svg/>"))))
        (lispm-desktop-settings--appearance-preview)
        (should (eq (>= room 194) (not (zerop (buffer-size)))))
        (when (>= room 194)
          (should (eq (>= room 204)
                      (equal (get-text-property (- (point-max) 2) 'display)
                             '(space :height (10)))))
          (should (eq (>= room 204)
                      (get-text-property (1- (point-max)) 'line-height))))))))

(ert-deftest lispm-desktop-test-settings-refit-follows-size ()
  "A panel redraws when its window's width or height changes, and not
when neither did, so its lists can fill the window they are shown in."
  (with-temp-buffer
    (let ((fills 0))
      (cl-letf (((symbol-function 'lispm-desktop-settings--fill)
                 (lambda (&rest _) (cl-incf fills)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) (current-buffer)))
                ((symbol-function 'window-body-width)
                 (lambda (_window &optional _pixels) 76))
                ((symbol-function 'window-body-height)
                 (lambda (_window) 26)))
        (lispm-desktop-settings--refit 'window)
        (should (= fills 1))
        (lispm-desktop-settings--refit 'window)
        (should (= fills 1))
        (cl-letf (((symbol-function 'window-body-height)
                   (lambda (_window) 30)))
          (lispm-desktop-settings--refit 'window)
          (should (= fills 2)))
        (cl-letf (((symbol-function 'window-body-width)
                   (lambda (_window &optional _pixels) 90)))
          (lispm-desktop-settings--refit 'window)
          (should (= fills 3)))))))

(ert-deftest lispm-desktop-test-settings-categories ()
  "Every panel is a tab of one control panel, its window's tabs only those
of its own; a control panel shows while a panel of it does, the Agents
one only with LispM Agent.  Each control panel's window has a buffer of
its own, which shows the panel chosen in it, a panel chosen elsewhere
shown in its own control panel's window."
  (let ((tabbed (apply #'append (mapcar (lambda (category) (nth 4 category))
                                        lispm-desktop-settings-categories))))
    (should (equal (sort (copy-sequence tabbed) #'string<)
                   (sort (mapcar #'car lispm-desktop-settings-panels) #'string<))))
  (should (eq (lispm-desktop-settings-category 'kernel) 'settings-system))
  (should (eq (lispm-desktop-settings-category 'network) 'settings-internet))
  (should (eq (lispm-desktop-settings-category 'security) 'settings-security))
  (cl-letf (((symbol-function 'lispm-desktop-settings--lispm-p) #'ignore)
            ((symbol-function 'lispm-desktop-settings--sandbox-p) #'ignore)
            ((symbol-function 'lispm-desktop-settings--security-p) #'ignore)
            ((symbol-function 'lispm-browser-available-p) #'ignore))
    (should-not (assq 'settings-agents (lispm-desktop-settings--categories)))
    (should-not (assq 'settings-security (lispm-desktop-settings--categories)))
    (should (equal (mapcar #'car (lispm-desktop-settings--panels 'settings-internet)) '(network))))
  (cl-letf (((symbol-function 'lispm-desktop-settings--lispm-p) #'always)
            ((symbol-function 'lispm-desktop-settings--skills-p) #'always)
            ((symbol-function 'lispm-desktop-settings--mcp-p) #'always)
            ((symbol-function 'lispm-desktop-settings--sandbox-p) #'ignore)
            ((symbol-function 'lispm-desktop-settings--security-p) #'always))
    (should (assq 'settings-agents (lispm-desktop-settings--categories)))
    (should (equal (mapcar #'car (lispm-desktop-settings--panels 'settings-agents)) '(lispm skills mcp)))
    (should (equal (mapcar #'car (lispm-desktop-settings--panels 'settings-security)) '(security))))
  (should (equal (mapcar #'car (lispm-desktop-settings--panels 'settings-system)) '(kernel update)))
  (cl-letf (((symbol-function 'lispm-desktop-settings--fill) #'ignore))
    (let ((language (lispm-desktop-settings-select 'keyboard))
          (system (lispm-desktop-settings-select 'update)))
      (should-not (eq language system))
      (should (eq (buffer-local-value 'lispm-desktop-settings--category language) 'settings-general))
      (should (eq (buffer-local-value 'lispm-desktop-settings--panel language) 'keyboard))
      (should (eq (buffer-local-value 'lispm-desktop-settings--panel system) 'update))
      (should (eq lispm-desktop-settings--last-panel 'update)))))

(ert-deftest lispm-desktop-test-settings-kernel-panel ()
  "The Kernel panel's check box turns lispm-kernel on and off, saved, and
the panel says how it stands, with what can be done about it."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (should (file-readable-p (lispm-ui-icon-file "kernel-32")))
  (let ((saved nil)
        (lispm-desktop-kernel nil)
        (status '(off)))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value) (push (cons variable value) saved)))
              ((symbol-function 'lispm-desktop-kernel-status) (lambda () status))
              ((symbol-function 'lispm-desktop-settings--kernel-later) #'ignore))
      (with-current-buffer (lispm-desktop-settings-select 'kernel)
        (should (equal (lispm-desktop-platinum-title-text) "System"))
        (should (string-search "Emacs reads the sessions itself" (buffer-string)))
        (let ((button (next-button (point-min))))
          (while (and button (not (string-search "Use LispM Kernel" (button-label button))))
            (setq button (next-button (button-end button))))
          (should button)
          (button-activate button))
        (should (equal (car saved) '(lispm-desktop-kernel . t)))
        (pcase-dolist (`(,state . ,labels)
                       `(((installing 0.42) "42%" "Show Installer")
                         ((running 4242 ,(float-time)) "process 4242" "Restart")
                         ((exited "the kernel exited (exit 3)" ,(+ (float-time) 60))
                          "the kernel exited (exit 3)" "starts again by itself" "Restart Now")
                         ((stopped "none is published for this computer.") "none is published for this computer."
                          "Try Again")))
          (setq status state)
          (lispm-desktop-settings--render)
          (let ((text (concat (buffer-string)
                              ;; Push buttons draw their labels in their images.
                              (mapconcat #'identity
                                         (delq nil (mapcar (lambda (position)
                                                             (get-text-property position 'lispm-ui-label))
                                                           (number-sequence (point-min) (1- (point-max)))))
                                         " "))))
            (dolist (label labels)
              (should (string-search label text)))))))))

(ert-deftest lispm-desktop-test-settings-radio-saves ()
  "Pressing a radio button saves its choice and draws the panel again."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (let ((saved nil)
        (lispm-desktop-editing-style 'vim))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value) (push (cons variable value) saved))))
      (with-current-buffer (lispm-desktop-settings-select 'keyboard)
        (let ((button (next-button (point-min))))
          (while (and button (not (string-search "Emacs keys" (button-label button))))
            (setq button (next-button (button-end button))))
          (should button)
          (button-activate button))
        (should (equal (car saved) '(lispm-desktop-editing-style . emacs)))))))

(ert-deftest lispm-desktop-test-settings-proxy-asks-for-its-server ()
  "Choosing a proxy without a server asks for one first, and keeps neither
when none is given; with one, the choice is saved."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (let ((saved nil)
        (answer "")
        (lispm-desktop-proxy-type nil)
        (lispm-desktop-proxy-server nil))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value) (push (cons variable value) saved) (set variable value)))
              ((symbol-function 'read-string)
               (lambda (&rest _) (if (functionp answer) (funcall answer) answer))))
      (with-current-buffer (lispm-desktop-settings-select 'network)
        (let ((press (lambda (label)
                       (let ((button (next-button (point-min))))
                         (while (and button (not (string-search label (button-label button))))
                           (setq button (next-button (button-end button))))
                         (button-activate button)))))
          (funcall press "SOCKS5")
          (should-not saved)
          (setq answer "nonsense")
          (should-error (funcall press "SOCKS5") :type 'user-error)
          (should-not saved)
          (setq answer "127.0.0.1:7890")
          (funcall press "SOCKS5")
          (should (equal (reverse saved) '((lispm-desktop-proxy-server . "127.0.0.1:7890")
                                           (lispm-desktop-proxy-type . socks5))))
          (setq answer (lambda () (error "Asked again")))
          (funcall press "HTTP")
          (should (equal (car saved) '(lispm-desktop-proxy-type . http))))))))

;; LispM Agent's sandbox, which the tests do not load.
(defvar lispm-sandbox-level)
(defvar lispm-sandbox-levels)
(defvar lispm-sandbox-allowed-domains)
(defvar lispm-sandbox-srt-program)
(defvar lispm-sandbox-srt-version)
(defvar lispm-sandbox-change-hook)
(defvar lispm-sandbox-custom)
(defvar lispm-security-guard)
(defvar lispm-security-toxic-flows)

(defmacro lispm-desktop-test--with-sandbox (&rest body)
  "Run BODY with a stand-in for LispM Agent's sandbox, at level none.
Its levels are those of LispM Agent 0.3.0; BODY adds Custom to
`lispm-sandbox-levels' for those of 0.4.0.  BODY can set `status', what
`lispm-sandbox-srt-status' answers, nil at first; `chosen' lists the
levels set, with whether they were saved, the last first.  Installing
srt makes the status `installing'.  Custom's rules may not have the key
:wrong."
  (declare (indent 0))
  `(let ((lispm-sandbox-levels '((none . "no sandbox")
                                 (low . "reads all but secrets; reaches package registries")
                                 (middle . "reaches only allowed domains")
                                 (high . "reads only the project; no network")))
         (lispm-sandbox-level 'none)
         (lispm-sandbox-allowed-domains nil)
         (lispm-sandbox-custom nil)
         (lispm-sandbox-srt-program nil)
         (lispm-sandbox-srt-version "0.0.81")
         (lispm-sandbox-change-hook nil)
         (status nil)
         (chosen nil))
     (cl-letf (((symbol-function 'lispm-desktop-settings--sandbox-p) #'always)
               ((symbol-function 'lispm-sandbox-level-name) (lambda (level) (capitalize (symbol-name level))))
               ;; LispM Agent 0.3.0 had none, even when a test before
               ;; loaded the agent of this checkout.
               ((symbol-function 'lispm-sandbox-level-description) nil)
               ((symbol-function 'lispm-sandbox-srt-status) (lambda () status))
               ((symbol-function 'lispm-sandbox-install) (lambda () (setq status 'installing)))
               ((symbol-function 'lispm-sandbox-set-level)
                (lambda (level &optional save)
                  (push (list level save) chosen)
                  (setq lispm-sandbox-level level)
                  (run-hooks 'lispm-sandbox-change-hook)))
               ((symbol-function 'lispm-sandbox-rules)
                (lambda (&optional level)
                  (pcase (or level lispm-sandbox-level)
                    ('low (list :deny-read '("~/.ssh") :allow-write '(".") :allowed-domains '("github.com")))
                    ('middle (list :deny-read '("~/.ssh") :allow-write '(".")))
                    ('high (list :deny-read '("~") :allow-read '(".") :allow-write '(".")))
                    ('custom (or lispm-sandbox-custom (lispm-sandbox-rules 'middle))))))
               ((symbol-function 'lispm-sandbox-settings)
                (lambda (&optional _)
                  (when (plist-member lispm-sandbox-custom :wrong)
                    (error "Sandbox unavailable: :wrong is no sandbox rule")))))
       ,@body)))

(ert-deftest lispm-desktop-test-settings-sandbox-with-lispm-agent ()
  "The Sandbox panel shows, after Network, once LispM Agent's sandbox is
loaded, and not before."
  (cl-letf (((symbol-function 'lispm-desktop-settings--sandbox-p) #'ignore))
    (should-not (assq 'sandbox (lispm-desktop-settings--panels))))
  (cl-letf (((symbol-function 'lispm-desktop-settings--sandbox-p) #'always)
            ((symbol-function 'lispm-desktop-settings--lispm-p) #'ignore))
    (let ((keys (mapcar #'car (lispm-desktop-settings--panels))))
      (should (equal (cadr (memq 'network keys)) 'sandbox))))
  (should (file-readable-p (lispm-ui-icon-file "sandbox-32"))))

(ert-deftest lispm-desktop-test-settings-lispm-with-lispm-agent ()
  "The LispM, Skills and MCP panels show, between Network and Sandbox,
once LispM Agent's settings are loaded, and not before."
  (cl-letf (((symbol-function 'lispm-desktop-settings--lispm-p) #'ignore))
    (should-not (assq 'lispm (lispm-desktop-settings--panels)))
    (should-not (assq 'skills (lispm-desktop-settings--panels)))
    (should-not (assq 'mcp (lispm-desktop-settings--panels))))
  (cl-letf (((symbol-function 'lispm-desktop-settings--lispm-p) #'always)
            ((symbol-function 'lispm-desktop-settings--skills-p) #'always)
            ((symbol-function 'lispm-desktop-settings--mcp-p) #'always)
            ((symbol-function 'lispm-desktop-settings--sandbox-p) #'always))
    (let ((keys (mapcar #'car (lispm-desktop-settings--panels))))
      (should (equal (seq-take (memq 'network keys) 5) '(network lispm skills mcp sandbox)))))
  (should (file-readable-p (lispm-ui-icon-file "lispm-32"))))

(defmacro lispm-desktop-test--with-lispm-settings (&rest body)
  "Run BODY with LispM Agent's settings loaded and set as a test's own: the
backend `test', which needs no key, two roles, no skill directory but
LispM's own, and a scratch `lispm-directory'.  Customize saves nothing:
`saved' lists the variables it was asked to save, the last first.  The
test is skipped with a LispM Agent older than 0.6.0."
  (declare (indent 0))
  `(progn
     (skip-unless (require 'lispm-settings nil t))
     (let* ((lispm-directory (file-name-as-directory (make-temp-file "lispm-desktop-test-lispm" t)))
            (lispm-backends (cons '(test :api anthropic :url "http://fake.invalid" :model "test-model"
                                         :models ("test-small"))
                                  lispm-backends))
            (lispm-backend 'test)
            (lispm-model nil)
            (lispm-effort "medium")
            (lispm-default-policy (copy-tree lispm-default-policy))
            (lispm-auto-approve-all nil)
            (lispm-trusted-skills nil)
            (lispm-compact-threshold 120000)
            (lispm-compact-save-memory t)
            (lispm-compact-idle 0.75)
            (lispm-memory-max-entries 200)
            (lispm-memory-max-tokens 30000)
            (lispm-memory-model nil)
            (lispm-episodes t)
            (lispm-git t)
            (lispm--roles nil)
            (lispm-default-role 'assistant)
            (lispm-skill-directories (list lispm-skills--builtin))
            (lispm-model-choices-functions nil)
            (lispm-backend-status-functions nil)
            (lispm-backend-action-functions nil)
            (lispm-settings-change-hook nil)
            (lispm-desktop-finder-folders nil)
            (enable-theme-functions nil)
            (lispm-desktop-update-changed-hook nil)
            (lispm-desktop-startup-changed-hook nil)
            (saved nil))
       (lispm-register-role 'assistant :description "A general assistant.")
       (lispm-register-role 'reviewer :description "Reviews changes.")
       (cl-letf (((symbol-function 'customize-save-variable)
                  (lambda (variable value &rest _)
                    (push variable saved)
                    (customize-set-variable variable value))))
         (unwind-protect (progn ,@body)
           (delete-directory lispm-directory t))))))

(defun lispm-desktop-test--press (label)
  "Press the button of the current panel whose label, or help, holds LABEL,
and draw the panel again as a change made elsewhere would."
  (let ((button (lispm-desktop-test--settings-button label)))
    (unless button
      (let ((position (point-min)))
        (while (and (setq position (next-button position))
                    (not (string-search label (or (get-text-property position 'help-echo) ""))))
          (setq position (button-end position)))
        (setq button position)))
    (should button)
    (button-activate (button-at button))
    (run-hooks 'lispm-settings-change-hook)))

(ert-deftest lispm-desktop-test-settings-auto-approve-all ()
  "The LispM Control Panel exposes `lispm-auto-approve-all' under Permissions
and saves toggles."
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-lispm-settings
    (lispm-desktop-setup-settings)
    (with-current-buffer (lispm-desktop-settings-select 'lispm)
      (should (string-search "Auto-approve outside root and always-ask tools"
                             (lispm-desktop-test--settings-text)))
      (should-not lispm-auto-approve-all)
      (lispm-desktop-test--press "Auto-approve outside root and always-ask tools")
      (should lispm-auto-approve-all)
      (should (memq 'lispm-auto-approve-all saved))
      (lispm-desktop-test--press "Auto-approve outside root and always-ask tools")
      (should-not lispm-auto-approve-all))))

(ert-deftest lispm-desktop-test-settings-lispm-panel ()
  "The LispM panel shows the model and how its backend stands, the default
policy as a table, the sizes conversations are summed up at, the roles
and the directories of skills; each control changes its setting, saved,
and the panel shows what was chosen."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-lispm-settings
    (lispm-desktop-setup-settings)
    (with-current-buffer (lispm-desktop-settings-select 'lispm)
      (should (equal (lispm-desktop-platinum-title-text) "Agents"))
      (dolist (text '("Model" "test-model" "via test" "Ready; it needs no key." "Effort: " "Extra high"
                      "Choose…" "test · Anthropic-compatible · http://fake.invalid"
                      "Other models: test-small"
                      "Permissions" "Allow" "Ask" "Deny" "Run shell commands"
                      "Memory" "Small" "Only when asked" "Save memory before summing up" "Show Memory…"
                      "Roles & Skills" "assistant" "A general assistant." "reviewer"
                      "builtin" "Add…"))
        (should (string-search text (lispm-desktop-test--settings-text))))
      ;; Backend controls depend on the installed agent's capabilities;
      ;; use help text because other groups also have Add/Remove buttons.
      (dolist (help '("Change the backend agents" "Add a backend:"))
        (should (eq (not (null (lispm-desktop-test--settings-help-button help)))
                    (fboundp 'lispm-backend-form))))
      (should (eq (not (null (lispm-desktop-test--settings-help-button
                              "Remove the backend agents")))
                  (fboundp 'lispm-backend-remove)))
      ;; Only builtin skills: nothing to remove.
      (should-not (lispm-desktop-test--settings-help-button
                   "Take a directory out of those skills come from"))
      (should (lispm-desktop-test--radio-on-p "Medium"))
      (lispm-desktop-test--press "Extra high")
      (should (equal lispm-effort "xhigh"))
      (should (lispm-desktop-test--radio-on-p "Extra high"))
      (lispm-desktop-test--press "Allow: Run shell commands")
      (should (eq (alist-get 'shell lispm-default-policy) 'auto))
      (lispm-desktop-test--press "Deny: Search the web and fetch pages")
      (should (eq (alist-get 'web lispm-default-policy) 'deny))
      (lispm-desktop-test--press "Large")
      (should (= lispm-compact-threshold 240000))
      (should (lispm-desktop-test--radio-on-p "Large"))
      (lispm-desktop-test--press "Keep a history in git")
      (should-not lispm-git)
      (lispm-desktop-test--press "reviewer")
      (should (eq lispm-default-role 'reviewer))
      (should (equal (seq-uniq saved)
                     '(lispm-default-role lispm-git lispm-compact-threshold lispm-default-policy lispm-effort)))
      ;; Long-term memory, with a LispM Agent that consolidates it.
      (when (fboundp 'lispm-set-memory-size)
        (dolist (text '("Sum up while idle" "No limit" "Keep episodes" "Consolidated by: "
                        "Each agent's own model" "Without a history in git"))
          (should (string-search text (lispm-desktop-test--settings-text))))
        (lispm-desktop-test--press "Sum up while idle")
        (should-not lispm-compact-idle)
        (lispm-desktop-test--press "Keep a history in git")
        (should lispm-git)
        (should-not (string-search "Without a history in git" (buffer-string)))
        ;; The second Large is the memory's, the first the conversation's.
        (let ((buttons nil) (position (point-min)))
          (while (setq position (next-button position))
            (when (equal (get-text-property position 'help-echo) "Choose Large")
              (push position buttons))
            (setq position (button-end position)))
          (button-activate (button-at (car buttons))))
        (run-hooks 'lispm-settings-change-hook)
        (should (equal (list lispm-memory-max-entries lispm-memory-max-tokens) '(400 60000)))
        (should (= lispm-compact-threshold 240000))
        (lispm-desktop-test--press "Keep episodes")
        (should-not lispm-episodes)
        (let ((items (lispm-desktop-settings--memory-model-items)))
          (should (equal (mapcar (lambda (item) (if (consp item) (plist-get item :label) item)) items)
                         '("Each agent's own model" separator "test-model" "test-small" separator "Other Model…")))
          (funcall (plist-get (nth 3 items) :action)))
        (should (equal lispm-memory-model "test-small"))
        (run-hooks 'lispm-settings-change-hook)
        (should (string-search "Consolidated by: test-small" (buffer-string)))
        (should (equal (seq-take (seq-uniq saved) 5)
                       '(lispm-memory-model lispm-episodes lispm-memory-max-tokens lispm-memory-max-entries
                                            lispm-git))))
      ;; A size of the user's own shows as such.
      (setq lispm-compact-threshold 99999)
      (run-hooks 'lispm-settings-change-hook)
      (should (string-search "summed up past 99999 tokens" (buffer-string)))
      ;; A program providing models tells how the backend stands, and
      ;; offers what can be done about it.
      (add-hook 'lispm-backend-status-functions
                (lambda (_name _backend) '(:state starting :message "The gateway is starting.")))
      (add-hook 'lispm-backend-action-functions
                (lambda (_name) (list (list "Set Up Gateway…" #'ignore "Set the gateway up"))))
      (run-hooks 'lispm-settings-change-hook)
      (should (string-search "The gateway is starting." (buffer-string)))
      (should (lispm-desktop-test--settings-button "Set Up Gateway…"))
      ;; The trusted skills, with what forgets them.
      ;; A skill of a file of its own, and one of a directory's SKILL.org.
      (setq lispm-trusted-skills '(("~/p/.lispm/skills/tidy.org" . "h")
                                   ("~/p/.lispm/skills/fold/SKILL.org" . "h")))
      (run-hooks 'lispm-settings-change-hook)
      (should (string-search "Projects' skills whose code runs unasked: tidy, fold." (buffer-string)))
      (dolist (file '("~/p/.lispm/skills/tidy.org" "~/p/.lispm/skills/fold/SKILL.org"))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) file)))
          (lispm-desktop-test--press "Have agents ask again")))
      (should-not lispm-trusted-skills)
      (should (string-search "you trust none yet" (buffer-string))))))

(ert-deftest lispm-desktop-test-settings-lispm-backend-older ()
  "An older LispM can draw the model panel without backend editing APIs."
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-lispm-settings
    (cl-letf (((symbol-function 'lispm-backend-api-name) nil)
              ((symbol-function 'lispm-backend-form) nil)
              ((symbol-function 'lispm-backend-remove) nil))
      (lispm-desktop-setup-settings)
      (with-current-buffer (lispm-desktop-settings-select 'lispm)
        (should (string-search "test · Anthropic-compatible · http://fake.invalid"
                               (lispm-desktop-test--settings-text)))
        (should (lispm-desktop-test--settings-button "Choose…"))
        (should-not (lispm-desktop-test--settings-help-button
                     "Change the backend agents"))
        (should-not (lispm-desktop-test--settings-help-button
                     "Add a backend:"))
        (should-not (lispm-desktop-test--settings-help-button
                     "Remove the backend agents"))))))

(ert-deftest lispm-desktop-test-settings-lispm-backend ()
  "The LispM panel says which backend agents that name no model use, and
opens its form to change or add one, or removes it once told to."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (skip-unless (require 'lispm-backend-form nil t))
  (lispm-desktop-test--with-lispm-settings
    (lispm-desktop-setup-settings)
    (with-current-buffer (lispm-desktop-settings-select 'lispm)
      (let ((text (lispm-desktop-test--settings-text)))
        (should (string-search "test · Anthropic-compatible · http://fake.invalid" text))
        (should (string-search "Other models: test-small" text)))
      ;; Change… opens the form of the backend in use.
      (let ((form nil))
        (cl-letf (((symbol-function 'lispm-desktop-form-show)
                   (lambda (_kind buffer _variable) (setq form buffer))))
          (lispm-desktop-test--press "Change…"))
        (should form)
        (with-current-buffer form
          (should (equal (lispm-ui-form-title) (lispm-desktop-tr "Backend %s" 'test)))
          (should (equal (lispm-ui-form-value 'url) "http://fake.invalid"))
          (should (eq (lispm-ui-form-value 'api) 'anthropic))
          (kill-buffer)))
      ;; Add… opens the form of a new one, its name empty.
      (let ((form nil))
        (cl-letf (((symbol-function 'lispm-desktop-form-show)
                   (lambda (_kind buffer _variable) (setq form buffer))))
          (lispm-desktop-test--press "Add…"))
        (should form)
        (with-current-buffer form
          (should (equal (lispm-ui-form-title) (lispm-desktop-tr "Add Backend")))
          (should-not (lispm-ui-form-value 'name))
          (kill-buffer)))
      ;; Remove… asks first, and takes no for an answer.
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) nil)))
        (lispm-desktop-test--press "Remove…"))
      (should (assq 'test lispm-backends))
      (setq saved nil)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
        (lispm-desktop-test--press "Remove…"))
      (should-not (assq 'test lispm-backends))
      (should (memq 'lispm-backends saved))
      ;; The active backend controls lose Change… and Remove… when there
      ;; is no selection.  Rows for individual backends still have their own.
      (should (string-search "No backend" (lispm-desktop-test--settings-text)))
      (save-excursion
        (save-restriction
          (goto-char (should (lispm-desktop-test--settings-button "Set Key…")))
          (narrow-to-region (line-beginning-position) (line-end-position))
          (should (lispm-desktop-test--settings-button "Add…"))
          (should-not (lispm-desktop-test--settings-button "Change…"))
          (should-not (lispm-desktop-test--settings-button "Remove…"))))
      (when (> (length lispm-backends) 1)
        (should (lispm-desktop-test--settings-button "Change…"))
        (should (lispm-desktop-test--settings-button "Remove…")))
      ;; With a single unchosen backend, Set Key… opens its form directly;
      ;; with no backends left at all, only Add… remains.
      (setq lispm-backends '((openai :api openai :url "https://api.openai.com/v1"
                                     :model "gpt-5.4" :key openai))
            lispm-backend nil)
      (run-hooks 'lispm-settings-change-hook)
      (let ((form nil))
        (cl-letf (((symbol-function 'lispm-desktop-form-show)
                   (lambda (_kind buffer _variable) (setq form buffer))))
          (lispm-desktop-test--press "Set Key…"))
        (should form)
        (with-current-buffer form
          (should (equal (lispm-ui-form-title) (lispm-desktop-tr "Backend %s" 'openai)))
          (kill-buffer)))
      (setq lispm-backends nil)
      (run-hooks 'lispm-settings-change-hook)
      (should-not (lispm-desktop-test--settings-button "Set Key…")))))

(ert-deftest lispm-desktop-test-settings-security ()
  "The Security panel says how LispM's password stands, offers to make or
change it and to lock the keys, and asks whether the Desktop's start needs
it."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-setup-settings)
  (let ((store nil)
        (locked nil)
        (required t)
        (asked nil)
        (changed nil)
        (lispm-auth-password-function 'desktop-password-page))
    (cl-letf (((symbol-function 'lispm-auth-store-exists-p) (lambda () store))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-change-password)
               (lambda () (push lispm-auth-password-function changed) (setq store t)))
              ((symbol-function 'lispm-auth-lock) (lambda () (setq locked t)))
              ((symbol-function 'lispm-auth-app-requires-password-p)
               (lambda (app) (push (list 'get app) asked) required))
              ((symbol-function 'lispm-auth-set-app-requires-password)
               (lambda (app value) (push (list 'set app value) asked) (setq required value))))
      ;; No store yet: the panel offers to make the password.
      (with-current-buffer (lispm-desktop-settings-select 'security)
        (should (string-search "No password is set yet" (lispm-desktop-test--settings-text)))
        (should (lispm-desktop-test--settings-button "Set Password…"))
        (should-not (lispm-desktop-test--settings-button "Lock Now")))
      ;; An open store: the panel says so, offers to change the password and
      ;; to lock the keys.  Auth owns the password page; Desktop passes no secret.
      (setq store t)
      (with-current-buffer (lispm-desktop-settings-select 'security)
        (should (string-search "open for this session" (lispm-desktop-test--settings-text)))
        (should (lispm-desktop-test--settings-button "Change Password…"))
        (lispm-desktop-test--press "Change Password…"))
      (should (equal changed '(desktop-password-page)))
      ;; Locking forgets the keys, and the panel says so.
      (setq locked nil)
      (with-current-buffer (lispm-desktop-settings-select 'security)
        (lispm-desktop-test--press "Lock Now"))
      (should locked)
      (with-current-buffer (lispm-desktop-settings-select 'security)
        (should (string-search "store is locked" (lispm-desktop-test--settings-text)))
        (should-not (lispm-desktop-test--settings-button "Lock Now")))
      ;; The Desktop's start asks for the password unless told not to.
      (with-current-buffer (lispm-desktop-settings-select 'security)
        (should (string-search "Ask for the password when the Desktop starts"
                               (lispm-desktop-test--settings-text)))
        (lispm-desktop-test--press "Ask for the password when the Desktop starts"))
      (should-not required)
      (should (member '(set desktop nil) asked)))
    ;; Auth is a system component, so Security remains visible.
    (should (assq 'settings-security (lispm-desktop-settings--categories)))))

(ert-deftest lispm-desktop-test-security-command ()
  "M-x lispm-desktop-security chooses actions in the minibuffer.
Password changes use the native minibuffer and Auth's zero-argument API.
Done and C-g leave the menu."
  (let ((store nil)
        (locked nil)
        (required t)
        (answers nil)
        (asked nil)
        (prompts nil)
        (typed nil)
        (cancel-password nil)
        (lispm-auth-password-function 'desktop-password-page)
        (quit nil))
    (cl-letf (((symbol-function 'lispm-auth-store-exists-p) (lambda () store))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) required))
              ((symbol-function 'lispm-auth-set-app-requires-password)
               (lambda (app value) (push (list 'required app value) asked) (setq required value)))
              ((symbol-function 'lispm-auth-lock)
               (lambda () (push 'lock asked) (setq locked t)))
              ((symbol-function 'lispm-desktop-auth--lock-screen) #'ignore)
              ((symbol-function 'lispm-auth-change-password)
               (lambda ()
                 (funcall lispm-auth-password-function "Current: ")
                 (funcall lispm-auth-password-function "New: " t)
                 (push 'password-change asked) (setq store t locked nil) t))
              ((symbol-function 'read-passwd)
               (lambda (prompt &optional confirm)
                 (push (list prompt confirm) typed)
                 (when cancel-password (signal 'quit nil))
                 "secret"))
              ((symbol-function 'lispm-ui-alert) (lambda (&rest _) (error "A window opened")))
              ((symbol-function 'completing-read)
               (lambda (prompt collection &rest _)
                 (push (cons prompt collection) prompts)
                 (if quit (signal 'quit nil) (prog1 (car answers) (pop answers))))))
      (let ((noninteractive nil))
        ;; Auth asks through the minibuffer without receiving a password argument.
        (setq answers '("Set Password…" "Done"))
        (lispm-desktop-security)
        (should (equal asked '(password-change)))
        (should (equal (nreverse typed) '(("Current: " nil) ("New: " t))))
        (should (eq lispm-auth-password-function 'desktop-password-page))
        ;; The first prompt says no password is set, and offers to set one.
        (should (string-search "No password is set yet" (caar (last prompts))))
        (should (member "Set Password…" (cdar (last prompts))))
        ;; The next, with the store open now, offers to change it.
        (should (member "Change Password…" (cdar prompts))))
      ;; An open store: Lock Now locks it, and the Desktop's asking is turned off.
      (setq store t locked nil required t prompts nil)
      (let ((noninteractive nil))
        (setq answers '("Lock Now" "[x] Ask for the password when the Desktop starts" "Done"))
        (lispm-desktop-security))
      (should locked)
      (should (member 'lock asked))
      (should (member '(required desktop nil) asked))
      (should (string-search "open for this session" (caar (last prompts))))
      ;; C-g in a password prompt leaves the store unchanged and the menu usable.
      (setq cancel-password t asked nil answers '("Change Password…" "Done"))
      (let ((noninteractive nil)) (lispm-desktop-security))
      (should-not asked)
      (should (eq lispm-auth-password-function 'desktop-password-page))
      ;; C-g leaves as Done does.
      (setq quit t)
      (let ((noninteractive nil))
        (should-not (lispm-desktop-security)))
      ;; A batch Emacs has no minibuffer to ask in.
      (should-error (let ((noninteractive t)) (lispm-desktop-security)) :type 'user-error)
      ;; Without LispM Auth there is nothing to offer.
      (cl-letf (((symbol-function 'lispm-desktop-auth-available-p) #'ignore))
        (should-error (let ((noninteractive nil)) (lispm-desktop-security)) :type 'user-error)))))

(provide 'lispm-desktop-test-preferences-and-agents)
;;; lispm-desktop-test-preferences-and-agents.el ends here
