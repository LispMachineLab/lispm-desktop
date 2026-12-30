;;; lispm-desktop-test-models-security-panels.el --- Models security panels tests  -*- lexical-binding: t; -*-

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

(defvar lispm-sandbox-level)
(defvar lispm-sandbox-levels)
(defvar lispm-sandbox-allowed-domains)
(defvar lispm-sandbox-srt-program)
(defvar lispm-sandbox-srt-version)
(defvar lispm-sandbox-change-hook)
(defvar lispm-sandbox-custom)
(defvar lispm-security-guard)
(defvar lispm-security-toxic-flows)

(ert-deftest lispm-desktop-test-settings-lispm-model-menu ()
  "The model's menu lists each backend's models, the one used checked, a
separator between backends, then Other Model…; choosing one has agents
use it, saved."
  (lispm-desktop-test--with-lispm-settings
    (let ((items (lispm-desktop-settings--model-items)))
      (should (member "test-model (test)" (mapcar (lambda (item) (plist-get item :label)) (remq 'separator items))))
      (should (plist-get (seq-find (lambda (item) (equal (plist-get item :label) "test-model (test)")) items)
                         :checked))
      (should (memq 'separator items))
      (should (equal (plist-get (car (last items)) :label) "Other Model…"))
      (funcall (plist-get (seq-find (lambda (item) (equal (plist-get item :label) "test-small (test)")) items)
                          :action))
      (should (equal (list lispm-backend lispm-model) '(test "test-small")))
      (should (memq 'lispm-model saved)))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " test-large ")))
      (lispm-desktop-settings--other-model))
    (should (equal lispm-model "test-large"))
    ;; One backend: its models need no name of it.
    (let ((lispm-backends (list (assq 'test lispm-backends))))
      (should (equal (mapcar (lambda (item) (plist-get item :label)) (remq 'separator (lispm-desktop-settings--model-items)))
                     '("test-model" "test-small" "test-large" "Other Model…"))))))

(ert-deftest lispm-desktop-test-settings-lispm-skill-directories ()
  "Directories of skills are added, last, and taken out via per-row Delete,
popup menu, or completion; builtin is never offered to take out, and files stay."
  (lispm-desktop-test--with-lispm-settings
    (let ((directory (file-name-as-directory (expand-file-name "skills" lispm-directory)))
          (offered nil)
          (popup-items nil))
      (make-directory directory)
      (with-temp-file (expand-file-name "tidy.org" directory) (insert "* Tidy\n"))
      (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) directory))
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _) (setq offered collection) (car collection))))
        (lispm-desktop-settings--add-skill-directory)
        (should (equal (cadr lispm-skill-directories) (abbreviate-file-name directory)))
        (with-current-buffer (lispm-desktop-settings-select 'lispm)
          (should (string-search "1 skill" (buffer-string)))
          (should (lispm-desktop-test--settings-button "Delete"))
          (should (lispm-desktop-test--settings-button "Remove…")))
        (lispm-desktop-settings--remove-skill-directory)
        (should (equal offered (list (abbreviate-file-name directory))))
        (should (equal lispm-skill-directories (list lispm-skills--builtin)))
        (should (file-exists-p (expand-file-name "tidy.org" directory)))
        ;; Re-add and remove via GUI popup menu under Remove… button.
        (lispm-desktop-settings--add-skill-directory)
        (cl-letf (((symbol-function 'lispm-desktop-settings--popup-menu-p) #'always)
                  ((symbol-function 'lispm-desktop-settings--popup-under-button)
                   (lambda (items)
                     (setq popup-items items)
                     (funcall (plist-get (car items) :action)))))
          (lispm-desktop-settings--remove-skill-directory))
        (should (equal (mapcar (lambda (it) (plist-get it :label)) popup-items)
                       (list (abbreviate-file-name directory))))
        (should (equal lispm-skill-directories (list lispm-skills--builtin)))
        ;; Re-add and remove via the row-specific Delete action.
        (lispm-desktop-settings--add-skill-directory)
        (with-current-buffer (lispm-desktop-settings-select 'lispm)
          (lispm-desktop-test--press "Take a directory out of those skills come from"))
        (should (equal lispm-skill-directories (list lispm-skills--builtin)))
        (should (file-exists-p (expand-file-name "tidy.org" directory)))))))

(ert-deftest lispm-desktop-test-settings-skills-panel ()
  "The Skills panel filters skills by tab, shows builtin labels and small app
logos for app skills without conflating user skills of the same name, shows the
selected skill's details and tools, and deletes a user skill or directory."
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-lispm-settings
    (let ((user-dir (file-name-as-directory (make-temp-file "lispm-desktop-test-skills" t))))
      (unwind-protect
          (let ((lispm-write-skill-directory user-dir)
                (lispm-skill-directories (list lispm-skills--builtin user-dir))
                (lispm-desktop-store-installed
                 '((feeds :kind skill :name "Feed Reader" :requires (elfeed))
                   (elfeed :name "Elfeed" :icon "feeds"))))
            (lispm-create-skill "my-note" "Write structured notes." "* Notes\n\nWrite them." "My Note" t)
            (lispm-desktop-setup-settings)
            (with-current-buffer (lispm-desktop-settings-select 'skills)
              (should (equal (lispm-desktop-platinum-title-text) "Agents"))
              (dolist (text '("Skills" "All" "Installed" "builtin" "App Store" "Project"
                              "my-note" "My Note" "Install…" "New…" "Open" "Delete" "Skill Directories"))
                (should (string-search text (lispm-desktop-test--settings-text))))
              ;; App Store skill resolves its required app's name and 16px icon;
              ;; a user skill sharing the same name "feeds" does not inherit store provenance.
              (let ((app-skill (list :name "feeds" :title "Feeds" :origin "App Store"
                                     :file "/tmp/store/skills/feeds.org"))
                    (user-feeds (list :name "feeds" :title "My Feeds"
                                      :file (expand-file-name "feeds.org" user-dir))))
                (should (equal (lispm-desktop-settings--skill-origin-text app-skill) "Elfeed"))
                (should (equal (lispm-desktop-settings--skill-app-icon app-skill)
                               (lispm-ui-icon "feeds")))
                (should-not (lispm-desktop-settings--skill-app-item user-feeds))
                (should-not (lispm-desktop-settings--skill-app-icon user-feeds))
                (should (equal (lispm-desktop-settings--skill-origin-text user-feeds)
                               (abbreviate-file-name user-dir))))
              ;; Builtin skill shows "builtin" as its origin.
              (should (equal (lispm-desktop-settings--skill-origin-text
                              (list :name "create-skill"
                                    :file (expand-file-name "create-skill/SKILL.org" lispm-skills--builtin)))
                             "builtin"))
              ;; Switching tabs filters skills.
              (lispm-desktop-test--press "builtin")
              (should (eq lispm-desktop-settings--skill-filter 'builtin))
              (should-not (string-search "my-note" (lispm-desktop-test--settings-text)))
              (lispm-desktop-test--press "Installed")
              (should (eq lispm-desktop-settings--skill-filter 'user))
              (should (string-search "my-note" (lispm-desktop-test--settings-text)))
              (lispm-desktop-test--press "my-note")
              (should (string-search "Write structured notes." (lispm-desktop-test--settings-text)))
              (should (lispm-desktop-test--settings-button "Delete"))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
                (lispm-desktop-test--press "Delete this skill from your skills directory"))
              (should-not (file-exists-p (expand-file-name "my-note.org" user-dir)))
              ;; Removing the non-builtin skill directory via its row Delete button in Skills panel.
              (lispm-desktop-test--press "Take a directory out of those skills come from")
              (should (equal lispm-skill-directories (list lispm-skills--builtin)))
              (should (file-directory-p user-dir))))
        (delete-directory user-dir t)))))

(ert-deftest lispm-desktop-test-settings-mcp-panel ()
  "The MCP panel lists configured MCP servers and their status, starts,
stops, edits and removes them, and toggles autostart and default permission."
  (skip-unless (image-type-available-p 'svg))
  (skip-unless (require 'lispm-backend-form nil t))
  ;; Newer Agents load the MCP form separately from the backend form.
  (unless (fboundp 'lispm-mcp-form)
    (skip-unless (or (featurep 'lispm-mcp) (locate-library "mcp")))
    (require 'lispm-config-forms))
  (lispm-desktop-test--with-lispm-settings
    (let ((lispm-mcp-servers nil)
          (lispm-mcp-autostart t)
          (started nil)
          (stopped nil))
      (cl-letf (((symbol-function 'lispm-mcp-start)
                 (lambda (&optional server) (push (or server 'all) started)))
                ((symbol-function 'lispm-mcp-stop)
                 (lambda (&optional server) (push (or server 'all) stopped))))
        (lispm-desktop-setup-settings)
        (with-current-buffer (lispm-desktop-settings-select 'mcp)
          (should (equal (lispm-desktop-platinum-title-text) "Agents"))
          (should (string-search "No MCP servers configured." (lispm-desktop-test--settings-text)))
          (let ((form nil))
            (cl-letf (((symbol-function 'lispm-desktop-form-show)
                       (lambda (_kind buffer _variable) (setq form buffer))))
              (lispm-desktop-test--press "Add…"))
            (should form)
            (with-current-buffer form
              (should (equal (lispm-ui-form-title) (lispm-tr "Add MCP Server")))
              (lispm-mcp-form--apply-preset 'peekaboo)
              (lispm-ui-form-submit)))
          (run-hooks 'lispm-settings-change-hook)
          (dolist (text '("peekaboo" "stopped" "npx -y @steipete/peekaboo mcp"
                          "on demand (search_tools)" "Start" "Change…" "Remove…"))
            (should (string-search text (lispm-desktop-test--settings-text))))
          (lispm-desktop-test--press "Start this MCP server now")
          (should (equal started '("peekaboo")))
          (lispm-desktop-test--press "Start non-deferred servers when a session opens")
          (should-not lispm-mcp-autostart)
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
            (lispm-desktop-test--press "Remove…"))
          (should-not lispm-mcp-servers))))))

(ert-deftest lispm-desktop-test-settings-sandbox-srt ()
  "The Sandbox panel says whether srt is installed, being installed, or why
it cannot be had, and that commands fail meanwhile at a level other than
None."
  (lispm-desktop-test--with-sandbox
    (should (equal (lispm-desktop-settings--sandbox-srt 'ready)
                   '("srt 0.0.81, Anthropic's sandbox runtime, is installed.")))
    (should (equal (lispm-desktop-settings--sandbox-srt nil)
                   '("Any level but None installs srt, Anthropic's sandbox runtime, with npm first.")))
    (setq lispm-sandbox-level 'middle)
    (should (equal (lispm-desktop-settings--sandbox-srt 'installing)
                   '("Installing srt 0.0.81, Anthropic's sandbox runtime, with npm…"
                     "Until it runs, agents' commands fail rather than run unconfined.")))
    (should (equal (car (lispm-desktop-settings--sandbox-srt
                         '(failed . "srt could not be installed: npm error network unreachable.\n")))
                   "Sandbox unavailable: srt could not be installed: npm error network unreachable."))
    (let ((lispm-sandbox-srt-program "/opt/srt/bin/srt"))
      (should (equal (lispm-desktop-settings--sandbox-srt 'ready)
                     '("srt, Anthropic's sandbox runtime, runs from /opt/srt/bin/srt."))))))

(ert-deftest lispm-desktop-test-settings-wrap ()
  "A remark wraps between words to the pane; a word wider than the pane is
cut short, an ellipsis ending it."
  (let ((width (lispm-ui-text-width "aaaa bbbb" 'shadow)))
    (should (equal (lispm-desktop-settings--wrap "aaaa bbbb cccc  dd\n" width) '("aaaa bbbb" "cccc dd")))
    (pcase-let ((`(,first ,long ,last) (lispm-desktop-settings--wrap
                                        (concat "aaaa " (make-string 40 ?x) " dd") width)))
      (should (equal (list first last) '("aaaa" "dd")))
      (should (string-suffix-p "…" long))
      (should (<= (lispm-ui-text-width long 'shadow) width)))))

(ert-deftest lispm-desktop-test-settings-sandbox-domains ()
  "The domains sandboxed commands may reach are kept as typed, separated by
commas; one srt cannot allow is refused, and nothing is kept."
  (lispm-desktop-test--with-sandbox
    (let ((saved nil)
          (answer nil))
      (cl-letf (((symbol-function 'customize-save-variable)
                 (lambda (variable value) (push (cons variable value) saved)))
                ((symbol-function 'read-string) (lambda (&rest _) answer)))
        (setq answer "example.com, *.example.org api.example.net:443,localhost")
        (lispm-desktop-settings--sandbox-domains)
        (should (equal (car saved) '(lispm-sandbox-allowed-domains
                                     "example.com" "*.example.org" "api.example.net:443" "localhost")))
        (dolist (wrong '("*" "*.com" "https://example.com" "example.com/path" "example"))
          (setq saved nil answer (concat "example.com, " wrong))
          (should-error (lispm-desktop-settings--sandbox-domains) :type 'user-error)
          (should-not saved))
        (setq answer "")
        (lispm-desktop-settings--sandbox-domains)
        (should (equal (car saved) '(lispm-sandbox-allowed-domains)))))))

(defun lispm-desktop-test--settings-button (label)
  "Return the first button of the current panel whose label holds LABEL."
  (let ((button (next-button (point-min))))
    (while (and button (not (string-search label (or (get-text-property (button-start button)
                                                                         'lispm-ui-label)
                                                      (button-label button)))))
      (setq button (next-button (button-end button))))
    button))

(defun lispm-desktop-test--settings-help-button (text)
  "Return the first button of the current panel whose help holds TEXT."
  (let ((position (point-min))
        button)
    (while (and (setq position (next-button position)) (not button))
      (when (string-search text (or (get-text-property position 'help-echo) ""))
        (setq button position))
      (setq position (button-end position)))
    button))

(defun lispm-desktop-test--settings-text ()
  "Return the current panel's text, and the labels its images draw: the
group boxes' titles and the push buttons'."
  (concat (buffer-string) " "
          (mapconcat #'identity
                     (delq nil (mapcar (lambda (position)
                                         (get-text-property position 'lispm-ui-label))
                                       (number-sequence (point-min) (1- (point-max)))))
                     " ")))

(defun lispm-desktop-test--radio-on-p (label)
  "Return non-nil when the radio button LABEL of the current panel is on."
  (equal (get-text-property (button-start (lispm-desktop-test--settings-button label))
                            'lispm-ui-plain)
         (lispm-ui-image-of (lispm-ui-radio t nil nil))))

(defun lispm-desktop-test--check-box-on-p (label)
  "Return non-nil when the enabled check box LABEL of the current panel is checked."
  (when-let* ((button (lispm-desktop-test--settings-button label)))
    (equal (get-text-property (button-start button) 'lispm-ui-plain)
           (lispm-ui-image-of (lispm-ui-check-box t nil nil 2)))))

(ert-deftest lispm-desktop-test-settings-sandbox-panel ()
  "The Sandbox panel offers the four levels with what each allows; choosing
one sets it for later starts too.  A level chosen elsewhere, srt's
installation and the domains show as they change."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-sandbox
    (let ((lispm-desktop-finder-folders nil)
          (enable-theme-functions nil)
          (lispm-desktop-update-changed-hook nil)
          (lispm-desktop-startup-changed-hook nil))
      (lispm-desktop-setup-settings)
      (with-current-buffer (lispm-desktop-settings-select 'sandbox)
        (should (equal (lispm-desktop-platinum-title-text) "Agents"))
        (dolist (text '("Sandbox Level" "No sandbox." "Reads all but secrets; reaches package registries."
                        "Reaches only allowed domains." "Reads only the project; no network."
                        "Any level but None installs srt" "Allowed Domains" "None." "Change…"))
          (should (string-search text (lispm-desktop-test--settings-text))))
        (dolist (level '("None" "Low" "Middle" "High"))
          (should (lispm-desktop-test--settings-button level)))
        ;; LispM Agent 0.3.0 has no level Custom.
        (should-not (lispm-desktop-test--settings-button "Custom"))
        (should (lispm-desktop-test--radio-on-p "None"))
        (button-activate (lispm-desktop-test--settings-button "High"))
        (should (equal chosen '((high t))))
        (should (lispm-desktop-test--radio-on-p "High"))
        (should-not (lispm-desktop-test--radio-on-p "None"))
        (should (string-search "fail rather than run unconfined" (buffer-string)))
        ;; /sandbox in a chat, then srt failing and installed again.
        (setq lispm-sandbox-level 'low)
        (run-hooks 'lispm-sandbox-change-hook)
        (should (lispm-desktop-test--radio-on-p "Low"))
        (should-not (lispm-desktop-test--radio-on-p "High"))
        (setq status '(failed . "srt could not be installed: it needs npm"))
        (run-hooks 'lispm-sandbox-change-hook)
        (should (string-search "Sandbox unavailable: srt could not be installed: it needs npm."
                               (buffer-string)))
        (button-activate (lispm-desktop-test--settings-button "Try Again"))
        (should (string-search "Installing srt 0.0.81" (buffer-string)))
        (setq status 'ready)
        (run-hooks 'lispm-sandbox-change-hook)
        (should-not (string-search "fail rather than run unconfined" (buffer-string)))
        (should-not (lispm-desktop-test--settings-button "Try Again"))
        (setq lispm-sandbox-allowed-domains '("example.com" "*.example.org"))
        (run-hooks 'lispm-sandbox-change-hook)
        (should (string-search "example.com, *.example.org" (buffer-string)))))))

(ert-deftest lispm-desktop-test-settings-sandbox-entries ()
  "A rule's entries show as many as fit, then how many more there are."
  (should (equal (lispm-desktop-settings--sandbox-entries nil 30) "none"))
  (let ((entries '("aaaa" "bbbb" "cccc" "dddd")))
    (should (equal (lispm-desktop-settings--sandbox-entries entries 30) "aaaa, bbbb, cccc, dddd"))
    (should (equal (lispm-desktop-settings--sandbox-entries entries 21) "aaaa, bbbb and 2 more"))
    (should (equal (lispm-desktop-settings--sandbox-entries entries 15) "aaaa and 3 more"))
    (should (equal (lispm-desktop-settings--sandbox-entries entries 10) "aaaa and …"))))

(ert-deftest lispm-desktop-test-settings-sandbox-custom-rules ()
  "A rule of the level Custom changes, the others kept: Middle's while the
user has none.  Files are separated by commas alone; domains are checked,
and every domain may be denied but not allowed.  Starting from a level's
rules replaces the user's own only once they say so."
  (lispm-desktop-test--with-sandbox
    (let ((answer nil) (replace nil) (asked nil))
      (cl-letf (((symbol-function 'customize-save-variable) (lambda (variable value) (set variable value)))
                ((symbol-function 'read-string) (lambda (&rest _) answer))
                ((symbol-function 'lispm-ui-alert) (lambda (&rest _) (setq asked t) replace)))
        (should (equal (lispm-desktop-settings--sandbox-description 'high) "Reads only the project; no network."))
        (cl-letf (((symbol-function 'lispm-sandbox-level-description)
                   (lambda (&optional level) (format "%s, said from its rules" level))))
          (should (equal (lispm-desktop-settings--sandbox-description 'custom) "Custom, said from its rules.")))
        (lispm-desktop-settings--sandbox-rule :pty t)
        (should (equal lispm-sandbox-custom '(:deny-read ("~/.ssh") :allow-write (".") :pty t)))
        (setq answer " ~/Library/Application Support/x ,, /tmp/a,b ")
        (lispm-desktop-settings--sandbox-change-list :allow-write)
        (should (equal lispm-sandbox-custom '(:deny-read ("~/.ssh")
                                              :allow-write ("~/Library/Application Support/x" "/tmp/a" "b")
                                              :pty t)))
        (setq answer "example.com *.example.org")
        (lispm-desktop-settings--sandbox-change-list :allowed-domains)
        (should (equal (plist-get lispm-sandbox-custom :allowed-domains) '("example.com" "*.example.org")))
        (setq answer "*")
        (should-error (lispm-desktop-settings--sandbox-change-list :allowed-domains) :type 'user-error)
        (lispm-desktop-settings--sandbox-change-list :denied-domains)
        (should (equal (plist-get lispm-sandbox-custom :denied-domains) '("*")))
        (lispm-desktop-settings--sandbox-start-from 'low)
        (should asked)
        (should (plist-get lispm-sandbox-custom :pty))
        (setq replace t)
        (lispm-desktop-settings--sandbox-start-from 'low)
        (should (equal lispm-sandbox-custom (lispm-sandbox-rules 'low)))
        (setq lispm-sandbox-custom nil asked nil)
        (lispm-desktop-settings--sandbox-start-from 'high)
        (should-not asked)
        (should (equal lispm-sandbox-custom (lispm-sandbox-rules 'high)))))))

(ert-deftest lispm-desktop-test-alert-explicit-approval ()
  "Cancellation never approves an application prompt or saves Custom rules.
Exercise the popup dispatcher, including older UIs requiring non-nil answers."
  (lispm-desktop-test--with-sandbox
    (setq lispm-sandbox-custom '(:pty t))
    (lispm-desktop-test--with-alert-keys
      (let ((lispm-ui-alert-function #'lispm-ui-alert-default)
            (frame (selected-frame))
            (win (selected-window))
            (old (frame-parameter nil 'lispm-ui-popup-buttons))
            (saved nil))
        (unwind-protect
            (cl-letf (((symbol-function 'lispm-ui-alert-open)
                       (lambda (_icon _message buttons &optional _detail)
                         ;; Place Cancel at column 1, the default at column 2.
                         (set-frame-parameter
                          frame 'lispm-ui-popup-buttons
                          (cl-loop for (label id role) in buttons
                                   collect (list label id role (if (eq role 'cancel) 1 2) 1 1)))
                         frame))
                      ((symbol-function 'lispm-desktop-settings--save)
                       (lambda (key value) (push (list key value) saved))))
              (cl-flet ((click (x)
                          (list (list 'down-mouse-1 (list win 1 (cons x 1) 0))
                                (list 'mouse-1 (list win 1 (cons x 1) 1))))
                        (ask (events)
                          (let ((unread-command-events (append events '(return))))
                            (prog1 (lispm-desktop-app-ui-ask "Continue?")
                              (should (equal unread-command-events '(return))))))
                        (replace-rules (events)
                          (let ((unread-command-events (append events '(return))))
                            (setq saved nil)
                            (lispm-desktop-settings--sandbox-start-from 'low)
                            (should (equal unread-command-events '(return)))
                            saved)))
                (dolist (events (list '(escape) '(7) (click 1)))
                  (should-not (ask events))
                  (should-not (replace-rules events)))
                (dolist (events '((?n) (?N) (backtab 32)))
                  (should-not (ask events)))
                (should-not (replace-rules '(tab 32)))
                (dolist (events (list '(return) (click 2)))
                  (should (ask events))
                  (should (equal (replace-rules events)
                                 (list (list 'lispm-sandbox-custom (lispm-sandbox-rules 'low))))))
                (should (ask '(?y)))
                (should (ask '(?Y)))
                (should draws)))
          (set-frame-parameter frame 'lispm-ui-popup-buttons old))))))

(ert-deftest lispm-desktop-test-settings-sandbox-custom-panel ()
  "With LispM Agent 0.4.0, Custom is a fifth level.  While it is chosen its
rules show, each with what changes it, and what is wrong with them."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-sandbox
    (let ((lispm-sandbox-levels (append lispm-sandbox-levels '((custom . "your own rules"))))
          (lispm-desktop-finder-folders nil)
          (enable-theme-functions nil)
          (lispm-desktop-update-changed-hook nil)
          (lispm-desktop-startup-changed-hook nil))
      (cl-letf (((symbol-function 'customize-save-variable)
                 (lambda (variable value) (set variable value) (run-hooks 'lispm-sandbox-change-hook)))
                ((symbol-function 'lispm-sandbox-customize) #'ignore))
        (lispm-desktop-setup-settings)
        (with-current-buffer (lispm-desktop-settings-select 'sandbox)
          (should-not (string-search "Custom Rules" (lispm-desktop-test--settings-text)))
          (button-activate (lispm-desktop-test--settings-button "Custom"))
          (should (equal chosen '((custom t))))
          (should (lispm-desktop-test--radio-on-p "Custom"))
          (let ((text (lispm-desktop-test--settings-text)))
            (dolist (part '("Your own rules." "Custom Rules" "Start from:" "Not readable: ~/.ssh"
                            "Writable: the project" "Refused domains: none" "Unix sockets: none"
                            "Serve on local ports" "Customize…"))
              (should (string-search part text)))
            (should (eq (and (string-search "Caution: the applications" text) t)
                        (eq system-type 'darwin))))
          (button-activate (lispm-desktop-test--settings-button "Serve on local ports"))
          (should (equal lispm-sandbox-custom '(:deny-read ("~/.ssh") :allow-write (".") :local-binding t)))
          (setq lispm-sandbox-custom (append lispm-sandbox-custom '(:wrong t)))
          (run-hooks 'lispm-sandbox-change-hook)
          (should (string-search "Sandbox unavailable: :wrong is no sandbox rule." (buffer-string)))
          (setq lispm-sandbox-level 'high)
          (run-hooks 'lispm-sandbox-change-hook)
          (should-not (string-search "Custom Rules" (lispm-desktop-test--settings-text))))))))

(ert-deftest lispm-desktop-test-settings-sandbox-security-guard ()
  "When `lispm-security-guard' is installed, the Sandbox panel displays the
subordinate Tool Call Guard and toxic-flow checkboxes, reflects inactive
state at None and active state at Low, and saves toggles cleanly."
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-sandbox
    (let ((lispm-desktop-finder-folders nil)
          (enable-theme-functions nil)
          (lispm-desktop-update-changed-hook nil)
          (lispm-desktop-startup-changed-hook nil)
          (lispm-security-guard 'sandbox)
          (lispm-security-toxic-flows t)
          (saved nil)
          (guard-label "Check MCP server tool pins and changes")
          (flow-label "Ask before outbound calls after reading untrusted and private data"))
      (cl-letf (((symbol-function 'lispm-desktop-settings--sandbox-guard-p) #'always)
                ((symbol-function 'lispm-security-guard-active-p)
                 (lambda ()
                   (pcase lispm-security-guard
                     ('nil nil)
                     ('sandbox (not (eq lispm-sandbox-level 'none)))
                     (_ t))))
                ((symbol-function 'customize-save-variable)
                 (lambda (variable value &rest _)
                   (push (cons variable value) saved)
                   (set variable value))))
        (lispm-desktop-setup-settings)
        (with-current-buffer (lispm-desktop-settings-select 'sandbox)
          ;; At `none' with default `sandbox': guard is unchecked and child flow option is disabled.
          (let ((text (lispm-desktop-test--settings-text)))
            (should (string-search "Tool Call Guard" text))
            (should (string-search guard-label text))
            (should (string-search flow-label text)))
          (should (lispm-desktop-test--settings-button guard-label))
          (should-not (lispm-desktop-test--check-box-on-p guard-label))
          (should-not (lispm-desktop-test--settings-button flow-label))
          ;; Switching Sandbox Level to `Low' activates both checkboxes immediately.
          (button-activate (lispm-desktop-test--settings-button "Low"))
          (should (eq lispm-sandbox-level 'low))
          (should (lispm-desktop-test--check-box-on-p guard-label))
          (should (lispm-desktop-test--settings-button flow-label))
          (should (lispm-desktop-test--check-box-on-p flow-label))
          ;; Toggling child toxic-flows checkbox saves cleanly while keeping guard active.
          (button-activate (lispm-desktop-test--settings-button flow-label))
          (should (equal (car saved) '(lispm-security-toxic-flows . nil)))
          (should-not (lispm-desktop-test--check-box-on-p flow-label))
          (button-activate (lispm-desktop-test--settings-button flow-label))
          (should (equal (car saved) '(lispm-security-toxic-flows . t)))
          (should (lispm-desktop-test--check-box-on-p flow-label))
          ;; Toggling guard off at `Low' sets `lispm-security-guard' to nil and disables child.
          (button-activate (lispm-desktop-test--settings-button guard-label))
          (should (equal (car saved) '(lispm-security-guard . nil)))
          (should-not (lispm-desktop-test--check-box-on-p guard-label))
          (should-not (lispm-desktop-test--settings-button flow-label))
          ;; Toggling guard back on at `Low' restores `sandbox'.
          (button-activate (lispm-desktop-test--settings-button guard-label))
          (should (equal (car saved) '(lispm-security-guard . sandbox)))
          (should (lispm-desktop-test--check-box-on-p guard-label))
          ;; Switching to `None' deactivates `sandbox'; clicking guard overrides to `t'.
          (button-activate (lispm-desktop-test--settings-button "None"))
          (should-not (lispm-desktop-test--check-box-on-p guard-label))
          (button-activate (lispm-desktop-test--settings-button guard-label))
          (should (equal (car saved) '(lispm-security-guard . t)))
          (should (lispm-desktop-test--check-box-on-p guard-label))
          (should (lispm-desktop-test--check-box-on-p flow-label))
          (button-activate (lispm-desktop-test--settings-button guard-label))
          (should (equal (car saved) '(lispm-security-guard . sandbox)))
          (should-not (lispm-desktop-test--check-box-on-p guard-label)))))))

(ert-deftest lispm-desktop-test-control-panels-folder ()
  "The Control Panels folder is a Finder folder of a control panel each, a
category of settings: opening an item opens its control panel, which can
have an alias on the desktop, and nothing is made, renamed or thrown
away there."
  (let ((opened nil)
        (lispm-desktop-finder-folders nil))
    (setf (alist-get 'control-panels lispm-desktop-finder-folders)
          '(:title "Control Panels" :icon "control-panels" :items lispm-desktop-settings--folder-items))
    (cl-letf (((symbol-function 'lispm-desktop-settings-show-category) (lambda (category) (setq opened category)))
              ((symbol-function 'lispm-desktop-finder--render) #'ignore))
      (lispm-desktop-finder--go 'control-panels)
      (with-current-buffer (lispm-desktop-finder--buffer)
        (let ((names (mapcar #'car lispm-desktop-finder--items)))
          (should (member "Appearance" names))
          (should (member "System" names))
          (should-not (member "Keyboard" names)))
        (should (equal (lispm-desktop-finder--icon-name lispm-desktop-finder--directory
                                                        (assoc "General" lispm-desktop-finder--items))
                       "language-32"))
        (should (eq (lispm-desktop-finder--app "System") 'settings-system))
        (should (equal (lispm-desktop-finder--title lispm-desktop-finder--directory) "Control Panels"))
        (should-not (lispm-desktop-finder-real-p))
        (should-not (lispm-desktop-finder--parent lispm-desktop-finder--directory))
        (setq lispm-desktop-finder--selected "Appearance")
        (should-not (lispm-desktop-finder-trash-p)))
      (lispm-desktop-finder-open)
      (should (eq opened 'settings-appearance))
      (should-error (lispm-desktop-finder-new-folder "x") :type 'user-error)
      (should-error (lispm-desktop-finder-move-to-trash) :type 'user-error)
      (lispm-desktop-finder--go temporary-file-directory)
      (should (lispm-desktop-finder-real-p)))))

(ert-deftest lispm-desktop-test-control-panels-folder-language ()
  "The Control Panels folder reads its items again in another language.
Their names are translated, and with them the icons and actions read: an
item read in the language spoken before names no item now, and is given
the document icon rather than none, which no file draws.  The German is
stubbed, so the test rests on no catalog."
  (let ((lispm-desktop-finder-folders nil)
        (lispm-desktop-language 'en-US))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-tr)
                   (lambda (message &rest args)
                     (apply #'format
                            (if (and (eq lispm-desktop-language 'de)
                                     (equal message "General"))
                                "Allgemein"
                              message)
                            args))))
          (setf (alist-get 'control-panels lispm-desktop-finder-folders)
                '(:title "Control Panels" :icon "control-panels" :items lispm-desktop-settings--folder-items))
          (cl-letf (((symbol-function 'lispm-desktop-finder--render) #'ignore))
            (lispm-desktop-finder--go 'control-panels)
            (with-current-buffer (lispm-desktop-finder--buffer)
              (should (member "General" (mapcar #'car lispm-desktop-finder--items)))
              (should (equal (lispm-desktop-finder--icon-name lispm-desktop-finder--directory
                                                              (assoc "General" lispm-desktop-finder--items))
                             "language-32"))))
          (let ((lispm-desktop-language 'de))
            (with-current-buffer (lispm-desktop-finder--buffer)
              (should (equal (lispm-desktop-finder--icon-name lispm-desktop-finder--directory '("General"))
                             "document-32"))
              (lispm-desktop-finder--read-again)
              (let ((item (assoc "Allgemein" lispm-desktop-finder--items)))
                (should item)
                (should (equal (lispm-desktop-finder--icon-name lispm-desktop-finder--directory item)
                               "language-32"))))))
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-finder-selection-in-another-language ()
  "The item selected in a virtual folder stays selected in another language.
Its name changes and its place in the folder changes, but the application
it is does not: the item is found again by that."
  (let ((lispm-desktop-finder-folders nil)
        (lispm-desktop-language 'en-US))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-tr)
                   (lambda (message &rest args)
                     (apply #'format
                            (if (and (eq lispm-desktop-language 'de)
                                     (equal message "Alpha"))
                                "Zulu"
                              message)
                            args))))
          (setf (alist-get 'test lispm-desktop-finder-folders)
                (list :title "Test" :icon "folder"
                      :items (lambda ()
                               (list (list (lispm-desktop-tr "Alpha") "alpha-32" #'ignore nil 'alpha)
                                     (list (lispm-desktop-tr "Beta") "beta-32" #'ignore nil 'beta)))))
          (cl-letf (((symbol-function 'lispm-desktop-finder--render) #'ignore))
            (lispm-desktop-finder--go 'test nil "Alpha")
            (with-current-buffer (lispm-desktop-finder--buffer)
              (should (equal lispm-desktop-finder--selected "Alpha"))
              (should (eq lispm-desktop-finder--selected-app 'alpha))
              (let ((lispm-desktop-language 'de))
                (lispm-desktop-finder--read-again)
                (should (equal (mapcar #'car lispm-desktop-finder--items) '("Beta" "Zulu")))
                (should (equal lispm-desktop-finder--selected "Zulu"))
                (should (eq lispm-desktop-finder--selected-app 'alpha))
                (should (equal (lispm-desktop-finder--icon-name
                                lispm-desktop-finder--directory
                                (assoc "Zulu" lispm-desktop-finder--items))
                               "alpha-32"))))))
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-finder-icons-read-once ()
  "A virtual folder's items are read once for a drawing, not once an icon."
  (let ((lispm-desktop-finder-folders nil)
        (reads 0))
    (unwind-protect
        (progn
          (setf (alist-get 'test lispm-desktop-finder-folders)
                (list :title "Test" :icon "folder"
                      :items (lambda ()
                               (cl-incf reads)
                               (list (list "One" "one-32" #'ignore nil 'one)
                                     (list "Two" "two-32" #'ignore nil 'two)))))
          (cl-letf (((symbol-function 'lispm-desktop-finder--render) #'ignore))
            (lispm-desktop-finder--go 'test)
            (with-current-buffer (lispm-desktop-finder--buffer)
              (should (= reads 1))
              (dolist (item lispm-desktop-finder--items)
                (should (member (lispm-desktop-finder--icon-name lispm-desktop-finder--directory item)
                                '("one-32" "two-32"))))
              (should (= reads 1))
              (lispm-desktop-finder--read-again)
              (should (= reads 2)))))
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-finder-render-reads-again ()
  "Drawing a folder LispM makes reads its items again, in the language spoken.
The item selected is found again by its application when the language has
renamed it, so the folder drawn after a language change is not left empty."
  (let ((lispm-desktop-finder-folders nil)
        (lispm-desktop-language 'en-US)
        (reads 0))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-tr)
                   (lambda (message &rest args)
                     (apply #'format
                            (if (and (eq lispm-desktop-language 'de)
                                     (equal message "Alpha"))
                                "Zulu"
                              message)
                            args))))
          (setf (alist-get 'test lispm-desktop-finder-folders)
                (list :title "Test" :icon "folder"
                      :items (lambda ()
                               (cl-incf reads)
                               (list (list (lispm-desktop-tr "Alpha") "alpha-32" #'ignore nil 'alpha)
                                     (list (lispm-desktop-tr "Beta") "beta-32" #'ignore nil 'beta)))))
          (cl-letf (((symbol-function 'lispm-desktop-finder--render) #'ignore))
            (lispm-desktop-finder--go 'test nil "Alpha"))
          (should (= reads 1))
          (set-window-buffer (selected-window) (lispm-desktop-finder--buffer))
          (let ((lispm-desktop-language 'de)
                (lispm-desktop-platinum-window-title nil)
                (lispm-desktop-platinum-window-icon nil))
            (cl-letf (((symbol-function 'lispm-desktop-tty-p) (lambda (&rest _) t))
                      ((symbol-function 'lispm-desktop-finder--text-items) (lambda (&rest _) 1))
                      ((symbol-function 'lispm-desktop-tty-images-show) #'ignore)
                      ((symbol-function 'lispm-ui-icon) (lambda (&rest _) "icon")))
              (lispm-desktop-finder--render)))
          (with-current-buffer (lispm-desktop-finder--buffer)
            (should (= reads 2))
            (should (equal (mapcar #'car lispm-desktop-finder--items) '("Beta" "Zulu")))
            (should (equal lispm-desktop-finder--selected "Zulu"))
            (should (eq lispm-desktop-finder--selected-app 'alpha))))
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-finder-language-hook ()
  "Setting up the Finder draws it again when the language changes.
Drawing a folder LispM makes reads its items again, see
`lispm-desktop-finder--read-again', so the drawing is in the language
spoken now."
  (let ((window-selection-change-functions nil)
        (lispm-desktop-look-changed-hook nil)
        (lispm-desktop-language-changed-hook nil))
    (lispm-desktop-setup-finder)
    (should (memq #'lispm-desktop-finder--render lispm-desktop-language-changed-hook))
    (should (memq #'lispm-desktop-finder--render lispm-desktop-look-changed-hook))))

(ert-deftest lispm-desktop-test-about-names-gnu-emacs ()
  "About LispM names the GNU Emacs it runs on and the GNU GPL it is free
software under; Licence shows the licence in the editor, OK nothing."
  (let ((alerts nil) (choice 'ok) (shown nil)
        (lispm-desktop-platinum-licence-function #'lispm-desktop-apps-show-licence))
    (cl-letf (((symbol-function 'lispm-ui-alert)
               (lambda (_icon _message buttons detail) (push (list buttons detail) alerts) choice))
              ((symbol-function 'lispm-desktop-apps-activate) (lambda (app) (push app shown)))
              ((symbol-function 'describe-copying) (lambda () (push 'copying shown))))
      (lispm-desktop-platinum-about)
      (let ((detail (nth 1 (car alerts))))
        (should (string-search (format "GNU Emacs %s" emacs-version) detail))
        (should (string-search "GNU General Public License" detail)))
      (should (equal (mapcar #'cadr (nth 0 (car alerts))) '(licence ok)))
      (should-not shown)
      (setq choice 'licence)
      (lispm-desktop-platinum-about)
      (should (equal shown '(copying editor))))))

(ert-deftest lispm-desktop-test-settings-in-menus ()
  "The λ menu's Control Panels opens each control panel; the Application
menu lists a control panel while its window is open, and its menus are
its own, its View menu its own panels."
  (let ((settings (seq-find (lambda (item) (and (consp item) (equal (plist-get item :label) "Control Panels")))
                            (lispm-desktop-lambda-items))))
    (should settings)
    (let ((labels (mapcar (lambda (item) (plist-get item :label)) (funcall (plist-get settings :submenu)))))
      (should (member "Appearance" labels))
      (should (member "System" labels))
      (should-not (member "Kernel" labels))))
  (let ((lispm-desktop-apps lispm-desktop-apps))
    (lispm-desktop-settings--define-apps)
    (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
      (cl-letf (((symbol-function 'lispm-desktop-settings-open-p) #'ignore))
        (should-not (member "System" (mapcar (lambda (item) (plist-get item :label))
                                             (lispm-desktop-apps-application-items)))))
      (cl-letf (((symbol-function 'lispm-desktop-settings-open-p) #'always))
        (should (member "System" (mapcar (lambda (item) (plist-get item :label))
                                         (lispm-desktop-apps-application-items))))))
    (cl-letf (((symbol-function 'lispm-desktop-settings--fill) #'ignore))
      (let* ((menus (funcall (plist-get (alist-get 'settings-system lispm-desktop-apps) :menus)))
             (view (funcall (nth 2 (assq 'lispm-desktop-settings-view menus)))))
        (should (equal (mapcar (lambda (item) (plist-get item :label)) view)
                       '("Kernel" "Software Update")))))))

(provide 'lispm-desktop-test-models-security-panels)
;;; lispm-desktop-test-models-security-panels.el ends here
