;;; lispm-desktop-test-desktop-skills.el --- Desktop skills tests  -*- lexical-binding: t; -*-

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

(defvar load)
(defvar lispm-auth-password-function)
(defvar lispm-sandbox-level)
(defvar lispm-sandbox-levels)
(defvar lispm-sandbox-allowed-domains)
(defvar lispm-sandbox-srt-program)
(defvar lispm-sandbox-srt-version)
(defvar lispm-sandbox-change-hook)
(defvar lispm-sandbox-custom)

;;;; The desktop's own skills

(defun lispm-desktop-test--system-skill (name)
  "Return the file of the desktop's skill NAME."
  (expand-file-name (format "%s.org" name) lispm-desktop-skill-directory))

(defun lispm-desktop-test--skill-forms (file)
  "Return the forms of the code of the skill FILE, read, not evaluated."
  (mapcan (pcase-lambda (`(,_ ,code ,load))
            (when load
              (with-temp-buffer
                (insert code)
                (goto-char (point-min))
                (let ((forms nil))
                  (while (progn (forward-comment (buffer-size)) (not (eobp)))
                    (push (read (current-buffer)) forms))
                  (nreverse forms)))))
          (lispm-desktop-catalog-skill-blocks (lispm-desktop-test--text-of file))))

(defun lispm-desktop-test--load-system-skill (name)
  "Evaluate the code of the desktop's skill NAME, as LispM loads it."
  (require 'lispm-tools)
  (dolist (form (lispm-desktop-test--skill-forms (lispm-desktop-test--system-skill name)))
    (eval form t)))

(defun lispm-desktop-test--arguments (tool args)
  "Return ARGS of the tool TOOL as LispM passes them: nil for each
optional one left out."
  (append args (make-list (- (length (lispm-tool-params (lispm-get-tool tool))) (length args)) nil)))

(defun lispm-desktop-test--call (tool &rest args)
  "Call the tool TOOL with ARGS; its result."
  (apply (lispm-tool-function (lispm-get-tool tool)) (lispm-desktop-test--arguments tool args)))

(defun lispm-desktop-test--call-async (tool &rest args)
  "Call the asynchronous tool TOOL with ARGS; once it is done, its result
and whether it failed, as a list."
  (let ((result nil))
    (apply (lispm-tool-function (lispm-get-tool tool))
           (lambda (value &optional failed) (setq result (list value failed)))
           (lispm-desktop-test--arguments tool args))
    (with-timeout (10 (error "%s did not end" tool))
      (while (not result)
        (accept-process-output nil 0.05)))
    result))

(ert-deftest lispm-desktop-test-system-skills-read ()
  "Each of the desktop's skills reads as a catalog's skill must: its title
and description a line each, its code whole.  Each tool is a literal
`lispm-deftool' at the top of its code, its name and description written
out, so that LispM Agent indexes it without evaluating anything; no two
skills define a tool or a function of the same name."
  (let ((tools nil) (functions nil))
    (dolist (name '("desktop" "settings" "app-store" "automation"))
      (let ((text (lispm-desktop-test--text-of (lispm-desktop-test--system-skill name))))
        (should (equal (list name (lispm-desktop-catalog--skill-text-problems text name)) (list name nil)))
        (dolist (form (lispm-desktop-test--skill-forms (lispm-desktop-test--system-skill name)))
          (pcase form
            (`(lispm-deftool ,tool ,params ,doc . ,_)
             (should (and (symbolp tool) (listp params) (stringp doc)))
             (push tool tools))
            ;; A definition of its own; a bare (defvar NAME) only declares.
            (`(,(or 'defun 'defconst) ,symbol . ,_) (push symbol functions))
            (`(defvar ,symbol ,_ . ,_) (push symbol functions))))))
    (should (equal (length tools) (length (seq-uniq tools))))
    (should (equal (length functions) (length (seq-uniq functions))))
    (dolist (tool '(desktop_apps desktop_open desktop_folder desktop_windows desktop_window desktop_hide
                    desktop_trash desktop_screenshot settings_get settings_show settings_set settings_lower_sandbox
                    store_search store_item store_show store_check store_install store_update store_uninstall))
      (should (memq tool tools)))))

;; Asked in Focus Mode to bring the desktop back, LispM's agent opened the
;; desktop under it and said it was in front.
(ert-deftest lispm-desktop-test-lispm-terminal-leave-soon ()
  "Focus Mode entered from the desktop leaves once the tool call is over,
as C-c C-q leaves it; with none open, nothing is done."
  (let ((soon nil)
        (lispm-desktop-lispm-terminal--frame nil))
    (cl-letf (((symbol-function 'lispm-terminal-soon) (lambda (function) (push function soon)))
              ((symbol-function 'frame-live-p) (lambda (frame) (eq frame 'focus))))
      (should-not (lispm-desktop-lispm-terminal-leave-soon))
      (should-not soon)
      (setq lispm-desktop-lispm-terminal--frame 'focus)
      (should (lispm-desktop-lispm-terminal-leave-soon))
      (should (equal soon '(lispm-terminal-quit))))))

(ert-deftest lispm-desktop-test-system-skill-desktop ()
  "The desktop's skill's tools list the applications and open one, show a
folder, list the windows and raise one, hide and show the desktop, and
move a file to the Trash, which alone writes."
  (lispm-desktop-test--load-system-skill "desktop")
  (let* ((directory (file-name-as-directory (make-temp-file "lispm-desktop-test-folder" t)))
         (default-directory directory)
         ;; One the App Store opens by its command, its window closed: its
         ;; :visible lists it in the Application menu only while open.
         ;; One that cannot run here, and one of the App Store's whose
         ;; library says it cannot.
         (lispm-desktop-apps (append lispm-desktop-apps
                                     `((feeds :name "Feeds" :store t :activate ignore :visible ,#'ignore
                                              :listed-while-open t)
                                       (gone :name "Gone" :activate ignore :visible ,#'ignore)
                                       (lib :name "Lib" :store t :activate ignore :visible ,#'ignore))))
         (lispm-desktop-app-window--frames nil)
         (lispm-desktop-finder-folders '((applications :title "Applications")))
         (hidden nil)
         (focus nil)
         (done nil))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-apps-activate) (lambda (app) (push (list 'activate app) done)))
                  ((symbol-function 'lispm-desktop-lispm-terminal-leave-soon) (lambda () focus))
                  ((symbol-function 'lispm-desktop-finder-open-directory) (lambda (dir) (push (list 'folder dir) done)))
                  ((symbol-function 'lispm-desktop-open-trash) (lambda () (push '(trash) done)))
                  ((symbol-function 'lispm-desktop-apps-hidden-p) (lambda (&rest _) hidden))
                  ((symbol-function 'lispm-desktop-hide-desktop) (lambda () (setq hidden t)))
                  ((symbol-function 'lispm-desktop-show-desktop) (lambda (&rest _) (setq hidden nil)))
                  ((symbol-function 'lispm-desktop-app-window-id) (lambda (_) 'finder))
                  ((symbol-function 'lispm-desktop-app-window-present) (lambda (id) (push (list 'raise id) done)))
                  ((symbol-function 'move-file-to-trash) (lambda (file) (push (list 'trashed file) done)))
                  ((symbol-function 'lispm-desktop-check-trash) #'ignore))
          (let ((apps (lispm-desktop-test--call "desktop_apps")))
            (should (string-search "editor: Emacs; running" apps))
            (should (string-search "feeds: Feeds; not running; installed by the App Store" apps))
            (should-not (string-search "gone" apps))
            (should-not (string-search "lib" apps)))
          (lispm-desktop-test--call "desktop_open" "editor")
          (lispm-desktop-test--call "desktop_open" "Feeds")
          (should-error (lispm-desktop-test--call "desktop_open" "no-such-application"))
          (should-error (lispm-desktop-test--call "desktop_open" "gone"))
          (lispm-desktop-test--call "desktop_folder" "applications")
          (lispm-desktop-test--call "desktop_folder" "home")
          (lispm-desktop-test--call "desktop_folder" directory)
          (lispm-desktop-test--call "desktop_folder" "trash")
          (should-error (lispm-desktop-test--call "desktop_folder" "no-such-folder"))
          (should (string-search "No window floats" (lispm-desktop-test--call "desktop_windows")))
          (should-error (lispm-desktop-test--call "desktop_window" "finder" "raise"))
          (setq lispm-desktop-app-window--frames (list (cons 'finder (selected-frame))))
          (lispm-desktop-test--call "desktop_window" "finder" "raise")
          (should (equal (lispm-desktop-test--call "desktop_hide") "The desktop is hidden in the Dock."))
          (should (equal (lispm-desktop-test--call "desktop_hide" t) "The desktop is back."))
          (should (equal (lispm-desktop-test--call "desktop_hide" t) "The desktop is not hidden."))
          ;; Under Focus Mode, the desktop comes back as it leaves.
          (setq focus t)
          (should (equal (lispm-desktop-test--call "desktop_hide" t)
                         "The desktop is back: Focus Mode closes, the desktop shows."))
          (should (string-suffix-p "Focus Mode closes, the desktop shows."
                                   (lispm-desktop-test--call "desktop_open" "editor")))
          (should (string-suffix-p "Focus Mode closes, the desktop shows."
                                   (lispm-desktop-test--call "desktop_folder" "home")))
          (setq focus nil done (cddr done))
          (with-temp-file (expand-file-name "old.txt" directory) (insert "old"))
          (should (string-search "old.txt" (lispm-desktop-test--call "desktop_trash" ["old.txt"])))
          (should-error (lispm-desktop-test--call "desktop_trash" ["no-such-file"]))
          (should (equal (reverse done)
                         `((activate editor) (activate feeds) (folder applications) (folder "~") (folder ,directory) (trash)
                           (raise finder) (trashed ,(expand-file-name "old.txt" directory)))))
          (dolist (tool '("desktop_apps" "desktop_open" "desktop_folder" "desktop_windows" "desktop_window"
                          "desktop_hide"))
            (should (equal (list tool (lispm-tool-permission (lispm-get-tool tool))) (list tool 'read))))
          (should (eq (lispm-tool-permission (lispm-get-tool "desktop_trash")) 'write))
          (should (equal (funcall (lispm-tool-targets (lispm-get-tool "desktop_trash")) ["old.txt"])
                         (list (expand-file-name "old.txt" directory)))))
      (delete-directory directory t))))

(ert-deftest lispm-desktop-test-system-skill-settings ()
  "The settings' skill's tools read every setting, show a panel, change
one, saved as Control Panels saves it, refuse what a setting does not
take, and make the sandbox stricter; only the tool always asking lowers
it.  As LispM's terminal, a panel is listed in the minibuffer instead."
  (lispm-desktop-test--load-system-skill "settings")
  (lispm-desktop-test--with-sandbox
    (let ((lispm-desktop-theme 'platinum)
          (lispm-desktop-look 'platinum)
          (lispm-desktop-language nil)
          (lispm-desktop-editing-style 'emacs)
          (lispm-desktop-proxy-type nil)
          (lispm-desktop-proxy-server nil)
          (lispm-desktop-proxy-exceptions nil)
          (lispm-desktop-startup-items nil)
          (lispm-desktop-start-as 'desktop)
          (lispm-desktop-started-as 'desktop)
          (lispm-desktop-update-check-automatically t)
          (lispm-desktop-update-schedule 'daily)
          (lispm-desktop-update-install-automatically t)
          (lispm-desktop-store-update-automatically t)
          (lispm-desktop-kernel t)
          (done nil))
      (cl-letf (((symbol-function 'customize-save-variable) (lambda (variable value &rest _) (set variable value)))
                ((symbol-function 'lispm-desktop-set-theme) (lambda (theme) (push (list 'theme theme) done)))
                ((symbol-function 'lispm-desktop-set-language) (lambda (language) (push (list 'language language) done)))
                ((symbol-function 'lispm-desktop-open-at-login) (lambda (open) (push (list 'login open) done)))
                ((symbol-function 'lispm-desktop-startup-login-p) #'ignore)
                ((symbol-function 'lispm-desktop-settings-show) (lambda (&optional panel) (push (list 'show panel) done)))
                ((symbol-function 'lispm-desktop-settings-open-p) #'ignore))
        (let ((all (lispm-desktop-test--call "settings_get")))
          (dolist (said '("look = platinum" "theme = platinum" "language = computer" "proxy-type = none"
                          "proxy-server = none" "sandbox = none" "open-at-login = false" "startup-item = none"
                          "kernel = true" "sandbox-domains = none" "start-as = desktop"))
            (should (equal (list said (and (string-search said all) t)) (list said t)))))
        (should (string-prefix-p "update-schedule = daily" (lispm-desktop-test--call "settings_get" "update-schedule")))
        (should-error (lispm-desktop-test--call "settings_get" "no-such-setting"))
        (lispm-desktop-test--call "settings_show" "network")
        (lispm-desktop-test--call "settings_set" "theme" "dracula")
        (should-error (lispm-desktop-test--call "settings_set" "theme" "no-such-theme"))
        (lispm-desktop-test--call "settings_set" "language" "de")
        (lispm-desktop-test--call "settings_set" "language" "computer")
        (should-error (lispm-desktop-test--call "settings_set" "proxy-type" "http"))
        (should-error (lispm-desktop-test--call "settings_set" "proxy-server" "nowhere"))
        (lispm-desktop-test--call "settings_set" "proxy-server" "127.0.0.1:7890")
        (should (string-prefix-p "proxy-type = http" (lispm-desktop-test--call "settings_set" "proxy-type" "http")))
        (lispm-desktop-test--call "settings_set" "proxy-exceptions" "example.com, example.org")
        (should (equal (list lispm-desktop-proxy-type lispm-desktop-proxy-server lispm-desktop-proxy-exceptions)
                       '(http "127.0.0.1:7890" ("example.com" "example.org"))))
        (lispm-desktop-test--call "settings_set" "open-at-login" "true")
        (should-error (lispm-desktop-test--call "settings_set" "open-at-login" "perhaps"))
        (lispm-desktop-test--call "settings_set" "startup-item" "add" "browser")
        (should (equal lispm-desktop-startup-items '((:app browser))))
        (lispm-desktop-test--call "settings_set" "startup-item" "off" "Browser")
        (should (equal lispm-desktop-startup-items '((:app browser :disabled t))))
        (lispm-desktop-test--call "settings_set" "startup-item" "remove" "browser")
        (should-not lispm-desktop-startup-items)
        (should (string-prefix-p "start-as = terminal" (lispm-desktop-test--call "settings_set" "start-as" "terminal")))
        (should (eq lispm-desktop-start-as 'terminal))
        (should-error (lispm-desktop-test--call "settings_set" "start-as" "tty"))
        (let ((lispm-desktop-started-as 'terminal))
          (let ((listed (lispm-desktop-test--call "settings_show" "startup")))
            (should (string-search "start-as = terminal" listed))
            ;; The one panel opened before is the only window: none here.
            (should (equal (seq-filter (lambda (entry) (eq (car entry) 'show)) done)
                           '((show network))))))
        (lispm-desktop-test--call "settings_set" "update-schedule" "weekly")
        (lispm-desktop-test--call "settings_set" "kernel" "false")
        (should (equal (list lispm-desktop-update-schedule lispm-desktop-kernel) '(weekly nil)))
        (should-error (lispm-desktop-test--call "settings_set" "sandbox-domains" "no--domain"))
        (should (string-prefix-p "sandbox-domains = example.com, *.example.org"
                                 (lispm-desktop-test--call "settings_set" "sandbox-domains"
                                                           "example.com, *.example.org")))
        (should (equal lispm-sandbox-allowed-domains '("example.com" "*.example.org")))
        ;; Stricter by settings_set; looser only by the tool always asking.
        (lispm-desktop-test--call "settings_set" "sandbox" "high")
        (should-error (lispm-desktop-test--call "settings_set" "sandbox" "low"))
        (should (equal (lispm-desktop-test--call "settings_lower_sandbox" "low") "The sandbox level is low now."))
        (should (equal chosen '((low t) (high t))))
        (should (equal (reverse done)
                       '((show network) (theme dracula) (language de) (language nil) (login t))))
        (should (lispm-tool-always-ask (lispm-get-tool "settings_lower_sandbox")))
        (should (lispm-tool-always-ask (lispm-get-tool "settings_set")))
        (should (equal (mapcar (lambda (tool) (lispm-tool-permission (lispm-get-tool tool)))
                               '("settings_get" "settings_show" "settings_set" "settings_lower_sandbox"))
                       '(read read write write)))))))

(defconst lispm-desktop-test--settings-names
  '("look" "theme" "language" "editing-style"
    "proxy-type" "proxy-server" "proxy-exceptions"
    "desktop-color" "desktop-picture" "desktop-picture-position"
    "browser-home" "browser-search"
    "model" "effort" "permission" "compact-size" "compact-idle"
    "compact-save-memory" "git" "memory-size" "episodes" "memory-model"
    "default-role" "skill-directory"
    "sandbox" "sandbox-domains"
    "sandbox-rule-allow-read" "sandbox-rule-deny-read"
    "sandbox-rule-allow-write" "sandbox-rule-deny-write"
    "sandbox-rule-allowed-domains" "sandbox-rule-denied-domains"
    "sandbox-rule-unix-sockets" "sandbox-rule-local-binding"
    "sandbox-rule-pty" "sandbox-rule-apple-events"
    "password" "desktop-requires-password"
    "start-as" "open-at-login" "startup-item" "startup-program"
    "startup-command" "startup-service" "service-level"
    "update-check-automatically" "update-schedule"
    "update-install-automatically" "store-update-automatically"
    "kernel" "kernel-experimental-plan" "emacs-build")
  "The settings `settings_get' lists, each control a Control Panels panel
offers.  The rules that mean something on one system only, pty and Apple
Events, are there where they do.  Listed out, so that none is lost as the
skill changes.")

(ert-deftest lispm-desktop-test-system-skill-settings-every-panel ()
  "Every control a panel of Control Panels offers has a setting the agent
reads and, unless the user alone sets it, changes: all of them are there
when LispM Agent, the sandbox, LispM Auth and the browser are, and none is
listed twice."
  (lispm-desktop-test--load-system-skill "settings")
  (require 'lispm-services nil t)
  (let ((lispm-sandbox-levels '((none . "no sandbox")
                                (low . "looser")
                                (middle . "the default")
                                (high . "strictest")
                                (custom . "rules of your own")))
        (lispm-compact-save-memory t)
        (lispm-git t)
        (lispm-episodes t)
        (lispm-services '((web :name "Web"))))
    (cl-letf (((symbol-function 'lispm-desktop-settings--lispm-p) #'always)
              ((symbol-function 'lispm-desktop-settings--sandbox-p) #'always)
              ((symbol-function 'lispm-desktop-settings--security-p) #'always)
              ((symbol-function 'lispm-sandbox-rules) (lambda (&rest _) nil))
              ((symbol-function 'lispm-set-compact-size) #'ignore)
              ((symbol-function 'lispm-set-compact-idle) #'ignore)
              ((symbol-function 'lispm-set-memory-size) #'ignore)
              ((symbol-function 'lispm-set-memory-model) #'ignore)
              ((symbol-function 'lispm-default-role-choices) #'ignore)
              ((symbol-function 'lispm-add-skill-directory) #'ignore)
              ((symbol-function 'lispm-desktop-emacs-app) (lambda () "LispM.app"))
              ((symbol-function 'lispm-desktop-emacs-builds)
               (lambda () '((:major 31 :version "31.1")))))
      (let* ((names (mapcar #'car (lispm-desktop-skill-settings)))
             (switches (seq-keep (pcase-lambda (`(,key ,_label ,system))
                                   (when (or (null system) (eq system system-type))
                                     (concat "sandbox-rule-"
                                             (string-trim-left (symbol-name key) ":"))))
                                 lispm-desktop-settings--sandbox-switches))
             (expected (append (seq-difference
                                lispm-desktop-test--settings-names
                                '("sandbox-rule-local-binding" "sandbox-rule-pty"
                                  "sandbox-rule-apple-events"))
                               switches)))
        (should (equal (sort (copy-sequence names) #'string-lessp)
                       (sort (copy-sequence expected) #'string-lessp)))
        (should (equal (length names) (length (seq-uniq names))))))))

(ert-deftest lispm-desktop-test-system-skill-settings-controls ()
  "The settings added for the panels' controls change what the panels change
and refuse what they cannot take: colours, pictures, addresses, models,
efforts, permissions, sizes, roles, skill directories, the sandbox's custom
rules, the Desktop's asking for the password, the startup items and the
Emacs LispM.app runs on.  The password itself is read only."
  (lispm-desktop-test--load-system-skill "settings")
  (require 'lispm-services nil t)
  (lispm-desktop-test--with-sandbox
   (lispm-desktop-test--with-lispm-settings
    (let ((lispm-desktop-color nil)
          (lispm-desktop-picture nil)
          (lispm-desktop-picture-position 'fill)
          (lispm-browser-home-url "https://example.com/")
          (lispm-browser-search-url "https://example.com/?q=%s")
          (lispm-desktop-startup-items nil)
          (lispm-services '((web :name "Web")))
          (lispm-service-levels nil)
          (lispm-default-role 'assistant)
          (done nil))
      (setq lispm-sandbox-levels
            (append lispm-sandbox-levels '((custom . "rules of your own"))))
      (setq lispm-sandbox-level 'custom)
      (cl-letf (((symbol-function 'customize-save-variable)
                 (lambda (variable value &rest _)
                   (push (cons variable value) done)
                   (set variable value)))
                ((symbol-function 'lispm-desktop-settings-open-p) #'ignore)
                ((symbol-function 'lispm-desktop-settings--render) #'ignore)
                ((symbol-function 'lispm-desktop-settings--security-p) #'always)
                ((symbol-function 'lispm-desktop-choose-picture)
                 (lambda (file) (push (list 'picture file) done)))
                ((symbol-function 'lispm-desktop-remove-picture)
                 (lambda () (push '(picture none) done)))
                ((symbol-function 'lispm-model-choices)
                 (lambda (&rest _) (list (list :backend 'test :model "only"))))
                ((symbol-function 'lispm-set-model)
                 (lambda (backend model &optional save)
                   (push (list 'model backend model save) done)))
                ((symbol-function 'lispm-set-effort)
                 (lambda (effort &optional save)
                   (push (list 'effort effort save) done)))
                ((symbol-function 'lispm-set-default-permission)
                 (lambda (class action &optional save)
                   (push (list 'permission class action save) done)))
                ((symbol-function 'lispm-set-compact-size)
                 (lambda (size &optional save)
                   (push (list 'compact-size size save) done)))
                ((symbol-function 'lispm-set-compact-idle)
                 (lambda (on &optional save)
                   (push (list 'compact-idle on save) done)))
                ((symbol-function 'lispm-settings-set)
                 (lambda (variable value &optional save)
                   (push (list 'settings variable value save) done)
                   (set variable value)))
                ((symbol-function 'lispm-set-memory-size)
                 (lambda (size &optional save)
                   (push (list 'memory-size size save) done)))
                ((symbol-function 'lispm-set-memory-model)
                 (lambda (model &optional save)
                   (push (list 'memory-model model save) done)))
                ((symbol-function 'lispm-set-default-role)
                 (lambda (role &optional save)
                   (push (list 'default-role role save) done)))
                ((symbol-function 'lispm-auth-app-requires-password-p)
                 (lambda (_) t))
                ((symbol-function 'lispm-auth-set-app-requires-password)
                 (lambda (app value) (push (list 'required app value) done)))
                ((symbol-function 'lispm-desktop-emacs-app) (lambda () "LispM.app"))
                ((symbol-function 'lispm-desktop-emacs-builds)
                 (lambda () '((:major 31 :version "31.1"))))
                ((symbol-function 'lispm-desktop-emacs-target) (lambda () 31))
                ((symbol-function 'lispm-desktop-emacs-stage)
                 (lambda (major) (push (list 'stage major) done) "Emacs 31 is made ready.")))
        ;; The Desktop's colour and picture.
        (lispm-desktop-test--call "settings_set" "desktop-color" "theme")
        (should-not (cdr (assq 'lispm-desktop-color done)))
        (lispm-desktop-test--call "settings_set" "desktop-color" "#123456")
        (should (equal (cdr (assq 'lispm-desktop-color done)) "#123456"))
        (should-error (lispm-desktop-test--call "settings_set" "desktop-color" "no such colour"))
        (should-error (lispm-desktop-test--call "settings_set" "desktop-picture" "/no/such/picture.png"))
        (let ((picture (make-temp-file "lispm-desktop-test-picture" nil ".png")))
          (unwind-protect
              (progn
                (lispm-desktop-test--call "settings_set" "desktop-picture" picture)
                (should (member (list 'picture picture) done))
                (lispm-desktop-test--call "settings_set" "desktop-picture" "none")
                (should (member '(picture none) done)))
            (delete-file picture)))
        (lispm-desktop-test--call "settings_set" "desktop-picture-position" "fit")
        (should (eq (cdr (assq 'lispm-desktop-picture-position done)) 'fit))
        (should-error (lispm-desktop-test--call "settings_set" "desktop-picture-position" "sideways"))
        ;; The browser's addresses.
        (lispm-desktop-test--call "settings_set" "browser-home" "https://example.org/")
        (should (equal (cdr (assq 'lispm-browser-home-url done)) "https://example.org/"))
        (should-error (lispm-desktop-test--call "settings_set" "browser-home" "nowhere"))
        (lispm-desktop-test--call "settings_set" "browser-search" "https://example.org/?q=%s")
        (should (equal (cdr (assq 'lispm-browser-search-url done)) "https://example.org/?q=%s"))
        (should-error (lispm-desktop-test--call "settings_set" "browser-search" "https://example.org/"))
        ;; LispM Agent's own settings.
        (lispm-desktop-test--call "settings_set" "model" "test/test-small")
        (should (member '(model test "test-small" t) done))
        (lispm-desktop-test--call "settings_set" "model" "only")
        (should (member '(model test "only" t) done))
        (should-error (lispm-desktop-test--call "settings_set" "model" "no-such-model"))
        (lispm-desktop-test--call "settings_set" "effort" "high")
        (should (member (list 'effort "high" t) done))
        (lispm-desktop-test--call "settings_set" "permission" "deny" "web")
        (should (member '(permission web deny t) done))
        (should-error (lispm-desktop-test--call "settings_set" "permission" "deny"))
        (should-error (lispm-desktop-test--call "settings_set" "permission" "deny" "no-such-class"))
        (lispm-desktop-test--call "settings_set" "compact-size" "large")
        (should (member '(compact-size large t) done))
        (should-error (lispm-desktop-test--call "settings_set" "compact-size" "vast"))
        (lispm-desktop-test--call "settings_set" "compact-idle" "on")
        (should (member '(compact-idle t t) done))
        (should-error (lispm-desktop-test--call "settings_set" "compact-idle" "perhaps"))
        (lispm-desktop-test--call "settings_set" "compact-save-memory" "off")
        (should (member '(settings lispm-compact-save-memory nil t) done))
        (lispm-desktop-test--call "settings_set" "git" "off")
        (should (member '(settings lispm-git nil t) done))
        (lispm-desktop-test--call "settings_set" "memory-size" "small")
        (should (member '(memory-size small t) done))
        (lispm-desktop-test--call "settings_set" "episodes" "off")
        (should (member '(settings lispm-episodes nil t) done))
        (lispm-desktop-test--call "settings_set" "memory-model" "test-small")
        (should (member '(memory-model "test-small" t) done))
        (lispm-desktop-test--call "settings_set" "memory-model" "own")
        (should (member '(memory-model nil t) done))
        (lispm-desktop-test--call "settings_set" "default-role" "reviewer")
        (should (member '(default-role reviewer t) done))
        (should-error (lispm-desktop-test--call "settings_set" "default-role" "no-such-role"))
        ;; The directories agents read skills from.
        (let ((skills (file-name-as-directory (make-temp-file "lispm-desktop-test-skills" t))))
          (unwind-protect
              (progn
                (lispm-desktop-test--call "settings_set" "skill-directory" "add" skills)
                (should (or (member skills lispm-skill-directories)
                            (member (abbreviate-file-name skills) lispm-skill-directories)))
                (lispm-desktop-test--call "settings_set" "skill-directory" "remove" skills)
                (should-not (or (member skills lispm-skill-directories)
                                (member (abbreviate-file-name skills) lispm-skill-directories)))
                (should-error (lispm-desktop-test--call "settings_set" "skill-directory"
                                                        "remove" (expand-file-name "/no/such/skills")))
                (should-error (lispm-desktop-test--call "settings_set" "skill-directory"
                                                        "change" skills)))
            (delete-directory skills t)))
        (should-error (lispm-desktop-test--call "settings_set" "skill-directory"
                                                "remove" lispm-skills--builtin))
        ;; The sandbox's rules change only at Custom.
        (setq lispm-sandbox-level 'middle)
        (should-error (lispm-desktop-test--call "settings_set" "sandbox-rule-allow-read" "/tmp/a"))
        (setq lispm-sandbox-level 'custom)
        (lispm-desktop-test--call "settings_set" "sandbox-rule-allow-read" "/tmp/a, /tmp/b")
        (should (equal (plist-get (cdr (assq 'lispm-sandbox-custom done)) :allow-read)
                       '("/tmp/a" "/tmp/b")))
        (should-error (lispm-desktop-test--call "settings_set" "sandbox-rule-allowed-domains"
                                                "no--domain"))
        (lispm-desktop-test--call "settings_set" "sandbox-rule-local-binding" "true")
        (should (eq (plist-get (cdr (assq 'lispm-sandbox-custom done)) :local-binding) t))
        ;; Security: the Desktop's asking, and the password, which is not the agent's.
        (lispm-desktop-test--call "settings_set" "desktop-requires-password" "false")
        (should (member '(required desktop nil) done))
        (should-error (lispm-desktop-test--call "settings_set" "password" "hunter2"))
        ;; The startup items, each kind, and the services' levels.
        (let ((directory (file-name-as-directory (make-temp-file "lispm-desktop-test-startup" t))))
          (unwind-protect
              (progn
                (should (string-prefix-p "startup-program = sleep (program sleep 5)"
                                         (lispm-desktop-test--call "settings_set" "startup-program"
                                                                   "sleep 5" nil directory)))
                (should (equal lispm-desktop-startup-items
                               (list (list :program "sleep 5"
                                           :directory (abbreviate-file-name directory)))))
                (should-error (lispm-desktop-test--call "settings_set" "startup-program"
                                                        "sleep 5" nil directory))
                (lispm-desktop-test--call "settings_set" "startup-command" "ignore" "Ignore")
                (should (member '(:command ignore :name "Ignore") lispm-desktop-startup-items))
                (should-error (lispm-desktop-test--call "settings_set" "startup-command"
                                                        "no-such-command-xyz" nil))
                (should-error (lispm-desktop-test--call "settings_set" "startup-service" "web"))
                (should-error (lispm-desktop-test--call "settings_set" "startup-service" "none"
                                                        "middle"))
                (lispm-desktop-test--call "settings_set" "startup-service" "web" "middle")
                (should (member '(:service web) lispm-desktop-startup-items))
                (should (equal (alist-get 'web lispm-service-levels) 'middle)))
            (delete-directory directory t)))
        (lispm-desktop-test--call "settings_set" "service-level" "high" "web")
        (should (equal (alist-get 'web lispm-service-levels) 'high))
        (should-error (lispm-desktop-test--call "settings_set" "service-level" "high" "no-service"))
        ;; The Emacs LispM.app runs on.
        (should (string-prefix-p "emacs-build = 31"
                                 (lispm-desktop-test--call "settings_set" "emacs-build" "31")))
        (should (member '(stage 31) done))
        (should-error (lispm-desktop-test--call "settings_set" "emacs-build" "soon")))))))

(ert-deftest lispm-desktop-test-system-skill-settings-terminal ()
  "As LispM's terminal, settings_show lists the panel's settings in the
minibuffer, and asks for the panel when none is named: never a window, and
C-g closes it as Done does.  A panel without settings says so."
  (lispm-desktop-test--load-system-skill "settings")
  (lispm-desktop-test--with-sandbox
   (let ((lispm-desktop-started-as 'terminal)
         (shown nil)
         (asked nil)
         (answer nil)
         (quit nil))
     (cl-letf (((symbol-function 'lispm-desktop-settings-show)
                (lambda (&optional panel) (push panel shown)))
               ((symbol-function 'lispm-ui-alert) (lambda (&rest _) (error "A window opened")))
               ((symbol-function 'completing-read)
                (lambda (prompt collection &rest _)
                  (push (cons prompt collection) asked)
                  (cond (quit (signal 'quit nil))
                        ((string= prompt "Panel: ") (if (functionp answer) (funcall answer collection) answer))
                        (t nil)))))
       (let ((noninteractive nil))
         ;; A panel named: its settings are the minibuffer's choices and the result.
         (let ((listed (lispm-desktop-test--call "settings_show" "sandbox")))
           (should (string-search "sandbox = none" listed))
           (should (string-search "sandbox-domains = none" listed))
           (should (equal (cdr (car asked)) (split-string listed "\n")))
           (should (string-prefix-p "Sandbox settings: " (caar asked))))
         (should-not shown)
         ;; None named: the panels are offered by name, and one is listed.
         (setq asked nil
               answer (lambda (collection) (car (member "Sandbox" collection))))
         (should (string-search "sandbox = none" (lispm-desktop-test--call "settings_show")))
         (should (equal (caar (last asked)) "Panel: "))
         (should (member "Sandbox" (cdar (last asked))))
         ;; A panel with no settings of its own says so.
         (should (equal (lispm-desktop-test--call "settings_show" "apps")
                        "This panel has no settings the agent can change."))
         ;; C-g closes it, as Done does.
         (setq quit t)
         (should (equal (lispm-desktop-test--call "settings_show") "Closed."))
         ;; A panel Control Panels does not have here is an error.
         (should-error (lispm-desktop-test--call "settings_show" "no-such-panel"))
         (should-not shown))))))

(ert-deftest lispm-desktop-test-system-skill-settings-asking ()
  "Changing a setting always asks the user, and so do the two security tools,
which take no argument and so can never be given a password.  The preview
of a change says what would change, or that the setting is read only."
  (lispm-desktop-test--load-system-skill "settings")
  (dolist (tool '("settings_set" "settings_lower_sandbox"
                  "security_change_password" "security_lock"))
    (should (lispm-tool-always-ask (lispm-get-tool tool)))
    (should (eq (lispm-tool-permission (lispm-get-tool tool)) 'write)))
  (dolist (tool '("security_change_password" "security_lock"))
    (should-not (lispm-tool-params (lispm-get-tool tool))))
  ;; The user types the password; it is never an argument to the agent's tools.
  (should (string-search "password page"
                         (lispm-tool-description (lispm-get-tool "security_change_password"))))
  (should-not (seq-find (lambda (param)
                          (string-match-p "password" (downcase (format "%s" (car param)))))
                        (lispm-tool-params (lispm-get-tool "settings_set"))))
  (let ((lispm-desktop-theme 'platinum))
    (should (equal (funcall (lispm-tool-preview (lispm-get-tool "settings_set"))
                            "theme" "dracula" nil nil)
                   "Change theme from platinum to dracula.")))
  (cl-letf (((symbol-function 'lispm-desktop-settings--security-p) #'always))
    (should (string-search "read only"
                           (funcall (lispm-tool-preview (lispm-get-tool "settings_set"))
                                    "password" "hunter2" nil nil))))
  (cl-letf (((symbol-function 'lispm-desktop-auth-available-p) #'always)
            ((symbol-function 'lispm-desktop-auth-change-password) (lambda () 'changed)))
    (should (equal (lispm-desktop-test--call "security_change_password")
                   "The password has changed.")))
  ;; Test a temporary Focus frame and startup in Focus independently.
  (dolist (state '((t nil) (nil t)))
    (let ((lispm-auth-password-function 'desktop-password-page)
          (reads nil))
      (cl-letf (((symbol-function 'lispm-desktop-auth-available-p) #'always)
                ((symbol-function 'lispm-terminal-p) (lambda () (car state)))
                ((symbol-function 'lispm-desktop-started-as-terminal-p)
                 (lambda () (cadr state)))
              ((symbol-function 'read-passwd)
               (lambda (prompt &optional confirm)
                 (push (list prompt confirm) reads) "secret"))
              ((symbol-function 'lispm-auth-change-password)
               (lambda ()
                 (funcall lispm-auth-password-function "Old: ")
                 (funcall lispm-auth-password-function "New: " t)
                 t)))
      (should (equal (lispm-desktop-test--call "security_change_password")
                     "The password has changed."))
      (should (equal (nreverse reads) '(("Old: " nil) ("New: " t))))
      (should (eq lispm-auth-password-function 'desktop-password-page)))))
  (cl-letf (((symbol-function 'lispm-desktop-auth-available-p) #'always)
            ((symbol-function 'lispm-desktop-auth-lock) (lambda () 'no-store)))
    (should (equal (lispm-desktop-test--call "security_lock") "No password is set yet."))))

(ert-deftest lispm-desktop-test-system-skill-app-store-choosing ()
  "store_search finds an item by words of what the user wants done, not
only of its name: by its description, the skill it brings, what it
needs, its introduction; a word begun counts, and not every word must
match.  What matches only by chance is left out."
  (lispm-desktop-test--load-system-skill "app-store")
  (lispm-desktop-test--with-store
    (lispm-desktop-test--skill-catalog
     '((gateway :kind app :name "Gateway" :command ignore :subtitle "Your models, one address"
                :description "A gateway to the models of the accounts you have, for programs speaking OpenAI's API."
                :needs ((program "lispm-test-gateway" :for "reaching the models of your accounts"
                                 :cargo "lispm-test-gateway")))
       (feeds :kind app :name "Feeds" :command ignore :category news :about "feeds"
              :description "Web feeds read in Emacs.")
       (gateway-help :kind skill :name "Use the gateway" :description "Lets agents switch the model they use."
                     :file "skills/calc-help.org" :requires (gateway)))
     '(("about/feeds.md" . "Reads RSS and Atom, blogs and podcasts.\n")))
    (should (string-prefix-p "gateway:" (lispm-desktop-test--call "store_search" "use my accounts for models")))
    (should (string-prefix-p "gateway:" (lispm-desktop-test--call "store_search" "switch the agents' model")))
    (should (string-prefix-p "feeds:" (lispm-desktop-test--call "store_search" "read rss podcasts")))
    (should-not (string-search "calculator:" (lispm-desktop-test--call "store_search" "read rss podcasts")))
    (should (string-prefix-p "calculator:" (lispm-desktop-test--call "store_search" "Calculat")))
    (should (string-prefix-p "feeds:" (lispm-desktop-test--call "store_search" "feeds" "news")))
    (should (equal (lispm-desktop-test--call "store_search" "feeds" "games") "Nothing matches."))))

(ert-deftest lispm-desktop-test-system-skill-app-store ()
  "The App Store's skill's tools search the items and read one, show the
App Store, check the catalogs, and install, update and uninstall an
item with its skills, waiting for each to end, asking nothing more once
approved: those three always ask, and show first what they do."
  (lispm-desktop-test--load-system-skill "app-store")
  (lispm-desktop-test--with-store
    (lispm-desktop-test--skill-catalog)
    (should (string-search "calculator: Calculator (A test item), an application in Utilities; not installed; skills for agents: calc-help (Calculate)\n  An item of the tests."
                           (lispm-desktop-test--call "store_search")))
    (should (string-search "calculator:" (lispm-desktop-test--call "store_search" "calc" "utilities")))
    (should (equal (lispm-desktop-test--call "store_search" "zzz") "Nothing matches."))
    (should (equal (lispm-desktop-test--call "store_search" nil nil t) "Nothing matches."))
    (let ((item (lispm-desktop-test--call "store_item" "Calculator")))
      (should (string-search "Status: not installed." item))
      (should (string-search "Skill for agents: calc-help, Calculate: Lets agents calculate." item))
      (should (string-search "Introduction:\nAn item of the tests." item)))
    (should-error (lispm-desktop-test--call "store_item" "nothing"))
    (let ((shown nil))
      (cl-letf (((symbol-function 'lispm-desktop-store-show) (lambda () (push 'store shown)))
                ((symbol-function 'lispm-desktop-store-show-item) (lambda (&optional id) (push id shown))))
        (lispm-desktop-test--call "store_show" "calculator"))
      (should (equal shown '(calculator store))))
    (cl-letf (((symbol-function 'lispm-desktop-store-check-for-updates)
               (lambda (&rest _)
                 (setq lispm-desktop-store--checking t)
                 (run-at-time 0.1 nil (lambda () (setq lispm-desktop-store--checking nil))))))
      (should (equal (lispm-desktop-test--call-async "store_check")
                     '("The catalogs list 1 item. Everything installed is up to date." nil))))
    (should (string-search "Calculate, skill for agents"
                           (funcall (lispm-tool-preview (lispm-get-tool "store_install")) "calculator")))
    (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) (error "Asked")))
              ((symbol-function 'lispm-ui-alert) (lambda (&rest _) (error "Asked"))))
      (should (equal (lispm-desktop-test--call-async "store_install" "calculator")
                     '("Calculator is installed. Its skills for agents: calc-help." nil)))
      (should (lispm-desktop-store-installed-p 'calc-help))
      (should (string-search "installed already" (car (lispm-desktop-test--call-async "store_install" "calculator"))))
      (should-error (lispm-desktop-test--call-async "store_update" "calculator"))
      (lispm-desktop-test--change-skill (string-replace "version 1" "version 2" lispm-desktop-test--skill-text))
      (should (string-search "The skill “Calculate”, for agents, changes:"
                             (funcall (lispm-tool-preview (lispm-get-tool "store_update")) "calculator")))
      (should (equal (lispm-desktop-test--call-async "store_update" "calculator") '("Calculator is updated." nil)))
      (should-not (lispm-desktop-store-update-available-p 'calculator))
      (should (string-search "Agents no longer find its skill"
                             (funcall (lispm-tool-preview (lispm-get-tool "store_uninstall")) "calculator")))
      (should (equal (lispm-desktop-test--call "store_uninstall" "calculator") "Calculator is uninstalled."))
      (should-not lispm-desktop-store-installed)
      (should-error (lispm-desktop-test--call "store_uninstall" "calculator")))
    (dolist (tool '("store_install" "store_update" "store_uninstall"))
      (should (lispm-tool-always-ask (lispm-get-tool tool))))
    (should (equal (mapcar (lambda (tool) (lispm-tool-permission (lispm-get-tool tool)))
                           '("store_search" "store_item" "store_show" "store_check" "store_install" "store_update"
                             "store_uninstall"))
                   '(read read read web exec exec write)))))

(provide 'lispm-desktop-test-desktop-skills)
;;; lispm-desktop-test-desktop-skills.el ends here
