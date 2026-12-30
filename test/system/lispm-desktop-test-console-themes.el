;;; lispm-desktop-test-console-themes.el --- Console themes tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-console-records-and-limits ()
  "The Console keeps events newest first, up to its limit, the oldest
dropped; each says what, from whom, when, and its details."
  (let ((lispm-desktop-console--events nil)
        (lispm-desktop-console--next-id 0)
        (lispm-desktop-console--dirty nil)
        (lispm-desktop-console-limit 3))
    (let ((first (lispm-desktop-console-report 'note "One" "first" "detail")))
      (should (= (lispm-desktop-console-event-id first) 1))
      (should (eq (lispm-desktop-console-event-severity first) 'note))
      (should (equal (lispm-desktop-console-event-source first) "One"))
      (should (equal (lispm-desktop-console-event-message first) "first"))
      (should (equal (lispm-desktop-console-event-details first) "detail"))
      (should (floatp (lispm-desktop-console-event-time first))))
    (lispm-desktop-console-report 'warning "Two" "second")
    (lispm-desktop-console-report 'error "Three" "third")
    (should lispm-desktop-console--dirty)
    (lispm-desktop-console-report 'note "Four" "fourth")
    (should (equal (mapcar #'lispm-desktop-console-event-message
                           lispm-desktop-console--events)
                   '("fourth" "third" "second")))
    (should (equal (mapcar #'lispm-desktop-console-event-id
                           lispm-desktop-console--events)
                   '(4 3 2)))
    (let ((lispm-desktop-console-limit 0))
      (lispm-desktop-console-report 'error "Five" "fifth")
      (should-not lispm-desktop-console--events))))

(ert-deftest lispm-desktop-test-console-filters ()
  "The Console shows all its events, or those of a severity, or of a
source, and all of both again."
  (let* ((lispm-desktop-console-buffer-name " *Console Test*")
         (lispm-desktop-console--events nil)
         (lispm-desktop-console--next-id 0)
         (buffer (get-buffer-create lispm-desktop-console-buffer-name)))
    (unwind-protect
        (progn
          (lispm-desktop-console-report 'error "One" "first error")
          (lispm-desktop-console-report 'warning "Two" "the warning")
          (lispm-desktop-console-report 'error "Two" "second error")
          (lispm-desktop-console-report 'note "One" "a note")
          (with-current-buffer buffer
            (lispm-desktop-console-mode)
            (lispm-desktop-console-refresh)
            (let ((messages (lambda ()
                              (mapcar (lambda (row)
                                        (lispm-desktop-console-event-message (car row)))
                                      tabulated-list-entries))))
              (should (equal (funcall messages)
                             '("a note" "second error" "the warning" "first error")))
              (lispm-desktop-console-show-errors)
              (should (equal (funcall messages) '("second error" "first error")))
              (lispm-desktop-console-show-warnings)
              (should (equal (funcall messages) '("the warning")))
              (lispm-desktop-console-show-notes)
              (should (equal (funcall messages) '("a note")))
              (lispm-desktop-console-show-all)
              (should (= (length tabulated-list-entries) 4))
              (setq lispm-desktop-console--source "Two")
              (lispm-desktop-console--filtered)
              (should (equal (funcall messages) '("second error" "the warning")))
              (lispm-desktop-console-show-every-source)
              (should (= (length tabulated-list-entries) 4))
              (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
                (lispm-desktop-console-clear)
                (should (= (length lispm-desktop-console--events) 4)))
              (cl-letf (((symbol-function 'y-or-n-p) #'always))
                (lispm-desktop-console-clear)
                (should-not lispm-desktop-console--events)))))
      (kill-buffer buffer))))

(ert-deftest lispm-desktop-test-console-names-its-columns-with-no-events ()
  "The Console names its columns before any event was recorded."
  (let* ((lispm-desktop-console-buffer-name " *Console Test*")
         (lispm-desktop-console--events nil)
         (buffer (get-buffer-create lispm-desktop-console-buffer-name)))
    (unwind-protect
        (with-current-buffer buffer
          (lispm-desktop-console-mode)
          (lispm-desktop-console-refresh)
          (should (string-match-p "Time.*Type.*Source.*Message" (buffer-string)))
          (should-not tabulated-list-entries))
      (kill-buffer buffer))))

(ert-deftest lispm-desktop-test-console-hears-warnings-and-failed-commands ()
  "A warning is recorded, its type its source and its level its
severity; a failed command is recorded with the command that failed,
while a quit, a `user-error' and the dings of a buffer's end or of a
read-only buffer are left out."
  (let ((lispm-desktop-console--events nil)
        (lispm-desktop-console--next-id 0)
        (this-command 'lispm-desktop-test-command))
    (lispm-desktop-console--display-warning #'ignore 'lispm-desktop "Something" :warning)
    (lispm-desktop-console--display-warning #'ignore 'lispm-desktop "Worse" :error)
    (lispm-desktop-console--display-warning #'ignore 'lispm-desktop "Faint" :debug)
    (should (equal (mapcar (lambda (event)
                             (list (lispm-desktop-console-event-severity event)
                                   (lispm-desktop-console-event-source event)
                                   (lispm-desktop-console-event-message event)))
                           (reverse lispm-desktop-console--events))
                   '((warning "LispM" "Something")
                     (error "LispM" "Worse")
                     (note "LispM" "Faint"))))
    (lispm-desktop-console--command-error #'ignore '(error "Boom") "context")
    (let ((event (car lispm-desktop-console--events)))
      (should (eq (lispm-desktop-console-event-severity event) 'error))
      (should (equal (lispm-desktop-console-event-message event) "Boom"))
      (should (equal (lispm-desktop-console-event-details event)
                     "Command: lispm-desktop-test-command")))
    (let ((count (length lispm-desktop-console--events)))
      (lispm-desktop-console--command-error #'ignore '(user-error "Mistake") "context")
      (lispm-desktop-console--command-error #'ignore '(quit) "context")
      (lispm-desktop-console--command-error #'ignore '(end-of-buffer) "context")
      (lispm-desktop-console--command-error
       #'ignore (list 'buffer-read-only (current-buffer)) "context")
      (should (= (length lispm-desktop-console--events) count)))))

(ert-deftest lispm-desktop-test-console-hears-messages-when-asked ()
  "Every message in the echo area is recorded as a note once the user
asks for it, and none while quiet."
  (let ((lispm-desktop-console--events nil)
        (lispm-desktop-console--next-id 0))
    (let ((lispm-desktop-console-capture-messages nil))
      (should-not (lispm-desktop-console--message "Hello"))
      (should-not lispm-desktop-console--events))
    (let ((lispm-desktop-console-capture-messages t))
      (should-not (lispm-desktop-console--message "Hello"))
      (should-not (lispm-desktop-console--message ""))
      (should (equal (mapcar (lambda (event)
                               (list (lispm-desktop-console-event-severity event)
                                     (lispm-desktop-console-event-message event)))
                             lispm-desktop-console--events)
                     '((note "Hello"))))
      (let ((lispm-desktop-console--quiet t))
        (lispm-desktop-console--message "Quiet")
        (should (= (length lispm-desktop-console--events) 1))))))

(ert-deftest lispm-desktop-test-console-shows-and-saves-an-event ()
  "An event's page says its severity, message, time, source and details;
saving writes the events shown as text, and asks before replacing a file."
  (let* ((lispm-desktop-console--events nil)
         (lispm-desktop-console--next-id 0)
         (event (lispm-desktop-console-report 'error "Test" "Something broke" "More detail"))
         (file (make-temp-file "lispm-desktop-console-" nil ".txt")))
    (unwind-protect
        (progn
          (with-temp-buffer
            (lispm-desktop-console--render-event event)
            (should (string-search "Something broke" (buffer-string)))
            (should (string-search "Error" (buffer-string)))
            (should (string-search "Test" (buffer-string)))
            (should (string-search "More detail" (buffer-string))))
          (delete-file file)
          (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) file))
                    ((symbol-function 'lispm-desktop-console--show) #'ignore))
            (lispm-desktop-console-save))
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-search "Error" (buffer-string)))
            (should (string-search "Test" (buffer-string)))
            (should (string-search "Something broke" (buffer-string)))
            (should (string-search "    More detail" (buffer-string))))
          (with-temp-buffer
            (insert "kept")
            (write-region (point-min) (point-max) file nil 'silent))
          (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) file))
                    ((symbol-function 'y-or-n-p) #'ignore)
                    ((symbol-function 'lispm-desktop-console--show) #'ignore))
            (lispm-desktop-console-save))
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (buffer-string) "kept"))))
      (when (file-exists-p file)
        (delete-file file)))))

(ert-deftest lispm-desktop-test-console-stops-looking-when-not-shown ()
  "The Console's timer stops once no window shows the list, as on a text
terminal and once the details page takes its place."
  (let ((lispm-desktop-console--timer nil))
    (unwind-protect
        (progn
          (lispm-desktop-console--started)
          (should lispm-desktop-console--timer)
          (lispm-desktop-console--tick)
          (should-not lispm-desktop-console--timer))
      (lispm-desktop-console--stopped))))

(ert-deftest lispm-desktop-test-console-is-an-application ()
  "The Console is an application built in, with both its icons, its
window kind and its two pages; the Application menu lists it while it is
open."
  (let ((lispm-desktop-apps nil)
        (lispm-desktop-app-window-kinds nil)
        (lispm-desktop-app-ui-skins nil))
    (lispm-desktop-setup-console)
    (should (assq 'console lispm-desktop-apps))
    (should (equal (mapcar #'car (lispm-desktop-apps-built-in)) '(console)))
    (should (equal (plist-get (alist-get 'console lispm-desktop-apps) :icon) "console"))
    (should (equal (plist-get (alist-get 'console lispm-desktop-apps) :folder) "console-32"))
    (should (functionp (plist-get (alist-get 'console lispm-desktop-apps) :activate)))
    (should (file-readable-p (lispm-ui-icon-file "console")))
    (should (file-readable-p (lispm-ui-icon-file "console-32")))
    (should (equal (lispm-desktop-app-window--get 'console :name) "Console"))
    (should (equal (lispm-desktop-app-window--get 'console :size) '(640 . 400)))
    (should (assq 'lispm-desktop-console-mode lispm-desktop-app-ui-skins))
    (should (assq 'lispm-desktop-console-event-mode lispm-desktop-app-ui-skins))
    (should (equal (plist-get (alist-get 'lispm-desktop-console-mode
                                        lispm-desktop-app-ui-skins)
                              :app)
                   'console))
    (cl-letf (((symbol-function 'lispm-desktop-console-open-p) #'ignore))
      (should-not (lispm-desktop-apps-openable-p 'console)))
    (cl-letf (((symbol-function 'lispm-desktop-console-open-p) #'always))
      (should (lispm-desktop-apps-openable-p 'console)))))

(ert-deftest lispm-desktop-test-console-shows-a-buffer-in-its-window ()
  "The Console shows another buffer in its own window, though the window
is dedicated as an application window is; it stays dedicated after."
  (let ((window (selected-window))
        (shown (generate-new-buffer " *Console Test Shown*"))
        (console (generate-new-buffer " *Console Test*"))
        (noninteractive nil))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) #'always)
                  ((symbol-function 'lispm-desktop-app-window-open-p) #'always)
                  ((symbol-function 'lispm-desktop-app-window-frame)
                   (lambda (_) (selected-frame)))
                  ((symbol-function 'lispm-desktop-app-window-present) #'ignore))
          (set-window-buffer window shown)
          (set-window-dedicated-p window t)
          (lispm-desktop-console--show-buffer console)
          (should (eq (window-buffer window) console))
          (should (window-dedicated-p window)))
      (set-window-dedicated-p window nil)
      (kill-buffer shown)
      (kill-buffer console))))


(defmacro lispm-desktop-test--with-themes (&rest body)
  "Run BODY with two empty themes, `lispm-desktop-test-light' enabled and
saved with Customize as `lispm-desktop-theme', and
`lispm-desktop-test-dark'; Emacs set up, the variable watched.  Themes
loaded are pushed onto `loads', and timers onto `timers' instead of run:
`lispm-desktop-test--run-timers' runs them, as Emacs would once the
command is done."
  (declare (indent 0))
  `(let ((properties (list (get 'user 'theme-settings)
                           (get 'lispm-desktop-theme 'theme-value)
                           (get 'lispm-desktop-theme 'saved-value)
                           (get 'lispm-desktop-theme 'customized-value)))
         (lispm-desktop-theme nil)
         (custom-enabled-themes nil)
         (custom-known-themes custom-known-themes)
         (enable-theme-functions nil)
         (disable-theme-functions nil)
         (lispm-desktop--set-up t)
         (loads nil)
         (timers nil))
     (dolist (theme '(lispm-desktop-test-light lispm-desktop-test-dark))
       (custom-declare-theme theme (intern (format "%s-theme" theme))))
     (unwind-protect
         (cl-letf (((symbol-function 'load-theme)
                    (lambda (theme &rest _) (push theme loads) (enable-theme theme)))
                   ((symbol-function 'run-at-time)
                    (lambda (_time _repeat function &rest args) (push (cons function args) timers)))
                   ((symbol-function 'custom-save-all) #'ignore))
           (customize-set-variable 'lispm-desktop-theme 'lispm-desktop-test-light)
           (enable-theme 'lispm-desktop-test-light)
           (add-variable-watcher 'lispm-desktop-theme #'lispm-desktop--theme-changed)
           ,@body)
       (remove-variable-watcher 'lispm-desktop-theme #'lispm-desktop--theme-changed)
       (mapc #'disable-theme custom-enabled-themes)
       (pcase-let ((`(,settings ,value ,saved ,customized) properties))
         (put 'user 'theme-settings settings)
         (put 'lispm-desktop-theme 'theme-value value)
         (put 'lispm-desktop-theme 'saved-value saved)
         (put 'lispm-desktop-theme 'customized-value customized)))))

(defmacro lispm-desktop-test--run-timers (timers)
  "Run the functions the variable TIMERS holds, (FUNCTION . ARGS) newest
first, and those they leave in turn, ten rounds at most; return what is
left after that."
  `(let ((rounds 0))
     (while (and ,timers (< (setq rounds (1+ rounds)) 10))
       (let ((due (reverse ,timers)))
         (setq ,timers nil)
         (dolist (timer due)
           (apply (car timer) (cdr timer)))))
     ,timers))

(ert-deftest lispm-desktop-test-theme-switch-loads-once ()
  "Switching themes loads the new theme once, and only it, though the value
saved with Customize names the old one until the switch saves the new:
enabling a theme sets the variable back to that saved value meanwhile,
which once loaded the old theme again and then the new one."
  (lispm-desktop-test--with-themes
    (lispm-desktop-set-theme 'lispm-desktop-test-dark)
    (should-not (lispm-desktop-test--run-timers timers))
    (should (equal loads '(lispm-desktop-test-dark)))
    (should (equal custom-enabled-themes '(lispm-desktop-test-dark)))
    (should (eq lispm-desktop-theme 'lispm-desktop-test-dark))))

(ert-deftest lispm-desktop-test-theme-set-loads-it ()
  "Setting `lispm-desktop-theme' once Emacs is set up loads that theme when
the command is done, and the variable keeps the value set, though another
was saved with Customize."
  (lispm-desktop-test--with-themes
    (setq lispm-desktop-theme 'lispm-desktop-test-dark)
    (should-not loads)
    (should-not (lispm-desktop-test--run-timers timers))
    (should (equal loads '(lispm-desktop-test-dark)))
    (should (equal custom-enabled-themes '(lispm-desktop-test-dark)))
    (should (eq lispm-desktop-theme 'lispm-desktop-test-dark))
    ;; Set to the theme enabled, nothing is loaded again.
    (setq lispm-desktop-theme 'lispm-desktop-test-dark)
    (should-not (lispm-desktop-test--run-timers timers))
    (should (equal loads '(lispm-desktop-test-dark)))))

(ert-deftest lispm-desktop-test-theme-loads-in-redisplay ()
  "On NS, a theme is loaded by the redisplay run for it, as it starts and
before it draws; it is loaded all the same when no redisplay runs, and
an error loading it is signalled once the redisplay is done."
  (lispm-desktop-test--with-themes
    (let ((events nil))
      ;; Only LispM Desktop is told it runs on NS: Emacs told so would treat
      ;; the batch frame as a window-system frame as a theme is disabled,
      ;; and CI's Emacs builds have no window system.
      (cl-letf (((symbol-function 'lispm-desktop--theme-in-redisplay-p) (lambda () t))
                ((symbol-function 'load-theme)
                 (lambda (theme &rest _) (push (list 'load theme) events) (enable-theme theme)))
                ((symbol-function 'redisplay)
                 (lambda (&rest _)
                   (push 'redisplay events)
                   (funcall pre-redisplay-function t)
                   (push 'drawn events))))
        (lispm-desktop-load-theme 'lispm-desktop-test-dark)
        (should (equal (reverse events) '(redisplay (load lispm-desktop-test-dark) drawn)))
        (should (equal custom-enabled-themes '(lispm-desktop-test-dark)))
        (should-not (advice-function-member-p #'lispm-desktop--load-pending-theme
                                              pre-redisplay-function))
        ;; A redisplay that does not run, as while a keyboard macro runs.
        (setq events nil)
        (cl-letf (((symbol-function 'redisplay) #'ignore))
          (lispm-desktop-load-theme 'lispm-desktop-test-light))
        (should (equal events '((load lispm-desktop-test-light))))
        (should (equal custom-enabled-themes '(lispm-desktop-test-light)))
        (should-not (advice-function-member-p #'lispm-desktop--load-pending-theme
                                              pre-redisplay-function))
        (cl-letf (((symbol-function 'load-theme)
                   (lambda (&rest _) (error "No such theme"))))
          (should (equal (should-error (lispm-desktop-load-theme 'lispm-desktop-test-dark))
                         '(error "No such theme"))))
        (should-not lispm-desktop--pending-theme)
        (should-not (advice-function-member-p #'lispm-desktop--load-pending-theme
                                              pre-redisplay-function))))))

(provide 'lispm-desktop-test-console-themes)
;;; lispm-desktop-test-console-themes.el ends here
