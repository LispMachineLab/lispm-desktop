;;; lispm-desktop-test-start-as-and-focus.el --- Start as and focus tests  -*- lexical-binding: t; -*-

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

(defvar lispm-terminal-mode)
(defvar lispm-terminal-mode-hook)
(defvar lispm-terminal-keys-mode)
(defvar lispm-terminal-keys-mode-hook)
(defvar lispm-terminal-enter-function)
(defvar lispm-turn-end-functions)

;;;; What LispM starts as

(ert-deftest lispm-desktop-test-start-as-argument ()
  "--start-as says what LispM starts as for one start, its value after =
or the next argument, the last one counting; nothing else does, Emacs's
own --terminal and what follows -- included."
  (should-not (lispm-desktop-start-as--argument nil))
  (should-not (lispm-desktop-start-as--argument '("-nw" "notes.org")))
  (should (eq (lispm-desktop-start-as--argument '("--start-as=terminal")) 'terminal))
  (should (eq (lispm-desktop-start-as--argument '("-nw" "--start-as" "terminal" "notes.org")) 'terminal))
  (should (eq (lispm-desktop-start-as--argument '("-start-as=desktop")) 'desktop))
  (should (eq (lispm-desktop-start-as--argument '("--start-as=terminal" "--start-as=desktop")) 'desktop))
  (should (eq (lispm-desktop-start-as--argument '("--start-as=terminal" "--start-as=tty")) 'terminal))
  (should-not (lispm-desktop-start-as--argument '("--start-as")))
  (should-not (lispm-desktop-start-as--argument '("--terminal" "/dev/ttys001")))
  (should-not (lispm-desktop-start-as--argument '("--" "--start-as=terminal"))))

(ert-deftest lispm-desktop-test-start-as-command-line ()
  "Emacs is told --start-as as LispM is set up, and takes its value off
the command line rather than open it as a file; a wrong one is told of."
  (let ((told nil)
        (command-switch-alist nil))
    (cl-letf (((symbol-function 'lispm-desktop-start-as--choose) (lambda () 'desktop))
              ((symbol-function 'message)
               (lambda (format &rest args) (setq told (apply #'format-message format args)))))
      (should (eq (lispm-desktop-setup-start-as) 'desktop))
      (should (equal command-switch-alist '(("-start-as" . lispm-desktop-start-as--switch))))
      (let ((command-line-args-left '("terminal" "notes.org")))
        (lispm-desktop-start-as--switch "-start-as")
        (should (equal command-line-args-left '("notes.org")))
        (should-not told))
      (let ((command-line-args-left '("notes.org")))
        (lispm-desktop-start-as--switch "-start-as")
        (should-not command-line-args-left)
        (should (string-search "not notes.org" told))))))

(ert-deftest lispm-desktop-test-start-as-choose ()
  "A start is the terminal when the setting says so, or the command line
for that start, or the LispM that restarted into it, a note only that
restart reads; a batch Emacs, a start for an application of the
computer's own, and a LispM Agent without the terminal start as the
desktop."
  (let ((lispm-desktop-start-as-restart-file (make-temp-file "lispm-desktop-test-restart-as"))
        (lispm-desktop-start-as 'desktop)
        (lispm-desktop-started-as nil)
        (command-line-args '("emacs"))
        (there t))
    (delete-file lispm-desktop-start-as-restart-file)
    (cl-letf (((symbol-function 'lispm-desktop-lispm-terminal-available-p) (lambda () there))
              ((symbol-function 'message) #'ignore))
      (cl-flet ((note (pid as)
                  (with-temp-file lispm-desktop-start-as-restart-file
                    (prin1 (cons pid as) (current-buffer)))))
        (let ((noninteractive nil))
          (should (eq (lispm-desktop-start-as--choose) 'desktop))
          (should-not (lispm-desktop-started-as-terminal-p))
          (setq lispm-desktop-start-as 'terminal)
          (should (eq (lispm-desktop-start-as--choose) 'terminal))
          (should (lispm-desktop-started-as-terminal-p))
          (let ((command-line-args '("emacs" "--start-as=desktop")))
            (should (eq (lispm-desktop-start-as--choose) 'desktop))
            ;; A restart runs the same command line; the note wins, once.
            (note (emacs-pid) 'terminal)
            (should (eq (lispm-desktop-start-as--choose) 'terminal))
            (should-not (file-exists-p lispm-desktop-start-as-restart-file))
            (should (eq (lispm-desktop-start-as--choose) 'desktop))
            ;; Another process's note is not for this start, and goes.
            (note (1+ (emacs-pid)) 'terminal)
            (should (eq (lispm-desktop-start-as--choose) 'desktop))
            (should-not (file-exists-p lispm-desktop-start-as-restart-file)))
          ;; Started out of sight for an application of the computer's own.
          (cl-letf (((symbol-function 'lispm-desktop-standalone-started-hidden-p) (lambda () t)))
            (should (eq (lispm-desktop-start-as--choose) 'desktop)))
          (setq there nil)
          (should (eq (lispm-desktop-start-as--choose) 'desktop)))
        (setq there t)
        (should (eq (lispm-desktop-start-as--choose) 'desktop))))))

(ert-deftest lispm-desktop-test-start-as-leave-terminal ()
  "Asked to leave the terminal LispM started as, LispM starts as the
desktop from then on, tells the agent so, and offers to restart into it
once the turn that asked is over and saved: then only, and once."
  (let ((lispm-desktop-start-as 'terminal)
        (lispm-desktop-started-as 'terminal)
        (lispm-turn-end-functions nil)
        (lispm-desktop-start-as--waiting nil)
        (offered 0))
    (cl-letf (((symbol-function 'customize-save-variable) (lambda (variable value &rest _) (set variable value)))
              ((symbol-function 'lispm-terminal-soon) #'funcall)
              ((symbol-function 'lispm-desktop-start-as-desktop) (lambda () (cl-incf offered))))
      (should (string-search "desktop" (lispm-desktop-start-as-leave-terminal 'asker)))
      (should (eq lispm-desktop-start-as 'desktop))
      ;; The tool called twice in a turn.
      (lispm-desktop-start-as-leave-terminal 'asker)
      (should (= offered 0))
      (run-hook-with-args 'lispm-turn-end-functions 'another "Done.")
      (should (= offered 0))
      (run-hook-with-args 'lispm-turn-end-functions 'asker "Done.")
      (should (= offered 1))
      (should-not lispm-turn-end-functions)
      (run-hook-with-args 'lispm-turn-end-functions 'asker "Done.")
      (should (= offered 1)))))

(defconst lispm-desktop-test--desktop-only-setup
  '(lispm-desktop-setup-tab-bar lispm-desktop-setup-interface lispm-desktop-setup-term
    lispm-desktop-setup-loading lispm-desktop-setup-platinum lispm-desktop-setup-sidebar
    lispm-desktop-popup-enable lispm-desktop-setup-apps lispm-desktop-setup-coherence
    lispm-desktop-setup-standalone lispm-desktop-setup-desktop lispm-desktop-setup-editor lispm-desktop-setup-workspaces
    lispm-desktop-setup-finder lispm-desktop-setup-browser lispm-desktop-setup-browser-places
    lispm-desktop-setup-settings lispm-desktop-setup-app-windows lispm-desktop-setup-app-ui
    lispm-desktop-setup-console
    lispm-desktop-setup-needs lispm-desktop-setup-app-games lispm-desktop-setup-store
    lispm-desktop-setup-strip lispm-desktop-setup-guide lispm-desktop-setup-look
    lispm-desktop-setup-glass lispm-desktop-setup-ai lispm-desktop-setup-agent-list
    lispm-desktop-setup-shells lispm-agents-setup-claude lispm-agents-setup-codex
    lispm-desktop-setup-characters lispm-desktop--install-missing-fonts)
  "What the desktop sets up, and LispM's terminal does not.")

(defconst lispm-desktop-test--terminal-setup
  '(lispm-desktop-setup-proxy lispm-desktop-setup-common-packages lispm-desktop-setup-clipboard
    lispm-desktop-setup-keymapping lispm-desktop-setup-plain-interface lispm-desktop-setup-update
    lispm-desktop-setup-emacs lispm-desktop-setup-startup lispm-desktop-setup-i18n
    lispm-desktop-setup-langs lispm-desktop-form-setup lispm-desktop-setup-lispm
    lispm-desktop-store-startup lispm-desktop-setup-kernel)
  "What LispM's terminal sets up, in its order.")

(defun lispm-desktop-test--setup-as (as)
  "Run `lispm-desktop-setup' as LispM starting as AS, `desktop' or
`terminal', every step of it stubbed, at a first start.  Return (STEPS
. HOOK): the steps run, in their order, and `window-setup-hook' then."
  (let ((steps nil)
        (saved nil)
        (window-setup-hook nil)
        (lispm-desktop--set-up nil))
    (dolist (step (append lispm-desktop-test--desktop-only-setup lispm-desktop-test--terminal-setup
                          '(lispm-desktop--first-start lispm-desktop-assistant-close)))
      (should (fboundp step))
      (push (cons step (symbol-function step)) saved)
      (fset step (lambda (&rest _) (push step steps) (eq step 'lispm-desktop--first-start))))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-setup-start-as) (lambda () as))
                  ((symbol-function 'add-variable-watcher) #'ignore))
          (lispm-desktop-setup))
      (pcase-dolist (`(,step . ,definition) saved)
        (fset step definition)))
    (cons (nreverse steps) window-setup-hook)))

(ert-deftest lispm-desktop-test-setup-as-terminal ()
  "As LispM's terminal, the setup leaves the desktop out: its chrome, menu
bar, sidebar, Finder, applications, workspaces, agents' windows and
guide.  It sets up the proxy, the packages and keys, the language, the
theme and LispM's agents, and opens the terminal once Emacs has made its
frame.  The desktop sets up all it did, and opens no terminal."
  (pcase-let ((`(,steps . ,hook) (lispm-desktop-test--setup-as 'terminal)))
    (should (equal steps `(lispm-desktop--first-start ,@lispm-desktop-test--terminal-setup
                                                      lispm-desktop-assistant-close)))
    (should (equal hook '(lispm-desktop-start-as--open-terminal))))
  (pcase-let ((`(,steps . ,hook) (lispm-desktop-test--setup-as 'desktop)))
    (dolist (step lispm-desktop-test--desktop-only-setup)
      (should (equal (list step (and (memq step steps) t)) (list step t))))
    ;; The desktop's interface and Store setup call these steps themselves.
    (should (equal (seq-difference (seq-difference lispm-desktop-test--terminal-setup
                                                  '(lispm-desktop-setup-plain-interface
                                                    lispm-desktop-store-startup))
                                   steps)
                   nil))
    (should (memq 'lispm-desktop-setup-exwm hook))
    (should-not (memq 'lispm-desktop-start-as--open-terminal hook))))

(ert-deftest lispm-desktop-test-start-as-switching ()
  "Switching saves what LispM starts as, and offers to restart into it at
once: the restart starts as that whatever the command line says, and a
restart called off leaves no note.  Nothing is offered when LispM runs
so already.  The desktop's Special menu starts it in Focus Mode, while
LispM Agent has it."
  (let ((lispm-desktop-start-as-restart-file (make-temp-file "lispm-desktop-test-restart-as"))
        (lispm-desktop-start-as 'desktop)
        (lispm-desktop-started-as 'desktop)
        (answer 'restart)
        (asked nil)
        (restarted nil)
        (told nil))
    (delete-file lispm-desktop-start-as-restart-file)
    (cl-letf (((symbol-function 'customize-save-variable) (lambda (variable value &rest _) (set variable value)))
              ((symbol-function 'lispm-ui-alert)
               (lambda (_icon message buttons &optional _detail)
                 (setq asked (cons message (mapcar #'cadr buttons)))
                 answer))
              ((symbol-function 'restart-emacs)
               (lambda ()
                 (setq restarted (with-temp-buffer
                                   (insert-file-contents lispm-desktop-start-as-restart-file)
                                   (read (current-buffer))))))
              ((symbol-function 'message)
               (lambda (format &rest args) (setq told (apply #'format-message format args)))))
      (lispm-desktop-start-as-terminal)
      (should (eq lispm-desktop-start-as 'terminal))
      (should (equal asked '("LispM starts in Focus Mode from its next start." later restart)))
      (should (equal restarted (cons (emacs-pid) 'terminal)))
      (should-not (file-exists-p lispm-desktop-start-as-restart-file))
      (setq answer 'later restarted nil asked nil)
      (let ((lispm-desktop-started-as 'terminal))
        (lispm-desktop-start-as-desktop)
        (should (eq lispm-desktop-start-as 'desktop))
        (should (equal (car asked) "LispM starts as the desktop from its next start."))
        (should-not restarted)
        (setq asked nil)
        (lispm-desktop-start-as-terminal)
        (should-not asked)
        (should (equal told "LispM starts in Focus Mode, as it runs now")))))
  (cl-letf (((symbol-function 'lispm-desktop-lispm-terminal-available-p) #'always))
    (should (member '(:label "Start in Focus Mode\u2026" :action lispm-desktop-start-as-terminal)
                    (lispm-desktop--special-items)))))

(ert-deftest lispm-desktop-test-focus-mode-entries ()
  "With LispM Agent's terminal, the desktop has Focus Mode: a mode, no
application, so neither in the Applications folder, the λ menu's
Applications, on the desktop nor in the Special menu, where only
starting in it is; but on C-c T, asked of LispM, and found by the LispM
bar by \"focus\" and by \"terminal\".  Without the terminal there is
none of it."
  (let ((lispm-desktop-apps lispm-desktop-apps)
        (lispm-terminal-mode-hook nil)
        (lispm-terminal-keys-mode-hook nil)
        (lispm-terminal-enter-function nil)
        (delete-frame-functions nil)
        (lispm-desktop-lispm-terminal--frame nil)
        (there nil)
        (keys nil)
        (labels (lambda (items) (mapcar (lambda (item) (and (consp item) (plist-get item :label))) items))))
    (cl-letf (((symbol-function 'lispm-desktop-lispm-terminal-available-p) (lambda () there))
              ((symbol-function 'keymap-global-set) (lambda (key command) (push (cons key command) keys))))
      (lispm-desktop-lispm-setup-terminal)
      (should-not keys)
      (should-not (member "Start in Focus Mode\u2026" (funcall labels (lispm-desktop--special-items))))
      (setq there t)
      (lispm-desktop-lispm-setup-terminal)
      (should-not (assq 'lispm-terminal lispm-desktop-apps))
      (should-not (assq 'lispm-terminal (lispm-desktop--items)))
      (should-not (seq-find (lambda (item) (member (car item) '("Focus Mode" "LispM Terminal")))
                            (lispm-desktop-store--folder-items)))
      (should-not (seq-intersection '("Focus Mode" "LispM Terminal")
                                    (funcall labels (lispm-desktop-store-application-items))))
      (let ((special (funcall labels (lispm-desktop--special-items))))
        (should (member "Start in Focus Mode\u2026" special))
        (should-not (member "Enter Terminal" special)))
      (should (member '(:label "Start in Focus Mode\u2026" :action lispm-desktop-start-as-terminal)
                      (lispm-desktop--special-items)))
      (should (equal (assoc "C-c T" keys) '("C-c T" . lispm-desktop-lispm-terminal)))
      (should (memq #'lispm-desktop-lispm-terminal--left lispm-terminal-mode-hook))
      (should (memq #'lispm-desktop-lispm-terminal--keys-changed lispm-terminal-keys-mode-hook))
      ;; Asked of LispM, it is entered in a frame of its own too.
      (should (eq lispm-terminal-enter-function #'lispm-desktop-lispm-terminal-enter))
      (should (memq #'lispm-desktop-lispm-terminal--deleted delete-frame-functions))
      (let ((found (seq-find (lambda (thing) (equal (plist-get thing :name) "Focus Mode"))
                             (lispm-desktop-bar-applications))))
        (should found)
        (should (eq (plist-get found :open) #'lispm-desktop-lispm-terminal))
        (should-not (eq (plist-get found :kind) 'application)))
      (when (require 'lispm-bar nil t)
        (let ((lispm-bar-source-functions (list #'lispm-desktop-bar-applications)))
          (dolist (words '("focus" "terminal"))
            (should (equal (list words (plist-get (car (lispm-bar-find words)) :name))
                           (list words "Focus Mode")))))))))

(ert-deftest lispm-desktop-test-lispm-terminal-enter-and-leave ()
  "Entering LispM's terminal makes it a frame of its own, with none of
the desktop's bars, and runs the terminal there; entered already, it
comes in front.  As the terminal leaves, the frame goes, and the
keyboard goes back to the window it was entered from."
  (let ((lispm-desktop-lispm-terminal--frame nil)
        (lispm-desktop-lispm-terminal--from nil)
        (frame (selected-frame))
        (made nil) (focused nil) (ran nil) (deleted nil)
        (real-require (symbol-function 'require)))
    (cl-letf (((symbol-function 'lispm-desktop-lispm-terminal-available-p) (lambda () t))
              ((symbol-function 'require)
               (lambda (feature &rest more) (unless (eq feature 'lispm-terminal) (apply real-require feature more))))
              ((symbol-function 'make-frame) (lambda (parameters) (setq made parameters) frame))
              ((symbol-function 'select-frame-set-input-focus) (lambda (to &rest _) (push to focused)))
              ((symbol-function 'lispm-terminal) (lambda (&optional agent) (push (or agent (selected-frame)) ran)))
              ((symbol-function 'delete-frame)
               (lambda (gone &rest _) (push gone deleted) (lispm-desktop-lispm-terminal--deleted gone))))
      (unwind-protect
          (progn
            (lispm-desktop-lispm-terminal)
            ;; The listener wears no title bar of the desktop's.
            (should (eq (window-parameter (frame-selected-window frame) 'tab-line-format) 'none))
            (should (eq lispm-desktop-lispm-terminal--frame frame))
            (should (lispm-desktop-lispm-terminal-open-p))
            (should (equal ran (list frame)))
            (dolist (parameter '((lispm-desktop-own-frame . lispm-terminal) (menu-bar-lines . 0) (tab-bar-lines . 0)
                                 (right-divider-width . 0) (bottom-divider-width . 0)))
              (should (member parameter made)))
            ;; A text terminal's frame fills it: no place nor size.
            (should-not (assq 'width made))
            (setq made nil)
            (lispm-desktop-lispm-terminal)
            (should-not made)
            (should (equal ran (list frame)))
            (should (equal focused (list frame frame)))
            ;; Asked of an agent, the terminal in front shows it.
            (cl-letf (((symbol-function 'lispm-terminal-soon) #'funcall))
              (should-not (lispm-desktop-lispm-terminal-enter 'an-agent)))
            (should-not made)
            (should (equal ran (list 'an-agent frame)))
            (should (equal focused (list frame frame frame)))
            ;; While the terminal runs, its frame stays.
            (let ((lispm-terminal-mode t))
              (lispm-desktop-lispm-terminal--left))
            (should-not deleted)
            (let ((lispm-terminal-mode nil))
              (lispm-desktop-lispm-terminal--left)
              (should (equal deleted (list frame)))
              (should-not (lispm-desktop-lispm-terminal-open-p))
              (should-not lispm-desktop-lispm-terminal--from)
              (should (equal focused (list frame frame frame frame)))
              (lispm-desktop-lispm-terminal--left)
              (should (equal deleted (list frame))))
            ;; No terminal, no entering.
            (cl-letf (((symbol-function 'lispm-desktop-lispm-terminal-available-p) #'ignore))
              (should-error (lispm-desktop-lispm-terminal) :type 'user-error)))
        (set-window-parameter (frame-selected-window frame) 'tab-line-format nil)))))

(ert-deftest lispm-desktop-test-lispm-terminal-line-numbers ()
  "LispM's terminal shows a buffer without the line numbers the desktop
gives every buffer, and gives them back as it leaves it; a buffer that
had none gets none."
  (with-temp-buffer
    (display-line-numbers-mode 1)
    (let ((lispm-terminal-keys-mode t))
      (lispm-desktop-lispm-terminal--keys-changed))
    (should-not display-line-numbers-mode)
    (let ((lispm-terminal-keys-mode nil))
      (lispm-desktop-lispm-terminal--keys-changed))
    (should display-line-numbers-mode)
    (display-line-numbers-mode -1)
    (let ((lispm-terminal-keys-mode t))
      (lispm-desktop-lispm-terminal--keys-changed))
    (let ((lispm-terminal-keys-mode nil))
      (lispm-desktop-lispm-terminal--keys-changed))
    (should-not display-line-numbers-mode)))

(ert-deftest lispm-desktop-test-lispm-terminal-frame-geometry ()
  "On a graphical display the terminal's frame is where the desktop's is
and as large, its menu bar counted, or full screen as the desktop is.
Marked as an application's own, it is no screen of the desktop's."
  (let ((screen (selected-frame))
        (fullscreen nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'frame-position) (lambda (&rest _) '(40 . 30)))
              ((symbol-function 'frame-text-width) (lambda (&rest _) 1000))
              ((symbol-function 'frame-text-height) (lambda (&rest _) 600))
              ((symbol-function 'tab-bar-height) (lambda (&rest _) 24))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter) (and (eq parameter 'fullscreen) fullscreen))))
      (let ((parameters (lispm-desktop-lispm-terminal--parameters screen)))
        (should (equal (mapcar (lambda (name) (alist-get name parameters)) '(left top width height))
                       '(40 30 (text-pixels . 1000) (text-pixels . 624))))
        (should-not (assq 'fullscreen parameters)))
      (setq fullscreen 'fullboth)
      (let ((parameters (lispm-desktop-lispm-terminal--parameters screen)))
        (should (eq (alist-get 'fullscreen parameters) 'fullboth))
        (should-not (assq 'width parameters)))))
  (should (lispm-desktop-apps-screen-p (selected-frame)))
  (unwind-protect
      (progn (set-frame-parameter nil 'lispm-desktop-own-frame 'lispm-terminal)
             (should-not (lispm-desktop-apps-screen-p (selected-frame))))
    (set-frame-parameter nil 'lispm-desktop-own-frame nil)))

(provide 'lispm-desktop-test-start-as-and-focus)
;;; lispm-desktop-test-start-as-and-focus.el ends here
