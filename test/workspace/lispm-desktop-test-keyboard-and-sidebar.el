;;; lispm-desktop-test-keyboard-and-sidebar.el --- Keyboard and sidebar tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-process-filters-preserve-match-data ()
  "Asynchronous process filters preserve caller `match-data'."
  (let ((sample "alpha:42")
        (pcts (make-hash-table :test 'eq))
        (job (lispm-desktop-store--make-job :item '(demo :name "Demo") :pending "")))
    (should (string-match "\\([a-z]+\\):\\([0-9]+\\)" sample))
    (cl-letf (((symbol-function 'lispm-desktop-emacs--changed) #'ignore)
              ((symbol-function 'lispm-desktop-store--redraw-soon) #'ignore)
              ((symbol-function 'process-buffer) #'ignore))
      (lispm-desktop-emacs--filter nil "#### 58.5%\n")
      (lispm-desktop-store--heard job "Compiling...\n")
      (funcall (lispm-desktop-deps--clone-progress-filter 'lispm-ui pcts) nil "Receiving objects: 75%\n"))
    (should (= (gethash 'lispm-ui pcts) 75))
    (should (equal (match-string 1 sample) "alpha"))
    (should (equal (match-string 2 sample) "42"))))

(ert-deftest lispm-desktop-test-form-window-canceller ()
  "`lispm-desktop-form--window-canceller' invokes its cancel function in the window's buffer."
  (with-temp-buffer
    (let* ((target-buf (current-buffer))
           (cancelled-in nil)
           (canceller (lispm-desktop-form--window-canceller
                       (lambda () (setq cancelled-in (current-buffer))))))
      (cl-letf (((symbol-function 'window-buffer) (lambda (_win) target-buf)))
        (funcall canceller 'fake-win))
      (should (eq cancelled-in target-buf)))))

(ert-deftest lispm-desktop-test-pure-keyboard-interaction-across-modes ()
  "Verify pure-keyboard operation across looks, Listener, welcome screen,
floating windows, Control Strip fallback, sidebar views, Finder, and Term."
  ;; 1. `M-v' and `lispm-desktop-paste' work in read-only `*Desktop*' (genera)
  ;;    and `*GNU Emacs*' (`lispm-desktop-editor-splash-mode') without signaling
  ;;    `buffer-read-only', and arrow keys while typing in `Command: █' never
  ;;    hijack quick-action button focus.
  (let ((lispm-desktop-look 'genera)
        (lispm-desktop-genera--listener-input "")
        (lispm-desktop-genera--listener-working-text nil)
        (lispm-desktop-genera--listener-output "Ready.")
        (lispm-desktop-genera--listener-history '("Show System" "(+ 1 2)"))
        (lispm-desktop-genera--listener-history-index nil)
        (lispm-desktop-genera--listener-ai-active nil)
        (interprogram-paste-function nil)
        (kill-ring '("(+ 20 22)")))
    (cl-letf (((symbol-function 'lispm-desktop-genera--refresh-listener) #'ignore)
              ((symbol-function 'lispm-desktop-editor--render-splash) #'ignore)
              ((symbol-function 'lispm-desktop-clipboard-text) (lambda () "(+ 20 22)")))
      (with-temp-buffer
        (lispm-desktop-mode)
        (should (eq (keymap-lookup lispm-desktop-mode-map "M-v") #'lispm-desktop-yank))
        (lispm-desktop-paste)
        (should (equal lispm-desktop-genera--listener-input "(+ 20 22)")))
      (setq lispm-desktop-genera--listener-input "")
      (with-temp-buffer
        (lispm-desktop-editor-splash-mode)
        (should (eq (keymap-lookup lispm-desktop-editor-splash-mode-map "M-v")
                    #'lispm-desktop-editor-splash-yank))
        ;; Focus a button while prompt is empty, then paste via `lispm-desktop-paste':
        ;; button focus clears and text pastes into `Command: █'.
        (lispm-desktop-editor-splash-next)
        (should lispm-desktop-editor--splash-focused)
        (lispm-desktop-paste)
        (should-not lispm-desktop-editor--splash-focused)
        (should (equal lispm-desktop-genera--listener-input "(+ 20 22)"))
        ;; Left/Right while input is active must NOT re-focus quick-action buttons.
        (lispm-desktop-editor-splash-left)
        (should-not lispm-desktop-editor--splash-focused)
        (lispm-desktop-editor-splash-right)
        (should-not lispm-desktop-editor--splash-focused)
        ;; Up/Down while input is active cycles Listener history instead of buttons.
        (lispm-desktop-editor-splash-up)
        (should-not lispm-desktop-editor--splash-focused)
        (should (equal lispm-desktop-genera--listener-input "Show System"))
        (lispm-desktop-editor-splash-down)
        (should (equal lispm-desktop-genera--listener-input "")))
      ;; Empty Return on Listener when no AI reply is active displays inline commands.
      (setq lispm-desktop-genera--listener-input ""
            lispm-desktop-genera--listener-output "Ready."
            lispm-desktop-genera--listener-ai-active nil)
      (lispm-desktop-genera-listener-ret)
      (should (string-prefix-p "Commands:" lispm-desktop-genera--listener-output))))
  ;; 2. `lispm-desktop-apps-next-window' (`C-c O') cycles through visible floating
  ;;    windows (including Finder) and the root desktop screen.
  (lispm-desktop-test--with-frames lispm-desktop-test--windows-behind
    (let ((lispm-desktop-apps--frontmost 'desktop)
          (lispm-desktop-apps-frontmost-functions nil)
          (selected 'a))
      (cl-letf (((symbol-function 'selected-frame) (lambda () selected))
                ((symbol-function 'select-frame-set-input-focus)
                 (lambda (f &rest _) (setq selected f)))
                ((symbol-function 'lispm-desktop-apps-activate) #'ignore)
                ((symbol-function 'lispm-desktop-apps-screen) (lambda () 'screen)))
        (should (eq (lispm-desktop-apps-next-window) 'c))
        (should (eq selected 'c))
        (should (eq (lispm-desktop-apps-next-window) 'screen))
        (should (eq selected 'screen))
        (should (eq (lispm-desktop-apps-next-window) 'a))
        (should (eq selected 'a)))))
  ;; 3. `lispm-desktop-platinum-drag-outline' supports pure-keyboard outline
  ;;    movement and resizing via arrow/C-f/C-n keys and confirms on Return.
  (lispm-desktop-test--with-outline (list (cons '(500 . 300) ?\C-f)
                                          (cons '(500 . 300) ?\C-n)
                                          (cons '(500 . 300) ?\r))
    (should (lispm-desktop-platinum-drag-outline 'window 'move))
    (should (equal moves '((outer 118 73))))
    (should (= ran 1)))
  (lispm-desktop-test--with-outline (list (cons '(500 . 300) 'right)
                                          (cons '(500 . 300) 'down)
                                          (cons '(500 . 300) 'return))
    (should (lispm-desktop-platinum-drag-outline 'window 'grow))
    (should (equal sizes '((window 424 324))))
    (should (= ran 1)))
  ;; 4. `lispm-desktop-window-menu' (`C-c W') dispatches across `platinum', `win3'/`os2',
  ;;    and `genera', and `win3'/`os2' define `:background-menu #'lispm-desktop-pc-task-menu'.
  (dolist (look '(win3 os2))
    (let ((lispm-desktop-look look))
      (should (eq (lispm-desktop-look-property :background-menu)
                  #'lispm-desktop-pc-task-menu))))
  (let ((called nil))
    (cl-letf (((symbol-function 'lispm-ui-menu)
               (lambda (items &rest _) (setq called (cons 'platinum (length items)))))
              ((symbol-function 'lispm-desktop-pc-system-menu)
               (lambda (w) (setq called (cons 'pc w))))
              ((symbol-function 'lispm-desktop-genera-window-menu)
               (lambda (w &rest _) (setq called (cons 'genera w)))))
      (let ((lispm-desktop-look 'platinum))
        (lispm-desktop-window-menu (selected-window))
        (should (eq (car called) 'platinum)))
      (let ((lispm-desktop-look 'win3))
        (lispm-desktop-window-menu (selected-window))
        (should (equal called (cons 'pc (selected-window)))))
      (let ((lispm-desktop-look 'genera))
        (lispm-desktop-window-menu (selected-window))
        (should (equal called (cons 'genera (selected-window)))))))
  ;; 5. `lispm-desktop-strip-select' (`C-c b') falls back to a popup menu when
  ;;    the graphical Control Strip frame is not live.
  (let ((menu-items nil))
    (cl-letf (((symbol-function 'lispm-desktop-strip--live-p) #'ignore)
              ((symbol-function 'lispm-desktop-strip-show) #'ignore)
              ((symbol-function 'lispm-ui-menu)
               (lambda (items &rest _) (setq menu-items items))))
      (lispm-desktop-strip-select)
      (should (>= (length menu-items) 3))
      (should (plist-get (car menu-items) :submenu))))
  ;; 6. `lispm-desktop-sidebar-next-view' (`C-c S'), Finder `M-<left>'/`M-<right>',
  ;;    and Term `S-<next>'/`C-c C-p'/`C-c C-n' bindings.
  (let ((selected-views nil)
        (current 'files))
    (cl-letf (((symbol-function 'lispm-desktop-sidebar-current-view) (lambda () current))
              ((symbol-function 'lispm-desktop-sidebar-select)
               (lambda (v) (setq current v) (push v selected-views)))
              ((symbol-function 'lispm-desktop-sidebar--window) #'ignore))
      (lispm-desktop-sidebar-next-view)
      (lispm-desktop-sidebar-next-view t)
      (should (equal (reverse selected-views) '(agents files)))))
  (should (eq (keymap-lookup lispm-finder-mode-map "M-<left>") #'lispm-finder-back))
  (should (eq (keymap-lookup lispm-finder-mode-map "M-<right>") #'lispm-finder-forward))
  (should (eq (keymap-lookup lispm-desktop-term-keys-mode-map "S-<next>")
              #'lispm-desktop-term-scroll-forward))
  (should (eq (keymap-lookup lispm-desktop-term-keys-mode-map "C-c C-p")
              #'lispm-desktop-term-scroll-back))
  (should (eq (keymap-lookup lispm-desktop-term-keys-mode-map "C-c C-n")
              #'lispm-desktop-term-scroll-forward))
  ;; 7. Round 2: `:empty' overlay page buttons support keyboard focus cycling
  ;;    (`TAB'/`<backtab>') and `RET'/`SPC' activation, plus `C-c RET' strip actions.
  (let* ((pressed nil)
         (lispm-desktop-app-ui-skins
          `((special-mode
             :empty (,(lambda () t)
                     "Empty state."
                     (("First" ,(lambda () (interactive) (setq pressed 'first)))
                      ("Second" ,(lambda () (interactive) (setq pressed 'second)))))))))
    (with-temp-buffer
      (special-mode)
      (setq lispm-desktop-app-ui--app 'test-app)
      (lispm-desktop-app-ui-mode 1)
      (should (lispm-desktop-app-ui--page-active-p))
      (should (= lispm-desktop-app-ui--page-focused 0))
      (lispm-desktop-app-ui-page-press)
      (should (eq pressed 'first))
      (lispm-desktop-app-ui-page-next-button)
      (should (= lispm-desktop-app-ui--page-focused 1))
      (lispm-desktop-app-ui-page-press)
      (should (eq pressed 'second))
      (lispm-desktop-app-ui-page-previous-button)
      (should (= lispm-desktop-app-ui--page-focused 0))))
  ;; 8. Round 2: Characters grid view `<right>'/`<left>'/`]'/`['/`q'/`M-w',
  ;;    `lispm-desktop-app-window-mode-map'/`lispm-desktop-needs-installer-mode-map'
  ;;    `q'/`M-w', Browser address `<escape>'/`C-g' cancel, and Finder chooser keys.
  (should (eq (keymap-lookup lispm-desktop-characters-mode-map "]")
              #'lispm-desktop-characters-next))
  (should (eq (keymap-lookup lispm-desktop-characters-mode-map "[")
              #'lispm-desktop-characters-previous))
  (should (eq (keymap-lookup lispm-desktop-characters-mode-map "<right>")
              #'lispm-desktop-characters-right))
  (should (eq (keymap-lookup lispm-desktop-characters-mode-map "<left>")
              #'lispm-desktop-characters-left))
  (should (eq (keymap-lookup lispm-desktop-characters-mode-map "q")
              #'lispm-desktop-characters-close))
  (should (eq (keymap-lookup lispm-desktop-characters-mode-map "M-w")
              #'lispm-desktop-characters-close))
  (should (eq (keymap-lookup lispm-desktop-app-window-mode-map "q")
              #'lispm-desktop-app-window-quit))
  (should (eq (keymap-lookup lispm-desktop-app-window-mode-map "M-w")
              #'lispm-desktop-app-window-quit))
  (should (eq (keymap-lookup lispm-desktop-needs-installer-mode-map "q")
              #'lispm-desktop-app-window-quit))
  (should (eq (keymap-lookup lispm-desktop-needs-installer-mode-map "M-w")
              #'lispm-desktop-app-window-quit))
  (should (eq (keymap-lookup lispm-desktop-browser-address-mode-map "<escape>")
              #'lispm-desktop-browser-address-cancel))
  (should (eq (keymap-lookup lispm-desktop-browser-address-mode-map "C-g")
              #'lispm-desktop-browser-address-cancel))
  (should (eq (keymap-lookup lispm-finder-choose-mode-map "^")
              #'lispm-finder-up))
  (should (eq (keymap-lookup lispm-finder-choose-mode-map "q")
              #'lispm-finder-choose-cancel))
  (should (eq (keymap-lookup lispm-finder-choose-mode-map "M-w")
              #'lispm-finder-choose-cancel)))

(ert-deftest lispm-desktop-test-sidebar-suppresses-fringe-truncation-arrows ()
  "Sidebar list and files buffers disable fringe truncation indicators, keep a
0px left fringe and 1px right fringe without a scroll bar, and restore buffer
fringes when a Platinum scroll bar is dropped."
  (with-temp-buffer
    (let ((fringe-indicator-alist '((truncation left-arrow right-arrow)
                                    (continuation left-curly-arrow right-curly-arrow))))
      (lispm-desktop-sidebar-setup-buffer)
      (should (eq truncate-lines t))
      (should-not bidi-display-reordering)
      (should (= left-fringe-width 0))
      (should (= right-fringe-width 1))
      (should (equal fringe-indicator-alist '((truncation) (continuation))))
      (should (assq 'fringe face-remapping-alist))))
  (with-temp-buffer
    (let ((fringe-indicator-alist '((truncation left-arrow right-arrow)))
          (lispm-desktop-sidebar-views '((files :title "Files" :icon "disk"))))
      (lispm-desktop-sidebar--files-toolbar)
      (should (= right-fringe-width 1))
      (should (equal fringe-indicator-alist '((truncation))))))
  (save-window-excursion
    (delete-other-windows)
    (let ((buffer (generate-new-buffer " *sidebar fringe test*"))
          (calls nil))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (lispm-desktop-sidebar-setup-buffer))
            (cl-letf (((symbol-function 'set-window-fringes)
                       (lambda (window left &optional right outside persistent)
                         (push (list (window-live-p window) left right outside persistent)
                               calls))))
              (let ((window (lispm-desktop-sidebar--display buffer)))
                (should (equal (car calls) '(t 0 1 nil t)))
                (cl-letf (((symbol-function 'frame-live-p) (lambda (f) (eq f 'live-scroll))))
                  (set-window-parameter window 'lispm-desktop-platinum-scroll-frame 'live-scroll)
                  (should (= (lispm-desktop-sidebar--right-fringe window)
                             lispm-ui-scroll-width)))
                (setq calls nil)
                (lispm-desktop-platinum--scroll-drop window nil)
                (should-not (window-parameter window 'lispm-desktop-platinum-scroll-frame))
                (should (equal (car calls) '(t 0 1 nil nil))))))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-sidebar-mode-separation-and-frp-signal ()
  "Files, Shells, and Agents tabs strictly isolate main-area buffers and emit FRP view signals."
  (let* ((tmp-file (make-temp-file "lispm-desktop-mode-sep-" nil ".el"))
         (file-buf (find-file-noselect tmp-file))
         (decoy-agent (generate-new-buffer "*lispm decoy-agent*"))
         (agent-buf (generate-new-buffer "*lispm mode-agent*"))
         (stage-buf (generate-new-buffer "*lispm-stage-shell: mode-agent*"))
         (files-shown nil)
         (observed nil)
         (lispm-desktop-sidebar-prepare-function nil)
         (lispm-desktop-sidebar-change-hook nil)
         (lispm-desktop-sidebar--main-memory (make-hash-table :test #'equal))
         effect)
    (with-current-buffer decoy-agent
      (setq-local lispm-desktop-conversation-buffer t))
    (with-current-buffer agent-buf
      (setq-local lispm-desktop-conversation-buffer t))
    (with-current-buffer stage-buf
      (setq-local lispm-ui-stage-managed t))
    (unwind-protect
        (save-window-excursion
          (set-frame-size (selected-frame) 180 44)
          (delete-other-windows)
          (set-window-buffer (selected-window) file-buf)
          (select-window (selected-window))
          (setq effect (lispm-ui-effect
                        lispm-desktop-sidebar-view-signal
                        (lambda (v) (push v observed))))
          (cl-letf (((symbol-function 'lispm-desktop-sidebar--files-visible-p)
                     (lambda () files-shown))
                    ((symbol-function 'lispm-desktop-sidebar--files-show)
                     (lambda () (setq files-shown t)))
                    ((symbol-function 'lispm-desktop-sidebar--files-hide)
                     (lambda () (setq files-shown nil)))
                    ((symbol-function 'lispm-desktop-agent-list--render) #'ignore)
                    ((symbol-function 'lispm-desktop-shell-list--render) #'ignore))
            ;; Start in Agents view with agent conversation + stage split.
            (lispm-desktop-sidebar-select 'agents)
            (let* ((main (lispm-desktop-platinum-main-window))
                   (stage-win (split-window main nil 'right)))
              (set-window-buffer main agent-buf)
              (set-window-parameter stage-win 'lispm-stage t)
              (set-window-buffer stage-win stage-buf)
              (select-window stage-win)
              (with-current-buffer decoy-agent (bury-buffer stage-buf))
              (should (= (length (lispm-desktop-platinum-main-windows)) 2))
              ;; 1. Switch to Files: hides agent & stage windows, enters file mode.
              (lispm-desktop-sidebar-select 'files)
              (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'files))
              (should (= (length (lispm-desktop-platinum-main-windows)) 1))
              (should (eq (window-buffer (lispm-desktop-platinum-main-window)) file-buf))
              (should-not (get-buffer-window agent-buf))
              (should-not (get-buffer-window stage-buf))
              ;; 2. Switch to Shells: hides file & agent buffers, enters shell mode.
              (lispm-desktop-sidebar-select 'shells)
              (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'shells))
              (should (= (length (lispm-desktop-platinum-main-windows)) 1))
              (should-not (get-buffer-window file-buf))
              (should-not (get-buffer-window agent-buf))
              (should (lispm-desktop-shell--main-buffer-p
                       (window-buffer (lispm-desktop-platinum-main-window))))
              ;; 3. Switch back to Agents: restores agent conversation buffer.
              (lispm-desktop-sidebar-select 'agents)
              (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'agents))
              (should (eq (window-buffer (lispm-desktop-platinum-main-window)) agent-buf))
              (should (equal (nreverse observed) '(agents files shells agents))))))
      (when effect (lispm-ui-effect-dispose effect))
      (dolist (b (list file-buf decoy-agent agent-buf stage-buf
                       (get-buffer lispm-desktop-shell-empty-buffer-name)))
        (when (buffer-live-p b) (kill-buffer b)))
      (delete-file tmp-file))))

(provide 'lispm-desktop-test-keyboard-and-sidebar)
;;; lispm-desktop-test-keyboard-and-sidebar.el ends here
