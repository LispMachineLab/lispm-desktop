;;; lispm-desktop-test-menus-and-buffers.el --- Menus and buffers tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-menu-bar-follows-the-application ()
  "The menu bar holds the menus of the application in front."
  (let ((lispm-desktop-platinum-menus-function #'lispm-desktop-apps-menus))
    (let ((lispm-desktop-apps--frontmost 'editor))
      (should (equal (lispm-desktop-test--menu-bar-titles)
                     '(lispm-desktop-lambda lispm-desktop-editor-file lispm-desktop-editor-edit lispm-desktop-editor-view
                                            lispm-desktop-editor-project lispm-desktop-editor-window))))
    (let ((lispm-desktop-apps--frontmost 'desktop))
      (should (equal (lispm-desktop-test--menu-bar-titles)
                     '(lispm-desktop-lambda lispm-desktop-menu-file lispm-desktop-menu-view lispm-desktop-menu-go
                                            lispm-desktop-menu-special))))
    (let ((lispm-desktop-apps--frontmost 'browser))
      (cl-letf (((symbol-function 'lispm-browser-extensions-supported-p) #'ignore))
        (should (equal (lispm-desktop-test--menu-bar-titles)
                       '(lispm-desktop-lambda lispm-desktop-browser-file lispm-desktop-browser-view lispm-desktop-browser-go
                                              lispm-desktop-browser-bookmarks lispm-desktop-browser-window))))
      ;; Where pages can run Chrome extensions, they have a menu.
      (cl-letf (((symbol-function 'lispm-browser-extensions-supported-p) #'always))
        (should (equal (lispm-desktop-test--menu-bar-titles)
                       '(lispm-desktop-lambda lispm-desktop-browser-file lispm-desktop-browser-view lispm-desktop-browser-go
                                              lispm-desktop-browser-bookmarks lispm-desktop-browser-extensions-menu
                                              lispm-desktop-browser-window)))))))

(ert-deftest lispm-desktop-test-application-follows-its-selected-window ()
  "Selecting a floating window puts its application in front; the screen,
selected by a click on the menu bar, leaves the one in front."
  (let ((lispm-desktop-apps--frontmost 'editor)
        (lispm-desktop-apps-frontmost-functions nil)
        (app 'browser))
    (cl-letf (((symbol-function 'frame-parameter)
               (lambda (_frame parameter) (and (eq parameter 'lispm-desktop-app) app))))
      (lispm-desktop-apps--follow-window)
      (should (eq (lispm-desktop-apps-frontmost) 'browser))
      (setq app nil)
      (lispm-desktop-apps--follow-window)
      (should (eq (lispm-desktop-apps-frontmost) 'browser)))))

(ert-deftest lispm-desktop-test-browser-boxes ()
  "The browser's zoom box moves it between full screen and floating; only
the floating browser rolls up."
  (cl-letf (((symbol-function 'lispm-desktop-browser-floating-p) #'ignore))
    (should (equal (lispm-desktop-browser--boxes)
                   '(:close lispm-desktop-browser--close-window :zoom lispm-desktop-browser--zoom-box))))
  (cl-letf (((symbol-function 'lispm-desktop-browser-floating-p) #'always))
    (should (eq (plist-get (lispm-desktop-browser--boxes) :collapse) 'lispm-desktop-browser--collapse-box))))

(ert-deftest lispm-desktop-test-application-menu-lists-applications ()
  "The Application menu lists the applications, the one in front checked;
the browser only where it can run."
  (let ((lispm-desktop-apps--frontmost 'editor))
    (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
              ((symbol-function 'lispm-desktop-lispm-terminal-available-p) #'ignore))
      (let ((items (lispm-desktop-apps-application-items)))
        (should (equal (mapcar (lambda (item) (plist-get item :label)) items)
                       '("Desktop" "Emacs")))
        (should (plist-get (nth 1 items) :checked))
        (should (equal (cdr (lispm-desktop-apps-application)) "Emacs"))))
    (cl-letf (((symbol-function 'lispm-browser-available-p) #'always)
              ((symbol-function 'lispm-desktop-lispm-terminal-available-p) #'ignore))
      (should (= 3 (length (lispm-desktop-apps-application-items)))))))

(ert-deftest lispm-desktop-test-documents-go-to-the-editor ()
  "Outside the editor, documents are sent to it; the browser's pages, the
desktop and internal buffers are not."
  (with-current-buffer (get-buffer-create "lispm-desktop-test-document.txt")
    (setq buffer-file-name "/tmp/lispm-desktop-test-document.txt")
    (let ((document (current-buffer)))
      (cl-letf (((symbol-function 'lispm-desktop-editor--in-workspace-p) #'ignore))
        (should (lispm-desktop-editor--astray-p document nil))
        (should-not (lispm-desktop-editor--astray-p (lispm-desktop-buffer) nil))
        (let ((lispm-desktop-editor--displaying t))
          (should-not (lispm-desktop-editor--astray-p document nil))))
      (cl-letf (((symbol-function 'lispm-desktop-editor--in-workspace-p) #'always))
        (should-not (lispm-desktop-editor--astray-p document nil))))
    (setq buffer-file-name nil)
    (kill-buffer)))

(ert-deftest lispm-desktop-test-documents-leave-the-floating-browser ()
  "A document opened from the floating browser, an application's window
of its own, goes to the editor; popups are left be."
  (with-current-buffer (get-buffer-create "lispm-desktop-test-document.txt")
    (setq buffer-file-name "/tmp/lispm-desktop-test-document.txt")
    (let ((document (current-buffer))
          (parameters '((lispm-desktop-window . t))))
      (cl-letf (((symbol-function 'frame-parent) #'always)
                ((symbol-function 'frame-parameter)
                 (lambda (_frame parameter) (alist-get parameter parameters))))
        (should (lispm-desktop-editor--astray-p document nil))
        (setq parameters nil)
        (should-not (lispm-desktop-editor--astray-p document nil))))
    (setq buffer-file-name nil)
    (kill-buffer)))

(ert-deftest lispm-desktop-test-new-workspace-leaves-sessions-behind ()
  "A workspace made while a session's window is selected starts on its own
first buffer alone: the session is not carried along, as it was when
the first buffer went through the routing that keeps sessions uncovered."
  (let ((session (get-buffer-create "lispm-desktop-test-session"))
        (display-buffer-alist '((lispm-desktop-main-area--session-p lispm-desktop-main-area-display-session)
                                (lispm-desktop-main-area--astray-p lispm-desktop-main-area-display-file)))
        (switch-to-buffer-obey-display-actions t)
        (tab-bar-mode-was tab-bar-mode))
    (cl-letf (((symbol-function 'lispm-desktop-terminal-buffer-p)
               (lambda (buffer) (eq (get-buffer buffer) session))))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) session)
            (let ((tab-bar-new-tab-choice #'lispm-desktop--new-tab-empty))
              (tab-bar-new-tab))
            (should (equal (mapcar (lambda (w) (buffer-name (window-buffer w)))
                                   (window-list nil 'no-mini))
                           (list lispm-desktop-empty-buffer-name))))
        (tab-bar-close-tab)
        (unless tab-bar-mode-was (tab-bar-mode -1))
        (kill-buffer session)))))

(ert-deftest lispm-desktop-test-new-workspace-starts-on-startup-screen ()
  "A new workspace shows Emacs's startup screen itself, handing tab-bar no
buffer: one shown through `switch-to-buffer' would obey the editor's
routing while the old workspace is still in front."
  (save-window-excursion
    (should-not (lispm-desktop-editor--new-workspace-buffer))
    (should (equal (buffer-name (window-buffer)) lispm-desktop-editor-splash-buffer-name))))

(ert-deftest lispm-desktop-test-workspaces-chooser-keys ()
  "Tab visits all controls.  The workspace shortcuts stay on thumbnails.
Return or Space chooses the focused control.  Escape gives up, and
any other key closes the panel and goes on to Emacs."
  (let ((lispm-desktop-workspace--registry nil)
        (tabs (mapcar (lambda (name) `(tab (name . ,name))) '("A" "B" "C" "D" "E" "F")))
        (lispm-desktop-workspaces-columns 4))
    (cl-letf (((symbol-function 'lispm-desktop-editor-frame) #'selected-frame)
              ((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore)
              ((symbol-function 'lispm-desktop-apps-screen) #'selected-frame)
              ((symbol-function 'lispm-desktop-editor--workspace-tab-p) #'always)
              ((symbol-function 'lispm-desktop-editor--current-workspace) (lambda () "A"))
              ((symbol-function 'lispm-desktop-workspaces--layout) #'ignore)
              ((symbol-function 'lispm-desktop-workspaces--width) (lambda (_) 100))
              ((symbol-function 'lispm-desktop-workspaces--text) (lambda (&rest _) ""))
              ((symbol-function 'lispm-ui-popup-make-frame) (lambda (_) 'panel))
              ((symbol-function 'lispm-ui-popup-fill) #'ignore)
              ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
              ((symbol-function 'lispm-ui-popup-show) #'ignore)
              ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
              ((symbol-function 'frame-root-window) #'ignore)
              ((symbol-function 'window-text-pixel-size) (lambda (&rest _) '(100 . 100)))
              ((symbol-function 'redisplay) #'ignore))
      (let ((tab-bar-tabs-function (lambda (&optional _) tabs)))
        (cl-flet ((choose (events &optional step)
                    (let ((unread-command-events events))
                      (list (lispm-desktop-workspaces-choose step) unread-command-events))))
          (should (equal (choose '(return)) '((workspace . "A") nil)))
          (should (equal (choose '(tab return)) '((workspace . "B") nil)))
          (should (equal (choose '(?\C-f ?\C-f ?\s)) '((workspace . "C") nil)))
          (should (equal (choose '(C-S-tab return)) '((workspace . "F") nil)))
          (should (equal (choose '(left return)) '((workspace . "F") nil)))
          (should (equal (choose '(C-tab return) 5) '((workspace . "A") nil)))
          (should (equal (choose '(tab return) 5) '((action . project-switch-project) nil)))
          (should (equal (choose '(tab tab ?\s) 5)
                         '((action . lispm-desktop-workspace-create) nil)))
          (should (equal (choose '(backtab return)) '((action . lispm-desktop-workspace-close) nil)))
          (should (equal (choose '(S-iso-lefttab return)) '((action . lispm-desktop-workspace-close) nil)))
          (should (equal (choose '(S-tab tab return)) '((workspace . "A") nil)))
          (should (equal (choose '(backtab ?2)) '((workspace . "B") nil)))
          (should (equal (choose '(tab C-tab return) 5) '((workspace . "A") nil)))
          (should (equal (choose '(C-tab ?\M-` return)) '((workspace . "C") nil)))
          (should (equal (choose '(?\C-n return)) '((workspace . "E") nil)))
          (should (equal (choose '(?\C-p return)) '((workspace . "C") nil)))
          (should (equal (choose '(?3)) '((workspace . "C") nil)))
          (should (equal (choose '(escape)) '(nil nil)))
          (should (equal (choose '(?x)) '(nil (?x))))
          (should (equal (choose '(return) 1) '((workspace . "B") nil))))))))

(ert-deftest lispm-desktop-test-workspaces-button-feedback ()
  "The focus ring follows the tab order and is independent of mouse presses."
  (let (buttons)
    (cl-letf (((symbol-function 'lispm-desktop-platinum-draw-title-bar) (lambda (&rest _) ""))
              ((symbol-function 'lispm-ui-icon) #'ignore)
              ((symbol-function 'lispm-desktop-workspaces--image) #'ignore)
              ((symbol-function 'lispm-ui-push-button)
               (lambda (_label &rest args)
                 (push (list (plist-get args :focused) (plist-get args :state)) buttons)
                 " ")))
      (lispm-desktop-workspaces--text '("A" "B") nil "A" 3 500 'lispm-desktop-workspace-close)
      (should (equal (nreverse buttons) '((nil nil) (t nil) (nil pressed))))
      (setq buttons nil)
      (lispm-desktop-workspaces--text '("A" "B") nil "A" 0 500)
      (should (equal buttons '((nil nil) (nil nil) (nil nil)))))))

(ert-deftest lispm-desktop-test-workspaces-require-matching-press ()
  "Only matching presses and releases on live targets choose an action."
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer nil (current-buffer))
      (insert (propertize "A" 'lispm-desktop-workspace 0)
              (propertize "B" 'lispm-desktop-workspace 1)
              (propertize "X" 'lispm-desktop-workspace-action 'lispm-desktop-workspace-close)
              (propertize "O" 'lispm-desktop-workspace-action 'project-switch-project)
              (propertize "!" 'lispm-desktop-workspace-action 'unrelated)
              (propertize "?" 'lispm-desktop-workspace 2)
              " ")
      (let ((popup (selected-frame))
            (close '(action . lispm-desktop-workspace-close))
            (paints nil))
        (cl-labels
            ((pos (index) (list (selected-window) index '(0 . 0) 0))
             (down (index) (list 'down-mouse-1 (pos index)))
             (up (index) (list 'mouse-1 (pos index)))
             (move (index) (list 'mouse-movement (pos index)))
             (read-panel (&rest events)
               (setq paints nil)
               (let ((unread-command-events (append events '(escape))))
                 (lispm-desktop-workspaces--read
                  popup '("A" "B") 0 2
                  (lambda (index pressed) (push (list index pressed) paints))))))
          (should (equal (read-panel (down 2) (up 2)) '(workspace . "B")))
          (should (equal (read-panel (down 3) (up 3)) close))
          (should (equal paints '((0 lispm-desktop-workspace-close))))
          (should-not (read-panel (up 3)))
          (should-not (read-panel (up 1)))
          (should-not (read-panel (down 1) (up 2)))
          (should-not (read-panel (down 1) (list 'drag-mouse-1 (pos 1) (pos 3))))
          (should-not (read-panel (down 4) (up 3) (up 4)))
          (should-not (read-panel (down 7) (up 3)))
          (should-not (read-panel (down 3) (move 7) (up 7) (up 3)))
          (should (equal paints '((0 nil) (0 lispm-desktop-workspace-close))))
          (should-not (read-panel (down 3) 'lispm-ui-touch-cancel (up 3)))
          (should-not (read-panel (down 3) '(switch-frame (other)) (up 3)))
          (should-not (read-panel (down 3) 'escape (up 3)))
          (should-not (read-panel (down 3) 'tab (up 3)))
          (dolist (index '(5 6 8 999))
            (should-not (read-panel (down index) (up index))))
          (should (equal (read-panel (down 3) (up 4) (down 4) (up 4))
                         '(action . project-switch-project)))
          (should (equal (read-panel (list 'touchscreen-begin (cons 1 (pos 3)))
                                     (list 'touchscreen-end (cons 1 (pos 3)) nil))
                         close)))))))

(ert-deftest lispm-desktop-test-workspaces-drain-outside-click ()
  "The panel consumes the dismissing click even without a menu bar.
A down event from an already deleted window is harmless."
  (save-window-excursion
    (let* ((other (split-window-below))
           (pos (list other 1 '(0 . 0) 0))
           (down (list 'down-mouse-1 pos))
           (up (list 'mouse-1 pos))
           (handed nil))
      ;; The UI skips the drain in batch mode.  Model its single release.
      (cl-letf (((symbol-function 'lispm-ui-menu--drain-outside-drag)
                 (lambda () (lispm-ui-modal-read))))
        (cl-flet ((dismiss (handler)
                    (dlet ((unread-command-events (list down up ?X))
                           (lispm-ui-menu-outside-click-function handler))
                      (should-not (lispm-desktop-workspaces--read 'popup '("A") 0 1 #'ignore))
                      (should (equal unread-command-events '(?X))))))
          (dismiss nil)
          (dismiss (lambda (start end) (setq handed (list start end))))
          (should (equal handed (list down up)))
          ;; NS can report the frame itself as the tab bar's owner.
          (setcar pos (selected-frame))
          (setcar (cdr pos) 'tab-bar)
          (setq handed nil)
          (dismiss (lambda (start end) (setq handed (list start end))))
          (should (equal handed (list down up)))
          (setcar pos other)
          (delete-window other)
          (should-not (lispm-desktop-workspaces--target up 'popup '("A")))
          (dismiss (lambda (&rest _) (ert-fail "Forwarded a stale press"))))))))

(ert-deftest lispm-desktop-test-editor-workspaces-leave-out-desktop-and-browser ()
  "The desktop's and the browser's workspaces are not the editor's."
  (should-not (lispm-desktop-editor--workspace-tab-p '(tab (name . "Desktop"))))
  (should-not (lispm-desktop-editor--workspace-tab-p '(tab (name . "Browser"))))
  (should (lispm-desktop-editor--workspace-tab-p '(tab (name . "lispm-desktop")))))

(ert-deftest lispm-desktop-test-buffer-manager-counts-process-trees ()
  "A buffer's process is counted with every process under it."
  (let ((processes (make-hash-table)))
    (puthash 10 '(1 1.5 1000) processes)
    (puthash 11 '(10 2.0 500) processes)
    (puthash 12 '(11 0.5 250) processes)
    (puthash 20 '(1 9.0 9000) processes)
    (let ((children (lispm-desktop-buffer-manager--children processes)))
      (should (equal (lispm-desktop-buffer-manager--tree-cost 10 processes children) '(4.0 . 1750)))
      (should (equal (lispm-desktop-buffer-manager--tree-cost 12 processes children) '(0.5 . 250))))))

(ert-deftest lispm-desktop-test-buffer-manager-rows ()
  "Every buffer but internal ones has a row, its text measured."
  (with-current-buffer (get-buffer-create "lispm-desktop-test-row")
    (erase-buffer)
    (insert "hello")
    (cl-letf (((symbol-function 'lispm-desktop-buffer-manager--processes) (lambda () (make-hash-table))))
      (let* ((entries (lispm-desktop-buffer-manager--entries))
             (row (assq (current-buffer) entries)))
        (should row)
        (should (equal (get-text-property 0 'lispm-desktop-value (aref (cadr row) 2)) 5))
        (should-not (seq-find (lambda (entry) (string-prefix-p " " (buffer-name (car entry))))
                              entries))))
    (kill-buffer)))

(defmacro lispm-desktop-test--with-exec (ran &rest body)
  "Run BODY with `lispm-exec' answering by itself: RAN lists what it was
asked to run, newest first, each (PROGRAM ARGS ANSWER), ANSWER a function
that calls its callback back, with EXIT, OUTPUT and ERRORS."
  (declare (indent 1))
  `(let* ((,ran nil)
          (lispm-exec-function
           (lambda (program args callback &rest _)
             (push (list program args (lambda (&rest answer) (apply callback answer))) ,ran))))
     ,@body))

(ert-deftest lispm-desktop-test-buffer-manager-rests-out-of-sight ()
  "Shown on a frame out of sight, as with the desktop hidden, the buffer
manager neither asks ps nor draws its rows, and keeps its timer for when
it is seen again; shown nowhere, its timer stops."
  (lispm-desktop-test--with-exec ran
    (let* ((buffer (get-buffer-create lispm-desktop-buffer-manager-buffer-name))
           (timer (run-at-time 3600 nil #'ignore))
           (lispm-desktop-buffer-manager--timer timer)
           (lispm-desktop-buffer-manager--listing nil)
           (drawn 0)
           (seen nil)
           (shown t))
      (unwind-protect
          (cl-letf (((symbol-function 'get-buffer-window)
                     (lambda (_buffer &optional frames)
                       (and shown (or (not (eq frames 'visible)) seen) (selected-window))))
                    ((symbol-function 'lispm-desktop-buffer-manager--entries)
                     (lambda () (cl-incf drawn) nil))
                    ((symbol-function 'tabulated-list-print) #'ignore))
            (lispm-desktop-buffer-manager--tick)
            (lispm-desktop-buffer-manager-refresh)
            (should-not ran)
            (should (= drawn 0))
            (should (eq lispm-desktop-buffer-manager--timer timer))
            (setq seen t)
            (lispm-desktop-buffer-manager--tick)
            (should (equal (car (car ran)) "ps"))
            (funcall (nth 2 (car ran)) 0 "" "")
            (should (= drawn 1))
            (setq shown nil)
            (lispm-desktop-buffer-manager--tick)
            (should-not lispm-desktop-buffer-manager--timer))
        (cancel-timer timer)
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-buffer-manager-lists-processes-in-the-background ()
  "ps lists the processes in the background, one listing at a time, the
manager drawn from the last; only the first table is waited for."
  (lispm-desktop-test--with-exec ran
    (let ((lispm-desktop-buffer-manager--processes nil)
          (lispm-desktop-buffer-manager--listing nil)
          (refreshed 0))
      (cl-letf (((symbol-function 'process-lines)
                 (lambda (program &rest args)
                   (should (equal (cons program args) '("ps" "-axo" "pid=,ppid=,pcpu=,rss=")))
                   '("  1     0   0.5   100" "  7     1  12.0  2048"))))
        (should (equal (gethash 7 (lispm-desktop-buffer-manager--processes)) '(1 12.0 2048))))
      (lispm-desktop-buffer-manager--list-processes (lambda () (cl-incf refreshed)))
      (lispm-desktop-buffer-manager--list-processes (lambda () (cl-incf refreshed 10)))
      (should (= (length ran) 1))
      (pcase-let ((`(,program ,args ,answer) (car ran)))
        (should (equal program "ps"))
        (should (equal args '("-axo" "pid=,ppid=,pcpu=,rss=")))
        ;; Until ps answers, the last table.
        (should (gethash 7 (lispm-desktop-buffer-manager--processes)))
        (funcall answer 0 "  1     0   0.5   100\n  9     1   3.0   512\n" ""))
      (should (= refreshed 1))
      (should-not (gethash 7 (lispm-desktop-buffer-manager--processes)))
      (should (equal (gethash 9 (lispm-desktop-buffer-manager--processes)) '(1 3.0 512)))
      ;; A listing that fails keeps the table.
      (lispm-desktop-buffer-manager--list-processes (lambda () (cl-incf refreshed)))
      (funcall (nth 2 (car ran)) "ps: no such program" "" "")
      (should (= refreshed 2))
      (should (gethash 9 (lispm-desktop-buffer-manager--processes))))))

(ert-deftest lispm-desktop-test-packages-all-ensured ()
  "Every package the desktop declares is installed when missing, those
declared first too: Emacs 30 expands `:ensure' only from the first
declaration naming it.  In an Emacs of its own, as init.el sets it up:
this one has met `:ensure' already."
  (let ((body (with-temp-buffer
                (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                              "-Q" "--batch" "-L" (expand-file-name "lisp" lispm-desktop-directory)
                              "-L" (file-name-directory (locate-library "lispm-kit-i18n"))
                              "--eval" "(setq use-package-always-ensure t)"
                              "-l" "lispm-desktop-packages"
                              "--eval" "(prin1 (symbol-function 'lispm-desktop-setup-common-packages))")
                (buffer-string))))
    (dolist (package '(which-key magit vertico marginalia))
      (should (string-search (format "(use-package-ensure-elpa '%s " package) body)))))

(ert-deftest lispm-desktop-test-platinum-theme ()
  "The platinum theme loads, and names Platinum's greys for the chrome."
  (let ((custom-theme-load-path (cons (expand-file-name "themes/" lispm-desktop-directory)
                                      custom-theme-load-path)))
    (unwind-protect
        (progn
          (load-theme 'platinum t)
          (should (memq 'platinum custom-enabled-themes))
          (should (equal (plist-get lispm-desktop-platinum-colors :chrome) "#DDDDDD"))
          (should (equal (plist-get lispm-desktop-platinum-colors :accent) "#6363CE")))
      (disable-theme 'platinum))
    (should-not (plist-get lispm-desktop-platinum-colors :chrome))))

(ert-deftest lispm-desktop-test-platinum-fontset-without-family ()
  "With no family of the look installed, as on GNU/Linux, the chrome's
faces take the default face's fontset: `unspecified' would make
`set-face-attribute' fail."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
            ((symbol-function 'lispm-ui-text-cjk-family) (lambda () "PingFang SC")))
    (should (equal (lispm-desktop-platinum--fontset-attribute nil) '(:fontset reset))))
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    (should-not (lispm-desktop-platinum--fontset-attribute "Geneva"))))

(defun lispm-desktop-test--bottom-text (bottom)
  "Return the text BOTTOM, a part of a window's bottom edge, shows: each
drawn placard's label in its place, text placards as they are."
  (let ((text "") (start 0))
    (while (< start (length bottom))
      (let* ((label (get-text-property start 'lispm-ui-label bottom))
             (end (next-single-property-change start 'lispm-ui-label bottom (length bottom))))
        (setq text (concat text (if label (concat " " label " ") (substring-no-properties bottom start end)))
              start end)))
    text))

(ert-deftest lispm-desktop-test-window-bottom ()
  "A window's bottom edge counts a list's items, or shows the buffer's name
where no title bar does."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (let ((lispm-ui-current-palette (lispm-ui-derive-palette "#282a36" "#f8f8f2"
                                                                                 "#6272a4" "#bd93f9")))
    (with-temp-buffer
      (rename-buffer "lispm-desktop-test 100% done" t)
      (setq-local tab-line-format nil)
      (let ((left (lispm-desktop-platinum-mode-line-left)))
        (should (string-search "100% done" (lispm-desktop-test--bottom-text left)))
        ;; Drawn, the name is no text a mode line would read a % of.
        (should-not (string-search "%" (substring-no-properties left))))
      ;; On a terminal it is text, and its % escaped.
      (lispm-desktop-test--on-tty
        (should (string-search "100%% done" (lispm-desktop-platinum-mode-line-left))))
      (setq-local tab-line-format '(:eval "title"))
      (should-not (string-search "done" (lispm-desktop-test--bottom-text (lispm-desktop-platinum-mode-line-left))))
      (setq-local lispm-desktop-platinum-info "3 sessions")
      (should (string-search "3 sessions" (lispm-desktop-test--bottom-text (lispm-desktop-platinum-mode-line-left))))
      (should (string-empty-p (string-trim (substring-no-properties
                                            (lispm-desktop-platinum-mode-line-right))))))))

(ert-deftest lispm-desktop-test-window-placard ()
  "A placard of a window's bottom edge is Mac OS 9's, as tall as the grow
box: outlined, lit along its top and left; flat in a grey outline on an
inactive window; a pop-up one ends in the pop-up arrow."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (active (lispm-desktop-platinum-draw-window-placard palette "main" :active t))
         (inactive (lispm-desktop-platinum-draw-window-placard palette "main"))
         (menu (lispm-desktop-platinum-draw-window-placard palette "main" :active t :menu t))
         (width (car (lispm-desktop-test--size active))))
    (should (= (cdr (lispm-desktop-test--size active)) lispm-desktop-platinum-placard-height))
    (should (equal (lispm-desktop-test--pixel active 0 0) "#000000"))
    (should (equal (lispm-desktop-test--pixel active 1 1) "#FFFFFF"))
    (should (equal (lispm-desktop-test--pixel active (- width 2) 8) "#AAAAAA"))
    (should (equal (lispm-desktop-test--pixel inactive 0 0) "#999999"))
    (should (equal (lispm-desktop-test--pixel inactive 1 1) "#DDDDDD"))
    ;; The arrow, seven pixels wide, ends a padding short of the right.
    (should (= (car (lispm-desktop-test--size menu)) (+ width 13)))
    (let ((right (- (car (lispm-desktop-test--size menu)) lispm-desktop-platinum-placard-padding 1)))
      (should (equal (lispm-desktop-test--pixel menu right 6) "#000000"))
      (should (equal (lispm-desktop-test--pixel menu (- right 3) 9) "#000000"))
      (should (equal (lispm-desktop-test--pixel menu right 9) "#DDDDDD")))))

(ert-deftest lispm-desktop-test-placards-on-tty ()
  "On a text terminal a placard is its text in the placard's face, a pop-up
one followed by an arrow, its icons letters; a % stays text."
  (lispm-desktop-test--on-tty
    (let ((placard (lispm-desktop-platinum-placard "50%" :active t :menu t)))
      (should (string-search "50%%" placard))
      (should (string-search "▾" placard))
      (should (memq 'lispm-desktop-platinum-placard
                    (ensure-list (get-text-property 1 'face placard)))))
    (should (equal (lispm-desktop-platinum-problems-text '(2 0 5)) "E 2 N 5"))
    (should-not (lispm-desktop-platinum-problems-text '(0 0 0)))))

(ert-deftest lispm-desktop-test-placard-texts ()
  "The placards say the line and column, the coding system only when it is
not UTF-8 and LF, the branch without its backend, the mode by its name."
  (with-temp-buffer
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (format &rest _)
                 (pcase format ("%l" "12") ("%c" "3") ("%C" "4") (_ "ELisp/l")))))
      (let ((mode-line-position-column-format '(" C%c")))
        (should (equal (lispm-desktop-platinum-position-text) "Line 12, Col 3")))
      (let ((mode-line-position-column-format '(" C%C")))
        (should (equal (lispm-desktop-platinum-position-text) "Line 12, Col 4")))
      (should-not (lispm-desktop-platinum-coding-text))
      (setq buffer-file-name "/tmp/lispm-desktop-test.el")
      (dolist (case '((utf-8-unix . nil) (undecided-unix . nil) (utf-8-dos . "CRLF")
                      (iso-latin-1-unix . "ISO-8859-1") (iso-latin-1-dos . "ISO-8859-1 · CRLF")))
        (setq buffer-file-coding-system (car case))
        (should (equal (lispm-desktop-platinum-coding-text) (cdr case))))
      (setq buffer-file-name nil)
      (setq-local vc-mode " Git:feature/x")
      (should (equal (lispm-desktop-platinum-branch) "feature/x"))
      (setq-local vc-mode nil)
      (should-not (lispm-desktop-platinum-branch))
      (emacs-lisp-mode)
      (should (equal (lispm-desktop-platinum-mode-text) "Emacs Lisp"))
      (setq major-mode 'lispm-desktop-test-mode)
      (should (equal (lispm-desktop-platinum-mode-text) "ELisp/l")))))

(ert-deftest lispm-desktop-test-placard-problems ()
  "Flymake's diagnostics are counted by the category of their type, a type
of its own by the category it names."
  (require 'flymake)
  (with-temp-buffer
    (insert "one two three four five")
    (put 'lispm-desktop-test-error 'flymake-category 'flymake-error)
    (let ((diagnostics (mapcar (lambda (type) (flymake-make-diagnostic (current-buffer) 1 2 type "x"))
                               '(:error lispm-desktop-test-error :warning :note :note :note))))
      (cl-letf (((symbol-function 'flymake-diagnostics) (lambda (&rest _) diagnostics)))
        (should-not (lispm-desktop-platinum-problems))
        (setq-local flymake-mode t)
        (should (equal (lispm-desktop-platinum-problems) '(2 1 3)))))))

(ert-deftest lispm-desktop-test-document-placards ()
  "A read-only file shows a padlock, which pressed unlocks it; the branch
and mode placards pop their menus up as they are pressed."
  (let ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette)))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/lispm-desktop-test.el"
            buffer-file-coding-system 'utf-8-unix)
      (should (= (length (lispm-desktop-platinum-document-placards t)) 1))
      (setq buffer-read-only t)
      (let ((padlock (car (lispm-desktop-platinum-document-placards t))))
        (should (= (length (lispm-desktop-platinum-document-placards t)) 2))
        (should (eq (keymap-lookup (get-text-property 0 'keymap padlock) "<mode-line> <mouse-1>")
                    #'lispm-desktop-platinum-placard-unlock)))
      (setq buffer-file-name nil)
      (setq-local vc-mode " Git:main")
      (pcase-let ((`(,branch ,mode) (lispm-desktop-platinum-state-placards t)))
        (should (eq (keymap-lookup (get-text-property 0 'keymap branch) "<mode-line> <down-mouse-1>")
                    #'lispm-desktop-platinum-placard-vc-menu))
        (should (eq (keymap-lookup (get-text-property 0 'keymap mode) "<mode-line> <down-mouse-1>")
                    #'lispm-desktop-platinum-placard-mode-menu))
        (should (functionp (get-text-property 0 'help-echo branch)))))))

(ert-deftest lispm-desktop-test-fit-placards ()
  "A window too narrow for all its placards leaves the branch out first,
then the problems, then the mode; a long branch is cut short."
  (cl-flet ((placard (kind width)
              (propertize " " 'display `(image :type svg :lispm-desktop-platinum-width ,width)
                          'lispm-desktop-platinum-kind kind)))
    (let ((placards (list (placard 'problems 40) (placard 'branch 100) (placard 'mode 60))))
      (cl-flet ((kinds (room)
                  (mapcar (lambda (placard) (get-text-property 0 'lispm-desktop-platinum-kind placard))
                          (lispm-desktop-platinum-fit-placards placards room 4))))
        (should (equal (kinds 208) '(problems branch mode)))
        (should (equal (kinds 207) '(problems mode)))
        (should (equal (kinds 103) '(mode)))
        (should (equal (kinds 59) '())))))
  (with-temp-buffer
    (setq-local vc-mode " Git:a-branch-name-much-too-long-to-show")
    (should (equal (lispm-desktop-platinum-branch) "a-branch-name-much-…"))))

(ert-deftest lispm-desktop-test-sidebar-keeps-width ()
  "The frame narrowing, the main area gives up the columns and the sidebar
keeps its own, also once its text narrowed, as its scroll bar narrows it
by widening the fringe; the width dragged to is the one kept after."
  (save-window-excursion
    (delete-other-windows)
    (let* ((frame (selected-frame))
           (columns (window-total-width (frame-root-window frame)))
           (lines (frame-height frame))
           (buffer (get-buffer-create " lispm-desktop-test sidebar")))
      (unwind-protect
          (let* ((sidebar (lispm-desktop-sidebar--display buffer))
                 (main (window-main-window frame))
                 (width (window-total-width sidebar)))
            (should (memq #'lispm-desktop-sidebar--keep-width
                          (buffer-local-value 'window-size-change-functions buffer)))
            ;; The text narrowing lifts what Emacs preserved.  The scroll
            ;; bar narrows it by the fringe, which a batch Emacs's frame
            ;; has none of: margins do here.
            (set-window-margins sidebar 0 2)
            ;; As redisplay runs it.
            (lispm-desktop-sidebar--keep-width sidebar)
            (set-frame-size frame (- columns 10) lines)
            (should (= (window-total-width sidebar) width))
            (should (= (window-total-width main) (- columns 10 width)))
            (adjust-window-trailing-edge sidebar 4 t)
            (lispm-desktop-sidebar--keep-width sidebar)
            (set-frame-size frame columns lines)
            (should (= (window-total-width sidebar) (+ width 4))))
        (set-frame-size frame columns lines)
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-pressed-box-is-inverted ()
  "A box held down is lit from below, its square darkened."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (up (lispm-desktop-platinum-draw-box palette 'close))
         (down (lispm-desktop-platinum-draw-box palette 'close nil t)))
    (should (equal (lispm-desktop-test--pixel up 9 12) "#FFFFFF"))
    (should (equal (lispm-desktop-test--pixel down 9 12) "#BBBBBB"))
    (should (equal (lispm-desktop-test--pixel down 10 8) "#CCCCCC"))))

(ert-deftest lispm-desktop-test-toolbar-buttons-with-image-icons-are-apart ()
  "Two toolbar buttons whose icons are images read alike, \" +\", but are
different buttons: pressing one draws only it pushed in."
  (let* ((icon (lambda (file) (propertize " " 'display (list 'image :type 'png :file file))))
         (hermes (lispm-desktop-sidebar-toolbar-button (concat (funcall icon "hermes.png") "+")
                                                        #'lispm-agents-codex-new "Hermes" 'header-line))
         (lispm (lispm-desktop-sidebar-toolbar-button (concat (funcall icon "lispm.png") "+")
                                                       #'lispm-desktop-agent-lispm-new "LispM" 'header-line)))
    (should (equal hermes lispm))
    (should-not (equal (get-text-property 0 'lispm-desktop-platinum-target hermes)
                       (get-text-property 0 'lispm-desktop-platinum-target lispm)))))

(ert-deftest lispm-desktop-test-press-runs-on-release-over-button ()
  "A pressed button runs only when let go over it, and is drawn pushed in
while held."
  (save-window-excursion
    (let* ((window (selected-window))
           (press (list window 'tab-line '(0 . 0) 0))
           (ran 0)
           (held nil))
      (cl-letf (((symbol-function 'redisplay)
                 (lambda (&rest _) (setq held (window-parameter window 'lispm-ui-pressed))))
                ((symbol-function 'lispm-desktop-platinum--press-target) (lambda (_) 'close)))
        ;; Let go over the button: it runs.
        (cl-letf (((symbol-function 'read-event) (lambda (&rest _) (list 'mouse-1 press))))
          (lispm-desktop-platinum-press press (lambda (_) t) (lambda () (cl-incf ran))))
        (should (= ran 1))
        (should (eq held 'close))
        (should-not (window-parameter window 'lispm-ui-pressed))
        ;; Moved off before letting go: nothing runs.
        (cl-letf (((symbol-function 'read-event) (lambda (&rest _) (list 'mouse-1 press))))
          (lispm-desktop-platinum-press press (lambda (_) nil) (lambda () (cl-incf ran))))
        (should (= ran 1))))))

(ert-deftest lispm-desktop-test-drag-swaps-windows ()
  "A title bar dropped on another window swaps the two, columns permitting."
  (lispm-desktop-test--with-layout
   (let* ((session (lispm-desktop-test--session "lispm-desktop-test session 8"))
          (a (lispm-desktop-test--file "lispm-desktop-test-g.txt"))
          (b (lispm-desktop-test--file "lispm-desktop-test-h.txt")))
     (switch-to-buffer session)
     (switch-to-buffer a)
     (let* ((file-window (selected-window))
            (lower (split-window-below)))
       (set-window-buffer lower b)
       (cl-flet ((drag (from to)
                   (lispm-desktop-platinum-drag-window
                    (list 'drag-mouse-1 (list from 'tab-line '(0 . 0) 0)
                          (list to 'tab-line '(0 . 0) 0)))))
         ;; Two files trade places.
         (drag file-window lower)
         (should (eq (window-buffer file-window) b))
         (should (eq (window-buffer lower) a))
         ;; A file dropped on the session does not move.
         (drag lower (get-buffer-window session))
         (should (eq (window-buffer (get-buffer-window session)) session)))))))

(ert-deftest lispm-desktop-test-file-icons ()
  "Files are shown with the document of their kind."
  (should (equal (lispm-ui-file-icon-name "a.el") "document-lisp"))
  (should (equal (lispm-ui-file-icon-name "a.rs") "document-code"))
  (should (equal (lispm-ui-file-icon-name "README.md") "document-markdown"))
  (should (equal (lispm-ui-file-icon-name "notes.org") "document-org"))
  (should (equal (lispm-ui-file-icon-name "a.png") "document-image"))
  (should (equal (lispm-ui-file-icon-name "LICENSE") "document"))
  (dolist (name '("document-lisp" "document-code" "document-markdown" "document-org"
                  "folder-git" "lispm" "robot"))
    (should (file-exists-p (expand-file-name (format "icons/os9/%s.svg" name) lispm-desktop-directory)))))

(provide 'lispm-desktop-test-menus-and-buffers)
;;; lispm-desktop-test-menus-and-buffers.el ends here
