;;; lispm-desktop-test-window-management.el --- Window management tests  -*- lexical-binding: t; -*-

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

;;;; Applications and the App Store

(require 'package-vc)

(ert-deftest lispm-desktop-test-define-app ()
  "An application defined comes after the others in the Application menu;
defined again it keeps its place; removed, it goes, and the desktop comes in
front if it was there.  The applications' list is never changed in place."
  (let* ((original lispm-desktop-apps)
         (copy (copy-tree original))
         (lispm-desktop-apps original)
         (lispm-desktop-apps--frontmost nil))
    (lispm-desktop-define-app 'elfeed :name "Elfeed" :activate #'ignore)
    (should (eq (car (car (last lispm-desktop-apps))) 'elfeed))
    (lispm-desktop-define-app 'other :name "Other" :activate #'ignore)
    (lispm-desktop-define-app 'elfeed :name "Feeds" :activate #'ignore)
    (should (equal (last (mapcar #'car lispm-desktop-apps) 2) '(elfeed other)))
    (should (equal (plist-get (alist-get 'elfeed lispm-desktop-apps) :name) "Feeds"))
    (setq lispm-desktop-apps--frontmost 'elfeed)
    (lispm-desktop-remove-app 'elfeed)
    (should-not (assq 'elfeed lispm-desktop-apps))
    (should (eq (lispm-desktop-apps-frontmost) 'desktop))
    (should (equal original copy))))

(ert-deftest lispm-desktop-test-apps-functions-may-be-lambdas ()
  "An application's :visible, :running and :menus may be lambdas as well as
named functions; one whose function is not defined does not run."
  (let ((lispm-desktop-apps `((desktop :name "Desktop" :activate ignore)
                              (shown :name "Shown" :activate ignore :visible ,(lambda () t)
                                     :menus ,(lambda () '((m "File" ignore))))
                              (hidden :name "Hidden" :activate ignore :visible ,(lambda () nil))
                              (missing :name "Missing" :activate ignore
                                       :visible lispm-desktop-test-no-such-function)))
        (lispm-desktop-apps--frontmost 'shown))
    (should (equal (mapcar #'car (lispm-desktop-apps--available)) '(desktop shown)))
    (should (equal (lispm-desktop-apps-menus) '((m "File" ignore))))))

(ert-deftest lispm-desktop-test-apps-full-screen ()
  "The floating windows hide only behind the editor or the browser filling
the screen; any other application in front leaves them shown."
  (let ((lispm-desktop-browser-floating nil))
    (cl-letf (((symbol-function 'lispm-desktop-editor-floating-p) #'ignore)
              ((symbol-function 'lispm-desktop-browser-floating-p) #'ignore))
      (should (lispm-desktop-apps-full-screen-p 'editor))
      (should (lispm-desktop-apps-full-screen-p 'browser))
      (should-not (lispm-desktop-apps-full-screen-p 'desktop))
      (should-not (lispm-desktop-apps-full-screen-p 'elfeed)))
    (cl-letf (((symbol-function 'lispm-desktop-editor-floating-p) #'ignore)
              ((symbol-function 'lispm-desktop-browser-floating-p) #'always))
      (should-not (lispm-desktop-apps-full-screen-p 'browser)))
    (let ((lispm-desktop-browser-floating t))
      (cl-letf (((symbol-function 'lispm-desktop-editor-floating-p) #'always))
        (should-not (lispm-desktop-apps-full-screen-p 'editor))
        (should-not (lispm-desktop-apps-full-screen-p 'browser))))))

(ert-deftest lispm-desktop-test-browser-show-from-child-frame-floats ()
  "Opening the browser from a floating child frame (such as Control Panel
during OAuth sign-in) opens a floating browser window instead of entering
full screen, so open floating apps stay visible and the dialog is never split."
  (require 'lispm-desktop-browser)
  (let ((lispm-desktop-browser-floating nil)
        (opened nil))
    (cl-letf (((symbol-function 'lispm-desktop-browser-floating-p) #'ignore)
              ((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore)
              ((symbol-function 'lispm-desktop-apps-floating-look-p) #'ignore)
              ((symbol-function 'lispm-desktop-browser-workspace-p) #'ignore)
              ((symbol-function 'frame-parent) (lambda (_f) 'root-screen))
              ((symbol-function 'lispm-desktop-browser--show-floating)
               (lambda (&optional _shown) (setq opened 'floating)))
              ((symbol-function 'lispm-desktop-browser--show-full-screen)
               (lambda (&optional _shown) (setq opened 'full-screen))))
      (lispm-desktop-browser-show)
      (should (eq opened 'floating)))))

(ert-deftest lispm-desktop-test-browser-full-screen-selects-root-screen ()
  "Full-screen browser switches to the root screen before entering the Browser
workspace so it never splits a child frame."
  (require 'lispm-desktop-browser)
  (let ((root (selected-frame))
        (focused nil)
        (entered-on nil))
    (cl-letf (((symbol-function 'lispm-desktop-editor-hide) #'ignore)
              ((symbol-function 'lispm-desktop-apps-screen) (lambda () root))
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (f &optional _norecord) (setq focused f)))
              ((symbol-function 'lispm-desktop-apps-set-frontmost) #'ignore)
              ((symbol-function 'lispm-desktop-workspace-enter)
               (lambda (_name &optional _dir)
                 (setq entered-on (selected-frame))
                 nil))
              ((symbol-function 'lispm-browser-tabs) #'ignore)
              ((symbol-function 'xwidget-webkit-browse-url) #'ignore)
              ((symbol-function 'lispm-desktop-browser--ensure-layout) #'ignore))
      (lispm-desktop-browser--show-full-screen)
      (should (eq focused root))
      (should (eq entered-on root)))))

(ert-deftest lispm-desktop-test-browser-floating-discards-tiny-geometry-and-raises ()
  "Opening the floating browser discards stale tiny saved geometry, shows and
raises the frame before creating WebKit views, and fits xwidgets."
  (require 'lispm-desktop-browser)
  (let ((lispm-desktop-app-window--geometry '((browser 10 10 200 100)))
        (lispm-desktop-browser--frame nil)
        (screen (selected-frame))
        (events nil)
        (applied-geom nil))
    (cl-letf (((symbol-function 'lispm-desktop-apps-screen) (lambda () screen))
              ((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore)
              ((symbol-function 'lispm-desktop-tty-p) #'ignore)
              ((symbol-function 'lispm-desktop--select-tab) #'ignore)
              ((symbol-function 'lispm-browser-tabs) #'ignore)
              ((symbol-function 'lispm-desktop-browser--default-geometry)
               (lambda (_s) '(20 40 1200 800)))
              ((symbol-function 'lispm-desktop-app-window-make-frame)
               (lambda (_id _s)
                 (push (list 'make (alist-get 'browser lispm-desktop-app-window--geometry)) events)
                 screen))
              ((symbol-function 'lispm-desktop-browser--unshade) #'ignore)
              ((symbol-function 'lispm-desktop-apps--geometry)
               (lambda (_f) (or applied-geom '(10 10 200 100))))
              ((symbol-function 'lispm-desktop-apps-apply-window-geometry)
               (lambda (_f place)
                 (setq applied-geom place)
                 (push (list 'resize place) events)))
              ((symbol-function 'lispm-desktop-apps-show-window)
               (lambda (_f) (push 'show events)))
              ((symbol-function 'lispm-desktop-platinum-raise-window)
               (lambda (_f) (push 'raise events)))
              ((symbol-function 'lispm-desktop-browser--window) #'ignore)
              ((symbol-function 'xwidget-webkit-browse-url)
               (lambda (&rest _) (push 'xwidget events)))
              ((symbol-function 'lispm-desktop-browser--ensure-layout)
               (lambda () (push 'layout events)))
              ((symbol-function 'lispm-desktop-browser--fit-address)
               (lambda () (push 'fit-address events)))
              ((symbol-function 'lispm-desktop-browser--fit-xwidgets)
               (lambda (_f) (push 'fit-xwidgets events)))
              ((symbol-function 'select-frame-set-input-focus) #'ignore)
              ((symbol-function 'lispm-desktop-apps-set-frontmost) #'ignore))
      (lispm-desktop-browser--show-floating)
      (setq events (nreverse events))
      ;; Stale tiny saved geometry was dropped before make-frame.
      (should (equal (car events) '(make nil)))
      ;; Frame was resized to usable default geometry, shown, and raised before xwidget creation.
      (should (equal applied-geom '(20 40 1200 800)))
      (should (memq 'raise events))
      (should (< (cl-position 'show events) (cl-position 'xwidget events)))
      (should (< (cl-position 'raise events) (cl-position 'xwidget events)))
      (should (< (cl-position 'xwidget events) (cl-position 'fit-xwidgets events))))))

(ert-deftest lispm-desktop-test-app-window-follows-frontmost ()
  "An application's window hides behind the full-screen editor and shows
again with the desktop in front."
  (let ((lispm-desktop-app-window--frames `((elfeed . ,(selected-frame))))
        (visible t)
        (calls nil))
    (cl-letf (((symbol-function 'frame-visible-p) (lambda (_frame) visible))
              ((symbol-function 'lispm-desktop-platinum-show-window)
               (lambda (_frame) (push 'show calls) (setq visible t)))
              ((symbol-function 'lispm-desktop-platinum-hide-window)
               (lambda (_frame) (push 'hide calls) (setq visible nil)))
              ((symbol-function 'lispm-desktop-platinum-raise-window) #'ignore)
              ((symbol-function 'lispm-desktop-editor-floating-p) #'ignore))
      (lispm-desktop-app-window--follow-frontmost 'editor)
      (lispm-desktop-app-window--follow-frontmost 'desktop)
      (lispm-desktop-app-window--follow-frontmost 'elfeed)
      (should (equal (nreverse calls) '(hide show))))))

(ert-deftest lispm-desktop-test-app-window-no-hscroll ()
  "A floating window's own buffer, drawn to the window's width, never
scrolls sideways after point, as the App Store's did when scrolling left
point after a line of its grid."
  (with-temp-buffer
    (lispm-desktop-app-window-mode)
    (should-not auto-hscroll-mode)
    (should truncate-lines))
  (with-temp-buffer
    (lispm-desktop-store-mode)
    (should-not auto-hscroll-mode)))

(ert-deftest lispm-desktop-test-app-window-close-box ()
  "The close box of an application's window returns a non-default buffer
to the application's default buffer, and closes the floating window when
already on the default buffer."
  (let ((closed nil)
        (win (selected-window))
        (old-header (window-parameter (selected-window) 'header-line-format))
        (old-mode (window-parameter (selected-window) 'mode-line-format)))
    (cl-letf (((symbol-function 'lispm-desktop-app-window-close) (lambda (id) (setq closed id)))
              ((symbol-function 'lispm-desktop-platinum-confirm-close) (lambda (_buf) t)))
      (save-window-excursion
        (delete-other-windows)
        (let ((frame (selected-frame))
              (lispm-desktop-apps '((elfeed :mode elfeed-search-mode)))
              (default-buf (get-buffer-create " *test-elfeed-default*"))
              (sub-buf (get-buffer-create " *test-elfeed-entry*")))
          (set-frame-parameter frame 'lispm-desktop-window-kind 'elfeed)
          (set-frame-parameter frame 'lispm-desktop-app-window 'elfeed)
          (set-frame-parameter frame 'lispm-desktop-app-ui 'elfeed)
          (unwind-protect
              (progn
                (with-current-buffer default-buf
                  (setq major-mode 'elfeed-search-mode
                        lispm-desktop-app-ui--app 'elfeed))
                (with-current-buffer sub-buf
                  (setq major-mode 'elfeed-show-mode
                        lispm-desktop-app-ui--app 'elfeed))
                (set-window-buffer (selected-window) sub-buf)
                ;; First close on non-default buffer returns to default buffer without closing frame.
                (lispm-desktop-app-window-close-box (selected-window))
                (should-not closed)
                (should (eq (window-buffer (selected-window)) default-buf))
                ;; Second close when already on default buffer closes the application frame.
                (lispm-desktop-app-window-close-box (selected-window))
                (should (eq closed 'elfeed)))
            (set-frame-parameter frame 'lispm-desktop-window-kind nil)
            (set-frame-parameter frame 'lispm-desktop-app-window nil)
            (set-window-parameter win 'header-line-format old-header)
            (set-window-parameter win 'mode-line-format old-mode)
            (when (buffer-live-p default-buf) (kill-buffer default-buf))
            (when (buffer-live-p sub-buf) (kill-buffer sub-buf))))))))

(defmacro lispm-desktop-test--with-window-kinds (frames &rest body)
  "Run BODY among the fake FRAMES, as `lispm-desktop-test--with-frames' does,
each a floating window of the kind its parameter `lispm-desktop-window-kind'
names, registered as open.  In BODY, `selected' is the frame selected,
`focused' the frames given the keyboard, the latest first, `after' the
frames whose keyboard went on, `behind' the window it went on to, its
application in front, or nil for the screen, `activated' how often the
desktop came in front, and `hidden' whether the desktop is hidden in the
Dock.  A window is at (1 2 300 200), or at its parameter `geometry'."
  (declare (indent 1))
  `(lispm-desktop-test--with-frames ,frames
       (let ((lispm-desktop-app-window--frames nil)
             (lispm-desktop-app-window--pool nil)
             (lispm-desktop-app-window--geometry nil)
             (lispm-desktop-apps--frontmost nil)
             (lispm-desktop-apps-frontmost-functions (list #'lispm-desktop-app-window--follow-frontmost))
             (selected 'screen)
             (focused nil)
             (after nil)
             (behind nil)
             (activated 0)
             (hidden nil))
         (dolist (frame (mapcar #'car parameters))
           (when-let* ((id (frame-parameter frame 'lispm-desktop-window-kind)))
             (push (cons id frame) lispm-desktop-app-window--frames)))
         (setq lispm-desktop-app-window--frames (nreverse lispm-desktop-app-window--frames))
         (cl-letf (((symbol-function 'selected-frame) (lambda () selected))
                   ((symbol-function 'select-frame-set-input-focus)
                    (lambda (frame &rest _) (setq selected frame) (push frame focused)))
                   ((symbol-function 'lispm-desktop-apps-focus-after)
                    (lambda (frame)
                      (push frame after)
                      (setq selected (or behind 'screen))
                      (when behind
                        (lispm-desktop-apps-set-frontmost (frame-parameter behind 'lispm-desktop-app)))
                      behind))
                   ((symbol-function 'lispm-desktop-activate)
                    (lambda () (cl-incf activated) (lispm-desktop-apps-set-frontmost 'desktop)))
                   ((symbol-function 'lispm-desktop-apps-hidden-p) (lambda (&optional _) hidden))
                   ((symbol-function 'lispm-desktop-apps-screen) (lambda () 'screen))
                   ((symbol-function 'lispm-desktop-apps--geometry)
                    (lambda (frame) (or (frame-parameter frame 'geometry) '(1 2 300 200))))
                   ((symbol-function 'lispm-desktop-apps-keep-on-desktop) #'ignore)
                   ((symbol-function 'lispm-desktop-platinum-show-window)
                    (lambda (frame) (set-frame-parameter frame 'visibility t)))
                   ((symbol-function 'lispm-desktop-platinum-hide-window)
                    (lambda (frame) (set-frame-parameter frame 'visibility nil)))
                   ((symbol-function 'lispm-desktop-platinum-raise-window) (lambda (frame) (push frame raised)))
                   ((symbol-function 'lispm-desktop-platinum-rolled-up-height)
                    (lambda (frame) (frame-parameter frame 'rolled)))
                   ((symbol-function 'lispm-desktop-platinum-roll-down)
                    (lambda (frame _height) (set-frame-parameter frame 'rolled nil)))
                   ((symbol-function 'frame-root-window) (lambda (&optional _) (selected-window)))
                   ((symbol-function 'delete-frame)
                    (lambda (&optional frame _force)
                      (run-hook-with-args 'delete-frame-functions frame)
                      (setq parameters (assq-delete-all frame parameters)))))
           (let ((delete-frame-functions (list #'lispm-desktop-app-window--forget)))
             ,@body)))))

(defconst lispm-desktop-test--window-kinds
  '((screen (visibility . t))
    (finder (lispm-desktop-window-kind . finder) (lispm-desktop-app . desktop) (visibility . t))
    (settings-appearance (lispm-desktop-window-kind . settings-appearance)
                         (lispm-desktop-app . settings-appearance) (visibility . t))
    (store (lispm-desktop-window-kind . store) (lispm-desktop-app . store) (visibility . t))
    (editor (lispm-desktop-window-kind . editor) (lispm-desktop-app . editor) (visibility . t))
    (browser (lispm-desktop-window-kind . browser) (lispm-desktop-app . browser) (visibility . t)))
  "The fake floating windows of `lispm-desktop-test--with-window-kinds':
the Finder window, Control Panels, the App Store and the floating editor
and browser, all shown.")

(ert-deftest lispm-desktop-test-app-window-kinds-follow-frontmost ()
  "The floating windows hide from the full-screen editor, the floating
browser only from it; they show again with the desktop, and the window of
the application in front comes over the others, the Finder window
excepted, and the floating editor too, whose own code shows and hides it."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (let ((lispm-desktop-browser-floating t)
          (floating nil))
      (cl-letf (((symbol-function 'lispm-desktop-editor-floating-p) (lambda () floating)))
        (cl-flet ((shown () (seq-filter #'frame-visible-p '(finder settings-appearance store editor browser))))
          (lispm-desktop-apps-set-frontmost 'editor)
          (should (equal (shown) '(editor)))
          (setq raised nil)
          (lispm-desktop-apps-set-frontmost 'desktop)
          (should (equal (shown) '(finder settings-appearance store editor browser)))
          (should-not raised)
          (lispm-desktop-apps-set-frontmost 'store)
          (should (equal raised '(store)))
          (setq floating t raised nil)
          (lispm-desktop-apps-set-frontmost 'editor)
          (should (equal (shown) '(finder settings-appearance store editor browser)))
          (should (equal raised '(editor)))
          (setq lispm-desktop-browser-floating nil)
          (lispm-desktop-apps-set-frontmost 'store)
          (should (equal (shown) '(finder settings-appearance store editor browser))))))))

(ert-deftest lispm-desktop-test-app-window-close-bookkeeping ()
  "A floating window closed, by its close box or deleted as by C-x 5 0, is
remembered where it was, at the height it rolls down to; the keyboard goes
on only when it had it, and the desktop comes in front only when the
window's application was in front.  A window closed twice is closed once."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (set-frame-parameter 'settings-appearance 'rolled 500)
    (lispm-desktop-apps-set-frontmost 'store)
    ;; Control Panels, behind the App Store and without the keyboard.
    (lispm-desktop-app-window-close 'settings-appearance)
    (should-not (lispm-desktop-app-window-open-p 'settings-appearance))
    (should-not (frame-parameter 'settings-appearance 'rolled))
    (should (equal (alist-get 'settings-appearance lispm-desktop-app-window--geometry) '(1 2 300 200)))
    (should-not after)
    (should (eq (lispm-desktop-apps-frontmost) 'store))
    ;; The App Store, in front and with the keyboard, deleted as by C-x 5 0.
    (setq selected 'store)
    (set-frame-parameter 'store 'geometry '(10 20 640 640))
    (delete-frame 'store)
    (should-not (lispm-desktop-app-window-open-p 'store))
    (should (equal (alist-get 'store lispm-desktop-app-window--geometry) '(10 20 640 640)))
    (should (equal after '(store)))
    (should (eq (lispm-desktop-apps-frontmost) 'desktop))
    (lispm-desktop-app-window--retire 'store)
    (should (equal after '(store)))))

(defconst lispm-desktop-test--windows-behind
  '((screen (visibility . t))
    (outer-a (lispm-desktop-platinum-frames . a) (parent-frame . screen) (visibility . t))
    (a (lispm-desktop-window . t) (parent-frame . outer-a) (lispm-desktop-platinum-frame . outer-a)
       (lispm-desktop-app . settings-appearance) (visibility . t))
    (b (lispm-desktop-window . t) (parent-frame . screen) (lispm-desktop-app . editor))
    (outer-c (lispm-desktop-platinum-frames . c) (parent-frame . screen) (visibility . t))
    (c (lispm-desktop-window . t) (parent-frame . outer-c) (lispm-desktop-platinum-frame . outer-c)
       (lispm-desktop-app . desktop) (visibility . t)))
  "Floating windows over the screen for `lispm-desktop-test--with-frames':
A framed in front, B hidden, C framed at the back.")

(ert-deftest lispm-desktop-test-empty-workspace-needs-no-native-stacking-order ()
  "Skip system window ordering when there are no floating windows."
  (cl-letf (((symbol-function 'lispm-desktop-apps-windows) (lambda (_screen) nil))
            ((symbol-function 'frame-list-z-order)
             (lambda (&optional _parent) (ert-fail "Unexpected native window query"))))
    (should-not (lispm-desktop-apps-windows-in-order 'screen))
    (should-not (lispm-desktop-apps-windows-out-in-order 'screen))))

(ert-deftest lispm-desktop-test-focus-after-goes-to-the-window-behind ()
  "A floating window going away gives the keyboard to the window shown
right behind it, as Mac OS 9 made the next window active, and puts that
window's application in front; with none behind, the screen takes the
keyboard.  While the screen is hidden in the Dock, the window after is
the one in front of those out on the computer's screen, and with none
left the keyboard stays where it is."
  (lispm-desktop-test--with-frames lispm-desktop-test--windows-behind
    (let ((lispm-desktop-apps--frontmost 'settings-appearance)
          (lispm-desktop-apps-frontmost-functions nil)
          (order '(outer-a a b outer-c c))
          (top '(screen))
          (focused nil))
      (cl-letf (((symbol-function 'frame-list-z-order)
                 (lambda (&optional parent) (if (eq parent 'screen) order top)))
                ((symbol-function 'select-frame-set-input-focus)
                 (lambda (frame &rest _) (push frame focused))))
        (should (equal (lispm-desktop-apps-windows-in-order 'screen) '(a b c)))
        (should (eq (lispm-desktop-apps-focus-after 'a) 'c))
        (should (equal focused '(c)))
        (should (eq (lispm-desktop-apps-frontmost) 'desktop))
        (setq order '(outer-c c) lispm-desktop-apps--frontmost 'settings-appearance)
        (should-not (lispm-desktop-apps-focus-after 'c))
        (should (equal focused '(screen c)))
        (should (eq (lispm-desktop-apps-frontmost) 'settings-appearance))
        ;; Hidden in the Dock, with C out on the computer's screen.
        (set-frame-parameter 'screen 'lispm-desktop-hidden t)
        (set-frame-parameter 'outer-c 'parent-frame nil)
        (set-frame-parameter 'c 'lispm-desktop-out 'screen)
        (setq top '(outer-c c screen) focused nil)
        (should (eq (lispm-desktop-apps-focus-after 'a) 'c))
        (should (equal focused '(c)))
        (should (eq (lispm-desktop-apps-frontmost) 'desktop))
        (should-not (lispm-desktop-apps-focus-after 'c))
        (should (equal focused '(c)))))))

(ert-deftest lispm-desktop-test-focus-skips-rolled-windows ()
  "Cycling and giving up the keyboard both skip invisible documents."
  (lispm-desktop-test--with-frames lispm-desktop-test--windows-behind
    (let ((lispm-desktop-apps--frontmost 'desktop)
          (lispm-desktop-apps-frontmost-functions nil)
          (selected 'a))
      (cl-letf (((symbol-function 'selected-frame) (lambda () selected))
                ((symbol-function 'select-frame-set-input-focus)
                 (lambda (frame &rest _) (setq selected frame)))
                ((symbol-function 'lispm-desktop-apps-screen) (lambda () 'screen))
                ((symbol-function 'frame-list-z-order) (lambda (&optional _) '(outer-a a b outer-c c)))
                ((symbol-function 'lispm-desktop-apps-next)
                 (lambda () (interactive) (ert-fail "Reopened a rolled-up application"))))
        (set-frame-parameter 'b 'visibility t)
        (set-frame-parameter 'b 'lispm-desktop-platinum-rolled-up '(note . 210))
        (should (eq (lispm-desktop-apps-next-window) 'c))
        (should (eq (lispm-desktop-apps-next-window) 'screen))
        (should (eq (lispm-desktop-apps-next-window) 'a))
        (should (eq (lispm-desktop-apps-focus-after 'a) 'c))
        (set-frame-parameter 'c 'lispm-desktop-platinum-rolled-up '(finder . 400))
        (should-not (lispm-desktop-apps-focus-after 'a))
        (should (eq selected 'screen))
        (set-frame-parameter 'a 'visibility 'icon)
        (should (eq (lispm-desktop-apps-next-window) 'screen))
        (set-frame-parameter 'screen 'lispm-desktop-hidden t)
        (should-not (lispm-desktop-apps-next-window))))))

(ert-deftest lispm-desktop-test-rolled-body-rejects-keys-after-reselection ()
  "A title drag selecting a rolled-up window cannot enable invisible edits."
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer nil (current-buffer))
      (let ((frame (selected-frame))
            (yielded 0)
            (rolled nil)
            (arrows 0))
        (use-local-map (make-sparse-keymap))
        (local-set-key [right] (lambda () (interactive) (cl-incf arrows)))
        (cl-letf (((symbol-function 'lispm-desktop-app-window-id) (lambda (_) 'finder))
                  ((symbol-function 'lispm-desktop-platinum-rolled-up-height) (lambda (_) rolled))
                  ((symbol-function 'lispm-desktop-platinum-roll-up)
                   (lambda (_frame _height) (setq rolled 400)))
                  ((symbol-function 'lispm-desktop-platinum-roll-down)
                   (lambda (_frame _height) (setq rolled nil)))
                  ;; Simulate reselection by leaving this frame selected.
                  ((symbol-function 'lispm-desktop-apps-focus-after)
                   (lambda (_) (cl-incf yielded))))
          (lispm-desktop-app-window-toggle-roll frame)
          (should (= yielded 1))
          (execute-kbd-macro [?X right])
          (should (equal (buffer-string) ""))
          (should (= arrows 0))
          (lispm-desktop-app-window-toggle-roll frame)
          (should-not (memq #'lispm-desktop-app-window--guard-rolled-body pre-command-hook))
          (execute-kbd-macro [?X right])
          (should (equal (buffer-string) "X"))
          (should (= arrows 1)))))))

(ert-deftest lispm-desktop-test-rolled-documents-expand-on-explicit-open-only ()
  "A menu closing skips a collapsed Finder or note.  Opening expands it."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (let ((lispm-desktop-finder--had-focus t))
      (lispm-desktop-apps-set-frontmost 'desktop)
      (set-frame-parameter 'finder 'rolled 400)
      (lispm-desktop-app-window--refocus)
      (should-not focused)
      (lispm-desktop-app-window-present 'finder)
      (should-not (lispm-desktop-app-window-rolled-p 'finder))
      (should (eq selected 'finder)))
    (setq selected 'screen focused nil)
    (set-frame-parameter 'store 'rolled 210)
    (lispm-desktop-apps-set-frontmost 'stickies)
    (cl-letf (((symbol-function 'lispm-desktop-app-stickies--front-frame) (lambda () 'store))
              ((symbol-function 'lispm-desktop-app-stickies--frame) (lambda (_) 'store))
              ((symbol-function 'lispm-stickies-note-buffers) (lambda (&optional _) '(note))))
      (dlet ((features (cons 'lispm-stickies features)))
        (lispm-desktop-app-stickies--refocus)
        (should-not focused))
      (lispm-desktop-app-stickies-open)
      (should-not (lispm-desktop-app-window-rolled-p 'store))
      (should (eq selected 'store)))))

(ert-deftest lispm-desktop-test-rolled-note-hands-menus-to-sibling ()
  "The note that receives the keyboard also gets menu commands and focus."
  (lispm-desktop-test--with-frames
      '((screen (visibility . t))
        (a (visibility . t) (parent-frame . screen) (lispm-desktop-window . t)
           (lispm-desktop-window-kind . a) (lispm-desktop-app . stickies)
           (lispm-desktop-platinum-rolled-up . (note . 200)))
        (b (visibility . t) (parent-frame . screen) (lispm-desktop-window . t)
           (lispm-desktop-window-kind . b) (lispm-desktop-app . stickies)))
    (let ((selected 'a)
          (order '(a b))
          (lispm-desktop-apps--frontmost 'stickies)
          (lispm-desktop-apps-frontmost-functions '(lispm-desktop-app-window--follow-frontmost))
          (lispm-desktop-platinum-menu-closed-hook '(lispm-desktop-app-stickies--refocus
                                                    lispm-desktop-app-window--refocus))
          (lispm-desktop-app-window--frames '((a . a) (b . b)))
          (lispm-desktop-app-window-kinds '((a :app stickies :refocus-p ignore)
                                            (b :app stickies :refocus-p ignore)))
          acted)
      (cl-letf (((symbol-function 'frame-list-z-order) (lambda (&optional _) order))
                ((symbol-function 'raise-frame)
                 (lambda (frame &rest _) (setq order (cons frame (remq frame order)))))
                ((symbol-function 'selected-frame) (lambda () selected))
                ((symbol-function 'select-frame-set-input-focus)
                 (lambda (frame &rest _) (setq selected frame) (raise-frame frame)))
                ((symbol-function 'lispm-desktop-app-stickies--frames) (lambda () '(b a)))
                ((symbol-function 'lispm-desktop-app-stickies--key) #'ignore))
        ;; A is registered first.  The frontmost hook must raise B when
        ;; collapsing A passes the keyboard to B.
        (lispm-desktop-app-window--yield-keyboard 'a)
        (should (eq selected 'b))
        (should (equal order '(b a)))
        ;; A rolled title can still be stacked over an open note.  The
        ;; menu moves focus to the screen until its action or Escape.
        (setq order '(a b) selected 'screen)
        (dlet ((features (cons 'lispm-stickies features)))
          (run-hooks 'lispm-desktop-platinum-menu-closed-hook))
        (should (eq selected 'b))
        (setq order '(a b) selected 'screen)
        (let ((item (lispm-desktop-app-stickies--item
                     "Paste" (lambda () (interactive) (setq acted (selected-frame))))))
          (funcall (plist-get item :action)))
        (should (eq acted 'b))
        (should (lispm-desktop-app-window-rolled-p 'a))
        ;; Detached notes use their own stacking order.  When every note
        ;; is rolled up the first title is still available to reopen.
        (set-frame-parameter 'screen 'lispm-desktop-hidden t)
        (dolist (note '(a b))
          (set-frame-parameter note 'parent-frame nil)
          (set-frame-parameter note 'lispm-desktop-out 'screen))
        (set-frame-parameter 'a 'lispm-desktop-platinum-rolled-up nil)
        (should (eq (lispm-desktop-app-stickies--front-frame) 'b))
        (dolist (note '(a b))
          (set-frame-parameter note 'lispm-desktop-platinum-rolled-up '(note . 200)))
        (should (eq (lispm-desktop-app-stickies--front-frame) 'b))))))

(ert-deftest lispm-desktop-test-workspaces-focus-editor-from-finder ()
  "A child frame's default tab must not keep focus after a switch."
  (save-window-excursion
    (with-temp-buffer
      (let ((finder (current-buffer)))
        (with-temp-buffer
          (let* ((lispm-desktop-workspace--registry nil)
                 (editor (current-buffer))
                 (screen (selected-frame))
                 (selected 'finder)
                 (lispm-desktop-editor--frame nil)
                 (lispm-desktop-editor--closed nil)
                 (lispm-desktop-apps--frontmost 'desktop)
                 (lispm-desktop-apps-frontmost-functions nil)
                 (keys (make-sparse-keymap))
                 (switched nil))
            ;; Use the desktop's own bindings and tab remap in an isolated
            ;; keymap.  The next key goes to the buffer that got focus.
            (with-current-buffer finder (use-local-map keys))
            (keymap-set keys "C-<tab>" #'tab-next)
            (cl-letf (((symbol-function 'keymap-global-set)
                       (lambda (key command) (keymap-set keys key command))))
              (lispm-desktop-setup-workspaces))
            (cl-letf (((symbol-function 'selected-frame) (lambda () selected))
                      ((symbol-function 'lispm-desktop-apps-screen) (lambda () screen))
                      ((symbol-function 'select-frame-set-input-focus)
                       (lambda (frame &rest _)
                         (setq selected frame)
                         (set-window-buffer nil editor)))
                      ((symbol-function 'lispm-desktop-apps-floating-look-p) #'ignore)
                      ((symbol-function 'lispm-desktop-editor--in-workspace-p) #'always)
                      ((symbol-function 'lispm-desktop-editor--show-strip) #'ignore)
                      ((symbol-function 'lispm-desktop-editor--render-strip) #'ignore)
                      ((symbol-function 'lispm-desktop-editor-workspaces) (lambda () '("A" "B")))
                      ((symbol-function 'lispm-desktop-editor--current-workspace) (lambda () "A"))
                      ((symbol-function 'lispm-ui-popup-graphic-p) #'always)
                      ((symbol-function 'lispm-desktop-workspaces-choose)
                       (lambda (step &rest _)
                         (lispm-desktop-workspaces--read screen '("A" "B") step 2 #'ignore)))
                      ((symbol-function 'tab-bar-switch-to-tab)
                       (lambda (name) (push (cons selected name) switched))))
              (set-window-buffer nil finder)
              (execute-kbd-macro [?\C-c ?w escape])
              (should (eq selected 'finder))
              (should-not switched)
              (dolist (events '([?\C-c ?w return ?X] [C-tab ?X]))
                (setq selected 'finder)
                (set-window-buffer nil finder)
                (execute-kbd-macro events)
                (should (eq selected screen))
                (should (equal (pop switched) (cons screen "B")))))
            (should (equal (with-current-buffer finder (buffer-string)) ""))
            (should (equal (with-current-buffer editor (buffer-string)) "XX"))))))))

(ert-deftest lispm-desktop-test-workspaces-unroll-floating-editor ()
  "Switching to a workspace leaves a floating editor in its own frame."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (let ((lispm-desktop-editor--frame 'editor)
          (lispm-desktop-editor--closed t))
      (setq selected 'finder)
      (set-frame-parameter 'editor 'rolled 500)
      (lispm-desktop-editor--focus)
      (should (eq selected 'editor))
      (should (eq (lispm-desktop-editor-frame) 'editor))
      (should-not (lispm-desktop-app-window-rolled-p 'editor))
      (should-not lispm-desktop-editor--closed))))

(ert-deftest lispm-desktop-test-app-window-close-focuses-the-window-behind ()
  "A window closed with the keyboard gives it to the window behind, whose
application comes in front rather than the desktop.  A window closed from
its application's menu had the keyboard, which the menu bar holds only
for the menu; the Finder window only when it had it last."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (let ((lispm-desktop-browser-floating t)
          (lispm-desktop-finder--had-focus nil))
      (cl-letf (((symbol-function 'lispm-desktop-editor-floating-p) #'always))
        ;; The App Store in front, closed by its close box.
        (lispm-desktop-apps-set-frontmost 'store)
        (setq selected 'store behind 'editor)
        (lispm-desktop-app-window-close 'store)
        (should (equal after '(store)))
        (should (eq selected 'editor))
        (should (eq (lispm-desktop-apps-frontmost) 'editor))
        ;; Control Panels in front, closed from its File menu.
        (lispm-desktop-apps-set-frontmost 'settings-appearance)
        (setq selected 'screen behind 'browser)
        (lispm-desktop-app-window-close 'settings-appearance)
        (should (equal after '(settings-appearance store)))
        (should (eq selected 'browser))
        (should (eq (lispm-desktop-apps-frontmost) 'browser))
        ;; The Finder window, closed from the desktop's File menu while the
        ;; desktop had the keyboard.
        (lispm-desktop-apps-set-frontmost 'desktop)
        (setq selected 'screen)
        (lispm-desktop-app-window-close 'finder)
        (should (equal after '(settings-appearance store)))
        (should (eq selected 'screen))))))

(ert-deftest lispm-desktop-test-editor-close-focuses-the-window-behind ()
  "The floating editor closed gives the keyboard to the window behind it,
the desktop left behind; with no window behind, the desktop comes in
front."
  (let ((lispm-desktop-editor--closed nil)
        (lispm-desktop-editor--frame 'editor)
        (behind 'finder)
        (hidden nil)
        (activated 0))
    (cl-letf (((symbol-function 'lispm-desktop-editor-floating-p) #'always)
              ((symbol-function 'lispm-desktop-apps-focus-after) (lambda (_) behind))
              ((symbol-function 'lispm-desktop-platinum-hide-window) (lambda (frame) (push frame hidden)))
              ((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore)
              ((symbol-function 'lispm-desktop-activate) (lambda () (cl-incf activated))))
      (lispm-desktop-editor-close)
      (should lispm-desktop-editor--closed)
      (should (equal hidden '(editor)))
      (should (= activated 0))
      (setq behind nil)
      (lispm-desktop-editor-close)
      (should (= activated 1)))))

(ert-deftest lispm-desktop-test-browser-window-passes-the-keyboard ()
  "The floating browser's window deleted with the keyboard gives it to the
window behind; going full screen, to the screen it then fills."
  (lispm-desktop-test--with-window-kinds
      (cons '(stand-in (lispm-desktop-app . browser) (visibility . t))
            lispm-desktop-test--window-kinds)
    (let ((lispm-desktop-browser--frame 'browser)
          (lispm-desktop-browser-floating t))
      (cl-letf (((symbol-function 'lispm-desktop-browser-floating-p) (lambda () lispm-desktop-browser--frame))
                ((symbol-function 'lispm-desktop-browser--unshade) #'ignore)
                ((symbol-function 'lispm-desktop-apps-window-screen) (lambda (_) 'screen)))
        (lispm-desktop-apps-set-frontmost 'browser)
        (setq selected 'browser)
        (lispm-desktop-browser--delete-frame t)
        (should-not (frame-live-p 'browser))
        (should (eq selected 'screen))
        (should-not after)
        (setq lispm-desktop-browser--frame 'stand-in selected 'stand-in behind 'finder)
        (lispm-desktop-browser--delete-frame)
        (should-not (frame-live-p 'stand-in))
        (should (equal after '(stand-in)))
        (should (eq selected 'finder))
        (should (eq (lispm-desktop-apps-frontmost) 'desktop))))))

(ert-deftest lispm-desktop-test-app-window-released ()
  "The floating editor or browser going full screen is forgotten as its
kind's window, its place remembered, the application in front and the
keyboard left to its own code."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (lispm-desktop-apps-set-frontmost 'editor)
    (setq selected 'editor)
    (lispm-desktop-app-window-release 'editor)
    (delete-frame 'editor)
    (should-not (lispm-desktop-app-window-open-p 'editor))
    (should (equal (alist-get 'editor lispm-desktop-app-window--geometry) '(1 2 300 200)))
    (should (eq (lispm-desktop-apps-frontmost) 'editor))
    (should-not after)))

(ert-deftest lispm-desktop-test-app-window-opens-out-with-the-desktop-hidden ()
  "A floating window opening brings the desktop in front first, unless the
desktop is hidden in the Dock: the window then opens out on the computer's
screen.  So does the browser quitting while in front; once another
application came in front, as the window behind the floating browser
took the keyboard, the desktop stays behind."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (lispm-desktop-app-window-ensure 'settings-appearance)
    (should (= activated 1))
    (setq hidden t)
    (lispm-desktop-app-window-ensure 'settings-appearance)
    (should (= activated 1))
    (cl-letf (((symbol-function 'lispm-desktop-browser--close-workspace) #'ignore))
      (lispm-desktop-apps-set-frontmost 'browser)
      (lispm-desktop-browser--quit)
      (should (= activated 1))
      (setq hidden nil)
      (lispm-desktop-browser--quit)
      (should (= activated 2))
      (lispm-desktop-apps-set-frontmost 'settings-appearance)
      (lispm-desktop-browser--quit)
      (should (= activated 2)))))

(ert-deftest lispm-desktop-test-app-window-refocus ()
  "After a menu bar menu, the window of the application in front takes the
keyboard back; the Finder window only when it had it."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (let ((lispm-desktop-finder--had-focus nil))
      (lispm-desktop-apps-set-frontmost 'settings-appearance)
      (lispm-desktop-app-window--refocus)
      (should (equal focused '(settings-appearance)))
      (lispm-desktop-apps-set-frontmost 'desktop)
      (setq selected 'screen)
      (lispm-desktop-app-window--refocus)
      (should (equal focused '(settings-appearance)))
      (setq lispm-desktop-finder--had-focus t)
      (lispm-desktop-app-window--refocus)
      (should (equal focused '(finder settings-appearance))))))

(ert-deftest lispm-desktop-test-app-window-first-places ()
  "Each kind's window opens first where its kind puts it, under the menu
bar, a window system or not; only windows that cascade count for the
cascade of an application's window."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (let ((made nil))
      (cl-letf (((symbol-function 'make-frame) (lambda (params) (setq made params) 'new))
                ((symbol-function 'minibuffer-window) #'ignore)
                ((symbol-function 'set-face-attribute) #'ignore)
                ((symbol-function 'set-window-buffer) #'ignore)
                ((symbol-function 'set-window-dedicated-p) #'ignore)
                ((symbol-function 'lispm-desktop-finder--buffer) #'ignore)
                ((symbol-function 'lispm-desktop-settings--buffer) #'ignore)
                ((symbol-function 'frame-inner-width) (lambda (&optional _) 1200))
                ((symbol-function 'frame-inner-height) (lambda (&optional _) 800))
                ;; As in an Emacs without a window system.
                ((symbol-function 'tab-bar-height) nil))
        (cl-flet ((place (id)
                    (setq lispm-desktop-app-window--frames
                          (assq-delete-all id lispm-desktop-app-window--frames))
                    (lispm-desktop-app-window-make-frame id 'screen)
                    (list (alist-get 'left made) (alist-get 'top made))))
          (should (equal (place 'finder) '(40 30)))
          (should (equal (place 'settings-appearance) '(340 50)))
          (should (equal (place 'editor) '(72 20)))
          (should (equal (place 'browser) '(18 8)))
          (should (equal (alist-get 'width made) '(text-pixels . 1164)))
          (should (equal (alist-get 'height made) '(text-pixels . 768)))
          ;; When the desktop is hidden, Browser sizes itself against the
          ;; monitor's workarea rather than the unseen desktop frame.
          (cl-letf (((symbol-function 'frame-live-p) (lambda (f) (eq f 'screen)))
                    ((symbol-function 'lispm-desktop-apps-hidden-p) (lambda (f) (eq f 'screen)))
                    ((symbol-function 'frame-monitor-workarea) (lambda (_f) '(0 33 1728 1084)))
                    ((symbol-function 'lispm-desktop-apps--screen-origin) (lambda (_f) '(100 . 50))))
            (should (equal (lispm-desktop-browser--default-geometry 'screen)
                           '(-31 26 1590 998))))
          ;; The App Store, the only window open that cascades, is not counted
          ;; for itself; an application's window cascades from it.
          (setq lispm-desktop-app-window--frames
                (seq-filter (lambda (entry) (eq (car entry) 'store)) lispm-desktop-app-window--frames))
          (lispm-desktop-app-window-make-frame 'elfeed 'screen)
          (should (equal (list (alist-get 'left made) (alist-get 'top made)) '(82 62)))
          (should (eq (alist-get 'lispm-desktop-app-window made) 'elfeed))
          (should (eq (alist-get 'lispm-desktop-close-function made) 'lispm-desktop-app-window-close-box))
          (lispm-desktop-app-window-make-frame 'editor 'screen)
          (should-not (assq 'lispm-desktop-app-window made))
          (should-not (assq 'lispm-desktop-close-function made)))))))

(ert-deftest lispm-desktop-test-app-window-modes ()
  "The Finder window's, Control Panels' and the App Store's buffers derive
from the floating windows' mode: no cursor, no fringes, no wrapped lines."
  (dolist (mode '(lispm-desktop-finder-mode lispm-desktop-settings-mode lispm-desktop-store-mode))
    (with-temp-buffer
      (cl-letf (((symbol-function 'lispm-desktop-store--refit) #'ignore))
        (funcall mode))
      (should (derived-mode-p 'lispm-desktop-app-window-mode))
      (should-not cursor-type)
      (should truncate-lines)
      (should (eql left-fringe-width 0)))))

(defun lispm-desktop-test--runs (svg y width)
  "Return row Y of SVG, WIDTH pixels long, as runs: (COLOR . COUNT)s."
  (let ((runs nil))
    (dotimes (x width)
      (let ((color (lispm-desktop-test--pixel svg x y)))
        (if (and runs (equal color (caar runs)))
            (setcdr (car runs) (1+ (cdar runs)))
          (push (cons color 1) runs))))
    (nreverse runs)))

(ert-deftest lispm-desktop-test-platinum-progress-bar ()
  "A progress bar is Mac OS 9's, as its startup screen drew it half full,
pixel for pixel: etched, outlined, a tube of the variation colour closed
by a black line, then a groove."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (svg (lispm-desktop-platinum-draw-progress-bar palette 162 0.5)))
    (should (equal (lispm-desktop-test--size svg) '(162 . 14)))
    (should (equal (lispm-desktop-test--runs svg 0 162) '(("#AAAAAA" . 161) (nil . 1))))
    (should (equal (lispm-desktop-test--runs svg 13 162) '((nil . 1) ("#FFFFFF" . 161))))
    (should (equal (lispm-desktop-test--runs svg 2 162)
                   '(("#AAAAAA" . 1) ("#000000" . 1) ("#6666CC" . 2) ("#333399" . 77) ("#000000" . 1)
                     ("#555555" . 1) ("#888888" . 76) ("#BBBBBB" . 1) ("#000000" . 1) ("#FFFFFF" . 1))))
    (should (equal (lispm-desktop-test--runs svg 3 162)
                   '(("#AAAAAA" . 1) ("#000000" . 1) ("#6666CC" . 1) ("#9999FF" . 1) ("#6666CC" . 76)
                     ("#000055" . 1) ("#000000" . 1) ("#555555" . 1) ("#888888" . 1) ("#BBBBBB" . 75)
                     ("#DDDDDD" . 1) ("#000000" . 1) ("#FFFFFF" . 1))))
    (should (equal (lispm-desktop-test--runs svg 6 162)
                   '(("#AAAAAA" . 1) ("#000000" . 1) ("#6666CC" . 1) ("#EEEEEE" . 75) ("#CCCCFF" . 1)
                     ("#333399" . 1) ("#000055" . 1) ("#000000" . 1) ("#555555" . 1) ("#888888" . 1)
                     ("#BBBBBB" . 75) ("#DDDDDD" . 1) ("#000000" . 1) ("#FFFFFF" . 1))))
    (should (equal (lispm-desktop-test--runs svg 11 162)
                   '(("#AAAAAA" . 1) ("#000000" . 1) ("#6666CC" . 1) ("#333399" . 1) ("#000055" . 77)
                     ("#000000" . 1) ("#555555" . 1) ("#888888" . 1) ("#DDDDDD" . 76) ("#000000" . 1)
                     ("#FFFFFF" . 1))))
    ;; Empty, the groove runs from the outline; full, the tube does.
    (let ((empty (lispm-desktop-platinum-draw-progress-bar palette 100 0))
          (full (lispm-desktop-platinum-draw-progress-bar palette 100 1)))
      (should (equal (lispm-desktop-test--pixel empty 2 5) "#555555"))
      (should (equal (lispm-desktop-test--pixel empty 97 5) "#DDDDDD"))
      (should (equal (lispm-desktop-test--pixel full 2 5) "#6666CC"))
      (should (equal (lispm-desktop-test--pixel full 97 5) "#000055")))))

(provide 'lispm-desktop-test-window-management)
;;; lispm-desktop-test-window-management.el ends here
