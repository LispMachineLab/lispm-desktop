;;; lispm-desktop-test-coherence-and-standalone.el --- Coherence and standalone tests  -*- lexical-binding: t; -*-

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

;;;; lispm-desktop-coherence

(defvar exwm-wm-mode)

(ert-deftest lispm-desktop-test-coherence-inside-fraction ()
  "How much of a window lies over the desktop decides where it belongs."
  (should (= 1.0 (lispm-desktop-coherence-inside-fraction '(10 10 100 100) '(0 0 1000 800))))
  (should (= 0.25 (lispm-desktop-coherence-inside-fraction '(950 0 200 100) '(0 0 1000 800))))
  (should (= 0.0 (lispm-desktop-coherence-inside-fraction '(1200 0 200 100) '(0 0 1000 800))))
  (should (= 0.0 (lispm-desktop-coherence-inside-fraction '(0 0 0 100) '(0 0 1000 800)))))

(ert-deftest lispm-desktop-test-coherence-minibuffer-of-a-window-out ()
  "A window out drawn in an application's process reads in a field of its
own, drawn in the application's window; one drawn here reads in the
minibuffer the windows out share over the screen."
  (let ((application nil))
    (cl-letf (((symbol-function 'lispm-desktop-coherence--application-runtime-p)
               (lambda () application))
              ((symbol-function 'lispm-desktop-coherence--field)
               (lambda (window screen) (list 'field window screen)))
              ((symbol-function 'lispm-desktop-coherence--minibuffer)
               (lambda (screen) `(shared ,screen)))
              ((symbol-function 'minibuffer-window)
               (lambda (frame) (list 'window frame))))
      (should (equal (lispm-desktop-coherence--minibuffer-for 'window 'screen)
                     '(window (shared screen))))
      (setq application t)
      (should (equal (lispm-desktop-coherence--minibuffer-for 'window 'screen)
                     '(window (field window screen)))))))

(ert-deftest lispm-desktop-test-coherence-field-is-a-lisp-ui-field ()
  "A window out drawn in an application's process reads and echoes in a
field LispM UI makes, marked with the screen its window is out on."
  (let (made parameters)
    (cl-letf (((symbol-function 'lispm-ui-field-make)
               (lambda (frame) (push frame made) 'field))
              ((symbol-function 'set-frame-parameter)
               (lambda (frame parameter value)
                 (push (list frame parameter value) parameters))))
      (should (eq (lispm-desktop-coherence--field 'window 'screen) 'field))
      (should (equal made '(window)))
      (should (equal parameters '((field lispm-desktop-out screen)))))))

(ert-deftest lispm-desktop-test-coherence-lets-lisp-ui-show-fields ()
  "Reading and echoing in a field are LispM UI's work."
  (let (echoed set-up)
    (cl-letf (((symbol-function 'lispm-ui-field-p) #'always)
              ((symbol-function 'lispm-ui-field-setup)
               (lambda () (setq set-up t)))
              ((symbol-function 'lispm-ui-field-echo)
               (lambda (message) (push message echoed)))
              ((symbol-function 'window-frame) (lambda (&optional _) 'field))
              ((symbol-function 'minibuffer-window) (lambda (&optional _) 'field-mini))
              ((symbol-function 'active-minibuffer-window) #'ignore)
              ((symbol-function 'selected-frame) #'ignore))
      (lispm-desktop-coherence--place-minibuffer)
      (should set-up)
      (lispm-desktop-coherence--echo "Your move?")
      (should (equal echoed '("Your move?"))))))

(defmacro lispm-desktop-test--with-drop (spec &rest body)
  "Run BODY with a window dropped as SPEC says: :child, a child of the
screen rather than out; :inside, its fraction over the screen; :hidden,
the screen hidden; :full, the screen full screen; :drag, windows going
out when dropped, t when left out.  `out' and `in' are bound to whether
the window was taken out or brought in."
  (declare (indent 1))
  `(let ((out nil) (in nil)
         (lispm-desktop-coherence-drag-out ,(if (plist-member spec :drag) (plist-get spec :drag) t)))
     (cl-letf (((symbol-function 'lispm-desktop-coherence-available-p) #'always)
               ((symbol-function 'frame-parameter)
                (lambda (_frame parameter) (eq parameter 'lispm-desktop-window)))
               ((symbol-function 'frame-parent) (lambda (_) (and ,(plist-get spec :child) 'screen)))
               ((symbol-function 'lispm-desktop-apps-window-screen) (lambda (_) 'screen))
               ((symbol-function 'lispm-desktop-apps-hidden-p) (lambda (&rest _) ,(plist-get spec :hidden)))
               ((symbol-function 'lispm-desktop-coherence--full-screen-p) (lambda (_) ,(plist-get spec :full)))
               ((symbol-function 'frame-live-p) #'always)
               ((symbol-function 'lispm-desktop-coherence--outer-rectangle) #'ignore)
               ((symbol-function 'lispm-desktop-coherence--screen-rectangle) #'ignore)
               ((symbol-function 'lispm-desktop-coherence-inside-fraction)
                (lambda (&rest _) ,(plist-get spec :inside)))
               ((symbol-function 'lispm-desktop-coherence-take-out) (lambda (_) (setq out t)))
               ((symbol-function 'lispm-desktop-coherence-bring-in) (lambda (_) (setq in t))))
       (lispm-desktop-coherence--dropped 'window)
       ,@body)))

(ert-deftest lispm-desktop-test-coherence-drop-out-and-in ()
  "A window dropped mostly past the desktop's edge goes out; one out dropped
mostly over the desktop shown comes in; nothing else moves a window."
  (lispm-desktop-test--with-drop (:child t :inside 0.2) (should out) (should-not in))
  (lispm-desktop-test--with-drop (:child t :inside 0.8) (should-not out) (should-not in))
  (lispm-desktop-test--with-drop (:inside 0.8) (should in) (should-not out))
  (lispm-desktop-test--with-drop (:inside 0.8 :hidden t) (should-not in) (should-not out))
  (lispm-desktop-test--with-drop (:inside 0.2) (should-not in) (should-not out)))

(ert-deftest lispm-desktop-test-coherence-drop-rules ()
  "Full screen, the desktop moves no window out or in; with dragging out
turned off, a window dropped past its edge stays, and one out still
comes back in."
  (lispm-desktop-test--with-drop (:child t :inside 0.2 :full t) (should-not out))
  (lispm-desktop-test--with-drop (:inside 0.8 :full t) (should-not in))
  (lispm-desktop-test--with-drop (:child t :inside 0.2 :drag nil) (should-not out))
  (lispm-desktop-test--with-drop (:inside 0.8 :drag nil) (should in)))

(ert-deftest lispm-desktop-test-coherence-unsupported ()
  "Windows go out on macOS only; elsewhere the desktop says why it cannot
hide, and Hide Desktop is not offered."
  (should (lispm-desktop-coherence-unsupported (selected-frame)))
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'display-graphic-p) #'always))
      (cl-letf (((symbol-function 'framep) (lambda (_) 'ns)))
        (should-not (lispm-desktop-coherence-unsupported 'screen)))
      (cl-letf (((symbol-function 'framep) (lambda (_) 'x)))
        (should (string-match-p "macOS" (lispm-desktop-coherence-unsupported 'screen)))
        (let ((exwm-wm-mode t))
          (ignore exwm-wm-mode)
          (should (string-match-p "manages" (lispm-desktop-coherence-unsupported 'screen))))))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
      (should (string-match-p "terminal" (lispm-desktop-coherence-unsupported 'screen)))))
  (should-error (lispm-desktop-hide-desktop) :type 'user-error)
  (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
    (should-not (member "Hide Desktop" (mapcar (lambda (item) (and (consp item) (plist-get item :label)))
                                               (lispm-desktop-apps-application-items))))))

(ert-deftest lispm-desktop-test-coherence-application-menu ()
  "The Application menu begins with Hide Desktop, or Show Desktop while the
desktop is hidden, where windows can go out, then Focus Mode where LispM
Agent has its terminal; without windows going out, Focus Mode comes
first, alone."
  (let ((lispm-desktop-apps--frontmost 'desktop)
        (lispm-desktop-lispm-terminal--frame nil)
        (focus nil))
    (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore)
              ((symbol-function 'lispm-desktop-lispm-terminal-available-p) (lambda () focus))
              ((symbol-function 'lispm-desktop-coherence-available-p) #'always))
      (cl-letf (((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore))
        (let ((items (lispm-desktop-apps-application-items)))
          (should (equal (plist-get (car items) :label) "Hide Desktop"))
          (should (eq (cadr items) 'separator))))
      (cl-letf (((symbol-function 'lispm-desktop-apps-hidden-p) #'always))
        (should (equal (plist-get (car (lispm-desktop-apps-application-items)) :label) "Show Desktop")))
      (setq focus t)
      (cl-letf (((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore))
        (let ((items (lispm-desktop-apps-application-items)))
          (should (equal (mapcar (lambda (item) (and (consp item) (plist-get item :label))) (seq-take items 3))
                         '("Hide Desktop" "Focus Mode" nil)))
          (should (equal (seq-take (nth 1 items) 6)
                         '(:label "Focus Mode" :action lispm-desktop-apps-focus-mode :key "C-c T")))
          (should-not (plist-get (nth 1 items) :checked))
          (should (eq (nth 2 items) 'separator))))
      ;; Entered once the menu has closed.
      (let ((later nil))
        (cl-letf (((symbol-function 'run-at-time) (lambda (_time _repeat function) (setq later function))))
          (lispm-desktop-apps-focus-mode))
        (should (eq later #'lispm-desktop-lispm-terminal)))
      ;; Checked while it is entered.
      (cl-letf (((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore)
                ((symbol-function 'lispm-desktop-lispm-terminal-open-p) #'always))
        (should (plist-get (nth 1 (lispm-desktop-apps-application-items)) :checked)))
      ;; No Hide Desktop: Focus Mode alone first.
      (cl-letf (((symbol-function 'lispm-desktop-coherence-available-p) #'ignore))
        (let ((items (lispm-desktop-apps-application-items)))
          (should (equal (plist-get (car items) :label) "Focus Mode"))
          (should (eq (cadr items) 'separator)))))))

(ert-deftest lispm-desktop-test-coherence-geometry-counts-from-the-screen ()
  "A window out remembers its place over its screen, as one floating there:
it opens there again, a child of the screen."
  (cl-letf (((symbol-function 'frame-position) (lambda (_) '(500 . 300)))
            ((symbol-function 'frame-parent) #'ignore)
            ((symbol-function 'lispm-desktop-apps-out-p) (lambda (_) 'screen))
            ((symbol-function 'lispm-desktop-apps--screen-origin) (lambda (_) '(40 . 100)))
            ((symbol-function 'frame-text-width) (lambda (_) 700))
            ((symbol-function 'frame-text-height) (lambda (_) 400))
            ((symbol-function 'lispm-desktop-platinum-rolled-up-height) #'ignore))
    (should (equal (lispm-desktop-apps--geometry 'window) '(460 200 700 400)))))

(ert-deftest lispm-desktop-test-coherence-keep-on-screen ()
  "A window out keeps its title bar under the menu bar and part of it on the
computer's screen."
  (let ((moved nil))
    (cl-letf (((symbol-function 'lispm-desktop-apps--workarea) (lambda (_) '(0 25 1728 1000)))
              ((symbol-function 'lispm-desktop-platinum-window-outer) #'identity)
              ((symbol-function 'frame-position) (lambda (_) '(2000 . 5)))
              ((symbol-function 'frame-pixel-width) (lambda (_) 700))
              ((symbol-function 'set-frame-position) (lambda (_ x y) (setq moved (list x y)))))
      (lispm-desktop-apps--keep-on-screen 'window)
      (should (equal moved '(1648 25))))))

(ert-deftest lispm-desktop-test-coherence-window-out-keeps-its-frame ()
  "A window taken out goes out in its frame: the frame carrying it becomes a
frame of its own where it was, the window still standing in it, framed;
brought back in, the frame is a child of the screen again where it is."
  (lispm-desktop-test--with-frames lispm-desktop-test--window-frames
      (cl-letf (((symbol-function 'lispm-desktop-coherence--minibuffer) (lambda (_) 'minibuffer))
                ((symbol-function 'minibuffer-window) (lambda (&optional frame) (list 'mini frame)))
                ((symbol-function 'lispm-desktop-apps--screen-origin) (lambda (_) '(40 . 100)))
                ((symbol-function 'lispm-desktop-apps--keep-on-screen) #'ignore)
                ((symbol-function 'lispm-desktop-apps-keep-on-desktop) #'ignore))
        (lispm-desktop-coherence-take-out 'window)
        (should-not (frame-parent 'outer))
        (should (eq (frame-parent 'window) 'outer))
        (should (lispm-desktop-platinum--framed-p 'window))
        (should (equal (frame-position 'outer) '(134 . 149)))
        (should (equal (frame-position 'window) '(6 . 1)))
        (should (eq (lispm-desktop-apps-out-p 'window) 'screen))
        (should (eq (lispm-desktop-apps-out-p 'outer) 'screen))
        (should-not (lispm-desktop-apps-screen-p 'outer))
        (should (eq (lispm-desktop-apps-window-screen 'window) 'screen))
        (should-not (lispm-desktop-platinum-window-parent 'window))
        (should (equal (frame-parameter 'window 'minibuffer) '(mini minibuffer)))
        (should (equal (frame-parameter 'outer 'minibuffer) '(mini minibuffer)))
        (should (equal (lispm-desktop-apps-windows-out-in-order 'screen) '(window)))
        (lispm-desktop-coherence-bring-in 'window)
        (should (eq (frame-parent 'outer) 'screen))
        (should (eq (frame-parent 'window) 'outer))
        (should (equal (frame-position 'outer) '(94 . 49)))
        (should-not (lispm-desktop-apps-out-p 'window))
        (should-not (lispm-desktop-apps-out-p 'outer))
        (should (equal (frame-parameter 'window 'minibuffer) '(mini screen))))))

(ert-deftest lispm-desktop-test-coherence-quiet-mouse-selection ()
  "Text selected with the mouse in a window out says \"Mark set\" only in
*Messages*, not over the top of the screen; elsewhere it says it as
usual, and a message already inhibited stays so."
  (let ((out nil)
        (said nil))
    (cl-letf (((symbol-function 'lispm-desktop-apps-out-p) (lambda (frame) (and (memq frame out) 'screen))))
      (cl-flet ((select ()
                  (lispm-desktop-coherence--quiet-selection
                   (lambda (_) (push inhibit-message said))
                   `(double-mouse-1 (,(selected-window) 12 (0 . 0) 0)))))
        (let ((inhibit-message nil))
          (setq out (list (selected-frame)))
          (select)
          (setq out nil)
          (select))
        (let ((inhibit-message t))
          (select))
        (should (equal said '(t nil t)))))))

(ert-deftest lispm-desktop-test-coherence-screen-of-a-window-out ()
  "The screen is the desktop's frame, also while a window out is selected."
  (cl-letf (((symbol-function 'selected-frame) (lambda () 'window))
            ((symbol-function 'frame-parent) #'ignore)
            ((symbol-function 'frame-parameter) (lambda (_ parameter) (and (eq parameter 'lispm-desktop-out) 'screen)))
            ((symbol-function 'frame-live-p) #'always))
    (should (eq (lispm-desktop-apps-screen) 'screen))))

(ert-deftest lispm-desktop-test-coherence-out-of-sight ()
  "The desktop hides out of sight only where windows can go out, and says
so of itself once hidden so."
  (should-error (lispm-desktop-coherence-put-out-of-sight) :type 'user-error)
  (cl-letf (((symbol-function 'lispm-desktop-apps-hidden-p)
             (lambda (&rest _) '(:left 0 :out-of-sight out-of-sight))))
    (should (lispm-desktop-coherence-out-of-sight-p 'screen)))
  (cl-letf (((symbol-function 'lispm-desktop-apps-hidden-p) (lambda (&rest _) '(:left 0))))
    (should-not (lispm-desktop-coherence-out-of-sight-p 'screen))))

;; Opened with the desktop out of sight, Tetris or the App Store showed the
;; whole desktop again: its window was shown as a child of the hidden screen,
;; which macOS orders in with it, before it went out.
(ert-deftest lispm-desktop-test-apps-show-window-hidden-screen ()
  "A window shown while its screen is hidden goes out before it shows; one
over a screen shown is shown and kept on it."
  (let ((done nil) (hidden nil))
    (cl-letf (((symbol-function 'lispm-desktop-platinum-window-parent) (lambda (_) 'screen))
              ((symbol-function 'lispm-desktop-apps-hidden-p) (lambda (&rest _) hidden))
              ((symbol-function 'lispm-desktop-coherence-take-out) (lambda (frame) (push (list 'out frame) done)))
              ((symbol-function 'lispm-desktop-platinum-show-window) (lambda (frame) (push (list 'show frame) done)))
              ((symbol-function 'lispm-desktop-apps-keep-on-desktop) (lambda (frame) (push (list 'keep frame) done))))
      (lispm-desktop-apps-show-window 'window)
      (should (equal (reverse done) '((show window) (keep window))))
      (setq done nil hidden '(:left 0 :out-of-sight out-of-sight))
      (lispm-desktop-apps-show-window 'window)
      (should (equal (reverse done) '((out window) (show window) (keep window)))))))

(ert-deftest lispm-desktop-test-app-window-present-shows-out ()
  "An application's window is shown the way that takes it out first while
the desktop is hidden, then raised, with the keyboard, its application in
front."
  (let ((done nil))
    (cl-letf (((symbol-function 'lispm-desktop-app-window-frame) (lambda (_) 'window))
              ((symbol-function 'set-frame-parameter) #'ignore)
              ((symbol-function 'lispm-desktop-app-window--app) (lambda (id) id))
              ((symbol-function 'lispm-desktop-apps-show-window) (lambda (frame) (push (list 'show frame) done)))
              ((symbol-function 'lispm-desktop-platinum-raise-window) (lambda (frame) (push (list 'raise frame) done)))
              ((symbol-function 'select-frame-set-input-focus) (lambda (frame &rest _) (push (list 'focus frame) done)))
              ((symbol-function 'lispm-desktop-apps-set-frontmost) (lambda (app) (push (list 'front app) done))))
      (should (eq (lispm-desktop-app-window-present 'tetris) 'window))
      (should (equal (reverse done) '((show window) (raise window) (focus window) (front tetris)))))))

(ert-deftest lispm-desktop-test-apps-changed-hook ()
  "Defining an application, or removing one, runs the hook the computer's
applications are made by."
  (let ((lispm-desktop-apps nil)
        (lispm-desktop-apps--frontmost nil)
        (runs 0))
    (let ((lispm-desktop-apps-changed-hook (list (lambda () (cl-incf runs)))))
      (lispm-desktop-define-app 'tetris :name "Tetris")
      (lispm-desktop-define-app 'tetris :name "Tetris")
      (lispm-desktop-remove-app 'tetris))
    (should (= runs 3))))

;;;; lispm-desktop-standalone

(ert-deftest lispm-desktop-test-standalone-unsupported ()
  "Applications open on their own only with a display, on macOS."
  (should (string-match-p "display" (lispm-desktop-standalone-unsupported))))

(ert-deftest lispm-desktop-test-standalone-unsupported-on-a-text-terminal ()
  "A text terminal cannot draw the windows applications open on their own in."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    (let ((noninteractive nil))
      (should (equal (lispm-desktop-standalone-unsupported)
                     (lispm-desktop-tr "the desktop is on a text terminal"))))))

(ert-deftest lispm-desktop-test-standalone-started-hidden ()
  "LispM started with --lispm-hidden keeps its desktop out of sight."
  (let ((command-line-args '("emacs")))
    (should-not (lispm-desktop-standalone-started-hidden-p)))
  (let ((command-line-args '("emacs" "--lispm-hidden")))
    (should (lispm-desktop-standalone-started-hidden-p))))

(ert-deftest lispm-desktop-test-standalone-apps ()
  "The applications installed from the App Store open on their own, and
those built in that run here; the editor and the desktop do not."
  (let ((lispm-desktop-apps
         `((desktop :name "Desktop" :activate ignore)
           (editor :name "Emacs" :activate ignore)
           (store :name "App Store" :activate ignore)
           (browser :name "Browser" :activate ignore)
           (tetris :name "Tetris" :activate ignore :store t)
           (broken :name "Broken" :store t))))
    (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
      (should (equal (lispm-desktop-standalone-apps) '(store tetris))))
    (cl-letf (((symbol-function 'lispm-browser-available-p) #'always))
      (should (equal (lispm-desktop-standalone-apps) '(store browser tetris))))))

(ert-deftest lispm-desktop-test-standalone-bundle-plist ()
  "A computer's application says which application it is, where LispM
listens and how to start it, its name kept to what a file may be called
and written as XML."
  (let ((lispm-desktop-apps '((rock :name "Rock & Roll/Jazz: <Live>" :store t)))
        (lispm-desktop-standalone-directory "/Applications/LispM Apps/"))
    (should (equal (lispm-desktop-standalone--file-name 'rock) "Rock & Roll-Jazz- <Live>"))
    (should (equal (lispm-desktop-standalone-bundle 'rock)
                   "/Applications/LispM Apps/Rock & Roll-Jazz- <Live>.app"))
    (should (equal (lispm-desktop-standalone--identifier 'rock) "org.lispmachinelab.lispm.app.rock"))
    (let ((plist (lispm-desktop-standalone--info-plist
                  'rock '("/Applications/LispM.app" "--lispm-hidden" "--init-directory=/a&b/") "STAMP")))
      (should (string-match-p "<string>Rock &amp; Roll-Jazz- &lt;Live&gt;</string>" plist))
      (should (string-match-p "<key>LispMApp</key>\n\t<string>rock</string>" plist))
      (should (string-match-p (regexp-quote (lispm-desktop-display-socket t)) plist))
      (should (string-match-p "<key>LispMApplication</key>\n\t<string>/Applications/LispM.app</string>" plist))
      (should (string-match-p "<array>\n\t\t<string>--lispm-hidden</string>\n\t\t<string>--init-directory=/a&amp;b/</string>\n\t\t<string>--lispm-app=rock</string>\n\t</array>" plist))
      (should-not (string-match-p "LSUIElement" plist))
      (let ((bundle (make-temp-file "lispm-desktop-test-bundle" t)))
        (unwind-protect
            (progn
              (should-not (lispm-desktop-standalone--made-stamp bundle))
              (make-directory (expand-file-name "Contents" bundle))
              (with-temp-file (expand-file-name "Contents/Info.plist" bundle)
                (insert plist))
              (should (equal (lispm-desktop-standalone--made-stamp bundle) "STAMP")))
          (delete-directory bundle t))))))

(ert-deftest lispm-desktop-test-standalone-made-in-the-background ()
  "A computer's application is made, then iconutil makes its icon and
codesign seals it in the background, one after the other; the old one is
replaced only once it is sealed."
  (lispm-desktop-test--with-exec ran
    (let* ((root (make-temp-file "lispm-desktop-test-standalone" t))
           (lispm-desktop-apps '((rock :name "Rock" :store t)))
           (lispm-desktop-standalone-directory root)
           (lispm-desktop-standalone--register-program "/nonexistent/lsregister")
           (executable (expand-file-name "launcher" root))
           (bundle (lispm-desktop-standalone-bundle 'rock))
           (made 'pending))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-standalone--source-icon) (lambda (_app) "icon.png"))
                    ((symbol-function 'lispm-desktop-standalone--draw-icon)
                     (lambda (_source iconset)
                       (write-region "" nil (expand-file-name "icon_16x16.png" iconset))
                       "ok")))
            (write-region "#!/bin/sh\n" nil executable)
            (make-directory bundle t)
            (lispm-desktop-standalone--ensure 'rock '("/Applications/LispM.app") executable
                                              (lambda (directory) (setq made directory)))
            (should (eq made 'pending))
            (pcase-let ((`(,program ,args ,answer) (car ran)))
              (should (equal program "iconutil"))
              (should (equal (last args 2) (list "-o" (expand-file-name "Contents/Resources/AppIcon.icns"
                                                                        (concat bundle ".new")))))
              (funcall answer 0 "" ""))
            (pcase-let ((`(,program ,args ,answer) (car ran)))
              (should (equal program "codesign"))
              (should (equal args (list "--force" "--sign" "-" (concat bundle ".new"))))
              (should-not (file-directory-p (expand-file-name "Contents/AppIcon.iconset" (concat bundle ".new"))))
              ;; Not sealed yet: the old one stays.
              (should-not (lispm-desktop-standalone--made-stamp bundle))
              (funcall answer 0 "" ""))
            (should (equal made bundle))
            (should (lispm-desktop-standalone--made-stamp bundle))
            (should-not (file-exists-p (concat bundle ".new")))
            ;; Made as it should be: nothing runs.
            (setq made 'pending)
            (lispm-desktop-standalone--ensure 'rock '("/Applications/LispM.app") executable
                                              (lambda (directory) (setq made directory)))
            (should (equal made bundle))
            (should (= (length ran) 2)))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-standalone-emacs ()
  "LispM's applications start the Emacs LispM runs in, out of sight:
LispM.app names its init directory itself; another Emacs is told the
init directory unless it is Emacs's own."
  (let* ((root (make-temp-file "lispm-desktop-test-app" t))
         (macos (expand-file-name "Test.app/Contents/MacOS/" root)))
    (unwind-protect
        (progn
          (make-directory macos t)
          (let ((invocation-directory macos)
                (user-emacs-directory "/somewhere/init/"))
            (should (equal (lispm-desktop-standalone--emacs)
                           (list (file-truename (expand-file-name "Test.app" root))
                                 "--lispm-hidden" "--init-directory=/somewhere/init/")))
            (let ((user-emacs-directory "~/.emacs.d/"))
              (should (equal (cdr (lispm-desktop-standalone--emacs)) '("--lispm-hidden"))))
            (with-temp-file (expand-file-name "LispM" macos))
            (set-file-modes (expand-file-name "LispM" macos) #o755)
            (should (equal (cdr (lispm-desktop-standalone--emacs)) '("--lispm-hidden"))))
          (let ((invocation-directory "/usr/local/bin/"))
            (should-not (lispm-desktop-standalone--emacs))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-test-standalone-dock ()
  "With the desktop out of sight, LispM keeps out of the Dock while every
window is drawn in its application's process, or is about to be; a
window it shows itself puts its tile back, wearing that application's
icon."
  (let ((exported '(tetris-frame))
        (lispm-desktop-apps--frontmost 'calculator)
        (lispm-desktop-standalone--launched nil))
    (cl-letf (((symbol-function 'lispm-desktop-standalone--screen) (lambda () 'screen))
              ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) '(tetris-frame calculator-frame)))
              ((symbol-function 'frame-visible-p) (lambda (frame) (memq frame '(tetris-frame calculator-frame))))
              ((symbol-function 'lispm-desktop-display-exported-p) (lambda (frame) (memq frame exported)))
              ((symbol-function 'frame-parameter)
               (lambda (frame parameter)
                 (and (eq parameter 'lispm-desktop-app)
                      (intern (string-remove-suffix "-frame" (symbol-name frame)))))))
      (should (eq (lispm-desktop-standalone--dock-wanted) 'calculator))
      (setf (alist-get 'calculator lispm-desktop-standalone--launched) (current-time))
      (should (eq (lispm-desktop-standalone--dock-wanted) 'none))
      (setq lispm-desktop-standalone--launched nil
            exported '(tetris-frame calculator-frame))
      (should (eq (lispm-desktop-standalone--dock-wanted) 'none)))
    (cl-letf (((symbol-function 'lispm-desktop-standalone--screen) #'ignore))
      (should-not (lispm-desktop-standalone--dock-wanted)))))

(provide 'lispm-desktop-test-coherence-and-standalone)
;;; lispm-desktop-test-coherence-and-standalone.el ends here
