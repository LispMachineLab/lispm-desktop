;;; lispm-desktop-test-control-strip.el --- Control strip tests  -*- lexical-binding: t; -*-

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

;;;; Control Strip

(defmacro lispm-desktop-test--with-strip (&rest body)
  "Run BODY with the Control Strip's state fresh, every module shown, and
nothing saved or drawn."
  (declare (indent 0))
  `(let ((lispm-desktop-strip-modules '(appearance desktop keyboard internet battery load mail))
         (lispm-desktop-strip-collapsed nil)
         (lispm-desktop-strip-edge 'left)
         (lispm-desktop-strip-raised 0)
         (lispm-desktop-strip-shown t)
         (lispm-desktop-strip-width nil)
         (lispm-desktop-strip--first 0)
         (lispm-desktop-strip--pressed nil)
         (lispm-desktop-strip--focus nil)
         (saved nil))
     (ignore saved)
     (cl-letf (((symbol-function 'lispm-desktop-settings--browser-p) #'always)
               ((symbol-function 'lispm-desktop-platinum-battery-percent) (lambda () 80))
               ((symbol-function 'lispm-desktop-strip--time-p) #'always)
               ((symbol-function 'lispm-desktop-strip--render) #'ignore)
               ((symbol-function 'lispm-desktop-settings--save)
                (lambda (variable value) (push (cons variable value) saved) (set variable value))))
       ,@body)))

(ert-deftest lispm-desktop-test-strip-parts ()
  "The strip runs collapse box, left arrow, modules, right arrow and tab; the
tab drags how many modules show, the arrows scroll to the rest; collapsed,
the tab alone is left."
  (lispm-desktop-test--with-strip
    (should (equal (lispm-desktop-strip--parts)
                   '(collapse left (module . appearance) (module . desktop) (module . keyboard)
                              (module . internet) (module . battery) (module . load) (module . mail)
                              right tab)))
    (should (= (lispm-desktop-strip--width) (+ 15 14 (* 7 28) 14 17)))
    (should (eq (lispm-desktop-strip--state 'left) 'disabled))
    (should (eq (lispm-desktop-strip--state 'right) 'disabled))
    (setq lispm-desktop-strip-width 3)
    (lispm-desktop-strip-scroll 1)
    (should (equal (seq-filter #'consp (lispm-desktop-strip--parts))
                   '((module . desktop) (module . keyboard) (module . internet))))
    (should-not (lispm-desktop-strip--state 'left))
    (should-not (lispm-desktop-strip--state 'right))
    (should (= (lispm-desktop-strip--x '(module . keyboard)) (+ 15 14 28)))
    (lispm-desktop-strip-scroll 10)
    (should (equal (car (seq-filter #'consp (lispm-desktop-strip--parts))) '(module . battery)))
    (should (eq (lispm-desktop-strip--state 'right) 'disabled))
    (lispm-desktop-strip-collapse)
    (should (equal saved '((lispm-desktop-strip-collapsed . t))))
    (should (equal (lispm-desktop-strip--parts) '(tab)))
    (lispm-desktop-strip-collapse t)
    (should-not lispm-desktop-strip-collapsed)))

(ert-deftest lispm-desktop-test-strip-modules ()
  "Each module has a sixteen-pixel icon, its help, and a menu ending in its
panel where it has one; modules that cannot work are left out."
  (require 'battery)
  (lispm-desktop-test--with-strip
    (let ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
          (lispm-desktop-theme 'platinum)
          (lispm-desktop-platinum--battery '((?p . "80") (?L . "AC") (?t . "N/A")))
          (lispm-desktop-platinum--load "1.25")
          (battery-echo-area-format "Power %L, battery %p%%"))
      (dolist (key (lispm-desktop-strip--modules))
        (let ((icon (lispm-desktop-strip--icon key)))
          (should (if (stringp icon) (file-readable-p icon) (equal (lispm-desktop-test--size icon) '(16 . 16)))))
        (should (stringp (lispm-desktop-strip--help (cons 'module key))))
        (should (lispm-desktop-strip--items key)))
      (pcase-dolist (`(,key . ,panel) '((appearance . "Open Appearance…") (desktop . "Open Desktop…")
                                        (keyboard . "Open Keyboard…") (internet . "Open Internet…")))
        (should (equal (plist-get (car (last (lispm-desktop-strip--items key))) :label) panel)))
      (should (plist-get (seq-find (lambda (item) (equal (plist-get item :label) "Platinum"))
                                   (lispm-desktop-strip--items 'appearance))
                         :checked)))
    (cl-letf (((symbol-function 'lispm-desktop-settings--browser-p) #'ignore)
              ((symbol-function 'lispm-desktop-platinum-battery-percent) #'ignore))
      (should (equal (lispm-desktop-strip--modules) '(appearance desktop keyboard load mail))))))

(ert-deftest lispm-desktop-test-strip-segment-focus ()
  "A module the keyboard is on is ringed in the focus colour; a drawn icon
is embedded as it is; the tab's end and the triangles stand out on any
theme."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (icon (lispm-desktop-platinum-draw-meter palette 1.0))
         (module (lispm-desktop-platinum-draw-strip-segment palette 'module :icon icon :focused t)))
    (should (equal (lispm-desktop-test--pixel module 0 10) "#6666CC"))
    (should (equal (lispm-desktop-test--pixel module 1 10) "#6666CC"))
    (should (equal (lispm-desktop-test--pixel module 13 1) "#6666CC"))
    (should (equal (lispm-desktop-test--pixel module 27 10) "#000000"))
    (should (= (length (dom-by-tag module 'svg)) 2)))
  ;; The tab's pointed end is set off against what the strip lies on.
  (let ((tab (lispm-desktop-platinum-draw-strip-segment (lispm-desktop-test--platinum-palette) 'tab
                                                        :behind "#6666AA")))
    (should (equal (lispm-desktop-test--pixel tab 16 0) "#6666AA"))
    (should (equal (lispm-desktop-test--pixel tab 0 10) "#000000")))
  ;; Its triangle stands out on a dark theme's greys too.
  (let ((dracula (lispm-desktop-test--dracula-palette)))
    (should (equal (lispm-desktop-test--pixel
                    (lispm-desktop-platinum-draw-strip-segment dracula 'module :menu t) 21 11)
                   (upcase (plist-get dracula :text))))))

(ert-deftest lispm-desktop-test-strip-holds-size ()
  "The strip's frame keeps the strip's size as the font changes, where it
grew to the four lines Emacs keeps a window to, over the echo area."
  (when-let* ((old (get-buffer lispm-desktop-strip-buffer-name)))
    (kill-buffer old))
  (let ((buffer (lispm-desktop-strip--buffer)))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer nil buffer)
          (should (= (window-min-size nil nil nil t) (frame-char-height)))
          (with-current-buffer buffer
            (should (memq #'lispm-ui-popup--keep-size window-size-change-functions))))
      (kill-buffer buffer))))

(ert-deftest lispm-desktop-test-strip-menu-place ()
  "A module's menu pops up small, its outline on the module's left edge and
its bottom two pixels into the strip, as Mac OS 9's did."
  (lispm-desktop-test--with-strip
    (let ((items '((:label "One" :action ignore) separator (:label "Two" :action ignore))))
      (let ((lispm-ui-menu-small t))
        (should (= (cdr (lispm-ui-menu--rows items)) (+ 13 6 13))))
      (should (= (cdr (lispm-ui-menu--rows items)) (+ 16 6 16)))
      (cl-letf (((symbol-function 'frame-position) (lambda (&rest _) '(0 . 500))))
        (should (equal (lispm-desktop-strip--menu-place 'desktop items)
                       (cons (+ 15 14 28 -1) (- 501 32))))))))

(ert-deftest lispm-desktop-test-strip-place-split ()
  "The strip goes in its screen's bottom-left corner when the screen is
split in windows too, whose root window is no live window; never above
the root window, under the menu bar."
  (lispm-desktop-test--with-strip
    (save-window-excursion
      (delete-other-windows)
      (split-window-right)
      (split-window-below)
      (let ((frame (selected-frame)) placed)
        (cl-letf (((symbol-function 'lispm-desktop-strip--live-p) #'always)
                  ((symbol-function 'frame-parent) (lambda (&rest _) frame))
                  ((symbol-function 'set-frame-position)
                   (lambda (_frame x y) (setq placed (cons x y)))))
          (lispm-desktop-strip--place)
          (pcase-let ((`(,_ ,top ,_ ,bottom) (window-pixel-edges (frame-root-window frame))))
            (should (equal placed
                           (cons 0 (max top (- bottom lispm-desktop-platinum-strip-height)))))))))))

(ert-deftest lispm-desktop-test-strip-ns-defers-layout ()
  "Coalesce minibuffer changes and move only after redisplay, if needed."
  (lispm-desktop-test--with-strip
    (let ((lispm-desktop-strip--frame 'strip)
          (lispm-desktop-strip--place-timer nil)
          (bottom 600) (position '(0 . 100)) callbacks moves)
      (cl-letf (((symbol-function 'lispm-desktop-strip--live-p) #'always)
                ((symbol-function 'framep) (lambda (_) 'ns))
                ((symbol-function 'frame-parent) (lambda (_) 'screen))
                ((symbol-function 'frame-position) (lambda (_) position))
                ((symbol-function 'lispm-desktop-strip--bounds)
                 (lambda (_) (list 0 20 800 bottom)))
                ((symbol-function 'set-frame-position)
                 (lambda (_ x y) (push (setq position (cons x y)) moves)))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (_delay repeat function)
                   (should-not repeat)
                   (push function callbacks)
                   (timer-create))))
        (lispm-desktop-strip--screen-changed 'other)
        (should-not callbacks)
        (dotimes (_ 3) (lispm-desktop-strip--screen-changed 'screen))
        (should (length= callbacks 1))
        (should-not moves)
        (setq bottom 440)
        (funcall (pop callbacks))
        (should-not lispm-desktop-strip--place-timer)
        (should (equal moves (list (cons 0 (- bottom lispm-desktop-platinum-strip-height)))))
        (lispm-desktop-strip--screen-changed 'screen)
        (funcall (pop callbacks))
        (should (length= moves 1))))))

(ert-deftest lispm-desktop-test-strip-hide-cancels-placement ()
  "A pending resize must not affect a replacement strip."
  (let* ((timer (timer-create))
         (lispm-desktop-strip--place-timer timer)
         (lispm-desktop-strip--frame nil)
         (lispm-desktop-strip--insets nil)
         cancelled)
    (cl-letf (((symbol-function 'cancel-timer) (lambda (arg) (setq cancelled arg))))
      (lispm-desktop-strip-hide)
      (should (eq cancelled timer))
      (should-not lispm-desktop-strip--place-timer))))

(ert-deftest lispm-desktop-test-strip-right-edge-parts ()
  "On the right edge the tab is the strip's left end and the collapse box
its right end, as Mac OS 9 drew it; collapsed, the tab alone is left."
  (lispm-desktop-test--with-strip
    (let ((lispm-desktop-strip-edge 'right)
          (lispm-desktop-strip-width 2))
      (should (equal (lispm-desktop-strip--parts)
                     '(tab left (module . appearance) (module . desktop) right collapse)))
      (should (= (lispm-desktop-strip--x '(module . appearance)) (+ 17 14)))
      (let ((lispm-desktop-strip-collapsed t))
        (should (equal (lispm-desktop-strip--parts) '(tab)))))))

(ert-deftest lispm-desktop-test-strip-position ()
  "The strip lies on its edge, raised from the bottom, never above the
bounds' top, under the menu bar."
  (let ((bounds '(0 20 800 600))
        (h lispm-desktop-platinum-strip-height))
    (should (equal (lispm-desktop-strip--position bounds 200 'left 0) (cons 0 (- 600 h))))
    (should (equal (lispm-desktop-strip--position bounds 200 'right 100) (cons 600 (- 600 h 100))))
    (should (equal (lispm-desktop-strip--position bounds 200 'right 9999) '(600 . 20)))))

(ert-deftest lispm-desktop-test-strip-moved ()
  "Dragged by its tab, the strip goes to the edge whose half of the screen
the mouse is in, as high as the mouse took it, kept on the screen."
  (let* ((bounds '(0 20 800 600))
         (h lispm-desktop-platinum-strip-height)
         (start (- 600 h)))
    (should (equal (lispm-desktop-strip--moved bounds start '(100 . -200)) '(left . 200)))
    (should (equal (lispm-desktop-strip--moved bounds start '(400 . -200)) '(right . 200)))
    (should (equal (lispm-desktop-strip--moved bounds start '(399 . 50)) '(left . 0)))
    (should (equal (lispm-desktop-strip--moved bounds start '(700 . -9999)) (cons 'right (- 600 h 20))))))

(ert-deftest lispm-desktop-test-strip-moves-and-hides-from-the-keyboard ()
  "In the strip, C-p and C-n move it up and down its edge, C-a and C-e to
the left and the right edge; C-c B hides it and shows it again, for the
next start too."
  (lispm-desktop-test--with-strip
    (let ((frame (selected-frame))
          (h lispm-desktop-platinum-strip-height))
      (cl-letf (((symbol-function 'lispm-desktop-strip--live-p) #'always)
                ((symbol-function 'lispm-desktop-strip--open) #'ignore)
                ((symbol-function 'frame-parent) (lambda (&rest _) frame))
                ((symbol-function 'lispm-desktop-strip--bounds) (lambda (_) '(0 20 800 600))))
        (let ((unread-command-events (list ?\C-p ?\C-p ?\C-n ?\C-e ?\C-g)))
          (lispm-desktop-strip-select))
        (should (eq lispm-desktop-strip-edge 'right))
        (should (= lispm-desktop-strip-raised h))
        (let ((unread-command-events (list ?\C-n ?\C-n ?\C-a ?\C-g)))
          (lispm-desktop-strip-select))
        (should (eq lispm-desktop-strip-edge 'left))
        (should (= lispm-desktop-strip-raised 0))
        (should (equal (assq 'lispm-desktop-strip-edge saved) '(lispm-desktop-strip-edge . left))))
      (let ((live t) (calls nil))
        (cl-letf (((symbol-function 'lispm-desktop-strip--live-p) (lambda () live))
                  ((symbol-function 'lispm-desktop-strip-show) (lambda () (push 'show calls) (setq live t)))
                  ((symbol-function 'lispm-desktop-strip-hide) (lambda () (push 'hide calls) (setq live nil))))
          (lispm-desktop-strip-toggle)
          (should-not lispm-desktop-strip-shown)
          (lispm-desktop-strip-toggle)
          (should lispm-desktop-strip-shown)
          (should (equal (reverse calls) '(hide show))))))))

(ert-deftest lispm-desktop-test-strip-outline ()
  "Moving the strip draws Mac OS 9's outline: a solid band two pixels thick
round it, stepping round the tab's slanted end; on the right edge its
mirror."
  (let* ((width 200)
         (tab (- width 17))
         (left (lispm-desktop-platinum-strip-outline-lines 0 100 width 'left "#666633"))
         (right (lispm-desktop-platinum-strip-outline-lines 0 100 width 'right "#666633")))
    ;; Over and along its top, to the tab's top corner; down its left edge.
    (should (member (list -1 99 (+ tab 8 2) 1 nil "#666633") left))
    (should (member (list -1 100 (+ tab 8 3) 1 nil "#666633") left))
    (should (member (list -1 101 22 2 t "#666633") left))
    ;; The tab's straight end, rows 9 to 14, two pixels thick.
    (should (member (list (+ tab 16) 109 6 2 t "#666633") left))
    ;; Where it slants, four: its first slanted row.
    (should (member (list (+ tab 7) 101 4 1 nil "#666633") left))
    ;; The right edge's outline is the left's mirror.
    (cl-flet ((mirror (line)
                (pcase-let ((`(,x ,y ,length ,thickness ,vertical ,color) line))
                  (list (- width 1 (+ x (if vertical thickness length) -1)) y length thickness vertical color))))
      (should (equal (sort (mapcar #'mirror left) (lambda (a b) (string< (prin1-to-string a) (prin1-to-string b))))
                     (sort (copy-sequence right) (lambda (a b) (string< (prin1-to-string a) (prin1-to-string b)))))))))

(ert-deftest lispm-desktop-test-strip-tab-right ()
  "The right edge's tab is the left one's outline mirrored, Mac OS 9's light
kept: lit at its left, shaded at its right."
  (let ((left lispm-desktop-platinum--strip-tab)
        (right lispm-desktop-platinum--strip-tab-right))
    (should (= (length left) (length right)))
    (cl-loop for l in left for r in right
             do (should (= (length l) (length r) 17))
             do (dotimes (i 17)
                  (should (eq (eq (aref l i) ?.) (eq (aref r (- 16 i)) ?.)))))
    (should (equal (lispm-desktop-platinum--strip-tab-ends right) (make-list 24 16)))
    (dolist (row (seq-subseq right 2 21))
      (should (eq (aref row 15) ?8)))))

(ert-deftest lispm-desktop-test-strip-inverse ()
  "The outline is drawn in the inverse of what it lies on, as Mac OS 9's XOR."
  (should (equal (lispm-desktop-platinum-inverse "#9999CC") "#666633"))
  (should (equal (lispm-desktop-platinum-inverse "black") "#ffffff")))

(ert-deftest lispm-desktop-test-strip-keyboard ()
  "C-c b goes to the strip: C-f and C-b move between the modules, Return or
Space opens the ringed one's menu, and C-g leaves; a collapsed strip shows
whole meanwhile."
  (lispm-desktop-test--with-strip
    (let ((opened nil)
          (rings nil)
          (lispm-desktop-strip-collapsed t))
      (cl-letf (((symbol-function 'lispm-desktop-strip--live-p) #'always)
                ((symbol-function 'lispm-desktop-strip--render)
                 (lambda () (when lispm-desktop-strip--focus
                              (push (cons lispm-desktop-strip--focus lispm-desktop-strip-collapsed) rings))))
                ((symbol-function 'lispm-desktop-strip--open)
                 (lambda (key) (push key opened) '(:label "Chosen"))))
        (let ((unread-command-events (list ?\C-f ?\C-f ?\C-b ?\C-f ?
)))
          (lispm-desktop-strip-select))
        (should (equal opened '(keyboard)))
        (should (equal (mapcar #'car (reverse rings)) '(appearance desktop keyboard desktop keyboard keyboard)))
        (should-not (cdr (car rings)))
        (should lispm-desktop-strip-collapsed)
        (should-not lispm-desktop-strip--focus)
        (setq opened nil)
        (let ((unread-command-events (list ?\C-b ?\C-g)))
          (lispm-desktop-strip-select))
        (should-not opened)
        ;; Tab and Shift-Tab ring the modules too, as in any panel.
        (setq rings nil)
        (let ((unread-command-events (list ?\t ?\t 'backtab ?\C-g)))
          (lispm-desktop-strip-select))
        (should (equal (mapcar #'car (reverse rings)) '(appearance desktop keyboard desktop)))))))

(ert-deftest lispm-desktop-test-strip-background-set-when-changed ()
  "Drawing the strip again sets its frame's background only when the
colour changed: NS Emacs clears a frame whenever its background is set."
  (let ((lispm-desktop-strip--frame (selected-frame))
        (color "#C0C0C0")
        (background "#C0C0C0")
        (sets nil))
    (cl-letf (((symbol-function 'lispm-desktop-strip--live-p) #'always)
              ((symbol-function 'lispm-desktop-strip--line) (lambda () "strip"))
              ((symbol-function 'lispm-ui-color) (lambda (_key) color))
              ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
              ((symbol-function 'lispm-desktop-strip--width) (lambda () 100))
              ((symbol-function 'lispm-desktop-strip--place) #'ignore)
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter) (and (eq parameter 'background-color) background)))
              ((symbol-function 'set-frame-parameter)
               (lambda (_frame parameter value)
                 (push (cons parameter value) sets)
                 (when (eq parameter 'background-color) (setq background value)))))
      (unwind-protect
          (progn
            (lispm-desktop-strip--render)
            (lispm-desktop-strip--render)
            (should-not sets)
            (setq color "#1b1d24")
            (lispm-desktop-strip--render)
            (lispm-desktop-strip--render)
            (should (equal sets '((background-color . "#1b1d24")))))
        (when (get-buffer lispm-desktop-strip-buffer-name)
          (kill-buffer lispm-desktop-strip-buffer-name))))))

(ert-deftest lispm-desktop-test-strip-walks-menus ()
  "In a module's menu opened from the keyboard, Right and Left go on to the
menu of the module beside, as along the menu bar."
  (lispm-desktop-test--with-strip
    (let ((opened nil))
      (cl-letf (((symbol-function 'lispm-desktop-strip--open)
                 (lambda (key)
                   (push key opened)
                   (when (< (length opened) 3)
                     (throw 'lispm-ui-menu-bar-step (if (eq key 'appearance) -1 1)))
                   nil)))
        (should (equal (lispm-desktop-strip--walk (lispm-desktop-strip--modules) 0) '(nil . 0)))
        (should (equal opened '(appearance mail appearance)))))))

(ert-deftest lispm-desktop-test-native-comp-builds-for-macos-11 ()
  "Native compilation's driver options build for macOS 11 or later, unless
they name a macOS already; set before comp.el loads, the Emacsen compiling
in the background take them."
  (require 'lispm-desktop-native-comp)
  (should (equal (lispm-desktop-native-comp--driver-options '("-Wl,-w"))
                 '("-Wl,-w" "-mmacosx-version-min=11.0")))
  (should (equal (lispm-desktop-native-comp--driver-options '("-mmacosx-version-min=12.0"))
                 '("-mmacosx-version-min=12.0"))))

(ert-deftest lispm-desktop-test-library-path-takes-the-chosen-sdk ()
  "Only the command line tools' SDK on LIBRARY_PATH gives way to the chosen one."
  (require 'lispm-desktop-native-comp)
  (let ((path-separator ":")
        (xcode "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk/usr/lib"))
    (should (equal (lispm-desktop-native-comp--library-path
                    "/a/gcc/lib/:/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib/:/opt/lib" xcode)
                   (concat "/a/gcc/lib/:" xcode ":/opt/lib")))
    (should (equal (lispm-desktop-native-comp--library-path "/a/gcc/lib" xcode) "/a/gcc/lib"))))

(ert-deftest lispm-desktop-test-native-comp-asks-xcrun-at-start ()
  "The SDK xcrun was asked for as Emacs started is the one comp.el's
loading takes, the rest of what it says waited for."
  (require 'lispm-desktop-native-comp)
  (let* ((sdk (make-temp-file "lispm-desktop-test-sdk" t))
         (lispm-desktop-native-comp--xcrun
          (make-process :name "lispm-desktop-test-xcrun" :buffer (generate-new-buffer " *test xcrun*" t)
                        :command (list "/bin/sh" "-c" (format "sleep 0.2; echo %s" (shell-quote-argument sdk)))
                        :connection-type 'pipe :noquery t :sentinel #'ignore)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "usr/lib" sdk) t)
          (cl-letf (((symbol-function 'process-lines) (lambda (&rest _) (error "Waited for xcrun"))))
            (should (equal (lispm-desktop-native-comp--sdk-lib) (expand-file-name "usr/lib" sdk))))
          (should-not lispm-desktop-native-comp--xcrun))
      (delete-directory sdk t))))

(provide 'lispm-desktop-test-control-strip)
;;; lispm-desktop-test-control-strip.el ends here
