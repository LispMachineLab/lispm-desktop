;;; lispm-desktop-test-modals-bar-columns.el --- Modals bar columns tests  -*- lexical-binding: t; -*-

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

;;;; The desktop's modal panels, on LispM UI's lispm-ui-modal

(ert-deftest lispm-desktop-test-store-grid-buttons-press-on-release ()
  "The App Store's grid buttons are held pushed in from the press, as
Mac OS 9's buttons were, and pressed as the mouse rises over them."
  (should (eq (keymap-lookup lispm-desktop-store-grid-map "<down-mouse-1>")
              #'lispm-desktop-store--grid-press)))

(defmacro lispm-desktop-test--with-alert-keys (&rest body)
  "Run BODY where `lispm-ui-alert' reads the events queued in
`unread-command-events', its popup drawn nowhere.  In BODY, `draws' holds
the (PRESSED FOCUSED) of each drawing, the latest first."
  (declare (indent 0))
  `(let ((draws nil))
     (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
               ((symbol-function 'lispm-ui-alert-open) (lambda (&rest _) 'alert))
               ((symbol-function 'lispm-ui-alert--draw)
                (lambda (_frame _icon _message _detail _buttons pressed focused)
                  (push (list pressed focused) draws)))
               ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
               ((symbol-function 'sit-for) #'ignore)
               ((symbol-function 'redisplay) #'ignore))
       ,@body)))

(ert-deftest lispm-desktop-test-title-bar-clicks ()
  "A title bar brings its window forward, rolls up on a double click, and
pops up its buffers on a Meta click."
  (should (keymap-lookup lispm-desktop-platinum-title-map "<tab-line> <mouse-1>"))
  (should (keymap-lookup lispm-desktop-platinum-title-map "<tab-line> <double-mouse-1>"))
  (should (keymap-lookup lispm-desktop-platinum-title-map "<tab-line> M-<mouse-1>")))

(ert-deftest lispm-desktop-test-shade-or-zoom ()
  "A window alone in its column zooms; one sharing it rolls up."
  (save-window-excursion
    (delete-other-windows)
    (let ((zoomed nil) (shaded nil))
      (cl-letf (((symbol-function 'lispm-desktop-platinum-zoom-window) (lambda (_) (setq zoomed t)))
                ((symbol-function 'lispm-desktop-platinum-collapse-window) (lambda (_) (setq shaded t))))
        (lispm-desktop-platinum-shade-or-zoom (selected-window))
        (should (and zoomed (not shaded)))
        (setq zoomed nil)
        (lispm-desktop-platinum-shade-or-zoom (split-window-below))
        (should (and shaded (not zoomed)))))))

(ert-deftest lispm-desktop-test-collapse-ignores-top-side-window ()
  "A solo main window under a top side window (like the editor title strip)
must not advertise or perform in-column collapse against the side window."
  (save-window-excursion
    (let ((ignore-window-parameters t))
      (delete-other-windows))
    (let* ((main (selected-window))
           (strip (display-buffer-in-side-window
                   (lispm-desktop-editor--strip-buffer)
                   '((side . top) (slot . 0) (dedicated . t)
                     (window-parameters (no-delete-other-windows . t)
                                        (no-other-window . t)))))
           (before-h (window-total-height main)))
      (unwind-protect
          (progn
            (should (equal (lispm-desktop-platinum-window-controls main) '(on on nil)))
            (lispm-desktop-platinum-collapse-window main)
            (should (eql (window-total-height main) before-h))
            (let ((lower (split-window main nil 'below)))
              (should (equal (lispm-desktop-platinum-window-controls main) '(on on on)))
              (should (equal (lispm-desktop-platinum-window-controls lower) '(on on on)))))
        (when (window-live-p strip)
          (delete-window strip))))))

(ert-deftest lispm-desktop-test-editor-roll-clears-side-windows ()
  "Rolling up the floating editor removes side windows cleanly without leaving
a stale `window-side' parameter on the root window."
  (save-window-excursion
    (let ((ignore-window-parameters t))
      (delete-other-windows))
    (let ((strip-buf (lispm-desktop-editor--strip-buffer))
          (agents-buf (get-buffer-create "*Agents*")))
      (display-buffer-in-side-window
       strip-buf '((side . top) (slot . 0) (dedicated . t)
                   (window-parameters (no-delete-other-windows . t)
                                      (no-other-window . t))))
      (display-buffer-in-side-window
       agents-buf '((side . left) (slot . -1) (dedicated . t)
                    (window-parameters (no-delete-other-windows . t))))
      (let ((height (lispm-desktop-editor--roll (selected-frame))))
        (should (integerp height))
        (should (eql (length (window-list nil 'no-mini)) 1))
        (should (eq (window-buffer (frame-root-window)) strip-buf))
        (should-not (window-parameter (frame-root-window) 'window-side))
        (should-not (window-parameter (frame-root-window) 'window-slot))))))

(ert-deftest lispm-desktop-test-roll-up ()
  "A floating window rolls up to its title bar alone, as Mac OS 9's
WindowShade rolled it: no minimum height of Emacs's holds it taller, and
no scroll function runs on it while none of its text is in sight.  It
rolls down to the height it is given, its buffer as it was."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (setq-local tab-line-format "Title" header-line-format nil mode-line-format nil)
      (let ((frame (selected-frame))
            (window (selected-window))
            (heights nil))
        (set-window-buffer window (current-buffer))
        (let ((title (window-tab-line-height window))
              (minimum (window-min-size window nil nil t))
              (unrolled (frame-text-height frame)))
          (should (> minimum title))
          (cl-letf (((symbol-function 'set-frame-height)
                     (lambda (_frame height &optional _pretend pixelwise)
                       (should pixelwise)
                       (push height heights))))
            (lispm-desktop-platinum-roll-up frame title)
            (should (= (window-min-size window nil nil t) title))
            ;; The title bar, unless a line of the font is as tall: Emacs
            ;; shows a tab line only in a window taller than a line.
            (should (= (car heights) (max title (1+ (frame-char-height frame)))))
            (should (= (lispm-desktop-platinum-rolled-up-height frame) unrolled))
            (should (local-variable-p 'window-scroll-functions))
            (should-not window-scroll-functions)
            (lispm-desktop-platinum-roll-down frame 300)
            (should (= (car heights) 300))
            (should (= (window-min-size window nil nil t) minimum))
            (should-not (local-variable-p 'window-scroll-functions))
            (should-not (lispm-desktop-platinum-rolled-up-height frame))))))))

(ert-deftest lispm-desktop-test-rolled-up-window-kept-on-desktop ()
  "A window rolled up keeps to its title bar when put back on the desktop,
as after it was moved or its screen changed size, and is remembered at
the height it rolls down to."
  (let* ((frame (selected-frame))
         (rolled (frame-text-height frame))
         (sizes nil))
    (cl-letf (((symbol-function 'frame-parent) (lambda (&optional _) frame))
              ((symbol-function 'set-frame-size)
               (lambda (_frame width height &optional _pixelwise) (push (cons width height) sizes)))
              ((symbol-function 'set-frame-position) #'ignore)
              ;; CI's Emacs builds have no window system, and so no tab bar.
              ((symbol-function 'tab-bar-height) (lambda (&rest _) 0)))
      (unwind-protect
          (progn
            (set-frame-parameter frame 'lispm-desktop-platinum-rolled-up (cons (current-buffer) 300))
            (should (= (nth 3 (lispm-desktop-apps--geometry frame)) 300))
            (lispm-desktop-apps--put frame (list 0 0 (frame-text-width frame) 300))
            (should (seq-every-p (lambda (size) (= (cdr size) rolled)) sizes))
            (set-frame-parameter frame 'lispm-desktop-platinum-rolled-up nil)
            (should (= (nth 3 (lispm-desktop-apps--geometry frame)) rolled))
            (lispm-desktop-apps--put frame (list 0 0 (frame-text-width frame) 300))
            (should (/= (cdar sizes) rolled)))
        (set-frame-parameter frame 'lispm-desktop-platinum-rolled-up nil)))))

(ert-deftest lispm-desktop-test-status-drawings ()
  "The battery and the load meter, the Control Strip's module icons, are
sixteen pixels square and draw at any level."
  (let ((palette (lispm-desktop-test--platinum-palette)))
    (dolist (percent '(0 5 50 100))
      (should (equal (lispm-desktop-test--size (lispm-desktop-platinum-draw-battery palette percent t))
                     '(16 . 16)))
      (should (eq (dom-tag (lispm-desktop-platinum-draw-battery palette percent nil)) 'svg)))
    (should (equal (lispm-desktop-test--pixel (lispm-desktop-platinum-draw-battery palette 100 nil) 5 7)
                   "#000000"))
    (should (equal (lispm-desktop-test--pixel (lispm-desktop-platinum-draw-battery palette 0 nil) 5 7)
                   "#C0C0C0"))
    (dolist (fraction '(0.0 0.5 1.5))
      (should (equal (lispm-desktop-test--size (lispm-desktop-platinum-draw-meter palette fraction))
                     '(16 . 16))))
    (cl-flet ((bar (fraction x) (lispm-desktop-test--pixel (lispm-desktop-platinum-draw-meter palette fraction)
                                                           x 13)))
      (should (equal (bar 0.5 2) "#000000"))
      (should (equal (bar 0.5 12) "#808080")))))

(require 'time)
(defvar load)
(defvar mail)

(ert-deftest lispm-desktop-test-status-notes ()
  "What Emacs computes for the time and the battery is noted for the menu bar."
  (let ((load " 1.25") (mail t) (lispm-desktop-platinum--load nil) (lispm-desktop-platinum--mail nil))
    (lispm-desktop-platinum--note-time)
    (should (equal lispm-desktop-platinum--load "1.25"))
    (should (eq lispm-desktop-platinum--mail t)))
  (let ((lispm-desktop-platinum--battery nil))
    (lispm-desktop-platinum--note-battery '((?p . "87")))
    (should (equal (alist-get ?p lispm-desktop-platinum--battery) "87"))))

(require 'battery)

(ert-deftest lispm-desktop-test-battery-pmset-in-the-background ()
  "Emacs reads the battery from what pmset answered last, asked again in
the background, its battery updated once pmset answers; the first time it
waits for pmset."
  (lispm-desktop-test--with-exec ran
    (let ((lispm-desktop-platinum--pmset nil)
          (lispm-desktop-platinum--pmset-asked nil)
          (lispm-desktop-platinum--pmset-answered nil)
          (display-battery-mode t)
          (waited 0)
          (updated nil)
          (answer (lambda (percent)
                    (format "Now drawing from 'Battery Power'
 -InternalBattery-0 (id=1)\t%d%%; discharging; 4:12 remaining present: true
" percent))))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program &rest _)
                   (should (equal program "pmset"))
                   (cl-incf waited)
                   (insert (funcall answer 90))
                   0))
                ((symbol-function 'battery-update)
                 (lambda () (push (lispm-desktop-platinum--battery-pmset #'battery-pmset) updated))))
        (should (equal (alist-get ?p (lispm-desktop-platinum--battery-pmset #'battery-pmset)) "90"))
        (should (= waited 1))
        (should (equal (car (car ran)) "pmset"))
        (should (equal (cadr (car ran)) '("-g" "ps")))
        ;; pmset answers: Emacs's battery is updated with it, pmset not asked again.
        (funcall (nth 2 (car ran)) 0 (funcall answer 80) "")
        (should (equal (alist-get ?p (car updated)) "80"))
        (should (equal (alist-get ?t (car updated)) "4:12"))
        (should (= (length ran) 1))
        ;; The next minute: what it answered, and asked again, not waited for.
        (should (equal (alist-get ?p (lispm-desktop-platinum--battery-pmset #'battery-pmset)) "80"))
        (should (= (length ran) 2))
        (should (= waited 1))
        ;; Asked meanwhile, pmset not answering yet: asked once.
        (lispm-desktop-platinum--battery-pmset #'battery-pmset)
        (should (= (length ran) 2))))))

(ert-deftest lispm-desktop-test-menu-bar-lines ()
  "The menu bar is drawn: a lit top line, platinum, a shaded line and a black
line, the screen's corners rounded over its ends, an open menu's title
in the variation colour; the bar runs from edge to edge."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (plain (lispm-desktop-platinum-draw-menu-title palette 40 :corner 'left))
         (open (lispm-desktop-platinum-draw-menu-title palette 40 :highlighted t :corner 'right)))
    (cl-flet ((at (svg x y) (lispm-desktop-test--pixel svg x y)))
      (should (equal (mapcar (lambda (y) (at plain 20 y)) '(0 1 10 18 19))
                     '("#FFFFFF" "#DDDDDD" "#DDDDDD" "#999999" "#000000")))
      (should (equal (at plain 0 0) "#000000"))
      (should (equal (at plain 0 10) "#FFFFFF"))
      (should (equal (at open 39 0) "#000000"))
      (should (equal (mapcar (lambda (y) (at open 20 y)) '(0 1 10 18 19))
                     '("#6666CC" "#333399" "#333399" "#000088" "#000000")))))
  (let ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
        (lispm-desktop-platinum-menus-function nil))
    (cl-letf (((symbol-function 'lispm-desktop-platinum-menu-status) #'ignore)
              ((symbol-function 'frame-inner-width) (lambda (&rest _) 900)))
      ;; The bar's own stretch takes what its titles leave.
      (let* ((items (lispm-desktop-platinum-menu-bar-line))
             (filler (assq 'lispm-desktop-menu-filler items))
             (others (remq filler items)))
        (should (= (lispm-desktop-test--image-width (nth 2 filler) 0)
                   (- 900 (apply #'+ (mapcar (lambda (item) (string-pixel-width (nth 2 item)))
                                             others)))))))))

(ert-deftest lispm-desktop-test-menu-status ()
  "The menu bar keeps other status text and the time, as Mac OS 9's held
its clock alone; the load, the mail and the battery are in the Control
Strip."
  (let ((labels nil)
        (lispm-ui-current-palette (lispm-ui-derive-palette "#FFFFFF" "#000000"
                                                                                 "#777777" "#6363CE"))
        (global-mode-string '("" "λ 2" display-time-string))
        (display-time-string "9:41AM")
        (display-time-mode t)
        (display-time-format "%-I:%M %p")
        (lispm-desktop-platinum--load "")
        (lispm-desktop-platinum--mail nil))
    ;; A batch Emacs formats every mode line construct as "".
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (construct &rest _)
                 (mapconcat (lambda (part) (if (stringp part) part "")) (ensure-list construct) ""))))
      (setq labels (mapcar (lambda (item)
                             (substring-no-properties
                              (get-text-property 0 'lispm-ui-label (nth 2 item))))
                           (lispm-desktop-platinum-menu-status))))
    (progn
      (should (string-search "λ 2" (nth 0 labels)))
      (should-not (seq-some (lambda (label) (string-search "9:41AM" label)) labels))
      (should (= (length labels) 2))))
  (let ((global-mode-string nil) (display-time-mode nil))
    (should-not (lispm-desktop-platinum-menu-status))))

;;;; The LispM bar

(ert-deftest lispm-desktop-test-menu-status-functions ()
  "Titles of `lispm-desktop-platinum-status-functions' come after the clock,
in the hook's order, as Spotlight's came after Mac OS X's."
  (let ((lispm-ui-current-palette (lispm-ui-derive-palette "#FFFFFF" "#000000"
                                                                                 "#777777" "#6363CE"))
        (global-mode-string nil)
        (display-time-mode t)
        (display-time-format "%H:%M")
        (lispm-desktop-platinum-status-functions nil))
    (add-hook 'lispm-desktop-platinum-status-functions
              (lambda () (list (lispm-desktop-platinum-status-title 'two nil "Two" #'ignore "Second"))))
    (add-hook 'lispm-desktop-platinum-status-functions
              (lambda () (list (lispm-desktop-platinum-status-title 'one nil "One" #'ignore "First"))))
    (should (equal (mapcar #'car (lispm-desktop-platinum-menu-status)) '(lispm-desktop-time one two)))))

(ert-deftest lispm-desktop-test-bar-finds-applications ()
  "The LispM bar finds the desktop's applications and its Control Panels,
each of which Return opens; one the App Store installed, its window
closed, too.  Each panel is found, and each control panel not named as
one of its panels is, as a control panel, not an application."
  (skip-unless (require 'lispm-bar nil t))
  (let* ((lispm-bar-source-functions (list #'lispm-desktop-bar-applications))
         (lispm-desktop-apps (append lispm-desktop-apps
                                     `((feeds :name "Feeds" :store t :activate ignore :visible ,#'ignore
                                              :listed-while-open t)
                                       (gone :name "Gone" :activate ignore :visible ,#'ignore)
                                       (lib :name "Lib" :store t :activate ignore :visible ,#'ignore))))
         (things (progn (lispm-desktop-settings--define-apps) (lispm-desktop-bar-applications)))
         (named (lambda (name) (seq-filter (lambda (thing) (equal (plist-get thing :name) name)) things))))
    (should (funcall named "Emacs"))
    (should (funcall named "Feeds"))
    (should-not (funcall named "Gone"))
    (should-not (funcall named "Lib"))
    ;; The desktop is no application to open; its Control Panel is.
    (should (eq (plist-get (car (funcall named "Desktop")) :kind) 'control-panel))
    (should (eq (plist-get (car (funcall named "Network")) :kind) 'control-panel))
    (should (equal (plist-get (car (funcall named "Network")) :label) "Control Panel"))
    (should (eq (plist-get (car (funcall named "System")) :kind) 'control-panel))
    (should (= (length (funcall named "Appearance")) 1))
    (should (seq-every-p (lambda (thing) (functionp (plist-get thing :open))) things))
    (should (equal (plist-get (car (lispm-bar-find "netw")) :name) "Network"))
    (let ((shown nil))
      (cl-letf (((symbol-function 'lispm-desktop-settings-show) (lambda (&optional panel) (setq shown panel)))
                ((symbol-function 'lispm-desktop-settings-show-category) (lambda (category) (setq shown category))))
        (funcall (plist-get (car (funcall named "Network")) :open))
        (should (eq shown 'network))
        (funcall (plist-get (car (funcall named "System")) :open))
        (should (eq shown 'settings-system))
        (lispm-desktop-bar-setup-model)
        (should (eq shown 'lispm))))))

(ert-deftest lispm-desktop-test-bar-activity ()
  "The bar says what LispM does with the desktop's tools in its words."
  (let ((lispm-desktop-apps lispm-desktop-apps))
    (lispm-desktop-settings--define-apps)
    (should (equal (lispm-desktop-bar-activity "desktop_open" '((app . "settings-system"))) "Opening System…")))
  (should (equal (lispm-desktop-bar-activity "desktop_open" '((app . "Stickies"))) "Opening Stickies…"))
  (should-not (lispm-desktop-bar-activity "read_file" '((path . "x")))))

(ert-deftest lispm-desktop-test-row-shades-sorted-column ()
  "A row's right-hand column carries the sorted column's face to the edge."
  (cl-letf (((symbol-function 'lispm-desktop-sidebar--column-pixels) (lambda () 100)))
    (let ((row (lispm-desktop-sidebar--row "" "name" "3h" 300)))
      (should (string-search "3h" row))
      (should (equal (get-text-property (1- (length row)) 'face row) 'lispm-desktop-platinum-sorted)))))

;;;; Main area columns

(defmacro lispm-desktop-test--with-layout (&rest body)
  "Run BODY in a frame of one main window, with the columns' rules on."
  `(save-window-excursion
     (let ((display-buffer-alist
            '((lispm-desktop-main-area--astray-p lispm-desktop-main-area-display-file)
              (lispm-desktop-main-area--session-p lispm-desktop-main-area-display-session)))
           (switch-to-buffer-obey-display-actions t)
           (window-min-width 4))
       (delete-other-windows)
       ,@body)))

(defun lispm-desktop-test--session (name)
  "Return a fresh buffer NAME laid out as a session."
  (with-current-buffer (get-buffer-create name)
    (setq lispm-desktop-conversation-buffer t)
    (current-buffer)))

(defun lispm-desktop-test--file (name)
  "Return a buffer visiting a temporary file NAME."
  (find-file-noselect (expand-file-name name temporary-file-directory)))

(defun lispm-desktop-test--left-p (a b)
  "Return non-nil when the window of buffer A is left of B's."
  (< (car (window-edges (get-buffer-window a))) (car (window-edges (get-buffer-window b)))))

(ert-deftest lispm-desktop-test-file-from-session-goes-right ()
  "A file opened from a session window opens to its right; the session stays."
  (lispm-desktop-test--with-layout
   (let ((session (lispm-desktop-test--session "lispm-desktop-test session"))
         (file (lispm-desktop-test--file "lispm-desktop-test-a.txt")))
     (switch-to-buffer session)
     (switch-to-buffer file)
     (should (get-buffer-window session))
     (should (lispm-desktop-test--left-p session file))
     (should (eq (window-buffer (selected-window)) file)))))

(ert-deftest lispm-desktop-test-session-from-file-goes-left ()
  "A session shown from a file window goes to the left of the file."
  (lispm-desktop-test--with-layout
   (let ((session (lispm-desktop-test--session "lispm-desktop-test session 2"))
         (file (lispm-desktop-test--file "lispm-desktop-test-b.txt")))
     (switch-to-buffer file)
     (switch-to-buffer session)
     (should (get-buffer-window file))
     (should (lispm-desktop-test--left-p session file)))))

(ert-deftest lispm-desktop-test-session-reuses-session-column ()
  "With both columns open, a session from the file side replaces the session."
  (lispm-desktop-test--with-layout
   (let ((one (lispm-desktop-test--session "lispm-desktop-test session 3"))
         (two (lispm-desktop-test--session "lispm-desktop-test session 4"))
         (file (lispm-desktop-test--file "lispm-desktop-test-c.txt")))
     (switch-to-buffer one)
     (switch-to-buffer file)
     (switch-to-buffer two)
     (should (= (length (window-list)) 2))
     (should-not (get-buffer-window one))
     (should (lispm-desktop-test--left-p two file)))))

(ert-deftest lispm-desktop-test-other-buffer-from-session-goes-right ()
  "Any buffer switched to from a session window goes right, not over it."
  (lispm-desktop-test--with-layout
   (let ((session (lispm-desktop-test--session "lispm-desktop-test session 6"))
         (other (get-buffer-create "lispm-desktop-test other")))
     (switch-to-buffer session)
     (switch-to-buffer other)
     (should (get-buffer-window session))
     (should (lispm-desktop-test--left-p session other)))))

(ert-deftest lispm-desktop-test-popups-are-left-alone ()
  "A buffer displayed as a popup is not taken over by the columns."
  (lispm-desktop-test--with-layout
   (let ((session (lispm-desktop-test--session "lispm-desktop-test session 7")))
     (switch-to-buffer session)
     (should-not (lispm-desktop-main-area--astray-p (get-buffer-create "lispm-desktop-test popup")
                                                    '(display-buffer-pop-up-window))))))

(define-derived-mode lispm-desktop-test-chat-mode special-mode "Chat"
  "A stand-in for an agent's chat mode.")

(ert-deftest lispm-desktop-test-chat-mode-is-a-session ()
  "A buffer in a registered chat mode keeps to the session column at once."
  (lispm-desktop-test--with-layout
   (let ((lispm-desktop-conversation-modes '(lispm-desktop-test-chat-mode))
         (file (lispm-desktop-test--file "lispm-desktop-test-f.txt"))
         (chat (with-current-buffer (get-buffer-create "lispm-desktop-test chat")
                 (lispm-desktop-test-chat-mode)
                 (current-buffer))))
     (switch-to-buffer file)
     (pop-to-buffer chat)
     (should (lispm-desktop-test--left-p chat file)))))

(ert-deftest lispm-desktop-test-second-file-stays-right ()
  "A second file opened from the session replaces the file, not the session."
  (lispm-desktop-test--with-layout
   (let ((session (lispm-desktop-test--session "lispm-desktop-test session 5"))
         (a (lispm-desktop-test--file "lispm-desktop-test-d.txt"))
         (b (lispm-desktop-test--file "lispm-desktop-test-e.txt")))
     (switch-to-buffer session)
     (switch-to-buffer a)
     (select-window (get-buffer-window session))
     (switch-to-buffer b)
     (should (= (length (window-list)) 2))
     (should (lispm-desktop-test--left-p session b)))))

(ert-deftest lispm-desktop-test-menu-bar-only-outside-the-frame ()
  "A graphical frame keeps its menu bar only where NS draws it, outside."
  (let (set)
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (frame) (not (eq frame 'tty))))
              ((symbol-function 'framep)
               (lambda (frame) (if (eq frame 'tty) t frame)))
              ((symbol-function 'set-frame-parameter)
               (lambda (frame parameter value)
                 (push (list frame parameter value) set))))
      (lispm-desktop-frame-menu-bar 'ns)
      (lispm-desktop-frame-menu-bar 'tty)
      (lispm-desktop-frame-menu-bar 'x))
    (should (equal set '((x menu-bar-lines 0))))))

(ert-deftest lispm-desktop-test-default-font-first-installed ()
  "The default face takes the first preferred family that is installed,
unless the user customized it."
  (let (set)
    (cl-letf (((symbol-function 'font-family-list)
               (lambda (&optional _frame) '("Andale Mono" "Menlo")))
              ((symbol-function 'set-face-attribute)
               (lambda (face _frame &rest attributes)
                 (push (cons face attributes) set))))
      (lispm-desktop-pin-default-font)
      (should (equal set '((default :family "Menlo" :height 120))))
      (setq set nil)
      (cl-letf (((get 'default 'saved-face) '((t :family "Iosevka"))))
        (lispm-desktop-pin-default-font))
      (should-not set))))

(defun lispm-desktop-test--x-properties (checks)
  "Stand in for `x-window-property', reading CHECKS.
CHECKS maps a window (0 for the root) to the window its
_NET_SUPPORTING_WM_CHECK names, or to `gone' for a destroyed window."
  (lambda (_property _frame _type source &rest _)
    (pcase (alist-get source checks)
      ('nil nil)
      ('gone (error "BadWindow"))
      (check check))))

(ert-deftest lispm-desktop-test-exwm-only-without-a-window-manager ()
  "Emacs manages an X display only when no window manager runs on it."
  (let ((lispm-desktop-window-manager 'auto))
    (cl-letf (((symbol-function 'framep) (lambda (frame) frame)))
      (cl-letf (((symbol-function 'x-window-property)
                 (lispm-desktop-test--x-properties nil)))
        (should-not (lispm-desktop-exwm-wanted-p 'ns))
        (should (lispm-desktop-exwm-wanted-p 'x))
        (let ((lispm-desktop-window-manager nil))
          (should-not (lispm-desktop-exwm-wanted-p 'x))))
      ;; A running window manager: the root names a window naming itself.
      (cl-letf (((symbol-function 'x-window-property)
                 (lispm-desktop-test--x-properties '((0 . 7) (7 . 7)))))
        (should-not (lispm-desktop-exwm-wanted-p 'x)))
      ;; A window manager that quit left its check window's name behind.
      (cl-letf (((symbol-function 'x-window-property)
                 (lispm-desktop-test--x-properties '((0 . 7) (7 . gone)))))
        (should (lispm-desktop-exwm-wanted-p 'x))))))

(provide 'lispm-desktop-test-modals-bar-columns)
;;; lispm-desktop-test-modals-bar-columns.el ends here
