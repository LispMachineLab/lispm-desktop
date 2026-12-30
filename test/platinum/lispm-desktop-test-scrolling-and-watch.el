;;; lispm-desktop-test-scrolling-and-watch.el --- Scrolling and watch tests  -*- lexical-binding: t; -*-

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

;;;; Controls on lines

(defun lispm-desktop-test--image-width (string position)
  "Return the width of the SVG image STRING displays at POSITION."
  (let* ((spec (get-text-property position 'display string))
         (data (plist-get (cdr spec) :data)))
    (and (string-match "width=\"\\([0-9]+\\)\"" data)
         (string-to-number (match-string 1 data)))))

(ert-deftest lispm-desktop-test-tab-row ()
  "A row of tabs is as wide as asked, the pane's edge running on after the
tabs, which carry their properties."
  (let* ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
         (map (make-sparse-keymap))
         (row (lispm-desktop-platinum-tabs `(("One" t keymap ,map help-echo "First") ("Two" nil)) 400)))
    (should (= (length row) 6))
    (should (= (apply #'+ (mapcar (lambda (i) (lispm-desktop-test--image-width row i))
                                  (number-sequence 0 5)))
               400))
    (should (eq (get-text-property 1 'keymap row) map))
    (should (equal (get-text-property 1 'help-echo row) "First"))
    ;; The tab in front and the one behind are drawn apart.
    (should-not (equal (get-text-property 1 'display row) (get-text-property 3 'display row)))))

(defun lispm-desktop-test--slice (string position)
  "Return the slice, (X Y WIDTH HEIGHT), STRING displays at POSITION."
  (cdr (assq 'slice (get-text-property position 'display string))))

(ert-deftest lispm-desktop-test-tab-row-close ()
  "A tab given a `:close' function shows a cross before its label: the tab
is drawn whole and shown in three slices, the middle one, the cross and a
little round it, pressed as a title bar's box, the others the tab's, with
its properties.  The cross is drawn pressed while held down."
  (let* ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
         (map (make-sparse-keymap))
         (closed nil)
         (close (lambda () (setq closed t)))
         (row (lispm-desktop-platinum-tabs `(("One" t :close ,close keymap ,map) ("Two" nil)) 400))
         (image (cadr (get-text-property 1 'display row)))
         (width (+ (nth 2 (lispm-desktop-test--slice row 1))
                   (nth 2 (lispm-desktop-test--slice row 2))
                   (nth 2 (lispm-desktop-test--slice row 3)))))
    ;; Edge, three slices, edge; the second tab, edge; the edge running on.
    (should (= (length row) 8))
    (should (eq (cadr (get-text-property 2 'display row)) image))
    (should (eq (cadr (get-text-property 3 'display row)) image))
    (should (equal (lispm-desktop-test--slice row 1) (list 0 0 10 24)))
    (should (equal (lispm-desktop-test--slice row 2) (list 10 0 17 24)))
    (should (equal (car (lispm-desktop-test--slice row 3)) 27))
    (should (string-match (format "width=\"%d\"" width) (plist-get (cdr image) :data)))
    (should (= (+ width 2 (lispm-desktop-test--image-width row 5) 2
                  lispm-desktop-platinum--tabs-lead (lispm-desktop-test--image-width row 7))
               400))
    ;; The tab's slices carry its properties, and no `:close'.
    (dolist (position '(1 3))
      (should (eq (get-text-property position 'keymap row) map))
      (should-not (plist-member (text-properties-at position row) :close)))
    (should-not (get-text-property 5 'keymap row))
    ;; The cross closes the tab, once pressed and let go on it.
    (should (equal (get-text-property 2 'help-echo row) "Close this tab"))
    (should (equal (get-text-property 2 'lispm-desktop-platinum-target row) '(tab-close 0)))
    (cl-letf (((symbol-function 'lispm-desktop-platinum-press)
               (lambda (_position _pressed-p command) (funcall command))))
      (funcall (keymap-lookup (get-text-property 2 'keymap row) "<tab-line> <down-mouse-1>")
               `(down-mouse-1 (,(selected-window) tab-line (20 . 5) 0))))
    (should closed)
    ;; Held down, the tab is drawn again with the cross pressed.
    (unwind-protect
        (progn
          (set-window-parameter nil 'lispm-ui-pressed '(tab-close 0))
          (let ((held (lispm-desktop-platinum-tabs `(("One" t :close ,close keymap ,map)) 400)))
            (should-not (equal (cadr (get-text-property 1 'display held)) image))))
      (set-window-parameter nil 'lispm-ui-pressed nil))))

(ert-deftest lispm-desktop-test-toolbar-label-keeps-image-icons ()
  "Trimming a toolbar label drops plain spaces but keeps a space showing an icon."
  (let ((icon (propertize " " 'display '(image :type png :file "x.png"))))
    (should (equal (lispm-desktop-sidebar--trim (concat " " icon "+ ")) (concat icon "+")))
    (should (get-text-property 0 'display (lispm-desktop-sidebar--trim (concat " " icon "+ "))))))

(ert-deftest lispm-desktop-test-scroll-bar-windows ()
  "Files get scroll bars; sessions and side windows other than lists do not."
  (save-window-excursion
    (delete-other-windows)
    (let ((lispm-desktop-platinum-scroll-bar-functions (list #'lispm-desktop--session-scroll-bar))
          (file (lispm-desktop-test--file "lispm-desktop-test-i.txt"))
          (session (lispm-desktop-test--session "lispm-desktop-test session 9")))
      (set-window-buffer (selected-window) file)
      (should (lispm-desktop-platinum--scroll-window-p (selected-window)))
      (set-window-buffer (selected-window) session)
      (should-not (lispm-desktop-platinum--scroll-window-p (selected-window)))
      (let ((side (display-buffer-in-side-window (get-buffer-create " lispm-desktop-test popup")
                                                 '((side . bottom)))))
        (should-not (lispm-desktop-platinum--scroll-window-p side))))))

(ert-deftest lispm-desktop-test-platinum-knows-no-application ()
  "Platinum draws the chrome and asks the desktop what it needs to know of
the applications: none of its files names the agents, the terminals, the
sidebar, the browser, the App Store, the editor or the desktop itself."
  (dolist (file (lispm-desktop-test--source-files "lisp" "\\`lispm-desktop-platinum.*\\.el\\'"))
    (with-temp-buffer
      (insert-file-contents file)
      (should-not (re-search-forward
                   (concat "lispm-desktop-\\(?:agent\\|sidebar\\|term-[a-ln-z]\\|browser\\|store\\|settings"
                           "\\|main-area\\|show\\_>\\|editor\\|finder\\|apps\\|surface\\|interface\\)"
                           "\\|lispm-desktop--")
                   nil t)))))

(ert-deftest lispm-desktop-test-platinum-asks-the-desktop ()
  "What platinum shows of the applications, the applications tell it: a
buffer's icon, title and status, whether its window scrolls or is listed,
what a side window's close box does and which windows trade places."
  (let ((lispm-desktop-platinum-buffer-icon-functions (list (lambda (_) "ICON")))
        (lispm-desktop-platinum-buffer-title-functions (list (lambda (_) "A title")))
        (lispm-desktop-platinum-scroll-bar-functions (list (lambda (_) 'yes)))
        (lispm-desktop-platinum-running-buffers-functions (list (lambda () (list (current-buffer)))))
        (closed nil))
    (with-temp-buffer
      (should (equal (lispm-desktop-platinum--choose-icon (current-buffer)) "ICON"))
      (should (equal (lispm-desktop-platinum-buffer-title (current-buffer)) "A title"))
      (should (member "A title" (lispm-desktop-platinum--running-programs))))
    (save-window-excursion
      (delete-other-windows)
      (let ((side (display-buffer-in-side-window (get-buffer-create " lispm-desktop-test side")
                                                 '((side . bottom))))
            (lispm-desktop-platinum-side-window-close-function (lambda (window) (setq closed window))))
        (should (lispm-desktop-platinum--scroll-window-p side))
        (lispm-desktop-platinum-close-window side)
        (should (eq closed side))
        (let ((lispm-desktop-platinum-scroll-bar-functions nil))
          (should-not (lispm-desktop-platinum--scroll-window-p side))
          (should (lispm-desktop-platinum--scroll-window-p (selected-window))))))
    (with-temp-buffer
      (setq-local lispm-desktop-platinum-listed nil)
      (let ((hidden (current-buffer)))
        (should-not (memq hidden (lispm-desktop-platinum-window-buffers (selected-window))))))))

;;;; Scroll bar interaction

(ert-deftest lispm-desktop-test-scroll-repeat-follows-live-thumb ()
  "Repeat only while the pointer remains on the same side of the thumb."
  (let* ((window (selected-window))
         (frame (window-frame window))
         (layout '(:track 0 :track-length 180 :up 180 :down 195 :arrow 15))
         (pointer '(108 . 254))
         (thumb '(0 . 16))
         (ticks 0)
         (steps 0))
    (cl-letf (((symbol-function 'frame-parent) (lambda (_) frame))
              ((symbol-function 'frame-position) (lambda (_) '(60 . 50)))
              ((symbol-function 'lispm-desktop-platinum-origin) (lambda (_) '(40 . 150)))
              ((symbol-function 'mouse-absolute-pixel-position) (lambda () pointer))
              ((symbol-function 'frame-pixel-width) (lambda (&optional _) 16))
              ((symbol-function 'frame-pixel-height) (lambda (&optional _) 211))
              ((symbol-function 'frame-visible-p) (lambda (_) t))
              ((symbol-function 'frame-parameter)
               (lambda (_ key)
                 (pcase key
                   ('lispm-desktop-platinum-scroll-target window)
                   ('lispm-ui-scroll-thumb thumb)
                   ('lispm-desktop-platinum-scroll-geometry layout))))
              ((symbol-function 'sit-for) (lambda (&rest _) (< (cl-incf ticks) 9)))
              ((symbol-function 'lispm-desktop-platinum--scroll-in)
               (lambda (win step) (should (eq window win)) (cl-incf steps) (funcall step))))
      (dolist (delta '(22 32))
        ;; Two pages land on or beyond the pointer.  Do not overshoot again.
        (setq ticks 0 steps 0 thumb '(0 . 16))
        (lispm-desktop-platinum--scroll-repeat
         window (lambda () (setq thumb (cons (+ delta (car thumb)) 16))) frame '(page . down))
        (should (= steps 2)))
      (setq pointer '(108 . 402) ticks 0 steps 0)
      (lispm-desktop-platinum--scroll-repeat
       window (lambda () (setq pointer '(116 . 402))) frame '(line . down))
      (should (= steps 1))
      (save-window-excursion
        (with-temp-buffer
          (setq pointer '(108 . 402) ticks 0 steps 0)
          (lispm-desktop-platinum--scroll-repeat
           window (lambda () (set-window-buffer window (current-buffer))) frame '(line . down))
          (should (= steps 1)))))))

(ert-deftest lispm-desktop-test-scroll-native-drift ()
  "Repair out-of-band geometry changes once, even for an unchanged layout."
  (let ((height 162) (position '(574 . 213)) resized moved)
    (cl-letf (((symbol-function 'frame-pixel-width) (lambda (_) 16))
              ((symbol-function 'frame-pixel-height) (lambda (_) height))
              ((symbol-function 'frame-position) (lambda (_) position))
              ((symbol-function 'frame-visible-p) (lambda (_) t))
              ((symbol-function 'set-frame-size)
               (lambda (_ width h pixelwise)
                 (push (list width h pixelwise) resized) (setq height h)))
              ((symbol-function 'set-frame-position)
               (lambda (_ x y) (push (setq position (cons x y)) moved))))
      (dotimes (_ 2)
        (lispm-desktop-platinum--scroll-position 'bar 574 41 334))
      (should (equal resized '((16 334 t))))
      (should (equal moved '((574 . 41)))))))

(ert-deftest lispm-desktop-test-scroll-ns-corners-cover-whole-bar ()
  "When both resize corners overlap, even a compact Win3 thumb is unsafe."
  (let ((lispm-desktop-look 'win3)
        (visible t) (fallback t) changes
        (params (copy-tree '((lispm-desktop-control-ns . inset)
                             (lispm-ui-scroll-thumb . (8 . 4))
                             (lispm-desktop-platinum-scroll-key . old)))))
    (cl-letf (((symbol-function 'frame-pixel-width) (lambda (_) 16))
              ((symbol-function 'frame-pixel-height) (lambda (_) 24))
              ((symbol-function 'frame-position) (lambda (_) '(0 . 0)))
              ((symbol-function 'set-frame-size) #'ignore)
              ((symbol-function 'frame-parameter) (lambda (_ key) (alist-get key params)))
              ((symbol-function 'set-frame-parameter)
               (lambda (_ key value) (setf (alist-get key params) value)))
              ((symbol-function 'frame-visible-p) (lambda (_) visible))
              ((symbol-function 'make-frame-invisible)
               (lambda (&rest _) (push 'hide changes) (setq visible nil)))
              ((symbol-function 'make-frame-visible)
               (lambda (_) (push 'show changes) (setq visible t)))
              ((symbol-function 'lispm-desktop-platinum--control-pad-p) (lambda (_) fallback)))
      (dolist (height '(24 27 12))
        (should-not (lispm-desktop-platinum--scroll-position 'bar 0 0 height))
        (should-not visible))
      (should-not (alist-get 'lispm-ui-scroll-thumb params))
      (should-not (alist-get 'lispm-desktop-platinum-scroll-key params))
      (should (equal (lispm-desktop-platinum--scroll-position 'bar 0 0 334) '(12 15)))
      (should visible)
      (setq fallback nil)
      (should (equal (lispm-desktop-platinum--scroll-position 'bar 0 0 24) '(0 0)))
      (should (equal changes '(show hide))))))

(ert-deftest lispm-desktop-test-scroll-ns-lock-only-bar ()
  "Temporary titles are scoped to a parented bar and restored even on failure."
  (let ((title "Original") (parent nil) target (calls 0) undecorated strip fail)
    (cl-letf (((symbol-function 'frame-parent) (lambda (_) parent))
              ((symbol-function 'frame-live-p) (lambda (_) t))
              ((symbol-function 'frame-parameter)
               (lambda (_ key)
                 (pcase key
                   ('title title)
                   ('undecorated undecorated)
                   ('lispm-desktop-control-strip strip)
                   ('lispm-desktop-platinum-scroll-target target))))
              ((symbol-function 'set-frame-parameter)
               (lambda (_ key value) (should (eq key 'title)) (setq title value)))
              ((symbol-function 'ns-do-applescript)
               (lambda (script)
                 (cl-incf calls)
                 (should-not (equal title "Original"))
                 (should (string-match-p (regexp-quote title) script))
                 (if fail (error "Unavailable") "0"))))
      (should-not (lispm-desktop-platinum--control-lock-ns 'bar))
      (setq parent (selected-frame))
      (should-not (lispm-desktop-platinum--control-lock-ns 'bar))
      (setq target (selected-window))
      (should-not (lispm-desktop-platinum--control-lock-ns 'bar))
      (should (= calls 0))
      (setq undecorated t)
      (should (lispm-desktop-platinum--control-lock-ns 'bar))
      (should (equal title "Original"))
      (setq fail t)
      (should-not (lispm-desktop-platinum--control-lock-ns 'bar))
      (should (equal title "Original"))
      (setq target nil fail nil)
      (should-not (lispm-desktop-platinum--control-lock-ns 'ordinary))
      (setq strip t)
      (should (lispm-desktop-platinum--control-lock-ns 'strip))
      (should (equal title "Original"))
      (should (= calls 3)))))

(ert-deftest lispm-desktop-test-scroll-inset-hit-and-paint ()
  "Fallback controls match their drawing without using NS corner pixels."
  (should (equal lispm-desktop-platinum--scroll-insets '(12 15)))
  (dolist (look '(platinum win3 genera))
    (let* ((lispm-desktop-look look)
           (lispm-ui-current-palette (lispm-ui-look-palette look))
           (layout (lispm-desktop-platinum--scroll-layout-at 307 12))
           (thumb (cons (plist-get layout :track) 16))
           (svg (lispm-desktop-platinum--scroll-drawing 334 thumb t 12 15))
           (inner (car (last (dom-by-tag svg 'svg)))))
      (should (= (dom-attr inner 'y) 12))
      (should (= (dom-attr inner 'height) 307))
      (dolist (y '(0 8 11 319 326 333))
        (should-not (lispm-desktop-platinum--scroll-hit layout thumb y)))
      (should (eq 'drag (lispm-desktop-platinum--scroll-hit layout thumb (+ (car thumb) 8))))
      (dolist (arrow '((:up . up) (:down . down)))
        (should (equal (cons 'line (cdr arrow))
                       (lispm-desktop-platinum--scroll-hit
                        layout thumb (+ 7 (plist-get layout (car arrow))))))))))

;;;; The watch on the pointer

(ert-deftest lispm-desktop-test-platinum-watch ()
  "The watch pointer is Mac OS 9.0.4's: eight frames ten pixels by sixteen,
twelve to six as read off its screen, the rest their mirror images; the
hot spot is on it."
  (let* ((strap (make-list 4 "  ######  "))
         (seen (mapcar (lambda (face) (string-join (append strap face strap) "\n"))
                       '((" #......# " "#....#...#" "#....#...#" "#....#...#"
                          "#..###...#" "#........#" "#........#" " #......# ")
                         (" #......# " "#........#" "#......#.#" "#.....#..#"
                          "#..###...#" "#........#" "#........#" " #......# ")
                         (" #......# " "#........#" "#........#" "#........#"
                          "#..#####.#" "#........#" "#........#" " #......# ")
                         (" #......# " "#........#" "#........#" "#........#"
                          "#..###...#" "#.....#..#" "#........#" " #......# ")
                         (" #......# " "#........#" "#........#" "#........#"
                          "#..###...#" "#....#...#" "#....#...#" " #......# "))))
         (frames (lispm-desktop-platinum-watch-frames))
         (hands lispm-desktop-platinum-watch-hands))
    (should (= (length frames) 8))
    (should (equal (seq-take frames 5) seen))
    (dolist (frame frames)
      (let ((rows (split-string frame "\n")))
        (should (= (length rows) 16))
        (should (seq-every-p (lambda (row) (string-match-p "\\`[#. ]\\{10\\}\\'" row)) rows))))
    (pcase-let ((`(,x . ,y) lispm-desktop-platinum-watch-hot-spot))
      (should (and (< -1 x 10) (< -1 y 16))))
    ;; Mirrored about the hands' column, the sixth: half past one becomes
    ;; half past ten, half past four half past seven, and three falls on
    ;; the hour hand.
    (cl-flet ((mirror (hand) (mapcar (pcase-lambda (`(,x . ,y)) (cons (- 10 x) y)) hand)))
      (should (equal (nth 7 hands) (mirror (nth 1 hands))))
      (should (equal (nth 5 hands) (mirror (nth 3 hands))))
      (should-not (nth 6 hands))
      (pcase-dolist (`(,x . ,y) (mirror (nth 2 hands)))
        (should (eq (aref (nth y lispm-desktop-platinum-watch-case) x) ?#))))))

(defmacro lispm-desktop-test--with-loading (&rest body)
  "Run BODY with no loading under way and the module's pointer stubbed:
BODY sees `shown', the last flag the pointer was given, and `told', how
many times it was."
  (declare (indent 0))
  `(let ((lispm-desktop-loading--loadings nil)
         (lispm-desktop-loading--shown nil)
         (shown nil)
         (told 0))
     (cl-letf (((symbol-function 'lispm-desktop-loading--module-p) (lambda () t))
               ((symbol-function 'lispm-desktop-term-module-cursor-loading)
                (lambda (flag) (setq shown flag told (1+ told)))))
       ,@body)))

(ert-deftest lispm-desktop-test-loading-in-front ()
  "A loading is for what is in front: the selected frame, a window of it,
a buffer it shows, by name too, or anything at all; not a buffer the
selected frame does not show, nor one killed."
  (let ((front (get-buffer-create " *lispm-desktop-test front*"))
        (back (get-buffer-create " *lispm-desktop-test back*")))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) front)
          (should (lispm-desktop-loading-in-front-p nil))
          (should (lispm-desktop-loading-in-front-p (selected-frame)))
          (should (lispm-desktop-loading-in-front-p (selected-window)))
          (should (lispm-desktop-loading-in-front-p front))
          (should (lispm-desktop-loading-in-front-p (buffer-name front)))
          (should-not (lispm-desktop-loading-in-front-p back))
          (should-not (lispm-desktop-loading-in-front-p " *lispm-desktop-test none*")))
      (kill-buffer front)
      (kill-buffer back))
    (should-not (lispm-desktop-loading-in-front-p front))))

(ert-deftest lispm-desktop-test-loading-shows-while-in-front ()
  "The watch shows while a loading under way is for what is in front: from
its start, or from when what it is for comes in front, until the last
such loading stops.  The pointer hears only of changes; stopping twice
does nothing."
  (lispm-desktop-test--with-loading
    (let ((buffer (get-buffer-create " *lispm-desktop-test loading*")))
      (unwind-protect
          (save-window-excursion
            (let ((loading (lispm-desktop-loading-start buffer)))
              (should-not shown)
              (should (= told 0))
              (set-window-buffer (selected-window) buffer)
              (lispm-desktop-loading--update (selected-frame))
              (should shown)
              (let ((anywhere (lispm-desktop-loading-start)))
                (should (lispm-desktop-loading-p))
                (lispm-desktop-loading-stop loading)
                (should shown)
                (should (= told 1))
                (lispm-desktop-loading-stop anywhere)
                (should-not shown)
                (should-not (lispm-desktop-loading-p))
                (lispm-desktop-loading-stop anywhere)
                (should (= told 2)))))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-with-loading ()
  "Work done with a loading has the watch while it runs and returns what it
returns; no loading is left behind, even when it fails."
  (lispm-desktop-test--with-loading
    (should (eq (lispm-desktop-with-loading nil (should shown) 'done) 'done))
    (should-not shown)
    (should-error (lispm-desktop-with-loading nil (error "Failed")))
    (should-not shown)
    (should-not lispm-desktop-loading--loadings)))

(ert-deftest lispm-desktop-test-loading-process ()
  "A process's loading lasts while the process runs; its own sentinel is
called as before."
  (lispm-desktop-test--with-loading
    (let* ((events nil)
           (process (make-process :name "lispm-desktop-test-loading" :noquery t
                                  :command '("sh" "-c" "sleep 0.2")
                                  :sentinel (lambda (_ event) (push event events)))))
      (should (eq (lispm-desktop-loading-process process) process))
      (should shown)
      (with-timeout (10 (error "The process did not end"))
        (while (not events)
          (accept-process-output nil 0.05)))
      (should-not shown)
      (should-not lispm-desktop-loading--loadings))))

(defvar display-hourglass)
(defvar hourglass-delay)

(ert-deftest lispm-desktop-test-loading-busy-follows-hourglass ()
  "Emacs at work shows the watch after `hourglass-delay', unless
`display-hourglass' is nil, as Emacs's own busy pointer; the module hears
anew once either is set."
  (let ((display-hourglass t)
        (hourglass-delay 1))
    (should (equal (lispm-desktop-loading--busy-delay) 1.0))
    (setq display-hourglass nil)
    (should-not (lispm-desktop-loading--busy-delay)))
  (let ((timers nil))
    (cl-letf (((symbol-function 'run-at-time) (lambda (_time _repeat function &rest _) (push function timers))))
      (lispm-desktop-loading--busy-changed 'hourglass-delay 0.5 'let nil)
      (should-not timers)
      (lispm-desktop-loading--busy-changed 'hourglass-delay 0.5 'set nil)
      (should (equal timers '(lispm-desktop-loading--tell-busy))))))

(ert-deftest lispm-desktop-test-keymap-items ()
  "A menu keymap becomes menu items: labels, conditions, checks, submenus."
  (let ((map (make-sparse-keymap "Test"))
        (sub (make-sparse-keymap "Sub")))
    (define-key sub [inner] '(menu-item "Inner" ignore))
    ;; Bindings added later come first, as Emacs shows them.
    (define-key map [last] '(menu-item "Last" ignore :enable nil))
    (define-key map [sub] `(menu-item "More" ,sub))
    (define-key map [sep] '(menu-item "--"))
    (define-key map [hidden] '(menu-item "Hidden" ignore :visible nil))
    (define-key map [toggle] '(menu-item "Toggle" ignore :button (:toggle . t)))
    (define-key map [first] '(menu-item "First" ignore :keys "C-x f"))
    ;; Keys may be a function returning them, as Edit's Cut has.
    (define-key map [zeroth] `(menu-item "Zeroth" ignore :keys ,(lambda () "C-x z")))
    (let ((items (lispm-desktop-popup-keymap-items map)))
      (should (equal (mapcar (lambda (item) (if (eq item 'separator) item (plist-get item :label)))
                             items)
                     '("Zeroth" "First" "Toggle" separator "More" "Last")))
      (should (equal (plist-get (pop items) :key) "C-x z"))
      (should (equal (plist-get (nth 0 items) :key) "C-x f"))
      (should (plist-get (nth 1 items) :checked))
      (should-not (lispm-ui-menu--enabled-p (nth 4 items)))
      (should (equal (mapcar (lambda (item) (plist-get item :label))
                             (lispm-ui-menu--submenu (nth 3 items)))
                     '("Inner"))))))

(defun lispm-desktop-test--choose (label)
  "Return a stand-in for `lispm-ui-menu-choose' that picks the item LABEL.
It follows submenus, as a click through a hierarchical menu does."
  (lambda (items &rest _)
    (named-let pick ((items items))
      (seq-some (lambda (item)
                  (when (consp item)
                    (cond ((equal (plist-get item :label) label) item)
                          ((plist-get item :submenu) (pick (lispm-ui-menu--submenu item))))))
                items))))

(ert-deftest lispm-desktop-test-x-popup-menu-keymap ()
  "A keymap popped up by `x-popup-menu' answers with the chosen key path,
as the project tree's right-click menu looks its command up by it."
  (let ((map (make-sparse-keymap "Tree"))
        (sub (make-sparse-keymap "New")))
    (define-key sub [file] '(menu-item "File" find-file))
    (define-key map [new] `(menu-item "New" ,sub))
    (define-key map [rename] '(menu-item "Rename" rename-file))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
              ((symbol-function 'lispm-desktop-popup--x-position) (lambda (_) '(10 . 20)))
              ((symbol-function 'lispm-ui-menu-choose) (lispm-desktop-test--choose "File")))
      (let ((choice (lispm-desktop-popup--x-popup-menu #'ignore t map)))
        (should (equal choice '(new file)))
        (should (eq (lookup-key map (apply #'vector choice)) 'find-file))))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
              ((symbol-function 'lispm-desktop-popup--x-position) (lambda (_) '(10 . 20)))
              ((symbol-function 'lispm-ui-menu-choose) #'ignore))
      (should-not (lispm-desktop-popup--x-popup-menu #'ignore t map)))))

(ert-deftest lispm-desktop-test-x-popup-menu-panes ()
  "A menu of panes answers with the chosen item's value; lone strings
cannot be chosen, and panes are parted by separators."
  (let ((menu '("Spelling" ("" ("teh" . teh) "Suggestions") ("Actions" ("Save" . save) "--"))))
    (should (equal (mapcar (lambda (item) (if (consp item) (plist-get item :label) item))
                           (lispm-desktop-popup--pane-items menu))
                   '("teh" "Suggestions" separator "Actions" "Save" separator)))
    (should-not (lispm-ui-menu--enabled-p (nth 1 (lispm-desktop-popup--pane-items menu))))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
              ((symbol-function 'lispm-desktop-popup--x-position) (lambda (_) '(10 . 20)))
              ((symbol-function 'lispm-ui-menu-choose) (lispm-desktop-test--choose "Save")))
      (should (eq (lispm-desktop-popup--x-popup-menu #'ignore t menu) 'save)))))

(ert-deftest lispm-desktop-test-x-popup-menu-passes-through ()
  "Without a position, or a display to draw on, the original menu runs."
  (let ((map (make-sparse-keymap "Tree")))
    (define-key map [rename] '(menu-item "Rename" rename-file))
    (should (eq (lispm-desktop-popup--x-popup-menu (lambda (&rest _) 'native) nil map) 'native))
    (should (eq (lispm-desktop-popup--x-popup-menu (lambda (&rest _) 'native) t map) 'native))))

(ert-deftest lispm-desktop-test-right-click-defers-to-local-command ()
  "A buffer with a right-click command of its own keeps it."
  (with-temp-buffer
    (should-not (lispm-desktop-popup--local-right-click-p nil))
    (let ((map (make-sparse-keymap)))
      (keymap-set map "<mouse-3>" #'rename-file)
      (use-local-map map)
      (should (lispm-desktop-popup--local-right-click-p nil)))))

(provide 'lispm-desktop-test-scrolling-and-watch)
;;; lispm-desktop-test-scrolling-and-watch.el ends here
