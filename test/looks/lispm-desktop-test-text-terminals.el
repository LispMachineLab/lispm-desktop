;;; lispm-desktop-test-text-terminals.el --- Text terminals tests  -*- lexical-binding: t; -*-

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

;;;; Text terminals

(defmacro lispm-desktop-test--on-tty (&rest body)
  "Run BODY as on a text terminal, in Platinum's palette."
  (declare (indent 0))
  `(let ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette)))
     (cl-letf (((symbol-function 'lispm-desktop-tty-p) (lambda (&optional _) t))
               ((symbol-function 'lispm-ui-tty-p) (lambda (&optional _) t)))
       ,@body)))

(ert-deftest lispm-desktop-test-tty-not-in-batch ()
  "Batch Emacs has no display and draws as a graphical one does, so its
tests see the chrome they test: it is no text terminal."
  (should-not (lispm-desktop-tty-p)))

(ert-deftest lispm-desktop-test-tty-pixels-are-cells ()
  "On a text terminal a length in pixels is the cells an 8-pixel font
takes, and what aligns to a window's right edge stops two cells short
of it, clear of the column kept for a long line's sign."
  (should (= (lispm-desktop-px 24) 24))
  (should (eq (lispm-desktop-align-right) 'right))
  (should (equal (lispm-desktop-align-right 10) '(- right (10))))
  (lispm-desktop-test--on-tty
    (should (equal (mapcar #'lispm-desktop-px '(2 4 6 8 12 16 24)) '(0 1 1 1 2 2 3)))
    (should (equal (lispm-desktop-align-right) '(- right (2))))
    (should (equal (lispm-desktop-align-right 10) '(- right (12))))))

(ert-deftest lispm-desktop-test-tty-title-bar ()
  "A text terminal's title bar is a line as wide as the window: active, its
close box, the title centred between double rules, its zoom and collapse
boxes, each box pressable; inactive, a single rule round the title.  A
modified document marks its close box; a long title is cut, never the
boxes."
  (lispm-desktop-test--on-tty
    (let ((active (lispm-desktop-platinum-text-title-bar 40 t nil "notes.org" nil '(on on on)))
          (inactive (lispm-desktop-platinum-text-title-bar 40 nil nil "notes.org" nil '(on on on))))
      (should (= (string-width active) 40))
      (should (= (string-width inactive) 40))
      (should (string-match-p "\\`═\\[■\\]═+ notes\\.org ═+\\[↕\\]\\[─\\]═\\'" active))
      (should (string-match-p "\\`─+ notes\\.org ─+\\'" inactive))
      (should (= (string-search " notes.org " active) (/ (- 40 11) 2)))
      (should (eq (get-text-property (string-search "■" active) 'lispm-desktop-platinum-target active)
                  'close))
      (should (eq (get-text-property (string-search "↕" active) 'lispm-desktop-platinum-target active)
                  'zoom)))
    (should (string-match-p "\\[•\\]" (lispm-desktop-platinum-text-title-bar 40 t nil "notes.org" t
                                                                             '(on on on))))
    (let ((bar (lispm-desktop-platinum-text-title-bar 24 t nil (make-string 50 ?x) nil '(on on on))))
      (should (= (string-width bar) 24))
      (should (string-match-p "x…" bar))
      (should (string-match-p "\\[■\\]" bar))
      (should (string-match-p "\\[↕\\]\\[─\\]" bar)))))

(ert-deftest lispm-desktop-test-tty-editor-controls ()
  "Terminal child frames keep the editor's zoom box and floating menu
available; a floating editor also keeps its collapse box."
  (lispm-desktop-test--on-tty
    (let ((supports-children t)
          (floating nil)
          (feature-p (symbol-function 'featurep))
          (buffer (generate-new-buffer " lispm-test-tty-editor")))
      (unwind-protect
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &optional subfeature)
                       (if (eq feature 'tty-child-frames) supports-children
                         (funcall feature-p feature subfeature))))
                    ((symbol-function 'lispm-desktop-editor-frame) #'selected-frame)
                    ((symbol-function 'lispm-desktop-editor-floating-p) (lambda () floating))
                    ((symbol-function 'lispm-desktop-sidebar-current-view) #'ignore)
                    ((symbol-function 'lispm-desktop-editor--title) (lambda () "Emacs"))
                    ((symbol-function 'lispm-desktop-editor--in-editor) #'funcall))
            (let ((lispm-desktop-editor-strip-buffer-name (buffer-name buffer)))
              (lispm-desktop-editor--render-strip)
              (with-current-buffer buffer
                (should (plist-get lispm-desktop-platinum-box-functions :zoom))
                (should-not (plist-get lispm-desktop-platinum-box-functions :collapse)))
              (should (plist-get (car (last (lispm-desktop-editor--view-items))) :enabled))
              (setq floating t)
              (lispm-desktop-editor--render-strip)
              (with-current-buffer buffer
                (should (plist-get lispm-desktop-platinum-box-functions :collapse)))
              (setq floating nil supports-children nil)
              (lispm-desktop-editor--render-strip)
              (with-current-buffer buffer
                (should-not (plist-get lispm-desktop-platinum-box-functions :zoom)))
              (should-not (plist-get (car (last (lispm-desktop-editor--view-items))) :enabled))))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-tty-editor-float-capability ()
  "Windowing reaches frame setup on capable terminals, not on older ones."
  (lispm-desktop-test--on-tty
    (let ((supports-children t)
          (feature-p (symbol-function 'featurep))
          reached)
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature &optional subfeature)
                   (if (eq feature 'tty-child-frames) supports-children
                     (funcall feature-p feature subfeature))))
                ((symbol-function 'lispm-desktop-editor-floating-p) #'ignore)
                ((symbol-function 'lispm-desktop-apps-screen) #'selected-frame)
                ((symbol-function 'lispm-desktop-editor--take-off-chrome)
                 (lambda (_frame) (setq reached t) (throw 'frame-setup t))))
        (catch 'frame-setup (lispm-desktop-editor-float))
        (should reached)
        (setq supports-children nil reached nil)
        (catch 'frame-setup (lispm-desktop-editor-float))
        (should-not reached)))))

(ert-deftest lispm-desktop-test-editor-tab-release ()
  "A tab owns the press until release, including movement within its label."
  (save-window-excursion
    (delete-other-windows)
    (let ((buffer (generate-new-buffer " lispm-test-editor-tabs"))
          (window (selected-window))
          selected release)
      (unwind-protect
          (progn
            (set-window-buffer window buffer)
            (with-current-buffer buffer
              (insert (propertize "Agents" 'lispm-desktop-editor-view 'agents)
                      " " (propertize "Shells" 'lispm-desktop-editor-view 'shells)))
            (cl-labels ((position (point) (list window point '(0 . 0) 0)))
              (cl-letf (((symbol-function 'lispm-ui-modal-read-event) (lambda () release))
                        ((symbol-function 'lispm-desktop-sidebar-select)
                         (lambda (view) (setq selected view))))
                (should (eq (lookup-key lispm-desktop-editor-tab-map [down-mouse-1])
                            #'lispm-desktop-editor-tab-press))
                (dolist (type '(mouse-1 drag-mouse-1))
                  (setq selected nil
                        release (if (eq type 'drag-mouse-1)
                                    (list type (position 1) (position 3))
                                  (list type (position 3))))
                  (lispm-desktop-editor-tab-press (list 'down-mouse-1 (position 1)))
                  (should (eq selected 'agents)))
                ;; Neither a different tab nor the gap activates the pressed tab.
                (dolist (point '(7 8))
                  (setq selected nil release (list 'mouse-1 (position point)))
                  (lispm-desktop-editor-tab-press (list 'down-mouse-1 (position 1)))
                  (should-not selected))
                (setq release ?\C-g selected nil)
                (lispm-desktop-editor-tab-press (list 'down-mouse-1 (position 1)))
                (should-not selected))))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-tty-border-follows-palette ()
  "The terminal's pane border takes the look's outline and chrome, rather
than an unrelated theme's possibly invisible vertical-border face."
  (lispm-desktop-test--on-tty
    (let (border)
      (cl-letf (((symbol-function 'set-face-attribute)
                 (lambda (face _frame &rest attributes)
                   (when (eq face 'vertical-border) (setq border attributes))))
                ((symbol-function 'lispm-desktop-platinum-apply-look-faces) #'ignore))
        (lispm-desktop-platinum-apply-faces)
        (should (equal (plist-get border :foreground) (lispm-ui-color :outline)))
        (should (equal (plist-get border :background) (lispm-ui-color :chrome)))))))

(ert-deftest lispm-desktop-test-tty-menu-bar ()
  "On a text terminal a menu bar title is its label between blanks, in the
menu titles' face, highlighted while its menu is open; the bar's stretch
between its ends is blanks."
  (lispm-desktop-test--on-tty
    (pcase-let ((`(,key menu-item ,title ,command . ,_)
                 (lispm-desktop-platinum--menu-title 'file "File" #'ignore "File" t)))
      (should (eq key 'file))
      (should (eq command #'ignore))
      (should (equal (substring-no-properties title) " File "))
      (should (memq 'lispm-desktop-platinum-menu-title-active
                    (ensure-list (get-text-property 1 'face title)))))
    (should (equal (substring-no-properties (nth 2 (lispm-desktop-platinum--menu-filler 5))) "     "))
    (should (equal (lispm-desktop-platinum--lambda) "λ"))))

(ert-deftest lispm-desktop-test-tty-tabs ()
  "On a text terminal a row of tabs is text as wide as asked, the tab in
front highlighted, and cuts its labels where they would not fit."
  (lispm-desktop-test--on-tty
    (let ((row (lispm-desktop-platinum-tabs '(("Files" nil) ("Agents" t) ("Shells" nil)) 40)))
      (should (= (string-width row) 40))
      (should (string-prefix-p "─ Files ─ Agents ─ Shells ─" (substring-no-properties row)))
      (should (memq 'lispm-desktop-platinum-menu-title-active
                    (ensure-list (get-text-property (string-search "Agents" row) 'face row)))))
    (let ((row (lispm-desktop-platinum-tabs '(("Files" nil) ("Agents" t) ("Shells" nil)) 22)))
      (should (= (string-width row) 22))
      (should (string-match-p "…" row)))))

(ert-deftest lispm-desktop-test-tty-desktop ()
  "Where images cannot be shown the desktop is text: its icons drawn in
cells, each over its name, down the right edge from under the menu bar
and on in a second column, the Trash in the bottom corner, the one
selected darkened and its name inverted; clicks find them by the text."
  (skip-unless (fboundp 'libxml-parse-xml-region))
  (lispm-desktop-test--on-tty
    (cl-letf (((symbol-function 'lispm-browser-available-p) #'ignore))
      (with-temp-buffer
        (setq lispm-desktop--selected 'editor)
        (let ((lines (split-string (lispm-desktop--text-desktop 100 50) "\n")))
          (should (= (length lines) 50))
          (should (seq-every-p (lambda (line) (= (string-width line) 99)) lines))
          ;; 16-pixel icons, 4 lines each, their names under them.
          (should (> (string-search "Home" (nth 5 lines)) 70))
          (should (eq (get-text-property (string-search "Home" (nth 5 lines)) 'lispm-desktop-item (nth 5 lines))
                      'home))
          (let ((cell (string-match-p "[▀▄▌▐▂▆▘▝▖▗▚▞▙▛▜▟]" (nth 2 lines))))
            (should cell)
            (should (memq (get-text-property cell 'lispm-desktop-item (nth 2 lines)) '(home store))))
          (should (eq (get-text-property (string-search "Emacs" (nth 11 lines)) 'face (nth 11 lines))
                      'lispm-desktop-label-selected))
          (should (string-match-p "Trash" (nth 48 lines)))
          ;; A second column holds the rest.
          (should (seq-some (lambda (line) (string-match-p "Control Panels" line)) lines)))
        ;; Icons claimed as images leave their cells blank, and are told
        ;; where they go.
        (let* ((icons nil)
               (lines (split-string (lispm-desktop--text-desktop 100 50 (lambda (&rest icon) (push icon icons) t))
                                    "\n"))
               (home (seq-find (lambda (icon) (eq (car icon) 'home)) icons)))
          (should (= (length icons) (length (lispm-desktop--items))))
          (should (equal (nthcdr 3 home) (list 1 (nth 4 home) 8 4)))
          (should (equal (substring-no-properties (nth 2 lines) (nth 4 home) (+ (nth 4 home) 8)) "        "))
          (should-not (get-text-property (nth 4 home) 'face (nth 2 lines)))
          (should (eq (get-text-property (nth 4 home) 'lispm-desktop-item (nth 2 lines)) 'home))
          (should (> (string-search "Home" (nth 5 lines)) 70)))
        ;; Where the icons no longer fit, they are characters.
        (let ((lines (split-string (lispm-desktop--text-desktop 40 12) "\n")))
          (should (= (length lines) 12))
          (should (seq-every-p (lambda (line) (= (string-width line) 39)) lines))
          (should-not (seq-some (lambda (line) (string-match-p "[▀▄▌▐▂▆▘▝▖▗▚▞▙▛▜▟]" line)) lines))
          (should (seq-some (lambda (line) (string-match-p "Home" line)) lines)))))))

(ert-deftest lispm-desktop-test-tty-images-subtract ()
  "An image's cells less a frame in front of them are the rectangles left:
none where the frame covers them all, the cells themselves where it
misses them, up to four round a hole."
  (should (equal (lispm-desktop-tty-images--subtract '(0 0 4 8) '(5 0 6 8)) '((0 0 4 8))))
  (should-not (lispm-desktop-tty-images--subtract '(1 1 3 3) '(0 0 4 8)))
  (should (equal (lispm-desktop-tty-images--subtract '(0 0 4 8) '(2 4 10 20))
                 '((0 0 2 8) (2 0 4 4))))
  (should (equal (lispm-desktop-tty-images--subtract '(0 0 4 8) '(1 2 3 6))
                 '((0 0 1 8) (1 0 3 2) (1 6 3 8) (3 0 4 8)))))

(ert-deftest lispm-desktop-test-tty-images-marked ()
  "An icon to show as an image is blank lines, the first marking it, found
after drawing where it went in its window's text; none where the
terminal shows no images."
  (should-not (lispm-desktop-tty-images-blank 'key "folder" nil 3 2))
  (let ((shown nil))
    (cl-letf (((symbol-function 'lispm-desktop-tty-images-p) (lambda () t))
              ((symbol-function 'lispm-desktop-tty-images--file) (lambda (&rest _) '("f.png" 16 16)))
              ((symbol-function 'lispm-desktop-tty-images-show)
               (lambda (window icons) (setq shown (list window icons)))))
      (let ((blank (lispm-desktop-tty-images-blank 'key "folder" t 3 2)))
        (should (equal blank '("   " "   ")))
        (with-temp-buffer
          (insert "first line\n  ab" (car blank) "cd\n    " (cadr blank) "\n")
          (let ((buffer (window-buffer (selected-window))))
            (unwind-protect
                (progn
                  (set-window-buffer (selected-window) (current-buffer))
                  (lispm-desktop-tty-images-show-marked (selected-window)))
              (set-window-buffer (selected-window) buffer))))
        (should (eq (car shown) (selected-window)))
        (should (equal (cadr shown) '((key "folder" t 1 4 3 2))))))))

(ert-deftest lispm-desktop-test-tty-window-geometry ()
  "On a text terminal a floating window opens in cells: its pixel size a
cell for 8 pixels across and 16 down, or most of the screen without one,
under the menu bar, on the screen."
  (lispm-desktop-test--on-tty
    (cl-letf (((symbol-function 'frame-width) (lambda (&optional _) 200))
              ((symbol-function 'frame-height) (lambda (&optional _) 50))
              ((symbol-function 'frame-parameter)
               (lambda (_ parameter) (and (eq parameter 'tab-bar-lines) 1))))
      (let ((lispm-desktop-app-window--frames nil))
        (should (equal (lispm-desktop-app-window--tty-geometry nil '(640 . 440)) '(2 2 80 28)))
        (pcase-let ((`(,left ,top ,width ,height) (lispm-desktop-app-window--tty-geometry nil nil)))
          (should (= width 140))
          (should (<= (+ top height) 50))
          (should (>= left 0))))
      (should (= (lispm-desktop-sidebar-columns) 40)))
    (cl-letf (((symbol-function 'frame-width) (lambda (&optional _) 80)))
      (should (= (lispm-desktop-sidebar-columns) 26)))))

(ert-deftest lispm-desktop-test-tty-moved-frame-redrawn ()
  "On a text terminal a child frame drawn elsewhere than before has the
windows of its root, the minibuffer's too, redisplayed once, so no copy
of it stays where it was; one moved inside a child frame has its root's.
A child frame shown, hidden or left in place, or one on a graphical
display, has none redisplayed."
  (let ((lispm-desktop--tty-child-places (make-hash-table :test #'eq))
        (parents '((finder . root) (menu . finder) (picture . gui)))
        (places (list (cons 'finder '(4 . 3)) (cons 'menu '(1 . 1)) (cons 'picture '(0 . 0))))
        (hidden nil)
        (updated nil))
    (cl-letf (((symbol-function 'frame-list) (lambda () '(root finder menu gui picture)))
              ((symbol-function 'frame-parent) (lambda (&optional frame) (alist-get frame parents)))
              ((symbol-function 'lispm-desktop-tty-p)
               (lambda (&optional frame) (not (memq frame '(gui picture)))))
              ((symbol-function 'frame-visible-p) (lambda (frame) (not (memq frame hidden))))
              ((symbol-function 'frame-position) (lambda (&optional frame) (alist-get frame places)))
              ((symbol-function 'window-list)
               (lambda (&optional frame _minibuffer _window) (list (list frame 'desktop) (list frame 'minibuffer))))
              ((symbol-function 'force-window-update) (lambda (&optional window) (push window updated))))
      (cl-flet ((redisplayed ()
                  (setq updated nil)
                  (lispm-desktop--tty-redraw-moved-frames t)
                  (reverse updated)))
        ;; Seen the first time, a frame was drawn nowhere else.
        (should-not (redisplayed))
        (setf (alist-get 'finder places) '(40 . 12))
        (should (equal (redisplayed) '((root desktop) (root minibuffer))))
        (should-not (redisplayed))
        (setf (alist-get 'finder places) '(41 . 12)
              (alist-get 'menu places) '(2 . 1))
        (should (equal (redisplayed) '((root desktop) (root minibuffer))))
        ;; Hidden, moved and shown again: Emacs draws it there itself.
        (push 'finder hidden)
        (should-not (redisplayed))
        (setf (alist-get 'finder places) '(60 . 20))
        (should-not (redisplayed))
        (setq hidden nil)
        (should-not (redisplayed))
        (setf (alist-get 'picture places) '(9 . 9))
        (should-not (redisplayed))))))

(ert-deftest lispm-desktop-test-tty-redraw-only-with-terminals ()
  "Moved child frames are looked for at each redisplay only while a frame
is on a text terminal: not for a graphical frame made, and no more once
the last text terminal frame is deleted."
  (let ((pre-redisplay-function #'ignore)
        (advised (lambda () (advice-function-member-p #'lispm-desktop--tty-redraw-moved-frames
                                                      pre-redisplay-function))))
    (cl-letf (((symbol-function 'lispm-desktop-tty-p) (lambda (&optional frame) (eq frame 'tty)))
              ((symbol-function 'frame-list) (lambda () '(gui tty))))
      (lispm-desktop--tty-frame-made 'gui)
      (should-not (funcall advised))
      (lispm-desktop--tty-frame-made 'tty)
      (should (funcall advised))
      (lispm-desktop--tty-frame-gone 'gui)
      (should (funcall advised))
      (lispm-desktop--tty-frame-gone 'tty)
      (should-not (funcall advised)))))

(ert-deftest lispm-desktop-test-frames-sync-one-frame ()
  "A window hook passing a frame brings only that floating window's frame
up to date, or that of the window whose frame it draws; a theme enabled,
or a frame deleted, brings every one up to date."
  (let ((updated nil)
        (parameters '((a (lispm-desktop-window . t))
                      (b (lispm-desktop-window . t))
                      (b-frame (lispm-desktop-platinum-frames . b))
                      (popup))))
    (cl-letf (((symbol-function 'frame-list) (lambda () (mapcar #'car parameters)))
              ((symbol-function 'framep) (lambda (object) (and (assq object parameters) t)))
              ((symbol-function 'frame-live-p) (lambda (object) (and (assq object parameters) t)))
              ((symbol-function 'frame-parameter)
               (lambda (frame parameter) (alist-get parameter (alist-get frame parameters))))
              ((symbol-function 'lispm-desktop-platinum-frame-update) (lambda (frame) (push frame updated))))
      (lispm-desktop-platinum-frames-sync 'a)
      (should (equal updated '(a)))
      (setq updated nil)
      (lispm-desktop-platinum-frames-sync 'b-frame)
      (should (equal updated '(b)))
      (setq updated nil)
      (lispm-desktop-platinum-frames-sync 'popup)
      (should-not updated)
      (lispm-desktop-platinum-frames-sync 'platinum)
      (should (equal (reverse updated) '(a b))))))

(ert-deftest lispm-desktop-test-menu-bar-redrawn-alone ()
  "A menu dropped from the menu bar redraws the menu bar, through the buffer
of each screen's selected window, not every window's title bar."
  (let ((marked nil)
        (screen-buffer (generate-new-buffer " lispm-desktop-test-screen")))
    (unwind-protect
        (cl-letf (((symbol-function 'frame-list) (lambda () '(screen child)))
                  ((symbol-function 'frame-parent) (lambda (&optional frame) (and (eq frame 'child) 'screen)))
                  ((symbol-function 'frame-selected-window) (lambda (&optional _) 'window))
                  ((symbol-function 'window-buffer) (lambda (&optional _) screen-buffer))
                  ((symbol-function 'redisplay) #'ignore)
                  ((symbol-function 'force-mode-line-update)
                   (lambda (&optional all) (push (list (current-buffer) all) marked))))
          (lispm-desktop-platinum-with-open-menu 'lispm-desktop-test-menu
            (should (eq lispm-desktop-platinum--open-menu 'lispm-desktop-test-menu)))
          (should (equal marked (list (list screen-buffer nil) (list screen-buffer nil)))))
      (kill-buffer screen-buffer))))

(ert-deftest lispm-desktop-test-tty-meta-brackets ()
  "Meta-[ and Meta-] are bound but on a text terminal, which sends them as
ESC [ and ESC ], the start of its arrows and mouse reports."
  (let ((map (make-sparse-keymap)))
    (keymap-set map "M-[" (lispm-desktop-graphic-binding #'ignore))
    (with-temp-buffer
      (use-local-map map)
      (should (eq (key-binding (kbd "M-[")) 'ignore))
      (lispm-desktop-test--on-tty
        (should-not (key-binding (kbd "M-[")))))))

(ert-deftest lispm-desktop-test-tty-pointer ()
  "A text terminal reports the mouse in cells of the frame it is over;
carried out through each child frame's place in its parent, it is a
cell of the root frame.  Before the terminal reported it, it is nowhere."
  (lispm-desktop-test--with-frames lispm-desktop-test--window-frames
      (let ((place '(window 5 . 1)))
        (cl-letf (((symbol-function 'mouse-position) (lambda () place)))
          (should (equal (lispm-desktop-platinum-tty-pointer) '(105 . 51)))
          (setq place '(screen 7 . 3))
          (should (equal (lispm-desktop-platinum-tty-pointer) '(7 . 3)))
          (setq place '(screen nil))
          (should-not (lispm-desktop-platinum-tty-pointer))))))

(defconst lispm-desktop-test--tty-window-frames
  '((screen (position 0 . 0) (size 160 . 45) (visibility . t))
    (window (lispm-desktop-window . t) (parent-frame . screen)
            (position 2 . 2) (size 112 . 32) (visibility . t)))
  "A floating window over a text terminal's screen, in cells and not
framed, for `lispm-desktop-test--with-frames'.")

(defmacro lispm-desktop-test--with-tty-drag (script &rest body)
  "Run BODY as on a text terminal, with the window of
`lispm-desktop-test--tty-window-frames' and a mouse following SCRIPT, a
list of ((COLUMN . LINE) . EVENT): each read puts the mouse at COLUMN,
LINE of the screen and gives EVENT, nil for a read that waited in vain.
In BODY, `ran' counts the runs of `lispm-desktop-platinum-frame-moved-functions',
`sizes' holds the sizes given the window, `focused' the frames given the
keyboard, the latest first, and `limits' the time limits reads had."
  (declare (indent 1))
  `(lispm-desktop-test--on-tty
     (lispm-desktop-test--with-frames lispm-desktop-test--tty-window-frames
         (let* ((script ,script)
                (pointer (car (car script)))
                (ran 0)
                (sizes nil)
                (focused nil)
                (limits nil)
                (unread-command-events nil)
                (lispm-desktop-platinum-frame-moved-functions (list (lambda (_) (setq ran (1+ ran))))))
           (cl-letf (((symbol-function 'mouse-position) (lambda () (cons 'screen pointer)))
                     ((symbol-function 'read-event)
                      (lambda (&optional _prompt _input-method limit)
                        (push limit limits)
                        (pcase-let ((`(,place . ,event) (pop script)))
                          (setq pointer place)
                          event)))
                     ((symbol-function 'select-frame-set-input-focus)
                      (lambda (frame &rest _) (push frame focused)))
                     ((symbol-function 'set-frame-size)
                      (lambda (frame width height &optional _)
                        (push (list frame width height) sizes)
                        (frame-put frame 'size (cons width height)))))
             ,@body)))))

(ert-deftest lispm-desktop-test-tty-drag-moves-the-window ()
  "On a text terminal a window dragged by its title bar comes in front with
the keyboard and follows the mouse cell by cell; the mouse is looked at
as each move comes, where the terminal reported it, not between reports
or at the release, and no read is cut short, which would lose half a
sequence.  Given up, the window goes back; let go where it was pressed,
the press is a click, handed on."
  (lispm-desktop-test--with-tty-drag (list (cons '(40 . 2) nil)
                                           (cons '(43 . 3) '(mouse-movement (nil)))
                                           (cons '(70 . 9) '(switch-frame screen))
                                           (cons '(46 . 5) '(mouse-movement (nil)))
                                           (cons '(90 . 9) '(drag-mouse-1 (nil) (nil))))
    (should (lispm-desktop-platinum-drag-outline 'window 'move))
    (should (equal moves '((window 8 5) (window 5 3))))
    (should (equal (car (last raised)) 'window))
    (should (equal (car (last focused)) 'window))
    (should (= ran 1))
    (should (= (length limits) 5))
    (should-not (delq nil limits)))
  (dolist (stop '(27 escape ?\C-g))
    (lispm-desktop-test--with-tty-drag (list (cons '(40 . 2) nil)
                                             (cons '(45 . 4) '(mouse-movement (nil)))
                                             (cons '(45 . 4) stop))
      (should-not (lispm-desktop-platinum-drag-outline 'window 'move))
      (should (equal moves '((window 2 2) (window 7 4))))
      (should (= ran 0))))
  (lispm-desktop-test--with-tty-drag (list (cons '(40 . 2) nil) (cons '(40 . 2) '(mouse-1 (nil))))
    (should-not (lispm-desktop-platinum-drag-outline 'window 'move))
    (should-not moves)
    (should (= ran 0))
    (should (equal unread-command-events '((mouse-1 (nil)))))))

(ert-deftest lispm-desktop-test-tty-drag-grows-the-window ()
  "On a text terminal a window grown from its grow box takes each size as
the mouse goes, no smaller than its least in cells: a cell for 8 pixels
across and 16 down."
  (lispm-desktop-test--with-tty-drag (list (cons '(113 . 33) nil)
                                           (cons '(103 . 30) '(mouse-movement (nil)))
                                           (cons '(0 . 0) '(mouse-movement (nil)))
                                           (cons '(0 . 0) '(drag-mouse-1 (nil) (nil))))
    (should (lispm-desktop-platinum-drag-outline 'window 'grow))
    (should (equal sizes '((window 25 6) (window 102 29))))
    (should-not moves)
    (should (= ran 1)))
  (lispm-desktop-test--with-tty-drag (list (cons '(113 . 33) nil)
                                           (cons '(120 . 40) '(mouse-movement (nil)))
                                           (cons '(120 . 40) 'escape))
    (should-not (lispm-desktop-platinum-drag-outline 'window 'grow))
    (should (equal sizes '((window 112 32) (window 119 39))))
    (should (= ran 0))))

(ert-deftest lispm-desktop-test-store-cuts-to-characters ()
  "Cutting a word to a width no character fits, as on a narrow window,
ends at single characters."
  (should (equal (lispm-desktop-store--pieces "abc" -5 'default) '("a" "b" "c"))))

(provide 'lispm-desktop-test-text-terminals)
;;; lispm-desktop-test-text-terminals.el ends here
