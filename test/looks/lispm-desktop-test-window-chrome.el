;;; lispm-desktop-test-window-chrome.el --- Window chrome tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-platinum-measures-the-displayed-placards-once ()
  "Share one rendering within a draw and refresh it on the next draw."
  (let* ((original '("outer"))
         (mode-line-format original)
         (gap (propertize " " 'display '(space :align-to (100))))
         (calls 0)
         right)
    (cl-letf (((symbol-function 'lispm-desktop-platinum-mode-line-right)
               (lambda () (cl-incf calls) right))
              ;; Batch Emacs has no displayed mode line to measure.
              ((symbol-function 'format-mode-line)
               (lambda (marker)
                 (should (eq marker 'mode-line-format-right-align))
                 (should (eq (cadr (memq marker mode-line-format)) right))
                 gap)))
      (dolist (text '("100%%" "changed"))
        (setq right (propertize text 'keymap lispm-desktop-platinum--grow-map))
        (let ((line (lispm-desktop-platinum--aligned-right)))
          (should (eq (cadr line) gap))
          (should (eq (caddr line) right))
          (should (eq mode-line-format original))))
      (should (= calls 2)))))

(ert-deftest lispm-desktop-test-finder-first-frame-clears-left-icon-column ()
  "Keep a margin outside the frame when the desktop has room for it."
  (let ((room 1200)
        (lispm-desktop-buffer-name (generate-new-buffer-name " *Undrawn Desktop*")))
    (cl-letf (((symbol-function 'frame-inner-width) (lambda (_) room))
              ((symbol-function 'frame-inner-height) (lambda (_) 740))
              ((symbol-function 'lispm-desktop-app-window-menu-bar-height) (lambda (_) 0)))
      (dolist (lispm-desktop-look '(platinum genera))
        (should (equal (lispm-desktop-finder--default-geometry 'screen) '(40 30 660 444))))
      (dolist (lispm-desktop-look '(win3 os2))
        (setq room 1200)
        (pcase-let ((`(,x ,y ,w ,h) (lispm-desktop-finder--default-geometry 'screen)))
          (should (= (- x (car lispm-desktop-platinum-frame-inset)) 104))
          (should (equal (list y w h) '(30 660 444))))
        (setq room 240)
        (should (equal (lispm-desktop-finder--default-geometry 'screen) '(40 30 132 444)))))))

(ert-deftest lispm-desktop-test-finder-clears-wide-first-column-labels ()
  "Allow a translated name to extend beyond its cell without counting other columns."
  (with-temp-buffer
    (let ((lispm-desktop-buffer-name (buffer-name))
          (lispm-desktop-look 'win3))
      (setq-local lispm-desktop--hits '((home 20 12 84 70)
                                       (settings 2 90 138 148)
                                       (alias 165 12 259 70)))
      (cl-letf (((symbol-function 'frame-inner-width) (lambda (_) 1200))
                ((symbol-function 'frame-inner-height) (lambda (_) 740))
                ((symbol-function 'lispm-desktop-app-window-menu-bar-height) (lambda (_) 0)))
        (let ((x (car (lispm-desktop-finder--default-geometry 'screen))))
          (should (= (- x (car lispm-desktop-platinum-frame-inset)) 150)))))))

(ert-deftest lispm-desktop-test-win3-workspace-caption-is-distinct ()
  "Only the full-screen workspace yields its navy bar to the document."
  (let* ((lispm-desktop-look 'win3)
         (lispm-ui-current-palette (lispm-desktop-test--theme-palette 'win3))
         (window (selected-window))
         (floating nil)
         (images (make-hash-table :test #'equal)))
    (with-current-buffer (window-buffer window)
      (let ((lispm-desktop-platinum-active-function #'lispm-desktop-editor--active-p)
            (lispm-desktop-platinum-window-title "Test")
            (lispm-desktop-platinum-window-icon 'none))
        (cl-letf (((window-parameter window 'lispm-desktop-platinum-title-bar) nil)
                  ((symbol-function 'lispm-desktop-tty-p) #'ignore)
                  ((symbol-function 'mode-line-window-selected-p) #'always)
                  ((symbol-function 'lispm-desktop-apps-frontmost) (lambda () 'editor))
                  ((symbol-function 'lispm-desktop-editor-floating-p) (lambda () floating))
                  ((symbol-function 'lispm-desktop-platinum-window-controls) #'ignore)
                  ((symbol-function 'lispm-desktop-platinum-window-box-margins)
                   (lambda (_) '(0 . 0)))
                  ((symbol-function 'lispm-ui-look-image)
                   (lambda (key draw)
                     (or (gethash key images) (puthash key (funcall draw) images)))))
          (cl-flet ((colours ()
                      (let* ((bar (lispm-desktop-platinum--title-bar window))
                             (svg (get-text-property 0 'display bar)))
                        (list (lispm-desktop-test--pixel svg 2 2)
                              (dom-attr (car (dom-by-tag svg 'text)) 'fill)))))
            (should (equal (colours) '("#C0C0C0" "#000080")))
            (setq floating t)
            (should (equal (colours) '("#000080" "#FFFFFF")))
            (setq floating nil)
            (should (equal (colours) '("#C0C0C0" "#000080")))
            (let ((lispm-desktop-platinum-active-function nil))
              (should (equal (colours) '("#000080" "#FFFFFF"))))
            (should (= (hash-table-count images) 2))))))))

(ert-deftest lispm-desktop-test-custom-palettes-choose-their-own-accents ()
  "Inherit the original caption and column treatment on custom palettes."
  (pcase-dolist (`(,look ,accent ,overrides ,replacement)
                 '((win3 :workspace-title-text (:chrome "#000080" :text "#FFFFFF") "#FFFF00")
                   (platinum :sorted-column (:chrome "#202020" :light "#303030" :dim "#E6E6E6")
                             "#282828")))
    (let* ((lispm-desktop-platinum-colors (lispm-desktop-test--theme-palette look))
           (original (plist-get lispm-desktop-platinum-colors accent))
           (lispm-desktop--loading-theme 'night)
           (lispm-desktop-themes
            (list (list 'night :look look :emacs-theme look :colors overrides)))
           (custom (lispm-desktop-platinum-named-colors)))
      (should original)
      (should-not (plist-get custom accent))
      (should (equal (plist-get custom :chrome) (plist-get overrides :chrome)))
      (should (equal (plist-get lispm-desktop-platinum-colors accent) original))
      (lispm-desktop-define-theme 'night
        :look look :emacs-theme look :colors (append overrides (list accent replacement)))
      (should (equal (plist-get (lispm-desktop-platinum-named-colors) accent) replacement)))))

(ert-deftest lispm-desktop-test-platinum-list-and-comment-colours ()
  "Use distinct greys for headings, the sorted column and rows.
Reserve crimson for errors and reflect the comment ink in the preview."
  (let ((lispm-desktop-look 'platinum)
        (platinum (lispm-desktop-test--platinum-palette))
        (faces (make-hash-table)))
    (cl-letf (((symbol-function 'set-face-attribute)
               (lambda (face _frame &rest props) (puthash face (plist-get props :background) faces))))
      (dolist (lispm-ui-current-palette (list platinum (lispm-desktop-test--dracula-palette)))
        (lispm-desktop-platinum--apply-bar-and-list-faces
         (lispm-ui-color :text) (lispm-ui-color :chrome) (lispm-ui-color :header))
        (if (eq lispm-ui-current-palette platinum)
            (should (equal (mapcar (lambda (face) (upcase (gethash face faces)))
                                   '(lispm-desktop-platinum-row-group lispm-desktop-platinum-sorted
                                     lispm-desktop-platinum-list-body))
                           '("#DDDDDD" "#E6E6E6" "#EEEEEE")))
          (should (eq (gethash 'lispm-desktop-platinum-row-group faces) 'unspecified))
          (should (equal (gethash 'lispm-desktop-platinum-sorted faces)
                         (lispm-ui-grey lispm-ui-current-palette #xDD))))))
    (cl-flet ((ink (face)
                (let ((entry (seq-find (lambda (s) (eq (cadr s) face))
                                       (get 'platinum 'theme-settings))))
                  (plist-get (cdar (nth 3 entry)) :foreground))))
      (should (equal (ink 'font-lock-comment-face) "#945457"))
      (should (equal (ink 'font-lock-comment-delimiter-face) "#945457"))
      (should (equal (ink 'error) "#CE3131"))
      (should (equal (nth 3 (plist-get (lispm-desktop-theme-get :preview 'platinum) :code))
                     (ink 'font-lock-comment-face))))))

(ert-deftest lispm-desktop-test-look-titlebar-double-click-paradigms ()
  "Mac OS 9 (`platinum') rolls a window up on a title-bar double click,
whereas Windows 3.2 and OS/2 (`pc' family) maximize or restore it, and
unminimize a minimized window first."
  (save-window-excursion
    (delete-other-windows)
    (let ((other (split-window-below))
          (calls nil))
      (cl-letf (((symbol-function 'lispm-desktop-platinum-zoom-window)
                 (lambda (_) (push 'zoom calls)))
                ((symbol-function 'lispm-desktop-platinum-collapse-window)
                 (lambda (_) (push 'collapse calls))))
        (let ((lispm-desktop-look 'platinum))
          (lispm-desktop-platinum-shade-or-zoom other)
          (should (equal calls '(collapse))))
        (setq calls nil)
        (dolist (look '(win3 os2))
          (let ((lispm-desktop-look look))
            (lispm-desktop-platinum-shade-or-zoom other)
            (should (equal calls '(zoom)))
            (setq calls nil)
            (cl-letf (((symbol-function 'lispm-desktop-pc-window-minimized-p) #'always))
              (lispm-desktop-platinum-shade-or-zoom other)
              (should (equal calls '(collapse)))
              (setq calls nil))))))))

(ert-deftest lispm-desktop-test-pc-system-menu-and-double-click-close ()
  "On PC looks, the system menu box binds double-click to close the window,
closes the window on a second click while the system menu is open, tracks
Restore/Minimize/Maximize state, and draws a distinct restore button glyph."
  (let* ((lispm-desktop-look 'win3)
         (palette (lispm-desktop-test--theme-palette 'win3))
         (lispm-ui-current-palette palette))
    ;; 1. Double-click binding on the system menu box (`close' target).
    (let* ((bar (lispm-desktop-platinum-draw-title-bar 300 t nil "Notes" nil '(on on on)))
           (close-pos (seq-find (lambda (i)
                                  (eq (get-text-property i 'lispm-desktop-platinum-target bar) 'close))
                                (number-sequence 0 (1- (length bar)))))
           (kmap (get-text-property close-pos 'keymap bar)))
      (should close-pos)
      (should (commandp (keymap-lookup kmap "<tab-line> <double-mouse-1>"))))
    ;; 2. Restore glyph differs from Minimize and Maximize in both win3 and os2.
    (dolist (look '(win3 os2))
      (let* ((lispm-desktop-look look)
             (pal (lispm-desktop-test--theme-palette look))
             (min-svg (format "%S" (lispm-desktop-pc-draw-caption-button pal 'minimize)))
             (max-svg (format "%S" (lispm-desktop-pc-draw-caption-button pal 'maximize)))
             (res-svg (format "%S" (lispm-desktop-pc-draw-caption-button pal 'restore))))
        (should-not (equal min-svg max-svg))
        (should-not (equal max-svg res-svg))
        (should-not (equal min-svg res-svg))))
    ;; 3. System menu items reflect normal vs. zoomed vs. minimized states.
    (let ((window (selected-window))
          (seen-items nil)
          (closed nil))
      (cl-letf (((symbol-function 'lispm-desktop-platinum-window-controls)
                 (lambda (_) '(on on on)))
                ((symbol-function 'lispm-desktop-platinum-close-window)
                 (lambda (w) (setq closed w)))
                ((symbol-function 'lispm-ui-menu)
                 (lambda (items &rest _)
                   (setq seen-items items)
                   nil)))
        ;; Normal state: Restore disabled, Minimize & Maximize enabled.
        (let ((last-input-event ?\e))
          (lispm-desktop-pc-system-menu window)
          (should-not (plist-get (nth 0 seen-items) :enabled))
          (should (plist-get (nth 1 seen-items) :enabled))
          (should (plist-get (nth 2 seen-items) :enabled))
          (should-not closed))
        ;; Zoomed state: Restore enabled, Maximize disabled.
        (cl-letf (((symbol-function 'lispm-desktop-pc-window-zoomed-p) #'always))
          (let ((last-input-event ?\e))
            (lispm-desktop-pc-system-menu window)
            (should (plist-get (nth 0 seen-items) :enabled))
            (should-not (plist-get (nth 2 seen-items) :enabled))))
        (cl-letf (((symbol-function 'lispm-desktop-pc-window-minimized-p) #'always))
          (lispm-desktop-pc-system-menu window)
          (should (plist-get (nth 0 seen-items) :enabled))
          (should-not (plist-get (nth 1 seen-items) :enabled)))))))

(defmacro lispm-desktop-test--with-menu-events (&rest body)
  "Read actual modal events in BODY, replacing only the display plumbing."
  (declare (indent 0))
  `(let ((noninteractive nil))
     (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
               ((symbol-function 'display-graphic-p) #'always)
               ((symbol-function 'lispm-ui-menu--level)
                (lambda (items _x _y &optional _align)
                  (list :frame nil :items items :width 100 :highlight nil :x 0 :y 0)))
               ((symbol-function 'lispm-ui-menu--draw-level) #'ignore)
               ((symbol-function 'lispm-ui-popup-dispose) #'ignore)
               ((symbol-function 'redisplay) #'ignore))
       ,@body)))

(ert-deftest lispm-desktop-test-pc-system-menu-second-click ()
  "Consume both halves of the second click and close only the original box."
  (let* ((lispm-desktop-look 'win3)
         (lispm-ui-current-palette (lispm-desktop-test--theme-palette 'win3))
         (window (selected-window))
         (mark (propertize "box" 'lispm-desktop-platinum-target 'close))
         (pos (list window 'tab-line '(11 . 5) 100 (cons mark 0)))
         (late (list window 'tab-line '(11 . 5) 601 (cons mark 0)))
         (other (list window 'tab-line '(70 . 5) 125))
         (double-click-time 500)
         closed)
    (lispm-desktop-test--with-menu-events
      (cl-letf (((symbol-function 'lispm-desktop-platinum-window-controls)
                 (lambda (_) '(on on on)))
                ((symbol-function 'lispm-desktop-apps-application-items) #'ignore)
                ((symbol-function 'lispm-desktop-platinum-close-window)
                 (lambda (w) (push w closed))))
        (cl-flet ((click (opening down up)
                    (let ((last-input-event opening)
                          (unread-command-events
                           (list 'tab-line (list 'double-down-mouse-1 down 2)
                                 'tab-line (list 'double-mouse-1 up 2) 'escape)))
                      (lispm-desktop-pc-system-menu window)
                      (should (equal unread-command-events '(escape))))))
          (let ((opening (list 'mouse-1 pos)))
            (click opening pos pos)
            (should (equal closed (list window)))
            (click ?W pos pos)
            (click opening pos other)
            (click opening late late)
            (let ((double-click-time nil)) (click opening pos pos))
            (when (boundp 'lispm-ui-menu-outside-click-function)
              (click opening other pos))
            (should (equal closed (list window)))))))))

(ert-deftest lispm-desktop-test-window-menu-geometry-and-labels ()
  "C-c W localizes the Platinum commands and routes PC geometry to its frame."
  (let* ((lispm-desktop-language 'zh-Hans)
         (window (selected-window))
         (frame (window-frame window))
         (old (frame-parameter frame 'lispm-desktop-window))
         menu calls)
    (cl-letf (((symbol-function 'lispm-ui-menu)
               (lambda (items &rest _) (setq menu items)))
              ((symbol-function 'lispm-desktop-platinum-move-window-interactively)
               (lambda (target) (push (cons 'move target) calls)))
              ((symbol-function 'lispm-desktop-platinum-resize-window-interactively)
               (lambda (target) (push (cons 'resize target) calls))))
      (unwind-protect
          (progn
            (set-frame-parameter frame 'lispm-desktop-window nil)
            (let ((lispm-desktop-look 'platinum))
              (lispm-desktop-window-menu window)
              (should (equal (mapcar (lambda (item) (plist-get item :label))
                                     (delq 'separator (copy-sequence menu)))
                             '("关闭窗口" "缩放窗口" "折叠窗口" "移动窗口" "调整窗口大小" "下一个浮动窗口"))))
            (let ((lispm-desktop-look 'win3))
              (lispm-desktop-window-menu window)
              (should-not (plist-get (nth 3 menu) :enabled))
              (set-frame-parameter frame 'lispm-desktop-window t)
              (lispm-desktop-window-menu window)
              (dolist (item (seq-subseq menu 3 5))
                (should (plist-get item :enabled))
                (funcall (plist-get item :action)))
              (should (equal calls (list (cons 'resize frame) (cons 'move frame))))
              (cl-letf (((symbol-function 'lispm-desktop-pc-window-zoomed-p) #'always))
                (lispm-desktop-window-menu window)
                (should-not (plist-get (nth 3 menu) :enabled))
                (should-not (plist-get (nth 4 menu) :enabled)))))
        (set-frame-parameter frame 'lispm-desktop-window old)))))

(ert-deftest lispm-desktop-test-menu-bar-status-not-a-title ()
  "Clipped and fully hidden Application menus leave the status area alone."
  (let ((frame (selected-frame))
        (menus '(40 60 60))
        (width 200))
    (cl-letf (((symbol-function 'lispm-desktop-platinum--menu-item-width) #'identity)
              ((symbol-function 'lispm-desktop-platinum-menu-status) (lambda () '(30 50)))
              ((symbol-function 'frame-inner-width) (lambda (&optional _) width)))
      (cl-flet ((hit (x)
                  (lispm-desktop-platinum--menu-index-at
                   (list frame 'tab-bar (cons x 5) 100) frame menus)))
        (should (equal (mapcar #'hit '(0 39 40 99 100 142 175 179 180 199 200))
                       '(0 0 1 1 nil nil nil nil 2 2 nil)))
        (setq width 150)
        (should-not (hit 149))
        (setq width 300)
        (should (equal (mapcar #'hit '(100 179 239 240 299)) '(nil nil nil 2 2)))))))

(ert-deftest lispm-desktop-test-menu-bar-click-and-key-walk ()
  "One menu bar walk follows arrows or a complete title click, then restores once."
  (let* ((lispm-desktop-look 'platinum)
         (frame (selected-frame))
         (lambda-pos (list frame 'tab-bar '(4 . 5) 100))
         (file-pos (list (selected-window) 'tab-bar '(42 . 5) 110))
         (app-pos (list frame 'tab-bar '(295 . 5) 115))
         (opened nil)
         (closed 0)
         (lispm-desktop-platinum-menu-closed-hook (list (lambda () (cl-incf closed))))
         (items (lambda ()
                  (push lispm-desktop-platinum--open-menu opened)
                  '((:label "One" :action ignore))))
         (file (lispm-desktop-platinum--application-menu-command 'file items 36))
         (menus (list (list 'lispm-desktop-lambda 'menu-item "λ" #'lispm-desktop-platinum-lambda-menu)
                      (list 'file 'menu-item "File" file)
                      (list 'lispm-desktop-application 'menu-item "Apps" #'lispm-desktop-platinum-workspace-menu)))
         (lispm-desktop-platinum-applications-function items))
    (lispm-desktop-test--with-menu-events
      (cl-letf (((symbol-function 'lispm-desktop-platinum--menu-bar-titles) (lambda () menus))
                ((symbol-function 'lispm-desktop-platinum-lambda-items) items)
                ((symbol-function 'lispm-desktop-platinum-menu-status) #'ignore)
                ((symbol-function 'lispm-desktop-platinum--menu-item-width) (lambda (_) 36))
                ((symbol-function 'frame-inner-width) (lambda (&optional _) 300)))
        (cl-flet ((walk (start events)
                    (let ((last-input-event (list 'mouse-1 lambda-pos))
                          (unread-command-events (append events '(escape))))
                      (setq closed 0 opened nil)
                      (funcall start)
                      (should (= 1 closed))
                      (nreverse opened))))
          (should (equal (walk #'lispm-desktop-platinum-lambda-menu '(right left))
                         '(lispm-desktop-lambda file lispm-desktop-lambda)))
          (should (equal (walk file '(right)) '(file lispm-desktop-application)))
          (when (boundp 'lispm-ui-menu-outside-click-function)
            (should (equal (walk file (list (list 'down-mouse-1 app-pos)
                                            (list 'mouse-1 app-pos)))
                           '(file lispm-desktop-application)))
            (dolist (release (list file-pos lambda-pos))
              (should (equal (walk #'lispm-desktop-platinum-lambda-menu
                                   (list 'tab-bar (list 'down-mouse-1 file-pos)
                                         'tab-bar (list 'mouse-1 release)))
                             (if (eq release file-pos)
                                 '(lispm-desktop-lambda file)
                               '(lispm-desktop-lambda)))))))))))

(ert-deftest lispm-desktop-test-pc-minimize-parks-and-restores ()
  "Minimizing a floating window on `win3' shrinks it to
`lispm-desktop-pc-minimized-width' and parks it at the bottom-left while
remembering its original geometry; rolling it down restores its width and
position, whereas `platinum' rolls up in place."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (setq-local tab-line-format "Title" header-line-format nil mode-line-format nil)
      (let* ((frame (selected-frame))
             (window (selected-window))
             (title (window-tab-line-height window))
             (widths nil)
             (moves nil))
        (set-window-buffer window (current-buffer))
        (unwind-protect
            (cl-letf (((symbol-function 'set-frame-height) #'ignore)
                      ((symbol-function 'set-frame-width)
                       (lambda (_f w &optional _p pixelwise)
                         (should pixelwise)
                         (push w widths)))
                      ((symbol-function 'lispm-desktop-platinum-window-position)
                       (lambda (_) '(240 . 120)))
                      ((symbol-function 'frame-text-width) (lambda (_) 520))
                      ((symbol-function 'lispm-desktop-platinum-window-margins)
                       (lambda (_) '(6 1 7 7)))
                      ((symbol-function 'lispm-desktop-platinum-move-window)
                       (lambda (_f x y) (push (cons x y) moves)))
                      ((symbol-function 'lispm-desktop-platinum-frame-update) #'ignore)
                      ((symbol-function 'lispm-desktop-platinum-window-area-function)
                       (lambda (_) '(0 20 1024 740))))
              (set-frame-parameter frame 'lispm-desktop-window t)
              ;; Platinum rolls up in place without shrinking width or moving.
              (let ((lispm-desktop-look 'platinum))
                (lispm-desktop-platinum-roll-up frame title)
                (should-not widths)
                (should-not moves)
                (should-not (frame-parameter frame 'lispm-desktop-pc-minimized))
                (lispm-desktop-platinum-roll-down frame 300))
              ;; Windows 3.2 shrinks width, parks at bottom-left, and restores on roll-down.
              (let ((lispm-desktop-look 'win3)
                    (lispm-desktop-platinum-window-area-function (lambda (_) '(0 20 1024 740))))
                (lispm-desktop-platinum-roll-up frame title)
                (should (equal widths (list lispm-desktop-pc-minimized-width)))
                (should (equal (frame-parameter frame 'lispm-desktop-pc-minimized)
                               '(240 120 520)))
                (should (equal (lispm-desktop-apps--geometry frame)
                               (list 240 120 520 (lispm-desktop-platinum-rolled-up-height frame))))
                (should (= (caar moves) (+ 8 6)))
                (lispm-desktop-platinum-roll-down frame 300)
                (should-not (frame-parameter frame 'lispm-desktop-pc-minimized))
                (should (equal (car widths) 520))
                (should (equal (car moves) '(240 . 120)))))
          (set-frame-parameter frame 'lispm-desktop-window nil)
          (set-frame-parameter frame 'lispm-desktop-pc-minimized nil))))))

(ert-deftest lispm-desktop-test-look-desktop-icon-side-and-task-menu ()
  "Mac OS 9 places desktop icons down the right edge (`:right') and does
nothing on a bare background double click; Windows 3.2 and OS/2 place
icons down the left edge (`:left') in both graphical and TTY modes and
open the Task List menu on a bare background double click."
  (should (eq (let ((lispm-desktop-look 'platinum)) (lispm-desktop-icon-side)) :right))
  (should (eq (let ((lispm-desktop-look 'win3)) (lispm-desktop-icon-side)) :left))
  (should (eq (let ((lispm-desktop-look 'os2)) (lispm-desktop-icon-side)) :left))
  ;; Graphical column placement: right edge on Platinum, left edge on Windows 3.2.
  (let ((lispm-desktop-look 'platinum))
    (should (= (car (lispm-desktop--place-xy (lispm-desktop--column-place 0 nil) 800 600))
               (- 800 lispm-desktop-margin lispm-desktop-column)))
    (should (= (car (lispm-desktop--place-xy (lispm-desktop--column-place 0 t) 800 600))
               (- 800 lispm-desktop-margin lispm-desktop-column))))
  (let ((lispm-desktop-look 'win3))
    (should (= (car (lispm-desktop--place-xy (lispm-desktop--column-place 0 nil) 800 600))
               lispm-desktop-margin))
    (should (= (car (lispm-desktop--place-xy (lispm-desktop--column-place 0 t) 800 600))
               lispm-desktop-margin)))
  ;; Background double-click: nil on Platinum, Task List menu on Windows 3.2.
  (let ((task-menu nil))
    (cl-letf (((symbol-function 'lispm-desktop-popup-frame-xy) (lambda (_) '(120 . 180)))
              ((symbol-function 'lispm-desktop-pc-task-menu)
               (lambda (x y) (setq task-menu (cons x y)))))
      (let ((lispm-desktop-look 'platinum))
        (lispm-desktop-background-double-click 'event)
        (should-not task-menu))
      (let ((lispm-desktop-look 'win3))
        (lispm-desktop-background-double-click 'event)
        (should (equal task-menu '(120 . 180)))))))

(ert-deftest lispm-desktop-test-look-control-strip-visibility ()
  "Mac OS 9 uses the bottom-left Control Strip (`lispm-desktop-strip-look-p'
non-nil), whereas PC looks (`win3', `os2') hide it so it does not cover
left-edge desktop icons and bottom-left minimized windows."
  (should (let ((lispm-desktop-look 'platinum)) (lispm-desktop-strip-look-p)))
  (should-not (let ((lispm-desktop-look 'win3)) (lispm-desktop-strip-look-p)))
  (should-not (let ((lispm-desktop-look 'os2)) (lispm-desktop-strip-look-p)))
  (let ((lispm-desktop-strip-shown t)
        (actions nil))
    (cl-letf (((symbol-function 'lispm-desktop-strip-show) (lambda () (push 'show actions)))
              ((symbol-function 'lispm-desktop-strip-hide) (lambda () (push 'hide actions))))
      (let ((lispm-desktop-look 'win3))
        (lispm-desktop-strip-sync)
        (should (equal actions '(hide))))
      (setq actions nil)
      (let ((lispm-desktop-look 'platinum))
        (lispm-desktop-strip-sync)
        (should (equal actions '(show)))))))

(ert-deftest lispm-desktop-test-look-menubar-placement ()
  "Mac OS 9 shows a global top menu bar (`lispm-desktop-platinum-menu-bar-look-p'
non-nil, `tab-bar-lines' 1), whereas Windows 3.2 and OS/2 hide the global top
bar (`tab-bar-lines' 0 in frame parameters, `default-frame-alist' and
`initial-frame-alist')."
  (should (let ((lispm-desktop-look 'platinum)) (lispm-desktop-platinum-menu-bar-look-p)))
  (should-not (let ((lispm-desktop-look 'win3)) (lispm-desktop-platinum-menu-bar-look-p)))
  (should-not (let ((lispm-desktop-look 'os2)) (lispm-desktop-platinum-menu-bar-look-p)))
  (let ((frame (selected-frame)))
    (unwind-protect
        (progn
          (let ((lispm-desktop-look 'win3))
            (lispm-desktop-platinum-sync-menu-bar)
            (should-not tab-bar-show)
            (should (equal (frame-parameter frame 'tab-bar-lines) 0))
            (should (equal (alist-get 'tab-bar-lines default-frame-alist) 0))
            (should (equal (alist-get 'tab-bar-lines initial-frame-alist) 0)))
          (let ((lispm-desktop-look 'platinum))
            (lispm-desktop-platinum-sync-menu-bar)
            (should tab-bar-show)
            (should (equal (frame-parameter frame 'tab-bar-lines) 1))
            (should (equal (alist-get 'tab-bar-lines default-frame-alist) 1))
            (should (equal (alist-get 'tab-bar-lines initial-frame-alist) 1))))
      (set-frame-parameter frame 'tab-bar-lines 1))))

(ert-deftest lispm-desktop-test-genera-chrome-and-who-line ()
  "Symbolics Open Genera (`genera') is a standalone look independent of `pc'
that hides the global top menu bar, Control Strip and desktop icons, draws
1-bit monochrome Dynamic Windows double-rule frames and paper-white
bold-italic label bars, shows the LispM-adapted `Dynamic Lisp Listener 1'
screen and Who-Line, and places a Select placard on pane bottom edges."
  (should-not (lispm-ui-look-family 'genera))
  (should-not (let ((lispm-desktop-look 'genera)) (lispm-desktop-platinum-menu-bar-look-p)))
  (should-not (let ((lispm-desktop-look 'genera)) (lispm-desktop-strip-look-p)))
  (should-not (let ((lispm-desktop-look 'genera)) (lispm-desktop-icon-side)))
  (should-not (let ((lispm-desktop-look 'genera)) (lispm-desktop--layout 800 600)))
  (let* ((palette (lispm-desktop-test--theme-palette 'genera))
         (lispm-desktop-look 'genera)
         (frame (lispm-desktop-platinum-draw-window-frame palette 120 80 :active t))
         (caption (lispm-desktop-genera-draw-caption palette 200 t "Zmacs" 24))
         (inactive (lispm-desktop-genera-draw-caption palette 200 nil "Listener" 24))
         (scroll (lispm-ui-draw-scroll-bar palette 120 '(20 . 40) t))
         (bg (lispm-desktop--background 1024 768)))
    (should (equal (plist-get palette :title) "#FFFFFF"))
    (should (equal (plist-get palette :title-text) "#000000"))
    (should (equal (plist-get palette :content) "#FFFFFF"))
    (should (equal (lispm-desktop-test--pixel frame 0 40) "#000000"))
    (should (equal (lispm-desktop-test--pixel frame 1 40) "#000000"))
    (should (equal (lispm-desktop-test--pixel frame 2 40) "#000000"))
    (should (equal (lispm-desktop-test--pixel frame 3 40) "#FFFFFF"))
    (should (equal (lispm-desktop-test--pixel caption 100 10) "#FFFFFF"))
    (should (equal (lispm-desktop-test--pixel caption 100 (1- lispm-ui-title-bar-height)) "#000000"))
    (should (equal (lispm-desktop-test--pixel inactive 100 10) "#FFFFFF"))
    (should (dom-by-tag scroll 'line))
    (should (equal (let ((lispm-ui-look 'genera))
                     (lispm-ui-scroll-thumb 200 1 101 1 1001))
                   '(16 . 17)))
    (let ((header (let ((lispm-ui-look 'genera))
                    (lispm-ui-draw-list-header palette '(("Name" 150 nil 26) ("Modified" 60 t 4)) 26))))
      (should (equal (lispm-desktop-test--pixel header 10 10) "#FFFFFF"))
      (should (equal (lispm-desktop-test--pixel header 10 0) "#000000"))
      (should (equal (lispm-desktop-test--pixel header 10 (1- lispm-ui-list-header-height)) "#000000"))
      (should (equal (lispm-desktop-test--pixel header 160 (- lispm-ui-list-header-height 2)) "#000000")))
    (should (string-search "Dynamic Lisp Listener 1" bg))
    (should (string-search "LispM Desktop™" bg))
    (should (string-search "LispM System Menu" bg))
    (should (string-search "url(#genera-hatch)" bg)))
  (with-current-buffer (get-buffer-create lispm-desktop-buffer-name)
    (unwind-protect
        (progn
          (let ((lispm-desktop-look 'genera))
            (lispm-desktop-genera-sync-who-line)
            (should (equal mode-line-format lispm-desktop-genera-who-line-format))
            (should (string-search "LispM Desktop" (lispm-desktop-genera-who-line)))
            (should (string-search "[Select]" (lispm-desktop-genera-who-line))))
          (let ((lispm-desktop-look 'platinum))
            (lispm-desktop-genera-sync-who-line)
            (should-not mode-line-format)))
      (kill-buffer lispm-desktop-buffer-name))))

(ert-deftest lispm-desktop-test-genera-declarative-menus-and-window-creation ()
  "Genera's right-click System Menu, Pane Command Menu, `Select' and `Create'
submenus, and Command Processor derive dynamically from LispM's declarative UI
registries (`lispm-desktop-apps', `lispm-desktop-items',
`lispm-desktop-lambda-items') and apply swept window geometry."
  (should-not (let ((lispm-desktop-look 'platinum)) (lispm-desktop-apps-floating-look-p)))
  (should (let ((lispm-desktop-look 'genera)) (lispm-desktop-apps-floating-look-p)))
  (should-not (let ((lispm-desktop-look 'platinum))
                (lispm-desktop-platinum-look-placards t)))
  (should (let ((lispm-desktop-look 'genera))
            (lispm-desktop-platinum-look-placards t)))
  (with-temp-buffer
    (let ((lispm-desktop-look 'genera)
          (lispm-desktop-platinum-info "12 sessions"))
      (set-window-parameter (selected-window) 'window-side 'left)
      (unwind-protect
          (let ((left (lispm-desktop-platinum-mode-line-left)))
            (should (string-search "12 sessions" (format "%S" left)))
            (should-not (string-search "[Select]" (format "%S" left))))
        (set-window-parameter (selected-window) 'window-side nil))))
  ;; Dynamically registered apps appear in Select and Command Processor
  ;; without any hardcoding in `lispm-desktop-genera.el'.
  (let ((activated nil))
    (unwind-protect
        (progn
          (lispm-desktop-define-app
           'test-genera-app
           :name "Test Genera Tool"
           :activate (lambda () (setq activated t)))
          (let* ((select-items (lispm-desktop-genera-select-items))
                 (labels (mapcar (lambda (it) (and (consp it) (plist-get it :label)))
                                 select-items)))
            (should (member "Test Genera Tool" labels))
            (should (member (lispm-desktop-tr "Home") labels))
            (should (member (lispm-desktop-tr "Control Panels") labels)))
          (lispm-desktop-genera-command "Select Test Genera Tool")
          (should activated))
      (lispm-desktop-remove-app 'test-genera-app)))
  ;; Create items wrap declarative entrypoints and apply swept geometry.
  (let ((opened nil)
        (applied nil))
    (cl-letf (((symbol-function 'lispm-desktop-apps-apply-window-geometry)
               (lambda (_frame place) (setq applied place)))
              ((symbol-function 'lispm-desktop-apps-windows-in-order)
               (lambda (_screen) (list (selected-frame)))))
      (lispm-desktop-genera-create-window
       (lambda () (setq opened t))
       '(120 80 640 420))
      (should opened)
      (should (equal applied '(120 80 640 420)))))
  ;; Right-click context menu in Genera includes local items and System Menu,
  ;; and filters out disabled (`:enabled nil') and desktop-icon-only items.
  (let ((map (make-sparse-keymap))
        (lispm-desktop-look 'genera))
    (define-key map [copy] '(menu-item "Copy" kill-ring-save))
    (define-key map [disabled-op] '(menu-item "Disabled Op" ignore :enable nil))
    (let* ((items (lispm-desktop-popup-context-items map))
           (labels (delq nil (mapcar (lambda (it) (and (consp it) (plist-get it :label)))
                                     items))))
      (should (member "Copy" labels))
      (should-not (member "Disabled Op" labels))
      (should (member "Select" labels))
      (should (member "Create" labels))
      (should (member "Window Operations" labels))
      (should-not (seq-some (lambda (it)
                              (and (consp it)
                                   (plist-member it :enabled)
                                   (not (plist-get it :enabled))))
                            items))))
  ;; Genera pane headers have NO PC/Mac control boxes (no [≡], [_], [□]);
  ;; instead they wear `lispm-desktop-genera-title-map' with Mouse-R menu.
  (let* ((lispm-desktop-look 'genera)
         (lispm-ui-current-palette (lispm-desktop-test--theme-palette 'genera))
         (layout (lispm-ui-title-layout 300 100 '(on on on) '(0 . 0)))
         (bar (lispm-desktop-platinum-draw-title-bar 300 t nil "Zmacs" nil '(on on on)))
         (targets (delq nil (mapcar (lambda (i)
                                      (get-text-property i 'lispm-desktop-platinum-target bar))
                                    (number-sequence 0 (1- (length bar)))))))
    (should (= (plist-get layout :start) 0))
    (should (= (plist-get layout :end) 300))
    (should-not targets)
    (should (eq (get-text-property 0 'keymap bar) lispm-desktop-genera-title-map))
    (should (eq (keymap-lookup lispm-desktop-genera-title-map "<tab-line> <down-mouse-3>")
                #'lispm-desktop-genera-mouse-window-menu)))
  ;; Window Operations include only currently enabled operations for the window.
  (let ((frame (selected-frame)))
    (unwind-protect
        (progn
          (set-frame-parameter frame 'lispm-desktop-window t)
          (cl-letf (((symbol-function 'lispm-desktop-platinum-window-controls)
                     (lambda (&optional _window) '(on on on))))
            (let* ((ops (lispm-desktop-genera-window-operation-items (selected-window)))
                   (labels (delq nil (mapcar (lambda (it) (and (consp it) (plist-get it :label)))
                                             ops))))
              (should (equal labels '("Bury" "Expand" "Move" "Reshape" "Kill" "Refresh"))))))
      (set-frame-parameter frame 'lispm-desktop-window nil)))
  ;; Genera bottom placards provide concise one-click [Select], [Bury] and [Kill],
  ;; including in Finder windows (`lispm-desktop-finder-mode').
  (let* ((lispm-desktop-look 'genera)
         (placards (mapcar #'lispm-desktop-platinum-placard-label
                           (lispm-desktop-platinum-look-placards t))))
    (should (equal placards '("[Select] ▾" "[Bury]" "[Kill]"))))
  (with-temp-buffer
    (lispm-desktop-finder-mode)
    (should (equal mode-line-format lispm-desktop-platinum-mode-line-format))
    (let* ((lispm-desktop-look 'genera)
           (left (lispm-desktop-platinum-mode-line-left)))
      (should (string-search "[Select]" left))
      (should (string-search "[Bury]" left))
      (should (string-search "[Kill]" left)))
    (let ((lispm-desktop-look 'platinum))
      (should (equal (string-trim (lispm-desktop-platinum-mode-line-left)) ""))))
  ;; `lispm-desktop-genera-bury-window' preserves state via `lispm-desktop-editor-close',
  ;; whereas `lispm-desktop-genera-kill-window' destroys state via `lispm-desktop-editor-kill'
  ;; and `lispm-desktop-app-window-kill'.
  (let ((editor-buried nil)
        (editor-killed nil)
        (lispm-desktop-editor--frame (selected-frame)))
    (cl-letf (((symbol-function 'lispm-desktop-editor-close)
               (lambda () (setq editor-buried t)))
              ((symbol-function 'lispm-desktop-editor-kill)
               (lambda () (setq editor-killed t)))
              ((symbol-function 'lispm-desktop-platinum-main-windows)
               (lambda (&optional _frame) (list (selected-window)))))
      (lispm-desktop-genera-bury-window (selected-window))
      (should editor-buried)
      (should-not editor-killed)
      (lispm-desktop-genera-kill-window (selected-window))
      (should editor-killed)))
  ;; Left sidebar windows (`window-side = 'left') close only the sidebar view,
  ;; whereas the floating editor's top title strip (`window-side = 'top') still
  ;; buries via `lispm-desktop-editor-close' and kills via `lispm-desktop-editor-kill'.
  (let ((closed-windows nil)
        (editor-buried nil)
        (editor-killed nil)
        (lispm-desktop-editor--frame (selected-frame)))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-platinum-close-window)
                   (lambda (w) (push w closed-windows)))
                  ((symbol-function 'lispm-desktop-editor-close)
                   (lambda () (setq editor-buried t)))
                  ((symbol-function 'lispm-desktop-editor-kill)
                   (lambda () (setq editor-killed t))))
          (set-window-parameter (selected-window) 'window-side 'left)
          (lispm-desktop-genera-bury-window (selected-window))
          (lispm-desktop-genera-kill-window (selected-window))
          (should (= (length closed-windows) 2))
          (should-not editor-buried)
          (should-not editor-killed)
          (set-window-parameter (selected-window) 'window-side 'top)
          (lispm-desktop-genera-kill-window (selected-window))
          (should editor-killed))
      (set-window-parameter (selected-window) 'window-side nil)))
  (let ((lispm-desktop-app-window--geometry '((guide 100 100 400 300)))
        (lispm-desktop-app-ui--buffers (list (cons 'guide (get-buffer-create " *test-guide-buf*"))))
        (lispm-desktop-guide--index 4))
    (cl-letf (((symbol-function 'lispm-desktop-app-window-close) #'ignore))
      (lispm-desktop-app-window-kill 'guide)
      (should-not (assq 'guide lispm-desktop-app-window--geometry))
      (should-not (assq 'guide lispm-desktop-app-ui--buffers))
      (should (= lispm-desktop-guide--index 0))
      (should-not (get-buffer " *test-guide-buf*")))))

(provide 'lispm-desktop-test-window-chrome)
;;; lispm-desktop-test-window-chrome.el ends here
