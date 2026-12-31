;;; lispm-desktop-test-performance-and-lifecycle.el --- Performance and lifecycle tests  -*- lexical-binding: t; -*-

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

;;;; Performance & Lifecycle Regression Tests

(ert-deftest lispm-desktop-test-outline-dots-parity-exact ()
  "`lispm-desktop-platinum-dots' matches reference checkerboard bits for all sizes and parities."
  (dolist (width '(1 2 3 8))
    (dolist (height '(1 2 3 7))
      (dolist (parity '(0 1))
        (let ((expected (make-vector height nil)))
          (dotimes (row height)
            (let ((bits (make-bool-vector width nil)))
              (dotimes (col width)
                (when (cl-evenp (+ parity row col))
                  (aset bits col t)))
              (aset expected row bits)))
          (should (equal (lispm-desktop-platinum-dots width height parity)
                         expected)))))))

(ert-deftest lispm-desktop-test-frames-sync-dead-frame-only-cleans-orphan ()
  "`lispm-desktop-platinum-frames-sync' on a dead frame removes only its orphan outer frame."
  (let ((updated nil)
        (deleted nil)
        (killed nil)
        (parameters '((a (lispm-desktop-window . t))
                      (live-outer (lispm-desktop-platinum-frames . a))
                      (dead-outer (lispm-desktop-platinum-frames . dead)))))
    (cl-letf (((symbol-function 'frame-list) (lambda () (mapcar #'car parameters)))
              ((symbol-function 'framep) (lambda (obj) (and (memq obj '(dead a live-outer dead-outer)) t)))
              ((symbol-function 'frame-live-p) (lambda (obj) (and (assq obj parameters) t)))
              ((symbol-function 'frame-parameter)
               (lambda (frame param) (alist-get param (alist-get frame parameters))))
              ((symbol-function 'frame-root-window) (lambda (frame) frame))
              ((symbol-function 'window-buffer) (lambda (win) (list 'buf win)))
              ((symbol-function 'delete-frame)
               (lambda (frame &optional _)
                 (push frame deleted)
                 (setq parameters (assq-delete-all frame parameters))))
              ((symbol-function 'kill-buffer) (lambda (buf) (push buf killed)))
              ((symbol-function 'lispm-desktop-platinum-frame-update) (lambda (frame) (push frame updated))))
      ;; Dead deleted frame cleans up only `dead-outer' and skips updating `a'.
      (lispm-desktop-platinum-frames-sync 'dead)
      (should (equal deleted '(dead-outer)))
      (should (equal killed '((buf dead-outer))))
      (should-not updated)
      ;; Theme switch symbol still updates all live floating windows.
      (lispm-desktop-platinum-frames-sync 'platinum)
      (should (equal updated '(a))))))

(ert-deftest lispm-desktop-test-show-window-avoids-redundant-update ()
  "`lispm-desktop-platinum-show-window' avoids redundant `frame-update' calls."
  (lispm-desktop-test--with-desktop
      '((screen (position 0 . 0) (size 1200 . 800) (visibility . t))
        (window (lispm-desktop-window . t) (parent-frame . screen)
                (position 20 . 30) (size 200 . 150) (visibility . nil)))
    (let ((updates 0)
          (lispm-desktop-platinum-window-frames t))
      (cl-letf (((symbol-function 'lispm-desktop-platinum--frameable-p) #'always)
                ((symbol-function 'lispm-desktop-platinum--make-window-frame)
                 (lambda (frame)
                   (push `(outer (lispm-desktop-platinum-frames . ,frame)
                                 (parent-frame . screen) (position 14 . 29)
                                 (size 213 . 158) (visibility . nil))
                         parameters)
                   'outer))
                ((symbol-function 'lispm-desktop-platinum-frame-update)
                 (lambda (frame)
                   (setq updates (1+ updates))
                   (let ((outer (frame-get frame 'lispm-desktop-platinum-frame))
                         (sz (frame-get frame 'size)))
                     (frame-put outer 'size (cons (+ (car sz) 13) (+ (cdr sz) 8)))))))
        ;; Newly framed window with stable size after mapping: 1 update total.
        (lispm-desktop-platinum-show-window 'window)
        (should (= updates 1))
        ;; Subsequent show after dimension drift resizes on make-frame-visible -> re-syncs.
        (frame-put 'window 'visibility nil)
        (frame-put 'outer 'visibility nil)
        (cl-letf (((symbol-function 'make-frame-visible)
                   (lambda (&optional frame)
                     (frame-put frame 'visibility t)
                     (when (eq frame 'window)
                       (frame-put 'window 'size '(240 . 180))))))
          (setq updates 0)
          (lispm-desktop-platinum-show-window 'window)
          (should (= updates 2)))))))

(ert-deftest lispm-desktop-test-frontmost-redraws-menubar-alone ()
  "`lispm-desktop-apps-set-frontmost' redraws the menu bar without global mode-line updates."
  (let ((lispm-desktop-apps--frontmost 'desktop)
        (lispm-desktop-apps-frontmost-functions nil)
        (menu-redraws 0)
        (global-updates 0))
    (cl-letf (((symbol-function 'lispm-desktop-platinum-redraw-menu-bar)
               (lambda () (setq menu-redraws (1+ menu-redraws))))
              ((symbol-function 'force-mode-line-update)
               (lambda (&optional all) (when all (setq global-updates (1+ global-updates))))))
      (lispm-desktop-apps-set-frontmost 'editor)
      (should (= menu-redraws 1))
      (should (= global-updates 0)))))

(ert-deftest lispm-desktop-test-present-avoids-double-raise ()
  "`lispm-desktop-app-window-present' skips duplicate raise when no hidden windows were revealed."
  (lispm-desktop-test--with-frames
      '((screen (position 0 . 0) (size 1200 . 800) (visibility . t))
        (win (lispm-desktop-window . t) (lispm-desktop-app . finder)
             (lispm-desktop-window-kind . finder) (visibility . t))
        (other (lispm-desktop-window . t) (lispm-desktop-app . helper)
               (lispm-desktop-window-kind . helper) (visibility . nil)))
    (let ((lispm-desktop-app-window--frames '((finder . win)))
          (lispm-desktop-app-window-kinds
           '((finder :app finder :raise t)
             (helper :app helper :follow t :hidden-by ignore :raise nil)))
          (lispm-desktop-apps--frontmost 'editor)
          (lispm-desktop-apps-frontmost-functions '(lispm-desktop-app-window--follow-frontmost))
          (raises 0))
      (cl-letf (((symbol-function 'lispm-desktop-apps-show-window) #'ignore)
                ((symbol-function 'select-frame-set-input-focus) #'ignore)
                ((symbol-function 'lispm-desktop-platinum-redraw-menu-bar) #'ignore)
                ((symbol-function 'lispm-desktop-platinum-show-window)
                 (lambda (f) (frame-put f 'visibility t)))
                ((symbol-function 'lispm-desktop-platinum-raise-window)
                 (lambda (_f) (setq raises (1+ raises)))))
        (lispm-desktop-app-window-present 'finder)
        (should (= raises 1))
        ;; When `follow-frontmost' reveals another hidden window, `front' is raised anew.
        (setq raises 0
              lispm-desktop-apps--frontmost 'editor
              lispm-desktop-app-window--frames '((finder . win) (other . other)))
        (lispm-desktop-app-window-present 'finder)
        (should (= raises 2))))))

(ert-deftest lispm-desktop-test-app-window-pool-lru-cap ()
  "`lispm-desktop-app-window-close' evicts the least-recently closed frame beyond pool max."
  (lispm-desktop-test--with-frames
      '((screen (position 0 . 0) (size 1200 . 800) (visibility . t))
        (f1 (lispm-desktop-window . t) (lispm-desktop-window-kind . a1) (visibility . t))
        (f2 (lispm-desktop-window . t) (lispm-desktop-window-kind . a2) (visibility . t))
        (f3 (lispm-desktop-window . t) (lispm-desktop-window-kind . a3) (visibility . t)))
    (let ((lispm-desktop-app-window-pool t)
          (lispm-desktop-app-window-pool-max 2)
          (lispm-desktop-app-window--pool nil)
          (lispm-desktop-app-window--frames '((a1 . f1) (a2 . f2) (a3 . f3)))
          (lispm-desktop-app-window--geometry nil)
          (lispm-desktop-app-window-kinds nil)
          (lispm-desktop-apps--frontmost 'desktop)
          (deleted nil))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                ((symbol-function 'lispm-desktop-platinum-rolled-up-height) #'ignore)
                ((symbol-function 'lispm-desktop-apps--geometry) (lambda (_) '(0 0 100 100)))
                ((symbol-function 'lispm-desktop-app-window-keyboard-p) #'ignore)
                ((symbol-function 'lispm-desktop-platinum-hide-window)
                 (lambda (f) (frame-put f 'visibility nil)))
                ((symbol-function 'delete-frame)
                 (lambda (f &optional _)
                   (push f deleted)
                   (setq parameters (assq-delete-all f parameters)))))
        (lispm-desktop-app-window-close 'a1)
        (lispm-desktop-app-window-close 'a2)
        (lispm-desktop-app-window-close 'a3)
        (should (equal deleted '(f1)))
        (should (equal (mapcar #'car lispm-desktop-app-window--pool) '(a3 a2)))))))

(ert-deftest lispm-desktop-test-sidebar-resize-coalesces ()
  "Resize bursts refit once; stale callbacks and repurposed windows are safe."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (let ((win (selected-window))
            (noninteractive nil)
            (lispm-desktop-sidebar--columns-width 10)
            (lispm-desktop-sidebar--header t)
            (lispm-desktop-sidebar--refit-timer nil)
            (width 20) (draws 0) timers cancelled)
        (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () width))
                  ((symbol-function 'timerp) (lambda (v) (memq v timers)))
                  ((symbol-function 'cancel-timer) (lambda (v) (push v cancelled)))
                  ((symbol-function 'run-at-time)
                   (lambda (delay repeat callback)
                     (should (= delay 0.2))
                     (should-not repeat)
                     (let ((timer (list callback))) (push timer timers) timer)))
                  ((symbol-function 'lispm-desktop-sidebar--refit-columns-now)
                   (lambda (_) (cl-incf draws))))
          (dotimes (_ 30) (lispm-desktop-sidebar--refit-columns win))
          (should (zerop draws))
          (should (= (length cancelled) 29))
          (let ((latest lispm-desktop-sidebar--refit-timer))
            (funcall (car (car (last timers))))
            (should (eq latest lispm-desktop-sidebar--refit-timer)))
          (setq width 10)
          (lispm-desktop-sidebar--refit-columns win)
          (should-not lispm-desktop-sidebar--refit-timer)
          (setq width 20)
          (lispm-desktop-sidebar--refit-columns win)
          (funcall (car lispm-desktop-sidebar--refit-timer))
          (should (= draws 1))
          (should-not lispm-desktop-sidebar--refit-timer)
          (lispm-desktop-sidebar--refit-columns win)
          (let ((callback (car lispm-desktop-sidebar--refit-timer)))
            (with-temp-buffer
              (set-window-buffer win (current-buffer))
              (funcall callback)))
          (should (= draws 1)))))))

(ert-deftest lispm-desktop-test-sidebar-refit-restores-window-context ()
  "A delayed refit measures its target, not the window selected meanwhile."
  (save-window-excursion
    (let* ((target (selected-window))
           (other (split-window target nil 'below))
           (buffer (generate-new-buffer " *sidebar-refit-context*"))
           (noninteractive nil) callback (draws 0))
      (unwind-protect
          (progn
            (set-window-buffer target buffer)
            (select-window other)
            (cl-letf (((symbol-function 'run-at-time)
                       (lambda (_delay _repeat fn) (setq callback fn) fn)))
              (lispm-desktop-sidebar-layout-refit
               target t
               (lambda (window)
                 (should (eq window target))
                 (should (eq (selected-window) target))
                 (should (eq (selected-frame) (window-frame target)))
                 (should (eq (current-buffer) buffer))
                 (cl-incf draws)))
              (funcall callback)
              (should (= draws 1))
              (should (eq (selected-window) other))))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-sidebar-refit-cross-frame ()
  "A refit after switching frames uses the original frame and restores focus."
  (skip-unless (display-graphic-p))
  (let* ((original (selected-frame))
         (target (selected-window))
         (other (make-frame '((visibility . nil))))
         (noninteractive nil) callback (draws 0))
    (unwind-protect
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (_delay _repeat fn) (setq callback fn) fn)))
          (lispm-desktop-sidebar-layout-refit
           target t
           (lambda (_)
             (should (eq (selected-frame) original))
             (should (eq (selected-window) target))
             (cl-incf draws)))
          (select-frame other)
          (funcall callback)
          (should (= draws 1))
          (should (eq (selected-frame) other)))
      (select-frame original)
      (delete-frame other))))

(ert-deftest lispm-desktop-test-surface-resize-coalesces-and-cancels ()
  "Resize bursts schedule one trailing render, including a return to old size."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (insert "desktop")
      (let* ((buf (current-buffer))
             (win (selected-window))
             (noninteractive nil)
             (lispm-desktop--render-timer nil)
             (lispm-desktop--render-key 'old)
             (key 'new) (scheduled nil) (cancelled nil) (renders 0))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'lispm-desktop--compute-render-key) (lambda (_) key))
                  ((symbol-function 'timerp) (lambda (v) (memq v scheduled)))
                  ((symbol-function 'cancel-timer) (lambda (v) (push v cancelled)))
                  ((symbol-function 'run-at-time)
                   (lambda (delay repeat callback &rest _)
                     (should (= delay lispm-desktop-render-debounce))
                     (should-not repeat)
                     (let ((timer (list callback))) (push timer scheduled) timer)))
                  ((symbol-function 'lispm-desktop--render)
                   (lambda (_) (setq renders (1+ renders)))))
          (dotimes (_ 20) (lispm-desktop--on-window-change win))
          (should (= renders 0))
          (should (= (length cancelled) 19))
          ;; A canceled callback must not consume the newest request.
          (let ((latest lispm-desktop--render-timer)
                (oldest (car (last scheduled))))
            (funcall (car oldest))
            (should (eq latest lispm-desktop--render-timer))
            (should (zerop renders)))
          (setq key 'old)
          (lispm-desktop--on-window-change win)
          (should (= (length cancelled) 20))
          (should-not lispm-desktop--render-timer)
          (setq key 'final)
          (lispm-desktop--on-window-change win)
          (funcall (car lispm-desktop--render-timer))
          (should (= renders 1))
          (should-not lispm-desktop--render-timer)
          ;; A queued callback must not paint into a repurposed window.
          (lispm-desktop--on-window-change win)
          (let ((callback (car lispm-desktop--render-timer)))
            (with-temp-buffer
              (set-window-buffer win (current-buffer))
              (funcall callback)
              (should (= renders 1)))))))))

(ert-deftest lispm-desktop-test-surface-nested-resize-keeps-one-listener ()
  "A resize during SVG construction leaves one canvas at the final size."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((buf (current-buffer))
             (win (selected-window))
             (lispm-desktop-look 'genera)
             (lispm-desktop-platinum-coach-mark nil)
             (lispm-desktop-genera--listener-input "")
             (lispm-desktop-genera--listener-working-text nil)
             (lispm-desktop-genera--listener-output "Ready.")
             (lispm-desktop--render-timer nil)
             (width 1254) (height 738) (draws 0)
             (svg (symbol-function 'lispm-desktop--svg)))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'window-body-width) (lambda (&rest _) width))
                  ((symbol-function 'window-body-height) (lambda (&rest _) height))
                  ((symbol-function 'frame-char-width) (lambda (&rest _) 7))
                  ((symbol-function 'frame-char-height) (lambda (&rest _) 16))
                  ((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'lispm-desktop-genera-agent-ready-p) #'always)
                  ((symbol-function 'image-flush) #'ignore)
                  ((symbol-function 'create-image)
                   (lambda (data type _data-p &rest props)
                     (append (list 'image :type type :data data) props)))
                  ((symbol-function 'lispm-desktop--svg)
                   (lambda (&rest args)
                     (when (= (cl-incf draws) 1)
                       (setq width 1289 height 827)
                       (let ((noninteractive nil))
                         (lispm-desktop--on-window-change win)))
                     (apply svg args))))
          (lispm-desktop--render win)
          (should (= draws 2))
          (should-not lispm-desktop--render-timer)
          (should (lispm-desktop-genera--update-listener-row win))
          (should (= (count-matches "Command:" (point-min) (point-max)) 1))
          (should (= (count-lines (point-min) (point-max)) 3))
          (should (get-text-property (window-point win) 'lispm-desktop-welcome-cursor))
          (should (equal (car (get-text-property 1 'display)) '(slice 0 0 1289 265)))
          (should (eq (cadr (get-text-property 1 'display)) lispm-desktop--image))
          (should (equal (car (get-text-property (1- (point-max)) 'display))
                         '(slice 0 285 1289 541))))))))

(ert-deftest lispm-desktop-test-surface-nested-requests-are-bounded ()
  "Every draw requests more draws, but only one follow-up runs."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (let ((buf (current-buffer)) (win (selected-window)) (draws 0)
            (lispm-desktop--render-timer nil))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop--compute-render-key) #'ignore)
                  ((symbol-function 'lispm-desktop--text-desktop)
                   (lambda (&rest _)
                     (should (<= (cl-incf draws) 2))
                     (with-temp-buffer
                       (dotimes (_ 5) (lispm-desktop--render)))
                     (format "pass %d" draws))))
          (lispm-desktop--render win)
          (should (equal (buffer-string) "pass 2"))
          (should-not lispm-desktop--render-timer))))))

(ert-deftest lispm-desktop-test-surface-resize-during-replay-defers-latest-size ()
  "Continued resizing during the replay schedules just one more draw."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (insert "previous")
      (let ((buf (current-buffer)) (win (selected-window))
            (width 80) (draws 0) (scheduled nil)
            (lispm-desktop--render-timer nil))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop--compute-render-key) #'ignore)
                  ((symbol-function 'window-body-width) (lambda (&rest _) width))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat callback)
                     (push callback scheduled)
                     callback))
                  ((symbol-function 'lispm-desktop--text-desktop)
                   (lambda (columns &rest _)
                     (when (<= (cl-incf draws) 2)
                       (cl-incf width)
                       (lispm-desktop--on-window-change (window-frame win)))
                     (number-to-string columns))))
          (lispm-desktop--render win)
          (should (= draws 2))
          (should (= (length scheduled) 1))
          (should (equal (buffer-string) "previous"))
          (funcall (car scheduled))
          (should-not lispm-desktop--render-timer)
          (should (= draws 3))
          (should (equal (buffer-string) "82")))))))

(ert-deftest lispm-desktop-test-surface-failed-or-stale-draw-keeps-previous-page ()
  "Recover after a failed draw and leave a repurposed window alone."
  (with-temp-buffer
    (save-window-excursion
      (insert "previous")
      (let ((buf (current-buffer)) (win (selected-window))
            (other (window-buffer))
            (lispm-desktop--render-timer nil))
        (set-window-buffer win buf)
        (setq-local lispm-desktop--hits '((old 0 0 10 10))
                    lispm-desktop-genera--welcome-cursor-xy '(12 . 34))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop--compute-render-key) #'ignore)
                  ((symbol-function 'lispm-desktop--text-desktop)
                   (lambda (&rest _)
                     (setq lispm-desktop--hits nil)
                     (error "Build failed"))))
          (should-error (lispm-desktop--render win))
          (should (equal (buffer-string) "previous"))
          (should (equal lispm-desktop--hits '((old 0 0 10 10))))
          (should (equal lispm-desktop-genera--welcome-cursor-xy '(12 . 34)))
          (cl-letf (((symbol-function 'lispm-desktop--text-desktop)
                     (lambda (&rest _) (set-window-buffer win other) "stale")))
            (lispm-desktop--render win))
          (should (eq (window-buffer win) other))
          (should (equal (buffer-string) "previous"))
          (set-window-buffer win buf)
          (cl-letf (((symbol-function 'lispm-desktop--text-desktop)
                     (lambda (&rest _) "recovered")))
            (lispm-desktop--render win))
          (should (equal (buffer-string) "recovered")))))))

(ert-deftest lispm-desktop-test-surface-on-window-change-dedup ()
  "`lispm-desktop--on-window-change' skips redundant renders at identical desktop state."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (let ((renders 0)
            (lispm-desktop-render-debounce 0)
            (lispm-desktop--trash-full nil)
            (lispm-desktop-color nil)
            (lispm-desktop-picture nil)
            (lispm-desktop-platinum-coach-mark nil)
            (lispm-desktop-aliases nil)
            (lispm-desktop-icon-places nil)
            (lispm-desktop--selected nil)
            (buf (current-buffer)))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'lispm-desktop-icon-side) (lambda () :right))
                  ((symbol-function 'lispm-desktop--browser-p) #'ignore)
                  ((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'window-body-width) (lambda (&rest _) 80))
                  ((symbol-function 'window-body-height) (lambda (&rest _) 24))
                  ((symbol-function 'lispm-desktop--text-desktop)
                   (lambda (&rest _) (setq renders (1+ renders)) "desktop")))
          (lispm-desktop--on-window-change (selected-window))
          (should (= renders 1))
          (lispm-desktop--on-window-change (selected-window))
          (should (= renders 1))
          (setq lispm-desktop--selected 'home)
          (lispm-desktop--on-window-change (selected-window))
          (should (= renders 2)))))))

(ert-deftest lispm-desktop-test-menubar-uses-cached-title-width ()
  "`lispm-desktop-platinum-menu-bar-line' reuses cached item widths without remeasuring titles."
  (let ((lispm-desktop-platinum-menus-function
         (lambda () (list (list 'file "File" #'ignore))))
        (lispm-desktop-platinum-application-function (lambda () (cons nil "Finder")))
        (lispm-desktop-platinum--open-menu nil)
        (lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
        (direct-pixel-calls 0))
    (cl-letf (((symbol-function 'lispm-desktop-tty-p) #'ignore)
              ((symbol-function 'display-graphic-p) #'always)
              ((symbol-function 'display-images-p) #'always)
              ((symbol-function 'lispm-desktop-platinum--lambda) (lambda () "λ"))
              ((symbol-function 'lispm-desktop-platinum-menu-status) #'ignore)
              ((symbol-function 'frame-inner-width) (lambda (&optional _) 800))
              ((symbol-function 'lispm-desktop-platinum-coach-marked-p) #'ignore)
              ((symbol-function 'lispm-ui-image) (lambda (_k _d) '(image :type svg :data "")))
              ((symbol-function 'lispm-desktop-platinum--sized-image)
               (lambda (_k _d) '(image :type svg :data "")))
              ((symbol-function 'lispm-ui-text-width) (lambda (s &optional _) (* 7 (length s))))
              ((symbol-function 'string-pixel-width)
               (lambda (&rest _) (setq direct-pixel-calls (1+ direct-pixel-calls)) 10)))
      (let ((line (lispm-desktop-platinum-menu-bar-line)))
        (should (= direct-pixel-calls 0))
        (should (integerp (get-text-property 0 'lispm-desktop-platinum-width (nth 2 (car line)))))))))

(ert-deftest lispm-desktop-test-glass-skips-pooled-frames ()
  "`lispm-desktop-glass-frame-p' ignores pooled windows and their outer frames."
  (let ((parameters '((screen)
                      (live (parent-frame . screen))
                      (live-outer (parent-frame . screen) (lispm-desktop-platinum-frames . live))
                      (parked (parent-frame . screen) (lispm-desktop-pooled . t))
                      (parked-outer (parent-frame . screen) (lispm-desktop-platinum-frames . parked)))))
    (cl-letf (((symbol-function 'frame-live-p) (lambda (f) (and (assq f parameters) t)))
              ((symbol-function 'frame-parent) (lambda (&optional f) (alist-get 'parent-frame (alist-get f parameters))))
              ((symbol-function 'frame-parameter)
               (lambda (f k) (alist-get k (alist-get f parameters)))))
      (should (lispm-desktop-glass-frame-p 'live))
      (should (lispm-desktop-glass-frame-p 'live-outer))
      (should-not (lispm-desktop-glass-frame-p 'parked))
      (should-not (lispm-desktop-glass-frame-p 'parked-outer)))))

(ert-deftest lispm-desktop-test-keybinding-hygiene-mule-scroll-and-leader ()
  "`C-x RET' stays `mule-keymap', `emacs' style preserves `M-v', and `M-SPC' maps leader."
  (let ((map (make-sparse-keymap)))
    (keymap-set map "M-v" #'scroll-down-command)
    (let ((lispm-desktop-editing-style 'emacs))
      (lispm-desktop-bind-global-clipboard-keys map)
      (should (eq (keymap-lookup map "M-v") #'scroll-down-command))
      (should (eq (keymap-lookup map "s-v") #'lispm-desktop-paste))
      (should (eq (keymap-lookup map "s-c") #'lispm-desktop-copy-region)))
    (let ((lispm-desktop-editing-style 'vim))
      (lispm-desktop-bind-global-clipboard-keys map)
      (should (eq (keymap-lookup map "M-v") #'lispm-desktop-paste)))
    (let ((lispm-desktop-editing-style 'emacs))
      (lispm-desktop-bind-global-clipboard-keys map)
      (should (eq (keymap-lookup map "M-v") #'scroll-down-command))))
  (should (eq (lookup-key lispm-desktop-leader-map (kbd "e")) #'find-file))
  (should (eq (lookup-key lispm-desktop-leader-map (kbd "f f")) #'consult-find))
  (should (eq (lookup-key lispm-desktop-leader-map (kbd "x b")) #'lispm-browser-browse-url)))

(ert-deftest lispm-desktop-test-browser-tty-graphic-guard ()
  "Browser `M-[' and `M-]' disable on TTY while `C-c [' and `C-c ]' remain active."
  (let ((map (make-sparse-keymap)))
    (lispm-desktop-browser-bind-keys map)
    (cl-letf (((symbol-function 'lispm-desktop-tty-p) (lambda (&optional _) nil)))
      (should (eq (keymap-lookup map "M-[") #'lispm-browser-back))
      (should (eq (keymap-lookup map "M-]") #'lispm-browser-forward))
      (should (equal (lispm-desktop-browser--key 'lispm-browser-back) "M-[")))
    (cl-letf (((symbol-function 'lispm-desktop-tty-p) (lambda (&optional _) t)))
      (should-not (keymap-lookup map "M-["))
      (should-not (keymap-lookup map "M-]"))
      (should (eq (keymap-lookup map "C-c [") #'lispm-browser-back))
      (should (eq (keymap-lookup map "C-c ]") #'lispm-browser-forward))
      (should (equal (lispm-desktop-browser--key 'lispm-browser-back) "C-c ["))
      (should (equal (lispm-desktop-browser--key 'lispm-browser-forward) "C-c ]")))))

(ert-deftest lispm-desktop-test-store-search-field-clamping ()
  "App Store search field editing commands stay clamped inside the field overlay."
  (with-temp-buffer
    (let ((inhibit-read-only t))
      (insert (propertize "PREFIX " 'read-only t))
      (let ((start (point)))
        (insert "alpha beta")
        (let ((end (point)))
          (insert (propertize " SUFFIX" 'read-only t))
          (setq-local lispm-desktop-store--field (make-overlay start end (current-buffer) nil t))
          (goto-char (+ start 6))
          (lispm-desktop-store-field-beginning)
          (should (= (point) start))
          (lispm-desktop-store-field-backward-delete)
          (should (= (point) start))
          (lispm-desktop-store-field-backward-kill-word)
          (should (= (point) start))
          (lispm-desktop-store-field-end)
          (should (= (point) (cdr (lispm-desktop-store--field-bounds))))
          (lispm-desktop-store-field-delete)
          (lispm-desktop-store-field-backward-kill-word)
          (should (equal (buffer-substring-no-properties
                          (car (lispm-desktop-store--field-bounds))
                          (cdr (lispm-desktop-store--field-bounds)))
                         "alpha "))
          (goto-char start)
          (lispm-desktop-store-field-kill)
          (should (equal (buffer-string) "PREFIX  SUFFIX")))))))

(ert-deftest lispm-desktop-test-store-background-fail-echo-and-disabled-help ()
  "Closed Store echoes failures, disabled Get shows PATH tooltip, and missing managers warn."
  (let ((lispm-desktop-store--jobs nil)
        (echoed nil)
        (reported nil)
        (job (lispm-desktop-store--make-job
              :id 'demo :item '(demo :kind app :name "Demo") :action 'install :group 'g)))
    (push job lispm-desktop-store--jobs)
    (cl-letf (((symbol-function 'lispm-desktop-store-open-p) (lambda () nil))
              ((symbol-function 'lispm-desktop-console-error) #'ignore)
              ((symbol-function 'lispm-desktop-store--ended-job) #'ignore)
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) echoed))))
      (lispm-desktop-store--fail job "network unreachable")
      (should (member "App Store: could not install Demo — network unreachable" echoed)))
    (cl-letf (((symbol-function 'lispm-desktop-store--find-program) (lambda (_) nil)))
      (should (equal (lispm-desktop-store--disabled-help '(:program "claude"))
                     "Requires claude on PATH")))
    (cl-letf (((symbol-function 'lispm-desktop-needs-brew) (lambda () nil))
              ((symbol-function 'executable-find) (lambda (_) nil))
              ((symbol-function 'lispm-desktop-needs--in-cargo-directory) (lambda (_) nil))
              ((symbol-function 'lispm-desktop-console-report)
               (lambda (_kind _src msg &rest _) (push msg reported))))
      (lispm-desktop-store--warn-missing-managers
       '((demo :kind app :name "Demo" :needs ((program "rg" :for "search" :cargo "ripgrep")))))
      (should (and reported (string-search "neither Homebrew nor Cargo" (car reported)))))))

(ert-deftest lispm-desktop-test-catalog-keywords-and-i18n-search ()
  "Catalog validates `:keywords' and `:i18n', and Store search matches localized fields."
  (let ((valid '(mu4e :kind app :name "Mail" :subtitle "Read mail"
                      :description "An Emacs mail client."
                      :icon "mail" :banner "mail" :about "mail"
                      :author "Author" :license "GPL-3.0-or-later" :category productivity
                      :command mu4e
                      :keywords ("email" "imap")
                      :i18n ((zh-Hans :name "邮件" :subtitle "收发电子邮件"
                                      :description "Emacs 邮件客户端。"
                                      :keywords ("邮箱" "收件箱"))))))
    (should-not (lispm-desktop-catalog-item-problems valid))
    (should (lispm-desktop-catalog-errors
             (lispm-desktop-catalog-item-problems
              (cons 'mu4e (plist-put (copy-sequence (cdr valid)) :keywords '(""))))))
    (should (lispm-desktop-catalog-errors
             (lispm-desktop-catalog-item-problems
              (cons 'mu4e (plist-put (copy-sequence (cdr valid)) :i18n '(("bad" :name "x")))))))
    (let ((lispm-desktop-language 'zh-Hans))
      (should (equal (lispm-desktop-store-item-subtitle valid) "收发电子邮件"))
      (should (equal (lispm-desktop-store-item-description valid) "Emacs 邮件客户端。"))
      (should (eql (lispm-desktop-store--rank valid '("邮件")) 0))
      (should (eql (lispm-desktop-store--rank valid '("邮箱")) 2))
      (should (eql (lispm-desktop-store--rank valid '("imap")) 2)))))

(ert-deftest lispm-desktop-test-tty-non-svg-installer-and-grow-box ()
  "Interactive non-SVG frame uses text chrome, TTY opens Installer, tiled hides grow-box."
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'image-type-available-p) (lambda (type) (not (eq type 'svg)))))
      (should (lispm-desktop-tty-p))))
  (let ((noninteractive t))
    (cl-letf (((symbol-function 'image-type-available-p) (lambda (_) nil)))
      (should-not (lispm-desktop-tty-p))))
  (let ((noninteractive nil)
        (opened nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
              ((symbol-function 'lispm-desktop-app-window-show)
               (lambda (id &rest _) (setq opened id))))
      (lispm-desktop-needs-show)
      (should (eq opened 'installer))))
  (cl-letf (((symbol-function 'windowp) (lambda (_) t))
            ((symbol-function 'window-frame) (lambda (w) w))
            ((symbol-function 'window-parameter) (lambda (_ _) nil))
            ((symbol-function 'lispm-desktop-platinum--movable-p)
             (lambda (f) (eq f 'floating))))
    (should (lispm-desktop-platinum--grow-box-visible-p 'floating))
    (should-not (lispm-desktop-platinum--grow-box-visible-p 'tiled))))

(ert-deftest lispm-desktop-test-standalone-idle-shutdown-lifecycle ()
  "Standalone quit arms idle shutdown when last window closes and cancels when reopened."
  (let ((lispm-desktop-standalone-idle-timeout 30)
        (lispm-desktop-standalone--idle-timer nil)
        (windows '(app-frame))
        (killed nil))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-standalone-started-hidden-p) (lambda () t))
                  ((symbol-function 'lispm-desktop-standalone--screen) (lambda () 'hidden-screen))
                  ((symbol-function 'window-frame) (lambda (_) 'app-frame))
                  ((symbol-function 'frame-parameter)
                   (lambda (f k) (and (eq f 'app-frame) (eq k 'lispm-desktop-app) 'calc)))
                  ((symbol-function 'frame-live-p) (lambda (_) t))
                  ((symbol-function 'frame-visible-p) (lambda (f) (memq f windows)))
                  ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) windows))
                  ((symbol-function 'lispm-desktop-standalone--close)
                   (lambda (f) (setq windows (delq f windows))))
                  ((symbol-function 'lispm-desktop-standalone--launch-processes) #'ignore)
                  ((symbol-function 'lispm-desktop-standalone--dock-wanted) (lambda () 'calc))
                  ((symbol-function 'lispm-desktop-standalone--dock-show) #'ignore)
                  ((symbol-function 'kill-emacs) (lambda (&optional code) (setq killed (or code 0)))))
          (lispm-desktop-standalone-quit)
          (should (timerp lispm-desktop-standalone--idle-timer))
          (setq windows '(app-frame))
          (lispm-desktop-standalone--dock-update)
          (should-not lispm-desktop-standalone--idle-timer)
          (setq windows nil)
          (lispm-desktop-standalone--arm-idle-timer)
          (should (timerp lispm-desktop-standalone--idle-timer))
          (lispm-desktop-standalone--idle-shutdown)
          (should (eql killed 0)))
      (lispm-desktop-standalone--cancel-idle-timer))))

(ert-deftest lispm-desktop-test-setup-routes-auth-cancelled-to-locked ()
  "`lispm-desktop-setup' routes interactive auth cancellation to the locked screen."
  (let ((locked-shown 0)
        (failed-shown 0)
        (lispm-desktop--set-up nil))
    (cl-letf (((symbol-function 'lispm-desktop-setup-start-as) (lambda () 'desktop))
              ((symbol-function 'lispm-desktop--first-start) (lambda () nil))
              ((symbol-function 'lispm-desktop-deps-enable-fast-install) #'ignore)
              ((symbol-function 'lispm-desktop-deps-disable-fast-install) #'ignore)
              ((symbol-function 'lispm-desktop-assistant-close) #'ignore)
              ((symbol-function 'daemonp) (lambda () nil))
              ((symbol-function 'lispm-desktop--setup-desktop)
               (lambda (_)
                 (signal 'lispm-desktop-auth-cancelled '("cancelled"))))
              ((symbol-function 'lispm-desktop-installer-screen-locked)
               (lambda (&rest _) (setq locked-shown (1+ locked-shown))))
              ((symbol-function 'lispm-desktop-installer-screen-fail)
               (lambda (&rest _) (setq failed-shown (1+ failed-shown)))))
      (let ((noninteractive t))
        (should-error (lispm-desktop-setup) :type 'lispm-desktop-auth-cancelled))
      (let ((noninteractive nil))
        (should-not (lispm-desktop-setup))
        (should (= locked-shown 1))
        (should (= failed-shown 0))))))

(defvar corfu-mode)
(defvar corfu-auto)

(ert-deftest lispm-desktop-test-form-excludes-corfu-and-pins-ui-and-agent ()
  "Desktop forms disable Corfu completion popups, exclude `lispm-ui-form-mode'
from `global-corfu-modes', and pin `lispm-ui' 0.14.5 and `lispm' 0.27.0."
  (should (equal (plist-get (cdr (assq 'lispm-ui lispm-desktop-deps)) :version) "0.14.5"))
  (should (equal (plist-get (cdr (assq 'lispm lispm-desktop-deps)) :version) "0.27.0"))
  (should (equal (plist-get (cdr (assq 'lispm-browser lispm-desktop-deps)) :version) "0.5.0"))
  (let ((corfu-mode t)
        (corfu-auto t)
        (completion-at-point-functions (list #'ignore)))
    (cl-letf (((symbol-function 'corfu-mode)
               (lambda (&optional arg)
                 (setq-local corfu-mode (not (and (numberp arg) (< arg 0)))))))
      (with-temp-buffer
        (lispm-desktop-form--layout)
        (should-not corfu-mode)
        (should-not corfu-auto)
        (should-not completion-at-point-functions)))))

(ert-deftest lispm-desktop-test-update-detects-colliding-untracked-files ()
  "A checkout with an unrelated untracked file updates normally, whereas an
untracked file colliding with the incoming release's tree is marked kept
with its target release preserved."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "lisp" work) t)
            (lispm-desktop-test--update-push work "lisp/new-feature.el" "Add new feature")
            (lispm-desktop-test--update-release work "v0.2.0")
            ;; Unrelated runtime files never block updates.
            (with-temp-file (expand-file-name "places.eld" checkout)
              (insert "()\n"))
            (let ((clean-result (lispm-desktop-test--update-check checkout)))
              (should (eq (plist-get clean-result :state) 'update))
              (should (equal (plist-get clean-result :release) "v0.2.0")))
            ;; Colliding untracked target path is detected upfront during check.
            (make-directory (expand-file-name "lisp" checkout) t)
            (with-temp-file (expand-file-name "lisp/new-feature.el" checkout)
              (insert ";; local draft\n"))
            (let ((dirty-result (lispm-desktop-test--update-check checkout)))
              (should (eq (plist-get dirty-result :state) 'kept))
              (should (equal (plist-get dirty-result :reason) "has changes of its own"))
              (should (equal (plist-get dirty-result :release) "v0.2.0"))
              (setq lispm-desktop-update--results (list dirty-result))
              (should (equal (lispm-desktop-update-kept-releases) (list dirty-result)))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-update-dirty-warns-and-spawns-clean-agent ()
  "Dirty checkouts never display as up to date; Software Update warns and
offers Clean, which opens an agent session in the common root and submits
a cleanup prompt."
  (lispm-desktop-test--with-update
    (let* ((kept (list '(:name "LispM Desktop" :directory "/tmp/lispm-home/lispm-desktop/"
                         :state kept :reason "has changes of its own"
                         :release "v0.28.3" :from "1111111aaaa" :to "2222222bbbb")
                       '(:name "LispM Agent" :directory "/tmp/lispm-home/lispm-agent/"
                         :state kept :reason "has commits of its own"
                         :release "v0.26.1" :from "3333333cccc" :to "4444444dddd")))
           (closed nil)
           (activated nil)
           (opened nil)
           (submitted nil)
           (alert-args nil)
           (said nil))
      (setq lispm-desktop-update--checked (current-time)
            lispm-desktop-update--results kept)
      ;; 1. Control Panel status warns instead of claiming LispM is up to date.
      (with-temp-buffer
        (lispm-desktop-settings--update-status)
        (let ((text (buffer-string))
              (labels (delq nil
                            (mapcar (lambda (pos)
                                      (get-text-property pos 'lispm-ui-label))
                                    (number-sequence (point-min) (max (point-min) (1- (point-max))))))))
          (should-not (string-search "up to date" text))
          (should (string-search "Local changes prevent updating; clean them before updating." text))
          (should (string-search "LispM Desktop 0.28.3" text))
          (should (string-search "LispM Agent 0.26.1" text))
          (should (member "Clean…" labels))))
      ;; 2. Update Now offers the caution alert and Clean spawns the agent task.
      (let ((agent-buf (generate-new-buffer " *test-clean-agent*"))
            (lispm-desktop-apps '((editor :name "Emacs"))))
        (unwind-protect
            (cl-letf (((symbol-function 'lispm-desktop-update-check)
                       (lambda (&optional callback)
                         (when callback (funcall callback nil))))
                      ((symbol-function 'run-at-time)
                       (lambda (_secs _repeat fn &rest args)
                         (apply fn args)))
                      ((symbol-function 'lispm-ui-popup-available-p) #'always)
                      ((symbol-function 'lispm-ui-alert)
                       (lambda (icon title buttons &optional detail)
                         (setq alert-args (list icon title buttons detail))
                         'clean))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) said)))
                      ((symbol-function 'lispm-desktop-settings--shown-p)
                       (lambda (panel) (eq panel 'update)))
                      ((symbol-function 'lispm-desktop-app-window-close)
                       (lambda (id) (push id closed)))
                      ((symbol-function 'lispm-desktop-apps-activate)
                       (lambda (app) (push app activated)))
                      ((symbol-function 'lispm-agents-available)
                       (lambda () '((lispm :name "LispM"))))
                      ((symbol-function 'lispm-agents-new)
                       (lambda (agent dir)
                         (setq opened (list agent dir))
                         agent-buf))
                      ((symbol-function 'lispm-agents-submit-to-buffer)
                       (lambda (buf prompt)
                         (setq submitted (list buf prompt)))))
              (lispm-desktop-update-now)
              (should-not (seq-some (lambda (m) (string-search "up to date" m)) said))
              (should (eq (nth 0 alert-args) 'caution))
              (should (equal (nth 1 alert-args)
                             "Local changes prevent updating; clean them before updating."))
              (should (eq (nth 2 (assoc "Clean…" (nth 2 alert-args))) 'default))
              (should (equal closed '(system)))
              (should (equal activated '(editor)))
              (should (equal opened '(lispm "/tmp/lispm-home/")))
              (should (eq (car submitted) agent-buf))
              (should (string-search "LispM Desktop" (cadr submitted)))
              (should (string-search "v0.28.3" (cadr submitted)))
              (should (string-search "LispM Agent" (cadr submitted)))
              (should (string-search "v0.26.1" (cadr submitted)))
              (should (string-search "(lispm-desktop-update-now)" (cadr submitted)))
              ;; 3. Partial updates also disclose skipped dirty checkouts and offer Clean.
              (setq lispm-desktop-update--results
                    (cons '(:name "LispM UI" :directory "/tmp/lispm-home/lispm-ui/"
                            :state update :release "v0.14.3" :from "5555555" :to "6666666"
                            :changes ("Polish forms"))
                          kept)
                    alert-args nil)
              (cl-letf (((symbol-function 'lispm-ui-alert)
                         (lambda (icon title buttons &optional detail)
                           (setq alert-args (list icon title buttons detail))
                           'later))
                        ((symbol-function 'lispm-desktop-update--app) #'ignore))
                (lispm-desktop-update--offer t)
                (should (assoc "Clean…" (nth 2 alert-args)))
                (should (assoc "Restart" (nth 2 alert-args)))
                (should (string-search "Skipped because of local changes" (nth 3 alert-args))))
              ;; 4. Show Log lists blocked checkouts safely even with short hashes.
              (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                (lispm-desktop-update-show-log))
              (with-current-buffer lispm-desktop-update-log-buffer-name
                (should (string-search "Blocked by local changes" (buffer-string)))
                (should (string-search "LispM Desktop 0.28.3  1111111..2222222" (buffer-string))))
              (when (get-buffer lispm-desktop-update-log-buffer-name)
                (kill-buffer lispm-desktop-update-log-buffer-name)))
          (when (buffer-live-p agent-buf)
            (kill-buffer agent-buf)))))))

(ert-deftest lispm-desktop-flymake-echo-shows-full-diagnostic-at-point ()
  "Clicking or echoing on a Flymake diagnostic shows its full explanation."
  (require 'flymake)
  (with-temp-buffer
    (insert "alpha beta gamma")
    (let ((diag (flymake-make-diagnostic
                 (current-buffer) 1 6 :error
                 "Line 1: undefined symbol\nLine 2: check spelling"))
          (echoed nil)
          (log-max 'unset))
      (flymake--highlight-line diag)
      (setq-local flymake-mode t)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq log-max message-log-max
                         echoed (apply #'format fmt args)))))
        (goto-char 3)
        (lispm-desktop-flymake-echo-at-point)
        (should (stringp echoed))
        (should (string-search "Line 1: undefined symbol" echoed))
        (should (string-search "Line 2: check spelling" echoed))
        (should (null log-max))
        ;; Outside diagnostic range: stays quiet.
        (setq echoed nil)
        (goto-char 12)
        (lispm-desktop-flymake-echo-at-point)
        (should (null echoed))
        ;; Disabled flymake-mode: stays quiet even on the range.
        (setq-local flymake-mode nil)
        (goto-char 3)
        (lispm-desktop-flymake-echo-at-point)
        (should (null echoed))))))

(ert-deftest lispm-desktop-flymake-echo-keeps-mouse-set-point-interactive ()
  "Advised with the echo, `mouse-set-point' still gets the click's event."
  (let ((form (interactive-form 'mouse-set-point))
        (advised (advice-member-p #'lispm-desktop-flymake-echo-at-point 'mouse-set-point)))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (insert "alpha beta gamma")
            (switch-to-buffer (current-buffer))
            (goto-char 1)
            (advice-add 'mouse-set-point :after #'lispm-desktop-flymake-echo-at-point)
            (should (equal (interactive-form 'mouse-set-point) form))
            (let ((click `(mouse-1 (,(selected-window) 7 (6 . 0) 0 nil 7 (6 . 0)
                                    nil (0 . 0) (1 . 1)))))
              (call-interactively #'mouse-set-point nil (vector click)))
            (should (= (point) 7))))
      (unless advised
        (advice-remove 'mouse-set-point #'lispm-desktop-flymake-echo-at-point)))))

(ert-deftest lispm-desktop-flymake-prioritize-eldoc-places-flymake-first ()
  "Flymake Eldoc source runs ahead of mode-default Eldoc functions."
  (require 'flymake)
  (require 'eldoc)
  (with-temp-buffer
    (setq-local flymake-mode t)
    (setq-local eldoc-documentation-functions nil)
    (add-hook 'eldoc-documentation-functions #'ignore 0 t)
    (add-hook 'eldoc-documentation-functions #'flymake-eldoc-function 0 t)
    (lispm-desktop-flymake-prioritize-eldoc)
    (let ((fns (seq-filter #'symbolp eldoc-documentation-functions)))
      (should (eq (car fns) 'flymake-eldoc-function)))))

(ert-deftest lispm-desktop-platinum-scroll-ui-clamps-bottom-only ()
  "UI windows clamp downward scroll to keep the last line at bottom; editors do not."
  (require 'lispm-desktop-platinum-scroll)
  (require 'lispm-ui-form)
  (with-temp-buffer
    (emacs-lisp-mode)
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (should-not (lispm-desktop-platinum-scroll-ui-window-p (selected-window)))))
  (let ((buf (lispm-ui-form "Scroll Test" '((name :type text :label "Name")))))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buf)
          (should (lispm-desktop-platinum-scroll-ui-window-p (selected-window)))
          (let ((max-start (lispm-desktop-platinum-scroll--max-start (selected-window))))
            (should (<= max-start (with-current-buffer buf (point-max))))
            (set-window-start (selected-window) (with-current-buffer buf (point-max)) t)
            (lispm-desktop-platinum-scroll--clamp-window (selected-window))
            (should (<= (window-start (selected-window)) max-start))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest lispm-desktop-test-windows-predicate-and-stty ()
  "Native Windows predicate and stty bypass behave as expected."
  (let ((system-type 'windows-nt))
    (should (lispm-desktop-windows-p))
    (let ((args '(buf "shell" "powershell.exe" nil ("-NoLogo"))))
      (should (equal (lispm-desktop-eat-wrap-command-with-stty args) args))))
  (let ((system-type 'darwin))
    (should-not (lispm-desktop-windows-p))))

(ert-deftest lispm-desktop-test-windows-scale-command-skips-convert ()
  "Windows never invokes System32 convert.exe to scale desktop wallpaper."
  (let ((system-type 'windows-nt))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name) (when (equal name "convert") "C:/Windows/System32/convert.exe"))))
      (should-not (lispm-desktop--scale-command "a.png" "b.jpg" 1920 1080)))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name) (when (equal name "magick") "C:/Program Files/ImageMagick/magick.exe"))))
      (should (equal (car (lispm-desktop--scale-command "a.png" "b.jpg" 1920 1080)) "magick")))))

(ert-deftest lispm-desktop-test-windows-needs-disallows-brew ()
  "Homebrew formulae are not auto-installable on Windows and show winget hints."
  (let ((system-type 'windows-nt)
        (need '(program "ripgrep" :brew "ripgrep" :for "searching")))
    (should-not (lispm-desktop-needs-installable-p need))
    (should (equal (lispm-desktop-needs-install-command need) "winget install ripgrep"))))

(ert-deftest lispm-desktop-test-windows-term-target-and-asset ()
  "Terminal module target and asset naming support UCRT/MSVC Windows builds
and reject MSVCRT-only MinGW builds."
  (let ((system-configuration-options "--prefix=/ucrt64"))
    (should (equal (lispm-desktop-term--target "x86_64-w64-mingw32") "x86_64-pc-windows-msvc"))
    (should (equal (lispm-desktop-term--target "aarch64-w64-mingw32") "aarch64-pc-windows-msvc")))
  (should (equal (lispm-desktop-term--target "x86_64-pc-windows-msvc") "x86_64-pc-windows-msvc"))
  (should (equal (lispm-desktop-term--target "aarch64-pc-windows-msvc") "aarch64-pc-windows-msvc"))
  (let ((system-configuration-options "--prefix=/mingw64")
        (system-configuration-features "NATIVE_COMP"))
    (should-not (lispm-desktop-term--target "x86_64-w64-mingw32"))
    (should-not (lispm-desktop-term--target "aarch64-w64-mingw32")))
  (should (equal (lispm-desktop-term--asset "x86_64-pc-windows-msvc")
                 "lispm_desktop_term-x86_64-pc-windows-msvc.dll"))
  (should (equal (lispm-desktop-term--asset "aarch64-pc-windows-msvc")
                 "lispm_desktop_term-aarch64-pc-windows-msvc.dll")))

(ert-deftest lispm-desktop-test-windows-update-needs-installer ()
  "An update changing install.ps1 triggers the installer on Windows without
requiring macOS LispM.app."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-update--desktop-p) #'always)
                    ((symbol-function 'lispm-desktop-update--app) #'ignore))
            (lispm-desktop-test--update-push work "install.ps1" "Update Windows installer")
            (lispm-desktop-test--update-release work "v0.2.0")
            (let ((result (lispm-desktop-test--update-check checkout)))
              (should (plist-get result :app))
              (setq lispm-desktop-update--results (list result))
              (let ((system-type 'windows-nt))
                (should (lispm-desktop-update-needs-installer-p)))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-windows-startup-login-file ()
  "Windows login startup file uses the user's Startup folder under APPDATA."
  (let ((system-type 'windows-nt)
        (process-environment (cons "APPDATA=/tmp/win-appdata" process-environment)))
    (should (equal (lispm-desktop-startup-login-file)
                   (expand-file-name
                    "Microsoft/Windows/Start Menu/Programs/Startup/LispM.vbs"
                    "/tmp/win-appdata")))))

(provide 'lispm-desktop-test-performance-and-lifecycle)
;;; lispm-desktop-test-performance-and-lifecycle.el ends here
