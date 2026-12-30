;;; lispm-desktop-test-finder-drag.el --- Finder release routing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise the real polling loop.  Replace rendering and physical input,
;; leaving the generic NS window movement and release logic intact.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-desktop-surface)

(defun lispm-desktop-test--drag-script (script &optional press hover)
  "Play SCRIPT of (POINTER EVENT) pairs with optional PRESS and HOVER."
  (let ((pointer '(80 . 60))
        (window (selected-window))
        selected disposed result)
    (with-temp-buffer
      (let ((buffer (current-buffer)))
        (setq-local lispm-desktop--selected 'home)
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buffer))
                  ((symbol-function 'get-buffer-window) (lambda (&rest _) window))
                  ((symbol-function 'lispm-desktop--pointer) (lambda (_) pointer))
                  ((symbol-function 'lispm-desktop--frame-box)
                   (lambda (&rest _) '(0 0 720 640)))
                  ((symbol-function 'lispm-desktop--trash-at-p)
                   (lambda (x _y _) (> x 700)))
                  ((symbol-function 'lispm-desktop--select)
                   (lambda (key) (push key selected)))
                  ((symbol-function 'lispm-desktop--copy-frames)
                   (lambda (&rest _) '(icon . label)))
                  ((symbol-function 'lispm-desktop--place-copy) #'ignore)
                  ((symbol-function 'lispm-ui-popup-dispose)
                   (lambda (frame) (push frame disposed)))
                  ((symbol-function 'lispm-ui-modal-read-event)
                   (lambda (&rest _)
                     (should script)
                     (pcase-let ((`(,xy ,event) (pop script)))
                       (setq pointer xy)
                       event))))
          (setq result
                (if press
                    (lispm-desktop-drag-item "document-32" "file" press hover)
                  (lispm-desktop-drag-to-trash "document-32" "file"))))))
    (should-not script)
    (when selected (should (eq (car selected) 'home)))
    (when disposed (should (equal disposed '(label icon))))
    result))

(ert-deftest lispm-desktop-test-finder-drag-final-sample-required ()
  "Reject a missing final sample, even immediately after Trash hover."
  (dolist (release '((drag-mouse-1 (nil) (nil)) (mouse-1 (nil))))
    (should-not (lispm-desktop-test--drag-script
                 `(((750 . 100) nil) (nil ,release))))
    (should-not (lispm-desktop-test--drag-script
                 `(((750 . 100) nil) ((750 . nil) ,release))))
    (should-not (lispm-desktop-test--drag-script
                 `(((750 . 100) nil) (nil nil) (nil ,release))))
    (should-not (lispm-desktop-test--drag-script
                 `(((750 . 100) nil) ((120 . 100) ,release))))
    (should (lispm-desktop-test--drag-script
             `(((750 . 100) nil) ((750 . 100) ,release))))))

(ert-deftest lispm-desktop-test-finder-drag-primary-only ()
  "A different button or a generic keyboard confirmation cannot discard."
  (dolist (event '((mouse-2 (nil)) (drag-mouse-3 (nil) (nil)) return ?\s
                   escape ?\C-g lispm-ui-touch-cancel))
    (should-not (lispm-desktop-test--drag-script
                 `(((750 . 100) nil) ((750 . 100) ,event)))))
  ;; Keyboard displacement must not shift a genuine release into Trash.
  (should-not (lispm-desktop-test--drag-script
               '(((690 . 100) right) ((690 . 100) (mouse-1 (nil)))))))

(ert-deftest lispm-desktop-test-finder-drag-fast-and-stationary ()
  "Measure motion from the actual press, retaining clicks and cancels."
  (let ((press `(down-mouse-1 (,(selected-window) 1 (80 . 60) 0))))
    (should (eq (lispm-desktop-test--drag-script
                 '(((750 . 100) (drag-mouse-1 (nil) (nil)))) press)
                'trash))
    (should-not (lispm-desktop-test--drag-script
                 '(((83 . 64) (mouse-1 (nil)))) press))
    (should (eq (lispm-desktop-test--drag-script
                 '(((750 . 100) nil) (nil (mouse-1 (nil)))) press)
                'cancel))))

(ert-deftest lispm-desktop-test-finder-drag-target-is-frontmost-text ()
  "Map child pixels into source text only when visible, excluding headers."
  (let* ((window (selected-window))
         (frame (window-frame window))
         (front frame)
         (area 9))
    (cl-letf (((symbol-function 'lispm-desktop--window-at)
               (lambda (&rest _) front))
              ((symbol-function 'lispm-desktop--frame-box)
               (lambda (&rest _) '(120 80 700 600)))
              ((symbol-function 'window-inside-pixel-edges)
               (lambda (_) '(0 10 1000 800)))
              ((symbol-function 'posn-at-x-y)
               (lambda (x y target)
                 (should (eq target frame))
                 (should (equal (cons x y) '(30 . 40)))
                 (list window area '(30 . 20) 0))))
      (should (eql 9 (lispm-desktop--drag-point '(150 . 110) window window)))
      (setq area 'header-line)
      (should-not (lispm-desktop--drag-point '(150 . 110) window window))
      (setq area 9 front 'other)
      (should-not (lispm-desktop--drag-point '(150 . 110) window window)))))

(ert-deftest lispm-desktop-test-finder-drag-current-target-and-genera ()
  "Resolve a folder on release again and advertise iconless desktops."
  (let ((press `(down-mouse-1 (,(selected-window) 1 (80 . 60) 0)))
        (hits '(42 nil)))
    (cl-letf (((symbol-function 'lispm-desktop--drag-point)
               (lambda (&rest _) (pop hits)))
              ((symbol-function 'lispm-desktop-icon-side) (lambda () nil)))
      (should (eq (lispm-desktop-test--drag-script
                   '(((750 . 100) nil) ((750 . 100) (mouse-1 (nil)))) press
                   (lambda (point) (and point "Box")))
                  'miss-no-trash))
      (should-not hits)
      (setq hits '(42 42))
      (should (equal (lispm-desktop-test--drag-script
                      '(((400 . 100) (mouse-1 (nil)))) press
                      (lambda (point) (and point "Box")))
                     "Box")))))

(provide 'lispm-desktop-test-finder-drag)
;;; lispm-desktop-test-finder-drag.el ends here
