;; -*- lexical-binding: t; -*-
;;; lispm-desktop-visual-scene.el --- Guide scene assertions and replay

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'lispm-desktop-scene-surface)
(require 'lispm-desktop-scene-geometry)
(require 'lispm-desktop-visual)

(defvar lispm-desktop--image)
(defvar lispm-desktop--hits)

(defun lispm-desktop-visual-scene--labels (scene)
  "Require every caption to fit its box and share a baseline offset."
  (let (offset)
    (pcase-dolist (`(group ,id ,_ ,box ,label)
                   (seq-filter (lambda (node) (eq (car node) 'group)) (nthcdr 4 scene)))
      (ert-info ((format "Desktop icon %s" id))
        (let ((top (nth 2 box)))
          (unless offset (setq offset (- (nth 4 label) top)))
          (lispm-desktop-scene-check-label label box :align 'center :tolerance 2
                                           :baseline (+ top offset))
          (lispm-desktop-scene-check-label
           label (list 'rect 0 0 (nth 2 scene) (nth 3 scene) "none")))))))

(defun lispm-desktop-visual-scene--surrounds (points x y w bottom)
  "Require the line through POINTS to cross all four sides of the target."
  (let ((cx (+ x (/ w 2))) (cy (/ (+ y bottom) 2))
        left right above below)
    (pcase-dolist (`(,px ,py) points)
      (when (< (abs (- py cy)) 8)
        (when (< px x) (setq left t))
        (when (> px (+ x w)) (setq right t)))
      (when (< (abs (- px cx)) 8)
        (when (< py y) (setq above t))
        (when (> py bottom) (setq below t))))
    (and left right above below)))

(defun lispm-desktop-visual-scene-ring (scene target)
  "Check the drawn red loop surrounds TARGET using only SCENE data."
  (let ((group (seq-find (lambda (node) (and (eq (car node) 'group)
                                             (equal (cadr node) target)))
                         (nthcdr 4 scene))))
    (pcase (list group (car (last scene)))
      (`((group ,_ (sprite ,x ,y ,w ,_ ,_) (rect ,_ ,top ,_ ,h ,_) (label . ,_))
         (path ,d "none" "#DD0000" 3))
       (let* ((points (mapcar (lambda (p) (mapcar #'string-to-number (split-string p)))
                              (split-string d "[ML]" t)))
              (xs (mapcar #'car points))
              (ys (mapcar #'cadr points))
              (left (apply #'min xs)) (right (apply #'max xs))
              (above (apply #'min ys)) (below (apply #'max ys)))
         (unless (and (lispm-desktop-visual-scene--surrounds points x y w (+ top h))
                      (< (abs (- (+ left right) (+ x x w))) 16)
                      (< (abs (- (+ above below) (+ y top h))) 16))
           (signal 'lispm-desktop-visual-error (list "Wrong ring target" target)))))
      (_ (signal 'lispm-desktop-visual-error (list "Missing red ring" target))))))

(defun lispm-desktop-visual-scene--replay (scene source)
  "Verify SCENE reproduces the displayed SOURCE drawing in a clean process."
  (let* ((reference (lispm-desktop-scene--convert source "png"))
         (dir (make-temp-file "lispm-scene-" t))
         (default-directory (file-name-as-directory dir))
         (process-environment (copy-sequence process-environment))
         (emacs (expand-file-name invocation-name invocation-directory)))
    (unwind-protect
        (progn
          (copy-file (locate-library "lispm-desktop-scene.el") "render.el")
          (lispm-desktop-scene-write scene "desktop.sexp")
          (should (equal scene (lispm-desktop-scene-read "desktop.sexp")))
          (setenv "HOME" dir)
          (setenv "DISPLAY" nil)
          (setenv "WAYLAND_DISPLAY" nil)
          (setenv "EMACSLOADPATH" nil)
          (with-temp-file "fonts.conf" (insert "<fontconfig/>"))
          (setenv "FONTCONFIG_FILE" (expand-file-name "fonts.conf"))
          (with-temp-buffer
            (let ((status (call-process emacs nil t nil "-Q" "--batch" "-l" "./render.el"
                                        "-f" "lispm-desktop-scene-batch" "desktop.sexp" "render.png")))
              (ert-info ((buffer-string)) (should (eql status 0)))))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally "render.png" nil 0 33)
            (should (equal (lispm-desktop-automation-png-dimensions (buffer-string))
                           (cons (nth 2 scene) (nth 3 scene)))))
          (let ((coding-system-for-write 'no-conversion))
            (write-region reference nil "source.png" nil 'silent))
          ;; Rounding a translucent icon through an 8-bit sprite can change
          ;; a channel by one.  Test fidelity only at the renderer boundary.
          (with-temp-buffer
            (should (eql 0 (call-process "magick" nil t nil "source.png" "render.png"
                                         "-compose" "difference" "-composite"
                                         "-format" "%[fx:round(255*maxima)]" "info:")))
            (should (member (buffer-string) '("0" "1")))))
      (delete-directory dir t))))

(defun lispm-desktop-visual-scene-drawing (screen)
  "Copy SCREEN's displayed drawing and hit regions without processing events."
  (with-current-buffer (window-buffer (frame-selected-window screen))
    (let ((svg (plist-get (cdr lispm-desktop--image) :data)))
      (should (stringp svg))
      (list (substring-no-properties svg) (copy-tree lispm-desktop--hits)))))

(defun lispm-desktop-visual-scene-check (drawing target &optional previous)
  "Check TARGET and PREVIOUS against the captured DRAWING, after teardown."
  (let ((scene (apply #'lispm-desktop-scene-surface drawing)))
    (lispm-desktop-visual-scene--labels scene)
    (lispm-desktop-visual-scene-ring scene target)
    (if previous
        (progn
          (should (equal (butlast previous) (butlast scene)))
          (should-error (lispm-desktop-visual-scene-ring previous target)
                        :type 'lispm-desktop-visual-error))
      (should-error (lispm-desktop-visual-scene-ring (butlast scene) target)
                    :type 'lispm-desktop-visual-error)
      ;; A diagonal with the same bounding box is not a ring.
      (let* ((d (cadr (car (last scene))))
             (points (mapcar (lambda (p) (mapcar #'string-to-number (split-string p)))
                             (split-string d "[ML]" t)))
             (xs (mapcar #'car points)) (ys (mapcar #'cadr points))
             (line (format "M%s %s L%s %s" (apply #'min xs) (apply #'min ys)
                           (apply #'max xs) (apply #'max ys))))
        (should-error
         (lispm-desktop-visual-scene-ring
          (append (butlast scene) (list (list 'path line "none" "#DD0000" 3))) target)
         :type 'lispm-desktop-visual-error))
      (lispm-desktop-visual-scene--replay scene (car drawing)))
    scene))

(provide 'lispm-desktop-visual-scene)
;;; lispm-desktop-visual-scene.el ends here
