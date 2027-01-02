;; -*- lexical-binding: t; -*-
;;; lispm-desktop-scene-geometry.el --- Bounds of outlined scene labels

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Measure the painted curves in scene coordinates.  Layout and clipping
;; checks need no font metrics or access to the original display.

;;; Code:

(require 'cl-lib)
(require 'lispm-desktop-scene)

(defun lispm-desktop-scene--turns (a b c)
  "Find roots of A*u^2 + 2*B*u + C where the derivative changes sign."
  (if (zerop a)
      (unless (zerop b) (list (/ (- c) (* 2.0 b))))
    (let ((disc (- (* b b) (* a c))))
      (when (> disc 0)
        ;; Use the product of roots for the smaller root to avoid cancellation.
        (let ((q (- (- b) (* (if (< b 0) -1 1) (sqrt disc)))))
          (list (/ q a) (/ c q)))))))

(defun lispm-desktop-scene--axis-extrema (start end control1 control2)
  "Return START, END and interior extrema on one Bézier axis.
CONTROL1 and CONTROL2 are nil for lines, CONTROL2 alone for quadratics."
  (let ((limits (list start end)))
    (when control1
      ;; Power basis: start + c*u + b*u^2 + a*u^3.
      (let* ((d1 (- control1 start))
             (d2 (- (or control2 end) control1))
             (a (if control2 (+ d1 (* -2 d2) (- end control2)) 0))
             (b (* (if control2 3 1) (- d2 d1)))
             (c (* (if control2 3 2) d1)))
        (dolist (u (lispm-desktop-scene--turns (* 3 a) b c))
          (when (< 0 u 1)
            (push (+ start (* u (+ c (* u (+ b (* u a)))))) limits)))))
    limits))

(defun lispm-desktop-scene-ink-bounds (label)
  "Return (LEFT TOP RIGHT BOTTOM) for LABEL including its baseline offset.
Use the true extrema of the glyph outlines, ignoring unpainted moves."
  (pcase label
    (`(label ,(pred stringp) ,ink ,anchor ,baseline . ,outlines)
     (unless (and (consp outlines) (proper-list-p outlines)
                  (not (equal (lispm-desktop-scene--colour ink) "none")))
       (signal 'lispm-desktop-scene-error '(empty-label)))
     (lispm-desktop-scene--coordinate anchor)
     (lispm-desktop-scene--coordinate baseline)
     (let (left top right bottom)
       (dolist (path outlines)
         (let (x y start-x start-y painted)
           (cl-labels
               ((draw (nx ny &optional x1 y1 x2 y2)
                  (unless (and (= x nx (or x1 x) (or x2 x))
                               (= y ny (or y1 y) (or y2 y)))
                    (let ((xs (lispm-desktop-scene--axis-extrema x nx x1 x2))
                          (ys (lispm-desktop-scene--axis-extrema y ny y1 y2)))
                      (setq left (apply #'min (or left x) xs)
                            top (apply #'min (or top y) ys)
                            right (apply #'max (or right x) xs)
                            bottom (apply #'max (or bottom y) ys)
                            painted t)))
                  (setq x nx y ny)))
             (dolist (command (lispm-desktop-scene--commands path))
               (pcase command
                 (`(?M ,a ,b) (setq x a y b start-x a start-y b))
                 (`(?L ,a ,b) (draw a b))
                 (`(?H ,a) (draw a y))
                 (`(?V ,b) (draw x b))
                 (`(?Q ,a ,b ,c ,d) (draw c d a b))
                 (`(?C ,a ,b ,c ,d ,e ,f) (draw e f a b c d))
                 ;; A closing chord cannot extend beyond the endpoints.
                 ('(?Z) (setq x start-x y start-y))
                 (_ (signal 'lispm-desktop-scene-error (list 'command command))))))
           (unless painted (signal 'lispm-desktop-scene-error '(empty-outline)))))
       (list (+ anchor left) (+ baseline top) (+ anchor right) (+ baseline bottom))))
    (_ (signal 'lispm-desktop-scene-error '(label)))))

(define-error 'lispm-desktop-scene-layout-error "Scene layout mismatch"
  'lispm-desktop-scene-error)

(cl-defun lispm-desktop-scene-check-label (label rect &key align baseline (tolerance 0))
  "Require LABEL's unclipped ink to fit in RECT.
For ALIGN compare the left, center or right of the ink with RECT,
allowing TOLERANCE pixels for optical side bearings.  BASELINE is an
optional exact Y coordinate.  TOLERANCE never excuses overflow."
  (pcase-let* ((`(rect ,x ,y ,width ,height ,_) rect)
               (`(label ,text ,_ ,_ ,base . ,_) label)
               (`(,l ,top ,r ,bottom) (lispm-desktop-scene-ink-bounds label))
               (dx (pcase-exhaustive align
                     ('nil 0) ('left (- l x)) ('right (- r x width))
                     ('center (/ (- (+ l r) (+ x x width)) 2.0)))))
    (unless (and (<= x l r (+ x width)) (<= y top bottom (+ y height)))
      (signal 'lispm-desktop-scene-layout-error
              (list 'overflow text (list l top r bottom) rect)))
    (when (> (abs dx) tolerance)
      (signal 'lispm-desktop-scene-layout-error (list 'alignment text align dx)))
    (when (and baseline (/= base baseline))
      (signal 'lispm-desktop-scene-layout-error (list 'baseline text base baseline)))
    t))

(provide 'lispm-desktop-scene-geometry)
;;; lispm-desktop-scene-geometry.el ends here
