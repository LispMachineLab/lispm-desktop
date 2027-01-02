;; -*- lexical-binding: t; -*-
;;; lispm-desktop-scene-test.el --- Standalone drawing tests

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'lispm-desktop-scene-surface)
(require 'lispm-desktop-scene-geometry)

(ert-deftest lispm-desktop-scene-closed-data ()
  "Layout, paint order and outlines survive the loss of the originating buffer."
  (ert-with-temp-directory dir
    (let* ((file (expand-file-name "scene.sexp" dir))
           (scene '(scene 1 20 18
                          (rect 0 0 20 18 "#FFFFFF")
                          (group "home" (circle 10 9 7 "#FF0000")
                                 (label "中<&>" "#000000" 0 0 "M8 5H12V13H8Z")))))
      (with-temp-buffer
        (let ((print-level 1) (print-length 2))
          (lispm-desktop-scene-write scene file)))
      (should (equal scene (lispm-desktop-scene-read file)))
      (let ((svg (lispm-desktop-scene-svg (lispm-desktop-scene-read file))))
        (should (string-match-p "中&lt;&amp;&gt;" svg))
        (should (string-match-p "<rect .*<g id=\"home\"><circle .*<path " svg))
        (should-not (string-match-p "<text\\|font-\\|href=" svg))))))

(ert-deftest lispm-desktop-scene-refuses-open-data ()
  "Fail explicitly on external resources, unknown operators and incomplete labels."
  (dolist (node '((image "file.svg") (eval (error "unexpected evaluation"))
                  (sprite 0 0 16 16 "not a PNG")
                  (rect 0 0 5 5 "url(#palette)") (circle 2 2 0 "#000000")
                  (label "unresolved" "#000000" 0 0)
                  (label "broken" "#000000" 0 0 "MZZZZ")
                  (path "M1 2L" "none" "#FF0000" 3)
                  (path "M1 2L3 4ZL" "#FFFFFF" "none" 1)
                  (path "M 1 1\"/>" "none" "#000000" 2)
                  (group "x" (group "x" (rect 1 1 2 2 "#000000")))))
    (should-error (lispm-desktop-scene-svg (list 'scene 1 8 8 node))
                  :type 'lispm-desktop-scene-error))
  (dolist (scene '((scene 2 8 8 (rect 0 0 1 1 "#000000"))
                   (scene 1 0 8 (rect 0 0 1 1 "#000000")) (scene 1 8 8)))
    (should-error (lispm-desktop-scene-svg scene) :type 'lispm-desktop-scene-error)))

(ert-deftest lispm-desktop-scene-single-form ()
  "Extra forms and truncated input must fail before rasterization."
  (ert-with-temp-directory dir
    (let ((file (expand-file-name "scene.sexp" dir)))
      (dolist (bad '("(scene 1" "(scene 1 2 2 (rect 0 0 2 2 \"#000000\")) ()"))
        (with-temp-file file (insert bad))
        (should-error (lispm-desktop-scene-read file) :type 'lispm-desktop-scene-error)))))

(ert-deftest lispm-desktop-scene-surface-incomplete ()
  "Reject artwork that cannot be closed over its visible elements."
  (let* ((svg (concat "<svg width=\"40\" height=\"50\" viewBox=\"0 0 40 50\">"
                      "<rect width=\"40\" height=\"50\" fill=\"#000000\"/>"))
         (hits '((home 4 0 36 50))))
    (should-error (lispm-desktop-scene-surface (concat svg "</svg>") hits)
                  :type 'lispm-desktop-scene-error)
    (should
     (equal
      (should-error
       (lispm-desktop-scene-surface
        (concat svg "<svg x=\"4\" y=\"0\" width=\"32\" height=\"32\">"
                "<image href=\"other.png\"/></svg>"
                "<rect x=\"4\" y=\"36\" width=\"32\" height=\"14\" fill=\"#FFFFFF\"/>"
                "<text x=\"20\" y=\"46\" fill=\"#000000\">Home</text></svg>") hits)
       :type 'lispm-desktop-scene-error)
      '(lispm-desktop-scene-error "Dependent icon element" image)))))

(ert-deftest lispm-desktop-scene-boundary-extrema ()
  "Measure the curve, including interior extrema, before any clipping."
  (let ((bounds (lispm-desktop-scene-ink-bounds
                 '(label "test" "#000000" 40 50
                         "M0 0 C0 -40 20 -40 20 0 Q10 20 0 0 Z M-800 -900"))))
    (should (cl-every #'identity (cl-mapcar #'= bounds '(40 20 60 60)))))
  (should-error (lispm-desktop-scene-ink-bounds '(label "bad" "#000000" 0 0 "M2 3Z"))
                :type 'lispm-desktop-scene-error))

(ert-deftest lispm-desktop-scene-alignment-errors ()
  "Test a one-pixel spill and independent center and baseline regressions."
  (let ((box '(rect 0 0 100 30 "#FFFFFF")))
    (cl-flet ((check (x base d)
                (lispm-desktop-scene-check-label
                 (list 'label "demo" "#000000" x base d)
                 box :align 'center :tolerance 1 :baseline 21)))
      (should (check 50 21 "M-50 0V-12H50V0Z"))
      (should (eq 'overflow (cadr (should-error (check 50 21 "M-50 0V-12H51V0Z")))))
      (should (eq 'alignment (cadr (should-error (check 52 21 "M-10 0V-12H10V0Z")))))
      (should (eq 'baseline (cadr (should-error (check 50 22 "M-10 0V-12H10V0Z"))))))))

(ert-deftest lispm-desktop-scene-font-overflow ()
  "Shape identical text at two sizes, then test only the captured data."
  (skip-unless (executable-find "rsvg-convert"))
  (let ((box '(rect 0 0 100 120 "#FFFFFF")))
    (cl-flet ((freeze (size)
                (lispm-desktop-scene-surface--label
                 `(text ((x . "50") (y . "86") (fill . "#000000")
                         (font-size . ,size) (font-family . "monospace")
                         (text-anchor . "middle")) "LispM UI"))))
      (let ((small (freeze "12")) (large (freeze "36")))
        (should (lispm-desktop-scene-check-label small box :align 'center :tolerance 2))
        (should (eq 'overflow
                    (cadr (should-error (lispm-desktop-scene-check-label large box)
                                        :type 'lispm-desktop-scene-layout-error))))))))


(ert-deftest lispm-desktop-scene-paint-order ()
  "Probe the ink of every primitive without a reference screenshot."
  (skip-unless (and (executable-find "rsvg-convert") (executable-find "magick")))
  (let* ((dot (lispm-desktop-scene-png '(scene 1 2 2 (rect 0 0 2 2 "#00FF00"))))
         (scene `(scene 1 20 8
                        (rect 0 0 20 8 "#FFFFFF")
                        (group "ring" (circle 4 4 3 "#FF0000")
                               (sprite 3 3 2 2 ,(base64-encode-string dot t)))
                        (label "I" "#000000" 0 0 "M9 1H11V7H9Z")
                        (path "M16 1V7" "none" "#0000FF" 2)))
         (coding-system-for-read 'no-conversion)
         (coding-system-for-write 'no-conversion))
    (dolist (prefix (list (substring dot 0 24) (substring dot 0 -12)
                          (concat (substring dot 0 33) (substring dot -12))))
      (should-error
       (lispm-desktop-scene-svg
        (list 'scene 1 2 2 (list 'sprite 0 0 2 2 (base64-encode-string prefix t))))
       :type 'lispm-desktop-scene-error))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (lispm-desktop-scene-png scene))
      (should (eql 0 (call-process-region (point-min) (point-max) "magick" t t nil
                                          "PNG:-" "-depth" "8" "RGB:-")))
      (should (= (buffer-size) (* 20 8 3)))
      (cl-flet ((pixel (x)
                  (let ((pos (1+ (* 3 (+ x (* 20 4))))))
                    (string-to-list (buffer-substring pos (+ pos 3))))))
        (should (equal (pixel 0) '(255 255 255)))
        (should (equal (pixel 2) '(255 0 0)))
        (should (equal (pixel 4) '(0 255 0)))
        (should (equal (pixel 9) '(0 0 0)))
        (should (equal (pixel 16) '(0 0 255)))))))

(provide 'lispm-desktop-scene-test)
;;; lispm-desktop-scene-test.el ends here
