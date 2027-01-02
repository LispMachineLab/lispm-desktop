;;; lispm-desktop-visual-pixels-test.el --- Pixel comparison tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Tiny grayscale and RGBA fixtures exercise the decoder without requiring a graphics
;; display.  The ordinary batch suite also runs the input guards on hosts
;; without ImageMagick.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'lispm-desktop-visual-pixels)

(defun lispm-desktop-visual-pixels-test--fixtures ()
  "Write small reference PNG files in the current temporary directory."
  (pcase-dolist
      (`(,name ,data)
       '(("white.png" "iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAFUlEQVQI12P8////fwYGBgYmBigAAD34BAD1fGs3AAAAAElFTkSuQmCC")
         ("gray.png" "iVBORw0KGgoAAAANSUhEUgAAAAIAAAACAQAAAABazTCJAAAADElEQVQI12M4wHAAAAMEAYHFO6KpAAAAAElFTkSuQmCC")
         ;; Black at (0,0), blue channel decreased by one at (1,1).
         ("edited.png" "iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAGElEQVQI1wXBAQEAAAjDoN3+nRFWQYdKD0jtB/yivL9uAAAAAElFTkSuQmCC")
         ("alpha.png" "iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAFUlEQVQI12P8//9/AwMDAwMTAxQAADcGA4EvD8XxAAAAAElFTkSuQmCC")
         ("small.png" "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVQI12P4DwQACfsD/WMmxY8AAAAASUVORK5CYII=")))
    (lispm-desktop-automation--write-png (base64-decode-string data) name)))

(ert-deftest lispm-desktop-visual-pixels-counts-each-changed-pixel-once ()
  (skip-unless (executable-find "magick"))
  (ert-with-temp-directory default-directory
    (lispm-desktop-visual-pixels-test--fixtures)
    (should (= 0 (lispm-desktop-visual-pixel-count "white.png" "gray.png")))
    (should (= 2 (lispm-desktop-visual-pixel-count "white.png" "edited.png")))
    (should (= 4 (lispm-desktop-visual-pixel-count "white.png" "alpha.png")))
    (should (= 0 (lispm-desktop-visual-pixel-count "white.png" "edited.png" '(0 1 1 1))))
    (should (= 1 (lispm-desktop-visual-pixel-count
                  "white.png" "edited.png" '(1 0 1 2) "diff mask.png")))
    (should (equal '(1 . 2) (lispm-desktop-visual-pixels--size "diff mask.png")))))

(ert-deftest lispm-desktop-visual-pixels-rejects-invalid-inputs ()
  (ert-with-temp-directory default-directory
    (lispm-desktop-visual-pixels-test--fixtures)
    (with-temp-file "garbage.png" (insert "invalid"))
    (dolist (file '("absent.png" "small.png" "garbage.png"))
      (should-error (lispm-desktop-visual-pixel-count "white.png" file)
                    :type 'lispm-desktop-visual-pixel-error))
    (dolist (region '((-1 0 1 1) (0 0 1 0) (1 0 2 2) (0.5 0 1 1) (0 1 2)))
      (should-error (lispm-desktop-visual-pixel-count "white.png" "edited.png" region)
                    :type 'lispm-desktop-visual-pixel-error))
    (should-error (lispm-desktop-visual-pixel-count "white.png" "edited.png" nil "white.png")
                  :type 'lispm-desktop-visual-pixel-error)))

(ert-deftest lispm-desktop-visual-pixels-needs-a-working-decoder ()
  (ert-with-temp-directory default-directory
    (lispm-desktop-visual-pixels-test--fixtures)
    (let ((exec-path nil))
      (should-error (lispm-desktop-visual-pixel-count "white.png" "white.png")
                    :type 'lispm-desktop-visual-pixel-error))
    (when (executable-find "magick")
      (with-temp-file "truncated.png"
        (set-buffer-multibyte nil)
        (insert-file-contents-literally "white.png" nil 0 33))
      (should-error (lispm-desktop-visual-pixel-count "white.png" "truncated.png")
                    :type 'lispm-desktop-visual-pixel-error))))

(provide 'lispm-desktop-visual-pixels-test)
;;; lispm-desktop-visual-pixels-test.el ends here
