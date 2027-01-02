;;; lispm-desktop-visual-pixels.el --- Compare desktop screenshots  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; ImageMagick 7 decodes the PNGs locally.  A binary mask records each
;; changed pixel once, even for changes spanning several color channels.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-desktop-automation)

(define-error 'lispm-desktop-visual-pixel-error "Screenshot comparison failed")

(defun lispm-desktop-visual-pixels--path (file)
  "Return the absolute name of local FILE."
  (unless (and (stringp file) (not (file-remote-p (expand-file-name file))))
    (signal 'lispm-desktop-visual-pixel-error (list 'nonlocal-path file)))
  (expand-file-name file))

(defun lispm-desktop-visual-pixels--size (file)
  "Read the dimensions of a PNG FILE."
  (unless (and (file-regular-p file) (file-readable-p file))
    (signal 'lispm-desktop-visual-pixel-error (list 'unreadable file)))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 33)
    (or (lispm-desktop-automation-png-dimensions (buffer-string))
        (signal 'lispm-desktop-visual-pixel-error (list 'invalid-png file)))))

(defun lispm-desktop-visual-pixels--crop (region size)
  "Return crop arguments for REGION within SIZE, a width and height pair."
  (pcase region
    ('nil nil)
    (`(,(and x (pred natnump)) ,(and y (pred natnump))
       ,(and w (pred natnump) (pred (< 0))) ,(and h (pred natnump) (pred (< 0))))
     (if (and (<= (+ x w) (car size)) (<= (+ y h) (cdr size)))
         (list "-crop" (format "%dx%d+%d+%d" w h x y) "+repage")
       (signal 'lispm-desktop-visual-pixel-error (list 'out-of-bounds region size))))
    (_ (signal 'lispm-desktop-visual-pixel-error (list 'invalid-region region)))))

(defun lispm-desktop-visual-pixels--mask (expected actual crop diff)
  "Return arguments comparing EXPECTED to ACTUAL with CROP and optional DIFF."
  ;; ImageMagick can weight AE by opacity.  Compare each channel as a
  ;; grayscale image so even a one-step alpha change counts as one pixel.
  (append
   (list "-regard-warnings" (concat "PNG:" expected) (concat "PNG:" actual)
         "+repage")
   crop
   '("-colorspace" "sRGB" "-alpha" "on" "-channel" "RGBA" "-separate" "+channel")
   (cl-loop for i below 4
            append (list "(" "-clone" (format "%d,%d" i (+ 4 i))
                         "-compose" "difference" "-composite" ")"))
   '("-delete" "0-7" "-evaluate-sequence" "max" "-threshold" "0")
   (when diff (list "-write" (concat "PNG:" diff)))
   '("-precision" "20" "-format" "%[fx:round(mean*w*h)]" "info:")))

(defun lispm-desktop-visual-pixel-count (expected actual &optional region diff)
  "Count changed pixels between local PNG files EXPECTED and ACTUAL.
Both images must have the same dimensions.  REGION, if supplied, is
\(X Y WIDTH HEIGHT) in physical pixels.  Write the mask to DIFF when
provided, with changed pixels white and unchanged pixels black.
Signal `lispm-desktop-visual-pixel-error' on invalid input or tool failure."
  (let* ((before (lispm-desktop-visual-pixels--path expected))
         (after (lispm-desktop-visual-pixels--path actual))
         (output (and diff (lispm-desktop-visual-pixels--path diff)))
         (size (lispm-desktop-visual-pixels--size before))
         (other (lispm-desktop-visual-pixels--size after))
         (crop (lispm-desktop-visual-pixels--crop region size))
         (program (executable-find "magick")))
    (unless (equal size other)
      (signal 'lispm-desktop-visual-pixel-error (list 'size-mismatch size other)))
    (when (and output (or (file-equal-p output before) (file-equal-p output after)))
      (signal 'lispm-desktop-visual-pixel-error (list 'would-overwrite-input output)))
    (unless program
      (signal 'lispm-desktop-visual-pixel-error '(missing-program "magick")))
    (with-temp-buffer
      (let* ((args (lispm-desktop-visual-pixels--mask before after crop output))
             (status (apply #'call-process program nil '(t t) nil args))
             (result (string-trim (buffer-string))))
        (unless (and (eql status 0) (string-match-p "\\`[0-9]+\\'" result))
          (signal 'lispm-desktop-visual-pixel-error (list 'magick status result)))
        (string-to-number result)))))

(provide 'lispm-desktop-visual-pixels)
;;; lispm-desktop-visual-pixels.el ends here
