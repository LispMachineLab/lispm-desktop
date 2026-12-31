;;; lispm-desktop-browser-address.el --- Single-line address field viewport  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Keep the browser address field on one line with an inner horizontal
;; viewport: elide overflowing tails while unfocused and pan around the
;; cursor while editing without horizontally scrolling the toolbar.

;;; Code:

(require 'subr-x)

(declare-function lispm-desktop-browser--address-window "lispm-desktop-browser" ())

(defvar-local lispm-desktop-browser--address-start nil
  "Marker at the start of the editable address in the address buffer.")

(defvar-local lispm-desktop-browser--field nil
  "Overlay drawing the address as an edit field.")

(defvar-local lispm-desktop-browser--field-left nil
  "Overlay hiding address text scrolled past the field's left edge.")

(defvar-local lispm-desktop-browser--field-right nil
  "Overlay hiding or eliding address text past the field's right edge.")

(defvar-local lispm-desktop-browser--field-scroll 0
  "Character offset of the address field's horizontal viewport.")

(defvar-local lispm-desktop-browser--field-right-margin 12
  "Pixel width reserved on the right of the address field.")

(defvar-local lispm-desktop-browser--prefix-width nil
  "Cached pixel width of the toolbar prefix before the address field.")

(defun lispm-desktop-browser--sanitize-address (uri)
  "Return URI as a single line without CR or LF characters."
  (if (stringp uri) (replace-regexp-in-string "[\r\n]+" "" uri) ""))

(defun lispm-desktop-browser--fit-span (text start end max-pixels measure from-start &optional suffix)
  "Binary-search a fitting boundary in TEXT between START and END for MAX-PIXELS.
When FROM-START is non-nil, return the largest index <= END whose slice from
START (plus SUFFIX) fits; otherwise return the smallest index >= START whose
slice to END fits.  MEASURE computes pixel width."
  (let ((low start) (high end) (tail (or suffix "")))
    (while (< low high)
      (let* ((mid (/ (+ low high (if from-start 1 0)) 2))
             (cand (if from-start
                       (concat (substring text start mid) tail)
                     (substring text mid end))))
        (if (<= (funcall measure cand) max-pixels)
            (if from-start (setq low mid) (setq high mid))
          (if from-start (setq high (1- mid)) (setq low (1+ mid))))))
    (if from-start low high)))

(defun lispm-desktop-browser--string-pixel-width (string &optional buffer)
  "Return the pixel width of STRING, using BUFFER's face remappings when supported."
  (let ((max-args (cdr (func-arity #'string-pixel-width))))
    (if (and buffer (or (eq max-args 'many) (and (integerp max-args) (>= max-args 2))))
        (apply #'string-pixel-width (list string buffer))
      (string-pixel-width string))))

(defun lispm-desktop-browser--viewport (text cursor scroll max-pixels focused face &optional buffer)
  "Return (START . END) character offsets of the visible address slice.
TEXT is the full address, CURSOR and SCROLL are 0-based character offsets,
MAX-PIXELS is the available field width, FOCUSED is non-nil while editing,
and FACE is the field face.  Optional BUFFER provides face remappings."
  (let ((len (length text)))
    (if (or (<= max-pixels 0) (= len 0))
        (cons 0 len)
      (let ((measure (lambda (s)
                       (lispm-desktop-browser--string-pixel-width
                        (propertize s 'face face) buffer))))
        (cond
         ((<= (funcall measure text) max-pixels) (cons 0 len))
         ((not focused)
          (cons 0 (lispm-desktop-browser--fit-span text 0 len max-pixels measure t "…")))
         (t
          (let* ((pos (min (max cursor 0) len))
                 (vs (min (max scroll 0) pos))
                 (ve (lispm-desktop-browser--fit-span text vs len max-pixels measure t)))
            (cond
             ((> pos ve)
              (setq ve pos
                    vs (lispm-desktop-browser--fit-span text 0 ve max-pixels measure nil)))
             ((and (> vs 0) (= ve len))
              (setq vs (lispm-desktop-browser--fit-span text 0 len max-pixels measure nil))))
            (cons vs ve))))))))

(defun lispm-desktop-browser--field-max-pixels (window right-margin)
  "Return available pixel width for address text in WINDOW with RIGHT-MARGIN."
  (when (and window (window-live-p window) lispm-desktop-browser--address-start)
    (let* ((body (window-body-width window t))
           (start (marker-position lispm-desktop-browser--address-start))
           (prefix
            (or (and (eq (window-buffer window) (current-buffer))
                     (car (ignore-errors (window-text-pixel-size window (point-min) start))))
                lispm-desktop-browser--prefix-width
                (let ((s (buffer-substring (point-min) start)))
                  (remove-text-properties 0 (length s) '(read-only nil) s)
                  (lispm-desktop-browser--string-pixel-width s (current-buffer))))))
      (- body prefix right-margin 16))))

(defun lispm-desktop-browser--set-clip-overlay (slot start end &rest props)
  "Move overlay in symbol SLOT to START..END with PROPS, or detach it."
  (let ((ov (symbol-value slot)))
    (if (< start end)
        (progn
          (unless ov
            (setq ov (make-overlay start end nil (eq slot 'lispm-desktop-browser--field-right) nil))
            (set slot ov))
          (move-overlay ov start end)
          (while props
            (overlay-put ov (pop props) (pop props))))
      (when ov (delete-overlay ov)))))

(defun lispm-desktop-browser--sync-field-viewport (&optional window focused face right-margin)
  "Clip the address field in WINDOW to an inner horizontal viewport.
FOCUSED, FACE, and RIGHT-MARGIN default from WINDOW and the current buffer."
  (when-let* ((start-marker lispm-desktop-browser--address-start)
              (start (marker-position start-marker)))
    (let* ((win (or window
                    (lispm-desktop-browser--address-window)
                    (get-buffer-window (current-buffer) t)))
           (is-focused (if window focused (and win (eq (selected-window) win))))
           (field-face (or face (if is-focused 'lispm-ui-field-focused 'lispm-ui-field)))
           (margin (or right-margin lispm-desktop-browser--field-right-margin 12))
           (end (point-max))
           (text (buffer-substring-no-properties start end))
           (max-pixels (lispm-desktop-browser--field-max-pixels win margin))
           (cursor (cond ((not (and win is-focused)) 0)
                         ((eq win (selected-window)) (- (point) start))
                         (t (- (window-point win) start)))))
      (pcase-let ((`(,vs . ,ve)
                   (if (and max-pixels (> max-pixels 0))
                       (lispm-desktop-browser--viewport
                        text cursor lispm-desktop-browser--field-scroll max-pixels
                        is-focused field-face (current-buffer))
                     (cons 0 (length text)))))
        (setq lispm-desktop-browser--field-scroll (if is-focused vs 0))
        (lispm-desktop-browser--set-clip-overlay
         'lispm-desktop-browser--field-left start (+ start vs) 'invisible t 'priority 10)
        (if is-focused
            (lispm-desktop-browser--set-clip-overlay
             'lispm-desktop-browser--field-right (+ start ve) end
             'invisible t 'display nil 'priority 10)
          (lispm-desktop-browser--set-clip-overlay
           'lispm-desktop-browser--field-right (+ start ve) end
           'invisible nil 'display (propertize "…" 'face field-face) 'priority 10))
        (when lispm-desktop-browser--field
          (overlay-put lispm-desktop-browser--field 'help-echo
                       (when (or (> vs 0) (< ve (length text))) text)))
        (when (and win (window-live-p win))
          (set-window-hscroll win 0))))))

(provide 'lispm-desktop-browser-address)
;;; lispm-desktop-browser-address.el ends here
