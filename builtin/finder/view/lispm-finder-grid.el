;;; lispm-finder-grid.el --- Stable Finder icon grid  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A cell's buffer positions remain valid until the next layout change.
;; Repaint selection with properties only, keeping the same hit geometry.

;;; Code:

(require 'cl-lib)
(require 'lispm-ui)
(require 'lispm-finder-i18n)

(defvar lispm-finder--directory)
(defvar lispm-finder--items)
(defvar lispm-finder--selected)
(defvar lispm-finder--fit-cache)
(defvar lispm-finder--pointer-selection-p)
(defvar lispm-finder-cell-width)
(defvar lispm-finder-icon-size)
(defvar lispm-finder-item-map)
(declare-function lispm-finder--icon "lispm-finder-render" (name selected))
(declare-function lispm-finder--cell-left "lispm-finder-render" (column))
(declare-function lispm-finder--item-plist "lispm-finder-render" (name))
(declare-function lispm-finder--sanitize-label "lispm-finder-render" (name))
(declare-function lispm-finder--icon-name "lispm-finder-items" (directory item))

(cl-defstruct (lispm-finder--cell (:constructor lispm-finder--cell-create))
  "Positions and image key for an entry of the current grid."
  icon image label end)

(defvar-local lispm-finder--grid nil
  "Index of entries by name for the current graphical layout.")

(defvar-local lispm-finder--painted nil
  "Names painted as selected on the last display.")

(defvar-local lispm-finder--painted-focus nil
  "Primary item at the last repaint, even when the set did not change.")

(defun lispm-finder--grid-position (name label)
  "Return NAME's icon or LABEL position in a current graphical layout."
  (when-let* ((lispm-finder--grid)
              (cell (gethash name lispm-finder--grid)))
    (if label (lispm-finder--cell-label cell) (lispm-finder--cell-icon cell))))

(defun lispm-finder--middle-fit (name pixels face)
  "Fit NAME into PIXELS in FACE, keeping space for a number and extension."
  (let ((width (lambda (s) (lispm-ui-text-width s face))))
    (cond
     ((<= (funcall width name) pixels) name)
     ((> (funcall width "…") pixels) "")
     (t
      (let* ((size (length name))
             (ext (file-name-extension name t))
             (tail (+ 3 (length ext)))
             (shorten
              (lambda (n)
                (let ((keep (min (max tail (/ n 2)) (max 0 (1- n)))))
                  (concat (substring name 0 (- n keep))
                          "…" (substring name (- size keep))))))
             (count (lispm-ui-text-bisect
                     (lambda (n) (<= (funcall width (funcall shorten n)) pixels))
                     0 (1- size))))
        (funcall shorten count))))))

(defun lispm-finder--grid-label (name)
  "Return a display label for NAME whose width is independent of selection."
  (let* ((width (- lispm-finder-cell-width 4))
         (key (list 'grid name width (frame-parameter nil 'font)
                    lispm-ui-look lispm-ui-palette-generation)))
    (or (gethash key lispm-finder--fit-cache)
        (progn
          (when (> (hash-table-count lispm-finder--fit-cache) 2048)
            (clrhash lispm-finder--fit-cache))
          (puthash key
                   (lispm-finder--middle-fit (lispm-finder--sanitize-label name)
                                             width 'lispm-finder-label)
                   lispm-finder--fit-cache)))))

(defun lispm-finder--grid-face (selected)
  "Return the item face for SELECTED."
  (if selected 'lispm-finder-label-selected 'lispm-finder-label))

(defun lispm-finder--insert-icon (item column selected)
  "Insert ITEM's icon in COLUMN, darkening it when SELECTED."
  (let* ((name (car item))
         (image (lispm-finder--icon-name lispm-finder--directory item))
         (x (+ (lispm-finder--cell-left column)
               (/ (- lispm-finder-cell-width lispm-finder-icon-size) 2)))
         (margin (propertize (lispm-ui-text-space 6) 'lispm-finder-nearby name
                             'keymap lispm-finder-item-map 'help-echo name)))
    (insert (lispm-ui-text-to (- x 6)) margin)
    (puthash name (lispm-finder--cell-create :icon (point) :image image)
             lispm-finder--grid)
    (insert (apply #'propertize (lispm-finder--icon image selected)
                   (lispm-finder--item-plist name))
            margin)))

(defun lispm-finder--insert-label (name column selected)
  "Insert NAME's label in COLUMN with the face for SELECTED."
  (let* ((cell (gethash name lispm-finder--grid))
         (text (lispm-finder--grid-label name))
         (label (propertize text 'face (lispm-finder--grid-face selected)))
         (x (+ (lispm-finder--cell-left column)
               (/ (- lispm-finder-cell-width (string-pixel-width label)) 2))))
    (insert (lispm-ui-text-to x))
    (setf (lispm-finder--cell-label cell) (point))
    (insert (apply #'propertize label (lispm-finder--item-plist name)))
    (setf (lispm-finder--cell-end cell) (point))))

(defun lispm-finder--name-set (names)
  "Return a set containing NAMES."
  (let ((set (make-hash-table :test #'equal)))
    (dolist (name names set) (puthash name t set))))

(defun lispm-finder--insert-grid (columns names)
  "Draw the current grid with COLUMNS cells per row and NAMES selected."
  (setq lispm-finder--grid (make-hash-table :test #'equal))
  (insert (propertize " " 'display '(space :height (12))) "\n")
  (let ((chosen (lispm-finder--name-set names)))
    (dolist (row (seq-partition lispm-finder--items columns))
      (seq-do-indexed
       (lambda (item column)
         (lispm-finder--insert-icon item column (gethash (car item) chosen)))
       row)
      (insert "\n")
      (seq-do-indexed
       (lambda (item column)
         (lispm-finder--insert-label (car item) column (gethash (car item) chosen)))
       row)
      (insert "\n" (propertize " " 'display '(space :height (14))) "\n"))))

(defun lispm-finder--paint-cell (name selected)
  "Update NAME's image and label to reflect SELECTED."
  (when-let* ((cell (gethash name lispm-finder--grid))
              (pos (lispm-finder--cell-icon cell))
              (image (lispm-finder--icon (lispm-finder--cell-image cell) selected)))
    (put-text-property pos (1+ pos) 'display (get-text-property 0 'display image))
    (put-text-property (lispm-finder--cell-label cell) (lispm-finder--cell-end cell)
                       'face (lispm-finder--grid-face selected))))

(defun lispm-finder--repaint-selection (window names)
  "Update only changed highlights in WINDOW and follow keyboard focus in NAMES."
  (unless (equal names lispm-finder--painted)
    (let ((old (lispm-finder--name-set lispm-finder--painted))
          (new (lispm-finder--name-set names)))
      (with-silent-modifications
        (dolist (name lispm-finder--painted)
          (unless (gethash name new) (lispm-finder--paint-cell name nil)))
        (dolist (name names)
          (unless (gethash name old) (lispm-finder--paint-cell name t))))))
  ;; Deselecting with Escape, like a blank click, keeps the visible rows.
  (when-let* (((not lispm-finder--pointer-selection-p))
              ((not (equal lispm-finder--painted-focus lispm-finder--selected)))
              (pos (lispm-finder--grid-position lispm-finder--selected nil)))
    (set-window-point window pos)))

(provide 'lispm-finder-grid)
;;; lispm-finder-grid.el ends here
