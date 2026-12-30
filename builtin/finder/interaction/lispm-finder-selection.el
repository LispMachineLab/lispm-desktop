;;; lispm-finder-selection.el --- Finder selection gestures  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Selection is buffer-local and independent of Emacs text regions.  The
;; primary item remains the keyboard focus and the chooser's single result.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'lispm-ui)

(defvar lispm-finder--directory)
(defvar lispm-finder--items)
(defvar lispm-finder--columns)
(defvar lispm-finder--choosing)
(defvar lispm-finder--selected)
(defvar lispm-finder--selected-app)
(defvar lispm-finder--typed)
(defvar lispm-finder--pointer-selection-p)
(defvar lispm-finder--press-event)
(defvar lispm-finder-extra-item-properties)

(declare-function lispm-finder--buffer "lispm-finder" ())
(declare-function lispm-finder--item-position "lispm-finder" (name &optional label))
(declare-function lispm-finder--app "lispm-finder" (name))
(declare-function lispm-finder--drag "lispm-finder" (name))
(declare-function lispm-finder--call-render "lispm-finder" (&rest args))
(declare-function lispm-finder--sync-state-signal "lispm-finder-items" ())
(declare-function lispm-finder-open "lispm-finder" (&optional external))
(declare-function lispm-finder-choose-open-or-confirm "lispm-finder-choose"
                  (&optional double-click))

(defvar-local lispm-finder--selection nil
  "Multiple selected names in display order, including the primary item.
For a single selection only `lispm-finder--selected' is needed.")

(defvar-local lispm-finder--selection-anchor nil
  "Item from which Shift extends and shrinks the selection.")

(defvar-local lispm-finder--first-click nil
  "Window, directory and item of an unmodified first click.")

(defvar-local lispm-finder--cancelled-marquee nil
  "Press position whose pending release must be ignored after Escape.")

(defun lispm-finder--multi-p ()
  "Return non-nil when this buffer accepts multiple file selections."
  (and (stringp lispm-finder--directory) (not lispm-finder--choosing)))

(defun lispm-finder--selection-names ()
  "Return the current buffer's selected names in display order."
  (when lispm-finder--selected
    (or (and (lispm-finder--multi-p) lispm-finder--selection)
        (list lispm-finder--selected))))

(defun lispm-finder--in-display-order (names)
  "Return unique NAMES still present in the folder, in display order."
  (when names
    (let ((wanted (make-hash-table :test #'equal))
          result)
      (dolist (name names)
        (puthash name t wanted))
      (dolist (item lispm-finder--items)
        (when (gethash (car item) wanted)
          (push (car item) result)))
      (nreverse result))))

(defun lispm-finder--reset-input ()
  "Break any prefix search and pending double click."
  (setq lispm-finder--typed nil
        lispm-finder--first-click nil))

(defun lispm-finder--set-selection (primary &optional names anchor)
  "Set focus to PRIMARY, selecting NAMES from ANCHOR.
NAMES is in display order and includes PRIMARY.  Return non-nil when
the visible selection changed.  Navigation handles its own redraw."
  (let* ((multi (and (cdr names) (lispm-finder--multi-p) names))
         (changed (not (and (equal primary lispm-finder--selected)
                            (equal multi lispm-finder--selection)))))
    (setq lispm-finder--selection-anchor (or anchor primary)
          lispm-finder--selection multi
          lispm-finder--selected primary
          lispm-finder--selected-app (lispm-finder--app primary))
    changed))

(defun lispm-finder--restore-selection (primary names)
  "Restore PRIMARY and any surviving NAMES after a directory read."
  (lispm-finder--reset-input)
  (setq lispm-finder--cancelled-marquee nil)
  (let* ((kept (and (lispm-finder--multi-p)
                    (lispm-finder--in-display-order names)))
         (anchor (and (member lispm-finder--selection-anchor kept)
                      lispm-finder--selection-anchor)))
    (lispm-finder--set-selection (or primary (car kept)) kept anchor)))

(defun lispm-finder--select-items (primary &optional names anchor)
  "Select PRIMARY and NAMES from ANCHOR and redraw changed highlights."
  (when (lispm-finder--set-selection primary names anchor)
    (lispm-finder--sync-state-signal)
    (lispm-finder--call-render)))

(defun lispm-finder--select (name)
  "Select only NAME, or nothing when NAME is nil."
  (with-current-buffer (lispm-finder--buffer)
    (lispm-finder--reset-input)
    (lispm-finder--select-items name)))

(defun lispm-finder--extend-to (name)
  "Extend or shrink the selection from the original anchor to NAME."
  (let* ((names (mapcar #'car lispm-finder--items))
         (anchor (or lispm-finder--selection-anchor lispm-finder--selected))
         (start (seq-position names anchor))
         (end (seq-position names name)))
    (if (and (lispm-finder--multi-p) start end)
        (lispm-finder--select-items
         name (seq-subseq names (min start end) (1+ (max start end))) anchor)
      (lispm-finder--select-items name))))

(defun lispm-finder--toggle (name)
  "Toggle NAME and leave keyboard focus on a selected item."
  (let ((old (lispm-finder--selection-names)))
    (if (member name old)
        (let* ((kept (seq-remove (lambda (item) (equal item name)) old))
               (focus (if (equal name lispm-finder--selected)
                          (car (last kept))
                        lispm-finder--selected)))
          (lispm-finder--select-items focus kept))
      (lispm-finder--select-items
       name (lispm-finder--in-display-order (cons name old))))))

(defun lispm-finder-select-all ()
  "Select all visible entries in the current disk directory."
  (interactive)
  (with-current-buffer (lispm-finder--buffer)
    (lispm-finder--reset-input)
    (when (lispm-finder--multi-p)
      (let ((names (mapcar #'car lispm-finder--items)))
        (lispm-finder--select-items
         (or lispm-finder--selected (car names)) names (car names))))))

(defun lispm-finder--keyboard-select (name &optional extend)
  "Select NAME from the keyboard, optionally using EXTEND for a range.
Scrolling can have moved point away even when NAME is already selected."
  (let ((same (equal name lispm-finder--selected)))
    (if extend
        (lispm-finder--extend-to name)
      (lispm-finder--select-items name))
    (when-let* ((same)
                (window (get-buffer-window (current-buffer) t))
                (position (lispm-finder--item-position name)))
      (set-window-point window position))))

(defun lispm-finder--step (step &optional extend)
  "Move focus STEP places, keeping the anchor when EXTEND is non-nil."
  (with-current-buffer (lispm-finder--buffer)
    (lispm-finder--reset-input)
    (when lispm-finder--items
      (let* ((index (cl-position lispm-finder--selected lispm-finder--items
                                 :key #'car :test #'equal))
             (last (1- (length lispm-finder--items)))
             (next (if index (max 0 (min last (+ index step))) 0))
             (name (car (nth next lispm-finder--items))))
        (lispm-finder--keyboard-select name extend)))))

(defun lispm-finder-select-right ()
  "Select the next item."
  (interactive)
  (lispm-finder--step 1))

(defun lispm-finder-select-left ()
  "Select the preceding item."
  (interactive)
  (lispm-finder--step -1))

(defun lispm-finder-select-down ()
  "Select the item below."
  (interactive)
  (lispm-finder--step (with-current-buffer (lispm-finder--buffer) lispm-finder--columns)))

(defun lispm-finder-select-up ()
  "Select the item above."
  (interactive)
  (lispm-finder--step (- (with-current-buffer (lispm-finder--buffer) lispm-finder--columns))))

(defun lispm-finder-extend (direction)
  "Extend the selection in DIRECTION, a shifted arrow key."
  (interactive (list last-command-event))
  (with-current-buffer (lispm-finder--buffer)
    (lispm-finder--step (pcase direction
                          ('S-left -1)
                          ('S-right 1)
                          ('S-up (- lispm-finder--columns))
                          ('S-down lispm-finder--columns))
                        t)))

(defun lispm-finder-type-select ()
  "Select the first item matching the prefix typed in this folder."
  (interactive)
  (with-current-buffer (lispm-finder--buffer)
    (setq lispm-finder--first-click nil
          lispm-finder--typed
          (lispm-ui-frp-type-select-step lispm-finder--typed last-command-event 1.0))
    (let ((text (car lispm-finder--typed)))
      (when-let* ((item (seq-find (lambda (item) (string-prefix-p text (car item) t))
                                  lispm-finder--items)))
        (lispm-finder--keyboard-select (car item))))))

;;;; Pointer targets and marquee

(defun lispm-finder--item-at (event)
  "Return the name hit by mouse EVENT, or nil off an item."
  (let* ((pos (event-start event))
         (window (posn-window pos))
         (point (posn-point pos)))
    (when (and (window-live-p window) (integerp point))
      (with-current-buffer (window-buffer window)
        (when (and (<= (point-min) point) (< point (point-max)))
          (or (get-text-property point 'lispm-finder-item)
              (get-text-property point 'lispm-finder-nearby)
              (seq-some (lambda (prop) (get-text-property point prop))
                        lispm-finder-extra-item-properties)))))))

(defun lispm-finder--item-bounds (window name start end)
  "Return NAME and pixel bounds of its run from START to END in WINDOW."
  (when-let* ((first (posn-at-point start window))
              (last (if (= start (1- end)) first (posn-at-point (1- end) window)))
              (xy (posn-x-y first))
              (size (posn-object-width-height last)))
    (list name (car xy) (cdr xy)
          (+ (car (posn-x-y last)) (car size)) (+ (cdr xy) (cdr size)))))

(defun lispm-finder--marquee-boxes (window)
  "Collect visible icon and label bounds in WINDOW once per drag."
  (let ((start (window-start window))
        (limit (or (window-end window t) (point-max)))
        boxes)
    (while (< start limit)
      (let ((end (next-single-property-change start 'lispm-finder-item nil limit)))
        (when-let* ((name (get-text-property start 'lispm-finder-item))
                    (box (lispm-finder--item-bounds window name start end)))
          (push box boxes))
        (setq start end)))
    boxes))

(defun lispm-finder--marquee-update (boxes from to base)
  "Select BOXES intersecting the rectangle FROM to TO in addition to BASE."
  (let ((left (min (car from) (car to))) (right (max (car from) (car to)))
        (top (min (cdr from) (cdr to))) (bottom (max (cdr from) (cdr to)))
        (hits base))
    (dolist (box boxes)
      (pcase-let ((`(,name ,x1 ,y1 ,x2 ,y2) box))
        (when (and (<= x1 right) (< left x2) (<= y1 bottom) (< top y2))
          (push name hits))))
    (let ((selected (lispm-finder--in-display-order hits)))
      (lispm-finder--select-items (car (last selected)) selected (car selected)))))

(defun lispm-finder--marquee (event)
  "Track a rectangle from blank space at EVENT until release or cancellation."
  (let* ((start (event-start event))
         (window (posn-window start))
         (from (posn-x-y start))
         (before (lispm-finder--selection-names))
         (primary lispm-finder--selected)
         (anchor lispm-finder--selection-anchor)
         (base (and (seq-intersection (event-modifiers event)
                                      '(meta super control shift))
                    before))
         (input (and (memq 'drag (event-modifiers event)) event))
         boxes accepted)
    (unless base (lispm-finder--select-items nil))
    (cl-flet ((preview (end)
                (when (and (eq window (posn-window end)) (posn-x-y end))
                  (unless boxes (setq boxes (lispm-finder--marquee-boxes window)))
                  (lispm-finder--marquee-update boxes from (posn-x-y end) base))))
      (condition-case nil
          (track-mouse
            (setq track-mouse 'dragging)
            (unless input (setq input (lispm-ui-modal-read-event)))
            (while (mouse-movement-p input)
              (preview (event-end (lispm-ui-modal-coalesce-mouse-move input)))
              (setq input (lispm-ui-modal-read-event)))
            (when (and (lispm-ui-modal-mouse-up-p input)
                       (eq window (posn-window (event-end input))))
              (when (or boxes (memq 'drag (event-modifiers input)))
                (preview (event-end input)))
              (setq accepted t)))
        (quit nil)))
    (unless accepted
      ;; A key can abort tracking before the mouse button comes up.
      (setq lispm-finder--cancelled-marquee start)
      (lispm-finder--select-items primary before anchor))))

;;;; Pointer gestures

(defun lispm-finder--press-item (event name)
  "Handle primary EVENT on NAME, collapsing a group only on a plain click."
  (let* ((group (and lispm-finder--selection (member name lispm-finder--selection)))
         (lispm-finder--press-event event)
         (target (list (selected-window) lispm-finder--directory name)))
    (unless group (lispm-finder--select-items name))
    (unless (and (not lispm-finder--choosing)
                 (eq (car-safe event) 'down-mouse-1)
                 (lispm-finder--drag name))
      (when group (lispm-finder--select-items name))
      (setq lispm-finder--first-click target))))

(defun lispm-finder-mouse-select (event)
  "Select the item pressed by EVENT, or start a marquee on blank space."
  (interactive "e")
  (let ((window (posn-window (event-start event)))
        (lispm-finder--pointer-selection-p t))
    (when (window-live-p window)
      (select-window window)
      (lispm-finder--reset-input)
      (deactivate-mark)
      (let ((name (lispm-finder--item-at event))
            (mods (event-modifiers event))
            (cancelled lispm-finder--cancelled-marquee)
            (multi (lispm-finder--multi-p)))
        (setq lispm-finder--cancelled-marquee nil)
        (cond
         ((and (memq 'drag mods) (equal cancelled (event-start event))) nil)
         ((eq (event-basic-type event) 'mouse-3)
          (unless (member name (lispm-finder--selection-names))
            (lispm-finder--select-items name)))
         ((not name)
          (if (and multi (or (memq 'drag mods)
                             (and (memq 'down mods) (called-interactively-p 'any))))
              (lispm-finder--marquee event)
            (lispm-finder--select-items nil)))
         ((memq 'drag mods) nil)
         ((and multi (memq 'shift mods)) (lispm-finder--extend-to name))
         ((and multi (seq-intersection mods '(control meta super)))
          (lispm-finder--toggle name))
         (t (lispm-finder--press-item event name)))))))

(defun lispm-finder-mouse-open (event)
  "Open only when EVENT hits the same item and window as the first click."
  (interactive "e")
  (let ((window (posn-window (event-start event)))
        (name (lispm-finder--item-at event)))
    (when (window-live-p window)
      (select-window window)
      (let ((first lispm-finder--first-click))
        (lispm-finder--reset-input)
        (when (and name (equal name lispm-finder--selected)
                   (equal first (list window lispm-finder--directory name)))
          (if lispm-finder--choosing
              (lispm-finder-choose-open-or-confirm t)
            (lispm-finder-open)))))))

(defun lispm-finder-deselect (&optional event)
  "Clear the selection, optionally in the window clicked by EVENT."
  (interactive)
  (let ((lispm-finder--pointer-selection-p (mouse-event-p event)))
    (when-let* ((lispm-finder--pointer-selection-p)
                (win (posn-window (event-start event)))
                ((window-live-p win)))
      (select-window win))
    (lispm-finder--select nil)))

(defun lispm-finder--bind-selection (map)
  "Bind primary mouse gestures in MAP without creating Emacs regions."
  (dolist (prefix '("" "S-" "s-" "M-" "C-"))
    (dolist (binding '(("down-mouse-1" . lispm-finder-mouse-select)
                       ("mouse-1" . ignore)
                       ("drag-mouse-1" . lispm-finder-mouse-select)
                       ("double-down-mouse-1" . ignore)
                       ("double-mouse-1" . ignore)))
      (keymap-set map (concat prefix "<" (car binding) ">") (cdr binding)))))

(provide 'lispm-finder-selection)
;;; lispm-finder-selection.el ends here
