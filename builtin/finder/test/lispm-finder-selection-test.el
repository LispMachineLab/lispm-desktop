;;; lispm-finder-selection-test.el --- Finder selection regressions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Use a live window with synthetic events to exercise Finder's item and
;; background keymaps without a mouse, a desktop host or a system clipboard.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-finder)

(defmacro lispm-finder-selection-test--with-grid (&rest body)
  "Run BODY on four items at positions 1 to 4, a margin at 5 and blank at 6."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (with-temp-buffer
       (set-window-buffer (selected-window) (current-buffer))
       (lispm-finder-mode)
       (setq lispm-finder--items '(("Alpha") ("Beta") ("Delta") ("Echo"))
             lispm-finder--directory temporary-file-directory
             lispm-finder--columns 2)
       (let ((inhibit-read-only t))
         (dolist (item lispm-finder--items)
           (insert (apply #'propertize "x" (lispm-finder--item-plist (car item)))))
         (insert (propertize " " 'lispm-finder-nearby "Alpha"
                             'keymap lispm-finder-item-map) " "))
       (let ((lispm-finder-folders '((apps :items ignore)))
             (lispm-finder-render-function #'ignore)
             (lispm-finder-drag-to-trash-function nil)
             (lispm-finder-drag-function nil))
         ,@body))))

(defun lispm-finder-selection-test--event (type point &optional xy)
  "Return an event of TYPE at buffer POINT and optional pixel position XY."
  (list type (list (selected-window) point (or xy '(10 . 20)) 1)))

(defun lispm-finder-selection-test--click (type point)
  "Run the bound pointer command for TYPE at POINT."
  (let ((binding (key-binding (vector type) nil nil point)))
    (should (memq binding '(lispm-finder-mouse-select lispm-finder-mouse-open)))
    (funcall binding (lispm-finder-selection-test--event type point))))

(defun lispm-finder-selection-test--type (text)
  "Type TEXT into Finder's current prefix search."
  (dolist (character (string-to-list text))
    (let ((last-command-event character))
      (lispm-finder-type-select))))

(ert-deftest lispm-finder-selection-test-modified-keys-do-not-select-text ()
  (lispm-finder-selection-test--with-grid
    (dolist (at '(1 6))
      (dolist (prefix '("S-" "M-" "C-" "s-"))
        (should (eq (key-binding (kbd (concat prefix "<down-mouse-1>")) nil nil at)
                    #'lispm-finder-mouse-select))
        (should (eq (key-binding (kbd (concat prefix "<mouse-1>")) nil nil at)
                    #'ignore))
        (should (eq (key-binding (kbd (concat prefix "<drag-mouse-1>")) nil nil at)
                    #'lispm-finder-mouse-select))))
    (let ((transient-mark-mode t))
      (push-mark (point-min) t t)
      (lispm-finder-selection-test--click 'S-down-mouse-1 1)
      (should-not mark-active))))

(ert-deftest lispm-finder-selection-test-range-shrinks-and-reverses ()
  (lispm-finder-selection-test--with-grid
    (lispm-finder-selection-test--click 'down-mouse-1 2)
    (lispm-finder-selection-test--click 'S-down-mouse-1 4)
    (should (equal (lispm-finder--selection-names) '("Beta" "Delta" "Echo")))
    (should (equal lispm-finder--selected "Echo"))
    (lispm-finder-selection-test--click 'S-down-mouse-1 3)
    (should (equal (lispm-finder--selection-names) '("Beta" "Delta")))
    (lispm-finder-selection-test--click 'S-down-mouse-1 1)
    (should (equal (lispm-finder--selection-names) '("Alpha" "Beta")))
    (should (equal lispm-finder--selection-anchor "Beta"))
    (should (equal lispm-finder--selected "Alpha"))))

(ert-deftest lispm-finder-selection-test-toggle-primary-and-background ()
  (lispm-finder-selection-test--with-grid
    (let ((renders nil))
      (let ((lispm-finder-render-function
             (lambda () (push lispm-finder--pointer-selection-p renders))))
        (lispm-finder-selection-test--click 'down-mouse-1 3)
        (lispm-finder-selection-test--click 's-down-mouse-1 1)
        (should (equal (lispm-finder--selection-names) '("Alpha" "Delta")))
        (should (equal lispm-finder--selected "Alpha"))
        (lispm-finder-selection-test--click 'M-down-mouse-1 1)
        (should (equal (lispm-finder--selection-names) '("Delta")))
        (lispm-finder-selection-test--click 'C-down-mouse-1 3)
        (should-not (lispm-finder--selection-names))
        (lispm-finder-selection-test--click 'down-mouse-1 5)
        (should (equal lispm-finder--selected "Alpha"))
        (lispm-finder-selection-test--click 'down-mouse-1 6)
        (should-not (lispm-finder--selection-names))
        (lispm-finder-select-right)
        (should (equal renders '(nil t t t t t t)))))))

(ert-deftest lispm-finder-selection-test-keyboard-and-select-all ()
  (lispm-finder-selection-test--with-grid
    (lispm-finder-select-right)
    (let ((last-command-event 'S-down))
      (call-interactively (key-binding [S-down])))
    (should (equal (lispm-finder--selection-names) '("Alpha" "Beta" "Delta")))
    (let ((last-command-event 'S-left))
      (call-interactively (key-binding [S-left])))
    (should (equal (lispm-finder--selection-names) '("Alpha" "Beta")))
    (lispm-finder-select-right)
    (should (equal (lispm-finder--selection-names) '("Delta")))
    (dolist (key '("C-a" "M-a" "s-a"))
      (call-interactively (key-binding (kbd key)))
      (should (equal (lispm-finder--selection-names) '("Alpha" "Beta" "Delta" "Echo")))
      (call-interactively (key-binding [escape]))
      (should-not lispm-finder--selection-anchor)
      (should-not (lispm-finder--selection-names)))))

(ert-deftest lispm-finder-selection-test-secondary-press-targets ()
  (lispm-finder-selection-test--with-grid
    (lispm-finder-selection-test--click 'down-mouse-1 2)
    (lispm-finder-selection-test--click 'S-down-mouse-1 3)
    (lispm-finder-mouse-select (lispm-finder-selection-test--event 'down-mouse-3 2))
    (should (equal (lispm-finder--selection-names) '("Beta" "Delta")))
    (lispm-finder-mouse-select (lispm-finder-selection-test--event 'down-mouse-3 4))
    (should (equal (lispm-finder--selection-names) '("Echo")))
    (lispm-finder-mouse-select (lispm-finder-selection-test--event 'down-mouse-3 6))
    (should-not (lispm-finder--selection-names))))

(ert-deftest lispm-finder-selection-test-group-drag-versus-release ()
  (lispm-finder-selection-test--with-grid
    (lispm-finder-select-all)
    (let ((drag t) (calls 0))
      (cl-letf (((symbol-function 'lispm-finder--drag)
                 (lambda (name)
                   (cl-incf calls)
                   (should lispm-finder--pointer-selection-p)
                   (should (equal name (lispm-finder--item-at lispm-finder--press-event)))
                   (should (= 4 (length (lispm-finder--selection-names))))
                   drag)))
        (lispm-finder-selection-test--click 'down-mouse-1 2)
        (should (= 4 (length (lispm-finder--selection-names))))
        (should-not lispm-finder--first-click)
        (setq drag nil)
        (lispm-finder-selection-test--click 'down-mouse-1 2)
        (should (= calls 2))
        (should (equal (lispm-finder--selection-names) '("Beta")))))))

(ert-deftest lispm-finder-selection-test-marquee-reverse-add-and-empty ()
  (lispm-finder-selection-test--with-grid
    (let ((boxes '(("Alpha" 10 10 30 30) ("Beta" 50 10 70 30)
                   ("Alpha" 5 35 35 45) ("Delta" 10 60 30 80))))
      (cl-letf (((symbol-function 'lispm-finder--marquee-boxes)
                 (lambda (_window) boxes)))
        (cl-flet ((sweep (type from to)
                    (let ((start (lispm-finder-selection-test--event type 6 from))
                          (end (lispm-finder-selection-test--event 'mouse-1 6 to)))
                      (lispm-finder-mouse-select (append start (cdr end))))))
          (sweep 'drag-mouse-1 '(90 . 50) '(15 . 0))
          (should (equal (lispm-finder--selection-names) '("Alpha" "Beta")))
          (sweep 's-drag-mouse-1 '(5 . 55) '(35 . 90))
          (should (equal (lispm-finder--selection-names) '("Alpha" "Beta" "Delta")))
          (sweep 'drag-mouse-1 '(1 . 33) '(8 . 48))
          (should (equal (lispm-finder--selection-names) '("Alpha")))
          (sweep 'drag-mouse-1 '(1 . 1) '(5 . 5))
          (should-not (lispm-finder--selection-names)))))))

(ert-deftest lispm-finder-selection-test-marquee-previews-and-cancels ()
  (lispm-finder-selection-test--with-grid
    (lispm-finder--select "Echo")
    (let ((events (list (lispm-finder-selection-test--event 'mouse-movement 2 '(99 . 90))
                        'escape))
          previews)
      (let ((lispm-finder-render-function
             (lambda () (push (lispm-finder--selection-names) previews))))
        (cl-letf (((symbol-function 'lispm-ui-modal-read-event) (lambda () (pop events)))
                  ((symbol-function 'lispm-finder--marquee-boxes)
                   (lambda (_window) '(("Alpha" 5 5 15 15) ("Beta" 25 25 45 45)))))
          (lispm-finder--marquee
           (lispm-finder-selection-test--event 'down-mouse-1 6 '(0 . 0)))))
      (should (equal previews '(("Echo") ("Alpha" "Beta") nil)))
      ;; Releasing the still-held button must not start a fresh selection.
      (lispm-finder-mouse-select
       (list 'drag-mouse-1 lispm-finder--cancelled-marquee
             (cadr (lispm-finder-selection-test--event 'mouse-1 2 '(99 . 90)))))
      (should (equal (lispm-finder--selection-names) '("Echo")))
      (should (equal lispm-finder--selection-anchor "Echo")))))

(ert-deftest lispm-finder-selection-test-marquee-uses-visible-glyphs ()
  (lispm-finder-selection-test--with-grid
    ;; Include a multi-glyph label and clip the first icon above the view.
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (propertize "Beta" 'lispm-finder-item "Beta")))
    (let ((window (selected-window)))
      (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 2))
                ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
                ((symbol-function 'posn-at-point)
                 (lambda (point _window)
                   (list window point (cons (* 10 point) 20)
                         1 nil nil nil nil nil '(10 . 15)))))
        (let ((boxes (lispm-finder--marquee-boxes window)))
          (should (= 4 (length boxes)))
          (should-not (assoc "Alpha" boxes))
          (should (member '("Beta" 20 20 30 35) boxes))
          (should (member '("Beta" 70 20 110 35) boxes))
          (lispm-finder--marquee-update boxes '(102 . 25) '(125 . 40) nil)
          (should (equal (lispm-finder--selection-names) '("Beta"))))))))

(ert-deftest lispm-finder-selection-test-chooser-and-virtual-stay-single ()
  (lispm-finder-selection-test--with-grid
    (dolist (chooser '(t nil))
      (setq lispm-finder--choosing chooser
            lispm-finder--directory (if chooser temporary-file-directory 'apps))
      (lispm-finder-selection-test--click 'down-mouse-1 1)
      (lispm-finder-selection-test--click 'S-down-mouse-1 3)
      (should (equal (lispm-finder--selection-names) '("Delta")))
      (lispm-finder-selection-test--click 'M-down-mouse-1 4)
      (lispm-finder-select-all)
      (should (equal (lispm-finder--selection-names) '("Echo")))
      (lispm-finder-extend 'S-up)
      (should (equal (lispm-finder--selection-names) '("Beta"))))))

(ert-deftest lispm-finder-selection-test-double-click-same-target-only ()
  (lispm-finder-selection-test--with-grid
    (let (opened)
      (cl-letf (((symbol-function 'lispm-finder-open)
                 (lambda () (push lispm-finder--selected opened)))
                ((symbol-function 'lispm-finder-choose-open-or-confirm)
                 (lambda (double) (should double) (push 'chooser opened))))
        (lispm-finder-selection-test--click 'down-mouse-1 1)
        ;; A redraw or scroll puts a different item under the second click.
        (lispm-finder-selection-test--click 'double-mouse-1 2)
        (should-not opened)
        (lispm-finder-selection-test--click 'double-mouse-1 1)
        (should-not opened)
        (lispm-finder-selection-test--click 'down-mouse-1 1)
        (lispm-finder-selection-test--click 'double-mouse-1 5)
        (should (equal opened '("Alpha")))
        (lispm-finder-selection-test--click 'down-mouse-1 1)
        (lispm-finder-select-right)
        (lispm-finder-selection-test--click 'double-mouse-1 2)
        (should (equal opened '("Alpha")))
        (setq lispm-finder--choosing t)
        (lispm-finder-selection-test--click 'down-mouse-1 2)
        (lispm-finder-selection-test--click 'double-mouse-1 2)
        (should (equal opened '(chooser "Alpha")))))))

(ert-deftest lispm-finder-selection-test-type-prefix-breaks-on-input-boundaries ()
  (lispm-finder-selection-test--with-grid
    (setq lispm-finder--items '(("Alpha") ("Abacus") ("Beta") ("Delta")))
    (lispm-finder-selection-test--type "ab")
    (should (equal lispm-finder--selected "Abacus"))
    (dolist (action (list #'lispm-finder-deselect #'lispm-finder-select-right
                          (lambda () (lispm-finder-selection-test--click 'down-mouse-1 1))
                          (lambda () (lispm-finder-selection-test--click 'down-mouse-1 6))))
      (lispm-finder--select nil)
      (lispm-finder-selection-test--type "a")
      (funcall action)
      (lispm-finder-selection-test--type "b")
      (should (equal (car lispm-finder--typed) "b"))
      (should (equal lispm-finder--selected "Beta")))))

(ert-deftest lispm-finder-selection-test-folder-entry-and-refresh ()
  (lispm-finder-selection-test--with-grid
    (let* ((directory (make-temp-file "finder-prefix-" t))
           (box (expand-file-name "Box" directory))
           (pear (expand-file-name "Pear.txt" box))
           (other (expand-file-name "BoxPlan.txt" box))
           opened
           (lispm-finder-open-file-function (lambda (file) (setq opened file))))
      (unwind-protect
          (progn
            (make-directory box)
            (write-region "" nil pear nil 'quiet)
            (write-region "" nil other nil 'quiet)
            (lispm-finder--go directory)
            (lispm-finder-selection-test--type "box")
            (lispm-finder-open)
            (lispm-finder-selection-test--type "p")
            (lispm-finder-open)
            (should (equal opened pear))
            (lispm-finder-select-all)
            (lispm-finder-refresh)
            (should (equal (lispm-finder--selection-names) '("BoxPlan.txt" "Pear.txt")))
            (delete-file pear)
            (lispm-finder-refresh)
            (should (equal (lispm-finder--selection-names) '("BoxPlan.txt")))
            (lispm-finder-back)
            (should-not (lispm-finder--selection-names))
            (should-not lispm-finder--selection-anchor))
        (delete-directory directory t)))))

(provide 'lispm-finder-selection-test)
;;; lispm-finder-selection-test.el ends here
