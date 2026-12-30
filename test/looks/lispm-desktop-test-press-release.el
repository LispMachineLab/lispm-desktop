;;; lispm-desktop-test-press-release.el --- Placard and strip gestures  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; The same mouse handlers run on NS and in these fixtures.  Intercept
;; the final pane command and the event source, never the hit tests.

;;; Code:

(defun lispm-desktop-test--placard-pos (placard)
  "Return a mode-line event position on PLACARD."
  (list (selected-window) 'mode-line '(9 . 7) 0 (cons placard 0)))

(defun lispm-desktop-test--hold-placard (placard events)
  "Press PLACARD and deliver EVENTS.  Return the press states and action.
A function in EVENTS runs before the next event is read."
  (let* ((map (get-text-property 0 'keymap placard))
         (command (keymap-lookup map "<mode-line> <down-mouse-1>"))
         (window (selected-window))
         (start (lispm-desktop-test--placard-pos placard))
         states action)
    (should (eq (keymap-lookup map "<mode-line> <mouse-1>") #'ignore))
    (should (eq (keymap-lookup map "<mode-line> <drag-mouse-1>") #'ignore))
    (cl-letf (((symbol-function 'lispm-desktop-genera-bury-window)
               (lambda (pane) (should (eq pane window)) (setq action 'bury)))
              ((symbol-function 'lispm-desktop-genera-kill-window)
               (lambda (pane) (should (eq pane window)) (setq action 'kill)))
              ((symbol-function 'lispm-ui-modal-read)
               (lambda (&optional _timeout)
                 (push (window-parameter window 'lispm-ui-pressed) states)
                 (when (functionp (car events)) (funcall (pop events)))
                 (should events)
                 (pop events))))
      (funcall command (list 'down-mouse-1 start))
      (should-not (window-parameter window 'lispm-ui-pressed))
      (should-not events)
      (list (nreverse states) action))))

(ert-deftest lispm-desktop-test-genera-press-and-release ()
  "Drag-out, Escape and a release on the other placard must not act."
  (let* ((lispm-desktop-look 'genera)
         (buttons (cdr (lispm-desktop-genera-placards t)))
         (outside (list (selected-window) 1 '(8 . 30) 0)))
    (cl-loop for button in buttons for other in (reverse buttons)
             for target in '(genera-bury genera-kill)
             for command in '(bury kill)
             for pos = (lispm-desktop-test--placard-pos button)
             for away = (lispm-desktop-test--placard-pos other)
             do
             (dolist (release (list 'escape (list 'drag-mouse-1 pos outside)
                                    (list 'drag-mouse-1 pos away)))
               (should (equal (lispm-desktop-test--hold-placard button (list release))
                              (list (list target) nil))))
             (should (equal (lispm-desktop-test--hold-placard button (list (list 'mouse-1 pos)))
                            (list (list target) command)))
             (should (equal (lispm-desktop-test--hold-placard
                             button (list (list 'mouse-movement outside)
                                          (list 'mouse-movement pos)
                                          (list 'drag-mouse-1 pos pos)))
                            (list (list target nil target) command))))))

(ert-deftest lispm-desktop-test-genera-press-other-pane ()
  "Even the same buffer's [Kill] in another window is a different target."
  (save-window-excursion
    (let* ((lispm-desktop-look 'genera)
           (button (nth 2 (lispm-desktop-genera-placards t)))
           (pos (lispm-desktop-test--placard-pos button))
           (other (with-selected-window (split-window-right)
                    (lispm-desktop-test--placard-pos button))))
      (should (equal (lispm-desktop-test--hold-placard
                      button (list (list 'drag-mouse-1 pos other)))
                     '((genera-kill) nil)))
      (should (equal (lispm-desktop-test--hold-placard
                      button (list (lambda () (delete-window (posn-window pos)))
                                   (list 'mouse-1 pos)))
                     '((genera-kill) nil))))))

(ert-deftest lispm-desktop-test-genera-press-replaced-buffer ()
  "An identical [Kill] on a replacement pane cannot inherit a press."
  (let* ((lispm-desktop-look 'genera)
         (window (selected-window))
         (button (nth 2 (lispm-desktop-genera-placards t)))
         (pos (lispm-desktop-test--placard-pos button)))
    (with-temp-buffer
      (let ((other (current-buffer)))
        (save-window-excursion
          (should (equal (lispm-desktop-test--hold-placard
                          button (list (lambda () (set-window-buffer window other))
                                       (list 'mouse-1 pos)))
                         '((genera-kill) nil))))))))

(ert-deftest lispm-desktop-test-genera-press-changed-contents ()
  "Replacing text in place cancels the press.  Repainting it does not."
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (insert "original")
      (let* ((lispm-desktop-look 'genera)
             (button (nth 2 (lispm-desktop-genera-placards t)))
             (release (list 'mouse-1 (lispm-desktop-test--placard-pos button))))
        (should (equal (lispm-desktop-test--hold-placard
                        button (list (lambda () (erase-buffer) (insert "replacement"))
                                     release))
                       '((genera-kill) nil)))
        (should (equal (lispm-desktop-test--hold-placard
                        button (list (lambda () (put-text-property 1 2 'face 'bold))
                                     release))
                       '((genera-kill) kill)))))))

(ert-deftest lispm-desktop-test-genera-pressed-placard-image ()
  "Invert only the pressed placard and keep both cached images separate."
  (let ((lispm-desktop-look 'genera)
        (lispm-ui-current-palette '(:content "#FFFFFF" :text "#000000" :outline "#000000"))
        (lispm-desktop-platinum--placard-images (make-hash-table :test #'equal))
        (window (selected-window)))
    (cl-letf (((symbol-function 'lispm-desktop-platinum-drawn-placards-p) #'always)
              ((symbol-function 'lispm-ui-svg-image)
               (lambda (svg) (list 'image :svg svg))))
      (cl-flet ((colors ()
                  (mapcar (lambda (button)
                            (let ((image (get-text-property 0 'display button)))
                              (lispm-desktop-test--pixel (plist-get (cdr image) :svg) 2 2)))
                          (lispm-desktop-genera-placards t))))
        (unwind-protect
            (progn
              (should (equal (colors) '("#FFFFFF" "#FFFFFF" "#FFFFFF")))
              (set-window-parameter window 'lispm-ui-pressed 'genera-kill)
              (should (equal (colors) '("#FFFFFF" "#FFFFFF" "#000000")))
              (set-window-parameter window 'lispm-ui-pressed 'genera-bury)
              (should (equal (colors) '("#FFFFFF" "#000000" "#FFFFFF"))))
          (set-window-parameter window 'lispm-ui-pressed nil))))))

(defun lispm-desktop-test--track-strip (positions events &optional pending)
  "Run a strip tab press at screen POSITIONS with simulated EVENTS.
Only the down event knows the first position.  Later samples may start
at the release point.  Nil events are timeouts inside an NS image.
Expect PENDING events to remain unread."
  (save-window-excursion
    (with-temp-buffer
      (let ((lispm-desktop-strip--frame (selected-frame))
            (double-click-fuzz 3))
        (set-window-buffer (selected-window) (current-buffer))
        (insert (propertize " " 'lispm-desktop-strip-part 'tab)
                (propertize " " 'lispm-desktop-strip-part 'right))
        (let* ((start (pop positions))
               (pos (list (selected-window) 1 '(4 . 8) 0))
               (other (list (selected-window) 2 '(16 . 8) 0)))
          (cl-letf (((symbol-function 'lispm-desktop-tty-p) #'ignore)
                    ((symbol-function 'window-inside-pixel-edges)
                     (lambda (&optional _) '(0 0 240 25)))
                    ((symbol-function 'lispm-desktop-platinum-origin)
                     (lambda (_) (cons (- (car start) 4) (- (cdr start) 8))))
                    ((symbol-function 'mouse-absolute-pixel-position)
                     (lambda () (if (cdr positions) (pop positions) (car positions))))
                    ((symbol-function 'lispm-ui-modal-read-event)
                     (lambda (&optional _)
                       (should events)
                       (pcase (pop events)
                         ('release (list 'mouse-1 pos))
                         ('off (list 'drag-mouse-1 pos other))
                         ('vertical (list 'drag-mouse-1 pos (list (selected-window) 1 '(4 . 16) 1)))
                         (event event)))))
            (lispm-desktop-strip-press (list 'down-mouse-1 pos))
            (should (equal events pending))))))))

(ert-deftest lispm-desktop-test-strip-tab-toggle ()
  "Toggle on a click only, including on the collapsed tab."
  (lispm-desktop-test--with-strip
    (dolist (events '((escape) (off) (return)))
      (lispm-desktop-test--track-strip '((80 . 40) (80 . 40)) events)
      (should-not saved))
    (lispm-desktop-test--track-strip '((80 . 40) (80 . 0)) '(release))
    (should-not saved)
    (lispm-desktop-test--track-strip '((80 . 40) (82 . 41)) '(release))
    (should lispm-desktop-strip-collapsed)
    (lispm-desktop-test--track-strip '((80 . 40) (80 . 40)) '(release))
    (should-not lispm-desktop-strip-collapsed)
    (should (= 2 (length saved)))))

(ert-deftest lispm-desktop-test-strip-tab-rollback ()
  "Cancelling a preview restores both width and first visible module."
  (lispm-desktop-test--with-strip
    (setq lispm-desktop-strip-width 3 lispm-desktop-strip--first 4)
    (let (previews)
      (cl-letf (((symbol-function 'lispm-desktop-strip--render)
                 (lambda ()
                   (lispm-desktop-strip--parts)
                   (push (list lispm-desktop-strip-width lispm-desktop-strip--first) previews))))
        (lispm-desktop-test--track-strip '((80 . 40) (136 . 40)) '(nil escape)))
      (should (equal previews '((3 4) (5 2))))
      (should (= 3 lispm-desktop-strip-width))
      (should (= 4 lispm-desktop-strip--first))
      (should-not saved))))

(ert-deftest lispm-desktop-test-strip-tab-cancel-leaves-next-event ()
  "Cancel a width preview without consuming the following release."
  (dolist (cancel '(lispm-ui-touch-cancel ?\M-. ?\C-g escape))
    (lispm-desktop-test--with-strip
      (setq lispm-desktop-strip-width 3 lispm-desktop-strip--first 4)
      (lispm-desktop-test--track-strip '((80 . 40) (136 . 40))
                                       (list nil cancel 'release) '(release))
      (should (= 3 lispm-desktop-strip-width))
      (should (= 4 lispm-desktop-strip--first))
      (should-not saved))))

(ert-deftest lispm-desktop-test-strip-tab-delayed-sample ()
  "An eight-pixel drag inside the tab can end before the first sample."
  (lispm-desktop-test--with-strip
    (lispm-desktop-test--track-strip '((80 . 40) (80 . 48)) '(vertical))
    (should-not saved)))

(ert-deftest lispm-desktop-test-strip-tab-release-only ()
  "A drag with only a release still changes width on either edge."
  (dolist (side '(left right))
    (lispm-desktop-test--with-strip
      (setq lispm-desktop-strip-edge side)
      (lispm-desktop-test--track-strip (list '(80 . 40) (cons (if (eq side 'left) 24 136) 40))
                                       '(off))
      (should (equal saved '((lispm-desktop-strip-width . 5))))
      (should-not lispm-desktop-strip-collapsed))))

(ert-deftest lispm-desktop-test-strip-ns-collapsed-tab ()
  "Show a 17 px tab with a safe central hit area, also without AppKit."
  (dolist (fallback '(nil t))
    (let ((lispm-desktop-strip--frame (selected-frame))
          (lispm-desktop-strip--insets nil)
          (lispm-desktop-strip-collapsed t)
          mapped sizes)
      (cl-letf (((symbol-function 'display-graphic-p) #'always)
                ((symbol-function 'lispm-desktop-strip-look-p) #'always)
                ((symbol-function 'lispm-desktop-strip--keep-above) #'ignore)
                ((symbol-function 'make-frame-visible) (lambda (frame) (setq mapped frame)))
                ((symbol-function 'lispm-desktop-strip--render)
                 (lambda () (push (lispm-desktop-strip--width) sizes)))
                ((symbol-function 'lispm-desktop-platinum--control-pad-p)
                 (lambda (frame) (should (eq frame mapped)) fallback)))
        (lispm-desktop-strip-show)
        (should (equal sizes (if fallback '(44 17) '(17))))
        (should (= (lispm-desktop-strip--x 'tab) (if fallback 12 0)))
        (should (= (- (lispm-desktop-strip--width) (lispm-desktop-strip--x 'tab) 17)
                   (if fallback 15 0)))))))

;;; lispm-desktop-test-press-release.el ends here
