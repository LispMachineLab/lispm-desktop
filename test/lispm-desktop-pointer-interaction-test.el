;;; lispm-desktop-pointer-interaction-test.el --- Pointer gestures  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Synthetic events exercise the standard press handlers.  Stub the native
;; terminal and frame drawing boundaries so these regressions also run in CI.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'pixel-scroll)
(require 'lispm-desktop-editor)
(require 'lispm-desktop-platinum-scroll)
(require 'lispm-desktop-term)

(defun lispm-desktop-pointer-interaction-test--position (point &optional y)
  "Return a synthetic position at POINT and vertical pixel Y."
  (list (selected-window) point (cons 4 (or y 2)) 0))

(ert-deftest lispm-desktop-pointer-wheel-keeps-each-delta-and-draws-once ()
  "Wheel direction changes reach history in order before one scheduled draw."
  (let ((lispm-desktop-term--buffers (make-hash-table))
        (lispm-desktop-term--pending nil)
        (lispm-desktop-frame--due nil)
        (lispm-desktop-frame--timer nil)
        (lispm-desktop-frame--clients nil)
        (lispm-desktop-frame--last 0)
        (position (lispm-desktop-pointer-interaction-test--position 1))
        scrolled drawn)
    (with-temp-buffer
      (setq-local lispm-desktop-term--id 71)
      (puthash lispm-desktop-term--id (current-buffer) lispm-desktop-term--buffers)
      (lispm-desktop-frame-add-client 'terminals #'lispm-desktop-term--draw)
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'lispm-desktop-frame--schedule) #'ignore)
                  ((symbol-function 'lispm-desktop-term-module-scroll)
                   (lambda (_ lines) (push lines scrolled)))
                  ((symbol-function 'lispm-desktop-term--render)
                   (lambda (&optional _full) (push lispm-desktop-term--id drawn)))
                  ((symbol-function 'lispm-desktop-term--happen) #'ignore))
          (dolist (amount '(1 4 8))
            (lispm-desktop-term-wheel-up (list 'wheel-up position 1 amount)))
          (lispm-desktop-term-wheel-down (list 'wheel-down position 1 6))
          (lispm-desktop-term-wheel-up (list 'mouse-4 position))
          (should (equal (reverse scrolled) '(1 4 8 -6 3)))
          (should-not drawn)
          (should (equal lispm-desktop-term--pending '(71)))
          (should (equal lispm-desktop-frame--due '(terminals)))
          (lispm-desktop-frame--tick)
          (should (equal drawn '(71)))
          (should-not lispm-desktop-term--pending)
          (should-not lispm-desktop-frame--due))))))

(ert-deftest lispm-desktop-pointer-wheel-distinguishes-terminal-protocols ()
  "Program mouse reports, alternate screens and Shift obey event counts."
  (let ((position (lispm-desktop-pointer-interaction-test--position 1))
        (modes 8)
        (lispm-desktop-term--id nil)
        sent scrolled)
    (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda () modes))
              ((symbol-function 'lispm-desktop-term--mouse-cell) (lambda (_) '(1 . 1)))
              ((symbol-function 'lispm-desktop-term--mouse-report) (lambda (&rest _) "R"))
              ((symbol-function 'lispm-desktop-term--send) (lambda (bytes) (push bytes sent)))
              ((symbol-function 'lispm-desktop-term-module-scroll)
               (lambda (_ lines) (push lines scrolled))))
      (lispm-desktop-term-wheel-up (list 'wheel-up position 1 4))
      (lispm-desktop-term-wheel-down (list 'S-wheel-down position 1 7))
      (setq modes 4)
      (lispm-desktop-term-wheel-down (list 'wheel-down position 1 2))
      (should (equal (reverse sent) '("RRRR" "\eOB\eOB")))
      (should (equal scrolled '(-7))))))

(ert-deftest lispm-desktop-pointer-wheel-scrolls-after-exit-and-keeps-one-notice ()
  "A finished terminal still scrolls and keeps its notice across a resize."
  (let ((position (lispm-desktop-pointer-interaction-test--position 1))
        (lispm-desktop-term--pending nil)
        (lispm-desktop-term--buffers (make-hash-table))
        (lispm-desktop-term-exit-functions nil)
        (rows 2)
        (text "last")
        (happenings [(exit . 3)]))
    (with-temp-buffer
      (setq-local lispm-desktop-term--id 17
                  lispm-desktop-term--terminal 'fake)
      (puthash lispm-desktop-term--id (current-buffer) lispm-desktop-term--buffers)
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'lispm-desktop-term--schedule) #'ignore)
                  ((symbol-function 'lispm-desktop-term-module-happenings)
                   (lambda (_) (prog1 happenings (setq happenings []))))
                  ((symbol-function 'lispm-desktop-term-module-scroll)
                   (lambda (_ lines) (setq text (if (> lines 0) "older" "last"))))
                  ((symbol-function 'lispm-desktop-term-module-render)
                   (lambda (_ _full)
                     ;; Scrolling adds the history offset to the cursor row.
                     (let ((past (equal text "older")))
                       (vector rows (if past rows 0) (if past 40 0) 0
                               (vector (vector 0 text [])))))))
          (lispm-desktop-term--happen (current-buffer))
          (let ((notice (lispm-desktop-tr "[Process exited with code %d]" 3)))
            (should (equal (buffer-string) (concat "last\n\n" notice)))
            (lispm-desktop-term-wheel-up (list 'wheel-up position 1 1))
            (lispm-desktop-term--draw (+ (float-time) 1))
            (should (<= (line-number-at-pos (window-point)) rows))
            (should (equal (buffer-string) (concat "older\n\n" notice)))
            (setq rows 1)
            (lispm-desktop-term-wheel-down (list 'wheel-down position 1 4))
            (lispm-desktop-term--draw (+ (float-time) 1))
            (should (equal (buffer-string) (concat "last\n" notice)))
            (should-not lispm-desktop-term--history-pending)))))))

(cl-defmacro lispm-desktop-pointer-interaction-test--with-scroll-bar ((bar target) &rest body)
  "Run BODY in a BAR buffer whose wheel events go to a separate TARGET window."
  (declare (indent 1))
  `(save-window-excursion
     (delete-other-windows)
     (with-temp-buffer
       (let* ((,bar (selected-window))
              (,target (split-window-below))
              (frame (selected-frame))
              (key 'lispm-desktop-platinum-scroll-target)
              (old-target (frame-parameter frame key))
              (mouse-wheel-click-event nil)
              (mouse-wheel-progressive-speed nil)
              (mouse-wheel-scroll-amount '(2))
              (pixel-scroll-precision-mode nil))
         (set-window-buffer ,target (current-buffer))
         (with-temp-buffer
           (set-window-buffer ,bar (current-buffer))
           (use-local-map lispm-desktop-platinum--scroll-map)
           (unwind-protect
               (progn
                 (set-frame-parameter frame key ,target)
                 ,@body)
             (set-frame-parameter frame key old-target)))))))

(ert-deftest lispm-desktop-pointer-scroll-precision-keymap ()
  "The active precision minor mode must not intercept wheel input over the bar."
  (lispm-desktop-pointer-interaction-test--with-scroll-bar (bar target)
    ;; Activate the real keymap without changing global mode or coalescing settings.
    (let ((pixel-scroll-precision-mode t)
          (event (list 'wheel-down (lispm-desktop-pointer-interaction-test--position 1)
                       1 3 '(0 . -19)))
          received)
      (with-selected-window target
        (should (eq (key-binding [wheel-down]) #'pixel-scroll-precision)))
      (should (eq (key-binding [wheel-up]) #'lispm-desktop-platinum-scroll-wheel))
      (should (eq (key-binding [wheel-down]) #'lispm-desktop-platinum-scroll-wheel))
      (cl-letf (((symbol-function 'pixel-scroll-precision)
                 (lambda (input)
                   (should (eq (selected-window) target))
                   (setq received input)))
                ((symbol-function 'lispm-desktop-platinum--scroll-update) #'ignore))
        (funcall (key-binding [wheel-down]) event))
      (should (eq (posn-window (event-start received)) target))
      (should (equal (nth 4 received) '(0 . -19)))
      (should (eq (posn-window (event-start event)) bar))
      (should (eq (selected-window) bar)))))

(ert-deftest lispm-desktop-pointer-scroll-mwheel-forwards-original-counts ()
  "Run mwheel with document-local functions and leave Emacs's event untouched."
  (lispm-desktop-pointer-interaction-test--with-scroll-bar (bar target)
    (let ((start (lispm-desktop-pointer-interaction-test--position 1))
          amounts)
      (with-current-buffer (window-buffer target)
        (setq-local mwheel-scroll-up-function (lambda (n) (push n amounts))
                    mwheel-scroll-down-function (lambda (n) (push (- n) amounts))))
      (should (eq (command-remapping 'mwheel-scroll) #'lispm-desktop-platinum-scroll-wheel))
      (cl-letf (((symbol-function 'lispm-desktop-platinum--scroll-update)
                 (lambda (window) (should (eq window target)))))
        (dolist (event (list (list 'wheel-down start 1 4) (list 'wheel-up start 1 2)))
          (let ((original (copy-tree event)))
            (funcall (key-binding (vector (car event))) event)
            (should (equal event original))
            (should (eq (selected-window) bar)))))
      (should (equal (nreverse amounts) '(8 -4))))))

(ert-deftest lispm-desktop-pointer-scroll-clamps-ui-before-drawing ()
  "Repeated wheel input at the bottom cannot paint a thumb beyond the UI limit."
  (lispm-desktop-pointer-interaction-test--with-scroll-bar (bar target)
    (let ((event (list 'wheel-down (lispm-desktop-pointer-interaction-test--position 1) 1 1))
          starts)
      (with-current-buffer (window-buffer target)
        (insert "a\nb\nc\nd\n")
        (setq-local major-mode 'lispm-ui-form-mode
                    mwheel-scroll-up-function (lambda (_) (set-window-start nil 5 t))))
      (cl-letf (((symbol-function 'lispm-desktop-platinum-scroll--max-start) (lambda (_) 3))
                ((symbol-function 'lispm-desktop-platinum--scroll-update)
                 (lambda (window) (push (window-start window) starts))))
        (dotimes (_ 2) (lispm-desktop-platinum-scroll-wheel event)))
      (should (eq (selected-window) bar))
      (should (equal starts '(3 3))))))

(ert-deftest lispm-desktop-pointer-scroll-image-viewport-survives-ns-insets ()
  "NS insets shorten the track, never the visible portion of an image."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (setq major-mode 'image-mode)
      (let ((window (selected-window))
            (height 320)
            (offset 0)
            (size (- 334 12 15)))
        (cl-letf (((symbol-function 'image-get-display-property) (lambda () 'spec))
                  ((symbol-function 'image-display-size) (lambda (&rest _) (cons 200 height)))
                  ((symbol-function 'window-body-height) (lambda (_ pixels) (should pixels) 334))
                  ((symbol-function 'window-vscroll) (lambda (_ pixels) (should pixels) offset))
                  ((symbol-function 'set-window-vscroll)
                   (lambda (_ y pixels) (should pixels) (setq offset y))))
          (should-not (lispm-desktop-platinum--window-thumb window size))
          (setq height 620)
          (lispm-desktop-platinum--scroll-to-fraction window 1.0)
          (should (= offset 286))
          (let ((lispm-ui-look 'platinum))
            (pcase-let ((`(,top . ,length) (lispm-desktop-platinum--window-thumb window size)))
              (should (= (+ top length) (plist-get (lispm-ui-scroll-layout size) :track-length))))))))))

(ert-deftest lispm-desktop-pointer-scroll-ignores-hidden-and-disabled-controls ()
  "Only the visible thumb, arrows and track dispatch presses."
  (save-window-excursion
    (delete-other-windows)
    (let* ((lispm-ui-look 'platinum)
           (frame (selected-frame))
           (target-key 'lispm-desktop-platinum-scroll-target)
           (thumb-key 'lispm-ui-scroll-thumb)
           (old-target (frame-parameter frame target-key))
           (old-thumb (frame-parameter frame thumb-key))
           (inactive (split-window-below))
           action)
      (unwind-protect
          (cl-letf (((symbol-function 'frame-pixel-height) (lambda (&optional _) 200))
                    ((symbol-function 'lispm-desktop-platinum--scroll-repeat)
                     (lambda (_ step _frame _hit) (setq action step)))
                    ((symbol-function 'lispm-desktop-platinum--scroll-step-fn)
                     (lambda (_ down unit) (list unit (if down 'down 'up))))
                    ((symbol-function 'lispm-desktop-platinum--scroll-drag)
                     (lambda (&rest _) (setq action 'drag))))
            (cl-labels ((press (y)
                          (setq action nil)
                          (lispm-desktop-platinum-scroll-press
                           (list 'down-mouse-1
                                 (lispm-desktop-pointer-interaction-test--position 1 y)))
                          action))
              (set-frame-parameter frame target-key inactive)
              (set-frame-parameter frame thumb-key '(60 . 30))
              (dolist (y '(12 72 110 175 194)) (should-not (press y)))
              (set-frame-parameter frame target-key (selected-window))
              (should (equal (mapcar #'press '(12 72 110 175 194 199))
                             '((page up) drag (page down) (line up) (line down) nil)))
              (set-frame-parameter frame thumb-key nil)
              (dolist (y '(12 72 110 175 194)) (should-not (press y)))))
        (set-frame-parameter frame target-key old-target)
        (set-frame-parameter frame thumb-key old-thumb)))))

(ert-deftest lispm-desktop-pointer-scroll-keeps-child-frame-coordinates ()
  "Polling uses the bar's origin and a release outside keeps its own Y."
  (let ((start '(bar 1 (4 . 72) 0))
        (end '(bar nil (19 . 112) 20))
        sample)
    (cl-letf (((symbol-function 'mouse-pixel-position) (lambda () sample))
              ((symbol-function 'frame-parent) (lambda (_) 'parent))
              ((symbol-function 'frame-position) (lambda (_) '(500 . 50)))
              ((symbol-function 'frame-edges)
               (lambda (frame _type)
                 (if (eq frame 'parent) '(0 100 516 450) '(500 50 516 250))))
              ((symbol-function 'mouse-absolute-pixel-position) (lambda () '(504 . 222))))
      (dolist (position '((bar 4 . 72) (parent 499 . 122) (other 3 . 99)))
        (setq sample position)
        (should (= 72 (lispm-desktop-platinum--scroll-drag-y 'bar nil))))
      (should (= 112 (lispm-desktop-platinum--scroll-drag-y
                      'bar (list 'drag-mouse-1 start end)))))))

(ert-deftest lispm-desktop-pointer-scroll-samples-the-release-without-motion ()
  "A single image glyph can receive the entire drag as a release event."
  (let* ((lispm-ui-look 'platinum)
         (start (lispm-desktop-pointer-interaction-test--position 1 72))
         (end (lispm-desktop-pointer-interaction-test--position 1 112))
         (release (list 'drag-mouse-1 start end))
         (unread-command-events (list release))
         positions)
    (cl-letf (((symbol-function 'frame-pixel-height) (lambda (&optional _) 200))
              ((symbol-function 'lispm-desktop-platinum--scroll-in)
               (lambda (_ step) (funcall step)))
              ((symbol-function 'lispm-desktop-platinum--scroll-to-fraction)
               (lambda (_ fraction) (push fraction positions))))
      (lispm-desktop-platinum--scroll-drag (selected-window) (selected-frame) 12 '(60 . 30))
      (should (equal positions (list (/ 100.0 139))))
      (should-not unread-command-events))))

(ert-deftest lispm-desktop-pointer-scroll-skips-repeat-samples-and-clamps-release ()
  "Polling keeps an image drag live, without painting unchanged positions."
  (let* ((lispm-ui-look 'platinum)
         (start (lispm-desktop-pointer-interaction-test--position 1 72))
         (end (lispm-desktop-pointer-interaction-test--position 1 192))
         (events (list nil nil (list 'drag-mouse-1 start end)))
         positions)
    (cl-letf (((symbol-function 'frame-pixel-height) (lambda (&optional _) 200))
              ((symbol-function 'lispm-ui-modal-read-event)
               (lambda (interval)
                 (should (= interval lispm-desktop-platinum-drag-interval))
                 (should events)
                 (pop events)))
              ((symbol-function 'lispm-desktop-platinum--scroll-mouse-y)
               (lambda (_) 92))
              ((symbol-function 'lispm-desktop-platinum--scroll-in)
               (lambda (_ step) (funcall step)))
              ((symbol-function 'lispm-desktop-platinum--scroll-to-fraction)
               (lambda (_ fraction) (push fraction positions))))
      (lispm-desktop-platinum--scroll-drag (selected-window) (selected-frame) 12 '(60 . 30))
      (should (equal (reverse positions) (list (/ 80.0 139) 1.0)))
      (should-not events))))

(ert-deftest lispm-desktop-pointer-press-stops-on-buffer-replacement ()
  "A changed target cancels tracking and keeps input arriving during the swap."
  (let ((unread-command-events '(?y))
        (window (selected-window)))
    (with-temp-buffer
      (save-window-excursion
        (cl-letf (((symbol-function 'lispm-ui-modal-read-event)
                   (lambda ()
                     (set-window-buffer window (current-buffer))
                     ?x)))
          (should-not (lispm-desktop-platinum-track-press window #'ignore))
          (should (equal unread-command-events '(?x ?y))))))))

(ert-deftest lispm-desktop-pointer-tab-defers-input-until-release ()
  "Motion updates the preview, and other input survives in its original order."
  (let* ((start (lispm-desktop-pointer-interaction-test--position 1))
         (outside (lispm-desktop-pointer-interaction-test--position 7))
         (wheel (list 'wheel-up start 1 2))
         (unread-command-events
          (list ?x wheel (list 'mouse-movement outside) (list 'mouse-movement start)
                (list 'mouse-1 start) ?y))
         selected previews)
    (with-temp-buffer
      (insert (propertize "Agents" 'lispm-desktop-editor-view 'agents) " ")
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'lispm-desktop-editor--render-strip)
                   (lambda (&optional view) (push view previews)))
                  ((symbol-function 'lispm-desktop-sidebar-select)
                   (lambda (view) (push view selected))))
          (lispm-desktop-editor-tab-press (list 'down-mouse-1 start))
          (should (equal selected '(agents)))
          (should (equal (reverse previews) '(agents nil agents)))
          (should (equal unread-command-events (list ?x wheel ?y))))))))

(ert-deftest lispm-desktop-pointer-tab-cancel-restores-feedback-and-input ()
  "Releasing outside or cancelling clears the preview without selecting."
  (let ((start (lispm-desktop-pointer-interaction-test--position 1))
        (outside (lispm-desktop-pointer-interaction-test--position 7)))
    (with-temp-buffer
      (insert (propertize "Shells" 'lispm-desktop-editor-view 'shells) " ")
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (dolist (event (list 'escape ?\C-g (list 'drag-mouse-1 start outside)))
          (let ((unread-command-events (list ?x event ?y))
                previews)
            (cl-letf (((symbol-function 'lispm-desktop-editor--render-strip)
                       (lambda (&optional view) (push view previews)))
                      ((symbol-function 'lispm-desktop-sidebar-select)
                       (lambda (_) (ert-fail "Cancelled press selected a tab"))))
              (lispm-desktop-editor-tab-press (list 'down-mouse-1 start))
              (should (equal (reverse previews) '(shells nil)))
              (should (equal unread-command-events '(?x ?y))))))))))

(provide 'lispm-desktop-pointer-interaction-test)
;;; lispm-desktop-pointer-interaction-test.el ends here
