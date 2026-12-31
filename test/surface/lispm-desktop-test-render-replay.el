;;; lispm-desktop-test-render-replay.el --- Desktop redraws during replay  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Change the desktop after the replay has read its inputs.  Deliver the
;; trailing redraw explicitly so the tests never wait for a real timer.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-genera)

(defmacro lispm-desktop-test--with-replay-window (window &rest body)
  "Run BODY with a temporary desktop visible in WINDOW."
  (declare (indent 1) (debug (symbolp body)))
  `(with-temp-buffer
     (save-window-excursion
       (let ((,window (selected-window))
             (lispm-desktop-buffer-name (buffer-name))
             (lispm-desktop--render-timer nil)
             (lispm-desktop-tty-images-ready-hook nil)
             (lispm-desktop-platinum-coach-mark nil)
             (lispm-desktop-look 'platinum))
         (insert "previous")
         (lispm-desktop-mode)
         (set-window-buffer ,window (current-buffer))
         ,@body))))

(defun lispm-desktop-test--finish-render-replay (window)
  "Draw WINDOW and deliver at most one trailing redraw."
  (let ((schedule (symbol-function 'run-at-time))
        (lispm-desktop-render-debounce 0.031)
        scheduled)
    (cl-letf (((symbol-function 'lispm-desktop-tty-images-show) #'ignore)
              ((symbol-function 'run-at-time)
               (lambda (delay repeat callback &rest args)
                 ;; Buffer edits can also schedule Emacs's undo timer.
                 (if (equal delay lispm-desktop-render-debounce)
                     (progn
                       (should-not repeat)
                       (should-not scheduled)
                       (setq scheduled (lambda () (apply callback args)))
                       (timer-create))
                   (apply schedule delay repeat callback args)))))
      (lispm-desktop--render window)
      (when scheduled
        (should (equal (buffer-string) "previous"))
        (funcall scheduled))
      (should-not lispm-desktop--render-timer)
      (should (equal lispm-desktop--render-key
                     (lispm-desktop--compute-render-key window))))))

(ert-deftest lispm-desktop-test-surface-replay-resize-during-insertion ()
  "A resize during insertion must not stamp old text with the new width."
  (lispm-desktop-test--with-replay-window win
    (let ((width 80) (draws 0))
      (add-hook 'after-change-functions
                (lambda (beg end _)
                  (when (and (= draws 2) (< beg end) (= width 80))
                    (setq width 39)
                    (lispm-desktop--on-window-change win)))
                nil t)
      (cl-letf (((symbol-function 'display-images-p) #'ignore)
                ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                ((symbol-function 'window-body-width) (lambda (&rest _) width))
                ((symbol-function 'lispm-desktop--text-desktop)
                 (lambda (columns &rest _)
                   (when (= (cl-incf draws) 1) (lispm-desktop--on-window-change win))
                   (number-to-string columns))))
        (lispm-desktop-test--finish-render-replay win)
        (should (equal (buffer-string) "39"))
        (should lispm-desktop--render-key)))))

(defun lispm-desktop-test--replay-selection (mark)
  "Change the selected icon during replay with coach MARK in effect."
  (lispm-desktop-test--with-replay-window win
    (let ((draws 0) (lispm-desktop-platinum-coach-mark mark))
      (cl-letf (((symbol-function 'display-images-p) #'ignore)
                ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                ((symbol-function 'lispm-desktop--text-desktop)
                 (lambda (&rest _)
                   (prog1 (symbol-name lispm-desktop--selected)
                     (pcase (cl-incf draws)
                       (1 (lispm-desktop--on-window-change win))
                       (2 (lispm-desktop--select 'home)))))))
        (lispm-desktop-test--finish-render-replay win)
        (should (equal (buffer-string) "home"))
        (if mark (should-not lispm-desktop--render-key)
          (should lispm-desktop--render-key))))))

(ert-deftest lispm-desktop-test-surface-replay-changed-selection ()
  "A new selection during replay changes the page even at the same size."
  (lispm-desktop-test--replay-selection nil))

(ert-deftest lispm-desktop-test-surface-replay-area-coach-mark ()
  "The Guide disables caching while circling an area, but icons still change."
  (lispm-desktop-test--replay-selection '(area . ignore)))

(ert-deftest lispm-desktop-test-surface-replay-language-key ()
  "A language change must invalidate a cached page of translated labels."
  (lispm-desktop-test--with-replay-window win
    (let* ((lispm-desktop-language 'en)
           (english (lispm-desktop--compute-render-key win)))
      (should english)
      (let ((lispm-desktop-language 'fr))
        (should-not (equal english (lispm-desktop--compute-render-key win)))))))

(ert-deftest lispm-desktop-test-surface-replay-tty-ready ()
  "A terminal completing its image probe during replay needs a fresh page."
  (lispm-desktop-test--with-replay-window win
    (let ((draws 0) ready)
      (cl-letf (((symbol-function 'display-images-p) #'ignore)
                ((symbol-function 'lispm-desktop-tty-images-p) (lambda () ready))
                ((symbol-function 'lispm-desktop--text-desktop)
                 (lambda (_width _height image)
                   (pcase (cl-incf draws)
                     (1 (lispm-desktop--on-window-change win))
                     (2 (setq ready t)
                        (run-hooks 'lispm-desktop-tty-images-ready-hook)))
                   (if image "images" "text"))))
        (lispm-desktop-test--finish-render-replay win)
        (should (equal (buffer-string) "images"))))))

(ert-deftest lispm-desktop-test-surface-replay-changed-listener-output ()
  "A Listener reply arriving after SVG construction must appear in the image."
  (lispm-desktop-test--with-replay-window win
    (let ((lispm-desktop-look 'genera)
          (lispm-desktop-genera--listener-input "")
          (lispm-desktop-genera--listener-working-text nil)
          (lispm-desktop-genera--listener-output "OldOutput")
          (lispm-desktop-genera--mirror-timer nil)
          (draws 0))
      (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 1254))
                ((symbol-function 'window-body-height) (lambda (&rest _) 738))
                ((symbol-function 'frame-char-width) (lambda (&rest _) 7))
                ((symbol-function 'frame-char-height) (lambda (&rest _) 16))
                ((symbol-function 'display-images-p) #'always)
                ((symbol-function 'lispm-desktop-genera--native-root-p) #'ignore)
                ((symbol-function 'lispm-desktop-genera-agent-ready-p) #'always)
                ((symbol-function 'image-flush) #'ignore)
                ((symbol-function 'create-image)
                 (lambda (data type _data-p &rest props)
                   (pcase (cl-incf draws)
                     (1 (lispm-desktop--on-window-change win))
                     (2 (setq lispm-desktop-genera--listener-output "NewOutput")
                        (lispm-desktop-genera--draw-desktop-listener)))
                   (append (list 'image :type type :data data) props))))
        (lispm-desktop-test--finish-render-replay win)
        (let* ((image (cadr (get-text-property (point-min) 'display)))
               (svg (plist-get (cdr image) :data))
               (reply (and (string-match "[A-Za-z]+Output" svg) (match-string 0 svg))))
          (should (equal reply "NewOutput"))
          (should (equal (get-text-property (point-min) 'lispm-desktop-listener-output)
                         reply))
          (should (lispm-desktop-genera--update-listener-row win)))))))

(ert-deftest lispm-desktop-test-surface-resize-coalesces-and-cancels ()
  "Resize bursts schedule one trailing render, including a return to old size."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (insert "desktop")
      (let* ((buf (current-buffer))
             (win (selected-window))
             (noninteractive nil)
             (lispm-desktop--render-timer nil)
             (lispm-desktop--render-key 'old)
             (key 'new) (scheduled nil) (cancelled nil) (renders 0))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'lispm-desktop--compute-render-key) (lambda (_) key))
                  ((symbol-function 'timerp) (lambda (v) (memq v scheduled)))
                  ((symbol-function 'cancel-timer) (lambda (v) (push v cancelled)))
                  ((symbol-function 'run-at-time)
                   (lambda (delay repeat callback &rest _)
                     (should (= delay lispm-desktop-render-debounce))
                     (should-not repeat)
                     (let ((timer (list callback))) (push timer scheduled) timer)))
                  ((symbol-function 'lispm-desktop--render)
                   (lambda (_) (setq renders (1+ renders)))))
          (dotimes (_ 20) (lispm-desktop--on-window-change win))
          (should (= renders 0))
          (should (= (length cancelled) 19))
          ;; A canceled callback must not consume the newest request.
          (let ((latest lispm-desktop--render-timer)
                (oldest (car (last scheduled))))
            (funcall (car oldest))
            (should (eq latest lispm-desktop--render-timer))
            (should (zerop renders)))
          (setq key 'old)
          (lispm-desktop--on-window-change win)
          (should (= (length cancelled) 20))
          (should-not lispm-desktop--render-timer)
          (setq key 'final)
          (lispm-desktop--on-window-change win)
          (funcall (car lispm-desktop--render-timer))
          (should (= renders 1))
          (should-not lispm-desktop--render-timer)
          ;; A queued callback must not paint into a repurposed window.
          (lispm-desktop--on-window-change win)
          (let ((callback (car lispm-desktop--render-timer)))
            (with-temp-buffer
              (set-window-buffer win (current-buffer))
              (funcall callback)
              (should (= renders 1)))))))))

(ert-deftest lispm-desktop-test-surface-nested-resize-keeps-one-listener ()
  "A resize during SVG construction leaves one canvas at the final size."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((buf (current-buffer))
             (win (selected-window))
             (lispm-desktop-look 'genera)
             (lispm-desktop-platinum-coach-mark nil)
             (lispm-desktop-genera--listener-input "")
             (lispm-desktop-genera--listener-working-text nil)
             (lispm-desktop-genera--listener-output "Ready.")
             (lispm-desktop--render-timer nil)
             (width 1254) (height 738) (draws 0)
             (svg (symbol-function 'lispm-desktop--svg)))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'window-body-width) (lambda (&rest _) width))
                  ((symbol-function 'window-body-height) (lambda (&rest _) height))
                  ((symbol-function 'frame-char-width) (lambda (&rest _) 7))
                  ((symbol-function 'frame-char-height) (lambda (&rest _) 16))
                  ((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'lispm-desktop-genera--native-root-p) #'ignore)
                  ((symbol-function 'lispm-desktop-genera-agent-ready-p) #'always)
                  ((symbol-function 'image-flush) #'ignore)
                  ((symbol-function 'create-image)
                   (lambda (data type _data-p &rest props)
                     (append (list 'image :type type :data data) props)))
                  ((symbol-function 'lispm-desktop--svg)
                   (lambda (&rest args)
                     (when (= (cl-incf draws) 1)
                       (setq width 1289 height 827)
                       (let ((noninteractive nil))
                         (lispm-desktop--on-window-change win)))
                     (apply svg args))))
          (lispm-desktop--render win)
          (should (= draws 2))
          (should-not lispm-desktop--render-timer)
          (should (lispm-desktop-genera--update-listener-row win))
          (should (= (count-matches "Command:" (point-min) (point-max)) 1))
          (should (= (count-lines (point-min) (point-max)) 3))
          (should (get-text-property (window-point win) 'lispm-desktop-welcome-cursor))
          (should (equal (car (get-text-property 1 'display)) '(slice 0 0 1289 265)))
          (should (eq (cadr (get-text-property 1 'display)) lispm-desktop--image))
          (should (equal (car (get-text-property (1- (point-max)) 'display))
                         '(slice 0 285 1289 541))))))))

(ert-deftest lispm-desktop-test-surface-nested-requests-are-bounded ()
  "Every draw requests more draws, but only one follow-up runs."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (let ((buf (current-buffer)) (win (selected-window)) (draws 0)
            (lispm-desktop--render-timer nil))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop--compute-render-key) #'ignore)
                  ((symbol-function 'lispm-desktop--text-desktop)
                   (lambda (&rest _)
                     (should (<= (cl-incf draws) 2))
                     (with-temp-buffer
                       (dotimes (_ 5) (lispm-desktop--render)))
                     (format "pass %d" draws))))
          (lispm-desktop--render win)
          (should (equal (buffer-string) "pass 2"))
          (should-not lispm-desktop--render-timer))))))

(ert-deftest lispm-desktop-test-surface-resize-during-replay-defers-latest-size ()
  "Continued resizing during the replay schedules just one more draw."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (insert "previous")
      (let ((buf (current-buffer)) (win (selected-window))
            (width 80) (draws 0) (scheduled nil)
            (lispm-desktop--render-timer nil))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop--compute-render-key) #'ignore)
                  ((symbol-function 'window-body-width) (lambda (&rest _) width))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat callback)
                     (push callback scheduled)
                     callback))
                  ((symbol-function 'lispm-desktop--text-desktop)
                   (lambda (columns &rest _)
                     (when (<= (cl-incf draws) 2)
                       (cl-incf width)
                       (lispm-desktop--on-window-change (window-frame win)))
                     (number-to-string columns))))
          (lispm-desktop--render win)
          (should (= draws 2))
          (should (= (length scheduled) 1))
          (should (equal (buffer-string) "previous"))
          (funcall (car scheduled))
          (should-not lispm-desktop--render-timer)
          (should (= draws 3))
          (should (equal (buffer-string) "82")))))))

(ert-deftest lispm-desktop-test-surface-failed-or-stale-draw-keeps-previous-page ()
  "Recover after a failed draw and leave a repurposed window alone."
  (with-temp-buffer
    (save-window-excursion
      (insert "previous")
      (let ((buf (current-buffer)) (win (selected-window))
            (other (window-buffer))
            (lispm-desktop--render-timer nil))
        (set-window-buffer win buf)
        (setq-local lispm-desktop--hits '((old 0 0 10 10))
                    lispm-desktop-genera--welcome-cursor-xy '(12 . 34))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () buf))
                  ((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop--compute-render-key) #'ignore)
                  ((symbol-function 'lispm-desktop--text-desktop)
                   (lambda (&rest _)
                     (setq lispm-desktop--hits nil)
                     (error "Build failed"))))
          (should-error (lispm-desktop--render win))
          (should (equal (buffer-string) "previous"))
          (should (equal lispm-desktop--hits '((old 0 0 10 10))))
          (should (equal lispm-desktop-genera--welcome-cursor-xy '(12 . 34)))
          (cl-letf (((symbol-function 'lispm-desktop--text-desktop)
                     (lambda (&rest _) (set-window-buffer win other) "stale")))
            (lispm-desktop--render win))
          (should (eq (window-buffer win) other))
          (should (equal (buffer-string) "previous"))
          (set-window-buffer win buf)
          (cl-letf (((symbol-function 'lispm-desktop--text-desktop)
                     (lambda (&rest _) "recovered")))
            (lispm-desktop--render win))
          (should (equal (buffer-string) "recovered")))))))

(ert-deftest lispm-desktop-test-surface-render-inputs-tracks-genera-transcript-and-picture ()
  "Genera render inputs change when transcript or wallpaper changes."
  (lispm-desktop-test--with-replay-window win
    (let ((lispm-desktop-look 'genera)
          (lispm-desktop-genera--listener-transcript '("old"))
          (lispm-desktop-picture nil))
      (let ((before (lispm-desktop--render-inputs win)))
        (let ((lispm-desktop-genera--listener-transcript '("old" "new")))
          (should-not (equal before (lispm-desktop--render-inputs win))))
        (cl-letf (((symbol-function 'lispm-desktop--picture-in-use)
                   (lambda () '("/tmp/wall.png" . fill))))
          (should-not (equal before (lispm-desktop--render-inputs win))))))))

(provide 'lispm-desktop-test-render-replay)
;;; lispm-desktop-test-render-replay.el ends here
