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

(provide 'lispm-desktop-test-render-replay)
;;; lispm-desktop-test-render-replay.el ends here
