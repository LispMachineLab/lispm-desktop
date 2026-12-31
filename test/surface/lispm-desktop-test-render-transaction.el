;;; lispm-desktop-test-render-transaction.el --- Desktop render rollback  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise render callbacks and failures after the page has been built.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-desktop-surface)

(ert-deftest lispm-desktop-test-surface-visibility-callback-switches-buffer ()
  "An icon visibility callback cannot redirect the desktop into another buffer."
  (with-temp-buffer
    (insert "Keep this text")
    (setq buffer-read-only t)
    (let ((other (current-buffer)) called)
      (with-temp-buffer
        (save-window-excursion
          (set-window-buffer (selected-window) (current-buffer))
          (insert "previous")
          (let* ((desktop (current-buffer))
                 (lispm-desktop--render-timer nil)
                 (lispm-desktop-look 'platinum)
                 (lispm-desktop-aliases nil)
                 (lispm-desktop-items
                  (list (list 'demo :visible (lambda ()
                                               (setq called t)
                                               (set-buffer other)
                                               nil)))))
            (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () desktop))
                      ((symbol-function 'display-images-p) #'ignore)
                      ((symbol-function 'lispm-desktop-tty-images-p) #'ignore)
                      ((symbol-function 'lispm-desktop-tty-images-show) #'ignore))
              (lispm-desktop--render (selected-window))
              (should called)
              (should (equal (with-current-buffer other (buffer-string)) "Keep this text"))
              (should (eq (current-buffer) desktop))
              (should (> (buffer-size) 0))
              (should-not (equal (buffer-string) "previous"))
              (should (equal lispm-desktop--render-key
                             (lispm-desktop--compute-render-key (selected-window)))))))))))

(defun lispm-desktop-test--assert-render-rollback (failure)
  "Fail at FAILURE, verify the old desktop, then draw successfully."
  (with-temp-buffer
    (save-window-excursion
      (let* ((desktop (current-buffer))
             (win (selected-window))
             (tty (eq failure 'tty-file))
             (old-image '(image :type svg :data "<svg id='old'/>"))
             (new-image '(image :type svg :data "<svg id='new'/>"))
             (page (propertize "previous" 'display old-image))
             (lispm-desktop-look 'platinum)
             (lispm-desktop-items '((home :label "Home" :icon "hard-disk-32" :help "Home")))
             (lispm-desktop-aliases nil)
             (lispm-desktop--render-timer nil)
             (lispm-desktop-tty-images--wanted nil)
             (lispm-desktop-platinum-coach-mark nil)
             (insert-canvas (symbol-function 'lispm-desktop-genera-insert-canvas)))
        (set-window-buffer win desktop)
        (buffer-disable-undo)
        (insert page)
        (goto-char 4)
        (set-window-point win 4)
        (setq-local buffer-read-only t
                    lispm-desktop--image old-image
                    lispm-desktop--render-key 'old-key
                    lispm-desktop--hits '((old 0 0 10 10))
                    lispm-desktop-genera--welcome-cursor-xy '(12 . 34)
                    lispm-desktop--drawn-coach-mark '(icon . old))
        (cl-letf (((symbol-function 'lispm-desktop-buffer) (lambda () desktop))
                  ((symbol-function 'display-images-p) (lambda (&rest _) (not tty)))
                  ((symbol-function 'lispm-desktop--picture-in-use) #'ignore)
                  ((symbol-function 'lispm-desktop--svg)
                   (lambda (&rest _) (setq lispm-desktop--hits nil) "<svg/>"))
                  ((symbol-function 'create-image) (lambda (&rest _) new-image))
                  ((symbol-function 'lispm-desktop-genera-insert-canvas)
                   (lambda (&rest args)
                     (when (eq failure 'canvas)
                       (insert "partial")
                       (error "Failed canvas"))
                     (apply insert-canvas args)))
                  ((symbol-function 'image-flush)
                   (lambda (&rest _) (when (eq failure 'flush) (error "Failed flush"))))
                  ((symbol-function 'lispm-desktop-tty-images-p) #'always)
                  ((symbol-function 'lispm-desktop-tty-images--schedule) #'ignore)
                  ((symbol-function 'lispm-desktop-tty-images--file)
                   (lambda (&rest _)
                     (when (eq failure 'tty-file) (signal 'file-error '("Failed tty-file")))
                     '("home.png" 16 16))))
          (should (equal (cadr (should-error (lispm-desktop--render win)))
                         (format "Failed %s" failure)))
          (should (equal-including-properties page (buffer-string)))
          (should (eq lispm-desktop--image old-image))
          (should (eq lispm-desktop--render-key 'old-key))
          (should (equal lispm-desktop--hits '((old 0 0 10 10))))
          (should (equal lispm-desktop-genera--welcome-cursor-xy '(12 . 34)))
          (should (equal lispm-desktop--drawn-coach-mark '(icon . old)))
          (should (eq buffer-undo-list t))
          (should (= (point) (window-point win) 4))
          (setq failure nil)
          (lispm-desktop--render win)
          (should (eq buffer-undo-list t))
          (should-not (equal (buffer-string) page))
          (should (equal lispm-desktop--render-key (lispm-desktop--compute-render-key win)))
          (if tty
              (should lispm-desktop-tty-images--wanted)
            (should (eq (get-text-property (point-min) 'display) new-image))))))))

(ert-deftest lispm-desktop-test-surface-canvas-rollback-without-undo ()
  "An interrupted canvas insertion restores the page and cursor without undo."
  (lispm-desktop-test--assert-render-rollback 'canvas))

(ert-deftest lispm-desktop-test-surface-image-flush-rollback ()
  "An image flush failure preserves the previous canvas and hit regions."
  (lispm-desktop-test--assert-render-rollback 'flush))

(ert-deftest lispm-desktop-test-surface-tty-file-rollback ()
  "An unwritable TTY icon cache leaves the previous desktop intact."
  (lispm-desktop-test--assert-render-rollback 'tty-file))

(ert-deftest lispm-desktop-test-surface-tty-rollback-keeps-neighbor-icons ()
  "A canceled desktop draw must preserve icons added in another window."
  (with-temp-buffer
    (save-window-excursion
      (let ((win (selected-window)) (other (split-window-right))
            (lispm-desktop-buffer-name (buffer-name))
            (lispm-desktop--render-timer nil)
            (lispm-desktop-tty-images--wanted nil))
        (set-window-buffer win (current-buffer))
        (insert "previous")
        (cl-letf (((symbol-function 'display-images-p) #'ignore)
                  ((symbol-function 'lispm-desktop--text-desktop) (lambda (&rest _) "new"))
                  ((symbol-function 'lispm-desktop-tty-images--file)
                   (lambda (&rest _) '("icon.png" 16 16)))
                  ((symbol-function 'lispm-desktop-tty-images--schedule) #'ignore))
          (lispm-desktop-tty-images-show win '((home "home" nil 0 0 2 1)))
          (cl-letf (((symbol-function 'lispm-desktop-tty-images--schedule)
                     (lambda ()
                       (unless (eq (window-buffer win) (window-buffer other))
                         (set-window-buffer win (window-buffer other))
                         (lispm-desktop-tty-images-show other '((doc "doc" nil 0 0 2 1)))))))
            (lispm-desktop--render win))
          (should (equal (buffer-string) "previous"))
          (let ((keys (mapcar #'car lispm-desktop-tty-images--wanted)))
            (should (member (cons win 'home) keys))
            (should (member (cons other 'doc) keys))))))))

(provide 'lispm-desktop-test-render-transaction)
;;; lispm-desktop-test-render-transaction.el ends here
