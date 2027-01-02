;;; lispm-desktop-automation-input-test.el --- In-process desktop input  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Use the real Emacs command loop and real LispM UI presses.  Batch
;; Emacs has no glyph matrix, so supply only the geometry of the glyphs.

;;; Code:

(require 'ert)
(require 'lispm-ui-controls)
(require 'lispm-desktop-automation-input)

(defun lispm-desktop-automation-input-test--glyph (point window)
  "Return a synthetic mouse position for POINT in WINDOW."
  (list window point '(5 . 3) 0 nil point '(5 . 3) nil '(0 . 0) '(1 . 1)))

(ert-deftest lispm-desktop-automation-input-delivers-local-keys-and-unicode ()
  "Use the target keymap even when a test buffer is current."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((unread-command-events '(?Z)))
        (use-local-map (make-sparse-keymap))
        (local-set-key (kbd "<f61>") (lambda () (interactive) (insert "!")))
        (with-temp-buffer
          (lispm-desktop-automation-type "你好 λ" :window "selected")
          (lispm-desktop-automation-key "<f61>" :window (selected-frame))
          (should (zerop (buffer-size))))
        (should (equal (buffer-string) "你好 λ!"))
        (should (equal unread-command-events '(?Z)))))))

(ert-deftest lispm-desktop-automation-input-rejects-incomplete-keys-and-stale-targets ()
  "Signal for an incomplete binding or a target that changed during redraw."
  (dolist (keys '("C-x" "<lispm-unbound>"))
    (should-error (lispm-desktop-automation-key keys)
                  :type 'lispm-desktop-automation-target-error))
  (let ((target (selected-frame)))
    (cl-letf (((symbol-function 'lispm-desktop-automation--resolve-target-frame)
               (lambda (_) (prog1 target (setq target 'changed)))))
      (should-error (lispm-desktop-automation-type "unsafe")
                    :type 'lispm-desktop-automation-target-error))))

(ert-deftest lispm-desktop-automation-input-refuses-ambiguous-and-hidden-text ()
  "A hidden, absent or ambiguous label must never dispatch a click."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Home Home " (propertize "Hidden" 'invisible t) " End")
      (let ((before (point)))
        (cl-letf (((symbol-function 'posn-at-point)
                   #'lispm-desktop-automation-input-test--glyph))
          (dolist (label '("" "Home" "home" "Missing" "Hidden" "Home Hidden End"))
            (should-error (lispm-desktop-automation-click-text label)
                          :type 'lispm-desktop-automation-target-error))
          (should (= 2 (length (lispm-desktop-automation-text-positions "Home"))))
          (should (= before (point))))))))

(ert-deftest lispm-desktop-automation-input-counts-distinct-controls ()
  "Distinguish adjacent buttons and count each caption only once."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (propertize "  Run  " 'lispm-ui-label "Run"))
      (dotimes (_ 2)
        (insert-text-button " " 'lispm-ui-label "Open"))
      (cl-letf (((symbol-function 'posn-at-point)
                 #'lispm-desktop-automation-input-test--glyph))
        (should (length= (lispm-desktop-automation-text-positions "Run") 1))
        (should (length= (lispm-desktop-automation-text-positions "Open") 2))))))

(ert-deftest lispm-desktop-automation-input-clicks-a-lispm-image-button-once ()
  "Dispatch the real press tracker and let it consume its own release."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((count 0))
        (insert "Title: " (make-text-button
                           " " nil 'lispm-ui-label "Open" 'lispm-ui-pressed "pressed"
                           'keymap lispm-ui-push-button-map
                           'action (lambda (_) (cl-incf count))))
        (cl-letf (((symbol-function 'posn-at-point)
                   #'lispm-desktop-automation-input-test--glyph))
          (lispm-desktop-automation-click-text "Open")
          (should (= count 1)))))))

(ert-deftest lispm-desktop-automation-input-clicks-text-with-a-local-mouse-map ()
  "Honor a release binding on buffer text, even away from point."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((map (make-sparse-keymap))
            hit)
        (keymap-set map "<down-mouse-1>" #'ignore)
        (keymap-set map "<mouse-1>" (lambda (event)
                                      (interactive "e")
                                      (setq hit (posn-point (event-end event)))))
        (insert "Press " (propertize "Run" 'keymap map) " now")
        (cl-letf (((symbol-function 'posn-at-point)
                   #'lispm-desktop-automation-input-test--glyph))
          (lispm-desktop-automation-click-text "Run")
          (should (= hit 7)))))))

(ert-deftest lispm-desktop-automation-input-scopes-pointer-on-failure ()
  "Sample the synthetic pointer and restore it on a nonlocal exit."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Button")
      (pcase-let* ((original (symbol-function 'mouse-pixel-position))
                   (last-command-event ?X)
                   (last-input-event ?Y)
                   (unread-command-events '(?Z))
                   (`(,left ,top . ,_) (window-inside-pixel-edges))
                   (x (+ left 5))
                   (y (+ top 3))
                   (sample nil))
        (use-local-map (make-sparse-keymap))
        (local-set-key [down-mouse-1]
                       (lambda ()
                         (interactive)
                         (setq sample (mouse-pixel-position))
                         (signal 'user-error '("Button failed"))))
        (cl-letf (((symbol-function 'posn-at-x-y)
                   (lambda (px py frame)
                     (should (equal (list px py frame) (list x y (selected-frame))))
                     (lispm-desktop-automation-input-test--glyph 2 (selected-window)))))
          (should-error (lispm-desktop-automation-click -1 0)
                        :type 'lispm-desktop-automation-target-error)
          (should-error (lispm-desktop-automation-click x y) :type 'user-error)
          (should (equal sample (cons (selected-frame) (cons x y))))
          (should (eq original (symbol-function 'mouse-pixel-position)))
          (should (eql ?X last-command-event))
          (should (eql ?Y last-input-event))
          (should (equal unread-command-events '(?Z))))))))

(provide 'lispm-desktop-automation-input-test)
;;; lispm-desktop-automation-input-test.el ends here
