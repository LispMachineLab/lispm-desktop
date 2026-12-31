;;; lispm-desktop-test-screenshot-targets.el --- Screenshot targets  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise target selection without a graphical display or a capture backend.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-automation)
(require 'lispm-desktop-editor)
(require 'lispm-desktop-browser)

(ert-deftest lispm-desktop-test-screenshot-target-workspaces ()
  "Only the foreground application can claim the screen of its workspace."
  (let ((lispm-desktop-app-window--frames nil)
        (lispm-desktop-editor--frame nil)
        (lispm-desktop-browser--frame nil)
        (lispm-desktop-browser-floating nil)
        (lispm-desktop-apps--frontmost 'editor)
        (screen (selected-frame))
        (workspace "Home"))
    (cl-letf (((symbol-function 'tab-bar--current-tab)
               (lambda (&optional _tabs _frame) `((name . ,workspace)))))
      (dolist (target (list 'editor nil 'desktop 'selected screen))
        (should (eq (lispm-desktop-automation--resolve-target-frame target) screen)))
      (should-error (lispm-desktop-automation--resolve-target-frame 'browser)
                    :type 'lispm-desktop-automation-target-error)
      (setq workspace lispm-desktop-browser-workspace-name)
      (should-error (lispm-desktop-automation--resolve-target-frame 'editor)
                    :type 'lispm-desktop-automation-target-error)
      (setq lispm-desktop-apps--frontmost 'browser)
      (should (eq (lispm-desktop-automation--resolve-target-frame 'browser) screen))
      (setq workspace lispm-desktop-tab-name)
      (should-error (lispm-desktop-automation--resolve-target-frame 'browser)
                    :type 'lispm-desktop-automation-target-error)
      (setq lispm-desktop-apps--frontmost 'editor)
      (should-error (lispm-desktop-automation--resolve-target-frame 'editor)
                    :type 'lispm-desktop-automation-target-error))))

(ert-deftest lispm-desktop-test-screenshot-target-modals ()
  "Select prompt kinds in visible stacking order, including unregistered dialogs."
  (let* ((screen (selected-frame))
         (lispm-desktop-app-window--frames '((prompt . back)))
         (stack '(pooled hidden buried front back))
         (frames '((back . prompt) (front . prompt) (buried . prompt)
                   (hidden . prompt) (pooled . prompt) (chooser . finder-choose))))
    (cl-letf (((symbol-function 'frame-list) (lambda () (mapcar #'car frames)))
              ((symbol-function 'frame-list-z-order)
               (lambda (&optional root) (if root stack '(chooser))))
              ((symbol-function 'frame-parent)
               (lambda (&optional frame) (and (memq frame stack) screen)))
              ((symbol-function 'frame-live-p)
               (lambda (frame) (or (eq frame screen) (assq frame frames))))
              ((symbol-function 'frame-visible-p)
               (lambda (frame) (unless (eq frame 'hidden) t)))
              ((symbol-function 'frame-parameter)
               (lambda (frame key)
                 (pcase key
                   ('lispm-desktop-window (and (assq frame frames) t))
                   ('lispm-desktop-window-kind (alist-get frame frames))
                   ('lispm-desktop-app 'editor)
                   ('lispm-desktop-out (and (eq frame 'chooser) screen))
                   ('lispm-desktop-pooled (eq frame 'pooled))
                   ('lispm-desktop-buried (eq frame 'buried))))))
      (should (eq 'front (lispm-desktop-automation--resolve-target-frame 'prompt)))
      (setq lispm-desktop-app-window--frames nil)
      (should (eq 'chooser (lispm-desktop-automation--resolve-target-frame 'finder-choose)))
      (setq stack '(buried hidden pooled back front))
      (should (eq 'back (lispm-desktop-automation--resolve-target-frame 'prompt)))
      (setq stack '(buried hidden pooled))
      (should-error (lispm-desktop-automation--resolve-target-frame 'prompt)
                    :type 'lispm-desktop-automation-target-error)
      (setq lispm-desktop-app-window--frames '((prompt . buried) (editor . chooser)))
      (dolist (id '(prompt editor))
        (should-error (lispm-desktop-automation--resolve-target-frame id)
                      :type 'lispm-desktop-automation-target-error))
      (setq lispm-desktop-app-window--frames '((prompt . front)))
      (should (eq 'front (lispm-desktop-automation--resolve-target-frame 'prompt))))))

(provide 'lispm-desktop-test-screenshot-targets)
;;; lispm-desktop-test-screenshot-targets.el ends here
