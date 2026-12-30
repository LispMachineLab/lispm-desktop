;; -*- lexical-binding: t; -*-
;;; lispm-desktop-welcome-test.el --- Welcome interaction regressions
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded after lispm-desktop-test.el, which isolates optional applications.

;;; Code:

(require 'ert)
(require 'cl-lib)

(ert-deftest lispm-desktop-welcome-actions-dispatch ()
  "Use full key sequences and dispatch the terminal action on Return."
  (cl-letf (((symbol-function 'lispm-desktop-agent-enabled-p) #'always))
    (let ((actions (lispm-desktop-genera-welcome-actions))
          (lispm-desktop-editor--splash-focused 'terminal)
          (lispm-desktop-genera--listener-input "")
          (lispm-desktop-genera--listener-working-text nil)
          called)
      (should (equal (nth 3 (assq 'project actions)) "C-x p p"))
      (should (equal (nth 3 (assq 'agent actions)) "C-c a l"))
      (should (eq (nth 2 (assq 'terminal actions)) 'lispm-desktop-eat-new))
      (cl-letf (((symbol-function 'lispm-desktop-eat-new)
                 (lambda () (interactive) (setq called t))))
        (call-interactively #'lispm-desktop-editor-splash-ret)
        (should called)))))

(ert-deftest lispm-desktop-welcome-input-fits-split ()
  "Keep input and button hit boxes inside a narrow pane."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-input "(+ 1 2)"))
      (dolist (size '((266 355) (343 355) (440 360) (190 140)))
        (pcase-let* ((`(,w ,h) size)
                     (svg (lispm-desktop-genera-welcome-svg w h t)))
          (should (string-search "(+ 1 2)█" svg))
          (should (assq 'command lispm-desktop-genera--welcome-hits))
          (pcase-dolist (`(,_ ,x ,y ,width ,height) lispm-desktop-genera--welcome-hits)
            (should (<= 0 x (+ x width) w))
            (should (<= 0 y (+ y height) h))))))))

(provide 'lispm-desktop-welcome-test)
;;; lispm-desktop-welcome-test.el ends here
