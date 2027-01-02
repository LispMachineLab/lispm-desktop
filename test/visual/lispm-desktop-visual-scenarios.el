;;; lispm-desktop-visual-scenarios.el --- Desktop release scenarios  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Load the real surface and editor independently of desktop startup.
;; A fixture may mount a view.  Subsequent actions use its normal keymaps.

;;; Code:

(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-visual)
(require 'lispm-desktop-editor)
(require 'lispm-desktop-genera)

(defun lispm-desktop-visual--icon (id)
  "Locate the painted desktop icon ID in logical frame pixels."
  (let ((hit (assq id lispm-desktop--hits)))
    (should hit)
    (pcase-let ((`(,_ ,left ,top ,right ,bottom) hit)
                (`(,x ,y . ,_) (window-inside-pixel-edges)))
      (should (<= 0 left right (window-body-width nil t)))
      (should (<= 0 top bottom (window-body-height nil t)))
      (list (+ x left) (+ y top) (- right left) (- bottom top)))))

(defun lispm-desktop-visual--check-selection (idle selected icon)
  "Check that both parts of ICON change from IDLE to SELECTED."
  (pcase-let ((`(,x ,y ,width ,height) icon)
              (size lispm-desktop-icon-size))
    (lispm-desktop-visual-compare
     idle selected :region (list x y width size) :min 32 :max nil)
    (lispm-desktop-visual-compare
     idle selected :region (list x (+ y size) width (- height size)) :min 32 :max nil)))

(ert-deftest lispm-desktop-visual-icon-selection ()
  "Check pointer selection, keyboard navigation and the restored desktop."
  :tags '(lispm-visual)
  (switch-to-buffer (lispm-desktop-buffer))
  (lispm-desktop--render (selected-window))
  (should-not lispm-desktop--selected)
  (let* ((idle (lispm-desktop-visual-capture "desktop"))
         (home (lispm-desktop-visual--icon 'home))
         (editor (lispm-desktop-visual--icon 'editor)))
    (pcase-let ((`(,x ,y ,width ,_) home))
      (lispm-desktop-automation-click (+ x (/ width 2)) (+ y (/ lispm-desktop-icon-size 2))))
    (should (eq 'home lispm-desktop--selected))
    (let ((clicked (lispm-desktop-visual-capture "home")))
      (lispm-desktop-visual--check-selection idle clicked home)
      (lispm-desktop-visual-compare idle clicked :region editor))
    (lispm-desktop-automation-key "<down>")
    (should (eq 'editor lispm-desktop--selected))
    (let ((moved (lispm-desktop-visual-capture "editor")))
      (lispm-desktop-visual-compare idle moved :region home)
      (lispm-desktop-visual--check-selection idle moved editor))
    (lispm-desktop-automation-key "<escape>")
    (should-not lispm-desktop--selected)
    (lispm-desktop-visual-compare idle (lispm-desktop-visual-capture "restored"))))

(ert-deftest lispm-desktop-visual-listener ()
  "Check button focus, prompt hit testing, typed text and local evaluation."
  :tags '(lispm-visual)
  (switch-to-buffer (lispm-desktop-editor-splash-buffer))
  (setq-local mode-line-format nil)
  (lispm-desktop-editor--render-splash (selected-window) t)
  (lispm-desktop-visual-wait-for-text "Command: █")
  (let* ((file (lispm-desktop-visual-wait-for-text "New File…"))
         (button (lispm-desktop-visual-glyph-region file))
         (ready (lispm-desktop-visual-capture "ready")))
    (should (posn-image file))
    (lispm-desktop-automation-key "TAB")
    (should (eq 'file lispm-desktop-editor--splash-focused))
    (should-not (lispm-desktop-automation-text-positions "Command: █"))
    (lispm-desktop-visual-compare
     ready (lispm-desktop-visual-capture "focused") :region button :min 8 :max nil)
    (lispm-desktop-automation-click-text "Command:")
    (should-not lispm-desktop-editor--splash-focused)
    (lispm-desktop-visual-wait-for-text "Command: █")
    (lispm-desktop-visual-compare ready (lispm-desktop-visual-capture "prompt"))
    (lispm-desktop-automation-type "(+ 40 2)")
    (should (equal lispm-desktop-genera--listener-input "(+ 40 2)"))
    (lispm-desktop-visual-wait-for-text "(+ 40 2)█")
    (let ((digit (lispm-desktop-visual-wait-for-text "40 2)")))
      (lispm-desktop-visual-compare
       ready (lispm-desktop-visual-capture "typed")
       :region (lispm-desktop-visual-glyph-region digit) :min 4 :max nil))
    (lispm-desktop-automation-key "RET")
    (lispm-desktop-visual-wait-for-text "(+ 40 2) => 42")
    (should (equal lispm-desktop-genera--listener-input ""))
    (should-not lispm-desktop-genera--listener-ai-active)
    ;; Hold the layout and prompt constant.  Clearing the prompt alone
    ;; must never count as painting the answer.
    (let* ((result (lispm-desktop-visual-capture "result"))
           (digit (lispm-desktop-visual-wait-for-text "42"))
           (area (lispm-desktop-visual-glyph-region digit)))
      (lispm-desktop-automation-type "(+ 50 2)")
      (lispm-desktop-automation-key "RET")
      (lispm-desktop-visual-wait-for-text "(+ 50 2) => 52")
      (should (equal area (lispm-desktop-visual-glyph-region
                           (lispm-desktop-visual-wait-for-text "52"))))
      (lispm-desktop-visual-compare
       result (lispm-desktop-visual-capture "recomputed")
       :region area :min 4 :max nil))))

(provide 'lispm-desktop-visual-scenarios)
;;; lispm-desktop-visual-scenarios.el ends here
