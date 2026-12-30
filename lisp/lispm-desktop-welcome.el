;;; lispm-desktop-welcome.el --- Welcome page actions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Track the pointer with the standard push button code, keeping the
;; welcome page's keyboard bindings for input and navigation.

;;; Code:

(require 'button)
(require 'lispm-ui-controls)
(require 'lispm-ui-draw)
(require 'lispm-ui-look)
(require 'lispm-ui-look-glow)
(require 'lispm-ui-modal)
(require 'lispm-ui-text)
(require 'lispm-ui-tokens)

(declare-function lispm-desktop-editor--choose-action "lispm-desktop-editor" (key))

(defun lispm-desktop-welcome--legacy-press (event)
  "Track EVENT without swapping images on older LispM UI releases."
  (interactive "e")
  (let* ((start (event-start event))
         (win (posn-window start))
         (pt (posn-point start)))
    (when (and (window-live-p win) (integerp pt))
      (select-window win)
      (let ((buffer (current-buffer))
            (tick (buffer-chars-modified-tick)))
        (when (and (lispm-ui-modal-hold
                    (lambda (release)
                      (let ((end (event-end release)))
                        (and (eq (posn-window end) win) (eql (posn-point end) pt))))
                    #'ignore)
                   (window-live-p win) (eq (window-buffer win) buffer)
                   (eq (current-buffer) buffer) (= tick (buffer-chars-modified-tick))
                   (<= (point-min) pt) (< pt (point-max)))
          (push-button pt))))))

(defvar-keymap lispm-desktop-welcome--mouse-map
  :doc "Track mouse presses without shadowing the welcome keyboard map."
  "<down-mouse-1>" (if (fboundp 'lispm-ui-mouse-push)
                       #'lispm-ui-mouse-push
                     #'lispm-desktop-welcome--legacy-press)
  "<mouse-1>" #'ignore
  "<drag-mouse-1>" #'ignore)

(defun lispm-desktop-welcome--button-svg (label shortcut width state)
  "Draw LABEL and SHORTCUT in a WIDTH pixel action in STATE."
  (let* ((palette lispm-ui-current-palette)
         (body (- width 6))
         (svg (svg-create width (+ lispm-ui-button-height 6)))
         (pc (eq (lispm-ui-look-family) 'pc))
         (mono (or (eq lispm-ui-look 'genera) (eq (lispm-ui-look-family) 'genera)))
         (focus (eq state 'focus))
         (pressed (eq state 'pressed))
         (inverse (and mono (or focus pressed)))
         (down (when (or inverse pressed) 'pressed))
         (ink (cond (inverse (plist-get palette :content))
                    ((and down (lispm-ui-glow-p))
                     (lispm-ui-ensure-contrast (lispm-ui-glow-color palette :pressed-text)
                                               (lispm-ui-glow-color palette :pressed)))
                    ((and down (not pc))
                     (plist-get (lispm-ui-push-button-colors palette down) :label))
                    (t (plist-get palette :text))))
         (space (- width 24))
         (hint (and shortcut (lispm-ui-text-width shortcut 'lispm-ui-list)))
         (show (and hint (>= space (+ hint 44))))
         (room (if show (- space hint 10) space))
         (offset (if (and pc pressed) 1 0)))
    (lispm-ui-svg-push-button svg 3 3 palette "" body :state down
                              :focused (and focus (not pc) (not mono)))
    (when (and pc focus)
      (lispm-ui-svg-focus-ring svg 3 3 body lispm-ui-button-height 0 palette))
    (when (and mono pressed)
      (lispm-ui-svg-outline svg 5 5 (- body 4) (- lispm-ui-button-height 4) ink))
    (lispm-ui-svg-label svg (lispm-ui-text-fit label room 'lispm-ui-title)
                        (+ 12 offset) (+ 17 offset) ink (lispm-ui-svg-font) "start")
    (when show
      (lispm-ui-svg-label svg shortcut (+ (- width 12) offset) (+ 17 offset)
                          ink (lispm-ui-svg-font 'lispm-ui-list) "end"))
    svg))

(defun lispm-desktop-welcome--button (action width focused)
  "Return ACTION as a clickable image WIDTH pixels wide, given FOCUSED."
  (pcase-let ((`(,key ,label ,_ ,shortcut) action))
    (cl-flet ((image (state)
                (lispm-ui-look-sized-image
                 (list 'welcome-action label shortcut width state)
                 (lambda ()
                   (lispm-desktop-welcome--button-svg label shortcut width state)))))
      (make-text-button
       " " nil 'display (image (and (eq focused key) 'focus))
       'lispm-ui-pressed (image 'pressed)
       'lispm-ui-label label 'lispm-desktop-welcome-action key
       'keymap lispm-desktop-welcome--mouse-map 'pointer 'hand 'face nil
       'help-echo (if shortcut (format "%s (%s)" label shortcut) label)
       'action (lambda (_) (lispm-desktop-editor--choose-action key))))))

(defun lispm-desktop-welcome-image-rows (actions width height focused)
  "Return centered ACTIONS for WIDTH by HEIGHT cells with FOCUSED marked.
Use the native text layout instead in very short or narrow splits."
  (when (and (derived-mode-p 'lispm-desktop-editor-splash-mode)
             lispm-ui-current-palette (display-images-p) (image-type-available-p 'svg))
    (let* ((unit (frame-char-width))
           (pixels (* unit (min 62 (- width 4))))
           (cols (if (>= pixels 378) 2 1))
           (gap (* 2 unit))
           (cell (/ (- pixels (* gap (1- cols))) cols))
           (groups (seq-partition actions cols))
           (needed (* (length groups) (+ 6 lispm-ui-button-height))))
      (when (and (>= cell 88) (<= needed (* (frame-char-height) (- height 4))))
        (mapcar
         (lambda (row)
           (let ((left (/ (- (* width unit) (* (length row) cell)
                             (* gap (1- (length row)))) 2)))
             (concat (lispm-ui-text-space left)
                     (mapconcat (lambda (action)
                                  (lispm-desktop-welcome--button action cell focused))
                                row (lispm-ui-text-space gap)))))
         groups)))))

(provide 'lispm-desktop-welcome)
;;; lispm-desktop-welcome.el ends here
