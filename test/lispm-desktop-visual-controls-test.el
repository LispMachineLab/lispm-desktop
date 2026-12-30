;;; lispm-desktop-visual-controls-test.el --- Control states  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Inspect the actual SVG layers and the press targets of the displayed bar.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-desktop-genera)
(require 'lispm-desktop-win3)
(require 'lispm-desktop-platinum-scroll)
(require 'lispm-desktop-welcome)
(require 'lispm-ui-look-glow)
(require 'lispm-ui-raster)
(require 'lispm-ui-tokens)

(declare-function lispm-desktop-test--pixel "lispm-desktop-test" (svg x y))
(declare-function lispm-desktop-test--size "lispm-desktop-test" (svg))
(declare-function lispm-desktop-test--bar-pieces "lispm-desktop-test" (bar))

(ert-deftest lispm-desktop-visual-controls-ns-caption-drag-region ()
  "Long captions keep the drag surface and the native resize corners."
  (skip-unless (and (image-type-available-p 'svg) (fboundp 'libxml-parse-xml-region)))
  (dolist (look '(platinum win3 genera))
    (let* ((lispm-desktop-look look)
           (lispm-ui-current-palette (lispm-ui-look-palette))
           (controls '(on on on)))
      (dolist (width '(200 335 600))
        (dolist (height (list 300 lispm-ui-title-bar-height))
          (let* ((margins (lispm-desktop-platinum--box-margins width height 0 width 0))
                 (layout (lispm-ui-title-layout width width controls margins))
                 (start (plist-get layout :start))
                 (end (plist-get layout :end))
                 (plain (lispm-desktop-platinum-draw-title-bar
                         width t nil "File" nil controls nil nil nil margins))
                 (bar (lispm-desktop-platinum-draw-title-bar
                       width t nil (make-string 80 ?名) t controls nil "approval" nil margins))
                 (pieces (lispm-desktop-test--bar-pieces bar))
                 (x 0))
            (should (equal margins (if (= height 300) '(12 . 12) '(12 . 15))))
            (should (equal pieces (lispm-desktop-test--bar-pieces plain)))
            (cl-loop for (box . size) in pieces for pos from 0
                     for map = (get-text-property pos 'keymap bar) do
                     (when box
                       (should (<= (car margins) x (+ x size) (- width (cdr margins)))))
                     (when (and (< x end) (> (+ x size) start))
                       (should-not box)
                       (should (eq (keymap-lookup map "<tab-line> <down-mouse-1>")
                                   #'lispm-desktop-platinum--title-press)))
                     (cl-incf x size))
            (should (= x width))))))))

(ert-deftest lispm-desktop-visual-controls-ns-drag-without-motion-events ()
  "Sample inside a single image glyph, including the final mouse release."
  (let* ((release '(drag-mouse-1 (nil) (nil)))
         (events (list nil nil release))
         (positions '((113 . 89) (118 . 89) (118 . 89) (124 . 90)))
         steps)
    (cl-letf (((symbol-function 'lispm-desktop-tty-p) #'ignore)
              ((symbol-function 'mouse-absolute-pixel-position) (lambda () (pop positions)))
              ((symbol-function 'lispm-ui-modal-read-event)
               (lambda (timeout)
                 (should (equal timeout lispm-desktop-platinum-drag-interval))
                 (should events)
                 (pop events))))
      (should (equal (lispm-desktop-platinum-track (lambda (delta) (push delta steps)))
                     (cons release '(11 . 1))))
      (should (equal (nreverse steps) '((5 . 0) (11 . 1)))))))

(ert-deftest lispm-desktop-visual-controls-icon-focus ()
  "The opaque bevel must leave the internal keyboard focus marks visible."
  (dolist (look '(win3 os2))
    (let* ((lispm-desktop-look look)
           (lispm-ui-current-palette (lispm-ui-look-palette look)))
      (cl-letf (((symbol-function 'lispm-desktop-tty-p) #'ignore)
                ((symbol-function 'lispm-ui-image) (lambda (_key draw) (funcall draw)))
                ((symbol-function 'lispm-ui-icon-file) #'ignore)
                ((symbol-function 'create-image) #'ignore)
                ((symbol-function 'lispm-ui-svg-emacs-image) #'ignore))
        (let* ((plain (lispm-desktop-platinum-icon-button "software-update-32" nil nil))
               (focus (lispm-desktop-platinum-icon-button "software-update-32" nil t))
               (pressed (lispm-desktop-platinum-icon-button "software-update-32" 'pressed nil)))
          (dolist (svg (list focus pressed))
            (should (equal (lispm-desktop-test--size svg) (lispm-desktop-test--size plain))))
          (should (equal (dom-children plain) (seq-take (dom-children focus)
                                                       (length (dom-children plain)))))
          (should (equal (lispm-desktop-test--pixel focus 6 6)
                         (plist-get lispm-ui-current-palette :text))))))))

(ert-deftest lispm-desktop-visual-controls-welcome-glow-press ()
  "Both the action and its shortcut stay readable while the mouse is down."
  (dolist (look '(phosphor neon))
    (let* ((lispm-desktop-look look)
           (lispm-ui-current-palette (lispm-ui-look-palette look))
           (svg (lispm-desktop-welcome--button-svg "Open Project" "C-x p p" 225 'pressed))
           (ground (dom-attr (car (dom-by-tag svg 'path)) 'fill))
           (labels (last (dom-by-tag svg 'text) 2)))
      (should (equal (mapcar (lambda (node) (car (dom-children node))) labels)
                     '("Open Project" "C-x p p")))
      (dolist (label labels)
        (should (>= (lispm-ui-contrast-ratio (dom-attr label 'fill) ground) 4.5))))))

(ert-deftest lispm-desktop-visual-controls-win3-tabs ()
  "A Win3 tab opens into the pane only while selected."
  (let* ((lispm-desktop-look 'win3)
         (palette (lispm-ui-look-palette 'win3))
         (front (lispm-desktop-platinum-draw-tab palette "" 96 :front t))
         (back (lispm-desktop-platinum-draw-tab palette "" 96)))
    (should (equal (lispm-desktop-test--size front) (lispm-desktop-test--size back)))
    (should (equal (lispm-desktop-test--pixel front 48 10) (plist-get palette :content)))
    (should (equal (lispm-desktop-test--pixel back 48 10) (plist-get palette :chrome)))
    (should (equal (lispm-desktop-test--pixel front 48 20)
                   (lispm-desktop-test--pixel front 48 22)))
    (should-not (equal (lispm-desktop-test--pixel back 48 20)
                       (lispm-desktop-test--pixel back 48 22)))))

(ert-deftest lispm-desktop-visual-controls-compact-scroll-press ()
  "A press follows the displayed compact bar even during a resize."
  (let* ((lispm-desktop-look 'win3)
         (frame (selected-frame))
         (keys '(lispm-desktop-platinum-scroll-target lispm-ui-scroll-thumb
                 lispm-desktop-platinum-scroll-geometry))
         (old (mapcar (lambda (key) (cons key (frame-parameter frame key))) keys))
         (layout '(:up 0 :down 16 :arrow 8 :track 8 :track-length 8))
         action)
    (unwind-protect
        (cl-letf (((symbol-function 'frame-pixel-height) (lambda (&optional _) 200))
                  ((symbol-function 'lispm-desktop-platinum--scroll-repeat)
                   (lambda (_ step _frame _hit) (setq action step)))
                  ((symbol-function 'lispm-desktop-platinum--scroll-step-fn)
                   (lambda (_ down unit) (cons unit (if down 'down 'up))))
                  ((symbol-function 'lispm-desktop-platinum--scroll-drag)
                   (lambda (&rest _) (setq action 'drag))))
          (set-frame-parameter frame 'lispm-desktop-platinum-scroll-target (selected-window))
          (set-frame-parameter frame 'lispm-desktop-platinum-scroll-geometry layout)
          (set-frame-parameter frame 'lispm-ui-scroll-thumb '(10 . 4))
          (cl-flet ((press (y)
                      (setq action nil)
                      (lispm-desktop-platinum-scroll-press
                       (list 'down-mouse-1 (list (selected-window) 1 (cons 7 y) 0)))
                      action))
            (should (equal (mapcar #'press '(-1 0 7 8 9 10 13 14 15 16 23 24))
                           '(nil (line . up) (line . up) (page . up) (page . up)
                                 drag drag (page . down) (page . down)
                                 (line . down) (line . down) nil)))
            (set-frame-parameter frame 'lispm-ui-scroll-thumb nil)
            (should-not (seq-some #'press '(0 10 23)))))
      (modify-frame-parameters frame old))))

(ert-deftest lispm-desktop-visual-controls-win3-track-only ()
  "An arrowless bar must offer no invisible line-step targets."
  (let ((lispm-desktop-look 'win3))
    (dolist (height '(12 14 15 16 17))
      ;; Earlier UI releases disable the entire bar at these heights.
      (when-let* ((thumb (lispm-ui-scroll-thumb height 0 100 0 1000))
                  (layout (lispm-ui-scroll-layout height)))
        (dotimes (y height)
          (let ((hit (lispm-desktop-platinum--scroll-hit layout thumb y)))
            (should-not (eq (car-safe hit) 'line))))
        (should (eq (lispm-desktop-platinum--scroll-hit layout thumb (car thumb)) 'drag))))))

(ert-deftest lispm-desktop-visual-controls-system-icons ()
  "Each look resolves crisp, native-sized system icons before the fallback."
  (pcase-dolist (`(,look ,name) '((win3 "app-store") (genera "folder") (genera "folder-git")))
    (let ((lispm-desktop-look look))
      (should (string-suffix-p "/icons/os9/netscape.svg" (lispm-ui-icon-file "netscape")))
      (dolist (size '(16 32))
        (let* ((icon (if (= size 32) (concat name "-32") name))
               (file (lispm-ui-icon-file icon)))
          (should (string-suffix-p (format "/icons/%s/%s.svg" look icon) file))
          (should (equal (lispm-ui-raster-pixel-size file) size))
          ;; The current mode's syntax table must not affect cached XML.
          (with-temp-buffer
            (emacs-lisp-mode)
            (let ((lispm-desktop--svg-icons (make-hash-table :test #'equal)))
              (should-not (string-search "</svg>" (cdr (lispm-desktop--icon-parts icon nil))))))
          (when (fboundp 'libxml-parse-xml-region)
            (let* ((pixels (lispm-ui-raster file size))
                   (colors (seq-uniq (seq-mapcat (lambda (row) (append row nil)) pixels))))
              (should (member "#000000" colors))
              (should (member "#ffffff" colors))
              (should (memq nil colors))
              (when (equal name "folder-git")
                (let ((plain (lispm-ui-icon-file (if (= size 32) "folder-32" "folder"))))
                  (should-not (equal pixels (lispm-ui-raster plain size)))))
              (if (eq look 'genera)
                  (should (= (length colors) 3))
                (should (<= 4 (length colors) 6))))))))))

(provide 'lispm-desktop-visual-controls-test)
;;; lispm-desktop-visual-controls-test.el ends here
