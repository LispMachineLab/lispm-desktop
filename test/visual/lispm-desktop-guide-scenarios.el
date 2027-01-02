;;; lispm-desktop-guide-scenarios.el --- First-use Guide checks  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Open the Guide in its own child frame.  Exercise optional topics without
;; starting their applications, scheduling demonstrations or changing focus
;; outside the private Emacs.

;;; Code:

(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-guide)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-visual)

(defun lispm-desktop-visual--guide-open ()
  "Run the first-use callback exactly once.  Open manually on iconless looks."
  (let ((lispm-desktop-guide-shown nil)
        saved scheduled)
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value)
                 (push (cons variable value) saved)
                 (setq lispm-desktop-guide-shown value)))
              ((symbol-function 'run-with-idle-timer)
               (lambda (_delay _repeat callback) (push callback scheduled))))
      (lispm-desktop-guide-first-time)
      (lispm-desktop-guide-first-time))
    (should (equal saved '((lispm-desktop-guide-shown . t))))
    (if (lispm-desktop-icon-side)
        (progn
          (should (length= scheduled 1))
          (funcall (car scheduled))
          (should lispm-desktop-guide--playing)
          ;; Take over before the second page automatically opens a menu.
          (setq lispm-desktop-guide--playing nil))
      (should-not scheduled)
      (lispm-desktop-guide 'again))
    (should (eq (selected-frame) (lispm-desktop-guide--frame)))
    (should (derived-mode-p 'lispm-desktop-guide-mode))
    (should (eq (caar (lispm-desktop-guide--steps)) 'welcome))))

(defun lispm-desktop-visual--guide-controls (step first last)
  "Check STEP's controls form a single, fully visible row on FIRST through LAST."
  (let ((labels (append (unless last '("Skip"))
                        (when (plist-get (cdr step) :show) '("Show Me"))
                        (list "Back" (if last "Done" "Next"))))
        (right 0) middle regions)
    (save-excursion
      (goto-char (point-min))
      (dolist (label labels)
        (let* ((hit (text-property-search-forward 'lispm-ui-label))
               (point (and hit (prop-match-beginning hit)))
               (pos (and point (posn-at-point point))))
          (should (and pos (posn-image pos)))
          (should (equal (prop-match-value hit) (lispm-desktop-tr label)))
          (should (eq (not (button-at point)) (and first (equal label "Back"))))
          (pcase-let* ((`(,x . ,y) (posn-x-y pos))
                       (`(,w . ,h) (posn-object-width-height pos)))
            (should (<= right x (+ x w) (window-body-width nil t)))
            (should (<= 0 y (+ y h) (window-body-height nil t)))
            (unless middle (setq middle (+ y (/ h 2))))
            (should (< y middle (+ y h)))
            (setq right (+ x w))
            (push (cons label (lispm-desktop-visual-glyph-region pos)) regions))))
      (should-not (text-property-search-forward 'lispm-ui-label)))
    regions))

(defun lispm-desktop-visual--guide-caption (text)
  "Find translated TEXT and require legible contrast on the Guide's background."
  (let* ((hit (lispm-desktop-visual-require-visible (lispm-desktop-tr text)))
         (face (get-text-property (posn-point hit) 'face))
         (ink (or (and (consp face) (plist-get face :foreground))
                  (face-foreground (or face 'default) nil t)))
         (paper (face-background 'lispm-desktop-platinum-list-body nil t)))
    (should (>= (lispm-desktop-platinum--text-contrast ink paper) 4.5))
    hit))

(defun lispm-desktop-visual--guide-keys (entry)
  "Require a visible cap per key in ENTRY, all to the left of its caption."
  (let* ((label (lispm-desktop-visual--guide-caption (cadr entry)))
         (end (posn-point label))
         (count 0))
    (save-excursion
      (goto-char end)
      (cl-loop for pos from (line-beginning-position) below end
               when (eq 'image (car-safe (get-text-property pos 'display))) do
               (progn
                 ;; The first glyph position can resolve to the line prefix.
                 (should (pos-visible-in-window-p pos))
                 (should (<= (car (posn-x-y (posn-at-point (1+ pos))))
                             (car (posn-x-y label))))
                 (cl-incf count))))
    (should (= count (length (split-string (car entry) "[, ]+" t))))))

(defun lispm-desktop-visual--guide-page (step index count)
  "Check STEP at zero-based INDEX among COUNT visible topics."
  (redisplay t)
  (should (eq (car step) (car (lispm-desktop-guide--step))))
  (should (equal lispm-desktop-platinum-coach-mark (plist-get (cdr step) :mark)))
  (should (equal lispm-desktop-platinum-info
                 (lispm-desktop-tr "Step %d of %d" (1+ index) count)))
  (should (= (window-start) (point-min)))
  ;; A translated title can recur in the explanatory text (e.g. Windows).
  (save-excursion
    (goto-char (point-min))
    (forward-line)
    (should (eq 'image (car-safe (get-text-property (point) 'display))))
    (should (pos-visible-in-window-p (point)))
    (should (search-forward (lispm-desktop-tr (plist-get (cdr step) :title))
                            (line-end-position) t))
    (should (pos-visible-in-window-p (1- (point)))))
  (lispm-desktop-visual--guide-caption (plist-get (cdr step) :text))
  (mapc #'lispm-desktop-visual--guide-keys (lispm-desktop-guide--keys step))
  (lispm-desktop-visual--guide-controls step (zerop index) (= index (1- count))))

(defun lispm-desktop-visual--guide-walk ()
  "Check every page, the disabled Back button, the return trip and Done."
  (let* ((steps (lispm-desktop-guide--steps))
         (ids (mapcar #'car steps))
         (count (length steps))
         previous)
    (should (equal ids '(welcome lambda-menu application desktop editor browser
                                 store strip windows keys security)))
    (lispm-desktop-visual-expect-coverage 'guide ids)
    (cl-loop for step in steps for index from 0 do
             (when previous (lispm-desktop-automation-key "n"))
             (let* ((shot (lispm-desktop-visual-capture (symbol-name (car step))))
                    (regions (lispm-desktop-visual--guide-page step index count)))
               (if previous
                   (lispm-desktop-visual-compare previous shot :min 32 :max nil)
                 (let ((skip (cdr (assoc "Skip" regions)))
                       (next (cdr (assoc "Next" regions))))
                   (lispm-desktop-visual-step "skip-focus" :key "TAB" :changed shot :region skip)
                   (let ((focused (lispm-desktop-visual-step
                                   "next-focus" :key "TAB" :changed shot :region next)))
                     (lispm-desktop-visual-compare shot focused :region skip))
                   (lispm-desktop-automation-key "RET")
                   (should (= lispm-desktop-guide--index 1))
                   (lispm-desktop-visual-step "back" :key "p" :same shot)))
               (lispm-desktop-visual-cover 'guide (car step))
               (setq previous shot)))
    (lispm-desktop-automation-key "RET")
    (should-not (lispm-desktop-guide-open-p))
    (should-not lispm-desktop-platinum-coach-mark)
    (should (zerop lispm-desktop-guide--index))))

(ert-deftest lispm-desktop-visual-guide ()
  "Inspect the first-use Guide's real child frame and all its translated topics."
  :tags '(lispm-visual)
  (let ((lispm-desktop-apps--frontmost 'desktop)
        (lispm-desktop-app-window--geometry nil)
        (lispm-desktop-app-window-pool nil)
        (lispm-desktop-platinum-window-frames nil)
        (lispm-desktop-platinum-coach-mark nil)
        (lispm-desktop-guide--index 0)
        (lispm-desktop-guide--playing nil)
        (lispm-desktop-guide--timer nil)
        (lispm-desktop-guide--undo nil)
        ;; Match the child frames created after lispm-desktop-early.
        (default-frame-alist (cons '(vertical-scroll-bars . nil) default-frame-alist))
        (frame-resize-pixelwise t))
    (should-not (get-buffer lispm-desktop-guide-buffer-name))
    (cl-letf (((symbol-function 'lispm-desktop-activate) #'ignore)
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (frame &rest _) (select-frame frame 'norecord)))
              ((symbol-function 'lispm-desktop-guide--browser-p) #'always)
              ((symbol-function 'lispm-desktop-guide--store-p) #'always)
              ((symbol-function 'lispm-desktop-guide--strip-p) #'always)
              ((symbol-function 'lispm-desktop-guide--coherence-p) #'always)
              ((symbol-function 'lispm-desktop-guide--security-p) #'always))
      (unwind-protect
          (progn
            (with-current-buffer (lispm-desktop-guide--buffer)
              (setq-local tab-line-format '(:eval (lispm-desktop-platinum-title-bar))
                          mode-line-format lispm-desktop-platinum-mode-line-format))
            (lispm-desktop-visual--guide-open)
            (lispm-desktop-visual--guide-walk))
        (lispm-desktop-guide-close)
        (when (get-buffer lispm-desktop-guide-buffer-name)
          (kill-buffer lispm-desktop-guide-buffer-name))))))

(provide 'lispm-desktop-guide-scenarios)
;;; lispm-desktop-guide-scenarios.el ends here
