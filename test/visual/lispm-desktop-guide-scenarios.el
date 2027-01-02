;;; lispm-desktop-guide-scenarios.el --- First-use Guide checks  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise manual navigation and timed demonstrations in a private Emacs.

;;; Code:

(require 'ert-x)
(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-guide)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-visual)
(require 'lispm-desktop-visual-scene)

(declare-function lispm-desktop-visual--icon "lispm-desktop-visual-scenarios" (id))
(declare-function lispm-desktop-finder-frame "lispm-desktop-finder" ())
(declare-function lispm-desktop-finder-close "lispm-desktop-finder" ())
(declare-function lispm-finder-directory "lispm-finder" (&optional buffer))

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
          (should lispm-desktop-guide--playing))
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

(defun lispm-desktop-visual--with-guide (fn)
  "Call FN after opening a private Guide through the first-use callback."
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
            (funcall fn))
        (lispm-desktop-guide-close)
        (when (get-buffer lispm-desktop-guide-buffer-name)
          (kill-buffer lispm-desktop-guide-buffer-name))))))

(ert-deftest lispm-desktop-visual-guide ()
  "Inspect the first-use Guide's real child frame and all its translated topics."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-guide
   (lambda ()
     ;; Keep manual navigation independent of timed demonstrations.
     (setq lispm-desktop-guide--playing nil)
     (lispm-desktop-visual--guide-walk))))

(defun lispm-desktop-visual--red-pixels (shot region)
  "Count red ink in logical REGION of SHOT, allowing for downsampling."
  (pcase-let ((`(,x ,y ,w ,h) (lispm-desktop-visual--pixels shot region)))
    (with-temp-buffer
      (should (zerop (call-process
                      "magick" nil t nil
                      (concat "PNG:" (lispm-desktop-automation-capture-path shot))
                      "-crop" (format "%dx%d+%d+%d" w h x y) "+repage"
                      "-colorspace" "sRGB" "-fx" "r>0.45 && r-g>0.22 && r-b>0.22 ? 1 : 0"
                      "-format" "%[fx:round(mean*w*h)]" "info:")))
      (should (string-match-p "\\`[0-9]+\\'" (buffer-string)))
      (string-to-number (buffer-string)))))

(defun lispm-desktop-visual--require-ring (idle marked icon)
  "Require new red pixels on each side of ICON in MARKED relative to IDLE."
  (pcase-let* ((`(,x ,y ,w ,h) icon)
               (cx (+ x (/ w 2))) (cy (+ y (/ h 2)))
               (left (max 0 (- x 26))) (top (max 0 (- y 26)))
               (right (min (frame-pixel-width (lispm-desktop-apps-screen)) (+ x w 26)))
               (bottom (min (frame-pixel-height (lispm-desktop-apps-screen)) (+ y h 26))))
    (dolist (side (list (list left (- cy 12) (- cx left) 24)
                        (list cx (- cy 12) (- right cx) 24)
                        (list (- cx 12) top 24 (- cy top))
                        (list (- cx 12) cy 24 (- bottom cy))))
      (let ((before (lispm-desktop-visual--red-pixels idle side))
            (after (lispm-desktop-visual--red-pixels marked side)))
        (unless (>= (- after before) 2)
          (signal 'lispm-desktop-visual-error (list "Missing red coach mark" side before after)))))))

(defun lispm-desktop-visual--guide-play-roll (guide)
  "Check that GUIDE rolls up automatically and restores its full page."
  (let ((height (frame-pixel-height guide))
        (lispm-desktop-guide-show-delay 0.05))
    (lispm-desktop-automation-key "n")
    (should (eq 'windows (car (lispm-desktop-guide--step))))
    (lispm-desktop-visual-wait "Guide title bar only"
                               (lambda () (and (lispm-desktop-app-window-rolled-p guide)
                                               (< (frame-pixel-height guide) height))))
    (lispm-desktop-visual-wait "Guide unrolled"
                               (lambda () (and (not (lispm-desktop-app-window-rolled-p guide))
                                               (= (frame-pixel-height guide) height))) 4)
    (should (eq (selected-frame) guide))
    (lispm-desktop-visual--guide-page (lispm-desktop-guide--step) 8 11)
    (lispm-desktop-visual-capture "unrolled")))

(defun lispm-desktop-visual--guide-play-home (screen guide)
  "Wait for Show Me to open Home on SCREEN and return the keyboard to GUIDE."
  (let* ((idle (lispm-desktop-visual-capture "idle" :window screen))
         (home (with-selected-frame screen (lispm-desktop-visual--icon 'home)))
         (editor (with-selected-frame screen (lispm-desktop-visual--icon 'editor)))
         (capture-scenes (eq lispm-desktop-look 'platinum))
         home-drawing editor-drawing
         ;; Advance past the menus before their scheduled actions run.
         (lispm-desktop-guide-show-delay 60))
    (dotimes (_ 2) (lispm-desktop-automation-key "n"))
    (let ((lispm-desktop-guide-show-delay 0.05))
      (lispm-desktop-automation-key "n"))
    (should (eq 'desktop (car (lispm-desktop-guide--step))))
    (lispm-desktop-visual-wait "Automatic Home demonstration"
                               (lambda () (and (lispm-desktop-finder-frame)
                                               lispm-desktop-guide--undo)))
    (should (eq guide (selected-frame)))
    (should (frame-visible-p guide))
    (let* ((finder (lispm-desktop-finder-frame))
           (marked (lispm-desktop-visual-capture "home-ring" :window screen)))
      (when capture-scenes (setq home-drawing (lispm-desktop-visual-scene-drawing screen)))
      (should (frame-visible-p finder))
      (let ((order (lispm-desktop-apps-windows-in-order screen)))
        (should (memq finder (cdr (memq guide order)))))
      (should (file-equal-p (lispm-finder-directory) (expand-file-name "~")))
      (lispm-desktop-visual-wait-for-text "Documents" :window finder)
      (lispm-desktop-visual-capture "finder" :window finder)
      (lispm-desktop-visual--require-ring idle marked home)
      ;; A missing ring must fail even when the Guide has advanced correctly.
      (should-error (lispm-desktop-visual--require-ring idle idle home)
                    :type 'lispm-desktop-visual-error)
      (lispm-desktop-visual-compare idle marked :min 24 :max nil)
      (lispm-desktop-automation-key "n")
      (should-not (lispm-desktop-finder-frame))
      (should-not lispm-desktop-guide--undo)
      (should (eq guide (selected-frame)))
      (let ((moved (lispm-desktop-visual-capture "editor-ring" :window screen)))
        (when capture-scenes (setq editor-drawing (lispm-desktop-visual-scene-drawing screen)))
        (lispm-desktop-visual--require-ring idle moved editor)
        ;; The two icons can be vertically adjacent.  Check the band through
        ;; Home's centre, including both sides of its old ring.
        (pcase-let ((`(,_ ,top ,_ ,height) home))
          (lispm-desktop-visual-compare
           idle moved :region (list 0 (- (+ top (/ height 2)) 8) (frame-pixel-width screen) 16)))
        (lispm-desktop-visual-compare marked moved :min 24 :max nil)))
    ;; Skip optional external apps, then let the real roll timer fire.
    (dotimes (_ 3) (lispm-desktop-automation-key "n"))
    (lispm-desktop-visual--guide-play-roll guide)
    (lispm-desktop-automation-key "q")
    (should-not lispm-desktop-guide--timer)
    (should-not (lispm-desktop-guide-open-p))
    ;; Closing a child frame can leave stale X11 glyph matrices.
    ;; Redisplay once before the strict restoration check.
    (force-window-update (frame-selected-window screen))
    (redisplay t)
    (lispm-desktop-visual-compare idle (lispm-desktop-visual-capture "restored" :window screen))
    ;; Launch the font and raster subprocesses only after all timed actions
    ;; and live captures. The two drawings no longer refer to any buffers.
    (when capture-scenes
      (lispm-desktop-visual-scene-check
       editor-drawing "editor" (lispm-desktop-visual-scene-check home-drawing "home")))))

(ert-deftest lispm-desktop-visual-guide-demo ()
  "Test the real timer, Finder window, guide focus and desktop marks."
  :tags '(lispm-visual)
  (if (not (lispm-desktop-icon-side))
      ;; Genera opens the Guide manually and has no Home icon to circle.
      (lispm-desktop-visual--with-guide
       (lambda ()
         (should-not lispm-desktop-guide--playing)
         (lispm-desktop-visual-capture "manual")))
    (require 'lispm-desktop-bundles)
    (require 'lispm-desktop-finder)
    (ert-with-temp-directory root
      (let ((screen (selected-frame))
            (process-environment (copy-sequence process-environment))
            (lispm-desktop-platinum-coach-mark-functions '(lispm-desktop--coach-mark-changed)))
        ;; Finder shows the parent directory's name in its header.
        (setenv "HOME" (expand-file-name "Users/Home" root))
        (make-directory (expand-file-name "~/Documents") t)
        (switch-to-buffer (lispm-desktop-buffer))
        (lispm-desktop--render (selected-window))
        (lispm-desktop-visual-wait "Wallpaper" (lambda () (not lispm-desktop--scaling)))
        (cl-letf (((symbol-function 'lispm-finder--available-space) (lambda (_) 1073741824))
                  ;; No floating Control Strip is mounted in this fixture.
                  ((symbol-function 'lispm-desktop-strip-edges) #'ignore))
          (lispm-desktop-visual--with-guide
           (lambda ()
             (should-not (lispm-desktop-finder-frame))
             (unwind-protect
                 (lispm-desktop-visual--guide-play-home screen (selected-frame))
               (when (lispm-desktop-finder-frame) (lispm-desktop-finder-close))))))))))

(provide 'lispm-desktop-guide-scenarios)
;;; lispm-desktop-guide-scenarios.el ends here
