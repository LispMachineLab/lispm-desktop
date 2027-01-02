;;; lispm-desktop-visual.el --- Check rendered Desktop transitions with ERT  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; A scenario is an ordinary ERT test tagged lispm-visual.  Each checkpoint
;; is a real Desktop capture.  Compare two states within a run or require
;; every checkpoint to match a separate, read-only reference directory.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)
(require 'seq)
(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-visual-pixels)

(define-error 'lispm-desktop-visual-error "Desktop visual check failed")
(define-error 'lispm-desktop-visual-timeout "Desktop condition timed out"
  'lispm-desktop-visual-error)

(defvar *lispm-desktop-visual-directory* nil
  "Private directory of the current scenario.")
(defvar *lispm-desktop-visual-baseline* nil
  "Reference directory for this scenario, or nil for transition checks only.")
(defvar *lispm-desktop-visual-events* nil
  "Checkpoints and comparisons of this scenario in reverse order.")

(defun lispm-desktop-visual-wait (description predicate &optional seconds)
  "Pump events until PREDICATE succeeds or fail with DESCRIPTION.
Allow SECONDS (default two) for timers and process filters to run.
Return the first non-nil value.  Propagate errors from PREDICATE."
  (let* ((limit (or seconds 2))
         (deadline (+ (float-time) limit)))
    (redisplay t)
    (or (funcall predicate)
        (cl-loop for remaining = (- deadline (float-time))
                 while (> remaining 0)
                 do (accept-process-output nil (min remaining 0.02))
                 do (redisplay t)
                 thereis (funcall predicate))
        (signal 'lispm-desktop-visual-timeout (list description limit)))))

(cl-defun lispm-desktop-visual-wait-for-text (text &key (window 'selected) seconds)
  "Return a unique visible position for TEXT in WINDOW within SECONDS.
See `lispm-desktop-automation-text-positions' for the matching rules."
  (lispm-desktop-visual-wait
   text (lambda ()
          (let ((hits (lispm-desktop-automation-text-positions text :window window)))
            (and (length= hits 1) (car hits))))
   seconds))

(defun lispm-desktop-visual-glyph-region (position)
  "Return the logical content-frame rectangle of the glyph at POSITION.
Use the visible position of an image button to check just that control."
  (pcase-let ((`(,x . ,y) (posn-x-y position))
              (`(,left ,top . ,_) (window-inside-pixel-edges (posn-window position)))
              (`(,width . ,height) (posn-object-width-height position)))
    (list (+ left x) (+ top y) width height)))

(defun lispm-desktop-visual--pixels (capture region)
  "Convert logical REGION of CAPTURE to enclosing physical pixel bounds."
  (unless (and (proper-list-p region) (length= region 4) (cl-every #'natnump region))
    (signal 'lispm-desktop-visual-error (list "Invalid rectangle" region)))
  (pcase-let ((`(,x ,y ,width ,height) region)
              (sx (lispm-desktop-automation-capture-scale-x capture))
              (sy (lispm-desktop-automation-capture-scale-y capture)))
    (unless (and (> width 0) (> height 0))
      (signal 'lispm-desktop-visual-error (list "Invalid rectangle" region)))
    (let ((left (floor (* sx x))) (top (floor (* sy y))))
      (list left top (- (ceiling (* sx (+ x width))) left)
            (- (ceiling (* sy (+ y height))) top)))))

(cl-defun lispm-desktop-visual-compare (before after &key region (min 0) (max 0))
  "Assert how many pixels changed between BEFORE and AFTER.
BEFORE is a capture or a reference PNG file.  AFTER is a capture.
REGION is (X Y WIDTH HEIGHT) in logical frame pixels, default all.
MIN and MAX are inclusive counts in the PNG.  Use nil for no upper
bound.  The default demands identical pixels.  Return the count."
  (unless (and (natnump min) (or (null max) (and (natnump max) (>= max min))))
    (signal 'lispm-desktop-visual-error (list "Invalid bounds" min max)))
  (let* ((expected (if (stringp before) before
                     (lispm-desktop-automation-capture-path before)))
         (actual (lispm-desktop-automation-capture-path after))
         (area (when region (lispm-desktop-visual--pixels after region)))
         (count (lispm-desktop-visual-pixel-count expected actual area))
         (ok (and (>= count min) (or (null max) (<= count max))))
         (diff (unless ok (concat (file-name-sans-extension actual) ".diff.png")))
         (event (list :expected expected :actual actual :changed count
                      :region (if area (vconcat area) :null)
                      :min min :max (or max :null) :diff (or diff :null))))
    (push event *lispm-desktop-visual-events*)
    (when diff
      (lispm-desktop-visual-pixel-count expected actual area diff)
      (signal 'lispm-desktop-visual-error (list event)))
    count))

(defun lispm-desktop-visual--path (name)
  "Return a fresh checkpoint path for NAME in the scenario directory."
  (unless (and *lispm-desktop-visual-directory*
               (stringp name) (string-match-p "\\`[[:alnum:]_-]+\\'" name))
    (signal 'lispm-desktop-visual-error (list "Invalid checkpoint" name)))
  (let ((file (expand-file-name (concat name ".png") *lispm-desktop-visual-directory*)))
    (when (file-exists-p file)
      (signal 'lispm-desktop-visual-error (list "Duplicate checkpoint" name)))
    file))

(cl-defun lispm-desktop-visual-capture
    (name &key (window 'selected) composite (tolerance 0))
  "Save checkpoint NAME of WINDOW and return the capture.
Use the content frame by default.  COMPOSITE requests NS child frames.
In baseline mode allow at most TOLERANCE changed physical pixels."
  (unless (natnump tolerance)
    (signal 'lispm-desktop-visual-error (list "Invalid tolerance" tolerance)))
  (let* ((path (lispm-desktop-visual--path name))
         (shot (lispm-desktop-automation-screenshot
                :window window :composite composite :path path)))
    (push (list :checkpoint name :path path
                :width (lispm-desktop-automation-capture-width shot)
                :height (lispm-desktop-automation-capture-height shot)
                :scaleX (lispm-desktop-automation-capture-scale-x shot)
                :scaleY (lispm-desktop-automation-capture-scale-y shot))
          *lispm-desktop-visual-events*)
    (when *lispm-desktop-visual-baseline*
      (lispm-desktop-visual-compare
       (expand-file-name (file-name-nondirectory path) *lispm-desktop-visual-baseline*)
       shot :max tolerance))
    shot))

(defun lispm-desktop-visual--diagnostic ()
  "Save the frame left by a failure without obscuring the original error."
  (condition-case err
      ;; An explicit `ert-pass' also unwinds.  A diagnostic must never
      ;; satisfy the requirement to take at least one real checkpoint.
      (let ((path (lispm-desktop-visual--path "failure")))
        (lispm-desktop-automation-screenshot :window 'selected :path path :composite nil)
        (push (list :diagnostic path) *lispm-desktop-visual-events*))
    (error (push (list :captureError (error-message-string err))
                 *lispm-desktop-visual-events*))))

(defun lispm-desktop-visual--instrument (test)
  "Wrap a copy of TEST to capture failures before ERT restores its windows."
  (let ((copy (copy-ert-test test))
        (body (ert-test-body test)))
    (setf (ert-test-body copy)
          (lambda ()
            (let (completed)
              (unwind-protect
                  (progn
                    (funcall body)
                    (setq completed t))
                (unless completed (lispm-desktop-visual--diagnostic))))))
    copy))

(defun lispm-desktop-visual--case (test output baseline)
  "Run ERT TEST with private OUTPUT and optional BASELINE roots."
  (let* ((name (symbol-name (ert-test-name test)))
         (*lispm-desktop-visual-directory* (expand-file-name name output))
         (*lispm-desktop-visual-baseline* (and baseline (expand-file-name name baseline)))
         (*lispm-desktop-visual-events* nil))
    (unless (string-match-p "\\`[[:alnum:]_-]+\\'" name)
      (signal 'lispm-desktop-visual-error (list "Invalid scenario name" name)))
    (make-directory *lispm-desktop-visual-directory*)
    (let* ((result (ert-run-test (lispm-desktop-visual--instrument test)))
           (problem
            (cond ((ert-test-result-with-condition-p result)
                   (let ((print-length 30) (print-level 8) (print-circle t))
                     (format "%S" (ert-test-result-with-condition-condition result))))
                  ((not (ert-test-passed-p result)) "Scenario did not pass")
                  ((not (seq-some (lambda (e) (plist-get e :checkpoint))
                                  *lispm-desktop-visual-events*))
                   "No visual checkpoint"))))
      (list :name name :passed (if problem :false t) :error (or problem :null)
            :events (vconcat (reverse *lispm-desktop-visual-events*))))))

(defun lispm-desktop-visual-run (output &optional baseline)
  "Run all visual scenarios in fresh OUTPUT and return non-nil on success.
BASELINE, when set, must already contain every expected screenshot.
Write report.json including failed and skipped scenarios."
  (let* ((tests (ert-select-tests '(tag lispm-visual) t))
         (cases (mapcar (lambda (test)
                          (lispm-desktop-visual--case test output baseline))
                        tests))
         (passed (and cases (cl-every (lambda (c) (eq t (plist-get c :passed))) cases)))
         (report (list :passed (if passed t :false) :emacs emacs-version
                       :display (symbol-name (window-system))
                       :system (symbol-name system-type)
                       :font (format "%s" (frame-parameter nil 'font))
                       :look (symbol-name lispm-desktop-look)
                       :language (symbol-name lispm-desktop-language)
                       :baseline (or baseline :null) :cases (vconcat cases))))
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-file (expand-file-name "report.json" output)
        (insert (json-serialize report))
        (json-pretty-print-buffer)
        (insert "\n")))
    passed))

(provide 'lispm-desktop-visual)
;;; lispm-desktop-visual.el ends here
