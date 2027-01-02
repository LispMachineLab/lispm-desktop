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
(defvar *lispm-desktop-visual-resolution* '(640 480)
  "Maximum PNG width and height of checkpoints, or `native'.")
(defvar *lispm-desktop-visual-coverage* nil
  "Groups of expected and exercised IDs in the current scenario.")

(defun lispm-desktop-visual-expect-coverage (group ids)
  "Require the scenario to exercise each member of GROUP's registry IDS.
An empty registry, duplicate entries and duplicate groups are errors."
  (unless (and group (symbolp group) (not (assq group *lispm-desktop-visual-coverage*))
               ids (proper-list-p ids) (cl-every #'symbolp ids) (not (memq nil ids))
               (equal ids (seq-uniq ids)))
    (signal 'lispm-desktop-visual-error (list "Invalid coverage group" group ids)))
  (push (list group (copy-sequence ids) nil) *lispm-desktop-visual-coverage*))

(defun lispm-desktop-visual-cover (group id)
  "Record ID in GROUP after its assertions have passed."
  (let ((entry (assq group *lispm-desktop-visual-coverage*)))
    (unless (memq id (cadr entry))
      (signal 'lispm-desktop-visual-error (list "Unexpected coverage ID" group id)))
    (cl-pushnew id (nth 2 entry))))

(defun lispm-desktop-visual--coverage-report ()
  "List exercised and missing IDs for every declared group."
  (cl-loop for (group expected seen) in (reverse *lispm-desktop-visual-coverage*)
           for missing = (seq-difference expected seen)
           collect (list :group (symbol-name group)
                         :covered (vconcat (mapcar #'symbol-name (reverse seen)))
                         :missing (vconcat (mapcar #'symbol-name missing)))))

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

(defun lispm-desktop-visual-require-visible (text &optional window)
  "Require every non-space glyph of literal TEXT to fit in WINDOW.
Return the first position.  Fail on missing or ambiguous text, clipped
rows or hidden internal glyphs, even if both ends are still on screen."
  (setq window (or window (selected-window)))
  (redisplay t)
  (with-current-buffer (window-buffer window)
    (save-excursion
      (save-match-data
        (let ((case-fold-search nil)
              (width (window-body-width window t))
              (height (window-body-height window t))
              first)
          (goto-char (point-min))
          (unless (and (string-match-p "[^[:space:]\n\r]" text)
                       (search-forward text nil t))
            (signal 'lispm-desktop-visual-error (list "Missing text" text)))
          (let ((start (- (point) (length text))))
            (goto-char (1+ start))
            (when (search-forward text nil t)
              (signal 'lispm-desktop-visual-error (list "Ambiguous text" text)))
            (dotimes (i (length text))
              (unless (memq (aref text i) '(?\s ?\t ?\r ?\n))
                (let ((hit (lispm-desktop-automation--glyph (+ start i) window)))
                  (unless hit
                    (signal 'lispm-desktop-visual-error (list "Hidden glyph" text i)))
                  (pcase-let ((`(,x . ,y) (posn-x-y hit))
                              (`(,w . ,h) (posn-object-width-height hit)))
                    (unless (and (<= 0 x (+ x w) width) (<= 0 y (+ y h) height))
                      (signal 'lispm-desktop-visual-error
                              (list "Clipped glyph" text i (list x y w h) width height))))
                  (unless first (setq first hit))))))
          first)))))

(defun lispm-desktop-visual-glyph-region (position)
  "Return the logical content-frame rectangle of the glyph at POSITION.
Use the visible position of an image button to check just that control."
  ;; Emacs 30's inside edges account for the header line but omit the tab
  ;; line.  A glyph's Y starts below both, including in child frames.
  (pcase-let* ((window (posn-window position))
               (`(,x . ,y) (posn-x-y position))
               (left (car (window-inside-pixel-edges window)))
               (top (+ (cadr (window-pixel-edges window))
                       (window-tab-line-height window)
                       (window-header-line-height window)))
               (`(,width . ,height) (posn-object-width-height position)))
    (list (+ left x) (+ top y) width height)))

(defun lispm-desktop-visual--pixels (capture region)
  "Convert logical REGION of CAPTURE to enclosing physical pixel bounds."
  (unless (and (proper-list-p region) (length= region 4) (cl-every #'natnump region))
    (signal 'lispm-desktop-visual-error (list "Invalid rectangle" region)))
  ;; Recover whole logical dimensions from the capture, not the current
  ;; window.  Floating point multiplication can put the last column one
  ;; pixel outside the PNG when rounded up.
  (pcase-let* ((`(,x ,y ,width ,height) region)
               (pw (lispm-desktop-automation-capture-width capture))
               (ph (lispm-desktop-automation-capture-height capture))
               (fw (round (/ pw (lispm-desktop-automation-capture-scale-x capture))))
               (fh (round (/ ph (lispm-desktop-automation-capture-scale-y capture)))))
    (unless (and (> width 0) (> height 0) (<= (+ x width) fw) (<= (+ y height) fh))
      (signal 'lispm-desktop-visual-error (list "Invalid rectangle" region)))
    (let ((left (floor (* pw x) fw)) (top (floor (* ph y) fh)))
      (list left top (- (ceiling (* pw (+ x width)) fw) left)
            (- (ceiling (* ph (+ y height)) fh) top)))))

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
    (name &key (window 'selected) composite (tolerance 0)
          (resolution *lispm-desktop-visual-resolution*))
  "Save checkpoint NAME of WINDOW and return the capture.
Use the content frame by default.  COMPOSITE requests NS child frames.
RESOLUTION overrides the suite's bounding box for this checkpoint.
In baseline mode allow at most TOLERANCE changed physical pixels."
  (when (equal name "failure")
    (signal 'lispm-desktop-visual-error '("Checkpoint reserved for diagnostics")))
  (unless (natnump tolerance)
    (signal 'lispm-desktop-visual-error (list "Invalid tolerance" tolerance)))
  (let* ((path (lispm-desktop-visual--path name))
         (shot (lispm-desktop-automation-screenshot
                :window window :composite composite :path path :resolution resolution)))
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

(cl-defun lispm-desktop-visual-step
    (name &key key type click see (changed nil changed-p) (same nil same-p)
          region (min 1 min-p))
  "Drive one action, wait for SEE, capture NAME and return the shot.
Supply at most one of KEY, TYPE or CLICK (a visible label).  Compare
with a previous capture using CHANGED (at least MIN pixels) or SAME
\(identical pixels), optionally restricted to logical REGION."
  (when (or (> (length (delq nil (list key type click))) 1)
            (and changed-p (not changed)) (and same-p (not same))
            (and min-p (not changed-p))
            (and changed same) (and region (not (or changed same)))
            (not (and (integerp min) (> min 0))))
    (signal 'lispm-desktop-visual-error (list "Invalid step" name)))
  (push (list :step name :key (or key :null) :type (or type :null)
              :click (or click :null) :see (or see :null))
        *lispm-desktop-visual-events*)
  (cond (key (lispm-desktop-automation-key key))
        (type (lispm-desktop-automation-type type))
        (click (lispm-desktop-automation-click-text click)))
  (when see (lispm-desktop-visual-wait-for-text see))
  (let ((shot (lispm-desktop-visual-capture name)))
    (cond (changed (lispm-desktop-visual-compare changed shot :region region
                                                :min min :max nil))
          (same (lispm-desktop-visual-compare same shot :region region)))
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
  "Wrap a copy of TEST to capture failures before window restoration."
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
         (*lispm-desktop-visual-events* nil)
         (*lispm-desktop-visual-coverage* nil))
    (unless (string-match-p "\\`[[:alnum:]_-]+\\'" name)
      (signal 'lispm-desktop-visual-error (list "Invalid scenario name" name)))
    (make-directory *lispm-desktop-visual-directory*)
    (let* ((result (ert-run-test (lispm-desktop-visual--instrument test)))
           (coverage (lispm-desktop-visual--coverage-report))
           (gap (seq-find (lambda (entry) (length> (plist-get entry :missing) 0))
                          coverage))
           (problem
            (cond ((ert-test-result-with-condition-p result)
                   (let ((print-length 30) (print-level 8) (print-circle t))
                     (format "%S" (ert-test-result-with-condition-condition result))))
                  ((not (ert-test-passed-p result)) "Scenario did not pass")
                  (gap (format "Missing coverage for %s: %S"
                               (plist-get gap :group) (plist-get gap :missing)))
                  ((not (seq-some (lambda (e) (plist-get e :checkpoint))
                                  *lispm-desktop-visual-events*))
                   "No visual checkpoint"))))
      (list :name name :passed (if problem :false t) :error (or problem :null)
            :coverage (vconcat coverage)
            :events (vconcat (reverse *lispm-desktop-visual-events*))))))

(defun lispm-desktop-visual--unvisited (baseline cases)
  "Return checkpoints from BASELINE no longer exercised by CASES."
  (when (and baseline (file-directory-p baseline))
    (let ((visited (make-hash-table :test #'equal)) missing)
      (dolist (entry cases)
        (seq-doseq (event (plist-get entry :events))
          (when-let* ((name (plist-get event :checkpoint)))
            (puthash (concat (plist-get entry :name) "/" name ".png") t visited))))
      (dolist (name (directory-files baseline nil "\\`[[:alnum:]_-]+\\'"))
        (let ((folder (expand-file-name name baseline)))
          (when (file-directory-p folder)
            (dolist (png (directory-files folder nil "\\`[[:alnum:]_-]+\\.png\\'"))
              (let ((key (concat name "/" png)))
                (unless (gethash key visited) (push key missing)))))))
      (nreverse missing))))

(defun lispm-desktop-visual-run (output &optional baseline)
  "Run all visual scenarios in fresh OUTPUT and return non-nil on success.
BASELINE, when set, must already contain every expected screenshot.
Write report.json including failed and skipped scenarios."
  (let* ((tests (ert-select-tests '(tag lispm-visual) t))
         (cases (mapcar (lambda (test)
                          (lispm-desktop-visual--case test output baseline))
                        tests))
         (missing (lispm-desktop-visual--unvisited baseline cases))
         (passed (and cases (not missing)
                      (cl-every (lambda (c) (eq t (plist-get c :passed))) cases)))
         (report (list :passed (if passed t :false) :emacs emacs-version
                       :display (symbol-name (window-system))
                       :system (symbol-name system-type)
                       :font (format "%s" (frame-parameter nil 'font))
                       :look (symbol-name lispm-desktop-look)
                       :language (symbol-name lispm-desktop-language)
                       :frame (vector (frame-pixel-width) (frame-pixel-height))
                       :resolution (if (consp *lispm-desktop-visual-resolution*)
                                       (vconcat *lispm-desktop-visual-resolution*)
                                     "native")
                       :baseline (or baseline :null)
                       :unvisitedReferences (vconcat missing)
                       :cases (vconcat cases))))
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-file (expand-file-name "report.json" output)
        (insert (json-serialize report))
        (json-pretty-print-buffer)
        (insert "\n")))
    passed))

(provide 'lispm-desktop-visual)
;;; lispm-desktop-visual.el ends here
