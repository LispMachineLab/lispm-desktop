;;; lispm-desktop-interaction.el --- Time visible Desktop transitions  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Run a journey in one graphical session.  Each step must leave its
;; previous state, dispatch input, service timers and reach a visible
;; postcondition.  Keep every latency, including the slowest outlier.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'text-property-search)

(declare-function lispm-desktop-apps-screen "lispm-desktop-apps" ())
(defvar lispm-desktop-strip-buffer-name)
(defvar comp-loaded-comp-units-h)

(define-error 'lispm-desktop-interaction-error "Desktop interaction failed")
(define-error 'lispm-desktop-interaction-timeout "Desktop response timed out"
  'lispm-desktop-interaction-error)

(defvar *lispm-desktop-interaction-cases* nil
  "Completed or interrupted steps of this run, newest first.")

(defun lispm-desktop-interaction--native-jit-p ()
  "Return non-nil when native compilation is available and JIT is enabled."
  (and (fboundp 'native-comp-available-p)
       (native-comp-available-p)
       (bound-and-true-p native-comp-enable-subr-trampolines)
       (eq (bound-and-true-p native-comp-jit-compilation) t)))

(defun lispm-desktop-interaction--jit-units ()
  "Count libraries loaded by this process from its initially empty ELN cache.
Exclude advice trampolines and the native libraries shipped with Emacs."
  (let ((cache (expand-file-name "eln-cache/" user-emacs-directory))
        (count 0))
    (when (bound-and-true-p comp-loaded-comp-units-h)
      (maphash
       (lambda (file _unit)
         (when (and (string-suffix-p ".eln" file)
                    (not (string-prefix-p "subr--trampoline-" (file-name-nondirectory file)))
                    (file-in-directory-p file cache))
           (cl-incf count)))
       comp-loaded-comp-units-h))
    count))

(defun lispm-desktop-interaction--control-strip-visible-p ()
  "Check for a visible Control Strip and its rendered Appearance module."
  (when-let* (((bound-and-true-p lispm-desktop-strip-shown))
              (frame (bound-and-true-p lispm-desktop-strip--frame))
              ((frame-live-p frame))
              ((frame-parameter frame 'lispm-desktop-control-strip))
              ((eq (frame-visible-p frame) t))
              (screen (frame-parent frame))
              ((eq screen (lispm-desktop-apps-screen)))
              ((eq (frame-visible-p screen) t))
              (window (get-buffer-window lispm-desktop-strip-buffer-name frame)))
    (with-current-buffer (window-buffer window)
      (save-excursion
        (goto-char (point-min))
        (when-let* ((module (text-property-search-forward
                             'lispm-desktop-strip-part '(module . appearance) t))
                    (point (prop-match-beginning module))
                    (position (posn-at-point point window)))
          (and (eql point (posn-point position)) (posn-image position)))))))

(defun lispm-desktop-interaction--elapsed (start)
  "Return elapsed milliseconds since START, including time in GC."
  (let ((ms (* 1000.0 (float-time (time-subtract (current-time) start)))))
    (when (< ms 0)
      (signal 'lispm-desktop-interaction-error '("Clock moved backwards")))
    ms))

(defun lispm-desktop-interaction--turn (&optional seconds)
  "Yield to the command loop for SECONDS including native and idle events."
  ;; A pending NS event can keep `input-pending-p' true indefinitely if
  ;; we only poll process output.  Give Emacs a command loop to drain it.
  (let ((timer (run-at-time (or seconds 0.005) nil #'exit-recursive-edit)))
    (unwind-protect
        (recursive-edit)
      (cancel-timer timer)))
  (accept-process-output nil 0.001))

(defun lispm-desktop-interaction-wait (description predicate seconds)
  "Service input, timers and redisplay until PREDICATE is true.
Fail with DESCRIPTION if SECONDS elapse without a response."
  (let ((start (current-time)) ready)
    (while (not ready)
      (redisplay t)
      (setq ready (funcall predicate))
      (when (> (lispm-desktop-interaction--elapsed start) (* 1000 seconds))
        (signal 'lispm-desktop-interaction-timeout (list description seconds)))
      (unless ready (lispm-desktop-interaction--turn)))))

(defun lispm-desktop-interaction--sample (name index action ready)
  "Time ACTION at INDEX in NAME through the first redisplay satisfying READY."
  (when (funcall ready index)
    (signal 'lispm-desktop-interaction-error (list name index "Already at target")))
  (let ((gc-before gc-elapsed)
        (start (current-time))
        dispatched yielded)
    (funcall action index)
    (setq dispatched (current-time))
    ;; A synchronous key macro can finish without yielding to kernel filters
    ;; or to callbacks queued by the command.  Count that work on this turn.
    (lispm-desktop-interaction--turn)
    (setq yielded (current-time))
    (lispm-desktop-interaction-wait (list name index) (lambda () (funcall ready index)) 2)
    (let ((ms (lispm-desktop-interaction--elapsed start)))
      ;; Log the split after the same wall-clock measurement used for gating.
      (when (>= ms 30)
        (let ((action-ms (* 1000.0 (float-time (time-subtract dispatched start))))
              (turn-ms (* 1000.0 (float-time (time-subtract yielded dispatched)))))
          (princ (format "[input %.1f, turn %.1f, ready %.1f, GC %.1f] "
                         action-ms turn-ms (- ms action-ms turn-ms)
                         (* 1000.0 (- gc-elapsed gc-before)))
                 #'external-debugging-output)))
      ms)))

(defun lispm-desktop-interaction--summary (samples p95-ms max-ms)
  "Summarize SAMPLES in order against inclusive P95-MS and MAX-MS limits."
  (let* ((n (length samples))
         (ordered (sort (copy-sequence samples) #'<))
         (p50 (aref ordered (1- (ceiling (* 50 n) 100))))
         (p95 (aref ordered (1- (ceiling (* 95 n) 100))))
         (worst (aref ordered (1- n))))
    (list :samplesMs samples :p50Ms p50 :p95Ms p95 :maxMs worst
          :worstIndex (cl-position worst samples :test #'=)
          :passed (if (and (<= p95 p95-ms) (<= worst max-ms)) t :false))))

(cl-defun lispm-desktop-interaction-check
    (name &key (warmup 0) (samples 1) p95-ms max-ms action ready)
  "Measure an interaction named NAME in the running desktop.
Call ACTION once per input and poll READY after redisplay.  Both take
the zero-based index, starting with WARMUP unscored transitions followed
by SAMPLES measured ones.  READY must start false on each transition.
Compare nearest-rank p95 and worst case with P95-MS and MAX-MS.
Keep timing failures and continue the journey.  Abort on a broken state."
  (unless (and (stringp name) (> (length name) 0)
               (natnump warmup) (integerp samples) (> samples 0)
               (numberp p95-ms) (numberp max-ms) (< 0 p95-ms) (<= p95-ms max-ms)
               (functionp action) (functionp ready)
               (not (cl-find name *lispm-desktop-interaction-cases*
                             :key (lambda (step) (plist-get step :name)) :test #'equal)))
    (signal 'lispm-desktop-interaction-error (list "Invalid or duplicate step" name)))
  (let ((spec (list :name name :warmup warmup :count samples
                    :limitP95Ms p95-ms :limitMaxMs max-ms))
        (times nil)
        (index 0)
        (gc-start gcs-done)
        (gc-time gc-elapsed))
    (princ (format "Starting %s\n" name) #'external-debugging-output)
    (unwind-protect
        (while (< index (+ warmup samples))
          (princ (format "  %s %d " name index) #'external-debugging-output)
          (when (= index warmup)
            (setq gc-start gcs-done gc-time gc-elapsed))
          (let ((ms (lispm-desktop-interaction--sample name index action ready)))
            (princ (format "%.3f ms\n" ms) #'external-debugging-output)
            (when (>= index warmup)
              (push ms times)))
          (cl-incf index))
      (let* ((values (vconcat (reverse times)))
             (result (if (= (length values) samples)
                         (lispm-desktop-interaction--summary values p95-ms max-ms)
                       (list :passed :false :failedIndex index :samplesMs values))))
        (push (append spec (list :gcCount (- gcs-done gc-start)
                                 :gcMs (* 1000 (- gc-elapsed gc-time))) result)
              *lispm-desktop-interaction-cases*)))))

(defun lispm-desktop-interaction-run (output journey)
  "Run JOURNEY and write all observations, including failures, to OUTPUT.
JOURNEY returns a plist of additional run details.  Return true only
when at least one measurement completed and all checks passed."
  (let ((*lispm-desktop-interaction-cases* nil)
        details problem)
    (condition-case err
        (setq details (funcall journey))
      ((error quit)
       (let ((print-circle t) (print-length 20) (print-level 5))
         (setq problem (format "%S" err)))))
    (let* ((cases (reverse *lispm-desktop-interaction-cases*))
           (passed (and cases (not problem)
                        (cl-every (lambda (c) (eq (plist-get c :passed) t)) cases)))
           (report (list :passed (if passed t :false) :error (or problem :null)
                         :app (or (getenv "LISPM_CHECK_APP") :null) :emacs emacs-version
                         :nativeJit (if (lispm-desktop-interaction--native-jit-p) t :false)
                         :controlStrip (if (lispm-desktop-interaction--control-strip-visible-p) t :false)
                         :display (symbol-name (window-system))
                         :details (or details :null) :cases (vconcat cases)))
           (coding-system-for-write 'utf-8-unix))
      (with-temp-file (expand-file-name "report.json" output)
        (insert (json-serialize report))
        (json-pretty-print-buffer)
        (insert "\n"))
      passed)))

(provide 'lispm-desktop-interaction)
;;; lispm-desktop-interaction.el ends here
