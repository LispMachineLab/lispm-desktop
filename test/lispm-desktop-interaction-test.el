;;; lispm-desktop-interaction-test.el --- Interaction gate contracts  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise deadlines, transitions and reporting in batch with a controlled
;; clock.  Only the graphical suite drives the application.

;;; Code:

(require 'ert-x)
(require 'lispm-desktop-interaction)

(defvar native-comp-jit-compilation)
(defvar native-comp-enable-subr-trampolines)
(defvar comp-loaded-comp-units-h)

(ert-deftest lispm-desktop-interaction-test-requires-jit-and-trampolines ()
  "Reject a disabled compiler or disabled advice trampolines."
  (let ((native-comp-jit-compilation nil)
        (native-comp-enable-subr-trampolines t))
    (should-not (lispm-desktop-interaction--native-jit-p))
    (setq native-comp-jit-compilation t)
    (when (and (fboundp 'native-comp-available-p) (native-comp-available-p))
      (should (lispm-desktop-interaction--native-jit-p)))
    (setq native-comp-enable-subr-trampolines nil)
    (should-not (lispm-desktop-interaction--native-jit-p))))

(ert-deftest lispm-desktop-interaction-test-counts-loaded-native-packages ()
  "Only count ELNs from the new profile actually loaded by the parent."
  (ert-with-temp-directory user-emacs-directory
    (let ((comp-loaded-comp-units-h (make-hash-table :test #'equal)))
      (dolist (name '("system.eln" "eln-cache/version/subr--trampoline-message.eln"
                      "eln-cache/version/loaded.eln" "eln-cache/version/unloaded.eln"))
        (let ((file (expand-file-name name user-emacs-directory)))
          (make-directory (file-name-directory file) t)
          (with-temp-file file)
          (unless (string-suffix-p "/unloaded.eln" file)
            (puthash file t comp-loaded-comp-units-h))))
      (should (= 1 (lispm-desktop-interaction--jit-units))))))

(ert-deftest lispm-desktop-interaction-test-nearest-rank-and-inclusive-limits ()
  "Preserve sample order and enforce the tail and single worst stall separately."
  (let* ((samples (vconcat [100] (number-sequence 1 19)))
         (summary (lispm-desktop-interaction--summary samples 19 100)))
    (should (= 10 (plist-get summary :p50Ms)))
    (should (= 19 (plist-get summary :p95Ms)))
    (should (= 100 (plist-get summary :maxMs)))
    (should (= 0 (plist-get summary :worstIndex)))
    (should (equal (plist-get summary :samplesMs) (vconcat [100] (number-sequence 1 19))))
    (should (eq t (plist-get summary :passed)))
    (dolist (limits '((18 100) (19 99)))
      (should (eq :false (plist-get
                          (apply #'lispm-desktop-interaction--summary samples limits)
                          :passed))))
    (should (= 100 (plist-get (lispm-desktop-interaction--summary
                               (seq-take samples 19) 100 100)
                              :p95Ms)))))

(ert-deftest lispm-desktop-interaction-test-includes-action-and-queued-work ()
  "Count the action, the first event turn and later turns until ready."
  (let ((clock 0))
    (cl-letf (((symbol-function 'current-time) (lambda () (cons clock 8)))
              ((symbol-function 'lispm-desktop-interaction--turn)
               (lambda () (cl-incf clock))))
      (should (= 375 (lispm-desktop-interaction--sample
                      "queued" 0 (lambda (_) (cl-incf clock))
                      (lambda (_) (= clock 3))))))))

(ert-deftest lispm-desktop-interaction-test-requires-a-transition ()
  "Reject already satisfied and unchanged targets, even on a fast dispatch."
  (let ((calls 0))
    (cl-letf (((symbol-function 'lispm-desktop-interaction--turn) #'ignore)
              ((symbol-function 'lispm-desktop-interaction--elapsed)
               (lambda (_) 2001)))
      (should-error (lispm-desktop-interaction--sample
                     "already" 0 (lambda (_) (cl-incf calls)) #'always)
                    :type 'lispm-desktop-interaction-error)
      (should (zerop calls))
      (should-error (lispm-desktop-interaction--sample "stuck" 0 #'ignore #'ignore)
                    :type 'lispm-desktop-interaction-timeout)
      (should-error (lispm-desktop-interaction-wait "late" #'always 2)
                    :type 'lispm-desktop-interaction-timeout))))

(defun lispm-desktop-interaction-test--report (journey)
  "Run JOURNEY in isolation and check its verdict against the written report."
  (ert-with-temp-directory directory
    (let ((passed (lispm-desktop-interaction-run directory journey)))
      (with-temp-buffer
        (insert-file-contents (expand-file-name "report.json" directory))
        (let ((report (json-parse-buffer :object-type 'plist)))
          (should (eq (if passed t :false) (plist-get report :passed)))
          report)))))

(ert-deftest lispm-desktop-interaction-test-warmup-is-unscored ()
  "Run every input but exclude warmup latency from the budget."
  (dolist (limit '(6 7))
    (let ((step -1))
      (cl-letf (((symbol-function 'lispm-desktop-interaction--turn) #'ignore)
                ((symbol-function 'lispm-desktop-interaction--elapsed)
                 (lambda (_) (aref [900 5 7] step))))
        (let* ((report (lispm-desktop-interaction-test--report
                        (lambda ()
                          (lispm-desktop-interaction-check
                           "warm" :warmup 1 :samples 2 :p95-ms limit :max-ms 7
                           :action (lambda (_) (cl-incf step))
                           :ready (lambda (index) (= index step))))))
               (result (aref (plist-get report :cases) 0)))
          (should (eq (if (= limit 7) t :false) (plist-get report :passed)))
          (should (equal [5 7] (plist-get result :samplesMs))))))))

(ert-deftest lispm-desktop-interaction-test-empty-journey-fails ()
  "Refuse to pass a run that exercised nothing."
  (let ((report (lispm-desktop-interaction-test--report #'ignore)))
    (should (eq :false (plist-get report :passed)))
    (should (equal [] (plist-get report :cases)))))

(ert-deftest lispm-desktop-interaction-test-retains-interrupted-samples ()
  "Continue after a budget miss and retain evidence when the next action fails."
  (let (state)
    (cl-letf (((symbol-function 'lispm-desktop-interaction--turn) #'ignore)
              ((symbol-function 'lispm-desktop-interaction--elapsed) (lambda (_) 11)))
      (let* ((report (lispm-desktop-interaction-test--report
                      (lambda ()
                        (lispm-desktop-interaction-check
                         "slow" :p95-ms 10 :max-ms 10
                         :action (lambda (_) (setq state 'slow))
                         :ready (lambda (_) (eq state 'slow)))
                        (lispm-desktop-interaction-check
                         "broken" :samples 2 :p95-ms 20 :max-ms 20
                         :action (lambda (i) (if (zerop i) (setq state i) (error "Failed")))
                         :ready (lambda (i) (eql state i))))))
             (cases (plist-get report :cases))
             (partial (aref cases 1)))
        (should (eq :false (plist-get report :passed)))
        (should (stringp (plist-get report :error)))
        (should (eq :false (plist-get (aref cases 0) :passed)))
        (should (eq :false (plist-get partial :passed)))
        (should (= 1 (plist-get partial :failedIndex)))
        (should (equal [11] (plist-get partial :samplesMs)))))))

(provide 'lispm-desktop-interaction-test)
;;; lispm-desktop-interaction-test.el ends here
