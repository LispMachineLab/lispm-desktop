;;; lispm-desktop-visual-test.el --- Visual release gate contracts  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise the runner in batch.  The GUI suite never substitutes captures.

;;; Code:

(require 'ert-x)
(require 'lispm-desktop-visual)

(cl-defun lispm-desktop-visual-test--shot (&key path &allow-other-keys)
  "Record the displayed buffer name at PATH as a fake Retina capture."
  (let ((name (buffer-name (window-buffer))))
    (with-temp-file path (insert name)))
  (make-lispm-desktop-automation-capture
   :path path :width 200 :height 150 :scale-x 2.0 :scale-y 1.5))

(ert-deftest lispm-desktop-visual-test-waits-for-timers-and-fails-closed ()
  "Allow an asynchronous update but never hide a timeout or predicate error."
  (let* ((ready nil)
         (timer (run-at-time 0 nil (lambda () (setq ready 'done)))))
    (unwind-protect
        (should (eq 'done (lispm-desktop-visual-wait "ready" (lambda () ready))))
      (cancel-timer timer)))
  (should-error (lispm-desktop-visual-wait "never" #'ignore 0)
                :type 'lispm-desktop-visual-timeout)
  (should-error (lispm-desktop-visual-wait "broken" (lambda () (/ 1 0)))
                :type 'arith-error))

(ert-deftest lispm-desktop-visual-test-compares-scaled-regions-with-inclusive-bounds ()
  "Round the two scaled edges outwards, including on fractional displays."
  (let ((*lispm-desktop-visual-events* nil)
        (shot (make-lispm-desktop-automation-capture
               :path "after.png" :scale-x 2.0 :scale-y 1.5))
        last-area mask)
    (cl-letf (((symbol-function 'lispm-desktop-visual-pixel-count)
               (lambda (_before _after region &optional diff)
                 (setq last-area region mask diff)
                 5)))
      (should (= 5 (lispm-desktop-visual-compare
                    "before.png" shot :region '(4 1 10 4) :min 5 :max 5)))
      (should (equal last-area '(8 1 20 7)))
      (should-not mask)
      (should-error (lispm-desktop-visual-compare "before.png" shot :max 4)
                    :type 'lispm-desktop-visual-error)
      (should (equal mask "after.diff.png"))
      (should-error (lispm-desktop-visual-compare "before.png" shot :min 6 :max nil)
                    :type 'lispm-desktop-visual-error)
      (should-error (lispm-desktop-visual-compare "before.png" shot :min 9 :max 1)
                    :type 'lispm-desktop-visual-error)
      (should-error (lispm-desktop-visual-compare "before.png" shot :region '(0 0 0 4))
                    :type 'lispm-desktop-visual-error))))

(ert-deftest lispm-desktop-visual-test-never-blesses-a-missing-reference ()
  "Preserve actual evidence and reject duplicate or unsafe checkpoint names."
  (ert-with-temp-directory directory
    (let ((*lispm-desktop-visual-directory* directory)
          (*lispm-desktop-visual-baseline* (expand-file-name "reference" directory))
          (*lispm-desktop-visual-events* nil))
      (cl-letf (((symbol-function 'lispm-desktop-automation-screenshot)
                 #'lispm-desktop-visual-test--shot))
        (should-error (lispm-desktop-visual-capture "empty")
                      :type 'lispm-desktop-visual-pixel-error)
        (should-not (file-exists-p *lispm-desktop-visual-baseline*))
        (should (file-exists-p (expand-file-name "empty.png" directory)))
        (dolist (name '("empty" "../outside" "/tmp/absolute" ""))
          (should-error (lispm-desktop-visual-capture name)
                        :type 'lispm-desktop-visual-error))))))

(ert-deftest lispm-desktop-visual-test-failure-captured-before-ert-restores-windows ()
  "Keep the failing screen, original assertion and later passing case."
  (ert-with-temp-directory directory
    (with-temp-buffer
      (let* ((screen (current-buffer))
             (body (lambda ()
                     (switch-to-buffer screen)
                     (should (equal "wrong" "right"))))
             (bad (make-ert-test :name 'failed :body body))
             (good (make-ert-test :name 'passed :body
                                  (lambda () (lispm-desktop-visual-capture "ok")))))
        (cl-letf (((symbol-function 'ert-select-tests) (lambda (&rest _) (list bad good)))
                  ((symbol-function 'lispm-desktop-automation-screenshot)
                   #'lispm-desktop-visual-test--shot))
          (should-not (lispm-desktop-visual-run directory)))
        (should (eq (ert-test-body bad) body))
        (with-temp-buffer
          (insert-file-contents (expand-file-name "failed/failure.png" directory))
          (should (equal (buffer-string) (buffer-name screen))))
        (with-temp-buffer
          (insert-file-contents (expand-file-name "report.json" directory))
          (let* ((report (json-parse-buffer :object-type 'plist))
                 (cases (plist-get report :cases)))
            (should (eq :false (plist-get report :passed)))
            (should (string-match-p "ert-test-failed" (plist-get (aref cases 0) :error)))
            (should (eq t (plist-get (aref cases 1) :passed)))))))))

(ert-deftest lispm-desktop-visual-test-empty-skipped-and-unobserved-cannot-pass ()
  "Require a nonempty suite and an actual checkpoint in every scenario."
  (dolist (tests (list nil (list (make-ert-test :name 'blind :body #'ignore))
                       (list (make-ert-test :name 'early :body #'ert-pass))
                       (list (make-ert-test :name 'skipped :body
                                            (lambda () (ert-skip "No display"))))))
    (ert-with-temp-directory directory
      (cl-letf (((symbol-function 'ert-select-tests) (lambda (&rest _) tests))
                ((symbol-function 'lispm-desktop-automation-screenshot)
                 #'lispm-desktop-visual-test--shot))
        (should-not (lispm-desktop-visual-run directory))))))

(provide 'lispm-desktop-visual-test)
;;; lispm-desktop-visual-test.el ends here
