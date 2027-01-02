;;; lispm-desktop-visual-test.el --- Visual release gate contracts  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise the runner in batch.  The GUI suite never substitutes captures.

;;; Code:

(require 'ert-x)
(require 'lispm-desktop-visual)
(require 'lispm-desktop-visual-main)

(ert-deftest lispm-desktop-visual-test-require-whole-text ()
  "Reject one obscured interior character even when both ends remain visible."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Guide\n")
      (let ((x 0) (y 0))
        (cl-letf (((symbol-function 'posn-at-point)
                   (lambda (p w)
                     (list w p (if (= p 3) (cons x y) '(0 . 0))
                           0 nil p nil nil '(0 . 0) '(2 . 2)))))
          (should (= 1 (posn-point (lispm-desktop-visual-require-visible "Guide\n"))))
          (setq x (1- (window-body-width nil t)))
          (should-error (lispm-desktop-visual-require-visible "Guide")
                        :type 'lispm-desktop-visual-error)
          (setq x 0 y (1- (window-body-height nil t)))
          (should-error (lispm-desktop-visual-require-visible "Guide")
                        :type 'lispm-desktop-visual-error)
          (setq y 0)
          (put-text-property 3 4 'invisible t)
          (should-error (lispm-desktop-visual-require-visible "Guide")
                        :type 'lispm-desktop-visual-error)
          (insert "Guide")
          (should-error (lispm-desktop-visual-require-visible "Guide")
                        :type 'lispm-desktop-visual-error))))))

(ert-deftest lispm-desktop-visual-test-rejects-missing-localized-catalogs ()
  "Reject a silent fallback to source strings in any rendered domain."
  (dolist (missing '(lispm-desktop lispm-ui lispm-finder nil))
    (cl-letf (((symbol-function 'lispm-kit-i18n-catalog)
               (lambda (domain _language)
                 (unless (eq domain missing) '(:name "English (US)")))))
      (if missing
          (should-error (lispm-desktop-visual--check-language 'en-US))
        (lispm-desktop-visual--check-language 'en-US)))))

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
               :path "after.png" :width 200 :height 150 :scale-x 2.0 :scale-y 1.5))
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

(ert-deftest lispm-desktop-visual-test-fractional-png-boundaries ()
  "Include every edge of the logical frame without rounding outside it."
  (let ((shot (make-lispm-desktop-automation-capture
               :width 411 :height 240 :scale-x (/ 411.0 400) :scale-y (/ 240.0 544))))
    (should (equal '(0 0 411 240) (lispm-desktop-visual--pixels shot '(0 0 400 544))))
    (should (equal '(409 239 2 1) (lispm-desktop-visual--pixels shot '(399 543 1 1))))
    (should-error (lispm-desktop-visual--pixels shot '(399 543 1 2))
                  :type 'lispm-desktop-visual-error)))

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
        (dolist (name '("empty" "../outside" "/tmp/absolute" "" "failure"))
          (should-error (lispm-desktop-visual-capture name)
                        :type 'lispm-desktop-visual-error))))))

(ert-deftest lispm-desktop-visual-test-deleted-checkpoints-fail-a-reference-run ()
  "Reject a passing subset if a reviewed checkpoint disappeared."
  (ert-with-temp-directory baseline
    (ert-with-temp-directory output
      (make-directory (expand-file-name "surface" baseline))
      (dolist (file '("idle.png" "selected.png"))
        (with-temp-file (expand-file-name (concat "surface/" file) baseline)))
      (let ((partial (make-ert-test :name 'surface :body
                                    (lambda () (lispm-desktop-visual-capture "idle")))))
        (cl-letf (((symbol-function 'ert-select-tests) (lambda (&rest _) (list partial)))
                  ((symbol-function 'lispm-desktop-automation-screenshot)
                   #'lispm-desktop-visual-test--shot)
                  ((symbol-function 'lispm-desktop-visual-pixel-count) (lambda (&rest _) 0)))
          (should-not (lispm-desktop-visual-run output baseline)))
        (with-temp-buffer
          (insert-file-contents (expand-file-name "report.json" output))
          (let ((report (json-parse-buffer :object-type 'plist)))
            (should (eq t (plist-get (aref (plist-get report :cases) 0) :passed)))
            (should (equal ["surface/selected.png"] (plist-get report :unvisitedReferences)))))))))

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

(ert-deftest lispm-desktop-visual-test-resolution-and-diagnostic ()
  "Keep diagnostics native and pass checkpoint size through to the exporter."
  (ert-with-temp-directory directory
    (let ((*lispm-desktop-visual-directory* directory)
          (*lispm-desktop-visual-events* nil)
          sizes)
      (cl-letf (((symbol-function 'lispm-desktop-automation-screenshot)
                 (lambda (&rest args)
                   (push (plist-get args :resolution) sizes)
                   (apply #'lispm-desktop-visual-test--shot args))))
        (lispm-desktop-visual-capture "default")
        (let ((*lispm-desktop-visual-resolution* '(400 300)))
          (lispm-desktop-visual-capture "small")
          (lispm-desktop-visual-capture "fine" :resolution 'native)
          (lispm-desktop-visual--diagnostic))
        (should (equal (reverse sizes) '((640 480) (400 300) native nil)))))))

(ert-deftest lispm-desktop-visual-test-coverage-is-a-gate ()
  "Fail on a new unvisited item even if the test took a screenshot."
  (ert-with-temp-directory directory
    (let ((test (make-ert-test
                 :name 'partial
                 :body (lambda ()
                         (lispm-desktop-visual-expect-coverage 'items '(home trash))
                         (lispm-desktop-visual-capture "selected")
                         (dotimes (_ 2) (lispm-desktop-visual-cover 'items 'home))))))
      (cl-letf (((symbol-function 'lispm-desktop-automation-screenshot)
                 #'lispm-desktop-visual-test--shot))
        (let* ((result (lispm-desktop-visual--case test directory nil))
               (group (aref (plist-get result :coverage) 0)))
          (should (eq :false (plist-get result :passed)))
          (should (string-search "trash" (plist-get result :error)))
          (should (equal ["home"] (plist-get group :covered)))
          (should (equal ["trash"] (plist-get group :missing)))))))
  (let ((*lispm-desktop-visual-coverage* nil))
    (dolist (ids '(nil (a a) (nil) ("bad")))
      (should-error (lispm-desktop-visual-expect-coverage 'items ids)
                    :type 'lispm-desktop-visual-error))
    (lispm-desktop-visual-expect-coverage 'items '(a))
    (should-error (lispm-desktop-visual-expect-coverage 'items '(b))
                  :type 'lispm-desktop-visual-error)
    (should-error (lispm-desktop-visual-cover 'items 'b)
                  :type 'lispm-desktop-visual-error)))

(ert-deftest lispm-desktop-visual-test-step-order-and-assertions ()
  "Drive input before waiting and checking a named screenshot."
  (let ((*lispm-desktop-visual-events* nil)
        trail)
    (cl-letf (((symbol-function 'lispm-desktop-automation-key)
               (lambda (key) (push key trail)))
              ((symbol-function 'lispm-desktop-visual-wait-for-text)
               (lambda (text) (push text trail)))
              ((symbol-function 'lispm-desktop-visual-capture)
               (lambda (name) (push name trail) 'after))
              ((symbol-function 'lispm-desktop-visual-compare)
               (lambda (&rest args) (push args trail))))
      (should (eq 'after (lispm-desktop-visual-step
                          "open" :key "RET" :see "Inside" :changed 'before
                          :min 2 :region '(0 0 8 8))))
      (should (equal (reverse trail)
                     '("RET" "Inside" "open" (before after :region (0 0 8 8) :min 2 :max nil))))
      (should-error (lispm-desktop-visual-step "ambiguous" :key "RET" :type "x")
                    :type 'lispm-desktop-visual-error)
      (should-error (lispm-desktop-visual-step "vacuous" :changed 'before :min 0)
                    :type 'lispm-desktop-visual-error)
      (should-error (lispm-desktop-visual-step "absent" :changed nil)
                    :type 'lispm-desktop-visual-error)
      (should-error (lispm-desktop-visual-step "no-reference" :same nil)
                    :type 'lispm-desktop-visual-error)
      (should-error (lispm-desktop-visual-step "unused" :min 1)
                    :type 'lispm-desktop-visual-error)
      (should-error (lispm-desktop-visual-step "both" :changed 'before :same 'before)
                    :type 'lispm-desktop-visual-error))))

(provide 'lispm-desktop-visual-test)
;;; lispm-desktop-visual-test.el ends here
