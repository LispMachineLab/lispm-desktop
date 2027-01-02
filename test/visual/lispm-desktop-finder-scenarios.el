;;; lispm-desktop-finder-scenarios.el --- Drive Finder on a private disk  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Use ordinary files and Finder's own keyboard, pointer and drawing code.
;; Freeze just the free-space metric so a reference survives disk writes.

;;; Code:

(require 'ert-x)
(require 'lispm-desktop-visual)
(require 'lispm-finder)

(defun lispm-desktop-visual--finder-selection (idle)
  "Check selection, range and prefix rendering against the IDLE grid."
  (let* ((label (lispm-desktop-visual-wait-for-text "Beta.txt"))
         (region (lispm-desktop-visual-glyph-region label))
         (single (lispm-desktop-visual-step "click" :click "Alpha" :changed idle)))
    (should (equal (lispm-finder--selection-names) '("Alpha")))
    (lispm-desktop-visual-compare idle single :region region)
    (lispm-desktop-visual-cover 'finder 'click)
    (lispm-desktop-visual-step "range" :key "S-<right>" :changed single :region region)
    (should (equal (lispm-finder--selection-names) '("Alpha" "Beta.txt")))
    (lispm-desktop-visual-step "shrink" :key "S-<left>" :same single)
    (should (equal (lispm-finder--selection-names) '("Alpha")))
    (lispm-desktop-visual-cover 'finder 'range)
    (lispm-desktop-visual-step "all" :key "C-a" :changed single :region region)
    (should (equal (lispm-finder--selection-names) '("Alpha" "Beta.txt" "Gamma.el")))
    (lispm-desktop-visual-step "clear" :key "<escape>" :same idle)
    (should-not (lispm-finder--selection-names))
    (lispm-desktop-visual-cover 'finder 'select-all)
    (lispm-desktop-visual-step "prefix" :type "be" :changed idle :region region)
    (should (equal (lispm-finder--selection-names) '("Beta.txt")))
    (lispm-desktop-visual-cover 'finder 'prefix)
    single))

(defun lispm-desktop-visual--finder-travel (idle single)
  "Open a subfolder and verify history against IDLE and SINGLE selection."
  (lispm-desktop-visual-step "folder" :key "<left>" :same single)
  (should (equal (lispm-finder-selected-item) "Alpha"))
  (let ((opened (lispm-desktop-visual-step
                 "open" :key "RET" :see "Inside.txt" :changed single)))
    (should-not (lispm-desktop-automation-text-positions "Beta.txt"))
    (lispm-desktop-visual-cover 'finder 'open)
    (lispm-desktop-visual-step "back" :key "M-<left>" :see "Beta.txt" :same idle)
    (should (lispm-finder-can-go-forward-p))
    (lispm-desktop-visual-step "forward" :key "M-<right>" :see "Inside.txt" :same opened)
    (should-not (lispm-finder-can-go-forward-p))
    (lispm-desktop-visual-cover 'finder 'history)
    (lispm-desktop-visual-step "up" :key "DEL" :see "Alpha" :same single)
    (should (equal (lispm-finder-selected-item) "Alpha"))
    (lispm-desktop-visual-cover 'finder 'up)))

(ert-deftest lispm-desktop-visual-finder ()
  "Exercise selection and navigation without opening external files."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage 'finder '(click range select-all prefix open history up))
  (ert-with-temp-directory disk
    (let ((root (expand-file-name "Disk/Inbox" disk)))
      (make-directory (expand-file-name "Alpha" root) t)
      (dolist (name '("Beta.txt" "Gamma.el" "Alpha/Inside.txt" ".hidden"))
        (with-temp-file (expand-file-name name root) (insert name)))
      (switch-to-buffer (generate-new-buffer " *Visual Finder*"))
      (lispm-finder-mode)
      (setq-local mode-line-format nil)
      (cl-letf (((symbol-function 'lispm-finder--available-space)
                 (lambda (_folder) 1073741824)))
        (lispm-finder--go root)
        (let ((idle (lispm-desktop-visual-step "idle" :see "Alpha")))
          (should-not (lispm-desktop-automation-text-positions ".hidden"))
          (lispm-desktop-visual--finder-travel
           idle (lispm-desktop-visual--finder-selection idle)))))))

(provide 'lispm-desktop-finder-scenarios)
;;; lispm-desktop-finder-scenarios.el ends here
