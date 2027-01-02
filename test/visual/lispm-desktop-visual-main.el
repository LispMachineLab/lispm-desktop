;;; lispm-desktop-visual-main.el --- Isolated graphical test entry point  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Run only in a disposable Emacs started by scripts/test-visual.py.

;;; Code:

(require 'cl-lib)

(declare-function lispm-desktop-visual-run "lispm-desktop-visual" (output &optional baseline))
(declare-function lispm-ui-look-apply "lispm-ui-look-presets" (look &optional palette))
(defvar lispm-desktop-language)

(defun lispm-desktop-visual-main ()
  "Run release scenarios and exit the test process."
  (let ((output (getenv "LISPM_VISUAL_RUN"))
        (baseline (getenv "LISPM_VISUAL_REFERENCE"))
        (inhibit-message t))
    (unless (and output (featurep 'lispm-desktop-visual-profile))
      (error "Use make test-visual to start a disposable Emacs"))
    (condition-case err
        (progn
          (unless (and (display-graphic-p) (image-type-available-p 'svg))
            (error "Visual checks require a graphical Emacs with SVG support"))
          ;; Fail before Desktop dependency discovery can try package-vc.
          (dolist (library '("lispm-kit-i18n" "lispm-ui" "lispm-exec"))
            (unless (locate-library library)
              (error "Missing local library %s" library)))
          (require 'lispm-desktop-visual-scenarios)
          (lispm-ui-look-apply 'platinum)
          (message nil)
          (let ((lispm-desktop-language 'en)
                (echo-keystrokes 0))
            (cl-letf (((symbol-function 'lispm-desktop-agent-enabled-p) #'ignore))
              (kill-emacs (if (lispm-desktop-visual-run output baseline) 0 1)))))
      (error
       (princ (format "Visual setup failed: %S\n" err) #'external-debugging-output)
       (kill-emacs 2)))))

(provide 'lispm-desktop-visual-main)
;;; lispm-desktop-visual-main.el ends here
