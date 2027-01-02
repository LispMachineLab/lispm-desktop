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
(declare-function lispm-desktop-automation-parse-resolution "lispm-desktop-automation" (value))
(declare-function lispm-kit-i18n-catalog "lispm-kit-i18n" (domain &optional language))
(defvar lispm-desktop-language)
(defvar lispm-desktop-languages)
(defvar lispm-ui-language)
(defvar lispm-finder-language)
(defvar *lispm-desktop-visual-resolution*)

(defconst lispm-desktop-visual--source
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the trusted scenario sources.")

(defun lispm-desktop-visual--discover ()
  "Load the checkout's scenario files in a stable order."
  (require 'lispm-desktop-visual)
  (dolist (file (directory-files lispm-desktop-visual--source t
                                 "\\`[[:alnum:]_-]+-scenarios\\.el\\'"))
    (load file nil t t)))

(defun lispm-desktop-visual--check-language (language)
  "Require the catalogs for LANGUAGE before testing localized layouts."
  (unless (assq language lispm-desktop-languages)
    (error "Unknown visual language %s" language))
  ;; Kit returns an unnamed, empty catalog for a missing file.  English
  ;; catalogs can legitimately have no translated strings.
  (dolist (domain '(lispm-desktop lispm-ui lispm-finder))
    (unless (plist-get (lispm-kit-i18n-catalog domain language) :name)
      (error "Missing or unnamed %s catalog for %s" domain language))))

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
          (dolist (library '("lispm-kit-i18n" "lispm-ui" "lispm-exec" "lispm-auth"))
            (unless (locate-library library)
              (error "Missing local library %s" library)))
          (lispm-desktop-visual--discover)
          (let* ((lispm-desktop-language (intern (getenv "LISPM_VISUAL_LANGUAGE")))
                 (lispm-ui-language lispm-desktop-language)
                 (lispm-finder-language lispm-desktop-language)
                 (look (intern (getenv "LISPM_VISUAL_LOOK")))
                 (*lispm-desktop-visual-resolution*
                  (lispm-desktop-automation-parse-resolution (getenv "LISPM_VISUAL_RESOLUTION")))
                 (echo-keystrokes 0))
            (lispm-desktop-visual--check-language lispm-desktop-language)
            (pcase look
              ('win3 (require 'lispm-desktop-win3))
              ('os2 (require 'lispm-desktop-os2))
              ((or 'phosphor 'neon) (require 'lispm-desktop-glow)))
            (lispm-ui-look-apply look)
            (let ((inhibit-message nil)) (message nil))
            (cl-letf (((symbol-function 'lispm-desktop-agent-enabled-p) #'ignore))
              (kill-emacs (if (lispm-desktop-visual-run output baseline) 0 1)))))
      (error
       (princ (format "Visual setup failed: %S\n" err) #'external-debugging-output)
       (kill-emacs 2)))))

(provide 'lispm-desktop-visual-main)
;;; lispm-desktop-visual-main.el ends here
