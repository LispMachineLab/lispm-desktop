;;; lispm-desktop-test-screenshot.el --- Desktop screenshot tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise the desktop_screenshot tool in batch Emacs without AppKit.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-automation)

(defconst lispm-desktop-test--png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAEUlEQVR4nGMQUDjwH4QZYAwAPtQHvVsMOr0AAAAASUVORK5CYII=")
  "A two by two PNG for testing dimensions and byte preservation.")

(defmacro lispm-desktop-test--with-ns-editor (&rest body)
  "Run BODY with a visible editor inside a floating NS frame."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'lispm-desktop-automation--resolve-target-frame)
              (lambda (id) (should (eq id 'editor)) 'content))
             ((symbol-function 'lispm-desktop-platinum-window-outer)
              (lambda (_frame) 'border))
             ((symbol-function 'frame-list-z-order)
              (lambda (frame) (when (eq frame 'border) '(hidden content))))
             ((symbol-function 'frame-visible-p) (lambda (frame) (not (eq frame 'hidden))))
             ((symbol-function 'frame-parent) (lambda (_frame) 'border))
             ((symbol-function 'frame-pixel-width) (lambda (_frame) 1))
             ((symbol-function 'frame-pixel-height) (lambda (_frame) 1))
             ((symbol-function 'window-system) (lambda (&optional _frame) 'ns))
             ((symbol-function 'display-graphic-p) (lambda (&optional _frame) t))
             ((symbol-function 'lispm-desktop-display--address)
              (lambda (frame) (pcase frame ('border 10) ('content 20))))
             ((symbol-function 'x-export-frames) nil))
     ,@body))

(ert-deftest lispm-desktop-test-screenshot-editor-without-x-export ()
  "Capture the content above its border on NS and attach a Retina PNG."
  (lispm-desktop-test--load-system-skill "automation")
  (let ((tool (lispm-get-tool "desktop_screenshot")))
    (should (eq (lispm-tool-call-permission tool '((window . "editor"))) 'read))
    (should (eq (lispm-tool-call-permission tool '((path . "editor.png"))) 'write)))
  (lispm-desktop-test--with-ns-editor
    (cl-letf (((symbol-function 'lispm-desktop-display-module-snapshot-frames)
               (lambda (&rest addresses)
                 (should (equal addresses '(10 20)))
                 lispm-desktop-test--png)))
      (let* ((result (lispm-desktop-test--call "desktop_screenshot" "editor"))
             (file (car (lispm-tool-result-images result))))
        (unwind-protect
            (progn
              (should (string-match-p "editor (2x2, scale=2.00x2.00, layers=2)"
                                      (lispm-tool-result-text result)))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally file)
                (should (equal (buffer-string) lispm-desktop-test--png))))
          (delete-file file))))))

(ert-deftest lispm-desktop-test-screenshot-build-and-single-frame ()
  "The first request can build the module and capture just the editor."
  (let ((built nil) (loaded nil) (lispm-desktop-display--building nil)
        (real-featurep (symbol-function 'featurep)))
    (lispm-desktop-test--with-ns-editor
      (cl-letf (((symbol-function 'lispm-desktop-display-module-snapshot-frames) nil)
                ((symbol-function 'featurep)
                 (lambda (name &optional subfeature)
                   (and (not (eq name 'lispm-desktop-display-module))
                        (funcall real-featurep name subfeature))))
                ((symbol-function 'lispm-desktop-display-build)
                 (lambda () (setq built t)))
                ((symbol-function 'lispm-desktop-display-load)
                 (lambda ()
                   (should built)
                   (setq loaded t)
                   (fset 'lispm-desktop-display-module-snapshot-frames
                         (lambda (address)
                           (should (eql address 20))
                           lispm-desktop-test--png))
                   nil)))
        (let ((result (lispm-desktop-automation-screenshot :window "editor" :composite nil)))
          (unwind-protect
              (progn
                (should loaded)
                (should (equal (lispm-desktop-automation-capture-layers result) '(content))))
            (delete-file (lispm-desktop-automation-capture-path result))))))))

(ert-deftest lispm-desktop-test-screenshot-missing-content ()
  "Never return the empty outer border when the child disappears."
  (lispm-desktop-test--with-ns-editor
    (cl-letf (((symbol-function 'frame-list-z-order) #'ignore)
              ((symbol-function 'lispm-desktop-display-module-snapshot-frames)
               (lambda (&rest _) (ert-fail "Captured an empty border"))))
      (should-error (lispm-desktop-automation-screenshot :window "editor")
                    :type 'lispm-desktop-automation-target-error))))

(ert-deftest lispm-desktop-test-screenshot-invalid-png ()
  "An unavailable view or invalid PNG cannot overwrite a destination."
  (let ((file (make-temp-file "desktop-screenshot-test-" nil ".png" "keep")))
    (unwind-protect
        (lispm-desktop-test--with-ns-editor
          (dolist (invalid '(nil "invalid"))
            (cl-letf (((symbol-function 'lispm-desktop-display-module-snapshot-frames)
                       (lambda (&rest _) invalid)))
              (should-error (lispm-desktop-automation-screenshot :window "editor" :path file)
                            :type 'lispm-desktop-automation-unavailable)))
          (with-temp-buffer
            (insert-file-contents-literally file)
            (should (equal (buffer-string) "keep"))))
      (delete-file file))))

(ert-deftest lispm-desktop-test-screenshot-unknown-target ()
  "A closed editor must not fall back to a different frame."
  (let ((lispm-desktop-app-window--frames nil))
    (should-error (lispm-desktop-automation-screenshot :window "editor")
                  :type 'lispm-desktop-automation-target-error)))

(ert-deftest lispm-desktop-test-screenshot-other-backends ()
  "Reject a terminal and use the PNG exporter on a graphical X frame."
  (lispm-desktop-test--with-ns-editor
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
      (should-error (lispm-desktop-automation-screenshot :window "editor")
                    :type 'lispm-desktop-automation-unavailable))
    (cl-letf (((symbol-function 'window-system) (lambda (_frame) 'x))
              ((symbol-function 'x-export-frames)
               (lambda (frames type)
                 (should (equal frames '(content)))
                 (should (eq type 'png))
                 lispm-desktop-test--png)))
      (let ((result (lispm-desktop-automation-screenshot :window "editor")))
        (delete-file (lispm-desktop-automation-capture-path result))))))

(provide 'lispm-desktop-test-screenshot)
;;; lispm-desktop-test-screenshot.el ends here
