;;; lispm-desktop-test-screenshot-attachments.el --- Screenshot delivery  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Use the registered tool and read back its links as Agent does on later turns.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defmacro lispm-desktop-test--with-screenshot-files (&rest body)
  "Run BODY with a temporary destination and attachment directory."
  (declare (indent 0) (debug body))
  `(progn
     (lispm-desktop-test--load-system-skill "automation")
     (require 'lispm-transcript)
     (let* ((dir (make-temp-file "lispm-screenshot-test-" t))
            (default-directory (file-name-as-directory dir))
            (temporary-file-directory default-directory)
            (lispm-current-agent nil))
       (unwind-protect (progn ,@body)
         (delete-directory dir t)))))

(defun lispm-desktop-test--screenshot-bytes (file)
  "Read FILE without decoding the PNG."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun lispm-desktop-test--screenshot-link (path png &optional fail)
  "Capture PNG to PATH and return the transcript attachment, or expect FAIL."
  (let ((tool (lispm-get-tool "desktop_screenshot"))
        (input `((window . "editor") (path . ,path) (single_frame . t)))
        text failed images)
    (should (eq (lispm-tool-call-permission tool input) 'write))
    (should (equal (apply (lispm-tool-targets tool) (lispm-tools-arguments tool input))
                   (list (expand-file-name path))))
    (lispm-desktop-test--with-ns-editor
      (cl-letf (((symbol-function 'lispm-desktop-display-module-snapshot-frames)
                 (lambda (address) (should (= address 20)) png)))
        (lispm-tool-invoke tool input
                           (lambda (result errorp &optional files)
                             (setq text result failed errorp images files)))))
    (if fail
        (progn (should failed) (should-not images))
      (should-not failed)
      (should (string-search (expand-file-name path) text))
      (should (equal (lispm-desktop-test--screenshot-bytes path) png))
      (with-temp-buffer
        (insert (lispm-transcript-result text nil images default-directory))
        (let ((links (lispm-transcript-images (point-min) (point-max))))
          (should (= 1 (length links)))
          (should (equal (file-name-extension (car links)) "png"))
          (car links))))))

(ert-deftest lispm-desktop-test-screenshot-attachment-reused-path ()
  "Saving another screenshot to the same path preserves the first attachment."
  (lispm-desktop-test--with-screenshot-files
    (let* ((other (lispm-desktop-test--screenshot-bytes
                   (expand-file-name "icons/lispm-lambda.png" lispm-desktop-directory)))
           (first (lispm-desktop-test--screenshot-link "editor.png" lispm-desktop-test--png))
           (second (lispm-desktop-test--screenshot-link "editor.png" other)))
      (should-not (equal first second))
      (unless (eq system-type 'windows-nt)
        (should (zerop (logand #o077 (file-modes first)))))
      (delete-file "editor.png")
      (should (equal (lispm-desktop-test--screenshot-bytes first) lispm-desktop-test--png))
      (should (equal (lispm-desktop-test--screenshot-bytes second) other)))))

(ert-deftest lispm-desktop-test-screenshot-attachment-copy-name ()
  "The destination's suffix and Org syntax must not affect PNG delivery."
  (lispm-desktop-test--with-screenshot-files
    (dolist (path '("editor" "editor.jpg" "editor [1].png"))
      (let ((link (lispm-desktop-test--screenshot-link path lispm-desktop-test--png)))
        (should (equal (lispm-desktop-test--screenshot-bytes link) lispm-desktop-test--png))))))

(ert-deftest lispm-desktop-test-screenshot-attachment-copy-failure ()
  "An unwritable destination leaves no temporary screenshot behind."
  (lispm-desktop-test--with-screenshot-files
    (dolist (path '("missing/editor.png" "./"))
      (lispm-desktop-test--screenshot-link path lispm-desktop-test--png t)
      (should-not (directory-files default-directory nil directory-files-no-dot-files-regexp)))))

(provide 'lispm-desktop-test-screenshot-attachments)
;;; lispm-desktop-test-screenshot-attachments.el ends here
