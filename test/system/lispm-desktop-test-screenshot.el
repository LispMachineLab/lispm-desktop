;;; lispm-desktop-test-screenshot.el --- Desktop screenshot tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Exercise the desktop_screenshot tool in batch Emacs without AppKit.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-automation)

(defvar image-cache-eviction-delay)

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
                 (lambda (frame)
                   (should (eq frame 'content))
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

(defmacro lispm-desktop-test--with-snapshot-loader (&rest body)
  "Run BODY with a fresh module loader and record the loaded files."
  (declare (indent 0))
  `(let ((real-featurep (symbol-function 'featurep))
         (lispm-desktop-display--building nil)
         (loaded nil))
     (lispm-desktop-test--with-ns-editor
       (cl-letf (((symbol-function 'featurep)
                  (lambda (name &optional subfeature)
                    (and (not (eq name 'lispm-desktop-display-module))
                         (funcall real-featurep name subfeature))))
                 ((symbol-function 'lispm-desktop-display-module-snapshot-frames) nil)
                 ((symbol-function 'lispm-desktop-display--build-plan)
                  (lambda () '(:module "snapshot.dylib")))
                 ((symbol-function 'lispm-desktop-display--built-p)
                  (lambda (_plan) t))
                 ((symbol-function 'module-load)
                  (lambda (path)
                    (push path loaded)
                    (fset 'lispm-desktop-display-module-snapshot-frames
                          (lambda (&rest _) lispm-desktop-test--png))))
                 ;; A snapshot needs no standalone application export.
                 ((symbol-function 'lispm-desktop-display-module-available-p) #'ignore))
         ,@body))))

(ert-deftest lispm-desktop-test-screenshot-cached-module ()
  "A second session loads an existing build without rebuilding it."
  (lispm-desktop-test--with-snapshot-loader
    (cl-letf (((symbol-function 'framep) (lambda (_frame) 'ns))
              ((symbol-function 'frame-live-p) (lambda (_frame) 'ns))
              ((symbol-function 'lispm-exec) (lambda (&rest _) (ert-fail "Rebuilt cached module"))))
      (dotimes (_ 2)
        (let ((result (lispm-desktop-automation-screenshot :window "editor")))
          (delete-file (lispm-desktop-automation-capture-path result))))
      (should (equal loaded '("snapshot.dylib"))))))

(ert-deftest lispm-desktop-test-screenshot-tty-selected ()
  "Load for the NS target while the selected frame belongs to a TTY."
  (lispm-desktop-test--with-snapshot-loader
    (let ((original (selected-frame)))
      (cl-letf (((symbol-function 'lispm-desktop-display-build) (lambda () t))
                ((symbol-function 'framep) (lambda (frame) (if (eq frame 'content) 'ns t)))
                ((symbol-function 'frame-live-p) (lambda (frame) (if (eq frame 'content) 'ns t))))
        (let ((result (lispm-desktop-automation-screenshot :window "editor")))
          (delete-file (lispm-desktop-automation-capture-path result))))
      (should (eq original (selected-frame)))
      (should (equal loaded '("snapshot.dylib"))))))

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

(ert-deftest lispm-desktop-test-screenshot-preserves-glyphs-during-x-export ()
  "Protect the export redisplay and restore eviction even on an error."
  (let ((image-cache-eviction-delay 17)
        (fail nil)
        delays)
    (cl-letf (((symbol-function 'x-export-frames)
               (lambda (_frames _type)
                 (push image-cache-eviction-delay delays)
                 (when fail (error "Export failed"))
                 lispm-desktop-test--png)))
      (should (equal (cdr (lispm-desktop-automation--snapshot '(content) nil nil))
                     lispm-desktop-test--png))
      (should (eql image-cache-eviction-delay 17))
      (setq fail t)
      (should-error (lispm-desktop-automation--snapshot '(content) nil nil))
      (should (eql image-cache-eviction-delay 17))
      (should (equal delays '(nil nil))))))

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

(ert-deftest lispm-desktop-test-screenshot-invalid-resolution ()
  "Reject malformed pixel bounds before capturing a frame."
  (dolist (bad '((0 10) (10 -1) (2.0 3) (5 . 7) (4) (3 2 1) 3 "4x3" full))
    (should-error (lispm-desktop-automation-screenshot :resolution bad)
                  :type 'wrong-type-argument)))

(ert-deftest lispm-desktop-test-screenshot-native-fit ()
  "Send limits and ordered layers to NS and measure both output scales."
  (lispm-desktop-test--with-ns-editor
    (cl-letf (((symbol-function 'frame-pixel-width) (lambda (_frame) 4))
              ((symbol-function 'frame-pixel-height) (lambda (_frame) 5))
              ((symbol-function 'lispm-desktop-display-module-snapshot-frames)
               (lambda (&rest _) (ert-fail "Rendered at full resolution")))
              ((symbol-function 'lispm-desktop-display-module-snapshot-frames-fit)
               (lambda (&rest args)
                 (should (equal args '(3 2 10 20)))
                 lispm-desktop-test--png)))
      (let ((shot (lispm-desktop-automation-screenshot :window 'editor :resolution '(3 2))))
        (unwind-protect
            (progn
              (should (= 2 (lispm-desktop-automation-capture-width shot)))
              (should (= 2 (lispm-desktop-automation-capture-height shot)))
              (should (= 0.5 (lispm-desktop-automation-capture-scale-x shot)))
              (should (= 0.4 (lispm-desktop-automation-capture-scale-y shot))))
          (delete-file (lispm-desktop-automation-capture-path shot)))))))

(ert-deftest lispm-desktop-test-screenshot-preserves-pixels-without-resizing ()
  "Never reencode a PNG that fits, even with an older NS module."
  (lispm-desktop-test--with-ns-editor
    (cl-letf (((symbol-function 'lispm-desktop-display-module-snapshot-frames-fit) nil)
              ((symbol-function 'lispm-desktop-display-module-snapshot-frames)
               (lambda (&rest _) lispm-desktop-test--png))
              ((symbol-function 'lispm-desktop-automation--resize-png)
               (lambda (&rest _) (ert-fail "Resized an image that already fits"))))
      (dolist (resolution '(native (2 2) (640 480)))
        (let ((shot (lispm-desktop-automation-screenshot
                     :window 'editor :resolution resolution)))
          (unwind-protect
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally (lispm-desktop-automation-capture-path shot))
                (should (equal (buffer-string) lispm-desktop-test--png)))
            (delete-file (lispm-desktop-automation-capture-path shot))))))))

(ert-deftest lispm-desktop-test-screenshot-resize-failure ()
  "A missing resizer or oversized result cannot overwrite a destination."
  (let ((file (make-temp-file "desktop-screenshot-test-" nil ".png" "keep")))
    (unwind-protect
        (lispm-desktop-test--with-ns-editor
          (cl-letf (((symbol-function 'lispm-desktop-display-module-snapshot-frames)
                     (lambda (&rest _) lispm-desktop-test--png))
                    ((symbol-function 'executable-find) #'ignore))
            (dolist (fit (list nil (lambda (&rest _) lispm-desktop-test--png)))
              (cl-letf (((symbol-function 'lispm-desktop-display-module-snapshot-frames-fit)
                         fit))
                (should-error (lispm-desktop-automation-screenshot
                               :window 'editor :resolution '(1 1) :path file)
                              :type 'lispm-desktop-automation-unavailable)))
            (with-temp-buffer
              (insert-file-contents-literally file)
              (should (equal (buffer-string) "keep")))))
      (delete-file file))))

(ert-deftest lispm-desktop-test-screenshot-portable-resize ()
  "Scale both axes of a real PNG when X or older NS exports native bytes."
  (skip-unless (executable-find "magick"))
  (lispm-desktop-test--with-ns-editor
    (dolist (backend '(ns x))
      (cl-letf (((symbol-function 'window-system) (lambda (&optional _) backend))
                ((symbol-function 'lispm-desktop-display-module-snapshot-frames-fit) nil)
                ((symbol-function 'lispm-desktop-display-module-snapshot-frames)
                 (lambda (&rest _) lispm-desktop-test--png))
                ((symbol-function 'x-export-frames)
                 (lambda (&rest _) lispm-desktop-test--png)))
        (let ((shot (lispm-desktop-automation-screenshot
                     :window 'editor :resolution '(1 2))))
          (unwind-protect
              (progn
                (should (= 1 (lispm-desktop-automation-capture-width shot)))
                (should (= 1 (lispm-desktop-automation-capture-height shot))))
            (delete-file (lispm-desktop-automation-capture-path shot))))))))

(defun lispm-desktop-test--check-ns-opacity (root child size bounds)
  "Check that ROOT and CHILD at native SIZE fit BOUNDS and preserve alpha."
  (cl-labels ((draw (alpha)
                (set-frame-parameter child 'alpha alpha)
                (redisplay t)
                (lispm-desktop-automation--ns-snapshot-png (list root child) bounds)))
    (let* ((base (lispm-desktop-automation--ns-snapshot-png (list root) bounds))
           (shape (lispm-desktop-automation-png-dimensions base))
           (solid (draw 1.0)) (half (draw 0.5)) (clear (draw 0.0)))
      (should shape)
      (when bounds
        (let ((ratio (min (/ (float (car bounds)) (car size))
                          (/ (float (cadr bounds)) (cdr size)))))
          (should (<= (abs (- (car shape) (* ratio (car size)))) 0.5))
          (should (<= (abs (- (cdr shape) (* ratio (cdr size)))) 0.5))))
      (dolist (png (list solid half clear))
        (should (equal shape (lispm-desktop-automation-png-dimensions png))))
      (should (equal base clear))
      (should-not (equal base half))
      (should-not (equal solid half)))))

(ert-deftest lispm-desktop-test-screenshot-ns-child-opacity ()
  "Exercise actual AppKit blending with a solid child over a solid parent."
  (skip-unless (and (eq system-type 'darwin) (eq (window-system) 'ns)))
  (let ((frame-alpha-lower-limit 0)
        (params '((no-accept-focus . t) (no-focus-on-map . t) (undecorated . t)
                  (vertical-scroll-bars . nil) (menu-bar-lines . 0) (tool-bar-lines . 0)))
        root child)
    (unwind-protect
        (save-selected-window
          (with-temp-buffer
            (setq-local mode-line-format nil cursor-type nil)
            (setq root (make-frame `((width . 36) (height . 12) ,@params))
                  child (make-frame `((parent-frame . ,root) (minibuffer . nil)
                                      (left . 15) (top . 15) (width . 20) (height . 6)
                                      ,@params)))
            (dolist (frame (list root child))
              (set-window-buffer (frame-selected-window frame) (current-buffer)))
            (set-face-attribute 'default root :background "#003366")
            (set-face-attribute 'default child :background "#ffcc33")
            (redisplay t)
            (let ((capture (lispm-desktop-automation-screenshot :window root :composite nil)))
              (delete-file (lispm-desktop-automation-capture-path capture)))
            (let* ((native (lispm-desktop-automation--ns-snapshot-png (list root)))
                   (size (lispm-desktop-automation-png-dimensions native)))
              (should (equal native (lispm-desktop-automation--ns-snapshot-png
                                     (list root) '(4096 4096))))
              (dolist (bounds '(nil (111 4096) (4096 79)))
                (lispm-desktop-test--check-ns-opacity root child size bounds)))))
      (when (frame-live-p child) (delete-frame child t))
      (when (frame-live-p root) (delete-frame root t)))))

(provide 'lispm-desktop-test-screenshot)
;;; lispm-desktop-test-screenshot.el ends here
