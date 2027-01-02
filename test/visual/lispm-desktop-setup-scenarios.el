;;; lispm-desktop-setup-scenarios.el --- Setup progress and password display  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Inspect the image actually mounted in the assistant's window.  Exercise
;; only the graphical callbacks, without installing packages or starting Auth.

;;; Code:

(require 'dom)
(require 'xml)
(require 'lispm-desktop-assistant-scenarios)
(require 'lispm-desktop-auth)

(defun lispm-desktop-visual--setup-svg ()
  "Read the SVG in the setup window and require an exact fit."
  (redisplay t)
  (let ((image (with-current-buffer (window-buffer)
                 (get-text-property (point-min) 'display))))
    (should (eq 'svg (plist-get (cdr image) :type)))
    (should (equal (image-size image t)
                   (cons (window-body-width nil t) (window-body-height nil t))))
    (with-temp-buffer
      (insert (plist-get (cdr image) :data))
      (car (xml-parse-region (point-min) (point-max))))))

(defun lispm-desktop-visual--setup-rect (svg height)
  "Find the unique rectangle of HEIGHT pixels on SVG, in frame coordinates."
  (let ((rects (seq-filter (lambda (rect)
                             (equal (dom-attr rect 'height) (number-to-string height)))
                           (dom-by-tag svg 'rect))))
    (should (length= rects 1))
    (pcase-let ((`(,x ,y ,w ,h)
                 (mapcar (lambda (key) (string-to-number (dom-attr (car rects) key)))
                         '(x y width height)))
                (`(,left ,top . ,_) (window-inside-pixel-edges)))
      (should (<= 0 x (+ x w) (window-body-width nil t)))
      (should (<= 0 y (+ y h) (window-body-height nil t)))
      (list (+ left x) (+ top y) w h))))

(ert-deftest lispm-desktop-visual-setup-progress ()
  "Check the setup counter, translated stage and progress bar independently."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-assistant
   (lambda ()
     (let ((lispm-desktop-assistant--last-done 0)
           (lispm-desktop-assistant--last-total 4)
           (lispm-desktop-assistant--setup-stage nil)
           (lispm-desktop-assistant--package-count nil)
           (page (lispm-desktop-assistant--done-page
                  lispm-desktop-assistant-questions
                  '((lispm-desktop-editing-style . vim) (lispm-desktop-theme . platinum))))
           first previous bar)
       (lispm-desktop-assistant--show page nil nil)
       (pcase-dolist (`(,id ,done ,status)
                      '(("preparing" 0 "Preparing common packages")
                        ("desktop" 1 "Setting up the desktop")
                        ("appearance" 2 "Setting up appearance and language")
                        ("finishing" 3 "Finishing setup")
                        ("password" 3 "Preparing password protection")
                        ("complete" 4 "Synchronous setup finished")))
         (lispm-desktop-assistant-progress done 4 status)
         (let* ((svg (lispm-desktop-visual--setup-svg))
                (texts (mapcar #'caddr (dom-by-tag svg 'text)))
                (track (lispm-desktop-visual--setup-rect svg 18))
                (shot (lispm-desktop-visual-capture id)))
           (should (member (lispm-desktop-tr "Setting LispM up…") texts))
           (should (member (format "%d / 4" done) texts))
           (should (member (lispm-desktop-assistant--tr-status status) texts))
           (if (zerop done)
               (setq bar track first shot)
             (should (equal track bar))
             (pcase-let ((`(,x ,y ,w ,_) (lispm-desktop-visual--setup-rect svg 14)))
               (should (= x (+ 2 (car bar))))
               (should (= y (+ 2 (cadr bar))))
               (should (= w (round (* (- (nth 2 bar) 4) (/ done 4.0))))))
             (if (equal id "password")
                 (progn
                   (lispm-desktop-visual-compare previous shot :region bar)
                   (lispm-desktop-visual-compare previous shot :min 16 :max nil))
               (lispm-desktop-visual-compare previous shot :region bar :min 16 :max nil)))
           (setq previous shot)))
       ;; Leave room above the track for the resampling filter at 320x240.
       (lispm-desktop-visual-compare
        first previous :region (list 0 0 (window-body-width nil t) (- (cadr bar) 12)))))))

(defun lispm-desktop-visual--password-feedback (svg expected)
  "Require the full EXPECTED hint or error between the field and footer in SVG."
  (cl-flet ((number (node key) (string-to-number (dom-attr node key)))
            (compact (s) (replace-regexp-in-string "[[:space:]]+" "" s)))
    (let* ((rects (dom-by-tag svg 'rect))
           (field (seq-find (lambda (r) (equal "22" (dom-attr r 'height))) rects))
           (bottom (+ (number field 'y) (number field 'height)))
           (rule (seq-find (lambda (r)
                             (and (equal (dom-attr r 'width) (dom-attr field 'width))
                                  (equal "1" (dom-attr r 'height))))
                           rects))
           (paper (seq-find (lambda (r)
                              (and (> (number r 'width) (number field 'width))
                                   (< (number r 'y) (number field 'y))
                                   (> (+ (number r 'y) (number r 'height)) bottom)))
                            (reverse rects)))
           (lines (seq-filter (lambda (node) (< bottom (number node 'y) (number rule 'y)))
                              (dom-by-tag svg 'text))))
      (should (equal (compact expected) (compact (mapconcat #'caddr lines ""))))
      (dolist (line lines)
        (should (<= (+ (number line 'y) 6) (number rule 'y)))
        (should (>= (lispm-desktop-platinum--text-contrast
                     (dom-attr line 'fill) (dom-attr paper 'fill)) 4.5))))))

(defun lispm-desktop-visual--password-page (stage input &optional message)
  "Show synthetic INPUT at STAGE with optional MESSAGE and return the field."
  (with-current-buffer (window-buffer)
    (erase-buffer)
    (lispm-desktop-auth--setup-page-draw
     (list :frame (selected-frame) :operation 'setup :stage stage
           :password input :message message)))
  (let* ((svg (lispm-desktop-visual--setup-svg))
         (labels (mapcar #'caddr (dom-by-tag svg 'text)))
         (dots (seq-filter (lambda (node) (equal "3" (dom-attr node 'r)))
                           (dom-by-tag svg 'circle))))
    (should (member (lispm-desktop-tr (if (eq stage 'new)
                                         "New password:" "Repeat password:")) labels))
    (lispm-desktop-visual--password-feedback
     svg (lispm-desktop-tr
          (or message (if (eq stage 'new)
                          "It is asked for at each start, and cannot be recovered."
                        "It is asked for at each start."))))
    (should (= (length input) (length dots)))
    (lispm-desktop-visual--setup-rect svg 22)))

(ert-deftest lispm-desktop-visual-setup-password ()
  "Equal length inputs must render identically.  Show a rejected confirmation."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-assistant
   (lambda ()
     (let* ((field (lispm-desktop-visual--password-page 'new ""))
            (empty (lispm-desktop-visual-capture "new")))
       (should (equal field (lispm-desktop-visual--password-page 'new "sample")))
       (let ((filled (lispm-desktop-visual-step "masked" :changed empty :region field)))
         (lispm-desktop-visual--password-page 'new "ABC123")
         (lispm-desktop-visual-step "same-length" :same filled)
         (lispm-desktop-visual--password-page 'again "")
         (let ((again (lispm-desktop-visual-step "confirm" :changed empty :min 32)))
           (lispm-desktop-visual--password-page
            'again "" "The passwords do not match.  Try again.")
           (lispm-desktop-visual-step "mismatch" :changed again :min 32)))))))

(ert-deftest lispm-desktop-visual-setup-small-password ()
  "A short, narrow setup window must still show two working buttons."
  :tags '(lispm-visual)
  (with-temp-buffer
    (setq-local mode-line-format nil cursor-type nil)
    (let ((peer (current-buffer)))
      (lispm-desktop-visual--with-assistant
       (lambda ()
         (let ((page (list :frame (selected-frame) :operation 'setup :stage 'new)))
           (set-window-buffer (split-window-right 42) peer)
           (set-window-buffer (split-window-below 12) peer)
           (with-current-buffer (window-buffer)
             (erase-buffer)
             (lispm-desktop-auth--setup-page-draw page))
           (lispm-desktop-visual-capture "compact")
           (pcase-let* ((svg (lispm-desktop-visual--setup-svg))
                        (w (window-body-width nil t)) (h (window-body-height nil t))
                        (cw lispm-desktop-auth-setup-page-width)
                        (ch lispm-desktop-auth-setup-page-height)
                        (scale (min (/ (float w) cw) (/ (float h) ch)))
                        (`(,left ,top ,right ,bottom) (lispm-desktop-platinum-frame-margins))
                        (cy (+ top lispm-ui-title-bar-height))
                        (buttons (lispm-desktop-auth--setup-page-buttons
                                  left (- cw left right) cy (- ch cy bottom))))
             (should (< w cw))
             (should (< h ch))
             (should (equal (dom-attr svg 'viewBox) (format "0 0 %d %d" cw ch)))
             (pcase-dolist (`(,key . ,action) '((:cancel . cancel) (:confirm . confirm)))
               (pcase-let* ((`(,x ,width ,label) (plist-get buttons key))
                            (mx (+ x (/ width 2)))
                            (my (+ (plist-get buttons :y) (/ lispm-ui-button-height 2)))
                            (pos (posn-at-x-y
                                  (round (+ (/ w 2.0) (* scale (- mx (/ cw 2.0)))))
                                  (round (+ (/ h 2.0) (* scale (- my (/ ch 2.0)))))
                                  (selected-window))))
                 (should (member label (mapcar #'caddr (dom-by-tag svg 'text))))
                 (should (posn-image pos))
                 (should (eq action (lispm-desktop-auth--setup-page-event
                                     page (list 'mouse-1 pos)))))))))))))

(provide 'lispm-desktop-setup-scenarios)
;;; lispm-desktop-setup-scenarios.el ends here
