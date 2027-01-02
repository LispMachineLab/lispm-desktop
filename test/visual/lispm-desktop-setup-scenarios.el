;;; lispm-desktop-setup-scenarios.el --- Setup progress and password display  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Inspect the image actually mounted in the assistant's window.  Feed
;; synthetic keys to Setup and Auth without installing packages, starting
;; the Auth service, storing a password or saving any preferences.

;;; Code:

(require 'dom)
(require 'xml)
(require 'lispm-desktop-assistant-scenarios)
(require 'lispm-desktop-auth)
(require 'lispm-auth)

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

(defun lispm-desktop-visual--start-progress ()
  "Reach the progress page by choosing the profile language, Vim and Platinum."
  (let* ((language lispm-desktop-language)
         (keys (list (lispm-desktop-visual--language-key language) ?v ?m)))
    (setq lispm-desktop-language nil)
    (cl-letf (((symbol-function 'lispm-kit-system-language)
               (lambda () (if (eq language 'en-US) 'zh-Hans 'en-US)))
              ((symbol-function 'lispm-desktop-assistant--read)
               (lambda () (should keys) (pop keys)))
              ((symbol-function 'lispm-desktop-assistant--ask-in-minibuffer)
               (lambda (_) (ert-fail "Setup fell back to the minibuffer"))))
      (should (equal (lispm-desktop-assistant-ask (lispm-desktop-visual--setup-questions))
                     `((lispm-desktop-language . ,language)
                       (lispm-desktop-editing-style . vim)
                       (lispm-desktop-theme . platinum))))
      (should-not keys)
      (should (eq lispm-desktop-language language)))))

(defun lispm-desktop-visual--setup-summary (svg)
  "Require all three choices between the heading and logo in SVG."
  (let* ((chosen (string-join (list (lispm-desktop-language-name lispm-desktop-language)
                                    (lispm-desktop-tr "Vim keys")
                                    (lispm-desktop-tr "Classic Mac OS")) ", "))
         (expected (lispm-desktop-tr "%s.  This takes a moment." chosen))
         (texts (dom-by-tag svg 'text))
         (title (seq-find (lambda (node) (equal (caddr node) (lispm-desktop-tr "Setting LispM up…")))
                          texts))
         (logo (seq-find (lambda (node) (equal "96" (dom-attr node 'width)))
                         (dom-by-tag svg 'image))))
    (should title)
    (should logo)
    (cl-flet ((y (node) (string-to-number (dom-attr node 'y)))
              (compact (s) (replace-regexp-in-string "[[:space:]]+" "" s)))
      (let ((lines (seq-filter (lambda (node) (< (y title) (y node) (y logo))) texts)))
        (should (equal (compact expected) (compact (mapconcat #'caddr lines ""))))))))

(ert-deftest lispm-desktop-visual-setup-progress ()
  "Check the setup counter, translated stage and progress bar independently."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-assistant
   (lambda ()
     (let ((lispm-desktop-assistant--last-done 0)
           (lispm-desktop-assistant--last-total 4)
           (lispm-desktop-assistant--setup-stage nil)
           (lispm-desktop-assistant--package-count nil)
           first previous bar)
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
           (lispm-desktop-visual--setup-summary svg)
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
        first previous :region (list 0 0 (window-body-width nil t) (- (cadr bar) 12)))))
   #'lispm-desktop-visual--start-progress))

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

(defun lispm-desktop-visual--password-page (page stage length &optional message)
  "Check Auth PAGE at STAGE for LENGTH masked characters and optional MESSAGE."
  (should (eq 'setup (plist-get page :operation)))
  (should (eq stage (plist-get page :stage)))
  (should (= length (length (plist-get page :password))))
  (should (eq (eq stage 'new) (null (plist-get page :first))))
  (should (equal (plist-get page :message) (and message (lispm-desktop-tr message))))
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
    (should (= length (length dots)))
    (lispm-desktop-visual--setup-rect svg 22)))

(ert-deftest lispm-desktop-visual-setup-password ()
  "Equal length inputs must render identically.  Show a rejected confirmation."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-assistant
   (lambda ()
     (should-not (get-buffer " *LispM Password*"))
     (let* (page field empty filled keys
            (steps '(("new" new 0 "sample")
                     ("masked" new 6 "\d\d\d\d\d\dABC123")
                     ("same-length" new 6 "\r")
                     ("confirm" again 0 "sample\r")
                     ("mismatch" new 0 "\e" "The passwords do not match.  Try again.")))
            (lispm-auth-translate-function #'lispm-desktop-auth--tr)
            (lispm-auth-page-window-draw-function
             (lambda (current)
               (setq page current)
               (lispm-desktop-auth--setup-page-draw current)))
            (lispm-auth--page-event-function
             (lambda ()
               (unless keys
                 (should steps)
                 (pcase-let* ((`(,id ,stage ,count ,input . ,feedback) (pop steps))
                              (rect (lispm-desktop-visual--password-page
                                     page stage count (car feedback))))
                   (pcase id
                     ("new" (setq field rect empty (lispm-desktop-visual-capture id)))
                     ("masked"
                      (should (equal rect field))
                      (setq filled (lispm-desktop-visual-step id :changed empty :region field)))
                     ("same-length" (lispm-desktop-visual-step id :same filled))
                     ("confirm" (lispm-desktop-visual-step id :changed empty :min 32))
                     ("mismatch"
                      ;; Auth must clear both entries and return to the initial
                      ;; field.  Compare only the feedback below the field.
                      (should (equal rect field))
                      (pcase-let ((`(,x ,y ,width ,height) field))
                        (lispm-desktop-visual-step id :changed empty :min 8
                                                   :region (list x (+ y height) width 32)))))
                   (setq keys (string-to-list input))))
               (pop keys))))
       (should-not (lispm-auth--page-read-1 "New LispM password: " t nil))
       (should-not steps)
       (should-not keys)))))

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
