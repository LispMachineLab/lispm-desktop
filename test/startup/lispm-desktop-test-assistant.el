;;; lispm-desktop-test-assistant.el --- Assistant tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Loaded by lispm-desktop-test.el after the shared fixtures.

;;; Code:

(ert-deftest lispm-desktop-test-first-start-in-batch ()
  "A batch Emacs settles on Emacs keys and Platinum without asking.
Choices already made are kept, and the start that finds them made is
not a first start."
  (let ((lispm-desktop-editing-style nil)
        (lispm-desktop-theme nil))
    (cl-letf (((symbol-function 'lispm-desktop-assistant-ask)
               (lambda (_questions) (error "Asked in batch")))
              ((symbol-function 'customize-save-variable)
               (lambda (&rest _) (error "Saved in batch"))))
      (should (lispm-desktop--first-start))
      (should (eq lispm-desktop-editing-style 'emacs))
      (should (eq lispm-desktop-theme 'genera))))
  (let ((lispm-desktop-editing-style 'vim)
        (lispm-desktop-theme 'platinum))
    (should-not (lispm-desktop--first-start))
    (should (eq lispm-desktop-editing-style 'vim))
    (should (eq lispm-desktop-theme 'platinum))))

(ert-deftest lispm-desktop-test-first-start-question-order ()
  "A clean start must pass all three questions to the setup page in order."
  (let ((lispm-desktop-language nil)
        (lispm-desktop-editing-style nil)
        (lispm-desktop-theme nil)
        (noninteractive nil)
        asked)
    (cl-letf (((symbol-function 'lispm-desktop-assistant-ask)
               (lambda (questions) (setq asked (mapcar #'car questions)) nil))
              ((symbol-function 'customize-save-variable)
               (lambda (&rest _) (ert-fail "Saved deferred choices"))))
      (should (lispm-desktop--first-start))
      (should (equal asked '(lispm-desktop-language lispm-desktop-editing-style
                                                    lispm-desktop-theme))))))

(ert-deftest lispm-desktop-test-first-start-saves-answers ()
  "The first start asks only what is not chosen yet and saves the answers;
questions put off take the first choices, saved nowhere."
  (let ((lispm-desktop-editing-style nil)
        (lispm-desktop-theme nil)
        (noninteractive nil)
        (asked nil)
        (saved nil)
        (answers '((lispm-desktop-editing-style . vim) (lispm-desktop-theme . win3))))
    (cl-letf (((symbol-function 'lispm-desktop-assistant-ask)
               (lambda (questions) (setq asked (mapcar #'car questions)) answers))
              ((symbol-function 'customize-save-variable)
               (lambda (variable value &rest _)
                 (push (cons variable value) saved)
                 (set-default variable value))))
      (should (lispm-desktop--first-start))
      (should (equal asked '(lispm-desktop-editing-style lispm-desktop-theme)))
      (should (equal (reverse saved) answers))
      (should (eq lispm-desktop-editing-style 'vim))
      (should (eq lispm-desktop-theme 'win3))
      ;; The editing style chosen already, only the appearance is asked;
      ;; put off, it is Open Genera (`genera') for now.
      (setq lispm-desktop-theme nil saved nil answers nil)
      (should (lispm-desktop--first-start))
      (should (equal asked '(lispm-desktop-theme)))
      (should-not saved)
      (should (eq lispm-desktop-theme 'genera)))))

(defmacro lispm-desktop-test--with-assistant (events &rest body)
  "Run BODY with the assistant's page reading EVENTS, a list, in turn.
Nothing is drawn: the page is laid out on a window 1000 by 600 pixels.
Bind `shown' to what was shown, in order, each as (STEP FOCUSED PRESSED)."
  (declare (indent 1))
  `(let ((events ,events)
         (shown nil))
     (cl-letf (((symbol-function 'lispm-desktop-assistant--show)
                (lambda (page focused pressed)
                  (setq shown (append shown (list (list (plist-get page :step) focused pressed))))
                  (lispm-desktop-assistant--layout 1000 600 page)))
               ((symbol-function 'lispm-desktop-assistant--read)
                (lambda () (if events (pop events) (error "No more events"))))
               ((symbol-function 'sit-for) #'ignore))
       ,@body)))

(defun lispm-desktop-test--assistant-click (kind layout index)
  "Return a mouse event of KIND over the INDEXth card of LAYOUT, or Go Back
for INDEX `back', on the assistant's image."
  (pcase-let ((`(,x ,y ,w ,h) (if (eq index 'back)
                                  (plist-get layout :back)
                                (nth index (plist-get layout :cards)))))
    (list kind (list (selected-window) 1 '(0 . 0) 0 nil 1 '(0 . 0)
                     '(image :type svg) (cons (+ x (/ w 2)) (+ y (/ h 2))) '(1000 . 600)))))

(ert-deftest lispm-desktop-test-assistant-keys ()
  "A choice's letter chooses it, in either case; Tab and C-f, C-n move the
ring on and C-b, C-p back, round the choices, and Return or Space chooses
the one ringed; DEL goes back a question, ringing the choice made there;
Escape and C-g put the questions off."
  (let ((questions lispm-desktop-assistant-questions))
    (lispm-desktop-test--with-assistant '(?v ?W)
      (should (equal (lispm-desktop-assistant--ask-on-page questions)
                     '((lispm-desktop-editing-style . vim) (lispm-desktop-theme . win3)))))
    (lispm-desktop-test--with-assistant '(?e ?G)
      (should (equal (lispm-desktop-assistant--ask-on-page questions)
                     '((lispm-desktop-editing-style . emacs) (lispm-desktop-theme . genera)))))
    (lispm-desktop-test--with-assistant '(tab return ?\C-f ?\C-n ?\s)
      (should (equal (lispm-desktop-assistant--ask-on-page questions)
                     '((lispm-desktop-editing-style . vim) (lispm-desktop-theme . win3)))))
    (lispm-desktop-test--with-assistant '(?\C-b ?\C-p return backtab return)
      (should (equal (lispm-desktop-assistant--ask-on-page questions)
                     '((lispm-desktop-editing-style . emacs) (lispm-desktop-theme . win3)))))
    ;; DEL on the first question does nothing; on the second it goes back
    ;; to the first, Vim keys ringed, which Return chooses again.  A
    ;; button chosen blinks.
    (lispm-desktop-test--with-assistant '(?\d ?v ?\d return ?g)
      (should (equal (lispm-desktop-assistant--ask-on-page questions)
                     '((lispm-desktop-editing-style . vim) (lispm-desktop-theme . genera))))
      (should (equal shown '(("Step 1 of 2" 0 nil) ("Step 1 of 2" 0 nil) ("Step 1 of 2" 0 1)
                             ("Step 2 of 2" 0 nil)
                             ("Step 1 of 2" 1 nil) ("Step 1 of 2" 1 1)
                             ("Step 2 of 2" 0 nil) ("Step 2 of 2" 0 0)))))
    (dolist (put-off '(escape ?\C-g))
      (lispm-desktop-test--with-assistant (list ?e put-off)
        (should-not (lispm-desktop-assistant--ask-on-page questions))))
    ;; Keys meaning nothing here, and a while without any, are passed over.
    (lispm-desktop-test--with-assistant '(nil ?x ?\M-v (switch-frame nil) ?e ?m)
      (should (equal (lispm-desktop-assistant--ask-on-page questions)
                     '((lispm-desktop-editing-style . emacs) (lispm-desktop-theme . platinum)))))))

(ert-deftest lispm-desktop-test-assistant-mouse ()
  "A choice is chosen by pressing its button and letting go over it; let go
elsewhere, nothing is chosen.  Go Back goes back."
  (let* ((questions lispm-desktop-assistant-questions)
         (first (lispm-desktop-assistant--layout
                 1000 600 (lispm-desktop-assistant--page (nth 0 questions) 0 2)))
         (second (lispm-desktop-assistant--layout
                  1000 600 (lispm-desktop-assistant--page (nth 1 questions) 1 2))))
    (cl-flet ((click (kind layout index) (lispm-desktop-test--assistant-click kind layout index)))
      (lispm-desktop-test--with-assistant
          (list (click 'down-mouse-1 first 0) (click 'mouse-1 first 1)
                (click 'down-mouse-1 first 1) (click 'mouse-1 first 1)
                (click 'down-mouse-1 second 'back) (click 'mouse-1 second 'back)
                (click 'down-mouse-1 first 0) (click 'mouse-1 first 0)
                (click 'down-mouse-1 second 1) (click 'drag-mouse-1 second 1))
        (should (equal (lispm-desktop-assistant--ask-on-page questions)
                       '((lispm-desktop-editing-style . emacs) (lispm-desktop-theme . platinum))))
        ;; A button is drawn held down while pressed over it.
        (should (equal shown '(("Step 1 of 2" 0 nil) ("Step 1 of 2" 0 0)
                               ("Step 1 of 2" 0 nil) ("Step 1 of 2" 0 1)
                               ("Step 2 of 2" 0 nil) ("Step 2 of 2" 0 back)
                               ("Step 1 of 2" 1 nil) ("Step 1 of 2" 1 0)
                               ("Step 2 of 2" 0 nil) ("Step 2 of 2" 0 1))))))))

(ert-deftest lispm-desktop-test-assistant-layout ()
  "The window stands in the middle of the page, its choices side by side
inside it, as wide as one another, and Go Back at its bottom right."
  (let* ((page (lispm-desktop-assistant--page (nth 1 lispm-desktop-assistant-questions) 1 2))
         (layout (lispm-desktop-assistant--layout 1000 600 page)))
    (pcase-let ((`(,x ,y ,w ,h) (plist-get layout :window))
                (`(,cx ,cy ,cw ,ch) (plist-get layout :content))
                (`((,ax ,ay ,aw ,ah) (,bx ,by ,bw ,bh) (,dx ,dy ,dw ,dh)) (plist-get layout :cards))
                (`(,gx ,gy ,gw ,gh) (plist-get layout :back)))
      (should (= x (/ (- 1000 w) 2)))
      (should (= y (/ (- 600 h) 2)))
      (should (and (= ay by dy) (= aw bw dw) (= ah bh dh) (< (+ ax aw) bx) (< (+ bx bw) dx)))
      (should (= (- ax cx) (- (+ cx cw) (+ dx dw))))
      (should (<= cy ay (+ ay ah) gy (+ gy gh) (+ cy ch)))
      (should (<= (+ cx (/ cw 2)) gx (+ gx gw) (+ cx cw)))
      (should (eq (lispm-desktop-assistant--target-at layout (+ ax 5) (+ ay 5)) 0))
      (should (eq (lispm-desktop-assistant--target-at layout (+ bx bw -1) (+ by bh -1)) 1))
      (should (eq (lispm-desktop-assistant--target-at layout (+ dx dw -1) (+ dy dh -1)) 2))
      (should (eq (lispm-desktop-assistant--target-at layout (1+ gx) (1+ gy)) 'back))
      (should-not (lispm-desktop-assistant--target-at layout (+ ax aw 1) ay))
      (should-not (lispm-desktop-assistant--target-at layout 0 0)))
    ;; A page too small for the window keeps the window's top left on it.
    (should (equal (seq-take (plist-get (lispm-desktop-assistant--layout 300 200 page) :window) 2)
                   '(0 0)))))

(ert-deftest lispm-desktop-test-assistant-small-viewport ()
  "Long labels wrap, and each scaled button responds where it is painted."
  (let* ((lispm-desktop-language 'en-US)
         (palette (lispm-desktop-test--platinum-palette))
         (lispm-ui-current-palette palette)
         (page (lispm-desktop-assistant--page (nth 1 lispm-desktop-assistant-questions) 2 3)))
    ;; Batch Emacs measures in cells.  Simulate a nine-pixel font to force
    ;; both the Genera label and the keyboard instructions onto two lines.
    (cl-letf (((symbol-function 'string-pixel-width) (lambda (s) (* 9 (string-width s)))))
      (let* ((layout (lispm-desktop-assistant--layout 430 290 page))
             (svg (lispm-desktop-assistant-draw palette 430 290 page 0 nil))
             (text (mapconcat #'dom-text (dom-by-tag svg 'text) " "))
             (view (mapcar #'string-to-number (split-string (dom-attr svg 'viewBox))))
             (w (nth 2 view)) (h (nth 3 view))
             (scale (min (/ 430.0 w) (/ 290.0 h))))
        (should (string-search "Classic Lisp Machine" text))
        (should (> (length (plist-get layout :hints)) 1))
        (should (< (+ (plist-get layout :hint-top) (* 16 (length (plist-get layout :hints))))
                   (cadr (plist-get layout :back))))
        (should (< scale 1))
        ;; Project each button's centre using SVG's default xMidYMid meet.
        (cl-mapc
         (pcase-lambda (target `(,left ,top ,width ,height))
           (should (<= 0 left (+ left width) w))
           (should (<= 0 top (+ top height) h))
           (let ((x (round (+ 215 (* scale (- (+ left (/ width 2.0)) (/ w 2.0))))))
                 (y (round (+ 145 (* scale (- (+ top (/ height 2.0)) (/ h 2.0)))))))
             (should (eq target (lispm-desktop-assistant--target-at layout x y)))))
         '(0 1 2 back) (append (plist-get layout :cards) (list (plist-get layout :back))))
        (should-not (lispm-desktop-assistant--target-at layout 0 0))))))

(ert-deftest lispm-desktop-test-assistant-draw ()
  "The page is a Platinum window on the desktop, titled Welcome to LispM:
the question, both choices with their keys, how to choose; the last
page, while LispM is set up, says so and what was chosen."
  (let* ((palette (lispm-desktop-test--platinum-palette))
         (lispm-ui-current-palette palette)
         (questions lispm-desktop-assistant-questions)
         (page (lispm-desktop-assistant--page (nth 1 questions) 1 2))
         (svg (lispm-desktop-assistant-draw palette 1000 600 page 0 nil))
         (texts (mapcar #'dom-text (dom-by-tag svg 'text))))
    (dolist (text '("Welcome to LispM" "Which system do you know?" "Classic Lisp Machine" "Classic Mac OS" "Classic Win32"
                    "G" "M" "W" "Step 2 of 2" "Go Back"))
      (should (member text texts)))
    (should (seq-find (lambda (text) (string-prefix-p "Press G or M or W" text)) texts))
    (pcase-let ((`(,cx ,cy ,_ ,_) (plist-get (lispm-desktop-assistant--layout 1000 600 page) :content)))
      (should (equal (lispm-desktop-test--pixel svg 1 1) (upcase (plist-get palette :desktop))))
      (should (equal (lispm-desktop-test--pixel svg (+ cx 2) (+ cy 80)) "#DDDDDD")))
    (let* ((done (lispm-desktop-assistant--done-page
                  questions '((lispm-desktop-editing-style . vim) (lispm-desktop-theme . win3))))
           (texts (mapcar #'dom-text (dom-by-tag (lispm-desktop-assistant-draw
                                                  palette 1000 600 (plist-put done :status "Installing…")
                                                  nil nil)
                                                 'text))))
      ;; svg.el writes characters past ASCII as references: … is &#8230;.
      (should (seq-find (lambda (text) (string-prefix-p "Setting LispM up" text)) texts))
      (should (seq-find (lambda (text) (string-prefix-p "Installing" text)) texts))
      (should (seq-find (lambda (text) (string-search "Vim keys, Classic Win32." text)) texts)))
    (should (string-search "Emacs keys, Classic Lisp Machine for now"
                           (plist-get (lispm-desktop-assistant--done-page questions nil) :detail)))))

(ert-deftest lispm-desktop-test-assistant-package-message-cleanup ()
  "Package messages are captured only during the operation, even on error."
  (let ((lispm-desktop-assistant--window (selected-window))
        (lispm-desktop-assistant--last-page (list :picture t))
        (shown nil))
    (cl-letf (((symbol-function 'lispm-desktop-assistant--visible-p) (lambda () t))
              ((symbol-function 'lispm-desktop-assistant--show)
               (lambda (page &rest _) (setq shown page))))
      (should-error
       (lispm-desktop-assistant--package-operation
        (lambda () (message "Contacting host: example") (error "failed"))))
      (should (equal (plist-get shown :message) "Contacting host: example"))
      (should-not (advice-member-p #'lispm-desktop-assistant--package-message 'message)))))

(ert-deftest lispm-desktop-test-assistant-subprogress-and-status-i18n ()
  "Setup stages and package installations translate their status and advance subprogress."
  (let ((lispm-desktop-assistant--window (selected-window))
        (lispm-desktop-assistant--last-page (list :picture t))
        (lispm-desktop-assistant--package-count (cons 0 2))
        (lispm-desktop-language 'zh-Hans)
        (desc (package-desc-create :name 'magit :version '(4 0)))
        (shown nil))
    (cl-letf (((symbol-function 'lispm-desktop-assistant--visible-p) (lambda () t))
              ((symbol-function 'lispm-desktop-assistant--show)
               (lambda (page &rest _)
                 (setq lispm-desktop-assistant--last-page page
                       shown page))))
      (lispm-desktop-assistant-progress 0 4 "Preparing common packages")
      (should (equal lispm-desktop-assistant--setup-stage "Preparing common packages"))
      (should (equal (plist-get shown :status) "正在准备常用软件包…"))
      (setq lispm-desktop-assistant--package-count (cons 0 2))
      (lispm-desktop-assistant--package-operation (lambda (&rest _) 'ok) desc)
      (should (equal (plist-get shown :status) "正在安装软件包：magit（1 / 2）…"))
      (should (> (plist-get shown :subprogress) 0.0)))))

(ert-deftest lispm-desktop-test-assistant-in-minibuffer ()
  "Where the page cannot be drawn, the questions are asked in the
minibuffer, by the same keys; C-g puts them off."
  (should-not (lispm-desktop-assistant-available-p))
  (let ((keys (list ?v ?w)))
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (_prompt choices &rest _) (assq (pop keys) choices))))
      (should (equal (lispm-desktop-assistant-ask lispm-desktop-assistant-questions)
                     '((lispm-desktop-editing-style . vim) (lispm-desktop-theme . win3))))))
  (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) (signal 'quit nil))))
    (should-not (lispm-desktop-assistant-ask lispm-desktop-assistant-questions))))

(provide 'lispm-desktop-test-assistant)
;;; lispm-desktop-test-assistant.el ends here
