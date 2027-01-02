;;; lispm-desktop-assistant-scenarios.el --- First-start questions  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; The assistant is one SVG.  Observe text as it is drawn and send keys
;; at the modal event reader, without writing any preferences.

;;; Code:

(require 'ert)
(require 'dom)
(require 'lispm-desktop-visual)
(require 'lispm-desktop-assistant)
(require 'lispm-ui-look-presets)

(defun lispm-desktop-visual--with-assistant (fn &optional open)
  "Run FN in the setup window and restore the previous theme and layout.
OPEN may supply the interactive first-start flow instead of an empty page."
  (let ((custom-theme-load-path custom-theme-load-path)
        (themes custom-enabled-themes)
        (look lispm-ui-look)
        (dividers (mapcar (lambda (face)
                            (cons face (face-attribute face :foreground)))
                          '(window-divider window-divider-first-pixel window-divider-last-pixel)))
        (tabs (frame-parameter nil 'tab-bar-lines))
        (lispm-desktop-language lispm-desktop-language)
        (lispm-desktop-editing-style nil)
        (lispm-desktop-theme nil))
    (should-not (get-buffer lispm-desktop-assistant-buffer-name))
    (save-window-excursion
      (unwind-protect
          (progn
            (funcall (or open #'lispm-desktop-assistant--open))
            (funcall fn))
        (lispm-desktop-assistant-close)
        (unless (equal tabs (frame-parameter nil 'tab-bar-lines))
          (set-frame-parameter nil 'tab-bar-lines tabs))
        (when (and (null themes) (custom-theme-enabled-p 'platinum))
          (disable-theme 'platinum))
        (lispm-ui-look-apply look)
        (dolist (entry dividers)
          (set-face-attribute (car entry) (selected-frame) :foreground (cdr entry)))))))

(defun lispm-desktop-visual--assistant-geometry (page layout lines hint)
  "Require the text LINES drawn for PAGE, including HINT, to fit LAYOUT."
  (pcase-let* ((`(,x ,y ,w ,h) (plist-get layout :content))
               (cards (plist-get layout :cards))
               (`(,_ ,end-y ,_ ,end-h) (car (last cards)))
               (bottom (+ end-y end-h)))
    (dolist (key '(:title :step))
      (should (assoc (plist-get page key) lines)))
    ;; A missing label, or an ellipsis hiding the end of a hint, is not a fit.
    (cl-flet ((compact (text) (replace-regexp-in-string "[[:space:]]" "" text)))
      (cl-loop for choice in (plist-get page :choices) for card in cards do
               (pcase-let* ((`(,cx ,cy ,cw ,ch) card)
                            (inside (seq-filter
                                     (pcase-lambda (`(,_ ,left ,top ,right ,base))
                                       (and (<= cx left right (+ cx cw))
                                            (<= cy top base (+ cy ch))))
                                     lines)))
                 (should (string-search (compact (plist-get (cdr choice) :label))
                                        (compact (mapconcat #'car (reverse inside) ""))))))
      (should (string-search (compact hint) (compact (mapconcat #'car (reverse lines) "")))))
    (pcase-dolist (`(,text ,left ,top ,right ,base) lines)
      (ert-info ((format "Setup text %S at %s" text (list left top right base)))
        (should (<= x left right (+ x w)))
        (should (<= y top base (+ y h)))
        (when (and (< top bottom) (> base (cadar cards)))
          (should (seq-some
                   (pcase-lambda (`(,cx ,cy ,cw ,ch))
                     (and (<= cx left right (+ cx cw)) (<= cy top base (+ cy ch))))
                   cards)))
        (when (and (>= top bottom) (not (equal text (plist-get page :step)))
                   (plist-get layout :back))
          (should (<= base (cadr (plist-get layout :back)))))))))

(defun lispm-desktop-visual--assistant-focus (before after card)
  "Check that focus changes around CARD but its contents stay still."
  (pcase-let* ((`(,x ,y ,w ,h) card)
               (`(,dx ,dy . ,_) (window-inside-pixel-edges))
               (left (+ x dx)) (top (+ y dy)))
    (lispm-desktop-visual-compare before after :min 8 :max nil
                                  :region (list (- left 4) (- top 4) (+ w 8) (+ h 8)))
    (lispm-desktop-visual-compare before after
                                  :region (list (+ left 8) (+ top 8) (- w 16) (- h 16)))))

(defun lispm-desktop-visual--setup-questions ()
  "Return all three questions asked on an unconfigured first start."
  (cons lispm-desktop-assistant-language-question lispm-desktop-assistant-questions))

(defun lispm-desktop-visual--language-key (language)
  "Return the digit that selects LANGUAGE in the assistant."
  (+ ?2 (cl-position language lispm-desktop-languages :key #'car)))

(ert-deftest lispm-desktop-visual-setup-assistant ()
  "Choose a language and Vim, go back, then accept the second appearance."
  :tags '(lispm-visual)
  (let* ((language lispm-desktop-language)
         (questions (lispm-desktop-visual--setup-questions))
         (digit (lispm-desktop-visual--language-key language))
         (steps `(("language" 1 0 backtab) ("last" 1 7 ,digit)
                  ("keyboard" 2 0 tab) ("vim" 2 1 return)
                  ("looks" 3 0 ?\d) ("back" 2 1 return "vim")
                  ("again" 3 0 tab "looks") ("mac" 3 1 return)))
         (draw (symbol-function 'lispm-ui-svg-content))
         (center (symbol-function 'lispm-desktop-assistant--center))
         (lispm-desktop-language nil)
         lines canvas shots pages)
    ;; Start in a different language to exercise live translation.
    (cl-letf (((symbol-function 'lispm-kit-system-language)
               (lambda () (if (eq language 'en-US) 'zh-Hans 'en-US))))
      (lispm-desktop-visual--with-assistant
       (lambda ()
         (cl-letf (((symbol-function 'lispm-ui-svg-content)
                    (lambda (svg text x y h ink face)
                      (let ((end (funcall draw svg text x y h ink face)))
                        (when (equal (dom-attr svg 'width) (window-body-width nil t))
                          (unless (eq svg canvas) (setq canvas svg lines nil))
                          (push (list text x y end (+ y h)) lines))
                        end)))
                   ((symbol-function 'lispm-desktop-assistant--center)
                    (lambda (svg text x y h ink face)
                      (let ((half (/ (lispm-ui-text-width text face) 2.0)))
                        (push (list text (- x half) y (+ x half) (+ y h)) lines))
                      (funcall center svg text x y h ink face)))
                   ((symbol-function 'lispm-desktop-assistant--read)
                    (lambda ()
                      (should steps)
                      (pcase-let* ((`(,name ,step ,focus ,key . ,same) (pop steps))
                                   (`(t ,w ,h ,page ,ring nil ,_)
                                    lispm-desktop-assistant--shown)
                                   (layout (lispm-desktop-assistant--layout w h page))
                                   (shot (lispm-desktop-visual-capture name)))
                        (should (equal (plist-get page :step)
                                       (lispm-desktop-tr "Step %d of %d" step 3)))
                        (should (equal (mapcar #'car (plist-get page :choices))
                                       (pcase step
                                         (1 (cons nil (mapcar #'car lispm-desktop-languages)))
                                         (2 '(emacs vim))
                                         (3 '(genera platinum win3)))))
                        (should (= ring focus))
                        (should (eq (not (null (plist-get layout :back))) (> step 1)))
                        (when (> step 1) (should (eq lispm-desktop-language language)))
                        (cond (same (lispm-desktop-visual-compare (cdr (assoc (car same) shots)) shot))
                              ((> focus 0)
                               (lispm-desktop-visual--assistant-focus
                                (cdar shots) shot (nth focus (plist-get layout :cards)))))
                        (push (list page layout lines (lispm-desktop-assistant--hint page)) pages)
                        (push (cons name shot) shots)
                        key))))
           (should (equal (lispm-desktop-assistant--ask-on-page questions)
                          `((lispm-desktop-language . ,language)
                            (lispm-desktop-editing-style . vim)
                            (lispm-desktop-theme . platinum))))
           (should-not steps)
           (dolist (page pages)
             (apply #'lispm-desktop-visual--assistant-geometry page))))))))

(provide 'lispm-desktop-assistant-scenarios)
;;; lispm-desktop-assistant-scenarios.el ends here
