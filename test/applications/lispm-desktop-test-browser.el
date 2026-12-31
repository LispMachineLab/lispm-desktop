;;; lispm-desktop-test-browser.el --- Browser tests  -*- lexical-binding: t; -*-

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

;;;; The browser

(ert-deftest lispm-desktop-test-browser-keys-show-in-menus ()
  "The browser's Command keys show beside their menu items."
  (should (equal (lispm-desktop-browser--key 'lispm-browser-add-bookmark) "M-d"))
  (let ((lispm-desktop-browser--navigation '(:page t :back t :forward t)))
    (should (equal (plist-get (car (lispm-desktop-browser--go-items)) :key) "M-["))))

(ert-deftest lispm-desktop-test-browser-tabs-close ()
  "Each page's tab has a cross closing that page; a middle click on a tab
closes it too.  The + tab has neither."
  (let ((a (generate-new-buffer " a"))
        (b (generate-new-buffer " b"))
        (closed nil)
        (lispm-ui-current-palette (lispm-desktop-test--platinum-palette)))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-browser-tabs) (lambda () (list a b)))
                  ((symbol-function 'lispm-desktop-browser--window) #'selected-window)
                  ((symbol-function 'lispm-browser-favicon) #'ignore)
                  ((symbol-function 'lispm-browser-uri) #'ignore)
                  ((symbol-function 'lispm-browser-title) #'buffer-name)
                  ((symbol-function 'lispm-browser-close-tab) (lambda (buffer) (push buffer closed)))
                  ((symbol-function 'lispm-desktop-platinum-press)
                   (lambda (_position _pressed-p command) (funcall command))))
          (let* ((line (save-window-excursion
                         (set-window-buffer nil b)
                         (lispm-desktop-browser--tab-line)))
                 (boxes (seq-filter (lambda (i) (equal (get-text-property i 'help-echo line) "Close this tab"))
                                    (number-sequence 0 (1- (length line)))))
                 (event `(down-mouse-1 (,(selected-window) tab-line (20 . 5) 0))))
            (should (= (length boxes) 2))
            (dolist (box boxes)
              (funcall (keymap-lookup (get-text-property box 'keymap line) "<tab-line> <down-mouse-1>")
                       event))
            (should (equal closed (list b a)))
            (setq closed nil)
            (funcall (keymap-lookup (get-text-property (1- (car boxes)) 'keymap line)
                                    "<tab-line> <mouse-2>"))
            (should (equal closed (list a)))
            ;; The + tab, after the second page's three slices and edge.
            (should (equal (get-text-property (+ (cadr boxes) 3) 'help-echo line) "New tab"))
            (should-not (keymap-lookup (get-text-property (+ (cadr boxes) 3) 'keymap line)
                                       "<tab-line> <mouse-2>"))))
      (mapc #'kill-buffer (list a b)))))

(defconst lispm-desktop-test--png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFBQIAX8jx0gAAAABJRU5ErkJggg==")
  "A PNG one pixel square, standing in for an extension's icon.")

(ert-deftest lispm-desktop-test-browser-extension-buttons-draw ()
  "An extension's toolbar button is a small bevel holding its icon, greyed
when it does nothing on the page, its badge at the lower right, pushed in
while its popup is up; one without an icon shows its name's initial.  The
Extensions button is a puzzle piece in a bevel."
  (let* ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
         (icon `(image :type png :data ,lispm-desktop-test--png :width 16 :height 16))
         (button (list :id "a" :name "Blocker" :icon icon :badge "12345"
                       :badge-color "#123456" :badge-text-color "#FFFFFF" :enabled t))
         (svg (lispm-desktop-browser--draw-extension button)))
    (should (string-search (format "xlink:href='data:image/png;base64,%s'"
                                   (base64-encode-string lispm-desktop-test--png t))
                           svg))
    (should (string-search "opacity='1'" svg))
    ;; The badge: four characters at most, in its colours.
    (should (string-search ">1234</text>" svg))
    (should (string-search "fill='#123456'" svg))
    (should (string-search "opacity='0.45'"
                           (lispm-desktop-browser--draw-extension (plist-put (copy-sequence button) :enabled nil))))
    ;; Pushed in: the bevel's top edge is shaded, not lit.
    (let ((shade (lispm-ui-color :shade)))
      (should-not (string-search (format "<rect width='24' height='1' fill='%s'/>" shade) svg))
      (should (string-search (format "<rect width='24' height='1' fill='%s'/>" shade)
                             (lispm-desktop-browser--draw-extension (plist-put (copy-sequence button) :open t)))))
    (should (string-search ">B</text>" (lispm-desktop-browser--draw-extension '(:id "b" :name "blocker" :enabled t))))
    (should (string-search "<path d='M4.5 8 H8.4" (lispm-desktop-browser--draw-puzzle nil)))))

(ert-deftest lispm-desktop-test-browser-extension-buttons-end-the-toolbar ()
  "The location toolbar ends with a button per extension lispm-browser puts
on the toolbar, then the Extensions button, each marked as the button it
is; the address field stops short of them."
  (let ((buttons '((:id "a" :name "Blocker" :enabled t) (:id "b" :name "Wallet" :enabled t)))
        (drawn nil))
    (cl-letf (((symbol-function 'display-graphic-p) #'always)
              ((symbol-function 'lispm-browser-extensions-supported-p) #'always)
              ((symbol-function 'lispm-browser-extensions-buttons) (lambda () buttons))
              ((symbol-function 'lispm-desktop-browser--image)
               (lambda (key _draw) (push key drawn) `(image :type svg :data ,(format "%S" key)))))
      (pcase-let ((`(,string . ,width) (lispm-desktop-browser--extension-buttons)))
        (should (= width (+ (* 2 (+ lispm-desktop-browser-extension-size lispm-desktop-browser-extension-gap))
                            lispm-desktop-browser-extension-size)))
        (should (equal (delq nil (mapcar (lambda (i) (get-text-property i 'lispm-browser-extensions-button string))
                                         (number-sequence 0 (1- (length string)))))
                       '("a" "b" menu)))
        (should (equal (mapcar #'car drawn) '(puzzle extension extension))))
      (with-temp-buffer
        (setq-local lispm-desktop-browser--address-start (copy-marker (point-min)))
        (insert "https://example.com/")
        (lispm-desktop-browser--draw-field)
        (let ((after (overlay-get lispm-desktop-browser--field 'after-string)))
          (should (equal (plist-get (cdr (get-text-property 0 'display after)) :align-to)
                         `(- right (,(+ 12 8 (+ (* 2 26) 24))))))
          (should (string-search " " (substring after 1))))))
    ;; Where nothing is drawn, the field reaches across.
    (cl-letf (((symbol-function 'lispm-desktop-browser--extension-buttons) #'ignore))
      (with-temp-buffer
        (setq-local lispm-desktop-browser--address-start (copy-marker (point-min)))
        (lispm-desktop-browser--draw-field)
        (should (equal (plist-get (cdr (get-text-property 0 'display (overlay-get lispm-desktop-browser--field 'after-string)))
                                  :align-to)
                       '(- right (12))))))))

(ert-deftest lispm-desktop-test-browser-extension-buttons-anchor ()
  "A popup pressed from the keyboard hangs under its button, found on the
location toolbar's line; the toolbar's menus open under their button,
flush with its right edge."
  (let ((asked nil)
        (shown nil))
    (cl-letf (((symbol-function 'lispm-desktop-browser--address-window) #'selected-window)
              ((symbol-function 'window-pixel-edges) (lambda (&rest _) '(0 100 800 200)))
              ((symbol-function 'window-inside-pixel-edges) (lambda (&rest _) '(0 180 800 200)))
              ((symbol-function 'lispm-browser-extensions-button-anchor)
               (lambda (&rest args) (setq asked args) 'anchor))
              ((symbol-function 'lispm-ui-menu)
               (lambda (items x y align) (push (list items x y align lispm-ui-menu-parent) shown))))
      (should (eq (lispm-desktop-browser--extension-anchor "a") 'anchor))
      (should (equal asked (list (selected-window) (+ 80 3) 24 "a")))
      (lispm-desktop-browser--popup-at '(items) (list 'frame 700 83 24 24))
      (should (equal shown '(((items) 724 107 right frame)))))))

(ert-deftest lispm-desktop-test-browser-address-typing-replaces ()
  "Typing or pasting in the address field replaces the address Open
Location marks, though `delete-selection-mode' stays off: elsewhere text
typed still goes in beside the region, and other keys keep their ways."
  (let ((transient-mark-mode t)
        (delete-selection-mode nil)
        (kill-ring '("lispm.org"))
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (global (current-global-map))
        (buffer (lispm-desktop-browser--address-buffer)))
    (cl-letf (((symbol-function 'lispm-browser-shown-buffer) #'ignore)
              ((symbol-function 'lispm-desktop-browser--bookmarks-button) (lambda () "Bookmarks"))
              ((symbol-function 'lispm-ui-icon) (lambda (_) "*"))
              ((symbol-function 'lispm-desktop-clipboard-text) (lambda () "example.com")))
      (unwind-protect
          (save-window-excursion
            ;; Command-V pastes, as `lispm-desktop-setup-keys' binds it.
            (use-global-map (define-keymap :parent global "M-v" #'lispm-desktop-paste))
            (switch-to-buffer buffer)
            (cl-flet ((type (keys)
                        (lispm-desktop-browser--render-address "https://duckduckgo.com/")
                        (lispm-desktop-browser-focus-address)
                        (execute-kbd-macro (kbd keys))
                        (lispm-desktop-browser--edited-address)))
              (should (equal (lispm-browser-input-url (type "github.com/LispMachineLab/lispm-desktop"))
                             "https://github.com/LispMachineLab/lispm-desktop"))
              (should (equal (type "C-y") "lispm.org"))
              (should (equal (type "M-v") "example.com"))
              ;; Moving and copying leave the address as it was.
              (should (equal (type "C-b M-w") "https://duckduckgo.com/"))
              (should (equal (car kill-ring) "https://duckduckgo.com"))
              ;; Once the mark is gone, text typed goes in at point.
              (should (equal (type "C-SPC C-SPC ?q=1") "https://duckduckgo.com/?q=1")))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (insert "abc")
              (push-mark (point-min) t t)
              (execute-kbd-macro "x")
              (should (equal (buffer-string) "abcx"))
              ;; Text pasted into a page leaves the buffer's region alone.
              (setq-local lispm-desktop-paste-function #'ignore)
              (should-not (lispm-desktop--paste-delete-selection))))
        (use-global-map global)
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-browser-address-selection-stays-in-field ()
  "The address field selects only its own text: a triple click, which
selects the whole line, selects the address, not the toolbar's Bookmarks
button and Location label before it, and \\`C-a' goes to the address's
start."
  (let ((transient-mark-mode t)
        (buffer (lispm-desktop-browser--address-buffer)))
    (cl-letf (((symbol-function 'lispm-browser-shown-buffer) #'ignore)
              ((symbol-function 'lispm-desktop-browser--bookmarks-button) (lambda () "Bookmarks"))
              ((symbol-function 'lispm-ui-icon) (lambda (_) "*")))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buffer)
            (lispm-desktop-browser--render-address "https://example.com/")
            (let ((start (marker-position lispm-desktop-browser--address-start)))
              ;; What a triple click leaves, the line from its start.
              (push-mark (point-min) t t)
              (goto-char (point-max))
              (run-hooks 'post-command-hook)
              (should (equal (list (region-beginning) (region-end)) (list start (point-max))))
              (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                             "https://example.com/"))
              (deactivate-mark)
              (execute-kbd-macro (kbd "C-a"))
              (should (= (point) start))
              ;; Within the field, point and the mark stay where they are.
              (push-mark (1+ start) t t)
              (goto-char (+ start 5))
              (run-hooks 'post-command-hook)
              (should (equal (list (mark) (point)) (list (1+ start) (+ start 5))))))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-browser-long-url-stays-single-line ()
  "An ultra-long URL never wraps and pans inside a fixed inner viewport.
`truncate-lines' remains enabled after `visual-line-mode' is turned off,
unfocused overflowing tails elide with an ellipsis and full-URL tooltip
while keeping visible prefix characters directly clickable, and focused
cursor motion pans left/right inside the field with `window-hscroll' at 0."
  (let ((buffer (lispm-desktop-browser--address-buffer))
        (long-url (concat "https://example.com/" (make-string 240 ?a) "?q=1")))
    (cl-letf (((symbol-function 'lispm-browser-shown-buffer) #'ignore)
              ((symbol-function 'lispm-desktop-browser--bookmarks-button) (lambda () "Bookmarks"))
              ((symbol-function 'lispm-ui-icon) (lambda (_) "*"))
              ((symbol-function 'lispm-desktop-browser--extension-buttons) #'ignore))
      (unwind-protect
          (save-window-excursion
            (let* ((top (selected-window))
                   (bottom (split-window top nil 'below)))
              (set-window-buffer top buffer)
              (with-current-buffer buffer
                (should truncate-lines)
                (should (equal (assq 'truncation fringe-indicator-alist)
                               '(truncation nil nil))))
              ;; Select the bottom window so the address field is unfocused.
              (select-window bottom)
              (cl-letf (((symbol-function 'window-body-width)
                         (lambda (_win &optional pixelwise) (if pixelwise 80 80))))
                (let ((expected (concat long-url "ignored-line")))
                  (lispm-desktop-browser--render-address (concat long-url "\nignored-line"))
                  (with-current-buffer buffer
                    (should (= (count-lines (point-min) (point-max)) 1))
                    (should (equal (lispm-desktop-browser--edited-address) expected))
                    (should (= (window-point top)
                               (marker-position lispm-desktop-browser--address-start)))
                    (should (= (window-hscroll top) 0))
                    ;; Visible prefix stays real text; only the overflowing tail is elided.
                    (should-not (overlay-get lispm-desktop-browser--field 'display))
                    (should (equal (overlay-get lispm-desktop-browser--field 'help-echo) expected))
                    (should-not (and lispm-desktop-browser--field-left
                                     (overlay-buffer lispm-desktop-browser--field-left)))
                    (should (overlay-buffer lispm-desktop-browser--field-right))
                    (should (equal (overlay-get lispm-desktop-browser--field-right 'display) "…"))
                    (should (> (overlay-start lispm-desktop-browser--field-right)
                               (marker-position lispm-desktop-browser--address-start)))
                    (should (= (overlay-end lispm-desktop-browser--field-right) (point-max))))
                  ;; Focusing and moving to the end pans the inner viewport right, keeping hscroll 0.
                  (select-window top)
                  (goto-char (point-max))
                  (lispm-desktop-browser--keep-in-field)
                  (with-current-buffer buffer
                    (should (= (window-hscroll top) 0))
                    (should (> lispm-desktop-browser--field-scroll 0))
                    (should (overlay-buffer lispm-desktop-browser--field-left))
                    (should (eq (overlay-get lispm-desktop-browser--field-left 'invisible) t))
                    (should-not (and lispm-desktop-browser--field-right
                                     (overlay-buffer lispm-desktop-browser--field-right))))
                  ;; Moving back to the start pans the inner viewport left to 0.
                  (goto-char lispm-desktop-browser--address-start)
                  (lispm-desktop-browser--keep-in-field)
                  (with-current-buffer buffer
                    (should (= (window-hscroll top) 0))
                    (should (= lispm-desktop-browser--field-scroll 0))
                    (should-not (and lispm-desktop-browser--field-left
                                     (overlay-buffer lispm-desktop-browser--field-left)))
                    (should (overlay-buffer lispm-desktop-browser--field-right))
                    (should (eq (overlay-get lispm-desktop-browser--field-right 'invisible) t))
                    (should-not (overlay-get lispm-desktop-browser--field-right 'display))
                    ;; Inserting text with newlines strips CR/LF to stay single-line.
                    (goto-char (point-max))
                    (insert "\r\nsecond-line")
                    (should (= (count-lines (point-min) (point-max)) 1))
                    (should-not (string-match-p "[\r\n]" (buffer-string))))))))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-throbber-turns-while-loading ()
  "The throbber turns while the shown page loads and rests once it is done."
  (let ((lispm-desktop-browser--throbber-frame nil)
        (lispm-desktop-browser--throbber-timer nil)
        (loading t))
    (with-temp-buffer
      (setq-local xwidget-webkit--loading-p t)
      (cl-letf (((symbol-function 'lispm-browser-shown-buffer)
                 (let ((buffer (current-buffer)))
                   (lambda () (setq-local xwidget-webkit--loading-p loading) buffer))))
        (lispm-desktop-browser--turn-throbber)
        (lispm-desktop-browser--turn-throbber)
        (should (eql lispm-desktop-browser--throbber-frame 1))
        (setq loading nil)
        (lispm-desktop-browser--turn-throbber)
        (should-not lispm-desktop-browser--throbber-frame)))))

(provide 'lispm-desktop-test-browser)
;;; lispm-desktop-test-browser.el ends here
