;; -*- lexical-binding: t; -*-
;;; lispm-desktop-visual-genera-test.el --- Genera screen and terminal regressions
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded after lispm-desktop-test.el.  Use synthetic pixels in batch Emacs.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'xml)
(require 'lispm-desktop-genera)
(require 'lispm-desktop-term)
(require 'lispm-ui-tokens)

(ert-deftest lispm-desktop-visual-genera-finder-system-submenu ()
  "Finder keeps active file actions first and groups system commands."
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (lispm-finder-mode)
      (let ((lispm-desktop-look 'genera)
            (system '((:label "Bury" :action ignore)
                      (:label "Restart" :action ignore))))
        (cl-letf (((symbol-function 'lispm-desktop-genera-system-items)
                   (lambda (&optional _) system)))
          (let ((menu (lispm-desktop-popup-augment-items
                       '((:label "Open" :action ignore)
                         (:label "Rename" :action ignore :enabled nil))
                       (selected-window))))
            (should (= (length menu) 3))
            (should (equal (plist-get (car menu) :label) "Open"))
            (should (eq (cadr menu) 'separator))
            (should (equal (plist-get (nth 2 menu) :submenu) system))))))))

(ert-deftest lispm-desktop-visual-genera-terminal-contrast ()
  "Keep ANSI ink readable on paper, black and inverse video."
  (let ((custom-enabled-themes '(genera))
        (lispm-desktop-term--faces (make-hash-table :test #'equal))
        (lispm-desktop-term--palette
         ["#000000" "#8b0000" "#005500" "#6b4c00" "#000000" "#1a1a1a" "#333333" "#f5f5f5"
          "#555555" "#8b0000" "#005500" "#6b4c00" "#000000" "#1a1a1a" "#333333" "#ffffff"]))
    (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "#000000"))
              ((symbol-function 'face-background) (lambda (&rest _) "#ffffff")))
      (dolist (fg (number-sequence -1 15))
        (dolist (bg (number-sequence -1 15))
          (dolist (flags '(0 8))
            (let* ((face (lispm-desktop-term--face fg bg flags))
                   (ink (or (plist-get face :foreground) "#000000"))
                   (paper (or (plist-get face :background) "#ffffff")))
              (should (>= (lispm-ui-contrast-ratio ink paper) 4.5))))))
      (should-not (lispm-desktop-term--face -1 -1 0))
      (should (equal (plist-get (lispm-desktop-term--face 15 -1 8) :background)
                     (plist-get (lispm-desktop-term--face 15 -1 0) :foreground)))
      (dolist (fg '(1 15))
        (should (eq (plist-get (lispm-desktop-term--face fg -1 0) :weight) 'bold)))
      (should (plist-get (lispm-desktop-term--face 3 -1 0) :underline))
      (should (equal (lispm-desktop-term--face 231 -1 0) '(:foreground "#ffffff")))
      (let ((custom-enabled-themes '(platinum))
            (lispm-desktop-term--faces (make-hash-table :test #'equal)))
        (should (equal (lispm-desktop-term--face 15 -1 0) '(:foreground "#ffffff")))))))

(ert-deftest lispm-desktop-visual-genera-resize-command ()
  "Opening or closing decorations moves the command at most one line."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-input "help")
          (lispm-desktop-genera--listener-output "请键入命令。"))
      (dolist (sweep '((640 300 0 1) (360 720 1 0)))
        (pcase-let ((`(,width ,height ,dx ,dy) sweep)
                    (previous nil))
          (dotimes (_ 21)
            (let* ((svg (lispm-desktop-genera-welcome-svg width height))
                   (y (cdr lispm-desktop-genera--welcome-cursor-xy)))
              (should (string-search "请键入命令。" svg))
              (should (string-search "help█" svg))
              (when previous (should (<= (abs (- y previous)) 17)))
              (setq previous y))
            (cl-incf width dx)
            (cl-incf height dy)))))))

(ert-deftest lispm-desktop-visual-genera-small-root-results ()
  "Reclaim the header space before truncating results in a short window."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-output "1\n2\n3\n4\n5\n6")
          (lispm-desktop-genera--listener-ai-active nil)
          previous)
      (cl-letf (((symbol-function 'frame-char-height) (lambda (&rest _) 16)))
        (cl-loop for height from 240 to 310 do
                 (let* ((svg (lispm-desktop-genera-welcome-svg 640 height))
                        (cursor (cdr lispm-desktop-genera--welcome-cursor-xy)))
                   (should (string-search ">6</text>" svg))
                   (should-not lispm-desktop-genera--welcome-output-truncated-p)
                   (should (<= (+ cursor 20) (- height lispm-desktop-genera--footer-height)))
                   (when previous (should (<= (abs (- cursor previous)) 1)))
                   (setq previous cursor)
                   (when (= height 240)
                     (should-not (string-search "LispM Desktop™" svg))
                     (lispm-desktop-genera-insert-canvas
                      (list 'image :type 'svg :data svg) 640 height
                      lispm-desktop-genera--welcome-cursor-xy t)
                     (should (get-text-property 1 'lispm-desktop-listener-columns)))))))))

(ert-deftest lispm-desktop-visual-genera-reports-clipped-output ()
  "Distinguish clipped and intact output, including a streamed tail."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-output (make-string 100 ?x))
          (lispm-desktop-genera--listener-ai-active nil))
      (lispm-desktop-genera-welcome-svg 640 480)
      (should lispm-desktop-genera--welcome-output-truncated-p)
      (setq lispm-desktop-genera--listener-output (string-join (make-list 13 "line") "\n"))
      (lispm-desktop-genera-welcome-svg 640 480)
      (should lispm-desktop-genera--welcome-output-truncated-p)
      (setq lispm-desktop-genera--listener-ai-active t
            lispm-desktop-genera--listener-output "first\nlast")
      (cl-letf (((symbol-function 'frame-char-height) (lambda (&rest _) 16))
                ((symbol-function 'lispm-system-agent) #'ignore)
                ((symbol-function 'lispm-agent-working-p) (lambda (_) t)))
        (should (string-search ">last</text>" (lispm-desktop-genera-welcome-svg 640 140)))
        (should lispm-desktop-genera--welcome-output-truncated-p)
        (lispm-desktop-genera-welcome-svg 640 240)
        (should-not lispm-desktop-genera--welcome-output-truncated-p)))))

(ert-deftest lispm-desktop-visual-genera-tall-native-prompt ()
  "Extra lines of output never displace the native command or the footer."
  (cl-letf (((symbol-function 'frame-char-height) (lambda (&optional _) 40)))
    (let ((lispm-desktop-genera--listener-output (apply #'concat (make-list 15 "result\n"))))
      (cl-loop for height from 300 to 340 do
               (with-temp-buffer
                 (let* ((svg (lispm-desktop-genera-welcome-svg 640 height))
                        (img (list 'image :type 'svg :data svg)))
                   (lispm-desktop-genera-insert-canvas
                    img 640 height lispm-desktop-genera--welcome-cursor-xy t)
                   (should (get-text-property 1 'lispm-desktop-listener-columns))))))))

(ert-deftest lispm-desktop-visual-genera-documentation ()
  "Give the pane one name and show complete localized action hints."
  (with-temp-buffer
    (dolist (language '(en zh-Hans))
      (let ((lispm-desktop-language language))
        (dolist (width '(480 640 800 1200))
          (let* ((svg (lispm-desktop-genera-welcome-svg width 720))
                 (footer (lispm-desktop-genera--welcome-doc-line-svg width 0 36 "white" "black")))
            (should (= 2 (length (split-string svg "Dynamic Lisp Listener 1"))))
            (should (string-search (lispm-desktop-tr "LispM System Menu") footer))
            (should (string-search (lispm-desktop-tr "Run command") footer))
            (insert "<svg>" footer "</svg>")
            (let ((texts (dom-by-tag (car (xml-parse-region (point-min) (point-max))) 'text)))
              (should (= 2 (length texts)))
              (dolist (line texts)
                (let ((text (car (dom-children line))))
                  (should (<= (+ 20 (* 8 (string-width text))) width)))))
            (erase-buffer)))))))

(ert-deftest lispm-desktop-visual-genera-who-line ()
  "Keep the Select entry and state ahead of date, user and host."
  (dolist (width '(480 640 800 1200))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) width))
              ((symbol-function 'lispm-ui-text-width) (lambda (text &rest _) (* 10 (string-width text))))
              ((symbol-function 'user-login-name) (lambda () "tester"))
              ((symbol-function 'system-name) (lambda () "long-hostname.example.test"))
              ((symbol-function 'lispm-system-agent) #'ignore)
              ((symbol-function 'lispm-agent-working-p) (lambda (_) t)))
      (dolist (busy '(nil t))
        (let* ((lispm-desktop-genera--listener-ai-active busy)
               (line (lispm-desktop-genera-who-line)))
          (should (string-search "[Select]" line))
          (should (string-search (if busy "Agent Run" "User Input") line))
          (should (<= (* 10 (string-width line)) width))
          (when (= width 1200)
            (should (string-search "long-hostname.example.test" line))))))))

(ert-deftest lispm-desktop-visual-genera-floating-window-edges ()
  "Keep the desktop footer below floating windows only on the Listener."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((lispm-desktop-look 'genera)
            (lispm-desktop-buffer-name (buffer-name)))
        (setq-local lispm-desktop-genera--welcome-cursor-xy '(110 . 200))
        (dolist (width '(480 640 800 1200))
          (cl-letf (((symbol-function 'window-pixel-edges) (lambda (&rest _) (list 0 10 width 620)))
                    ((symbol-function 'window-inside-pixel-edges) (lambda (&rest _) (list 0 10 width 600)))
                    ((symbol-function 'window-bottom-divider-width) (lambda (_) 0))
                    ((symbol-function 'display-images-p) (lambda (&rest _) t)))
            (should (<= (nth 3 (lispm-desktop-apps-desktop-edges (selected-frame))) (- 600 37)))
            (let ((lispm-desktop-look 'platinum))
              (should (= (nth 3 (lispm-desktop-apps-desktop-edges (selected-frame))) 620)))))))))

(ert-deftest lispm-desktop-visual-genera-double-rule-dividers ()
  "Draw ink only on the first and last pixels of the existing drag area."
  (let ((lispm-desktop-look 'genera)
        (window-divider-default-right-width 5)
        (window-divider-default-bottom-width 5)
        faces)
    (cl-letf (((symbol-function 'set-face-attribute)
               (lambda (face _frame &rest attrs)
                 (push (cons face (plist-get attrs :foreground)) faces)))
              ((symbol-function 'lispm-desktop-genera-sync-who-line) #'ignore))
      (lispm-desktop-platinum-apply-look-faces '(:content "#FFFFFF" :outline "#000000")))
    (should (= window-divider-default-right-width window-divider-default-bottom-width 5))
    (should (equal (alist-get 'window-divider-first-pixel faces) "#000000"))
    (should (equal (alist-get 'window-divider faces) "#FFFFFF"))
    (should (equal (alist-get 'window-divider-last-pixel faces) "#000000"))))

(ert-deftest lispm-desktop-visual-genera-native-ready-fits ()
  "Fit the localized hint, worked example and prompt in a short Listener."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-transcript nil)
          (lispm-desktop-genera--listener-output "Ready.")
          (lispm-desktop-genera--listener-input "")
          (lispm-desktop-genera--listener-working-text nil))
      (dolist (graphics '(nil t))
        (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) graphics))
                  ((symbol-function 'system-name) (lambda () (concat "LAB-" (make-string 120 ?a))))
                  ((symbol-function 'lispm-desktop-genera-agent-ready-p) #'always))
          (dolist (lang '(en zh-Hans de fr ja))
            (let ((lispm-desktop-language lang))
              (dolist (width '(16 24 36 60 80))
                (let* ((page (lispm-desktop-genera-root-text width 24 (and graphics "λ")))
                       (lines (split-string page "\n")))
                  (should (<= (+ (length lines) (if graphics 2 0)) 24))
                  (should (seq-every-p (lambda (line) (<= (string-width line) width)) lines))
                  (should (string-suffix-p "█" page))
                  (when (>= width 24)
                    (should (string-search "(+ 1 2)" page))
                    (should (string-suffix-p (lispm-desktop-tr "Command: %s" "█") page)))
                  (when (>= width 60)
                    (should (string-search "LAB-" page))
                    (should (string-search "GNU Emacs" page))
                    (should (string-search "Help Commands" page))
                    (should-not (string-search (abbreviate-file-name lispm-desktop-directory) page))
                    (should-not (string-search (lispm-desktop-tr "Control Panels") page))
                    (should-not (string-search "C-c T" page))))))))))))

(ert-deftest lispm-desktop-visual-genera-workstation-help ()
  "Help Commands shows the full version table, path and localized settings."
  (let ((lispm-desktop-language 'zh-Hans)
        (lispm-desktop-genera--listener-output "Ready.")
        (lispm-desktop-genera--listener-ai-active nil))
    (cl-letf (((symbol-function 'lispm-desktop-genera-select-items) #'ignore)
              ((symbol-function 'lispm-desktop-genera-create-items) #'ignore)
              ((symbol-function 'lispm-desktop--special-items) #'ignore)
              ((symbol-function 'lispm-desktop-genera-agent-ready-p) #'ignore)
              ((symbol-function 'lispm-desktop-genera--refresh-listener) #'ignore))
      (funcall (cdr (assoc "Help Commands" (lispm-desktop-genera--command-entries))))
      (dolist (word (list "Show System" "Clear" "LispM Desktop" "GNU Emacs"
                          (lispm-desktop-genera--desktop-version) emacs-version
                          (abbreviate-file-name lispm-desktop-directory)
                          (lispm-desktop-tr "Control Panels") (lispm-desktop-tr "Security")))
        (should (string-search word lispm-desktop-genera--listener-output))))))

(ert-deftest lispm-desktop-visual-genera-native-root-scrollable ()
  "Genera root renders full scrollable text while SVG desktops lock scroll."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((lines (cl-loop for i from 1 to 40 collect (format "Line %02d output" i)))
             (lispm-desktop-look 'genera)
             (lispm-desktop-genera--listener-transcript '(("(+ 1 2)" . "(+ 1 2) => 3")))
             (lispm-desktop-genera--listener-output (string-join lines "\n"))
             (lispm-desktop-genera--listener-input "next")
             (lispm-desktop-genera--listener-working-text nil)
             (page (lispm-desktop-genera-root-text 100 24)))
        (should (string-search "LispM Desktop™" page))
        (should (string-search "LispM Desktop" page))
        (should (string-search "GNU Emacs" page))
        (should-not (string-search "LispM UI" page))
        (should-not (string-search "LispM Browser" page))
        (should-not (string-search "LispM Auth" page))
        (should (string-search "Dynamic Lisp Listener 1" page))
        (should (string-search "(+ 1 2) => 3" page))
        (should (string-search "Line 01 output" page))
        (should (string-search "Line 40 output" page))
        (should (string-search "Command: next█" page))
        (should (get-text-property 0 'lispm-desktop-native-root page))
        (insert page)
        (setq-local lispm-desktop--image nil)
        (let ((mid (save-excursion (goto-char (point-min)) (forward-line 10) (point))))
          ;; Overflowing native root buffer is scrollable.
          (cl-letf (((symbol-function 'window-body-height) (lambda (&rest _) 24)))
            (should (lispm-desktop--scrollable-p (selected-window)))
            (set-window-start (selected-window) mid t)
            (lispm-desktop--scroll-guard (selected-window) mid)
            (should (= (window-start (selected-window)) mid)))
          ;; Non-overflowing native root buffer must not scroll.
          (cl-letf (((symbol-function 'window-body-height) (lambda (&rest _) 200)))
            (should-not (lispm-desktop--scrollable-p (selected-window)))
            (set-window-start (selected-window) mid t)
            (lispm-desktop--scroll-guard (selected-window) mid)
            (should (= (window-start (selected-window)) (point-min))))
          ;; SVG desktop surface never scrolls even if short.
          (setq-local lispm-desktop--image '(image :type svg :data "<svg/>"))
          (set-window-start (selected-window) mid t)
          (lispm-desktop--scroll-guard (selected-window) mid)
          (should (= (window-start (selected-window)) (point-min))))))))

(ert-deftest lispm-desktop-visual-genera-fixed-chrome ()
  "Fixed bottom chrome stacks pane label, doc line, and Who-Line in mode-line."
  (let ((svg (lispm-desktop-genera--bottom-chrome-svg 900 " [Select]   User Input    LispM Desktop")))
    (should (string-search "Dynamic Lisp Listener 1" svg))
    (should (string-search "LispM System Menu" svg))
    (should (string-search "[Select]" svg)))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((lispm-desktop-look 'genera)
            (lispm-desktop-buffer-name (buffer-name))
            (lispm-desktop-genera--listener-output "Ready.")
            (lispm-desktop-genera--listener-transcript nil))
        (insert (lispm-desktop-genera-root-text 80 24))
        (should (= 0 (lispm-desktop-genera--desktop-footer (selected-window))))))))

(ert-deftest lispm-desktop-visual-genera-native-in-place-and-transcript ()
  "In-place prompt updates preserve native root text and clear resets transcript."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((lispm-desktop-look 'genera)
            (lispm-desktop-genera--listener-transcript nil)
            (lispm-desktop-genera--last-command nil)
            (lispm-desktop-genera--listener-output "Ready.")
            (lispm-desktop-genera--listener-input "abc")
            (lispm-desktop-genera--listener-working-text nil))
        (insert (lispm-desktop-genera-root-text (max 24 (window-body-width)) 24))
        (setq lispm-desktop-genera--listener-input "xyz")
        (should (lispm-desktop-genera--update-listener-row (selected-window)))
        (should (string-search "Command: xyz█" (buffer-string)))
        (should-not (string-search "Command: abc█" (buffer-string)))
        (cl-letf (((symbol-function 'lispm-desktop-genera--refresh-listener) #'ignore)
                  ((symbol-function 'lispm-desktop-genera-agent-ready-p) #'ignore)
                  ((symbol-function 'lispm-desktop-genera--command-entries) (lambda () nil)))
          (lispm-desktop-genera-command "(+ 2 3)")
          (lispm-desktop-genera-command "(+ 4 5)")
          (should (equal lispm-desktop-genera--listener-transcript '(("(+ 2 3)" . "(+ 2 3) => 5"))))
          (should (equal lispm-desktop-genera--listener-output "(+ 4 5) => 9"))
          (lispm-desktop-genera-command "clear")
          (should-not lispm-desktop-genera--listener-transcript)
          (should (equal lispm-desktop-genera--listener-output "Ready.")))))))

(provide 'lispm-desktop-visual-genera-test)
;;; lispm-desktop-visual-genera-test.el ends here
