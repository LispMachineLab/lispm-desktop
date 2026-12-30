;; -*- lexical-binding: t; -*-
;;; lispm-desktop-welcome-test.el --- Welcome interaction regressions
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded after lispm-desktop-test.el, which isolates optional applications.

;;; Code:

(require 'ert)
(require 'cl-lib)

(ert-deftest lispm-desktop-welcome-actions-dispatch ()
  "Use full key sequences and dispatch the terminal action on Return."
  (cl-letf (((symbol-function 'lispm-desktop-agent-enabled-p) #'always))
    (let ((actions (lispm-desktop-genera-welcome-actions))
          (lispm-desktop-editor--splash-focused 'terminal)
          (lispm-desktop-genera--listener-input "")
          (lispm-desktop-genera--listener-working-text nil)
          called)
      (should (equal (nth 3 (assq 'project actions)) "C-x p p"))
      (should (equal (nth 3 (assq 'agent actions)) "C-c a l"))
      (should (eq (nth 2 (assq 'terminal actions)) 'lispm-desktop-eat-new))
      (cl-letf (((symbol-function 'lispm-desktop-eat-new)
                 (lambda () (interactive) (setq called t))))
        (call-interactively #'lispm-desktop-editor-splash-ret)
        (should called)))))

(ert-deftest lispm-desktop-welcome-input-fits-split ()
  "Keep input and button hit boxes inside a narrow pane."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-input "(+ 1 2)"))
      (dolist (size '((266 355) (343 355) (440 360) (190 140)))
        (pcase-let* ((`(,w ,h) size)
                     (svg (lispm-desktop-genera-welcome-svg w h t)))
          (should (string-search "(+ 1 2)█" svg))
          (should (assq 'command lispm-desktop-genera--welcome-hits))
          (pcase-dolist (`(,_ ,x ,y ,width ,height) lispm-desktop-genera--welcome-hits)
            (should (<= 0 x (+ x width) w))
            (should (<= 0 y (+ y height) h))))))))

(ert-deftest lispm-desktop-welcome-keeps-command-result-on-resize ()
  "Changing the space for titles and artwork must not hide the result."
  (let ((lispm-desktop-genera--listener-output "Result 42")
        (lispm-desktop-genera--listener-input "(+ 40 2)"))
    (dolist (width '(34 80))
      (dolist (logo '(nil "λ"))
        (cl-loop for height from 9 to 24
                 for page = (lispm-desktop-genera-welcome-text width height nil logo)
                 do (should (string-search "Result 42" page))
                 (should (<= (length (split-string page "\n")) height)))))))

(ert-deftest lispm-desktop-welcome-native-edit ()
  "Keep the native cursor and preedit visible without rebuilding the page."
  (with-temp-buffer
    (lispm-desktop-editor-splash-mode)
    (let ((lispm-desktop-genera--listener-input "")
          (lispm-desktop-genera--listener-working-text nil)
          (layout '(34 16)))
      (lispm-desktop-editor--draw-welcome (selected-window) layout '("") t)
      (cl-letf (((symbol-function 'lispm-desktop-genera-welcome-text)
                 (lambda (&rest _) (ert-fail "Unexpected full redraw"))))
        (setq lispm-desktop-genera--listener-input (make-string 90 ?文)
              lispm-desktop-genera--listener-working-text "ni")
        (lispm-desktop-editor--draw-welcome
         (selected-window) layout (cons lispm-desktop-genera--listener-input "ni") nil)
        (should (eq (char-after) ?█))
        (should (looking-back "文ni" (line-beginning-position)))
        (should (< (current-column) 34))
        (should (text-property-any (point-min) (point-max)
                                   'lispm-desktop-welcome-action 'terminal))))))

(ert-deftest lispm-desktop-welcome-burst ()
  "Queue one redraw for twelve pending keys and flush it on the next edit."
  (let ((lispm-desktop-genera--input-timer nil)
        (lispm-desktop-genera--listener-input "")
        (lispm-desktop-genera--listener-history-index nil)
        (lispm-desktop-genera--listener-working-text nil)
        (lispm-desktop-buffer-name " *test-background*")
        (last-command-event ?x)
        (scheduled 0)
        (draws 0))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (&rest _) (cl-incf scheduled) (timer-create)))
              ((symbol-function 'lispm-desktop-editor--render-splash)
               (lambda (&rest _) (cl-incf draws))))
      (cl-letf (((symbol-function 'input-pending-p) #'always))
        (dotimes (_ 12) (lispm-desktop-genera-listener-self-insert)))
      (should (= scheduled 1))
      (should (zerop draws))
      (should (equal lispm-desktop-genera--listener-input (make-string 12 ?x)))
      (lispm-desktop-genera--refresh-listener)
      (should (= draws 1))
      (should-not lispm-desktop-genera--input-timer))))

(ert-deftest lispm-desktop-welcome-actions-fit-and-click ()
  "Fit actions, show the native prompt and route clicks through the dispatcher."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (lispm-desktop-editor-splash-mode)
      (let ((inhibit-read-only t)
            (lispm-desktop-genera--listener-input "find file 设计说明")
            (lispm-desktop-genera--listener-working-text nil)
            called)
        (dolist (width '(34 80 120))
          (let ((page (lispm-desktop-genera-welcome-text width 22)))
            (should (string-search "find file 设计说明█" page))
            (should (<= (length (split-string page "\n")) 22))
            (dolist (line (split-string page "\n"))
              (should (<= (string-width line) width)))))
        (insert (lispm-desktop-genera-welcome-text 34 22))
        (let* ((target (text-property-any 1 (point-max) 'lispm-desktop-welcome-action 'terminal))
               (event (list 'mouse-1 (list (selected-window) target '(0 . 0) 0))))
          (should target)
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_delay _repeat command arg) (setq called (list command arg))))
                    ((symbol-function 'lispm-desktop-editor--render-splash) #'ignore))
            (lispm-desktop-editor-splash-click event)
            (should (equal called '(lispm-desktop-genera-run-action terminal)))))))))

(ert-deftest lispm-desktop-welcome-root-reuses-canvas ()
  "Update native input in place until the background output changes."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((image '(image :type svg :data "<svg/>" :ascent 100))
            (lispm-desktop-genera--listener-input "Hello")
            (lispm-desktop-genera--listener-output "Ready.")
            (lispm-desktop-genera--listener-working-text nil))
        (goto-char (lispm-desktop-genera-insert-canvas image 800 600 '(120 . 250) t))
        (should (looking-back "Hello" (line-beginning-position)))
        (should (= (plist-get (cdr image) :ascent) 100))
        (let ((top (get-text-property 1 'display)))
          (setq lispm-desktop-genera--listener-input "设计说明")
          (should (lispm-desktop-genera--update-listener-row (selected-window)))
          (should (eq (char-after) ?█))
          (should (looking-back "设计说明" (line-beginning-position)))
          (should (eq top (get-text-property 1 'display)))
          (should-not (string-search "Hello" (buffer-string)))
          (setq lispm-desktop-genera--listener-output "New reply")
          (should-not (lispm-desktop-genera--update-listener-row (selected-window))))))))

(provide 'lispm-desktop-welcome-test)
;;; lispm-desktop-welcome-test.el ends here
