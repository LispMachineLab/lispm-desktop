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

(ert-deftest lispm-desktop-welcome-return-hints ()
  "Describe the actual Return action without probing installed programs."
  (with-temp-buffer
    (lispm-desktop-editor-splash-mode)
    (let ((lispm-desktop-genera--listener-input "  ")
          (lispm-desktop-genera--listener-working-text nil)
          (lispm-desktop-genera--listener-ai-active nil)
          completed)
      (cl-letf (((symbol-function 'lispm-desktop-genera-listener-complete)
                 (lambda () (setq completed t))))
        (should (equal (funcall lispm-desktop-platinum-info) "RET  Show commands"))
        (call-interactively (key-binding (kbd "RET")))
        (should completed))
      (setq lispm-desktop-genera--listener-ai-active t)
      (should (equal (funcall lispm-desktop-platinum-info) "RET  Refresh"))
      (setq lispm-desktop-genera--listener-working-text "ni")
      (should (equal (funcall lispm-desktop-platinum-info) "RET  Run command"))
      (setq lispm-desktop-genera--listener-working-text nil
            lispm-desktop-editor--splash-focused 'file)
      (lispm-desktop-editor--draw-welcome (selected-window) '(60 20) '("") t)
      (cl-letf (((symbol-function 'lispm-desktop-genera-welcome-actions)
                 (lambda () (ert-fail "Redisplay must use the rendered label"))))
        (should (string-search "New File" (funcall lispm-desktop-platinum-info)))))))

(ert-deftest lispm-desktop-welcome-press-during-output ()
  "Do not redraw or activate an old button position after a streaming reply."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (lispm-desktop-editor-splash-mode)
      (let ((lispm-desktop-editor-splash-buffer-name (buffer-name))
            (lispm-desktop-genera--listener-input "")
            (lispm-desktop-genera--listener-working-text nil)
            (lispm-desktop-genera--listener-output "ABC")
            (lispm-desktop-genera--listener-ai-active t)
            (lispm-ui-current-palette (lispm-ui-look-palette))
            called)
        (cl-letf (((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'image-type-available-p) #'always)
                  ((symbol-function 'frame-char-width) (lambda (&rest _) 7))
                  ((symbol-function 'frame-char-height) (lambda (&rest _) 16))
                  ((symbol-function 'lispm-desktop-genera--welcome-logo) #'ignore)
                  ((symbol-function 'lispm-ui-look-sized-image)
                   (lambda (key _) (list 'image :type 'svg :data (cadr key))))
                  ((symbol-function 'lispm-desktop-editor--choose-action)
                   (lambda (key) (setq called key))))
          (lispm-desktop-editor--render-splash)
          (let* ((pt (text-property-any 1 (point-max) 'lispm-desktop-welcome-action 'project))
                 (pos (list (selected-window) pt '(100 . 80) 1))
                 (last-input-event (list 'down-mouse-1 pos))
                 (press (keymap-lookup (get-text-property pt 'keymap) "<down-mouse-1>")))
            (cl-letf (((symbol-function 'lispm-ui-modal-read)
                       (lambda ()
                         (setq lispm-desktop-genera--listener-output "ABCDE")
                         (lispm-desktop-editor--render-splash)
                         (list 'mouse-1 pos))))
              (funcall press last-input-event)
              (should-not called)
              (should (eq (get-text-property pt 'lispm-desktop-welcome-action) 'file))
              (should (equal (plist-get (cdr (get-text-property pt 'display)) :data)
                             (get-text-property pt 'lispm-ui-label)))
              (funcall press last-input-event)
              (should (eq called 'file)))))))))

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

(ert-deftest lispm-desktop-welcome-click-flushes-command ()
  "Show the shared command immediately on clicking the background desktop."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let ((lispm-desktop-buffer-name (buffer-name))
            (lispm-desktop-look 'genera)
            (lispm-ui-look 'genera)
            (lispm-desktop-apps--frontmost 'editor)
            (lispm-desktop--last-click nil)
            (lispm-desktop-finder--had-focus nil)
            (lispm-desktop-genera--listener-input "(+ 2 3)")
            (lispm-desktop-genera--listener-working-text nil)
            (lispm-desktop-genera--input-timer nil)
            (lispm-desktop-genera--mirror-timer nil)
            (desktop (split-window-right)))
        (lispm-desktop-mode)
        (set-window-buffer desktop (current-buffer))
        (let ((inhibit-read-only t))
          (lispm-desktop-genera-insert-canvas
           '(image :type svg :data "<svg/>") 800 600 '(120 . 250) t))
        (cl-letf (((symbol-function 'lispm-desktop-editor--render-splash) #'ignore)
                  ((symbol-function 'lispm-desktop-platinum-redraw-menu-bar) #'ignore)
                  ((symbol-function 'run-at-time) (lambda (&rest _) (timer-create))))
          (setq lispm-desktop-genera--listener-input "(+ 5 7)")
          (lispm-desktop-genera--refresh-listener)
          (should lispm-desktop-genera--mirror-timer)
          (lispm-desktop-mouse-select (list 'down-mouse-1 (list desktop 1 '(12 . 5) 0)))
          (should (string-search "(+ 5 7)" (buffer-string)))
          (should-not lispm-desktop-genera--mirror-timer))))))

(ert-deftest lispm-desktop-welcome-bounded-output ()
  "Wrap a bounded prefix of a result or the tail of a streaming reply."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-output
           (concat "BEGIN" (make-string 8192 ?x) "终"))
          (lispm-desktop-genera--listener-ai-active nil)
          (truncate (symbol-function 'truncate-string-to-width))
          (largest 0))
      (cl-letf (((symbol-function 'truncate-string-to-width)
                 (lambda (text &rest args)
                   (setq largest (max largest (length text)))
                   (apply truncate text args)))
                ((symbol-function 'lispm-system-agent) #'ignore)
                ((symbol-function 'lispm-agent-working-p) (lambda (_) t)))
        (let ((head (lispm-desktop-genera--welcome-output 24 3)))
          (should (= 3 (length head)))
          (should (string-prefix-p "BEGIN" (car head)))
          (should (string-suffix-p "…" (car (last head)))))
        (setq lispm-desktop-genera--listener-ai-active t)
        (dolist (width '(10 24))
          (let ((line (car (lispm-desktop-genera--welcome-output width 1))))
            (should (<= (string-width line) width))
            (should (string-suffix-p "终" line))))
        (let ((svg (lispm-desktop-genera-welcome-svg 640 400)))
          (should (string-search "终</text>" svg)))
        (let ((svg (lispm-desktop-genera-welcome-svg 640 140)))
          (should (string-search "终</text>" svg)))
        ;; The largest SVG viewport fits twelve lines of at most 78 columns.
        (should (< largest (* 3 12 78)))
        (setq lispm-desktop-genera--listener-output "ok")
        (should-not (lispm-desktop-genera--welcome-output 10 -2))))))

(ert-deftest lispm-desktop-welcome-streaming-tail-fills-line ()
  "Fill the last row with whole characters up to its display width."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-ai-active t)
          (lispm-desktop-genera--listener-output nil))
      (cl-letf (((symbol-function 'lispm-system-agent) #'ignore)
                ((symbol-function 'lispm-agent-working-p) (lambda (_) t)))
        (dolist (reply (list (concat (make-string 308 ?中) "终")
                             (concat (make-string 617 ?x) "END")))
          (setq lispm-desktop-genera--listener-output (concat "λ test\n⏺ " reply))
          (let ((cols (char-width (aref reply 0))))
            (should (equal (lispm-desktop-genera--welcome-output 62 1)
                           (list (substring reply (- (/ 62 cols))))))
            (should (string-search (concat ">" (substring reply (- (/ 78 cols))) "</text>")
                                   (lispm-desktop-genera-welcome-svg 640 140)))))
        (setq lispm-desktop-genera--listener-output "earlier line\nshort")
        (should (equal (lispm-desktop-genera--welcome-output 62 1) '("short")))))))

(ert-deftest lispm-desktop-welcome-streaming-tail-fills-multiple-lines ()
  "A sliced long word should fill each row, even on an odd-width split."
  (let ((lispm-desktop-genera--listener-ai-active t)
        (lispm-desktop-genera--listener-output (concat (make-string 600 ?x) "END")))
    (should (equal (lispm-desktop-genera--welcome-output 62 2)
                   (list (make-string 62 ?x) (concat (make-string 59 ?x) "END"))))
    (setq lispm-desktop-genera--listener-output (concat (make-string 600 ?中) "终"))
    (should (equal (lispm-desktop-genera--welcome-output 61 2)
                   (list (make-string 30 ?中) (concat (make-string 29 ?中) "终"))))))

(ert-deftest lispm-desktop-welcome-streaming-keeps-final-marks ()
  "Keep the final combining marks in both short and full-width previews."
  (with-temp-buffer
    (let ((lispm-desktop-genera--listener-ai-active t)
          (lispm-desktop-genera--listener-output nil))
      (cl-letf (((symbol-function 'lispm-system-agent) #'ignore)
                ((symbol-function 'lispm-agent-working-p) (lambda (_) t)))
        (dolist (prefix (list "" (make-string 8192 ?x)))
          (setq lispm-desktop-genera--listener-output
                (concat "λ test\n⏺ " prefix "Cafe\u0301"))
          (should (string-search "Cafe\u0301" (lispm-desktop-genera-welcome-text 66 18)))
          (should (string-search "Cafe\u0301</text>"
                                 (lispm-desktop-genera-welcome-svg 640 140))))
        ;; The first of two SVG rows ends just after the accented letter.
        (setq lispm-desktop-genera--listener-output (concat (make-string 77 ?x) "e\u0301ok"))
        (should (string-search "xe\u0301</text>"
                               (lispm-desktop-genera-welcome-svg 640 640)))))))

(ert-deftest lispm-desktop-welcome-streaming-keeps-marks-on-their-row ()
  "Keep marks with their base at an internal wrap or a clipped left edge."
  (let* ((lispm-desktop-genera--listener-ai-active t)
         (pair "ab\u0301")
         (lispm-desktop-genera--listener-output (concat pair pair)))
    (should (equal (lispm-desktop-genera--welcome-output 2 2) (list pair pair)))
    (setq lispm-desktop-genera--listener-output (concat (make-string 500 ?x) pair pair pair))
    (should (equal (lispm-desktop-genera--welcome-output 2 2) (list pair pair)))
    (should (equal (lispm-desktop-genera--welcome-output 2 1) (list pair)))
    (setq lispm-desktop-genera--listener-output "中\u0301")
    (should (equal (lispm-desktop-genera--welcome-output 1 1) '("…")))
    (should (equal (lispm-desktop-genera--welcome-output 1 2) '("…")))))

(ert-deftest lispm-desktop-welcome-multiline-wraps-past-slice ()
  "A newline after the visible prefix still makes the SVG result multiline."
  (with-temp-buffer
    (let* ((prefix (concat (make-string 90 ?x) "SECOND" (make-string 3000 ?x)))
           (lispm-desktop-genera--listener-ai-active nil)
           (lispm-desktop-genera--listener-output prefix))
      (should-not (string-search "SECOND" (lispm-desktop-genera-welcome-svg 640 640)))
      (setq lispm-desktop-genera--listener-output (concat prefix "\nEND"))
      (let ((svg (lispm-desktop-genera-welcome-svg 640 640)))
        (should (string-search "SECOND" svg))
        (should (string-search "x…</text>" svg))))))

(ert-deftest lispm-desktop-welcome-large-font-keeps-result ()
  "Reserve a tall native prompt below the last SVG result and above the footer."
  (with-temp-buffer
    (cl-letf (((symbol-function 'frame-char-height) (lambda (&optional _) 40)))
      (let* ((lispm-desktop-genera--listener-output "Result 42")
             (svg (lispm-desktop-genera-welcome-svg 1024 700))
             (image (list 'image :type 'svg :data svg)))
        (should (string-match "y=\"\\([0-9]+\\)\"[^>]+>Result 42</text>" svg))
        (let ((baseline (string-to-number (match-string 1 svg))))
          (lispm-desktop-genera-insert-canvas
           image 1024 700 lispm-desktop-genera--welcome-cursor-xy t)
          (should (get-text-property 1 'lispm-desktop-listener-columns))
          (should (>= (nth 4 (car (get-text-property 1 'display))) (+ baseline 4))))
        (erase-buffer)
        (lispm-desktop-genera-insert-canvas image 640 200 '(120 . 130) t)
        (should (get-text-property 4 'lispm-desktop-cursor-anchor))))))

(provide 'lispm-desktop-welcome-test)
;;; lispm-desktop-welcome-test.el ends here
