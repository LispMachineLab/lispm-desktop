;;; lispm-desktop-visual-scenarios.el --- Desktop release scenarios  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Load the real surface and editor independently of desktop startup.
;; A fixture may mount a view.  Subsequent actions use its normal keymaps.

;;; Code:

(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-visual)
(require 'lispm-desktop-editor)
(require 'lispm-desktop-genera)

(defvar lispm-desktop-finder--had-focus)

(defun lispm-desktop-visual--icon (id)
  "Locate the painted desktop icon ID in logical frame pixels."
  (let ((hit (assq id lispm-desktop--hits)))
    (should hit)
    (pcase-let ((`(,_ ,left ,top ,right ,bottom) hit)
                (`(,x ,y . ,_) (window-inside-pixel-edges)))
      (should (<= 0 left right (window-body-width nil t)))
      (should (<= 0 top bottom (window-body-height nil t)))
      (list (+ x left) (+ y top) (- right left) (- bottom top)))))

(defun lispm-desktop-visual--check-selection (idle selected icon)
  "Check the look's ICON and label treatment from IDLE to SELECTED."
  (pcase-let* ((`(,x ,y ,width ,height) icon)
               (size lispm-desktop-icon-size)
               (image (list x y width size))
               (label (list x (+ y size 4) width (- height size 4))))
    ;; Win3 and glow select by caption alone.  Platinum darkens the
    ;; image and OS/2 puts a highlight behind it.
    (if (or (eq lispm-desktop-look 'win3) (eq (lispm-ui-look-family) 'glow))
        (lispm-desktop-visual-compare idle selected :region image)
      (lispm-desktop-visual-compare idle selected :region image :min 32 :max nil))
    (lispm-desktop-visual-compare idle selected :region label :min 32 :max nil)))

(defun lispm-desktop-visual--click-icon (id idle peer)
  "Click ID and check its selection and unchanged PEER relative to IDLE."
  (pcase-let* ((icon (lispm-desktop-visual--icon id))
               (`(,x ,y ,width ,_) icon))
    (lispm-desktop-automation-click (+ x (/ width 2)) (+ y (/ lispm-desktop-icon-size 2)))
    (should (eq id lispm-desktop--selected))
    (let ((selected (lispm-desktop-visual-capture (symbol-name id))))
      (lispm-desktop-visual--check-selection idle selected icon)
      (lispm-desktop-visual-compare idle selected :region (lispm-desktop-visual--icon peer))
      (lispm-desktop-visual-cover 'desktop-icon id)
      selected)))

(defun lispm-desktop-visual--icon-selection ()
  "Select every visible desktop entry by mouse and cycle in both directions."
  (switch-to-buffer (lispm-desktop-buffer))
  (let ((lispm-desktop--last-click nil)
        (lispm-desktop-finder--had-focus nil)
        (lispm-desktop-apps--frontmost 'desktop))
    (lispm-desktop--render (selected-window))
    (lispm-desktop-visual-wait "Desktop wallpaper" (lambda () (not lispm-desktop--scaling)))
    (should-not lispm-desktop--selected)
    (let* ((ids (mapcar #'car (lispm-desktop--items)))
           (idle (lispm-desktop-visual-capture "desktop")))
      (lispm-desktop-visual-expect-coverage 'desktop-icon ids)
      (should (equal (seq-take ids 2) '(home editor)))
      (should-not (seq-difference '(applications store control-panels trash) ids))
      (should (length= lispm-desktop--hits (length ids)))
      (let ((peer 'editor)
            shots)
        (dolist (id ids)
          (push (cons id (lispm-desktop-visual--click-icon id idle peer)) shots)
          (setq peer id))
        ;; From the last item, wrap to Home and continue to Editor.
        (dolist (id ids)
          (lispm-desktop-automation-key "<down>")
          (should (eq id lispm-desktop--selected))
          (when (eq id 'editor)
            (lispm-desktop-visual-compare
             (alist-get id shots) (lispm-desktop-visual-capture "keyboard"))))
        (lispm-desktop-automation-key "<down>")
        (should (eq 'home lispm-desktop--selected))
        (dolist (id (reverse ids))
          (lispm-desktop-automation-key "<up>")
          (should (eq id lispm-desktop--selected)))
        (lispm-desktop-visual-compare
         (alist-get 'home shots) (lispm-desktop-visual-capture "reverse")))
      (lispm-desktop-visual-step "restored" :key "<escape>" :same idle)
      (should-not lispm-desktop--selected))))

(defun lispm-desktop-visual--with-listener (surface scenario)
  "Run SCENARIO with a clean Listener on SURFACE and its localized prompt."
  (let ((lispm-desktop-genera--listener-input "")
        (lispm-desktop-genera--listener-working-text nil)
        (lispm-desktop-genera--listener-output "Ready.")
        (lispm-desktop-genera--listener-history nil)
        (lispm-desktop-genera--listener-history-index nil)
        (lispm-desktop-genera--listener-transcript nil)
        (lispm-desktop-genera--last-command nil)
        (lispm-desktop-genera--listener-ai-active nil)
        (prompt (lispm-desktop-tr "Command: %s" "")))
    (cl-ecase surface
      (desktop
       (switch-to-buffer (lispm-desktop-buffer))
       ;; GTK learns the height of the SVG header and Who-Line on its
       ;; first redisplay.  Lay out the prompt using the final body size.
       (redisplay t)
       (lispm-desktop--render (selected-window)))
      (editor
       (switch-to-buffer (lispm-desktop-editor-splash-buffer))
       (setq-local mode-line-format nil
                   lispm-desktop-editor--splash-focused nil)
       (lispm-desktop-editor--render-splash (selected-window) t)))
    (lispm-desktop-visual-wait-for-text (concat prompt "█"))
    (funcall scenario prompt)))

(defun lispm-desktop-visual--root-listener (prompt)
  "Edit, clear and abort text at the native Genera desktop PROMPT."
  (lispm-desktop-visual-expect-coverage 'root-listener '(type backspace clear abort recover))
  (should-not lispm-desktop--hits)
  (should (get-text-property (point-min) 'lispm-desktop-native-root))
  (let* ((idle (lispm-desktop-visual-capture "desktop"))
         (typed (lispm-desktop-visual-step "typed" :type "Lisp" :see "Lisp█"))
         (glyph (lispm-desktop-visual-wait-for-text "isp█")))
    (lispm-desktop-visual-compare
     idle typed :region (lispm-desktop-visual-glyph-region glyph) :min 4 :max nil)
    (lispm-desktop-visual-cover 'root-listener 'type)
    (lispm-desktop-visual-step "append" :type "M" :see "LispM█" :changed typed)
    (lispm-desktop-visual-step "deleted" :key "DEL" :see "Lisp█" :same typed)
    (should (equal lispm-desktop-genera--listener-input "Lisp"))
    (lispm-desktop-visual-cover 'root-listener 'backspace)
    (lispm-desktop-visual-step "cleared" :key "C-k" :see (concat prompt "█") :same idle)
    (should (equal lispm-desktop-genera--listener-input ""))
    (lispm-desktop-visual-cover 'root-listener 'clear)
    (lispm-desktop-visual-step "retyped" :type "Lisp" :see "Lisp█" :same typed)
    (lispm-desktop-visual-step "aborted" :key "<escape>" :see "Aborted." :changed idle)
    (should (equal lispm-desktop-genera--listener-input ""))
    (lispm-desktop-visual-cover 'root-listener 'abort)
    (lispm-desktop-visual-step "restored" :key "<escape>" :see (concat prompt "█") :same idle)
    (should (equal lispm-desktop-genera--listener-output "Ready."))
    (lispm-desktop-visual-cover 'root-listener 'recover)))

(ert-deftest lispm-desktop-visual-desktop ()
  "Exercise the desktop's icons or its native Genera Listener."
  :tags '(lispm-visual)
  (if (lispm-desktop-icon-side)
      (lispm-desktop-visual--icon-selection)
    (should (eq lispm-desktop-look 'genera))
    ;; Keep the real herald and Who-Line, with a stable host, login and clock.
    (let ((clock (symbol-function 'format-time-string)))
      (cl-letf (((symbol-function 'system-name) (lambda () "LISPM-HOST"))
                ((symbol-function 'user-login-name) (lambda (&optional _uid) "tester"))
                ((symbol-function 'format-time-string)
                 (lambda (format &optional time zone)
                   (if (equal format "%a %e %b %H:%M:%S") "Thu  1 Jan 00:00:00"
                     (funcall clock format time zone)))))
        (lispm-desktop-visual--with-listener 'desktop #'lispm-desktop-visual--root-listener)))))

(ert-deftest lispm-desktop-visual-genera-welcome ()
  "Capture the full native Genera workstation welcome screen and Who-Line."
  :tags '(lispm-visual)
  (lispm-desktop-genera--desktop-version)
  (let ((custom-theme-load-path
         (cons (expand-file-name "themes" lispm-desktop-directory)
               custom-theme-load-path))
        (saved-themes custom-enabled-themes)
        (saved-look lispm-desktop-look)
        (saved-ui-look lispm-ui-look)
        (saved-theme lispm-desktop-theme)
        (clock (symbol-function 'format-time-string)))
    (unwind-protect
        (progn
          (lispm-desktop-set-look 'genera)
          (let ((lispm-desktop-directory "/opt/lispm-desktop/"))
            (cl-letf (((symbol-function 'system-name) (lambda () "LISPM-HOST"))
                      ((symbol-function 'user-login-name) (lambda (&optional _uid) "tester"))
                      ((symbol-function 'format-time-string)
                       (lambda (format &optional time zone)
                         (if (equal format "%a %e %b %H:%M:%S") "Thu  1 Jan 00:00:00"
                           (funcall clock format time zone)))))
              (lispm-desktop-visual--with-listener
               'desktop
               (lambda (prompt)
                 (lispm-desktop-visual-wait-for-text "This machine is LISPM-HOST")
                 (lispm-desktop-visual-wait-for-text "Dynamic Lisp Listener 1")
                 (lispm-desktop-visual-wait-for-text (concat prompt "█"))
                 (lispm-desktop-visual-capture "ready"))))))
      (lispm-desktop-set-look saved-look)
      (dolist (theme custom-enabled-themes)
        (unless (memq theme saved-themes)
          (disable-theme theme)))
      (setq lispm-desktop-theme saved-theme)
      (lispm-ui-look-apply saved-ui-look))))

(defun lispm-desktop-visual--focus-action (action ready previous)
  "Focus ACTION and check its pixels and those of PREVIOUS against READY."
  (pcase-let* ((`(,id ,label . ,_) action)
               (button (lispm-desktop-visual-wait-for-text label))
               (region (lispm-desktop-visual-glyph-region button)))
    (should (posn-image button))
    (should (eq id (get-text-property (posn-point button) 'lispm-desktop-welcome-action)))
    (let ((focused (lispm-desktop-visual-step
                    (symbol-name id) :key "TAB" :changed ready :region region :min 8)))
      (should (eq id lispm-desktop-editor--splash-focused))
      (when previous (lispm-desktop-visual-compare ready focused :region previous))
      (lispm-desktop-visual-cover 'welcome-action id)
      region)))

(ert-deftest lispm-desktop-visual-welcome-focus ()
  "Visit each available welcome action without activating its command."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-listener
   'editor
   (lambda (prompt)
     (let* ((actions (lispm-desktop-genera-welcome-actions))
            (ids (mapcar #'car actions))
            (ready (lispm-desktop-visual-capture "ready"))
            previous)
       (lispm-desktop-visual-expect-coverage 'welcome-action ids)
       (should (eq (car ids) 'file))
       (should-not (seq-difference '(project terminal guide) ids))
       (dolist (action actions)
         (setq previous (lispm-desktop-visual--focus-action action ready previous))
         (should-not (lispm-desktop-automation-text-positions (concat prompt "█"))))
       (lispm-desktop-automation-key "TAB")
       (should (eq 'file lispm-desktop-editor--splash-focused))
       (dolist (id (reverse ids))
         (lispm-desktop-automation-key "<backtab>")
         (should (eq id lispm-desktop-editor--splash-focused)))
       (lispm-desktop-visual-step "prompt" :click prompt :see (concat prompt "█") :same ready)
       (should-not lispm-desktop-editor--splash-focused)))))

(defun lispm-desktop-visual--edit-expression ()
  "Type and correct a local expression and verify the painted input."
  (let ((ready (lispm-desktop-visual-capture "ready")))
    (lispm-desktop-automation-type "(+ 40 3")
    (lispm-desktop-visual-wait-for-text "(+ 40 3█")
    (lispm-desktop-automation-key "DEL")
    (lispm-desktop-visual-wait-for-text "(+ 40 █")
    (let ((typed (lispm-desktop-visual-step "typed" :type "2)" :see "(+ 40 2)█"))
          (digit (lispm-desktop-visual-wait-for-text "40 2)")))
      (should (equal lispm-desktop-genera--listener-input "(+ 40 2)"))
      (lispm-desktop-visual-compare
       ready typed :region (lispm-desktop-visual-glyph-region digit) :min 4 :max nil))
    (lispm-desktop-visual-cover 'listener 'edit)))

(defun lispm-desktop-visual--evaluate-expression ()
  "Evaluate twice with only one digit changed and return the final capture."
  ;; Hold the layout and prompt constant.  Clearing the prompt alone
  ;; must never count as painting the answer.
  (let* ((result (lispm-desktop-visual-step "result" :key "RET" :see "(+ 40 2) => 42"))
         (digit (lispm-desktop-visual-wait-for-text "42"))
         (area (lispm-desktop-visual-glyph-region digit)))
    (should (equal lispm-desktop-genera--listener-input ""))
    (should-not lispm-desktop-genera--listener-ai-active)
    (lispm-desktop-automation-type "(+ 50 2)")
    (let ((answer (lispm-desktop-visual-step
                   "recomputed" :key "RET" :see "(+ 50 2) => 52"
                   :changed result :region area :min 4)))
      (should (equal area (lispm-desktop-visual-glyph-region
                           (lispm-desktop-visual-wait-for-text "52"))))
      (lispm-desktop-visual-cover 'listener 'evaluate)
      answer)))

(ert-deftest lispm-desktop-visual-listener ()
  "Check input correction, local evaluation and bidirectional history."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage 'listener '(edit evaluate history))
  (lispm-desktop-visual--with-listener
   'editor
   (lambda (prompt)
     (lispm-desktop-visual--edit-expression)
     (let ((answer (lispm-desktop-visual--evaluate-expression)))
       (lispm-desktop-automation-key "M-p")
       (lispm-desktop-visual-wait-for-text "(+ 50 2)█")
       (let ((past (lispm-desktop-visual-step "history" :key "M-p" :see "(+ 40 2)█"))
             (digit (lispm-desktop-visual-wait-for-text "40 2)█")))
         (lispm-desktop-visual-compare
          answer past :region (lispm-desktop-visual-glyph-region digit) :min 4 :max nil))
       (lispm-desktop-automation-key "M-n")
       (lispm-desktop-visual-wait-for-text "(+ 50 2)█")
       (lispm-desktop-visual-step "restored" :key "M-n" :see (concat prompt "█") :same answer)
       (lispm-desktop-visual-cover 'listener 'history)))))

(provide 'lispm-desktop-visual-scenarios)
;;; lispm-desktop-visual-scenarios.el ends here
