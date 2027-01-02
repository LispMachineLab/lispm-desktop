;;; lispm-desktop-interaction-scenarios.el --- Drive the running LispM.app  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; The application has already run early-init.el, init.el and window setup.
;; Find live windows and hit targets.  All navigation goes through input.

;;; Code:

(require 'ert)
(require 'lispm-desktop-interaction)
(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-editor)
(require 'lispm-desktop-sidebar)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-frame)
(require 'lispm-kernel)

(defvar lispm-desktop-agent-list-buffer-name)
(defvar lispm-desktop-shell-list-buffer-name)
(defvar lispm-desktop-shell-empty-buffer-name)
(declare-function lispm-kernel-desktop-peek-runtime "lispm-kernel-desktop" ())
(declare-function lispm-desktop-kernel--schedule "lispm-desktop-kernel" (runtime))

(defun lispm-desktop-interaction--require-strip (phase)
  "Fail if the desktop lost its Control Strip during PHASE."
  (unless (lispm-desktop-interaction--control-strip-visible-p)
    (signal 'lispm-desktop-interaction-error
            (list "Control Strip missing, hidden or unrendered" phase))))

(defun lispm-desktop-interaction--kernel ()
  "Require the shared kernel, managed by the live Desktop frame clock."
  (let ((runtime (lispm-kernel-desktop-peek-runtime)))
    (unless (and (bound-and-true-p lispm-kernel-sessions-mode)
                 (bound-and-true-p lispm-kernel-exec-mode)
                 (eq lispm-kernel-scheduler #'lispm-desktop-kernel--schedule)
                 runtime (lispm-kernel-live-p runtime)
                 (not lispm-desktop-frame-last-error)
                 (not (lispm-kernel-runtime-last-error runtime)))
      (signal 'lispm-desktop-interaction-error
              (list "Inactive or unhealthy Desktop kernel" lispm-desktop-frame-last-error
                    (and runtime (lispm-kernel-runtime-last-error runtime)))))
    runtime))

(defun lispm-desktop-interaction--start ()
  "Verify application identity, initial desktop and kernel handshake."
  (should (eq window-system 'ns))
  (should (lispm-desktop-interaction--native-jit-p))
  (should (file-equal-p invocation-directory
                        (expand-file-name "Contents/MacOS" (getenv "LISPM_CHECK_APP"))))
  (should (file-equal-p user-emacs-directory (getenv "LISPM_STATE_DIR")))
  (should-not init-file-had-error)
  (should (featurep 'lispm-desktop))
  (should lispm-desktop--set-up)
  (should (featurep 'lispm-agent))
  (should (eq (lispm-desktop-apps-frontmost) 'desktop))
  (should (eq (window-buffer) (get-buffer lispm-desktop-buffer-name)))
  (should (memq #'lispm-desktop-workspace-track-frame
                (default-value 'window-buffer-change-functions)))
  (should (memq #'lispm-desktop-editor--keep-chrome (default-value 'post-command-hook)))
  (let ((runtime (lispm-desktop-interaction--kernel)))
    (should (file-equal-p (lispm-kernel-runtime-program runtime)
                          (getenv "LISPM_KERNEL_PROGRAM")))
    (lispm-desktop-interaction-wait
     "Kernel handshake" (lambda () (lispm-kernel-runtime-hello runtime)) 10)
    runtime))

(defun lispm-desktop-interaction--click (position)
  "Dispatch a primary press and release at POSITION through its live keymap."
  (lispm-desktop-display--teach-mouse-events)
  (lispm-desktop-automation--play
   (window-frame (posn-window position))
   (vector (list 'down-mouse-1 position) (list 'mouse-1 position))))

(defun lispm-desktop-interaction--open-editor (_index)
  "Select the live Emacs desktop icon and press Return."
  (pcase-let* ((frame (lispm-desktop-automation--input-frame 'desktop))
               (window (frame-selected-window frame))
               (buffer (window-buffer window))
               (hits (buffer-local-value 'lispm-desktop--hits buffer))
               (`(,_ ,left ,top ,right ,_) (should (assq 'editor hits)))
               (`(,x ,y . ,_) (window-inside-pixel-edges window))
               (position (posn-at-x-y (+ x (/ (+ left right) 2))
                                      (+ y top (/ lispm-desktop-icon-size 2)) frame)))
    (unless (and position (eq (posn-window position) window) (not (posn-area position))
                 (eq (lispm-desktop--item-at (list 'down-mouse-1 position)) 'editor))
      (signal 'lispm-desktop-interaction-error '("Missing editor icon")))
    ;; The desktop drag tracker polls even on release.  Both its anchor
    ;; and its sample are in window body pixels.  Tabs use the events alone.
    (cl-letf (((symbol-function 'lispm-desktop--pointer)
               (lambda (target) (and (eq target window) (posn-x-y position)))))
      (lispm-desktop-interaction--click position))
    (unless (eq (buffer-local-value 'lispm-desktop--selected buffer) 'editor)
      (signal 'lispm-desktop-interaction-error '("Missed editor icon"))))
  (lispm-desktop-automation-key "RET" :window 'desktop))

(defun lispm-desktop-interaction--sidebar-p (view)
  "Check the displayed sidebar and main pane for VIEW."
  (lispm-desktop-interaction--require-strip view)
  (let* ((frame (lispm-desktop-editor-frame))
         (shells (eq view 'shells))
         (side (if shells lispm-desktop-shell-list-buffer-name
                 lispm-desktop-agent-list-buffer-name))
         (main (if shells lispm-desktop-shell-empty-buffer-name
                 lispm-desktop-editor-splash-buffer-name)))
    (and (eq (lispm-desktop-apps-frontmost) 'editor)
         (eq (frame-visible-p frame) t)
         (eq (lispm-desktop-sidebar-current-view) view)
         (get-buffer-window side frame)
         (get-buffer-window main frame)
         (get-buffer-window lispm-desktop-editor-strip-buffer-name frame))))

(defun lispm-desktop-interaction--click-tab (view)
  "Click VIEW at its current position on the visible editor strip."
  (let* ((frame (lispm-desktop-editor-frame))
         (strip (get-buffer-window lispm-desktop-editor-strip-buffer-name frame))
         (position (with-current-buffer (window-buffer strip)
                     (when-let* ((point (text-property-any
                                         (point-min) (point-max)
                                         'lispm-desktop-editor-view view)))
                       (posn-at-point point strip)))))
    (unless (and position (eq view (lispm-desktop-editor--tab-at position)))
      (signal 'lispm-desktop-interaction-error (list "Missing tab" view)))
    (lispm-desktop-interaction--click position)))

(defun lispm-desktop-interaction--tabs ()
  "Alternate the Shells and Agents tabs with the live session list enabled."
  (let ((view (lambda (i) (if (cl-evenp i) 'shells 'agents))))
    (lispm-desktop-interaction-check
     "sidebar-click" :samples 40 :p95-ms 150 :max-ms 500
     :action (lambda (i) (lispm-desktop-interaction--click-tab (funcall view i)))
     :ready (lambda (i) (lispm-desktop-interaction--sidebar-p (funcall view i))))))

(defun lispm-desktop-interaction--showing-p (path)
  "Check that the selected editor pane displays the first line of PATH."
  (lispm-desktop-interaction--require-strip path)
  (let ((window (frame-selected-window (lispm-desktop-editor-frame))))
    (and (eq (lispm-desktop-apps-frontmost) 'editor)
         (eq (frame-visible-p (window-frame window)) t)
         (equal path (buffer-local-value 'buffer-file-truename (window-buffer window)))
         (pos-visible-in-window-p 1 window))))

(defun lispm-desktop-interaction--files ()
  "Visit sixteen private documents through the normal file prompt."
  (let* ((files (vconcat
                 (cl-loop for i below 16
                          for file = (expand-file-name (format "~/doc-%02d.el" i))
                          do (with-temp-file file
                               (dotimes (line 500)
                                 (insert (format "(defconst doc-%02d-item-%03d %d)\n" i line line))))
                          collect (file-truename file))))
         (visit (lambda (i)
                  (lispm-desktop-automation-type
                   (format "\C-x\C-f~/doc-%02d.el\r" i) :window 'editor)))
         (visible (lambda (i) (lispm-desktop-interaction--showing-p (aref files i)))))
    (lispm-desktop-interaction-check
     "first-file" :p95-ms 2000 :max-ms 2000 :action visit :ready visible)
    (lispm-desktop-interaction-check
     "visit-file" :samples (1- (length files)) :p95-ms 800 :max-ms 1000
     :action (lambda (i) (funcall visit (1+ i)))
     :ready (lambda (i) (funcall visible (1+ i))))
    files))

(defun lispm-desktop-interaction--switch (files &optional submit)
  "Traverse FILES backwards and forwards twice, optionally calling SUBMIT."
  (let* ((last (1- (length files)))
         (cycle (* 2 last)))
    (lispm-desktop-interaction-check
     (if submit "switch-with-kernel-traffic" "switch-buffer")
     :samples (* 2 cycle) :p95-ms 150 :max-ms 300
     :action (lambda (i)
               (when submit (funcall submit))
               (lispm-desktop-automation-key
                (if (< (mod i cycle) last) "C-x <left>" "C-x <right>") :window 'editor))
     :ready (lambda (i)
              (let ((target (abs (- last (mod (1+ i) cycle)))))
                (lispm-desktop-interaction--showing-p (aref files target)))))))

(defun lispm-desktop-interaction--traffic (runtime files)
  "Switch FILES during real chunk delivery on the shared RUNTIME.
Require ordered chunks, progress during input and a bounded drain."
  (let ((sent 0) (completed 0) (chunks 0) during)
    (lispm-desktop-interaction--switch
     files
     (lambda ()
       (let ((next 0))
         (lispm-kernel-submit
          runtime 'wait '(:chunks 32)
          :on-result
          (lambda (kind value)
            (cond
             ((and (eq kind 'chunk) (eql value next))
              (cl-incf next)
              (cl-incf chunks))
             ((and (eq kind 'success) (eql value 0) (= next 32))
              (cl-incf completed))
             (t (signal 'lispm-desktop-interaction-error
                        (list "Unexpected kernel reply" kind value next))))))
         (cl-incf sent))))
    (setq during completed)
    (princ (format "Completed %d of %d jobs during input (%d chunks)\n"
                   during sent chunks) #'external-debugging-output)
    (lispm-desktop-interaction-wait
     "Kernel drain" (lambda () (= sent completed)) 3)
    (unless (and (>= (* 2 during) sent) (= chunks (* 32 sent))
                 (eq runtime (lispm-desktop-interaction--kernel)))
      (signal 'lispm-desktop-interaction-error
              (list "Kernel stalled or restarted" sent during completed chunks)))
    (list :kernelJobs sent :completedDuringInput during :chunks chunks)))

(defun lispm-desktop-interaction--git-file (source)
  "Visit a tracked copy of SOURCE and check Magit's auto-revert hook."
  (let* ((directory (expand-file-name "~/repo/"))
         (file (expand-file-name "doc.el" directory)))
    (make-directory directory)
    (copy-file source file)
    (let ((default-directory directory))
      (should (eql 0 (call-process "git" nil nil nil "init" "-q")))
      (should (eql 0 (call-process "git" nil nil nil "add" "--" "doc.el"))))
    (let ((target (file-truename file)))
      (lispm-desktop-interaction-check
       "first-git-file" :p95-ms 2000 :max-ms 2000
       :action (lambda (_)
                 (lispm-desktop-automation-type "\C-x\C-f~/repo/doc.el\r" :window 'editor))
       :ready (lambda (_)
                (and (lispm-desktop-interaction--showing-p target)
                     (bound-and-true-p magit-auto-revert-mode)
                     (buffer-local-value 'auto-revert-mode (get-file-buffer file))))))))

(defun lispm-desktop-interaction--journey ()
  "Exercise one continuous session from the desktop to the busy editor."
  (let ((runtime (lispm-desktop-interaction--start)))
    (lispm-desktop-interaction--turn 0.25)
    (lispm-desktop-interaction--require-strip 'desktop)
    (lispm-desktop-interaction-check
     "open-editor" :p95-ms 2000 :max-ms 2000
     :action #'lispm-desktop-interaction--open-editor
     :ready (lambda (_) (lispm-desktop-interaction--sidebar-p 'agents)))
    (lispm-desktop-interaction--turn 0.25)
    (lispm-desktop-interaction--require-strip 'editor)
    (let ((files (lispm-desktop-interaction--files)))
      (lispm-desktop-interaction--switch files)
      (let ((traffic (lispm-desktop-interaction--traffic runtime files)))
        (lispm-desktop-interaction--tabs)
        (lispm-desktop-interaction--git-file (aref files 0))
        (lispm-desktop-interaction--require-strip 'finish)
        (should (lispm-desktop-interaction--native-jit-p))
        (should (eq runtime (lispm-desktop-interaction--kernel)))
        (let ((units (lispm-desktop-interaction--jit-units)))
          (should (> units 0))
          (append traffic (list :nativeJitUnits units)))))))

(defun lispm-desktop-interaction-main ()
  "Run the full Desktop session and return whether all budgets held."
  (lispm-desktop-interaction-run
   (getenv "LISPM_CHECK_RUN") #'lispm-desktop-interaction--journey))

(provide 'lispm-desktop-interaction-scenarios)
;;; lispm-desktop-interaction-scenarios.el ends here
