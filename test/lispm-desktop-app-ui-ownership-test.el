;;; lispm-desktop-app-ui-ownership-test.el --- Tests for App UI ownership and pool isolation -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-app-ui)
(require 'lispm-desktop-platinum-titlebar)
(require 'lispm-desktop-settings)
(require 'lispm-desktop-form)

(ert-deftest lispm-desktop-test-form-kinds-not-app-ui-or-pooled ()
  "Settings and dialog forms declare orthogonal policy: no App UI, no pooling."
  (lispm-desktop-form-setup)
  (dolist (kind '(backend-form prompt))
    (should (eq (lispm-desktop-app-window--get kind :documents) 'keep))
    (should-not (lispm-desktop-app-window--app-ui kind))
    (should-not (lispm-desktop-app-window--get kind :pool t))))

(ert-deftest lispm-desktop-test-foreign-session-buffer-never-dressed-by-app-ui ()
  "A foreign agent session buffer landing in an app or form frame is never mutated."
  (let* ((lispm-desktop-app-ui--buffers nil)
         (lispm-desktop-app-ui--panes nil)
         (frame (selected-frame))
         (orig-app-win (frame-parameter frame 'lispm-desktop-app-window))
         (orig-app-ui (frame-parameter frame 'lispm-desktop-app-ui))
         (orig-pooled (frame-parameter frame 'lispm-desktop-pooled))
         (session (generate-new-buffer "*lispm assistant@rings-node<2>*"))
         (form (generate-new-buffer "*Add Backend*")))
    (unwind-protect
        (progn
          (with-current-buffer session
            (setq-local lispm-desktop-conversation-buffer t)
            (setq-local lispm-desktop-platinum-window-title "LispM Outstanding Issues"))
          (set-window-buffer (selected-window) session)
          ;; Case 1: backend-form frame (documents=keep, app-ui=nil)
          (set-frame-parameter frame 'lispm-desktop-app-window 'backend-form)
          (set-frame-parameter frame 'lispm-desktop-app-ui nil)
          (set-frame-parameter frame 'lispm-desktop-pooled nil)
          (set-window-buffer (selected-window) form)
          (set-window-dedicated-p (selected-window) t)
          (kill-buffer form)
          (lispm-desktop-app-ui--dress-frame frame)
          (with-current-buffer session
            (should-not lispm-desktop-app-ui-mode)
            (should-not lispm-desktop-app-ui--app)
            (should (equal (lispm-desktop-platinum-buffer-title session)
                           "LispM Outstanding Issues")))
          (should-not (alist-get 'backend-form lispm-desktop-app-ui--buffers))
          ;; Case 2: active App Store frame showing a foreign conversation buffer
          (set-frame-parameter frame 'lispm-desktop-app-ui 'calendar)
          (set-window-buffer (selected-window) session)
          (lispm-desktop-app-ui--dress-frame frame)
          (with-current-buffer session
            (should-not lispm-desktop-app-ui-mode)
            (should-not lispm-desktop-app-ui--app)
            (should (equal (lispm-desktop-platinum-buffer-title session)
                           "LispM Outstanding Issues")))
          (should-not (alist-get 'calendar lispm-desktop-app-ui--buffers))
          (should (equal (lispm-desktop-platinum-window-title (selected-window))
                         "LispM Outstanding Issues")))
      (set-frame-parameter frame 'lispm-desktop-app-window orig-app-win)
      (set-frame-parameter frame 'lispm-desktop-app-ui orig-app-ui)
      (set-frame-parameter frame 'lispm-desktop-pooled orig-pooled)
      (set-window-parameter (selected-window) 'lispm-desktop-platinum-window-title nil)
      (when (buffer-live-p form) (kill-buffer form))
      (when (buffer-live-p session) (kill-buffer session)))))

(ert-deftest lispm-desktop-test-app-ui-mode-teardown-reverts-buffer-locals ()
  "Disabling `lispm-desktop-app-ui-mode' restores prior buffer-local bindings."
  (let ((buf (generate-new-buffer "*test-owned-app*")))
    (unwind-protect
        (with-current-buffer buf
          (should-not (local-variable-p 'lispm-desktop-platinum-window-title))
          (setq lispm-desktop-app-ui--owner 'demo-app
                lispm-desktop-app-ui--app 'demo-app)
          (lispm-desktop-app-ui-mode 1)
          (should lispm-desktop-app-ui-mode)
          (should (local-variable-p 'lispm-desktop-platinum-window-title))
          (should (equal (lispm-desktop-platinum-buffer-title buf) "Demo-App"))
          (lispm-desktop-app-ui-mode -1)
          (should-not lispm-desktop-app-ui-mode)
          (should-not lispm-desktop-app-ui--app)
          (should-not (local-variable-p 'lispm-desktop-platinum-window-title))
          (should (equal (lispm-desktop-platinum-buffer-title buf) (buffer-name buf))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest lispm-desktop-test-park-frame-revokes-app-ui-and-invalidates-generation ()
  "Parking a frame revokes App UI authorization, resets to blank, and invalidates stale fits."
  (let* ((frame (selected-frame))
         (orig-app-ui (frame-parameter frame 'lispm-desktop-app-ui))
         (orig-pooled (frame-parameter frame 'lispm-desktop-pooled))
         (orig-gen (frame-parameter frame 'lispm-desktop-app-ui-generation))
         (orig-buf (window-buffer (selected-window)))
         (buf (generate-new-buffer "*test-app-content*"))
         (fit-called nil))
    (unwind-protect
        (progn
          (set-frame-parameter frame 'lispm-desktop-app-ui 'demo-app)
          (set-frame-parameter frame 'lispm-desktop-pooled nil)
          (set-frame-parameter frame 'lispm-desktop-app-ui-generation 5)
          (set-window-buffer (selected-window) buf)
          (should (eq (lispm-desktop-app-ui-app (selected-window)) 'demo-app))
          (lispm-desktop-app-window--park-frame frame)
          (should (frame-parameter frame 'lispm-desktop-pooled))
          (should-not (frame-parameter frame 'lispm-desktop-app-ui))
          (should-not (lispm-desktop-app-ui-app (selected-window)))
          (should (= (frame-parameter frame 'lispm-desktop-app-ui-generation) 6))
          (should (eq (window-buffer (selected-window)) (lispm-desktop-app-window-blank)))
          (cl-letf (((symbol-function 'lispm-desktop-app-ui-fit)
                     (lambda (&rest _) (setq fit-called t))))
            (lispm-desktop-app-ui--fit-if-current (selected-window) 5)
            (should-not fit-called)))
      (set-window-dedicated-p (selected-window) nil)
      (when (buffer-live-p orig-buf) (set-window-buffer (selected-window) orig-buf))
      (set-frame-parameter frame 'lispm-desktop-app-ui orig-app-ui)
      (set-frame-parameter frame 'lispm-desktop-pooled orig-pooled)
      (set-frame-parameter frame 'lispm-desktop-app-ui-generation orig-gen)
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest lispm-desktop-test-app-ui-run-owns-and-dresses-fundamental-mode-app ()
  "Launching a `fundamental-mode' app owns and dresses its buffer immediately."
  (let* ((lispm-desktop-app-ui--buffers nil)
         (lispm-desktop-app-ui--panes nil)
         (frame (selected-frame))
         (orig-app-ui (frame-parameter frame 'lispm-desktop-app-ui))
         (orig-pooled (frame-parameter frame 'lispm-desktop-pooled))
         (orig-buf (window-buffer (selected-window)))
         (app-buf (generate-new-buffer "*Pong*")))
    (unwind-protect
        (progn
          (set-frame-parameter frame 'lispm-desktop-app-ui 'pong)
          (set-frame-parameter frame 'lispm-desktop-pooled nil)
          (cl-letf (((symbol-function 'lispm-desktop-needs-refresh) #'ignore)
                    ((symbol-function 'lispm-desktop-app-ui-needs) #'ignore))
            (lispm-desktop-app-ui-run
             'pong
             (lambda ()
               (interactive)
               (switch-to-buffer app-buf)
               ;; Simulate window-buffer-change firing before ownership registration.
               (lispm-desktop-app-ui--dress-frame frame))))
          (with-current-buffer app-buf
            (should (eq lispm-desktop-app-ui--owner 'pong))
            (should lispm-desktop-app-ui-mode)
            (should (eq lispm-desktop-app-ui--app 'pong)))
          (should (eq (alist-get 'pong lispm-desktop-app-ui--buffers) app-buf)))
      (when (buffer-live-p orig-buf) (set-window-buffer (selected-window) orig-buf))
      (set-frame-parameter frame 'lispm-desktop-app-ui orig-app-ui)
      (set-frame-parameter frame 'lispm-desktop-pooled orig-pooled)
      (when (buffer-live-p app-buf) (kill-buffer app-buf)))))

(provide 'lispm-desktop-app-ui-ownership-test)
;;; lispm-desktop-app-ui-ownership-test.el ends here
